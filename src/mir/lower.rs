mod match_expr;

use std::{any::TypeId, collections::HashMap};

use inetnum::addr::Prefix;

use super::{
    Block, Instruction, Item, Mir, Place, Projection, Value, Var, VarKind, ty,
};

use crate::{
    ast::{self, CompoundAssignOp, Expr, Identifier, IntType, Literal},
    ice,
    ir_printer::{IrPrinter, Printable},
    label::{LabelRef, LabelStore},
    mir::{ItemKind, Ty, TyRef},
    module::ModuleTree,
    parser::meta::{Meta, MetaId},
    runtime::{Rt, RuntimeFunctionRef},
    typechecker::{
        self, PathValue, ResolvedPath,
        info::TypeInfo,
        scope::{DeclarationKind, ResolvedName, ScopeRef, ValueKind},
        types::{
            FloatSize, FunctionDefinition, IntKind, IntSize, Signature, Type,
        },
    },
    value::ErasedList,
};

pub struct Lowerer<'r> {
    main_scope: ScopeRef,
    function_scope: ScopeRef,
    tmp_idx: usize,
    blocks: Vec<Block>,
    runtime: &'r Rt,
    type_info: &'r mut TypeInfo,
    label_store: &'r mut LabelStore,
    loop_labels: Vec<LoopContext>,
    return_type: TyRef,

    /// All the stack slots that are allocated in each scope
    ///
    /// The first element contains the variables allocated in the function body,
    /// the last element is our current scope and between are the parent
    /// scopes. At the end of a block we drop all variables in the last element
    /// and then pop that element.
    stack_slots: Vec<Vec<(Var, TyRef)>>,
    vars: Vec<(Var, TyRef)>,
}

struct LoopContext {
    stack: usize,
    break_lbl: LabelRef,
    continue_lbl: LabelRef,
}

pub fn lower_to_mir(
    tree: &ModuleTree,
    main_scope: ScopeRef,
    runtime: &Rt,
    type_info: &mut TypeInfo,
    label_store: &mut LabelStore,
    order: &[ResolvedName],
) -> Mir {
    let mut mir = Lowerer::tree(
        runtime,
        main_scope,
        type_info,
        tree,
        label_store,
        order,
    );
    mir.eliminate_dead_code();
    mir
}

impl<'r> Lowerer<'r> {
    fn new(
        runtime: &'r Rt,
        type_info: &'r mut TypeInfo,
        function_name: &Meta<Identifier>,
        label_store: &'r mut LabelStore,
        main_scope: ScopeRef,
        is_constant_definition: bool,
    ) -> Self {
        let function_scope = type_info.function_scope(function_name);

        let return_type = if is_constant_definition {
            type_info.type_of(function_name)
        } else {
            let signature = type_info.function_signature(function_name);
            signature.return_type
        };

        let return_type = type_info.convert(&return_type);

        Self {
            tmp_idx: 0,
            type_info,
            runtime,
            main_scope,
            return_type,
            function_scope,
            loop_labels: Vec::new(),
            blocks: Vec::new(),
            stack_slots: Vec::new(),
            vars: Vec::new(),
            label_store,
        }
    }

    /// Add a new block to the blocks in the program.
    fn new_block(&mut self, label: LabelRef) {
        self.blocks.push(Block {
            label,
            instructions: Vec::new(),
        })
    }

    /// Get the label of the block we are currently building
    fn current_label(&self) -> LabelRef {
        self.blocks.last().unwrap().label
    }

    /// Create a new unique temporary variable that won't be dropped
    fn undropped_tmp(&mut self) -> Var {
        let var = Var {
            scope: self.function_scope,
            kind: VarKind::Tmp(self.tmp_idx),
        };
        self.tmp_idx += 1;
        var
    }

    /// Create a new temporary variable that will be dropped
    fn tmp(&mut self, ty: TyRef) -> Var {
        let var = Var {
            scope: self.function_scope,
            kind: VarKind::Tmp(self.tmp_idx),
        };
        self.tmp_idx += 1;
        self.add_live_variable(var.clone(), ty);
        var
    }

    fn assign_to_var(&mut self, value: Value, ty: TyRef) -> Var {
        if let Value::Move(x) = value {
            return x;
        }
        let to = self.tmp(ty);
        self.do_assign(Place::new(to.clone(), ty), ty, value);
        to
    }

    /// Lower a syntax tree
    fn tree(
        runtime: &Rt,
        main_scope: ScopeRef,
        type_info: &mut TypeInfo,
        tree: &ModuleTree,
        label_store: &mut LabelStore,
        order: &[ResolvedName],
    ) -> Mir {
        let mut items = HashMap::new();

        for m in &tree.modules {
            for d in &m.ast.declarations {
                match d {
                    ast::Declaration::FilterMap(x) => {
                        items.insert(
                            type_info.resolved_name(&x.ident),
                            Lowerer::new(
                                runtime,
                                type_info,
                                &x.ident,
                                label_store,
                                main_scope,
                                false,
                            )
                            .filter_map(x),
                        );
                    }
                    ast::Declaration::Function(x) => {
                        items.insert(
                            type_info.resolved_name(&x.ident),
                            Lowerer::new(
                                runtime,
                                type_info,
                                &x.ident,
                                label_store,
                                main_scope,
                                false,
                            )
                            .function(x),
                        );
                    }
                    // We give tests special names, so that they can't be referenced from Roto.
                    // It's a bit of a hack, but works well enough.
                    ast::Declaration::Test(x) => {
                        items.insert(
                            type_info.resolved_name(&x.ident),
                            Lowerer::new(
                                runtime,
                                type_info,
                                &Meta {
                                    node: format!("test#{}", x.ident).into(),
                                    id: x.ident.id,
                                },
                                label_store,
                                main_scope,
                                false,
                            )
                            .test(x),
                        );
                    }
                    ast::Declaration::Const(x) => {
                        items.insert(
                            type_info.resolved_name(&x.ident),
                            Lowerer::new(
                                runtime,
                                type_info,
                                &Meta {
                                    node: format!("constant#{}", x.ident)
                                        .into(),
                                    id: x.ident.id,
                                },
                                label_store,
                                main_scope,
                                true,
                            )
                            .constant(x),
                        );
                    }
                    // Ignore the rest
                    _ => {}
                }
            }
        }

        let items = order.iter().flat_map(|n| items.remove(n)).collect();
        Mir { items }
    }

    /// Lower a filtermap
    fn filter_map(self, fm: &ast::FilterMap) -> Item {
        let ast::FilterMap {
            ident,
            body,
            params,
            ..
        } = fm;

        let signature = self.type_info.function_signature(ident);
        self.function_like(ident, params, &signature.return_type, body)
    }

    fn function(self, function: &ast::FunctionDeclaration) -> Item {
        let name = self.type_info.resolved_name(&function.ident);
        let dec = self.type_info.scope_graph.get_declaration(name);

        let DeclarationKind::Function(Some(func_dec)) = dec.kind else {
            ice!();
        };

        let ret = &func_dec.signature.return_type;

        self.function_like(
            &function.ident,
            &function.params,
            ret,
            &function.body,
        )
    }

    fn test(self, test: &ast::Test) -> Item {
        let ident = Meta {
            node: format!("test#{}", *test.ident).into(),
            id: test.ident.id,
        };
        let return_type = Type::verdict(Type::unit(), Type::unit());
        let params = ast::Params(Vec::new());
        self.function_like(&ident, &params, &return_type, &test.body)
    }

    fn constant(mut self, constant: &ast::ConstantDeclaration) -> Item {
        let scope = self.type_info.function_scope(&constant.ident);
        let label = self.label_store.new_label("$entry".into());
        self.new_block(label);

        self.stack_slots.push(Vec::new());
        self.stack_slots.push(Vec::new());

        let last = self.expr(&constant.expr);

        let ty = self.type_info.type_of(&constant.ident);
        let mir_ty = self.type_info.convert(&ty);

        let tmp = self.assign_to_var(last, mir_ty);

        self.remove_live_variable(&tmp);

        let to_drop = self.stack_slots.pop().unwrap();
        for (var, ty) in to_drop.into_iter().rev() {
            self.emit_drop(Place::new(var, ty), ty);
        }

        self.emit_return(tmp);

        let resolved_name = self.type_info.resolved_name(&constant.ident);
        let name = self.type_info.full_name(self.main_scope, &resolved_name);

        Item {
            name,
            scope,
            variables: self.vars,
            ty: ItemKind::Constant {
                ty,
                mir_ty,
                name: resolved_name,
            },
            tmp_idx: self.tmp_idx,
            blocks: self.blocks,
        }
    }

    /// Lower a function-like construct (i.e. a function, filtermap or test)
    fn function_like(
        mut self,
        ident: &Meta<Identifier>,
        params: &ast::Params,
        return_type: &Type,
        body: &Meta<ast::Block>,
    ) -> Item {
        let scope = self.type_info.function_scope(ident);
        let label = self.label_store.new_label("$entry".into());
        self.new_block(label);

        let mut parameter_types = Vec::new();

        for param in &params.0 {
            let ast::Param { name, ty: _ } = &**param;
            let ty = self.type_info.type_of(name);
            parameter_types.push((self.type_info.resolved_name(name), ty));
        }

        self.stack_slots.push(Vec::new());

        let mut mir_parameter_types = Vec::new();
        let mut parameters = Vec::new();
        for (name, ty) in &parameter_types {
            let var = Var {
                scope: name.scope,
                kind: VarKind::Explicit(name.ident),
            };
            parameters.push(var.clone());
            let ty = self.type_info.convert(ty);
            mir_parameter_types.push(ty);
            self.add_live_variable(var, ty);
        }

        let signature = Signature {
            types: Vec::new(),
            parameter_types: parameter_types
                .iter()
                .map(|x| &x.1)
                .cloned()
                .collect(),
            return_type: return_type.clone(),
        };

        let last = self.block(body);
        let return_type = self.type_info.convert(return_type);
        let tmp = self.assign_to_var(last, return_type);

        let mir_signature = ty::Signature {
            parameter_types: mir_parameter_types,
            return_type,
        };

        let to_drop = self.stack_slots.pop().unwrap();
        for (var, ty) in to_drop.into_iter().rev() {
            self.emit_drop(Place::new(var, ty), ty);
        }

        self.emit_return(tmp);

        let name = self.type_info.resolved_name(ident);
        let name = self.type_info.full_name(self.main_scope, &name);

        Item {
            name,
            scope,
            variables: self.vars,
            ty: ItemKind::Function {
                parameters,
                signature,
                mir_signature,
            },
            tmp_idx: self.tmp_idx,
            blocks: self.blocks,
        }
    }

    fn block_expr(&mut self, block: &Meta<ast::Block>) -> Value {
        let val = self.block(block);

        let ty = self.type_info.type_of(block);
        let ty = self.type_info.convert(&ty);

        let res = self.undropped_tmp();
        self.emit_assign(Place::new(res.clone(), ty), ty, val);

        self.add_live_variable(res.clone(), ty);
        Value::Move(res)
    }

    fn block(&mut self, block: &Meta<ast::Block>) -> Value {
        self.stack_slots.push(Vec::new());

        // Resulting operand is ignored
        for stmt in &block.stmts {
            self.stmt(stmt);
        }

        let op = match &block.last {
            Some(expr) => self.expr(expr),
            None => Value::Const(ast::Literal::Unit, TyRef::UNIT),
        };

        let ty = self.type_info.type_of(block);
        let ty = self.type_info.convert(&ty);
        let final_var = self.assign_to_var(op.clone(), ty);
        self.remove_live_variable(&final_var);

        let to_drop = self.stack_slots.pop().unwrap();

        // If the block diverges, which happens for instance with an explicit
        // return, then we don't need to drop anything. That will only generate
        // noise in the MIR.
        if !self.type_info.diverges(block) {
            // Drop order is reversed
            for (var, ty) in to_drop.into_iter().rev() {
                self.emit_drop(Place::new(var, ty), ty);
            }
        }

        Value::Move(final_var)
    }

    fn drop_var(&mut self, var: Var) {
        let ty = self.remove_live_variable(&var);
        self.emit_drop(Place::new(var, ty), ty);
    }

    fn stmt(&mut self, stmt: &Meta<ast::Stmt>) {
        match &**stmt {
            ast::Stmt::Import(_) => {
                // do nothing: already processed
            }
            ast::Stmt::Let(ident, _, expr) => {
                let val = self.expr(expr);
                let name = self.type_info.resolved_name(ident);
                let ty = self.type_info.type_of(ident);
                let ty = self.type_info.convert(&ty);

                let to = Var {
                    scope: name.scope,
                    kind: VarKind::Explicit(**ident),
                };

                self.add_live_variable(to.clone(), ty);
                self.do_assign(Place::new(to, ty), ty, val);
            }
            ast::Stmt::Expr(expr) => {
                let value = self.expr(expr);
                let ty = self.type_info.type_of(expr);
                let ty = self.type_info.convert(&ty);
                let value = self.assign_to_var(value, ty);
                self.drop_var(value);
            }
        }
    }

    fn pipe(&mut self, id: MetaId, pipe: &ast::Pipe) -> Value {
        let input_ty = self.type_info.type_of(pipe.input.id);
        let input = self.expr(&pipe.input);
        let args = pipe.args_slice();

        match self.type_info.path_kind(&pipe.function).clone() {
            ResolvedPath::Function { .. } => {
                let func = self.type_info.function(id).clone();
                self.normalized_function_call(
                    &func,
                    Some((input, input_ty)),
                    args,
                )
            }
            ResolvedPath::EnumConstructor { variant, .. } => {
                let ty = self.type_info.type_of(id);
                let ty = self.type_info.convert(&ty);
                let mut values =
                    vec![(input, self.type_info.convert(&input_ty))];
                for arg in args {
                    let arg_ty = self.type_info.type_of(arg);
                    values.push((
                        self.expr(arg),
                        self.type_info.convert(&arg_ty),
                    ));
                }
                self.make_enum(ty, variant.name, &values)
            }
            ResolvedPath::Method { .. } | ResolvedPath::Value(_) => {
                ice!("the type checker rejects these after `|>`")
            }
        }
    }

    fn expr(&mut self, expr: &Meta<ast::Expr>) -> Value {
        let id = expr.id;
        match &**expr {
            ast::Expr::Return(return_kind, expr) => {
                self.r#return(return_kind, expr)
            }
            ast::Expr::Break => self.r#break(),
            ast::Expr::Continue => self.r#continue(),
            ast::Expr::Parentheses(inner) => self.expr(inner),
            ast::Expr::Literal(literal) => self.literal(literal),
            ast::Expr::Block(block) => self.block_expr(block),
            ast::Expr::Match(r#match) => self.r#match(id, r#match),
            ast::Expr::FunctionCall(function, arguments) => {
                self.function_call(id, function, arguments)
            }
            ast::Expr::Access(expr, field) => self.access(expr, field),
            ast::Expr::AccessTuple(expr, field) => {
                self.access_tuple(expr, field)
            }
            ast::Expr::Path(path) => self.path(id, path),
            ast::Expr::Tuple(items) => self.tuple(id, items),
            ast::Expr::Record(record) | ast::Expr::TypedRecord(_, record) => {
                self.record(id, record)
            }
            ast::Expr::List(list) => self.list(id, list),
            ast::Expr::Not(expr) => self.not(expr),
            ast::Expr::Negate(expr) => self.negate(expr),
            ast::Expr::Assign(expr, field) => self.assign(expr, field),
            ast::Expr::CompoundAssign(c) => self.compound_assign(c),
            ast::Expr::BinOp(left, op, right) => self.binop(left, op, right),
            ast::Expr::IfElse(condition, then, r#else) => {
                self.if_else(id, condition, then, r#else)
            }
            ast::Expr::While(condition, block) => {
                self.r#while(condition, block)
            }
            ast::Expr::For(name, expr, body) => self.r#for(name, expr, body),
            ast::Expr::QuestionMark(expr) => self.question_mark(expr),
            ast::Expr::FString(parts) => self.f_string(parts),
            ast::Expr::Pipe(pipe) => self.pipe(id, pipe),
        }
    }

    fn r#continue(&mut self) -> Value {
        let Some(ctx) = self.loop_labels.last() else {
            ice!(
                "TypeChecker should enforce that `continue` and `break` are used in a loop"
            );
        };
        let lbl = ctx.continue_lbl;

        // False positive: self is used in the loop.
        #[expect(clippy::unnecessary_to_owned)]
        for slot in self.stack_slots[ctx.stack..].to_vec().into_iter().rev() {
            for (var, ty) in slot.into_iter().rev() {
                self.emit_drop(Place::new(var, ty), ty);
            }
        }
        self.emit_jump(lbl);
        Value::Const(ast::Literal::Unit, TyRef::UNIT)
    }

    fn r#break(&mut self) -> Value {
        let Some(ctx) = self.loop_labels.last() else {
            ice!("TypeChecker should enforce that `break` is used in a loop");
        };
        let lbl = ctx.break_lbl;

        // False positive: self is used in the loop.
        #[expect(clippy::unnecessary_to_owned)]
        for slot in self.stack_slots[ctx.stack..].to_vec().into_iter().rev() {
            for (var, ty) in slot.into_iter().rev() {
                self.emit_drop(Place::new(var, ty), ty);
            }
        }
        self.emit_jump(lbl);
        Value::Const(ast::Literal::Unit, TyRef::UNIT)
    }

    fn r#return(
        &mut self,
        return_kind: &ast::ReturnKind,
        expr: &Option<Box<Meta<ast::Expr>>>,
    ) -> Value {
        let val = match expr {
            Some(expr) => {
                let ty = self.type_info.type_of(&**expr);
                let ty = self.type_info.convert(&ty);
                (self.expr(expr), ty)
            }
            None => {
                (Value::Const(ast::Literal::Unit, TyRef::UNIT), TyRef::UNIT)
            }
        };

        match return_kind {
            ast::ReturnKind::Return => self.return_value(val.0),
            ast::ReturnKind::Accept => {
                let ty = self.return_type;
                let val = self.make_enum(ty, "Accept".into(), &[val]);
                self.return_value(val)
            }
            ast::ReturnKind::Reject => {
                let ty = self.return_type;
                let val = self.make_enum(ty, "Reject".into(), &[val]);
                self.return_value(val)
            }
        }
    }

    fn question_mark(&mut self, expr: &Meta<ast::Expr>) -> Value {
        let current_label = self.current_label();
        let lbl_return_none = self
            .label_store
            .wrap_internal(current_label, Identifier::from("return-none"));
        let continue_lbl = self.label_store.next(current_label);

        let examinee = self.expr(expr);
        let examinee_ty = self.type_info.type_of(expr);
        let examinee_ty = self.type_info.convert(&examinee_ty);
        let examinee = self.assign_to_var(examinee, examinee_ty);

        let discriminant = self.undropped_tmp();
        self.emit_assign(
            Place::new(discriminant.clone(), TyRef::U8),
            TyRef::U8,
            Value::Discriminant(examinee.clone()),
        );
        self.emit_switch(
            discriminant,
            vec![(0, continue_lbl)],
            Some(lbl_return_none),
        );

        self.new_block(lbl_return_none);
        let ty = self.return_type;
        let val = self.make_enum(ty, "None".into(), &[]);
        let _ = self.return_value(val);

        self.new_block(continue_lbl);
        let ty = self.type_info.type_of(expr);
        let ty = self.type_info.convert(&ty);
        Value::Clone(Place {
            var: examinee,
            root_ty: ty,
            projection: vec![Projection::VariantField("Some".into(), 0)],
        })
    }

    fn literal(&mut self, literal: &Meta<ast::Literal>) -> Value {
        let ty = self.type_info.type_of(literal);
        let ty = self.type_info.convert(&ty);
        Value::Const((**literal).clone(), ty)
    }

    fn return_value(&mut self, val: Value) -> Value {
        let var = self.assign_to_var(val, self.return_type);
        let _ty = self.remove_live_variable(&var);
        for frame in self.stack_slots.clone().iter().rev() {
            for (var, ty) in frame.iter().rev() {
                self.emit_drop(Place::new(var.clone(), *ty), *ty);
            }
        }
        self.emit_return(var);
        Value::Const(ast::Literal::Unit, TyRef::UNIT)
    }

    fn function_call(
        &mut self,
        id: MetaId,
        function: &Meta<ast::Expr>,
        arguments: &Meta<Vec<Meta<ast::Expr>>>,
    ) -> Value {
        match &function.node {
            ast::Expr::Path(p) => {
                let resolved_path = self.type_info.path_kind(p).clone();
                match resolved_path {
                    ResolvedPath::Method {
                        value, signature, ..
                    } => {
                        let op = self.path_value(&value.clone());
                        let ty = signature.parameter_types[0].clone();
                        let func = self.type_info.function(id).clone();
                        self.normalized_function_call(
                            &func,
                            Some((op, ty)),
                            arguments,
                        )
                    }
                    ResolvedPath::Function { .. } => {
                        let func = self.type_info.function(id).clone();
                        self.normalized_function_call(&func, None, arguments)
                    }
                    ResolvedPath::EnumConstructor { ty: _, variant } => {
                        let ty = self.type_info.type_of(id);
                        let ty = self.type_info.convert(&ty);
                        self.enum_constructor(ty, variant.name, arguments)
                    }
                    ResolvedPath::Value { .. } => ice!(),
                }
            }
            ast::Expr::Access(e, _) => {
                let expr = self.expr(e);
                let ty = self.type_info.type_of(&**e);
                let func = self.type_info.function(id).clone();
                self.normalized_function_call(
                    &func,
                    Some((expr, ty)),
                    arguments,
                )
            }
            _ => ice!(),
        }
    }

    fn normalized_function_call(
        &mut self,
        func: &typechecker::types::Function,
        receiver: Option<(Value, Type)>,
        arguments: &[Meta<ast::Expr>],
    ) -> Value {
        let name = func.name;

        let mut args = Vec::new();
        if let Some((receiver, ty)) = receiver {
            let ty = self.type_info.convert(&ty);
            // This values will be dropped by the callee
            let tmp = self.undropped_tmp();
            self.vars.push((tmp.clone(), ty));

            self.do_assign(Place::new(tmp.clone(), ty), ty, receiver);
            args.push(tmp);
        }

        args.extend(arguments.iter().map(|a| {
            let ty = self.type_info.type_of(a);
            let ty = self.type_info.convert(&ty);
            let op = self.expr(a);

            // These values will be dropped by the callee
            let tmp = self.undropped_tmp();
            self.vars.push((tmp.clone(), ty));

            self.do_assign(Place::new(tmp.clone(), ty), ty, op);
            tmp
        }));

        let mir_signature = ty::Signature {
            parameter_types: func
                .signature
                .parameter_types
                .iter()
                .map(|ty| self.type_info.convert(ty))
                .collect(),
            return_type: self.type_info.convert(&func.signature.return_type),
        };

        match func.definition {
            FunctionDefinition::Runtime(func_ref) => {
                let mut vtables = Vec::new();
                for idx in &self.runtime.get_function(func_ref).vtables {
                    let ty = &func.signature.types[*idx];
                    let ty = self.type_info.convert(ty);
                    vtables.push(ty);
                }

                Value::CallRuntime {
                    func_ref,
                    args,
                    mir_signature,
                    vtables,
                }
            }
            FunctionDefinition::Roto => Value::Call {
                func: name,
                args,
                mir_signature,
            },
        }
    }

    fn enum_constructor(
        &mut self,
        ty: TyRef,
        variant: Identifier,
        arguments: &[Meta<ast::Expr>],
    ) -> Value {
        let arguments: Vec<_> = arguments
            .iter()
            .map(|a| {
                let ty = self.type_info.type_of(a);
                let ty = self.type_info.convert(&ty);
                (self.expr(a), ty)
            })
            .collect();
        self.make_enum(ty, variant, &arguments)
    }

    fn make_enum(
        &mut self,
        ty: TyRef,
        variant: Identifier,
        arguments: &[(Value, TyRef)],
    ) -> Value {
        let Ty::Enum(variants) = self.type_info.ty_pool.get(ty) else {
            ice!("Not an enum")
        };

        let Some(&(variant_name, _)) =
            variants.iter().find(|v| v.0 == variant)
        else {
            ice!("Could not find variant to construct")
        };

        let to = self.tmp(ty);
        self.emit_set_discriminant(to.clone(), ty, variant_name);
        for (i, (value, field_ty)) in arguments.iter().enumerate() {
            self.do_assign(
                Place {
                    var: to.clone(),
                    root_ty: ty,
                    projection: vec![Projection::VariantField(
                        variant_name,
                        i,
                    )],
                },
                *field_ty,
                value.clone(),
            )
        }
        Value::Move(to)
    }

    fn access(
        &mut self,
        expr: &Meta<ast::Expr>,
        field: &Meta<Identifier>,
    ) -> Value {
        let op = self.expr(expr);
        let ty = self.type_info.type_of(expr);
        let ty = self.type_info.convert(&ty);
        let var = self.assign_to_var(op, ty);
        Value::Clone(Place {
            var,
            root_ty: ty,
            projection: vec![Projection::Field(**field)],
        })
    }

    fn access_tuple(
        &mut self,
        expr: &Meta<ast::Expr>,
        field: &Meta<usize>,
    ) -> Value {
        let op = self.expr(expr);
        let ty = self.type_info.type_of(expr);
        let ty = self.type_info.convert(&ty);
        let var = self.assign_to_var(op, ty);
        Value::Clone(Place {
            var,
            root_ty: ty,
            projection: vec![Projection::TupleField(**field)],
        })
    }

    fn path(&mut self, id: MetaId, path: &Meta<ast::Path>) -> Value {
        let path_kind = self.type_info.path_kind(path).clone();

        match path_kind {
            ResolvedPath::Value(value) => self.path_value(&value),
            ResolvedPath::EnumConstructor { ty: _, variant } => {
                let ty = self.type_info.type_of(id);
                let ty = self.type_info.convert(&ty);
                let to = self.tmp(ty);
                self.emit_set_discriminant(to.clone(), ty, variant.name);
                Value::Move(to)
            }
            _ => ice!("should be rejected by the type checker"),
        }
    }

    fn tuple(&mut self, id: MetaId, tuple: &[Meta<Expr>]) -> Value {
        let ty = self.type_info.type_of(id);
        let ty = self.type_info.convert(&ty);

        let to = self.tmp(ty);

        for (idx, expr) in tuple.iter().enumerate() {
            let op = self.expr(expr);
            let field_ty = self.type_info.type_of(expr);
            let field_ty = self.type_info.convert(&field_ty);
            self.do_assign(
                Place {
                    var: to.clone(),
                    root_ty: ty,
                    projection: vec![Projection::TupleField(idx)],
                },
                field_ty,
                op,
            );
        }

        Value::Move(to)
    }

    fn record(&mut self, id: MetaId, record: &Meta<ast::Record>) -> Value {
        let ty = self.type_info.type_of(id);
        let ty = self.type_info.convert(&ty);

        let to = self.tmp(ty);

        for field in &record.fields {
            let ast::RecordField { name, expr } = &**field;
            let op = self.expr(expr);
            let field_ty = self.type_info.type_of(expr);
            let field_ty = self.type_info.convert(&field_ty);
            self.do_assign(
                Place {
                    var: to.clone(),
                    root_ty: ty,
                    projection: vec![Projection::Field(**name)],
                },
                field_ty,
                op,
            );
        }

        Value::Move(to)
    }

    fn not(&mut self, expr: &Meta<ast::Expr>) -> Value {
        let val = self.expr(expr);
        let var = self.assign_to_var(val, TyRef::BOOL);
        Value::Not(var)
    }

    fn negate(&mut self, expr: &Meta<ast::Expr>) -> Value {
        let ty = self.type_info.type_of(expr);
        let ty = self.type_info.convert(&ty);
        let val = self.expr(expr);
        let var = self.assign_to_var(val, ty);
        Value::Negate(var, ty)
    }

    fn list(&mut self, id: MetaId, list: &[Meta<ast::Expr>]) -> Value {
        let ty = self.type_info.type_of(id);
        let ty = self.type_info.convert(&ty);
        let &Ty::List(inner) = self.type_info.ty_pool.get(ty) else {
            ice!()
        };

        let tmp = self.tmp(ty);

        let func_ref = self.find_method(TypeId::of::<ErasedList>(), "new");
        self.emit(Instruction::Assign {
            to: Place {
                var: tmp.clone(),
                root_ty: ty,
                projection: Vec::new(),
            },
            ty,
            value: Value::CallRuntime {
                func_ref,
                args: Vec::new(),
                mir_signature: ty::Signature {
                    parameter_types: Vec::new(),
                    return_type: ty,
                },
                vtables: vec![inner],
            },
        });

        let unit_tmp = self.tmp(TyRef::UNIT);
        for expr in list {
            let list_var = Value::Clone(Place::new(tmp.clone(), ty));
            let list_var = self.assign_to_var(list_var, ty);
            self.remove_live_variable(&list_var);

            let elem = self.expr(expr);
            let elem_ty = self.type_info.type_of(expr);
            let elem_ty = self.type_info.convert(&elem_ty);
            let elem_var = self.undropped_tmp();
            self.vars.push((elem_var.clone(), elem_ty));

            self.do_assign(
                Place::new(elem_var.clone(), elem_ty),
                elem_ty,
                elem,
            );

            let func_ref =
                self.find_method(TypeId::of::<ErasedList>(), "push");
            self.emit(Instruction::Assign {
                to: Place {
                    var: unit_tmp.clone(),
                    root_ty: TyRef::UNIT,
                    projection: Vec::new(),
                },
                ty: TyRef::UNIT,
                value: Value::CallRuntime {
                    func_ref,
                    args: vec![list_var, elem_var],
                    mir_signature: ty::Signature {
                        parameter_types: vec![ty, inner],
                        return_type: TyRef::UNIT,
                    },
                    vtables: Vec::new(),
                },
            });
        }

        Value::Move(tmp)
    }

    fn assign(
        &mut self,
        path: &Meta<ast::Path>,
        expr: &Meta<ast::Expr>,
    ) -> Value {
        let resolved_path = self.type_info.path_kind(path);
        let ResolvedPath::Value(PathValue {
            name,
            kind: _,
            root_ty,
            fields,
        }) = resolved_path.clone()
        else {
            ice!("should be rejected by type checker");
        };
        let root_ty = self.type_info.convert(&root_ty);

        let ty = self.type_info.type_of(expr);
        let ty = self.type_info.convert(&ty);

        let to = Var {
            scope: name.scope,
            kind: VarKind::Explicit(name.ident),
        };

        let place = Place {
            var: to,
            root_ty,
            projection: fields
                .iter()
                .map(|(s, _)| Projection::Field(*s))
                .collect(),
        };

        let val = self.expr(expr);
        let tmp = self.tmp(ty);
        self.do_assign(Place::new(tmp.clone(), ty), ty, val);

        self.emit_drop(place.clone(), ty);

        self.do_assign(place, ty, Value::Move(tmp));

        Value::Const(ast::Literal::Unit, TyRef::UNIT)
    }

    fn compound_assign(&mut self, c: &ast::CompoundAssign) -> Value {
        let op = match c.op.node {
            CompoundAssignOp::Add => ast::BinOp::Add,
            CompoundAssignOp::Sub => ast::BinOp::Sub,
            CompoundAssignOp::Mul => ast::BinOp::Mul,
            CompoundAssignOp::Div => ast::BinOp::Div,
            CompoundAssignOp::Mod => ast::BinOp::Mod,
        };
        let left = Meta {
            id: c.path_expr_id,
            node: Expr::Path(c.path.clone()),
        };
        let bin_expr = Meta {
            id: c.binop_id,
            node: Expr::BinOp(
                Box::new(left),
                Meta {
                    node: op,
                    id: c.op.id,
                },
                c.expr.clone(),
            ),
        };
        self.assign(&c.path, &bin_expr)
    }

    fn binop(
        &mut self,
        l: &Meta<ast::Expr>,
        binop: &ast::BinOp,
        r: &Meta<ast::Expr>,
    ) -> Value {
        let l_ty = self.type_info.type_of(l);
        let r_ty = self.type_info.type_of(r);

        if *binop == ast::BinOp::Eq {
            let l_ty = self.type_info.convert(&l_ty);
            let r_ty = self.type_info.convert(&r_ty);
            let left = self.expr(l);
            let left = self.assign_to_var(left, l_ty);
            let right = self.expr(r);
            let right = self.assign_to_var(right, r_ty);
            return Value::BinOp {
                left,
                binop: ast::BinOp::Eq,
                ty: l_ty,
                right,
            };
        }

        if *binop == ast::BinOp::Ne {
            let l_ty = self.type_info.convert(&l_ty);
            let r_ty = self.type_info.convert(&r_ty);
            let left = self.expr(l);
            let left = self.assign_to_var(left, l_ty);
            let right = self.expr(r);
            let right = self.assign_to_var(right, r_ty);
            return Value::BinOp {
                left,
                binop: ast::BinOp::Ne,
                ty: l_ty,
                right,
            };
        }

        if l_ty == Type::string() {
            return self.binop_str(l, binop, r);
        }

        if l_ty == Type::ip_addr() {
            return self.binop_ip_addr(l, binop, r);
        }

        if self.type_info.is_list_type(&l_ty) {
            return self.binop_list(l_ty, l, binop, r);
        }

        if *binop == ast::BinOp::And {
            return self.binop_and(l, r);
        }

        if *binop == ast::BinOp::Or {
            return self.binop_or(l, r);
        }

        if *binop == ast::BinOp::Exp {
            return self.binop_exp(l_ty, l, r);
        }

        let l_ty = self.type_info.convert(&l_ty);
        let r_ty = self.type_info.convert(&r_ty);

        let l = self.expr(l);
        let l = self.assign_to_var(l, l_ty);

        let r = self.expr(r);
        let r = self.assign_to_var(r, r_ty);

        Value::BinOp {
            left: l,
            binop: *binop,
            ty: l_ty,
            right: r,
        }
    }

    fn binop_str(
        &mut self,
        l: &Meta<ast::Expr>,
        binop: &ast::BinOp,
        r: &Meta<ast::Expr>,
    ) -> Value {
        let type_id = TypeId::of::<crate::value::RotoString>();
        match binop {
            ast::BinOp::Add => self.desugared_binop(
                type_id,
                "append",
                Type::string(),
                (l, Type::string()),
                (r, Type::string()),
            ),
            _ => {
                ice!("Operator {binop} is not implemented for String")
            }
        }
    }

    fn binop_ip_addr(
        &mut self,
        l: &Meta<ast::Expr>,
        binop: &ast::BinOp,
        r: &Meta<ast::Expr>,
    ) -> Value {
        match binop {
            ast::BinOp::Div => {
                let type_id = TypeId::of::<Prefix>();
                self.desugared_binop(
                    type_id,
                    "new",
                    Type::prefix(),
                    (l, Type::ip_addr()),
                    (r, Type::u8()),
                )
            }
            _ => {
                ice!("Operator {binop} is not implemented for IpAddr")
            }
        }
    }

    fn binop_list(
        &mut self,
        ty: Type,
        l: &Meta<ast::Expr>,
        binop: &ast::BinOp,
        r: &Meta<ast::Expr>,
    ) -> Value {
        match binop {
            ast::BinOp::Add => self.desugared_binop(
                TypeId::of::<ErasedList>(),
                "concat",
                ty.clone(),
                (l, ty.clone()),
                (r, ty.clone()),
            ),
            _ => {
                ice!("Operator {binop} is not implemented for List")
            }
        }
    }

    fn binop_exp(
        &mut self,
        ty: Type,
        l: &Meta<ast::Expr>,
        r: &Meta<ast::Expr>,
    ) -> Value {
        let type_id = self.numeric_type_id(&ty);
        let exp_ty = if self.type_info.is_int_type(&ty) {
            Type::u32()
        } else {
            ty.clone()
        };
        self.desugared_binop(
            type_id,
            "pow",
            ty.clone(),
            (l, ty.clone()),
            (r, exp_ty),
        )
    }

    fn binop_and(
        &mut self,
        l: &Meta<ast::Expr>,
        r: &Meta<ast::Expr>,
    ) -> Value {
        self.shortcircuit_binop(l, r, "and_other", 1)
    }

    fn binop_or(
        &mut self,
        l: &Meta<ast::Expr>,
        r: &Meta<ast::Expr>,
    ) -> Value {
        self.shortcircuit_binop(l, r, "or_other", 0)
    }

    fn shortcircuit_binop(
        &mut self,
        l: &Meta<ast::Expr>,
        r: &Meta<ast::Expr>,
        lbl_other: &str,
        other_if: usize,
    ) -> Value {
        let current_label = self.current_label();
        let lbl_cont = self.label_store.next(current_label);
        let lbl_other = self
            .label_store
            .wrap_internal(current_label, Identifier::from(lbl_other));

        // The variable that we store the result of this operation in.
        // We can return before the end of this operation so this cannot
        // be added to the stack slots yet.
        let tmp = self.undropped_tmp();

        // Create a new stack slot for the left-hand side.
        // This is not strictly necessary, but it makes a nice symmetry with
        // the right-hand side.
        self.stack_slots.push(Vec::new());

        let val = self.expr(l);

        self.do_assign(
            Place::new(tmp.clone(), TyRef::BOOL),
            TyRef::BOOL,
            val,
        );

        // Drop all variables for the left-hand side
        let to_drop = self.stack_slots.pop().unwrap();
        for (var, ty) in to_drop.into_iter().rev() {
            self.emit_drop(Place::new(var, ty), ty);
        }

        self.emit_switch(
            tmp.clone(),
            vec![(other_if, lbl_other)],
            Some(lbl_cont),
        );

        self.new_block(lbl_other);

        // Create a new stack slot of the right-hand side. This is necessary
        // because the right-hand side might not be executed. Therefore, we
        // can only drop the variables in it if it has been executed.
        self.stack_slots.push(Vec::new());

        let val = self.expr(r);
        self.do_assign(
            Place::new(tmp.clone(), TyRef::BOOL),
            TyRef::BOOL,
            val,
        );

        // Drop all variables in the right-hand side.
        let to_drop = self.stack_slots.pop().unwrap();
        for (var, ty) in to_drop.into_iter().rev() {
            self.emit_drop(Place::new(var, ty), ty);
        }

        // Finally, we know that `tmp` has been initialized and can be dropped.
        self.add_live_variable(tmp.clone(), TyRef::BOOL);

        self.emit_jump(lbl_cont);
        self.new_block(lbl_cont);

        Value::Move(tmp)
    }

    fn desugared_binop(
        &mut self,
        kind: TypeId,
        name: &str,
        return_type: Type,
        (l, l_ty): (&Meta<ast::Expr>, Type),
        (r, r_ty): (&Meta<ast::Expr>, Type),
    ) -> Value {
        let func_ref = self.find_method(kind, name);

        let l = self.expr(l);
        let l_ty = self.type_info.convert(&l_ty);
        let l = self.assign_to_var(l, l_ty);
        let r = self.expr(r);
        let r_ty = self.type_info.convert(&r_ty);
        let r = self.assign_to_var(r, r_ty);

        let return_type = self.type_info.convert(&return_type);
        let tmp = self.tmp(return_type);
        let mir_signature = ty::Signature {
            parameter_types: vec![l_ty, r_ty],
            return_type,
        };
        let val = self.call_runtime(
            func_ref,
            Vec::new(),
            mir_signature,
            vec![l, r],
        );
        self.do_assign(
            Place::new(tmp.clone(), return_type),
            return_type,
            val,
        );

        Value::Move(tmp)
    }

    fn call_runtime(
        &mut self,
        func_ref: RuntimeFunctionRef,
        vtables: Vec<TyRef>,
        mir_signature: ty::Signature,
        args: Vec<Var>,
    ) -> Value {
        for var in &args {
            self.remove_live_variable(var);
        }
        Value::CallRuntime {
            func_ref,
            args,
            mir_signature,
            vtables,
        }
    }

    fn if_else(
        &mut self,
        id: MetaId,
        condition: &Meta<ast::Expr>,
        then: &Meta<ast::Block>,
        r#else: &Option<Meta<ast::Block>>,
    ) -> Value {
        let examinee = self.expr(condition);
        let examinee = self.assign_to_var(examinee, TyRef::BOOL);

        let current_label = self.current_label();
        let lbl_cont = self.label_store.next(current_label);
        let lbl_then = self
            .label_store
            .wrap_internal(current_label, Identifier::from("if-then"));
        let lbl_else = self
            .label_store
            .wrap_internal(current_label, Identifier::from("if-else"));

        let branches = vec![(1, lbl_then)];

        self.emit_switch(
            examinee,
            branches,
            Some(if r#else.is_some() { lbl_else } else { lbl_cont }),
        );

        self.new_block(lbl_then);
        let op = self.block(then);

        let ty = self.type_info.type_of(id);
        let ty = self.type_info.convert(&ty);

        let res = self.undropped_tmp();
        self.emit_assign(Place::new(res.clone(), ty), ty, op);

        self.emit_jump(lbl_cont);

        if let Some(r#else) = r#else {
            self.new_block(lbl_else);
            let op = self.block(r#else);
            self.emit_assign(Place::new(res.clone(), ty), ty, op);
            self.emit_jump(lbl_cont);
        }
        self.new_block(lbl_cont);
        self.add_live_variable(res.clone(), ty);
        Value::Move(res)
    }

    fn r#while(
        &mut self,
        condition: &Meta<ast::Expr>,
        block: &Meta<ast::Block>,
    ) -> Value {
        let current_label = self.current_label();
        let lbl_cont = self.label_store.next(current_label);
        let lbl_condition = self.label_store.wrap_internal(
            current_label,
            Identifier::from("while-condition"),
        );
        let lbl_body = self
            .label_store
            .wrap_internal(current_label, Identifier::from("while-body"));

        self.emit_jump(lbl_condition);

        self.new_block(lbl_condition);

        let examinee = self.expr(condition);
        let examinee = self.assign_to_var(examinee, TyRef::BOOL);

        self.emit_switch(examinee, vec![(1, lbl_body)], Some(lbl_cont));

        self.loop_labels.push(LoopContext {
            stack: self.stack_slots.len(),
            break_lbl: lbl_cont,
            continue_lbl: lbl_condition,
        });

        self.new_block(lbl_body);
        let val = self.block(block);
        let _ = self.assign_to_var(val, TyRef::UNIT);
        self.emit_jump(lbl_condition);

        self.new_block(lbl_cont);
        self.loop_labels.pop();
        Value::Const(Literal::Unit, TyRef::UNIT)
    }

    fn r#for(
        &mut self,
        name: &Meta<Identifier>,
        expr: &Meta<ast::Expr>,
        body: &Meta<ast::Block>,
    ) -> Value {
        let lbl_current = self.current_label();
        let lbl_cont = self.label_store.next(lbl_current);

        // We will be creating the following blocks in pseudocode:
        //
        // lbl_current:
        //   ...
        //   idx = 0
        //   jump lbl_condition
        //
        // lbl_increment:
        //   idx += 1
        //   jump lbl_condition
        //
        // lbl_condition:
        //   opt_elem = list.get(idx);
        //   if some:
        //       jump lbl_body
        //   else:
        //       jump lbl_cont
        //
        // lbl_body:
        //   jump lbl_increment

        let lbl_increment = self
            .label_store
            .wrap_internal(lbl_current, Identifier::from("for-increment"));
        let lbl_condition = self
            .label_store
            .wrap_internal(lbl_current, Identifier::from("for-condition"));
        let lbl_body = self
            .label_store
            .wrap_internal(lbl_current, Identifier::from("for-body"));

        let elem_ty = self.type_info.type_of(name);
        let opt_elem_ty = Type::option(&elem_ty);

        let elem_ty = self.type_info.convert(&elem_ty);
        let opt_elem_ty = self.type_info.convert(&opt_elem_ty);

        let opt_elem_var = self.undropped_tmp();
        self.vars.push((opt_elem_var.clone(), opt_elem_ty));

        // This is the setup for the iteration. We evaluate the expression for
        // the list and set the index to 0.
        let list_ty = self.type_info.type_of(expr);
        let list_ty = self.type_info.convert(&list_ty);
        let list_value = self.expr(expr);
        let list_var = self.assign_to_var(list_value, list_ty);
        let index_var = self.assign_to_var(
            Value::Const(Literal::Integer(0, Some(IntType::U64)), TyRef::U64),
            TyRef::U64,
        );

        // We do not want to increment on the first iteration, so we jump to the condition.
        self.emit_jump(lbl_condition);

        // This block increments the index variable and jumps to the condition.
        {
            self.new_block(lbl_increment);
            let one_var = self.assign_to_var(
                Value::Const(
                    Literal::Integer(1, Some(IntType::U64)),
                    TyRef::U64,
                ),
                TyRef::U64,
            );
            let new_index = Value::BinOp {
                left: index_var.clone(),
                binop: ast::BinOp::Add,
                ty: TyRef::U64,
                right: one_var.clone(),
            };
            self.emit_assign(
                Place::new(index_var.clone(), TyRef::U64),
                TyRef::U64,
                new_index,
            );
            self.emit_jump(lbl_condition);
        }

        // This block gets the value at the given index and breaks out of the loop if the
        // result is None.
        {
            self.new_block(lbl_condition);

            let func_ref =
                self.find_method(TypeId::of::<ErasedList>(), "get");
            let new_list_var = self.assign_to_var(
                Value::Clone(Place::new(list_var, list_ty)),
                list_ty,
            );
            self.remove_live_variable(&new_list_var);
            let mir_signature = ty::Signature {
                parameter_types: vec![list_ty, TyRef::U64],
                return_type: opt_elem_ty,
            };
            self.emit(Instruction::Assign {
                to: Place::new(opt_elem_var.clone(), opt_elem_ty),
                ty: opt_elem_ty,
                value: Value::CallRuntime {
                    func_ref,
                    args: vec![new_list_var, index_var],
                    mir_signature,
                    vtables: Vec::new(),
                },
            });

            let discriminant = self.undropped_tmp();
            self.emit_assign(
                Place::new(discriminant.clone(), TyRef::U8),
                TyRef::U8,
                Value::Discriminant(opt_elem_var.clone()),
            );
            self.emit_switch(
                discriminant,
                vec![(0, lbl_body)],
                Some(lbl_cont),
            );
        }

        self.loop_labels.push(LoopContext {
            stack: self.stack_slots.len(),
            break_lbl: lbl_cont,
            continue_lbl: lbl_increment,
        });

        self.new_block(lbl_body);
        self.stack_slots.push(Vec::new());
        let resolved_name = self.type_info.resolved_name(name);
        let elem_var = Var {
            scope: resolved_name.scope,
            kind: VarKind::Explicit(resolved_name.ident),
        };
        self.vars.push((elem_var.clone(), elem_ty));

        let slot = self.stack_slots.last_mut().unwrap();

        slot.push((opt_elem_var.clone(), opt_elem_ty));
        slot.push((elem_var.clone(), elem_ty));

        self.do_assign(
            Place::new(elem_var, elem_ty),
            elem_ty,
            // This clone is unfortunate, but the best that the IR currently allows.
            // This could become a move in the future.
            Value::Clone(Place {
                var: opt_elem_var,
                root_ty: opt_elem_ty,
                projection: vec![Projection::VariantField("Some".into(), 0)],
            }),
        );

        let val = self.block(body);
        let _ = self.assign_to_var(val, TyRef::UNIT);

        let to_drop = self.stack_slots.pop().unwrap();
        for (var, ty) in to_drop.into_iter().rev() {
            self.emit_drop(Place::new(var, ty), ty);
        }

        self.emit_jump(lbl_increment);

        self.new_block(lbl_cont);

        self.loop_labels.pop();

        Value::Const(Literal::Unit, TyRef::UNIT)
    }

    fn path_value(&mut self, path_value: &PathValue) -> Value {
        let PathValue {
            name,
            kind,
            root_ty,
            fields,
        } = path_value;

        let root_ty = self.type_info.convert(root_ty);
        match kind {
            ValueKind::Local => {
                let var = Var {
                    scope: name.scope,
                    kind: VarKind::Explicit(name.ident),
                };

                let projection =
                    fields.iter().map(|f| Projection::Field(f.0)).collect();

                Value::Clone(Place {
                    var,
                    root_ty,
                    projection,
                })
            }
            ValueKind::Constant => {
                let constant = Value::Constant(*name, root_ty);
                if fields.is_empty() {
                    return constant;
                }

                // Constants have no place to project from, so clone into variable
                let var = self.assign_to_var(constant, root_ty);
                let projection =
                    fields.iter().map(|f| Projection::Field(f.0)).collect();

                Value::Clone(Place {
                    var,
                    root_ty,
                    projection,
                })
            }
            ValueKind::Context(x) => Value::Context(*x),
        }
    }

    fn add_live_variable(&mut self, var: Var, ty: TyRef) {
        self.vars.push((var.clone(), ty));
        self.stack_slots.last_mut().unwrap().push((var, ty));
    }

    fn remove_live_variable(&mut self, var: &Var) -> TyRef {
        let slot = self.stack_slots.last_mut().unwrap();
        if let Some(i) = slot.iter().position(|v| &v.0 == var) {
            slot.remove(i).1
        } else {
            let printer = IrPrinter {
                type_info: self.type_info,
                label_store: self.label_store,
                scope: ScopeRef::GLOBAL,
            };
            let var = var.print(&printer);
            ice!("Variable wasn't live: {var:?}")
        }
    }

    fn numeric_type_id(&mut self, ty: &Type) -> TypeId {
        if let Some((kind, size)) = self.type_info.get_int_type(ty) {
            return match (kind, size) {
                (IntKind::Unsigned, IntSize::I8) => TypeId::of::<u8>(),
                (IntKind::Unsigned, IntSize::I16) => TypeId::of::<u16>(),
                (IntKind::Unsigned, IntSize::I32) => TypeId::of::<u32>(),
                (IntKind::Unsigned, IntSize::I64) => TypeId::of::<u64>(),
                (IntKind::Signed, IntSize::I8) => TypeId::of::<i8>(),
                (IntKind::Signed, IntSize::I16) => TypeId::of::<i16>(),
                (IntKind::Signed, IntSize::I32) => TypeId::of::<i32>(),
                (IntKind::Signed, IntSize::I64) => TypeId::of::<i64>(),
            };
        }
        match self.type_info.get_float_type(ty) {
            Some(FloatSize::F32) => TypeId::of::<f32>(),
            Some(FloatSize::F64) => TypeId::of::<f64>(),
            None => ice!("** on non-numeric type"),
        }
    }

    fn find_method(
        &self,
        type_id: TypeId,
        ident: &str,
    ) -> RuntimeFunctionRef {
        let ty = self
            .runtime
            .types()
            .iter()
            .find(|t| t.type_id() == type_id)
            .unwrap();

        let name = ty.name();

        let scope = self
            .type_info
            .scope_graph
            .get_declaration(name)
            .scope
            .unwrap();

        let dec = self.type_info.scope_graph.get_declaration(ResolvedName {
            scope,
            ident: ident.into(),
        });

        let DeclarationKind::Method(Some(f)) = dec.kind else {
            ice!();
        };

        let FunctionDefinition::Runtime(r) = f.definition else {
            ice!();
        };

        r
    }

    fn do_assign(&mut self, to: Place, ty: TyRef, val: Value) {
        if let Value::Move(var) = &val {
            self.remove_live_variable(var);
        }
        self.emit_assign(to, ty, val);
    }

    fn f_string(&mut self, parts: &[Meta<ast::FStringPart>]) -> Value {
        let make_string = |s: String| -> Value {
            Value::Const(Literal::String(s), TyRef::STRING)
        };

        let string_val = make_string("".into());
        let string = self.assign_to_var(string_val, TyRef::STRING);

        let type_id = TypeId::of::<crate::value::RotoString>();
        let func_ref = self.find_method(type_id, "append");

        for part in parts {
            let id = part.id;
            let new_string = match &part.node {
                ast::FStringPart::String(s) => make_string(s.clone()),
                ast::FStringPart::Expr(expr) => {
                    let val = self.expr(expr);
                    let ty = self.type_info.type_of(expr);

                    // Get the function that the type checker determined we
                    // should call, this will be the `to_string` method on
                    // the type.
                    let func = self.type_info.function(id).clone();
                    self.normalized_function_call(&func, Some((val, ty)), &[])
                }
            };

            let new_string = self.assign_to_var(new_string, TyRef::STRING);

            let mir_signature = ty::Signature {
                parameter_types: vec![TyRef::STRING, TyRef::STRING],
                return_type: TyRef::STRING,
            };

            let val = self.call_runtime(
                func_ref,
                Vec::new(),
                mir_signature,
                vec![string.clone(), new_string],
            );

            self.stack_slots
                .last_mut()
                .unwrap()
                .push((string.clone(), TyRef::STRING));
            self.do_assign(
                Place::new(string.clone(), TyRef::STRING),
                TyRef::STRING,
                val,
            );
        }

        Value::Move(string)
    }
}

impl Lowerer<'_> {
    fn emit(&mut self, instruction: Instruction) {
        self.blocks
            .last_mut()
            .unwrap()
            .instructions
            .push(instruction)
    }

    fn emit_assign(&mut self, to: Place, ty: TyRef, value: Value) {
        self.emit(Instruction::Assign { to, ty, value });
    }

    fn emit_set_discriminant(
        &mut self,
        to: Var,
        ty: TyRef,
        variant: Identifier,
    ) {
        self.emit(Instruction::SetDiscriminant { to, ty, variant })
    }

    fn emit_return(&mut self, value: Var) {
        self.emit(Instruction::Return { var: value });
    }

    fn emit_jump(&mut self, label_ref: LabelRef) {
        self.emit(Instruction::Jump(label_ref))
    }

    fn emit_switch(
        &mut self,
        examinee: Var,
        branches: Vec<(usize, LabelRef)>,
        default: Option<LabelRef>,
    ) {
        self.emit(Instruction::Switch {
            examinee,
            branches,
            default,
        })
    }

    fn emit_drop(&mut self, val: Place, ty: TyRef) {
        self.emit(Instruction::Drop { val, ty })
    }
}
