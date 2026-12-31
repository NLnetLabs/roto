//! Type checking of expressions

use std::{borrow::Borrow, collections::HashSet};

use crate::{
    ast::{self, Identifier, Pattern, TypeExpr},
    ice,
    parser::meta::{Meta, MetaId},
    typechecker::{
        Obligation,
        scope::DeclarationKind,
        types::{MustBeSigned, Primitive},
    },
};

use super::{
    TypeChecker, TypeResult,
    scope::{
        Declaration, ResolvedName, ScopeRef, ScopeType, TypeOrStub, ValueKind,
    },
    types::{
        EnumVariant, Function, FunctionDefinition, Signature, Type,
        TypeDefinition, TypeName,
    },
};

/// The context for type checking expressions
#[derive(Clone)]
pub struct Context {
    /// The type that this expression is expected to have and
    pub expected_type: Type,

    /// The type that the current function should return.
    pub function_return_type: Option<Type>,

    /// The name of the item we are currently in
    pub item: ResolvedName,

    /// Whether we are currently in a loop
    ///
    /// This allows `break` and `continue`.
    pub in_loop: bool,
}

impl Context {
    /// Create a new context with the expected type set to the passed type
    fn with_type(&self, t: impl Borrow<Type>) -> Self {
        Context {
            expected_type: t.borrow().clone(),
            ..self.clone()
        }
    }
}

#[derive(Clone)]
pub(crate) enum ResolvedPath {
    /// The path referenced a free function
    Function {
        name: ResolvedName,
        definition: FunctionDefinition,
        signature: Signature,
    },
    /// The path referenced a method
    Method {
        value: PathValue,
        name: ResolvedName,
        definition: FunctionDefinition,
        signature: Signature,
    },
    /// The path referenced a value
    ///
    /// A value can be a local variable, constant or context.
    Value(PathValue),
    /// The path referenced an enum constructor
    EnumConstructor {
        ty: TypeDefinition,
        variant: EnumVariant,
    },
}

#[derive(Clone)]
pub struct PathValue {
    pub name: ResolvedName,
    pub kind: ValueKind,
    pub root_ty: Type,
    pub fields: Vec<(Identifier, Type)>,
}

impl PathValue {
    pub fn final_type(&self) -> &Type {
        self.fields.last().map_or(&self.root_ty, |(_, ty)| ty)
    }
}

impl TypeChecker {
    /// Type check a block
    pub fn block(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        block: &Meta<ast::Block>,
    ) -> TypeResult<bool> {
        let mut diverged = false;

        let mut flat_paths = Vec::new();
        for stmt in &block.stmts {
            if let ast::Stmt::Import(path) = &**stmt {
                Self::flatten_import_paths(&mut flat_paths, path);
            }
        }
        self.imports(scope, flat_paths)?;

        for stmt in &block.stmts {
            // TODO: emit message for diverging statements
            diverged |= self.stmt(scope, ctx, stmt)?;
        }

        let Some(expr) = &block.last else {
            if !diverged {
                self.unify(
                    &ctx.expected_type,
                    &Type::unit(),
                    block.id,
                    None,
                )?;
            }
            self.type_info.expr_types.insert(block.id, Type::unit());
            self.type_info.diverges.insert(block.id, diverged);
            return Ok(diverged);
        };

        // TODO: emit message for diverging statements
        diverged |= self.expr(scope, ctx, expr)?;

        // Store the same type info on the block as on the expression
        let ty = &self.type_info.expr_types[&expr.id];
        self.type_info.expr_types.insert(block.id, ty.clone());
        self.type_info.diverges.insert(block.id, diverged);

        Ok(diverged)
    }

    pub fn stmt(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        stmt: &Meta<ast::Stmt>,
    ) -> TypeResult<bool> {
        match &stmt.node {
            ast::Stmt::Import(_) => {
                // do nothing: already resolved
                Ok(false)
            }
            ast::Stmt::Let(ident, ty, expr) => {
                let ty = if let Some(ty) = ty {
                    self.evaluate_type_expr(scope, ty)?
                } else {
                    self.fresh_var()
                };
                let ctx = ctx.with_type(&ty);
                let diverges = self.expr(scope, &ctx, expr)?;
                let ty = self.resolve_type(&ty);
                self.insert_var(scope, ident.clone(), ty)?;
                Ok(diverges)
            }
            ast::Stmt::Expr(expr) => {
                let var = self.fresh_var();
                let ctx = ctx.with_type(&var);
                self.expr(scope, &ctx, expr)
            }
        }
    }

    pub fn expr(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        expr: &Meta<ast::Expr>,
    ) -> TypeResult<bool> {
        use ast::Expr::*;
        let id = expr.id;

        // Store the type for use in the lowering step
        self.type_info
            .expr_types
            .insert(id, ctx.expected_type.clone());

        match &expr.node {
            Continue => {
                if !ctx.in_loop {
                    return Err(self.error_continue_outside_loop(expr));
                }
                Ok(true)
            }
            Break => {
                if !ctx.in_loop {
                    return Err(self.error_break_outside_loop(expr));
                }
                Ok(true)
            }
            Return(kind, e) => {
                let Some(ret) = &ctx.function_return_type else {
                    return Err(
                        self.error_cannot_diverge_here(kind.str(), expr)
                    );
                };

                self.unify(&ctx.expected_type, &Type::Never, id, None)?;

                let expected_type = match kind {
                    ast::ReturnKind::Return => ret.clone(),
                    ast::ReturnKind::Accept => {
                        let a_ty = self.fresh_var();
                        let b_ty = self.fresh_var();
                        let ty = Type::verdict(&a_ty, b_ty);
                        self.unify(ret, &ty, id, None)?;
                        self.resolve_type(&a_ty)
                    }
                    ast::ReturnKind::Reject => {
                        let a_ty = self.fresh_var();
                        let r_ty = self.fresh_var();
                        let ty = Type::verdict(a_ty, &r_ty);
                        self.unify(ret, &ty, id, None)?;
                        self.resolve_type(&r_ty)
                    }
                };

                if let Some(e) = e {
                    self.expr(
                        scope,
                        &ctx.with_type(expected_type.clone()),
                        e,
                    )?;
                } else {
                    self.unify(&expected_type, &Type::unit(), id, None)?;
                }

                Ok(true)
            }
            Parentheses(inner) => self.expr(scope, ctx, inner),
            Literal(l) => self.literal(ctx, l),
            Block(b) => {
                let idx = self.block_counter;
                self.block_counter += 1;
                let block_scope = self
                    .type_info
                    .scope_graph
                    .wrap(scope, ScopeType::Block(idx));
                self.block(block_scope, ctx, b)
            }
            Match(m) => self.match_expr(scope, ctx, m),
            FunctionCall(e, args) => match &e.node {
                ast::Expr::Path(p) => {
                    self.path_function_call(scope, ctx, id, p, None, args)
                }
                ast::Expr::Access(e, name) => {
                    let ty = self.fresh_var();
                    let mut diverges =
                        self.expr(scope, &ctx.with_type(&ty), e)?;
                    diverges |=
                        self.method_call(scope, ctx, id, ty, name, args)?;
                    Ok(diverges)
                }
                _ => Err(self.error_simple(
                    "arbitrary function expressions are not supported yet"
                        .to_string(),
                    "cannot be called".to_string(),
                    e.id,
                )),
            },
            Access(e, field) => {
                let ty = self.fresh_var();
                let diverges = self.expr(scope, &ctx.with_type(&ty), e)?;
                let ty = self.resolve_type(&ty);
                let ty = self.access_field(&ty, field)?;
                self.unify(&ctx.expected_type, &ty, field.id, None)?;
                Ok(diverges)
            }
            AccessTuple(e, field_idx) => {
                let ty = self.fresh_var();
                let diverges = self.expr(scope, &ctx.with_type(&ty), e)?;
                let ty = self.resolve_type(&ty);
                let Type::Tuple(fields) = &ty else {
                    return Err(self
                        .error_does_not_have_fields(&ty, scope, field_idx));
                };
                let Some(field_ty) = fields.get(**field_idx) else {
                    return Err(self.error_no_such_numeric_field(
                        fields, scope, field_idx,
                    ));
                };
                self.unify(&ctx.expected_type, field_ty, field_idx.id, None)?;
                Ok(diverges)
            }
            Assign(p, e) => {
                self.unify(&ctx.expected_type, &Type::unit(), id, None)?;

                let resolved_path =
                    self.resolve_expression_path(scope, ctx, p)?;
                self.type_info
                    .path_kinds
                    .insert(p.id, resolved_path.clone());
                let ResolvedPath::Value(path_value) = resolved_path else {
                    return Err(
                        self.error_cannot_assign_to_this_expression(p)
                    );
                };
                if let ValueKind::Constant = path_value.kind {
                    return Err(self.error_cannot_assign_to_constant(
                        p,
                        path_value.name.ident,
                    ));
                }

                let ty = path_value.final_type();
                let ctx = ctx.with_type(ty);
                let diverges = self.expr(scope, &ctx, e)?;
                Ok(diverges)
            }
            CompoundAssign(c) => {
                self.unify(&ctx.expected_type, &Type::unit(), id, None)?;

                let resolved_path =
                    self.resolve_expression_path(scope, ctx, &c.path)?;
                self.type_info
                    .path_kinds
                    .insert(c.path.id, resolved_path.clone());
                let ResolvedPath::Value(path_value) = resolved_path else {
                    return Err(
                        self.error_cannot_assign_to_this_expression(&c.path)
                    );
                };
                if let ValueKind::Constant = path_value.kind {
                    return Err(self.error_cannot_assign_to_constant(
                        &c.path,
                        path_value.name.ident,
                    ));
                }

                let ty = path_value.final_type();
                let ctx = ctx.with_type(ty);

                let op = match c.op.node {
                    ast::CompoundAssignOp::Add => ast::BinOp::Add,
                    ast::CompoundAssignOp::Sub => ast::BinOp::Sub,
                    ast::CompoundAssignOp::Mul => ast::BinOp::Mul,
                    ast::CompoundAssignOp::Div => ast::BinOp::Div,
                    ast::CompoundAssignOp::Mod => ast::BinOp::Mod,
                };
                let left = Meta {
                    id: c.path_expr_id,
                    node: ast::Expr::Path(c.path.clone()),
                };
                let diverges =
                    self.binop(scope, &ctx, &op, c.binop_id, &left, &c.expr)?;

                self.type_info.expr_types.insert(c.binop_id, ty.clone());
                Ok(diverges)
            }
            Path(p) => {
                let last_ident = p.idents.last().unwrap();
                let resolved_path =
                    self.resolve_expression_path(scope, ctx, p)?;
                self.type_info
                    .path_kinds
                    .insert(p.id, resolved_path.clone());

                let ty = match resolved_path {
                    ResolvedPath::Value(PathValue {
                        name: _,
                        kind: _,
                        root_ty: ty,
                        fields,
                    }) => {
                        if let Some(f) = fields.last() {
                            f.1.clone()
                        } else {
                            ty
                        }
                    }
                    ResolvedPath::EnumConstructor { ty, variant } => {
                        if !variant.fields.is_empty() {
                            return Err(self.error_simple(
                                format!(
                                    "enum variant {} requires arguments",
                                    variant.name
                                ),
                                "requires arguments".to_string(),
                                last_ident.id,
                            ));
                        }
                        ty.instantiate(|| self.fresh_var())
                    }
                    _ => {
                        return Err(self.error_expected_value_path(
                            last_ident,
                            &resolved_path,
                        ));
                    }
                };

                self.type_info.expr_types.insert(p.id, ty.clone());
                self.unify(&ctx.expected_type, &ty, last_ident.id, None)?;
                Ok(false)
            }
            Pipe(pipe) => self.path_function_call(
                scope,
                ctx,
                id,
                &pipe.function,
                Some(&pipe.input),
                pipe.args_slice(),
            ),
            Record(record) => {
                let field_types: Vec<_> = record
                    .fields
                    .iter()
                    .map(|field| (field.name.clone(), self.fresh_var()))
                    .collect();
                let rec = self.fresh_record(field_types.clone());
                self.unify(&ctx.expected_type, &rec, id, None)?;

                self.record_fields(scope, ctx, field_types, record, id)
            }
            Tuple(items) => {
                let field_types: Vec<_> =
                    items.iter().map(|_| self.fresh_var()).collect();
                let ty = Type::Tuple(field_types.clone());

                self.unify(&ctx.expected_type, &ty, id, None)?;

                let mut diverges = false;
                for (item_expr, item_ty) in items.iter().zip(field_types) {
                    let ctx = ctx.with_type(item_ty);
                    diverges |= self.expr(scope, &ctx, item_expr)?;
                }

                Ok(diverges)
            }
            TypedRecord(path, record) => {
                let mut idents = path.idents.iter();
                let (ident, declaration) =
                    self.resolve_module_part_of_path(scope, &mut idents)?;

                let DeclarationKind::Type(TypeOrStub::Type(type_def)) =
                    &declaration.kind
                else {
                    return Err(self.error_simple(
                        format!(
                            "Expected a record type, but found `{ident}`"
                        ),
                        "not a record type",
                        ident.id,
                    ));
                };

                let ty = type_def.instantiate(|| self.fresh_var());
                let Type::Name(type_name) = &ty else { ice!() };
                let Some(instantiated_fields) =
                    type_def.record_fields(&type_name.arguments)
                else {
                    return Err(self.error_simple(
                        format!(
                            "Expected a record type, but found `{ident}`"
                        ),
                        "not a record type",
                        ident.id,
                    ));
                };

                let diverges = self.record_fields(
                    scope,
                    ctx,
                    instantiated_fields,
                    record,
                    id,
                )?;

                self.unify(&ctx.expected_type, &ty, id, None)?;

                Ok(diverges)
            }
            List(es) => {
                let var = self.fresh_var();
                let ty = Type::list(&var);
                self.unify(&ctx.expected_type, &ty, id, None)?;

                let mut diverges = false;
                let ctx = ctx.with_type(var);

                for e in es {
                    diverges |= self.expr(scope, &ctx, e)?;
                }

                Ok(diverges)
            }
            Not(e) => {
                self.unify(&ctx.expected_type, &Type::bool(), id, None)?;
                self.expr(scope, &ctx.with_type(Type::bool()), e)
            }
            Negate(e) => {
                let operand_ty = self.fresh_var();
                let new_ctx = ctx.with_type(operand_ty.clone());

                let mut diverges = false;
                diverges |= self.expr(scope, &new_ctx, e)?;

                let operand_ty = self.type_info.resolve(&operand_ty);
                if let Type::Name(name) = &operand_ty {
                    let def = self.type_info.resolve_type_name(name.name);
                    let is_unsigned = matches!(
                        def,
                        TypeDefinition::Primitive(Primitive::Int(
                            crate::typechecker::types::IntKind::Unsigned,
                            _
                        ))
                    );
                    if is_unsigned {
                        return Err(self.error_simple(
                            "cannot apply `-` to unsigned integer type",
                            "cannot apply `-`",
                            id,
                        ));
                    }
                }

                if self.type_info.is_numeric_type(&operand_ty) {
                    // If we get an int var, we need to store the fact that this
                    // var must be signed so that we can give an error if this
                    // is later unified with an unsigned integer.
                    if let Type::IntVar(i, MustBeSigned::No) = &operand_ty {
                        self.type_info
                            .unionfind
                            .set(*i, Type::IntVar(*i, MustBeSigned::Yes));
                    }
                    self.unify(&ctx.expected_type, &operand_ty, id, None)?;
                    Ok(diverges)
                } else {
                    Err(self.error_expected_numeric_value(e, &operand_ty))
                }
            }
            BinOp(left, op, right) => {
                self.binop(scope, ctx, op, id, left, right)
            }
            IfElse(c, t, e) => {
                self.expr(scope, &ctx.with_type(Type::bool()), c)?;

                let idx = self.if_else_counter;
                self.if_else_counter += 1;

                if let Some(e) = e {
                    // An if-else statement diverges if _both_ of its branches
                    // diverge.
                    let mut diverges = true;
                    let then_scope = self
                        .type_info
                        .scope_graph
                        .wrap(scope, ScopeType::Then(idx));
                    diverges &= self.block(then_scope, ctx, t)?;
                    let else_scope = self
                        .type_info
                        .scope_graph
                        .wrap(scope, ScopeType::Else(idx));
                    diverges &= self.block(else_scope, ctx, e)?;

                    // Record divergence so that we can omit the
                    // block after the if-else while lowering
                    self.type_info.diverges.insert(id, diverges);
                    Ok(diverges)
                } else {
                    self.unify(&ctx.expected_type, &Type::unit(), id, None)?;

                    // An if without else does not always diverge, because
                    // the condition could be false
                    let then_scope = self
                        .type_info
                        .scope_graph
                        .wrap(scope, ScopeType::Then(idx));
                    let _ = self.block(
                        then_scope,
                        &ctx.with_type(Type::unit()),
                        t,
                    )?;
                    self.type_info.diverges.insert(id, false);
                    Ok(false)
                }
            }
            While(c, b) => {
                let diverges =
                    self.expr(scope, &ctx.with_type(Type::bool()), c)?;

                let idx = self.while_counter;
                self.while_counter += 1;

                self.unify(&ctx.expected_type, &Type::unit(), id, None)?;
                let body_scope = self
                    .type_info
                    .scope_graph
                    .wrap(scope, ScopeType::WhileBody(idx));

                let mut body_ctx = ctx.with_type(Type::unit());
                body_ctx.in_loop = true;
                let _ = self.block(body_scope, &body_ctx, b)?;
                self.type_info.diverges.insert(id, diverges);

                Ok(diverges)
            }
            For(name, e, b) => {
                let element_ty = self.fresh_var();
                let list_ty = Type::list(&element_ty);

                let diverges =
                    self.expr(scope, &ctx.with_type(list_ty), e)?;

                let idx = self.for_counter;
                self.for_counter += 1;

                self.unify(&ctx.expected_type, &Type::unit(), id, None)?;

                let body_scope = self
                    .type_info
                    .scope_graph
                    .wrap(scope, ScopeType::ForBody(idx));

                self.insert_var(body_scope, name.clone(), element_ty)?;

                let mut body_ctx = ctx.with_type(Type::unit());
                body_ctx.in_loop = true;
                let _ = self.block(body_scope, &body_ctx, b)?;
                self.type_info.diverges.insert(id, diverges);

                Ok(diverges)
            }
            QuestionMark(expr) => {
                let opt_ty = Type::option(ctx.expected_type.clone());
                let diverges =
                    self.expr(scope, &ctx.with_type(opt_ty), expr)?;
                let Some(ret_ty) = &ctx.function_return_type else {
                    return Err(self.error_simple("can only use `?` in function returning an optional value", "cannot use `?` here", id));
                };
                let Type::Name(type_name) = self.type_info.resolve(ret_ty)
                else {
                    return Err(self.error_simple("can only use `?` in function returning an optional value", "cannot use `?` here", id));
                };
                if (type_name.name
                    != ResolvedName {
                        scope: ScopeRef::STD,
                        ident: "Option".into(),
                    })
                {
                    return Err(self.error_simple("can only use `?` in function returning an optional value", "cannot use `?` here", id));
                }
                Ok(diverges)
            }
            FString(parts) => {
                // An f-string always has the type string
                self.unify(&ctx.expected_type, &Type::string(), id, None)?;

                let mut diverges = false;
                for part in parts {
                    match &part.node {
                        ast::FStringPart::String(_) => {
                            // always ok!
                        }
                        ast::FStringPart::Expr(expr) => {
                            // Each f-string part can be of any type
                            let ty = self.fresh_var();
                            let ctx = ctx.with_type(ty.clone());
                            diverges |= self.expr(scope, &ctx, expr)?;

                            // But that type needs a `to_string` method, which
                            // we are going to try to resolve later.
                            self.obligations.push(
                                Obligation::ResolveMethod {
                                    id: part.id,
                                    receiver: ty.clone(),
                                    ident: "to_string".into(),
                                    parameter_types: vec![ty.clone()],
                                    return_type: Type::string(),
                                },
                            );
                        }
                    }
                }

                Ok(diverges)
            }
        }
    }

    fn literal(
        &mut self,
        ctx: &Context,
        lit: &Meta<ast::Literal>,
    ) -> TypeResult<bool> {
        use ast::Literal::*;
        let span = lit.id;

        let t = match &lit.node {
            String(_) => Type::string(),
            Char(_) => Type::char(),
            Asn(_) => Type::asn(),
            IpAddress(_) => Type::ip_addr(),
            Bool(_) => Type::bool(),
            Integer(_, Some(ty)) => {
                let ident = match ty {
                    ast::IntType::I8 => "i8",
                    ast::IntType::I16 => "i16",
                    ast::IntType::I32 => "i32",
                    ast::IntType::I64 => "i64",
                    ast::IntType::U8 => "u8",
                    ast::IntType::U16 => "u16",
                    ast::IntType::U32 => "u32",
                    ast::IntType::U64 => "u64",
                };
                Type::named(ident, Vec::new())
            }
            Integer(_, None) => self.fresh_int(),
            Float(_, Some(ty)) => {
                let ident = match ty {
                    ast::FloatType::F32 => "f32",
                    ast::FloatType::F64 => "f64",
                };
                Type::named(ident, Vec::new())
            }
            Float(_, None) => self.fresh_float(),
            Unit => Type::unit(),
        };

        self.unify(&ctx.expected_type, &t, span, None)?;
        Ok(false)
    }

    fn match_expr(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        mat: &Meta<ast::Match>,
    ) -> TypeResult<bool> {
        let span = mat.id;
        let ast::Match { expr, arms } = &mat.node;

        let diverges;

        let t_expr = {
            let examinee_type = self.fresh_var();
            let ctx = ctx.with_type(&examinee_type);
            diverges = self.expr(scope, &ctx, expr)?;
            self.resolve_type(&examinee_type)
        };

        if diverges {
            return Err(self.error_simple(
                "condition in `match` is not allowed to diverge",
                "never evaluates to a value",
                expr.id,
            ));
        }

        let Type::Name(type_name) = &t_expr else {
            return Err(self.error_can_only_match_on_enum(&t_expr, expr.id));
        };

        let type_def = self.type_info.resolve_type_name(type_name.name);
        let Some(variants) = type_def.match_patterns(&type_name.arguments)
        else {
            return Err(self.error_can_only_match_on_enum(&t_expr, expr.id));
        };

        // We'll keep track of used variants to do some basic
        // exhaustiveness checking.
        let mut used_variants = Vec::new();

        // Match diverges if all its branches diverge
        let mut arms_diverge = true;

        // Whether there is a default arm present (with '_')
        let mut default_arm = false;

        let match_id = self.match_counter;
        self.match_counter += 1;

        for arm in &arms.node {
            let ast::MatchArm {
                pattern,
                guard,
                body,
            } = &**arm;
            // Anything after default is unreachable
            if default_arm {
                return Err(self.error_unreachable_expression(body));
            }

            match &pattern.node {
                Pattern::Underscore => {
                    let arm_scope = self
                        .type_info
                        .scope_graph
                        .wrap(scope, ScopeType::MatchArm(match_id, None));

                    if let Some(guard) = guard {
                        let ctx = ctx.with_type(Type::bool());
                        self.expr(arm_scope, &ctx, guard)?;
                    } else {
                        default_arm = true;
                    }

                    arms_diverge &= self.expr(arm_scope, ctx, body)?;
                    continue;
                }
                Pattern::EnumVariant {
                    variant,
                    fields: data_field,
                } => {
                    let Some(idx) =
                        variants.iter().position(|v| v.name == variant.node)
                    else {
                        return Err(self
                            .error_variant_does_not_exist(variant, &t_expr));
                    };

                    let variant_already_used =
                        used_variants.contains(&variant.node);
                    if variant_already_used {
                        println!(
                            "WARNING: Variant occurs multiple times in match! This arm is unreachable"
                        )
                    }

                    let field_types = &variants[idx].fields;
                    let arm_scope = self.type_info.scope_graph.wrap(
                        scope,
                        ScopeType::MatchArm(match_id, Some(idx)),
                    );

                    match (field_types.as_slice(), data_field) {
                        ([], None) => {} // ok!
                        ([], Some(_)) => {
                            return Err(self
                                .error_variant_does_not_have_fields(
                                    variant, &t_expr,
                                ));
                        }
                        (field_types, Some(fields)) => {
                            if field_types.len() != fields.len() {
                                return Err(self
                                    .error_number_of_arguments_dont_match(
                                        "pattern",
                                        variant,
                                        field_types.len(),
                                        fields.len(),
                                    ));
                            }
                            for (ty, field) in
                                field_types.iter().zip(&fields.node)
                            {
                                self.insert_var(
                                    arm_scope,
                                    field.clone(),
                                    ty,
                                )?;
                            }
                        }
                        (_field_types, None) => {
                            return Err(self
                                .error_need_arguments_on_pattern(
                                    variant, &t_expr,
                                ));
                        }
                    }

                    if let Some(guard) = guard {
                        let ctx = ctx.with_type(Type::bool());
                        self.expr(arm_scope, &ctx, guard)?;
                    } else if !variant_already_used {
                        // If there is a guard we don't mark the variant as used,
                        // because the guard could evaluate to false and hence the
                        // variant _should_ actually be used again.
                        used_variants.push(variant.node);
                    }

                    arms_diverge &= self.expr(arm_scope, ctx, body)?;
                }
            }
        }

        if !default_arm && used_variants.len() < variants.len() {
            let mut missing_variants = Vec::new();
            for v in variants {
                let v = v.name;
                if !used_variants.contains(&v) {
                    missing_variants.push(v);
                }
            }
            return Err(
                self.error_nonexhaustive_match(span, &missing_variants)
            );
        }

        Ok(arms_diverge)
    }

    fn binop(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        op: &ast::BinOp,
        span: MetaId,
        left: &Meta<ast::Expr>,
        right: &Meta<ast::Expr>,
    ) -> TypeResult<bool> {
        use ast::BinOp::*;

        // There's a special case: constructing prefixes with `/`
        // We do a conservative check on the left hand side to see if it
        // could be an ip address. This (hopefully) does not conflict with the
        // integer implementation later.
        if let Div = op {
            let var = self.fresh_var();
            let ctx_left = ctx.with_type(var.clone());

            let mut diverges = false;
            diverges |= self.expr(scope, &ctx_left, left)?;

            let resolved = self.resolve_type(&var);

            if Type::ip_addr() == resolved {
                let ctx_right = ctx.with_type(Type::u8());
                diverges |= self.expr(scope, &ctx_right, right)?;

                self.unify(&ctx.expected_type, &Type::prefix(), span, None)?;

                let function = self
                    .get_function_in_type(
                        ResolvedName {
                            scope: ScopeRef::STD,
                            ident: "Prefix".into(),
                        },
                        "new".into(),
                    )
                    .unwrap();

                self.type_info.function_calls.insert(span, function);
                return Ok(diverges);
            }
        };

        if let Add = op {
            let var = self.fresh_var();
            let ctx_new = ctx.with_type(var.clone());

            let mut diverges = false;
            diverges |= self.expr(scope, &ctx_new, left)?;

            let resolved = self.resolve_type(&var);

            if Type::string() == resolved {
                diverges |= self.expr(scope, &ctx_new, right)?;

                self.unify(&ctx.expected_type, &Type::string(), span, None)?;

                let function = self
                    .get_function_in_type(
                        ResolvedName {
                            scope: ScopeRef::STD,
                            ident: "String".into(),
                        },
                        "append".into(),
                    )
                    .unwrap();
                self.type_info.function_calls.insert(span, function);
                return Ok(diverges);
            }

            if let Type::Name(n) = resolved {
                let list_name = ResolvedName {
                    scope: ScopeRef::STD,
                    ident: "List".into(),
                };

                if n.name == list_name {
                    diverges |= self.expr(scope, &ctx_new, right)?;

                    self.unify(&ctx.expected_type, &var, span, None)?;

                    let function = self
                        .get_function_in_type(
                            ResolvedName {
                                scope: ScopeRef::STD,
                                ident: "List".into(),
                            },
                            "concat".into(),
                        )
                        .unwrap();
                    self.type_info.function_calls.insert(span, function);
                    return Ok(diverges);
                }
            }
        }

        match op {
            And | Or => {
                self.unify(&ctx.expected_type, &Type::bool(), span, None)?;

                let ctx = ctx.with_type(Type::bool());

                let mut diverges = false;
                diverges |= self.expr(scope, &ctx, left)?;
                diverges |= self.expr(scope, &ctx, right)?;
                Ok(diverges)
            }
            Lt | Le | Gt | Ge => {
                self.unify(&ctx.expected_type, &Type::bool(), span, None)?;

                let ty = self.fresh_var();
                let ctx = ctx.with_type(ty.clone());

                let mut diverges = false;
                diverges |= self.expr(scope, &ctx, left)?;
                if self.type_info.is_numeric_type(&ty) {
                    diverges |= self.expr(scope, &ctx, right)?;
                    Ok(diverges)
                } else {
                    Err(self.error_expected_numeric_value(left, &ty))
                }
            }
            Eq | Ne => {
                self.unify(&ctx.expected_type, &Type::bool(), span, None)?;
                let ctx = ctx.with_type(self.fresh_var());

                let mut diverges = false;
                diverges |= self.expr(scope, &ctx, left)?;
                diverges |= self.expr(scope, &ctx, right)?;

                Ok(diverges)
            }
            Add | Sub | Mul | Div => {
                let operand_ty = self.fresh_var();
                let new_ctx = ctx.with_type(operand_ty.clone());

                let mut diverges = false;
                diverges |= self.expr(scope, &new_ctx, left)?;

                if self.type_info.is_numeric_type(&operand_ty) {
                    diverges |= self.expr(scope, &new_ctx, right)?;

                    self.unify(&ctx.expected_type, &operand_ty, span, None)?;

                    Ok(diverges)
                } else {
                    Err(self.error_expected_numeric_value(left, &operand_ty))
                }
            }

            Mod => {
                let operand_ty = self.fresh_var();
                let new_ctx = ctx.with_type(operand_ty.clone());

                let mut diverges = false;
                diverges |= self.expr(scope, &new_ctx, left)?;

                if self.type_info.is_int_type(&operand_ty) {
                    diverges |= self.expr(scope, &new_ctx, right)?;

                    self.unify(&ctx.expected_type, &operand_ty, span, None)?;

                    Ok(diverges)
                } else {
                    Err(self.error_expected_int_value(left, &operand_ty))
                }
            }

            Exp => {
                let operand_ty = self.fresh_var();
                let ctx_left = ctx.with_type(operand_ty.clone());

                let mut diverges = false;
                diverges |= self.expr(scope, &ctx_left, left)?;

                if self.type_info.is_int_type(&operand_ty) {
                    let ctx_right = ctx.with_type(Type::u32());
                    diverges |= self.expr(scope, &ctx_right, right)?;
                } else if self.type_info.is_numeric_type(&operand_ty) {
                    diverges |= self.expr(scope, &ctx_left, right)?;
                } else {
                    return Err(
                        self.error_expected_numeric_value(left, &operand_ty)
                    );
                }
                self.unify(&ctx.expected_type, &operand_ty, span, None)?;
                Ok(diverges)
            }
        }
    }

    /// Find a function in a type (i.e. a static method)
    fn get_function_in_type(
        &mut self,
        ty: ResolvedName,
        method: Identifier,
    ) -> Option<Function> {
        let type_dec = self.type_info.scope_graph.get_declaration(ty);
        let type_scope = type_dec.scope.unwrap();
        self.get_function(ResolvedName {
            scope: type_scope,
            ident: method,
        })
    }

    pub(super) fn get_method(
        &mut self,
        ty: &Type,
        method: &Meta<Identifier>,
    ) -> Option<Function> {
        let ty = self.type_info.resolve(ty);
        let Type::Name(type_name) = ty else {
            return None;
        };
        let type_dec =
            self.type_info.scope_graph.get_declaration(type_name.name);
        let type_scope = type_dec.scope.unwrap();

        let dec = self
            .type_info
            .scope_graph
            .resolve_name(type_scope, method, false)?;

        let DeclarationKind::Method(Some(func_dec)) = dec.kind else {
            return None;
        };

        let signature = func_dec.signature.instantiate(|| self.fresh_var());

        Some(Function {
            signature,
            name: dec.name,
            vars: Vec::new(),
            definition: func_dec.definition,
        })
    }

    /// Resolve a function name to a function
    fn get_function(&mut self, name: ResolvedName) -> Option<Function> {
        let dec = self.type_info.scope_graph.get_declaration(name);

        let (DeclarationKind::Function(Some(func_dec))
        | DeclarationKind::Method(Some(func_dec))) = dec.kind
        else {
            return None;
        };

        let signature = func_dec.signature.instantiate(|| self.fresh_var());

        Some(Function {
            signature,
            name,
            vars: Vec::new(),
            definition: func_dec.definition,
        })
    }

    #[expect(clippy::too_many_arguments)]
    fn check_arguments(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        call_type: &str,
        name: &Meta<Identifier>,
        params: &[Type],
        piped: Option<&Meta<ast::Expr>>,
        args: &[Meta<ast::Expr>],
    ) -> TypeResult<bool> {
        let given = args.len() + usize::from(piped.is_some());
        if given != params.len() {
            let mut err = self.error_number_of_arguments_dont_match(
                call_type,
                name,
                params.len(),
                given,
            );
            if piped.is_some() {
                err.notes.push(
                    "the value before `|>` is the first argument".into(),
                );
            }
            return Err(err);
        }

        let mut diverges = false;
        let mut params = params;
        if let Some(input) = piped {
            diverges |=
                self.expr(scope, &ctx.with_type(&params[0]), input)?;
            params = &params[1..];
        }
        for (arg, ty) in args.iter().zip(params) {
            diverges |= self.expr(scope, &ctx.with_type(ty), arg)?;
        }

        Ok(diverges)
    }

    fn record_fields(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        field_types: Vec<(Meta<Identifier>, Type)>,
        record: &ast::Record,
        span: MetaId,
    ) -> TypeResult<bool> {
        let mut used_fields = HashSet::new();
        let mut missing_fields: Vec<_> =
            field_types.iter().map(|x| x.0.node).collect();
        let mut invalid_fields = Vec::new();
        let mut duplicate_fields = Vec::new();

        for field in &record.fields {
            let ident = &field.name;
            if used_fields.contains(&ident.node) {
                duplicate_fields.push(ident);
            } else if let Some(idx) =
                missing_fields.iter().position(|f| f == &ident.node)
            {
                missing_fields.remove(idx);
                used_fields.insert(ident.node);
            } else {
                invalid_fields.push(ident);
            }
        }

        if !invalid_fields.is_empty()
            || !duplicate_fields.is_empty()
            || !missing_fields.is_empty()
        {
            return Err(self.error_field_mismatch(
                span,
                invalid_fields,
                duplicate_fields,
                missing_fields,
            ));
        }

        let mut diverges = false;
        for field in &record.fields {
            let expected_type = field_types
                .iter()
                .find_map(|(s, t)| (s.node == field.name.node).then_some(t))
                .unwrap()
                .clone();

            diverges |=
                self.expr(scope, &ctx.with_type(expected_type), &field.expr)?;
        }
        Ok(diverges)
    }

    /// Resolve the module part of a path
    ///
    /// In a path, we might start with a path of modules and at some point, we
    /// transition into other items. This function resolves that first part.
    pub fn resolve_module_part_of_path<'a>(
        &self,
        mut scope: ScopeRef,
        mut idents: impl Iterator<Item = &'a Meta<Identifier>>,
    ) -> TypeResult<(&'a Meta<Identifier>, Declaration)> {
        let mut ident = idents.next().unwrap();

        if **ident == "pkg".into() {
            let (pkg_scope, _p) =
                self.type_info.scope_graph.find_package(scope).unwrap();
            let dec =
                self.type_info.scope_graph.get_declaration(ResolvedName {
                    scope: pkg_scope,
                    ident: "pkg".into(),
                });

            let Some(tmp_ident) = idents.next() else {
                return Ok((ident, dec));
            };

            scope = dec.scope.unwrap();
            ident = tmp_ident;
        } else if ident.as_str() == "dep" {
            let (_, p) =
                self.type_info.scope_graph.find_package(scope).unwrap();
            scope = p.deps;

            let Some(tmp_ident) = idents.next() else {
                return Err(self.error_simple(
                    "path cannot just be `dep`.",
                    "add more identifiers to this path",
                    ident.id,
                ));
            };

            ident = tmp_ident;
        } else {
            while ident.node == "super".into() {
                let Some(dec) =
                    self.type_info.scope_graph.parent_module(scope)
                else {
                    return Err(self.error_simple(
                        "could not resolve name: too many leading `super` keywords".to_string(),
                        "too many leading `super` keywords".to_string(),
                        ident.id,
                    ));
                };

                let Some(s) = dec.scope else {
                    unreachable!();
                };

                scope = s;

                let Some(tmp_ident) = idents.next() else {
                    return Ok((ident, dec));
                };

                ident = tmp_ident;
            }
        }

        // Keep checking modules until we find something that isn't a module
        // The current implementation is a bit strange because it uses
        // resolve_name, but after the first identifier, it should actually
        // not really traverse the scope graph.
        let mut recurse = true;
        loop {
            if ident.node == "super".into() {
                return Err(self.error_simple(
                    "could not resolve name: too many leading `super` keywords".to_string(),
                    "too many leading `super` keywords".to_string(),
                    ident.id,
                ));
            }
            let Some(stub) = self
                .type_info
                .scope_graph
                .resolve_name(scope, ident, recurse)
            else {
                return Err(self.error_not_defined(ident));
            };

            let Some(s) = stub.scope else {
                return Ok((ident, stub));
            };
            let Some(i) = idents.next() else {
                return Ok((ident, stub));
            };

            scope = s;
            ident = i;
            recurse = false;
        }
    }

    /// Resolve a path of identifiers into a value
    fn resolve_expression_path(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        ast::Path { idents }: &ast::Path,
    ) -> TypeResult<ResolvedPath> {
        let mut idents = idents.iter();
        let (ident, dec) =
            self.resolve_module_part_of_path(scope, &mut idents)?;

        match &dec.kind {
            // We have reached the end of the iterator, but are still a module even though we
            // should be an expression. Time to error!
            DeclarationKind::Module => {
                Err(self.error_expected_value(ident, &dec))
            }
            // We ended on a type which is not a valid expression, so we yield an error.
            DeclarationKind::Type(_) => {
                Err(self.error_expected_value(ident, &dec))
            }
            // A type param is not a valid value
            DeclarationKind::TypeParam(_) => {
                Err(self.error_expected_value(ident, &dec))
            }
            // We ended on a function, which means there can be no identifiers left
            DeclarationKind::Function(Some(func_dec))
            | DeclarationKind::Method(Some(func_dec)) => {
                if let Some(field) = idents.next() {
                    let params = func_dec.signature.parameter_types.clone();
                    let ret = func_dec.signature.return_type.clone();
                    let ty = Type::Function(params, Box::new(ret));
                    return Err(self.error_no_field_on_type(&ty, field));
                }

                let signature =
                    func_dec.signature.instantiate(|| self.fresh_var());

                self.references.add_edge(ctx.item, dec.name);

                Ok(ResolvedPath::Function {
                    name: dec.name,
                    definition: func_dec.definition.clone(),
                    signature,
                })
            }
            // We have a value, so the rest of the idents should be field accesses
            // optionally ending with a method.
            DeclarationKind::Value(kind, root_ty) => {
                let mut fields = Vec::new();
                let root_ty = root_ty.as_ref().unwrap();
                let mut ty = root_ty.clone();

                if let ValueKind::Constant | ValueKind::Context(..) = kind {
                    self.references.add_edge(ctx.item, dec.name);
                }

                // We loop until we either find the last field or a method.
                // The method must be the last identifier.
                while let Some(field) = idents.next() {
                    if let Some(function) = self.get_method(&ty, field) {
                        if let Some(field) = idents.next() {
                            return Err(
                                self.error_no_field_on_type(&ty, field)
                            );
                        }
                        return Ok(ResolvedPath::Method {
                            value: PathValue {
                                name: dec.name,
                                kind: kind.clone(),
                                root_ty: root_ty.clone(),
                                fields,
                            },
                            name: function.name,
                            definition: function.definition,
                            signature: function.signature,
                        });
                    }

                    // The field is not a method, so we try a field access.
                    let Ok(new_ty) = self.access_field(&ty, field) else {
                        return Err(
                            self.error_no_field_or_method_on_type(&ty, field)
                        );
                    };
                    ty = new_ty;
                    fields.push((field.node, ty.clone()));
                }

                Ok(ResolvedPath::Value(PathValue {
                    name: dec.name,
                    kind: kind.clone(),
                    root_ty: root_ty.clone(),
                    fields,
                }))
            }
            DeclarationKind::Enum(Some((ty, variant))) => {
                if let Some(field) = idents.next() {
                    return Err(self.error_simple(
                        "an enum variant cannot have fields",
                        "field does not exist",
                        field.id,
                    ));
                }
                Ok(ResolvedPath::EnumConstructor {
                    ty: ty.clone(),
                    variant: variant.clone(),
                })
            }
            DeclarationKind::Enum(None)
            | DeclarationKind::Function(None)
            | DeclarationKind::Method(None) => {
                ice!("These should be declared at this point")
            }
        }
    }

    pub fn resolve_type_path(
        &self,
        scope: ScopeRef,
        path: &Meta<ast::Path>,
        params: &[Meta<TypeExpr>],
    ) -> TypeResult<Type> {
        let mut idents = path.idents.iter();
        let (ident, declaration) =
            self.resolve_module_part_of_path(scope, &mut idents)?;

        match declaration.kind {
            DeclarationKind::Value(..)
            | DeclarationKind::Function(..)
            | DeclarationKind::Method(..)
            | DeclarationKind::Enum(..)
            | DeclarationKind::Module => {
                Err(self.error_expected_type(ident, declaration))
            }
            DeclarationKind::TypeParam(ident) => {
                if !params.is_empty() {
                    return Err(self.error_simple(
                        format!(
                            "expected 0 type parameters, got {}",
                            params.len()
                        ),
                        "expected 0 type parameters".to_string(),
                        path.id,
                    ));
                }
                Ok(Type::ExplicitVar(ident))
            }
            DeclarationKind::Type(type_or_stub) => {
                let num_params = match type_or_stub {
                    TypeOrStub::Type(type_definition) => {
                        type_definition.type_name().arguments.len()
                    }
                    TypeOrStub::Stub { num_params } => num_params,
                };

                if num_params != params.len() {
                    return Err(self.error_simple(
                        format!(
                            "expected {num_params} type parameters, got {}",
                            params.len()
                        ),
                        format!("expected {num_params} type parameters"),
                        path.id,
                    ));
                }

                let params = params
                    .iter()
                    .map(|t| self.evaluate_type_expr(scope, t))
                    .collect::<Result<Vec<_>, _>>()?;

                Ok(Type::Name(TypeName {
                    name: declaration.name,
                    arguments: params,
                }))
            }
        }
    }

    fn access_field(
        &mut self,
        ty: &Type,
        field: &Meta<Identifier>,
    ) -> TypeResult<Type> {
        let ty = self.type_info.resolve(ty);

        let fields_vec;
        let fields = match &ty {
            Type::Record(fields) | Type::RecordVar(_, fields) => Some(fields),
            Type::Name(name) => {
                let type_def = self.type_info.resolve_type_name(name.name);
                fields_vec = type_def.record_fields(&name.arguments);
                fields_vec.as_ref()
            }
            _ => None,
        };

        if let Some(fields) = fields
            && let Some((_, t)) =
                fields.iter().find(|(s, _)| s.node == field.node)
        {
            return Ok(t.clone());
        };

        Err(self.error_no_field_on_type(&ty, field))
    }

    fn path_function_call(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        id: MetaId,
        p: &Meta<ast::Path>,
        piped: Option<&Meta<ast::Expr>>,
        args: &[Meta<ast::Expr>],
    ) -> TypeResult<bool> {
        let last_ident = p.idents.last().unwrap();
        let resolved_path = self.resolve_expression_path(scope, ctx, p)?;

        self.type_info
            .path_kinds
            .insert(p.id, resolved_path.clone());

        let (name, definition, signature, description) = match &resolved_path
        {
            ResolvedPath::Function {
                name,
                definition,
                signature,
            } => (name, definition, signature, "function"),
            ResolvedPath::Method { .. } if piped.is_some() => {
                return Err(self.error_pipe_into_method(last_ident));
            }
            ResolvedPath::Method {
                value: _,
                definition,
                name,
                signature,
            } => (name, definition, signature, "method"),
            ResolvedPath::EnumConstructor {
                ty: type_def,
                variant,
            } => {
                let ty = type_def.instantiate(|| self.fresh_var());
                let Type::Name(type_name) = &ty else { ice!() };

                let original_name = type_def.type_name();
                let subs: Vec<_> = original_name
                    .arguments
                    .iter()
                    .zip(&type_name.arguments)
                    .collect();

                let variant = variant.substitute_many(&subs);

                let diverges = self.check_arguments(
                    scope,
                    ctx,
                    "enum constructor",
                    last_ident,
                    &variant.fields,
                    piped,
                    args,
                )?;

                self.unify(&ctx.expected_type, &ty, id, None)?;
                return Ok(diverges);
            }
            _ => {
                return Err(
                    self.error_expected_function(last_ident, &resolved_path)
                );
            }
        };

        // Tell the lower stage about the kind of function this is.
        self.type_info.function_calls.insert(
            id,
            Function {
                signature: signature.clone(),
                name: *name,
                vars: Vec::new(),
                definition: definition.clone(),
            },
        );

        let last_ident = p.idents.last().unwrap();

        // Skip the first parameter if we are checking a method
        let params =
            if let ResolvedPath::Method { value, .. } = &resolved_path {
                self.unify(
                    value.final_type(),
                    &signature.parameter_types[0],
                    MetaId(0),
                    None,
                )?;

                &signature.parameter_types[1..]
            } else {
                &signature.parameter_types
            };

        let diverges = self.check_arguments(
            scope,
            ctx,
            description,
            last_ident,
            params,
            piped,
            args,
        )?;

        self.unify(&ctx.expected_type, &signature.return_type, id, None)?;
        Ok(diverges)
    }

    fn method_call(
        &mut self,
        scope: ScopeRef,
        ctx: &Context,
        id: MetaId,
        ty: Type,
        field: &Meta<Identifier>,
        args: &Meta<Vec<Meta<ast::Expr>>>,
    ) -> TypeResult<bool> {
        let Some(function) = self.get_method(&ty, field) else {
            return Err(self.error_no_method_on_type(&ty, field));
        };

        // This might seem silly but we are unifying the receiver type with the
        // _instantiated_ type of the method.
        self.unify(&function.signature.parameter_types[0], &ty, id, None)?;

        let params = &function.signature.parameter_types[1..];
        let diverges = self.check_arguments(
            scope, ctx, "method", field, params, None, args,
        )?;
        self.unify(
            &ctx.expected_type,
            &function.signature.return_type,
            id,
            None,
        )?;

        self.type_info.function_calls.insert(id, function);
        Ok(diverges)
    }
}
