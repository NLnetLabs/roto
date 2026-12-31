mod clones;
mod debug;
mod drops;
mod eq;
mod hash;

use std::collections::{HashMap, VecDeque};

use crate::{
    ast::{self, BinOp, Identifier, Literal},
    ice,
    label::{LabelRef, LabelStore},
    lir::{IrValue, ItemKind},
    mir::{self, Ty, TyRef},
    runtime::{
        Rt, RuntimeFunctionRef, init_string,
        layout::{Layout, LayoutBuilder},
    },
    typechecker::{
        info::TypeInfo,
        scope::{ResolvedName, ScopeRef},
        types::{self, FloatSize, IntKind, IntSize, Primitive},
    },
    value::{CloneFn, EqFn, VTable},
};

use super::{
    Block, FloatCmp, Instruction, IntCmp, Item, Lir, Operand, Signature,
    ValueOrSlot, Var, VarKind, value::IrType,
};

pub fn lower_to_lir(ctx: &mut LowerCtx<'_>, mir: mir::Mir) -> Lir {
    Lowerer::program(ctx, mir)
}

pub struct LowerCtx<'c> {
    pub runtime: &'c Rt,
    pub main_scope: ScopeRef,
    pub type_info: &'c mut TypeInfo,
    pub label_store: &'c mut LabelStore,
    pub runtime_functions: &'c mut HashMap<RuntimeFunctionRef, Signature>,

    /// Drop functions to generate at the end of lowering
    pub drops_to_generate: VecDeque<TyRef>,
    /// Clone functions to generate at the end of lowering
    pub clones_to_generate: VecDeque<TyRef>,
    /// Eq functions to generate at the end of lowering
    pub eq_to_generate: VecDeque<TyRef>,
    /// Hash functions to generate at the end of lowering
    pub hash_to_generate: VecDeque<TyRef>,
    /// Debug functions to generate at the end of lowering
    pub debug_to_generate: VecDeque<TyRef>,
}

struct Lowerer<'c, 'r> {
    ctx: &'c mut LowerCtx<'r>,
    blocks: Vec<Block>,
    function_scope: ScopeRef,
    tmp_idx: usize,
    return_type: TyRef,
    force_reference_return: bool,
    variables: Vec<(Var, ValueOrSlot)>,
}

/// A location is a lot like a [`mir::Place`], but it makes the distinction
/// that a reference type (which is placed in a stack slot) always gets the
/// `Pointer` variant. If the `mir::Place` has any projections, the location
/// is also a `Pointer`, because it then represents some offset in a stack
/// slot.
///
/// So we get the following mapping:
///
/// - a variable of a value type becomes `Location::Var`.
/// - a variable of a reference type becomes `Location::Pointer` with offset 0
/// - a variable of any type with some projection becomes a `Location::Pointer`
///   with some offset.
#[derive(Debug)]
enum Location {
    Var(Var),
    Pointer { base: Var, offset: usize },
}

/// # Lower MIR constructs
impl Lowerer<'_, '_> {
    fn program(ctx: &mut LowerCtx<'_>, mir: mir::Mir) -> Lir {
        let mut functions = Vec::new();

        for item in mir.items {
            if let Some(f) = Self::item(ctx, item) {
                functions.push(f);
            }
        }

        // We need to add all the generated functions, but they need to be
        // generated before we start evaluating any constants, so they need to
        // go at the front.
        let mut all_functions = Vec::new();
        let mut clone_functions = Self::generate_clone_fns(ctx);
        all_functions.append(&mut clone_functions);

        let mut drop_functions = Self::generate_drop_fns(ctx);
        all_functions.append(&mut drop_functions);

        let eq_functions = Self::generate_eq_fns(ctx);
        all_functions.extend(eq_functions);

        let hash_functions = Self::generate_hash_fns(ctx);
        all_functions.extend(hash_functions);

        let debug_functions = Self::generate_debug_fns(ctx);
        all_functions.extend(debug_functions);

        all_functions.append(&mut functions);

        Lir {
            functions: all_functions,
        }
    }

    fn item(ctx: &mut LowerCtx<'_>, item: mir::Item) -> Option<Item> {
        let return_type = match &item.ty {
            mir::ItemKind::Constant { mir_ty, .. } => {
                // Each constant needs to be dropped later when the module is
                // dropped. Which means Rust needs to get a pointer to its drop
                // function.
                ctx.drops_to_generate.push_back(*mir_ty);
                *mir_ty
            }
            mir::ItemKind::Function { mir_signature, .. } => {
                mir_signature.return_type
            }
        };

        let mut lowerer = Lowerer {
            ctx,
            tmp_idx: item.tmp_idx,
            function_scope: item.scope,
            force_reference_return: matches!(
                &item.ty,
                mir::ItemKind::Constant { .. }
            ),
            return_type,
            blocks: Vec::new(),
            variables: Vec::new(),
        };
        let name = item.name;

        // All parameters must be inhabited. If they aren't then we can skip
        // lowering this entire function.
        if let mir::ItemKind::Function { mir_signature, .. } = &item.ty {
            mir_signature
                .parameter_types
                .iter()
                .map(|ty| lowerer.layout_of(*ty).map(|_| ()))
                .collect::<Option<()>>()?;
        }

        lowerer.variables = item
            .variables
            .iter()
            .filter_map(|(v, ty)| {
                let is_reference_type = lowerer.is_reference_type(*ty)?;
                let lir_v = lowerer.var(v.clone());
                let var_type = if is_reference_type {
                    // Parameters don't need a slot because they already
                    // live somewhere.
                    if let mir::ItemKind::Function { parameters, .. } =
                        &item.ty
                        && parameters.contains(v)
                    {
                        ValueOrSlot::Val(IrType::Pointer)
                    } else {
                        ValueOrSlot::StackSlot(lowerer.layout_of(*ty)?)
                    }
                } else {
                    ValueOrSlot::Val(lowerer.lower_type(*ty)?)
                };
                Some((lir_v, var_type))
            })
            .collect();

        for block in item.blocks {
            lowerer.block(block);
        }

        let entry_block = lowerer.blocks[0].label;

        let (return_ir_type, return_ptr) =
            match lowerer.is_reference_type(return_type) {
                Some(true) => (None, true),
                Some(false) => (lowerer.lower_type(return_type), false),
                None => (None, false),
            };

        let kind = match item.ty {
            mir::ItemKind::Constant { name, ty, mir_ty } => {
                ItemKind::Constant {
                    layout: lowerer.layout_of(mir_ty),
                    name,
                    type_id: mir_ty.type_id(),
                    ty,
                }
            }
            mir::ItemKind::Function {
                signature,
                mir_signature,
                parameters,
            } => {
                let ir_signature = Signature {
                    parameters: parameters
                        .iter()
                        .zip(&mir_signature.parameter_types)
                        .filter_map(|(def, ty)| {
                            let ty = lowerer.lower_type(*ty)?;
                            let mir::VarKind::Explicit(x) = def.kind else {
                                ice!()
                            };
                            Some((x, ty))
                        })
                        .collect(),
                    context: true,
                    return_ptr,
                    return_type: return_ir_type,
                };
                ItemKind::Function {
                    signature: Some(signature),
                    ir_signature,
                }
            }
        };

        Some(Item {
            name,
            blocks: lowerer.blocks,
            variables: lowerer.variables,
            kind,
            scope: item.scope,
            _entry_block: entry_block,
            public: true,
        })
    }

    fn block(&mut self, block: mir::Block) {
        self.blocks.push(Block {
            label: block.label,
            instructions: Vec::new(),
        });

        for instruction in block.instructions {
            self.instruction(instruction)
        }
    }

    fn instruction(&mut self, instruction: mir::Instruction) {
        match instruction {
            mir::Instruction::Assign { to, ty, value } => {
                self.assign(to, ty, value)
            }
            mir::Instruction::Jump(lbl) => {
                self.emit_jump(lbl);
            }
            mir::Instruction::Switch {
                examinee,
                branches,
                default,
            } => self.switch(examinee, branches, default),
            mir::Instruction::SetDiscriminant { to, ty, variant } => {
                self.set_discriminant(to, ty, variant)
            }
            mir::Instruction::Return { var } => self.r#return(var),
            mir::Instruction::Drop { val, ty } => self.drop(val, ty),
        }
    }

    fn assign(&mut self, to: mir::Place, ty: TyRef, value: mir::Value) {
        let to = self.location(to, ty);
        let op = match value {
            mir::Value::Const(lit, ty) => {
                let Some(op) = self.literal(&lit, ty) else {
                    return;
                };
                op
            }
            mir::Value::Constant(name, ty) => {
                let ptr_var = self.new_tmp(IrType::Pointer);
                self.emit_constant_address(ptr_var.clone(), name);

                if let Some(to) = to {
                    self.call_clone_of(
                        to,
                        Location::Pointer {
                            base: ptr_var,
                            offset: 0,
                        },
                        ty,
                    );
                }
                return;
            }
            mir::Value::Context(x) => {
                let from = Location::Pointer {
                    base: Var {
                        scope: self.function_scope,
                        kind: VarKind::Context,
                    },
                    offset: x,
                };
                if let Some(to) = to {
                    self.call_clone_of(to, from, ty);
                }
                return;
            }
            mir::Value::Discriminant(v) => self.get_discriminant(v),
            mir::Value::Not(var) => {
                let val = self.var(var);
                let tmp = self.new_tmp(IrType::Bool);
                self.emit_not(tmp.clone(), val.into());
                tmp.into()
            }
            mir::Value::Negate(var, ty) => {
                let val = self.var(var);
                let ty = self.lower_type(ty).unwrap();
                let tmp = self.new_tmp(ty);
                self.emit_negate(tmp.clone(), val.into());
                tmp.into()
            }
            mir::Value::Move(var) => self.var(var).into(),
            mir::Value::Clone(place) => {
                let from = self.location(place, ty);
                if let (Some(to), Some(from)) = (to, from) {
                    self.call_clone_of(to, from, ty);
                }
                return;
            }
            mir::Value::BinOp {
                left,
                binop,
                ty,
                right,
            } => self.binop(left, binop, ty, right),
            mir::Value::Call {
                func,
                args,
                mir_signature,
            } => {
                let Some(op) = self.call(func, args, mir_signature) else {
                    return;
                };
                op
            }
            mir::Value::CallRuntime {
                func_ref,
                args,
                vtables,
                mir_signature,
            } => {
                let Some(op) =
                    self.call_runtime(func_ref, args, vtables, mir_signature)
                else {
                    return;
                };
                op
            }
        };

        // There are valid assignments in MIR that have the never type. For
        // example, a function call that returns the never type. So we cannot
        // unwrap `to` here, but we will simply only assign the value if it is
        // inhabited.
        if let Some(to) = to {
            self.move_val(to, op, ty);
        }
    }

    fn call(
        &mut self,
        func: ResolvedName,
        args: Vec<mir::Var>,
        mir_signature: mir::Signature,
    ) -> Option<Operand> {
        let return_type = mir_signature.return_type;
        let reference_return = self.is_reference_type(return_type);
        let (to, out_ptr) = match reference_return {
            Some(true) => {
                let layout = self.layout_of(return_type).unwrap();
                let out_ptr = self.new_stack_slot(layout);
                (None, Some(out_ptr))
            }
            Some(false) => {
                let to = self
                    .lower_type(return_type)
                    .map(|ty| (self.new_tmp(ty), ty));
                (to, None)
            }
            None => (None, None),
        };

        let ctx = Var {
            scope: self.function_scope,
            kind: VarKind::Context,
        };

        // Filter out any zero-sized arguments
        let args: Vec<_> = args
            .into_iter()
            .zip(mir_signature.parameter_types)
            .filter_map(|(v, t)| {
                self.layout_of(t).filter(|l| !l.is_zero_sized()).map(|_| v)
            })
            .collect();

        // Transform all the arguments to LIR.
        let args = args.into_iter().map(|v| self.var(v).into()).collect();

        let func = self.ctx.type_info.full_name(self.ctx.main_scope, &func);

        self.emit(Instruction::Call {
            to: to.clone(),
            ctx: Some(ctx.into()),
            func,
            args,
            return_ptr: out_ptr.clone(),
        });

        if let Some(out_ptr) = out_ptr {
            Some(out_ptr.into())
        } else {
            to.map(|(to, _ty)| to.into())
        }
    }

    fn call_runtime(
        &mut self,
        func_ref: RuntimeFunctionRef,
        mir_args: Vec<mir::Var>,
        vtables: Vec<TyRef>,
        mir_signature: mir::Signature,
    ) -> Option<Operand> {
        let return_type = mir_signature.return_type;
        let layout = self
            .layout_of(return_type)
            .unwrap_or_else(|| Layout::new(0, 1));
        let out_ptr = self.new_stack_slot(layout);

        let mut args = Vec::new();
        let mut parameters = Vec::new();

        // The first argument is always the return pointer.
        args.push(Operand::Place(out_ptr.clone()));
        parameters.push(("ret".into(), IrType::Pointer));

        // Then we can have the requested vtables. The vtables
        // have indices that correspond to the type parameters
        // in type_params.
        //
        // The vtable we construct corresponds to the VTable type and
        // contains the layout, clone_fn and drop_fn.
        for (i, &ty_ref) in vtables.iter().enumerate() {
            let type_id = ty_ref.type_id();

            let clone_func_addr = if self.needs_clone(ty_ref) {
                let tmp = self.new_tmp(IrType::Pointer);
                self.emit(Instruction::FunctionAddress {
                    to: tmp.clone(),
                    name: format!("::generated::clone_{type_id}").into(),
                });
                // We need to make sure that the clone function will be generated.
                self.ctx.clones_to_generate.push_back(ty_ref);
                tmp.into()
            } else {
                Operand::Value(crate::lir::IrValue::Pointer(0))
            };

            let drop_func_addr = if self.needs_drop(ty_ref) {
                let tmp = self.new_tmp(IrType::Pointer);
                self.emit(Instruction::FunctionAddress {
                    to: tmp.clone(),
                    name: format!("::generated::drop_{type_id}").into(),
                });
                // We need to make sure that the drop function will be generated.
                self.ctx.drops_to_generate.push_back(ty_ref);
                tmp.into()
            } else {
                Operand::Value(crate::lir::IrValue::Pointer(0))
            };

            let eq_func_addr = {
                let tmp = self.new_tmp(IrType::Pointer);
                self.emit(Instruction::FunctionAddress {
                    to: tmp.clone(),
                    name: format!("::generated::eq_{type_id}").into(),
                });
                // We need to make sure that the eq function will be generated.
                self.ctx.eq_to_generate.push_back(ty_ref);
                tmp.into()
            };

            let hash_func_addr = {
                let tmp = self.new_tmp(IrType::Pointer);
                self.emit(Instruction::FunctionAddress {
                    to: tmp.clone(),
                    name: format!("::generated::hash_{type_id}").into(),
                });
                // We need to make sure that the hash function will be generated.
                self.ctx.hash_to_generate.push_back(ty_ref);
                tmp.into()
            };

            let debug_func_addr = {
                let tmp = self.new_tmp(IrType::Pointer);
                self.emit(Instruction::FunctionAddress {
                    to: tmp.clone(),
                    name: format!("::generated::debug_{type_id}").into(),
                });
                // We need to make sure that the debug function will be generated.
                self.ctx.debug_to_generate.push_back(ty_ref);
                tmp.into()
            };

            let vtable_layout = Layout::of::<VTable>();
            let base = self.new_stack_slot(vtable_layout);

            let ty_layout =
                self.layout_of(ty_ref).unwrap_or(Layout::of::<()>());

            let mut builder = LayoutBuilder::new();

            let offset = builder.add(&Layout::of::<usize>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(
                dst,
                Operand::Value(crate::lir::IrValue::Pointer(
                    ty_layout.size(),
                )),
            );

            let offset = builder.add(&Layout::of::<usize>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(
                dst,
                Operand::Value(crate::lir::IrValue::Pointer(
                    ty_layout.align(),
                )),
            );

            let offset = builder.add(&Layout::of::<*mut ()>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(dst, clone_func_addr);

            let offset = builder.add(&Layout::of::<*mut ()>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(dst, drop_func_addr);

            let offset = builder.add(&Layout::of::<*mut ()>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(dst, eq_func_addr);

            let offset = builder.add(&Layout::of::<*mut ()>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(dst, hash_func_addr);

            let offset = builder.add(&Layout::of::<*mut ()>());
            let dst = self.offset(base.clone(), offset as u32).into();
            self.emit_write(dst, debug_func_addr);

            args.push(base.into());
            parameters.push((format!("vtable_{i}").into(), IrType::Pointer));
        }

        let dyn_vals = &self.ctx.runtime.get_function(func_ref).dyn_vals;

        // After the vtables we get to the actual parameters.
        for (i, arg) in mir_args.into_iter().enumerate() {
            let arg = self.var(arg);

            let ty = mir_signature.parameter_types[i];

            // If the argument is not a DynVal, it's easy, we treat it as a normal value,
            // but if it is a DynVal, we have to ensure that the value is stored on a
            // stack slot and that we pass a pointer to it to the function.
            if !dyn_vals[i] {
                let Some(ty) = self.lower_type(ty) else {
                    continue;
                };
                args.push(arg.into());
                parameters.push((i.to_string().into(), ty));
                continue;
            }

            let Some(elem_layout) = self.layout_of(ty) else {
                continue;
            };

            // We have to ensure that the value is passed by pointer, so
            // we make a stack slot for it.
            let stack_slot = self.new_stack_slot(elem_layout);
            self.move_val(
                Location::Pointer {
                    base: stack_slot.clone(),
                    offset: 0,
                },
                arg.into(),
                ty,
            );
            args.push(stack_slot.into());
            parameters.push((i.to_string().into(), IrType::Pointer));
        }

        let ir_signature = Signature {
            parameters,
            context: false,
            return_ptr: true,
            return_type: None,
        };

        self.ctx.runtime_functions.insert(func_ref, ir_signature);

        self.emit(Instruction::CallRuntime {
            func: func_ref,
            args,
        });

        if self.is_reference_type(return_type)? {
            Some(out_ptr.into())
        } else {
            let ty = self.lower_type(return_type)?;
            let tmp = self.new_tmp(ty);
            self.emit_read(tmp.clone(), out_ptr.into(), ty);
            Some(tmp.into())
        }
    }

    fn move_val(&mut self, to: Location, val: Operand, ty: TyRef) {
        let Some(ir_ty) = self.lower_type(ty) else {
            return;
        };

        match to {
            Location::Var(to) => {
                self.emit_assign(to, val, ir_ty);
            }
            Location::Pointer { base, offset } => {
                let to = self.offset(base, offset as u32);
                match self.is_reference_type(ty) {
                    Some(true) => {
                        let size = self.layout_of(ty).unwrap().size();
                        self.emit_memcpy(to.into(), val, size as u32);
                    }
                    Some(false) => self.emit_write(to.into(), val),
                    None => {}
                }
            }
        }
    }

    /// Returns `None` if the type uninhabited
    fn location(&mut self, place: mir::Place, ty: TyRef) -> Option<Location> {
        let root_ty = place.root_ty;
        if place.projection.is_empty() {
            if self.is_reference_type(ty)? {
                Some(Location::Pointer {
                    base: self.var(place.var),
                    offset: 0,
                })
            } else {
                Some(Location::Var(self.var(place.var)))
            }
        } else {
            let base = self.var(place.var);

            let mut offset = 0;
            let mut ty = root_ty;
            for p in place.projection {
                match p {
                    mir::Projection::Field(ident) => {
                        let (new_offset, new_ty) = self.get_field(ty, ident);
                        ty = new_ty;
                        offset += new_offset;
                    }
                    mir::Projection::TupleField(n) => {
                        let Ty::Tuple(fields) =
                            self.ctx.type_info.ty_pool.get(ty)
                        else {
                            ice!()
                        };

                        let mut builder = LayoutBuilder::new();

                        let mut last_ty = None;
                        let mut new_offset = 0;
                        for &field_ty in fields.iter().take(n + 1) {
                            new_offset =
                                builder.add(&self.layout_of(field_ty)?);
                            last_ty = Some(field_ty);
                        }

                        ty = last_ty.unwrap();
                        offset += new_offset;
                    }
                    mir::Projection::VariantField(variant_name, n) => {
                        let Ty::Enum(variants) =
                            self.ctx.type_info.ty_pool.get(ty)
                        else {
                            ice!()
                        };

                        let mut builder = LayoutBuilder::new();
                        builder.add(&Layout::of::<u8>());

                        let variant = variants
                            .iter()
                            .find(|v| v.0 == variant_name)
                            .unwrap();

                        let mut last_ty = None;
                        let mut new_offset = 0;
                        for &field_ty in variant.1.iter().take(n + 1) {
                            new_offset =
                                builder.add(&self.layout_of(field_ty)?);
                            last_ty = Some(field_ty);
                        }

                        ty = last_ty.unwrap();
                        offset += new_offset;
                    }
                }
            }
            Some(Location::Pointer { base, offset })
        }
    }

    fn get_field(&mut self, ty: TyRef, ident: Identifier) -> (usize, TyRef) {
        let res_ty = self.ctx.type_info.ty_pool.get(ty);

        let Ty::Record(fields) = res_ty else {
            ice!("Cannot get field {ident}",)
        };

        let mut builder = LayoutBuilder::new();
        for &(field, new_ty) in fields {
            let offset = builder.add(&self.layout_of(new_ty).unwrap());
            if field == ident {
                return (offset, new_ty);
            }
        }

        ice!("Field not found: {ident}!")
    }

    fn switch(
        &mut self,
        examinee: mir::Var,
        mut branches: Vec<(usize, LabelRef)>,
        default: Option<LabelRef>,
    ) {
        let examinee = self.var(examinee);
        // TODO: Switch should probably have a var as argument
        if let Some(default) = default {
            self.emit_switch(examinee.into(), branches, default);
        } else {
            let (_, last) = branches.pop().unwrap();
            self.emit_switch(examinee.into(), branches, last);
        }
    }

    fn get_discriminant(&mut self, from: mir::Var) -> Operand {
        let from = self.var(from);
        let tmp = self.new_tmp(IrType::U8);
        self.emit_read(tmp.clone(), from.into(), IrType::U8);
        tmp.into()
    }

    fn set_discriminant(
        &mut self,
        to: mir::Var,
        ty: TyRef,
        variant: Identifier,
    ) {
        let to = self.var(to);
        let Ty::Enum(variants) = self.ctx.type_info.ty_pool.get(ty) else {
            ice!("Can only set discriminant of an enum type");
        };
        let idx = variants.iter().position(|v| v.0 == variant).unwrap();
        self.emit_write(to.into(), Operand::Value(IrValue::U8(idx as u8)));
    }

    fn r#return(&mut self, var: mir::Var) {
        let var = self.var(var);

        let layout = self.layout_of(self.return_type);

        if layout.as_ref().is_none_or(|l| l.size() == 0) {
            self.emit_return(None);
            return;
        }

        if self.is_reference_type(self.return_type).unwrap() {
            self.emit_memcpy(
                Var {
                    scope: self.function_scope,
                    kind: VarKind::Return,
                }
                .into(),
                var.into(),
                layout.unwrap().size() as u32,
            );
            self.emit_return(None);
        } else if self.force_reference_return {
            self.emit_write(
                Var {
                    scope: self.function_scope,
                    kind: VarKind::Return,
                }
                .into(),
                var.into(),
            );
            self.emit_return(None);
        } else {
            self.emit_return(Some(var.into()));
        }
    }

    fn drop(&mut self, val: mir::Place, ty: TyRef) {
        let Some(var) = self.location(val, ty) else {
            return;
        };

        // Any reference type (and therefore any type that needs drop)
        // has a pointer location, we can ignore the rest.
        match var {
            Location::Var(_var) => {}
            Location::Pointer { base, offset } => {
                let op = self.offset(base, offset as u32);
                self.call_drop_of(op.into(), ty);
            }
        };
    }

    fn var(&self, to: mir::Var) -> Var {
        Var {
            scope: to.scope,
            kind: match to.kind {
                mir::VarKind::Explicit(identifier) => {
                    VarKind::Explicit(identifier)
                }
                mir::VarKind::Tmp(x) => VarKind::Tmp(x),
            },
        }
    }

    /// Lower a literal
    fn literal(&mut self, lit: &Literal, ty: TyRef) -> Option<Operand> {
        Some(match &lit {
            Literal::String(s) => {
                let layout = Primitive::String.layout();
                let to = self.new_stack_slot(layout);
                self.emit(Instruction::InitString {
                    to: to.clone(),
                    string: s.clone(),
                    init_func: init_string,
                });

                to.into()
            }
            Literal::Char(c) => IrValue::Char(*c).into(),
            Literal::Asn(n) => IrValue::Asn(*n).into(),
            Literal::IpAddress(addr) => {
                const LAYOUT: Layout = Primitive::IpAddr.layout();
                let to = self.new_stack_slot(LAYOUT);

                const SIZE: usize = LAYOUT.size();
                let x: [u8; SIZE] = unsafe { std::mem::transmute_copy(addr) };

                self.emit(Instruction::Initialize {
                    to: to.clone(),
                    bytes: x.into(),
                    layout: Primitive::IpAddr.layout(),
                });
                to.into()
            }
            Literal::Integer(x, _) => {
                match self.ctx.type_info.ty_pool.get(ty) {
                    Ty::Primitive(Primitive::Int(k, s)) => {
                        use types::IntKind::*;
                        use types::IntSize::*;
                        match (k, s) {
                            (Unsigned, I8) => IrValue::U8(*x as u8),
                            (Unsigned, I16) => IrValue::U16(*x as u16),
                            (Unsigned, I32) => IrValue::U32(*x as u32),
                            (Unsigned, I64) => IrValue::U64(*x as u64),
                            (Signed, I8) => IrValue::I8(*x as i8),
                            (Signed, I16) => IrValue::I16(*x as i16),
                            (Signed, I32) => IrValue::I32(*x as i32),
                            (Signed, I64) => IrValue::I64(*x),
                        }
                        .into()
                    }
                    _ => {
                        ice!("should be a type error");
                    }
                }
            }
            Literal::Float(x, _) => {
                match self.ctx.type_info.ty_pool.get(ty) {
                    Ty::Primitive(Primitive::Float(s)) => match s {
                        FloatSize::F32 => IrValue::F32(*x as f32),
                        FloatSize::F64 => IrValue::F64(*x),
                    }
                    .into(),
                    _ => {
                        ice!("should be a type error");
                    }
                }
            }
            Literal::Bool(x) => IrValue::Bool(*x).into(),
            Literal::Unit => return None,
        })
    }

    fn binop(
        &mut self,
        left: mir::Var,
        binop: ast::BinOp,
        ty: TyRef,
        right: mir::Var,
    ) -> Operand {
        let left = self.var(left).into();
        let right = self.var(right).into();

        if binop == BinOp::Eq {
            return self.call_eq_of(false, left, right, ty);
        }

        if binop == BinOp::Ne {
            return self.call_eq_of(true, left, right, ty);
        }

        if let &Ty::Primitive(Primitive::Int(kind, _)) =
            self.ctx.type_info.ty_pool.get(ty)
        {
            if let Some(cmp) = binop_to_int_cmp(&binop, kind) {
                let to = self.new_tmp(IrType::Bool);
                self.emit(Instruction::IntCmp {
                    to: to.clone(),
                    cmp,
                    left,
                    right,
                });
                return to.into();
            }

            let ty = self.lower_type(ty).unwrap();
            let to = self.new_tmp(ty);
            match binop {
                ast::BinOp::Add => self.emit(Instruction::Add {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Sub => self.emit(Instruction::Sub {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Mul => self.emit(Instruction::Mul {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Div => self.emit(Instruction::Div {
                    to: to.clone(),
                    left,
                    right,
                    signed: kind == IntKind::Signed,
                }),
                ast::BinOp::Mod => self.emit(Instruction::Mod {
                    to: to.clone(),
                    left,
                    right,
                    signed: kind == IntKind::Signed,
                }),
                _ => ice!(),
            }

            return to.into();
        }

        if let Ty::Primitive(Primitive::Float(..)) =
            self.ctx.type_info.ty_pool.get(ty)
        {
            if let Some(cmp) = binop_to_float_cmp(&binop) {
                let to = self.new_tmp(IrType::Bool);
                self.emit(Instruction::FloatCmp {
                    to: to.clone(),
                    cmp,
                    left,
                    right,
                });
                return to.into();
            }

            let ty = self.lower_type(ty).unwrap();
            let to = self.new_tmp(ty);
            match binop {
                ast::BinOp::Add => self.emit(Instruction::Add {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Sub => self.emit(Instruction::Sub {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Mul => self.emit(Instruction::Mul {
                    to: to.clone(),
                    left,
                    right,
                }),
                ast::BinOp::Div => self.emit(Instruction::FDiv {
                    to: to.clone(),
                    left,
                    right,
                }),
                _ => ice!(),
            }

            return to.into();
        }

        if let Ty::Primitive(Primitive::Asn) =
            self.ctx.type_info.ty_pool.get(ty)
        {
            let Some(cmp) = binop_to_int_cmp(&binop, IntKind::Unsigned)
            else {
                ice!();
            };
            let to = self.new_tmp(IrType::Bool);
            self.emit(Instruction::IntCmp {
                to: to.clone(),
                cmp,
                left,
                right,
            });
            return to.into();
        }

        ice!("Could not lower binop")
    }
}

/// # Emit instructions
impl Lowerer<'_, '_> {
    fn emit(&mut self, instruction: Instruction) {
        self.blocks
            .last_mut()
            .unwrap()
            .instructions
            .push(instruction)
    }

    fn emit_assign(&mut self, to: Var, val: Operand, ty: IrType) {
        self.emit(Instruction::Assign { to, val, ty })
    }

    fn emit_not(&mut self, to: Var, val: Operand) {
        self.emit(Instruction::Not { to, val })
    }

    fn emit_negate(&mut self, to: Var, val: Operand) {
        self.emit(Instruction::Negate { to, val })
    }

    fn emit_jump(&mut self, lbl: LabelRef) {
        self.emit(Instruction::Jump(lbl))
    }

    fn emit_read(&mut self, to: Var, from: Operand, ty: IrType) {
        self.emit(Instruction::Read { to, ty, from })
    }

    fn emit_write(&mut self, to: Operand, val: Operand) {
        self.emit(Instruction::Write { to, val })
    }

    fn emit_clone(&mut self, to: Operand, from: Operand, clone_fn: CloneFn) {
        self.emit(Instruction::Clone { to, from, clone_fn })
    }

    fn emit_eq(
        &mut self,
        to: Var,
        left: Operand,
        right: Operand,
        eq_fn: EqFn,
    ) {
        self.emit(Instruction::Eq {
            to,
            left,
            right,
            eq_fn,
        })
    }

    fn emit_memcpy(&mut self, to: Operand, from: Operand, size: u32) {
        self.emit(Instruction::Copy { to, from, size })
    }

    fn emit_switch(
        &mut self,
        examinee: Operand,
        branches: Vec<(usize, LabelRef)>,
        default: LabelRef,
    ) {
        self.emit(Instruction::Switch {
            examinee,
            branches,
            default,
        })
    }

    fn emit_return(&mut self, var: Option<Operand>) {
        self.emit(Instruction::Return(var))
    }

    fn emit_constant_address(&mut self, to: Var, name: ResolvedName) {
        self.emit(Instruction::ConstantAddress { to, name })
    }
}

/// # Helper methods
impl Lowerer<'_, '_> {
    fn current_label(&self) -> LabelRef {
        self.blocks.last().unwrap().label
    }

    fn offset(&mut self, var: Var, offset: u32) -> Var {
        if offset == 0 {
            var
        } else {
            let new = self.new_tmp(IrType::Pointer);
            self.emit(Instruction::Offset {
                to: new.clone(),
                from: var.into(),
                offset,
            });
            new
        }
    }

    fn new_tmp(&mut self, ty: IrType) -> Var {
        let var = Var {
            scope: self.function_scope,
            kind: VarKind::Tmp(self.tmp_idx),
        };
        self.tmp_idx += 1;
        self.variables.push((var.clone(), ValueOrSlot::Val(ty)));
        var
    }

    fn new_stack_slot(&mut self, layout: Layout) -> Var {
        let var = Var {
            scope: self.function_scope,
            kind: VarKind::Tmp(self.tmp_idx),
        };
        self.tmp_idx += 1;
        self.variables
            .push((var.clone(), ValueOrSlot::StackSlot(layout)));
        var
    }

    fn new_block(&mut self, label: LabelRef) {
        self.blocks.push(Block {
            label,
            instructions: Vec::new(),
        })
    }

    fn lower_type(&mut self, ty: TyRef) -> Option<IrType> {
        if self.layout_of(ty).is_some_and(|l| l.size() == 0) {
            return None;
        }

        let ty_kind = self.ctx.type_info.ty_pool.get(ty);
        if let Ty::Primitive(p) = ty_kind {
            use FloatSize::*;
            use IntKind::*;
            use IntSize::*;
            'prim: {
                return Some(match p {
                    Primitive::Int(Unsigned, I8) => IrType::U8,
                    Primitive::Int(Unsigned, I16) => IrType::U16,
                    Primitive::Int(Unsigned, I32) => IrType::U32,
                    Primitive::Int(Unsigned, I64) => IrType::U64,
                    Primitive::Int(Signed, I8) => IrType::I8,
                    Primitive::Int(Signed, I16) => IrType::I16,
                    Primitive::Int(Signed, I32) => IrType::I32,
                    Primitive::Int(Signed, I64) => IrType::I64,
                    Primitive::Float(F32) => IrType::F32,
                    Primitive::Float(F64) => IrType::F64,
                    Primitive::Asn => IrType::U32,
                    Primitive::Char => IrType::U32,
                    Primitive::Bool => IrType::Bool,
                    _ => break 'prim,
                });
            }
        }
        if let Ty::List(_) = ty_kind {
            return Some(IrType::Pointer);
        }
        if let Ty::Runtime(_) = ty_kind {
            return Some(IrType::Pointer);
        }

        Some(match ty {
            x if self.is_reference_type(x)? => IrType::Pointer,
            _ => ice!("could not lower: {ty:?}"),
        })
    }

    fn layout_of(&self, ty: TyRef) -> Option<Layout> {
        self.ctx.type_info.ty_pool.layout_of(ty, self.ctx.runtime)
    }

    fn is_reference_type(&mut self, ty: TyRef) -> Option<bool> {
        self.ctx
            .type_info
            .ty_pool
            .is_reference_type(ty, self.ctx.runtime)
    }
}

fn binop_to_int_cmp(op: &ast::BinOp, kind: IntKind) -> Option<IntCmp> {
    let signed = kind == IntKind::Signed;

    Some(match op {
        ast::BinOp::Eq => IntCmp::Eq,
        ast::BinOp::Ne => IntCmp::Ne,
        ast::BinOp::Lt if signed => IntCmp::SLt,
        ast::BinOp::Le if signed => IntCmp::SLe,
        ast::BinOp::Gt if signed => IntCmp::SGt,
        ast::BinOp::Ge if signed => IntCmp::SGe,
        ast::BinOp::Lt => IntCmp::ULt,
        ast::BinOp::Le => IntCmp::ULe,
        ast::BinOp::Gt => IntCmp::UGt,
        ast::BinOp::Ge => IntCmp::UGe,
        _ => return None,
    })
}

fn binop_to_float_cmp(op: &ast::BinOp) -> Option<FloatCmp> {
    Some(match op {
        ast::BinOp::Eq => FloatCmp::Eq,
        ast::BinOp::Ne => FloatCmp::Ne,
        ast::BinOp::Lt => FloatCmp::Lt,
        ast::BinOp::Le => FloatCmp::Le,
        ast::BinOp::Gt => FloatCmp::Gt,
        ast::BinOp::Ge => FloatCmp::Ge,
        _ => return None,
    })
}
