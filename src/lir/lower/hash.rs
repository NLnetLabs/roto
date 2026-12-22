use std::{any::TypeId, collections::HashSet, net::IpAddr};

use inetnum::addr::Prefix;

use crate::{
    ast::Identifier,
    lir::{
        Block, Instruction, IrType, Item, ItemKind, Signature, Var, VarKind,
        lower::LowerCtx,
    },
    mir::{Ty, TyRef},
    runtime::layout::{Layout, LayoutBuilder},
    typechecker::{
        scope::{ScopeRef, ScopeType},
        types::{FloatSize, IntKind, IntSize, Primitive},
    },
    value::{ErasedList, HashFn, RotoString},
};

use super::Lowerer;

impl Lowerer<'_, '_> {
    fn call_hash_of(&mut self, var: Var, hasher_ptr: Var, ty: TyRef) {
        let type_id = ty.type_id();
        self.emit(Instruction::Call {
            to: None,
            ctx: None,
            func: format!("::generated::hash_{type_id}").into(),
            args: vec![hasher_ptr.clone().into(), var.clone().into()],
            return_ptr: None,
        });

        // When that happens we also need to make sure that the clone function
        // will be generated.
        self.ctx.hash_to_generate.push_back(ty);
    }

    pub fn generate_hash_fns(ctx: &mut LowerCtx<'_>) -> Vec<Item> {
        // We collect all the generated functions in here.
        let mut functions = Vec::new();

        // To ensure that we don't generate any function twice, we keep track
        // of all the type_ids we have generated a clone function for.
        let mut generated = HashSet::new();

        // We don't use a for loop because we will add more types to the end
        // of the vecdeque while processing it.
        while let Some(ty) = ctx.hash_to_generate.pop_front() {
            let type_id = ty.type_id();

            // HashMap::insert returns false when the value is not new, that is,
            // when we have already generated this clone function.
            if !generated.insert(type_id) {
                continue;
            }

            let function = Self::generate_hash(ctx, ty);
            functions.push(function);
        }

        functions
    }

    fn generate_hash(ctx: &mut LowerCtx<'_>, ty: TyRef) -> Item {
        let type_id = ty.type_id();

        let ident = format!("::generated::hash_{type_id}").into();
        let root_scope = ctx.type_info.scope_graph.root();
        let scope = ctx
            .type_info
            .scope_graph
            .wrap(root_scope, ScopeType::Function(ident));

        let mut lowerer = Lowerer {
            ctx,
            tmp_idx: 0,
            force_reference_return: false,
            // The clone fn doesn't need to access anything, so the
            // scope doesn't really matter.
            function_scope: scope,
            return_type: TyRef::UNIT,
            blocks: Vec::new(),
            variables: Vec::new(),
        };

        lowerer.generate_hash_body(ident, scope, ty);

        // We need a unified signature for all types, so we always expect pointers
        let ir_signature = Signature {
            parameters: vec![
                ("hasher".into(), IrType::Pointer),
                ("val".into(), IrType::Pointer),
            ],
            context: false,
            return_ptr: false,
            return_type: None,
        };

        let entry_block = lowerer.blocks[0].label;

        Item {
            name: ident,
            scope,
            kind: ItemKind::Function {
                signature: None,
                ir_signature,
            },
            _entry_block: entry_block,
            variables: lowerer.variables,
            blocks: lowerer.blocks,
            public: false,
        }
    }

    fn generate_hash_body(
        &mut self,
        ident: Identifier,
        scope: ScopeRef,
        ty: TyRef,
    ) {
        self.blocks.push(Block {
            label: self.ctx.label_store.new_label(ident),
            instructions: Vec::new(),
        });

        let hasher_ptr = Var {
            scope,
            kind: VarKind::Explicit("hasher".into()),
        };

        let val_ptr = Var {
            scope,
            kind: VarKind::Explicit("val".into()),
        };

        match self.ctx.type_info.ty_pool.get(ty) {
            Ty::Unit | Ty::Never => {
                // do nothing
                self.emit_return(None);
            }
            Ty::Tuple(fields) => {
                let mut builder = LayoutBuilder::new();
                for ty in fields.clone() {
                    let Some(layout) = self.layout_of(ty) else {
                        continue;
                    };

                    let new_offset = builder.add(&layout);
                    let field_ptr =
                        self.offset(val_ptr.clone(), new_offset as u32);
                    self.call_hash_of(field_ptr, hasher_ptr.clone(), ty);
                }
                self.emit_return(None);
            }
            Ty::Record(fields) => {
                let mut builder = LayoutBuilder::new();
                for (_, ty) in fields.clone() {
                    let Some(layout) = self.layout_of(ty) else {
                        continue;
                    };

                    let new_offset = builder.add(&layout);
                    let field_ptr =
                        self.offset(val_ptr.clone(), new_offset as u32);
                    self.call_hash_of(field_ptr, hasher_ptr.clone(), ty);
                }
                self.emit_return(None);
            }
            Ty::Enum(variants) => {
                let variants = variants.clone();

                let current_label = self.current_label();
                let lbl_prefix = self
                    .ctx
                    .label_store
                    .wrap_internal(current_label, "clone".into());

                let branches: Vec<_> = (0..variants.len())
                    .map(|i| {
                        let ident = Identifier::from(&format!("variant_{i}"));
                        let lbl = self
                            .ctx
                            .label_store
                            .wrap_internal(lbl_prefix, ident);
                        (i, lbl)
                    })
                    .collect();

                let offset_var = self.offset(val_ptr.clone(), 0);

                // Hash the discriminant first.
                self.call_hash_of(
                    val_ptr.clone(),
                    hasher_ptr.clone(),
                    TyRef::U8,
                );

                // Now read the discriminant so we can branch on it.
                let discriminant = self.new_tmp(IrType::U8);
                self.emit(Instruction::Read {
                    to: discriminant.clone(),
                    from: offset_var.into(),
                    ty: IrType::U8,
                });

                let mut lbls = branches.clone();
                let default_lbl = lbls.pop().unwrap().1;

                self.emit(Instruction::Switch {
                    examinee: discriminant.into(),
                    branches: lbls,
                    default: default_lbl,
                });

                for (idx, lbl) in branches {
                    self.new_block(lbl);
                    let variant = &variants[idx];

                    let Some(layouts) = variant
                        .1
                        .iter()
                        .map(|ty| {
                            let layout = self.layout_of(*ty)?;
                            Some((ty, layout))
                        })
                        .collect::<Option<Vec<_>>>()
                    else {
                        // If one of the items is uninhabited then we don't have to do anything here
                        self.emit(Instruction::Return(None));
                        continue;
                    };
                    let mut builder = LayoutBuilder::new();
                    builder.add(&Layout::of::<u8>());
                    for (ty, layout) in layouts {
                        let new_offset = builder.add(&layout);
                        let field_ptr =
                            self.offset(val_ptr.clone(), new_offset as u32);
                        self.call_hash_of(field_ptr, hasher_ptr.clone(), *ty);
                    }

                    self.emit_return(None);
                }
            }
            Ty::Primitive(_) | Ty::List(_) | Ty::Runtime(_) => {
                let hash_fn = self.get_runtime_hash(ty);
                self.emit(Instruction::Hash {
                    hasher: hasher_ptr.into(),
                    val: val_ptr.into(),
                    hash_fn,
                });
                self.emit_return(None);
            }
        }
    }

    fn get_runtime_hash(&mut self, ty: TyRef) -> HashFn {
        let ty = self.ctx.type_info.ty_pool.get(ty);
        let id = match ty {
            Ty::Runtime(id) => *id,
            Ty::Primitive(p) => match p {
                Primitive::Int(IntKind::Signed, IntSize::I8) => {
                    TypeId::of::<i8>()
                }
                Primitive::Int(IntKind::Signed, IntSize::I16) => {
                    TypeId::of::<i16>()
                }
                Primitive::Int(IntKind::Signed, IntSize::I32) => {
                    TypeId::of::<i32>()
                }
                Primitive::Int(IntKind::Signed, IntSize::I64) => {
                    TypeId::of::<i64>()
                }
                Primitive::Int(IntKind::Unsigned, IntSize::I8) => {
                    TypeId::of::<u8>()
                }
                Primitive::Int(IntKind::Unsigned, IntSize::I16) => {
                    TypeId::of::<u16>()
                }
                Primitive::Int(IntKind::Unsigned, IntSize::I32) => {
                    TypeId::of::<u32>()
                }
                Primitive::Int(IntKind::Unsigned, IntSize::I64) => {
                    TypeId::of::<u64>()
                }
                Primitive::Float(FloatSize::F32) => TypeId::of::<f32>(),
                Primitive::Float(FloatSize::F64) => TypeId::of::<f64>(),
                Primitive::String => TypeId::of::<RotoString>(),
                Primitive::Char => TypeId::of::<char>(),
                Primitive::Bool => TypeId::of::<bool>(),
                Primitive::Asn => TypeId::of::<u32>(),
                Primitive::IpAddr => TypeId::of::<IpAddr>(),
                Primitive::Prefix => TypeId::of::<Prefix>(),
            },
            Ty::List(_) => TypeId::of::<ErasedList>(),
            _ => unreachable!(),
        };

        let ty = self.ctx.runtime.get_runtime_type(id).unwrap();

        ty.hash_fn()
    }
}
