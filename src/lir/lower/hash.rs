use std::{any::TypeId, collections::HashSet, net::IpAddr};

use inetnum::addr::Prefix;

use crate::{
    ast::Identifier,
    lir::{
        Block, Instruction, IrType, Item, ItemKind, Signature, Var, VarKind,
        lower::LowerCtx,
    },
    mir::{Ty, TyRef},
    typechecker::{
        scope::{ScopeRef, ScopeType},
        types::{FloatSize, IntKind, IntSize, Primitive},
    },
    value::{ErasedList, HashFn, RotoString},
};

use super::Lowerer;

impl Lowerer<'_, '_> {
    pub fn generate_hashs(ctx: &mut LowerCtx<'_>) -> Vec<Item> {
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
                self.emit_return(None);
            }
            Ty::Record(_items) => todo!(),
            Ty::Enum(_items) => todo!(),
            _ => {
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
