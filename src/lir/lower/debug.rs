use std::{any::TypeId, collections::HashSet, net::IpAddr};

use inetnum::addr::Prefix;
use inetnum::asn::Asn;

use crate::{
    ast::Identifier,
    lir::{
        Block, Instruction, IrType, Item, ItemKind, Signature, Var, VarKind,
        lower::LowerCtx,
    },
    mir::{Ty, TyRef},
    runtime::{
        layout::{Layout, LayoutBuilder},
        write_str_to_buf,
    },
    typechecker::{
        scope::{ScopeRef, ScopeType},
        types::{FloatSize, IntKind, IntSize, Primitive},
    },
    value::{DebugFn, ErasedList, RotoString},
};

use super::Lowerer;

impl Lowerer<'_, '_> {
    fn call_debug_of(&mut self, buf_ptr: &Var, val_ptr: Var, ty: TyRef) {
        let type_id = ty.type_id();
        self.emit(Instruction::Call {
            to: None,
            ctx: None,
            func: format!("::generated::debug_{type_id}").into(),
            args: vec![buf_ptr.clone().into(), val_ptr.into()],
            return_ptr: None,
        });

        // When that happens we also need to make sure that the debug function
        // will be generated.
        self.ctx.debug_to_generate.push_back(ty);
    }

    pub fn generate_debug_fns(ctx: &mut LowerCtx<'_>) -> Vec<Item> {
        // We collect all the generated functions in here.
        let mut functions = Vec::new();

        // To ensure that we don't generate any function twice, we keep track
        // of all the type_ids we have generated a debug function for.
        let mut generated = HashSet::new();

        // We don't use a for loop because we will add more types to the end
        // of the vecdeque while processing it.
        while let Some(ty) = ctx.debug_to_generate.pop_front() {
            let type_id = ty.type_id();

            // HashSet::insert returns false when the value is not new, that is,
            // when we have already generated this debug function.
            if !generated.insert(type_id) {
                continue;
            }

            let function = Self::generate_debug(ctx, ty);
            functions.push(function);
        }

        functions
    }

    fn generate_debug(ctx: &mut LowerCtx<'_>, ty: TyRef) -> Item {
        let type_id = ty.type_id();

        let ident = format!("::generated::debug_{type_id}").into();
        let root_scope = ctx.type_info.scope_graph.root();
        let scope = ctx
            .type_info
            .scope_graph
            .wrap(root_scope, ScopeType::Function(ident));

        let mut lowerer = Lowerer {
            ctx,
            tmp_idx: 0,
            force_reference_return: false,
            // The debug fn doesn't need to access anything, so the
            // scope doesn't really matter.
            function_scope: scope,
            return_type: TyRef::UNIT,
            blocks: Vec::new(),
            variables: Vec::new(),
        };

        lowerer.generate_debug_body(ident, scope, ty);

        // We need a unified signature for all types, so we always expect pointers
        let ir_signature = Signature {
            parameters: vec![
                ("buf_ptr".into(), IrType::Pointer),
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

    fn generate_debug_body(
        &mut self,
        ident: Identifier,
        scope: ScopeRef,
        ty: TyRef,
    ) {
        self.blocks.push(Block {
            label: self.ctx.label_store.new_label(ident),
            instructions: Vec::new(),
        });

        let buf_ptr = Var {
            scope,
            kind: VarKind::Explicit("buf_ptr".into()),
        };

        let val_ptr = Var {
            scope,
            kind: VarKind::Explicit("val".into()),
        };

        match self.ctx.type_info.ty_pool.get(ty) {
            Ty::Unit => {
                self.emit_write_str(&buf_ptr, "()");
                self.emit_return(None);
            }
            Ty::Never => {
                // do nothing
                self.emit_return(None);
            }
            Ty::Tuple(fields) => {
                let fields = fields.clone();

                self.emit_write_str(&buf_ptr, "(".to_string());

                let mut builder = LayoutBuilder::new();
                for (i, ty) in fields.iter().enumerate() {
                    let Some(layout) = self.layout_of(*ty) else {
                        // The record is uninhabited, so this never runs
                        self.emit_return(None);
                        return;
                    };

                    let new_offset = builder.add(&layout);
                    let field_ptr =
                        self.offset(val_ptr.clone(), new_offset as u32);

                    if i != 0 {
                        self.emit_write_str(&buf_ptr, ", ".to_string());
                    }
                    self.call_debug_of(&buf_ptr, field_ptr, *ty);
                }

                // Add a trailing comma if it's a single element
                if fields.len() == 1 {
                    self.emit_write_str(&buf_ptr, ",)");
                } else {
                    self.emit_write_str(&buf_ptr, ")");
                }

                self.emit_return(None);
            }
            Ty::Record(fields) => {
                let fields = fields.clone();

                if fields.is_empty() {
                    self.emit_write_str(&buf_ptr, "{}");
                    self.emit_return(None);
                    return;
                }

                let mut builder = LayoutBuilder::new();
                for (i, (id, ty)) in fields.into_iter().enumerate() {
                    let Some(layout) = self.layout_of(ty) else {
                        // The record is uninhabited, so this never runs
                        self.emit_return(None);
                        return;
                    };

                    let new_offset = builder.add(&layout);
                    let field_ptr =
                        self.offset(val_ptr.clone(), new_offset as u32);

                    let prefix = if i == 0 { "{ " } else { ", " };
                    self.emit_write_str(&buf_ptr, format!("{prefix}{id}: "));
                    self.call_debug_of(&buf_ptr, field_ptr, ty);
                }
                self.emit_write_str(&buf_ptr, " }");
                self.emit_return(None);
            }
            Ty::Enum(variants) => {
                if variants.is_empty() {
                    self.emit_return(None);
                    return;
                }

                let variants = variants.clone();

                let current_label = self.current_label();
                let lbl_prefix = self
                    .ctx
                    .label_store
                    .wrap_internal(current_label, "debug".into());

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

                // Now read the discriminant so we can branch on it.
                let discriminant = self.new_tmp(IrType::U8);
                self.emit(Instruction::Read {
                    to: discriminant.clone(),
                    from: val_ptr.clone().into(),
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

                    if layouts.is_empty() {
                        self.emit_write_str(&buf_ptr, variant.0.as_str());
                    } else {
                        let mut builder = LayoutBuilder::new();
                        builder.add(&Layout::of::<u8>());

                        self.emit_write_str(
                            &buf_ptr,
                            format!("{}(", variant.0),
                        );
                        for (i, (ty, layout)) in
                            layouts.into_iter().enumerate()
                        {
                            if i > 0 {
                                self.emit_write_str(&buf_ptr, ", ");
                            }
                            let new_offset = builder.add(&layout);
                            let field_ptr = self
                                .offset(val_ptr.clone(), new_offset as u32);
                            self.call_debug_of(&buf_ptr, field_ptr, *ty);
                        }
                        self.emit_write_str(&buf_ptr, ")");
                    }

                    self.emit_return(None);
                }
            }
            Ty::Primitive(_) | Ty::List(_) | Ty::Runtime(_) => {
                let debug_fn = self.get_runtime_debug(ty);
                self.emit(Instruction::Debug {
                    buf: buf_ptr.into(),
                    val: val_ptr.into(),
                    debug_fn,
                });
                self.emit_return(None);
            }
        }
    }

    fn get_runtime_debug(&mut self, ty: TyRef) -> DebugFn {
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
                Primitive::Asn => TypeId::of::<Asn>(),
                Primitive::IpAddr => TypeId::of::<IpAddr>(),
                Primitive::Prefix => TypeId::of::<Prefix>(),
            },
            Ty::List(_) => TypeId::of::<ErasedList>(),
            _ => unreachable!(),
        };

        let ty = self.ctx.runtime.get_runtime_type(id).unwrap();

        ty.debug_fn()
    }

    /// Emit an instruction that appends the constant `text` to the buffer
    fn emit_write_str(&mut self, buf_ptr: &Var, text: impl Into<String>) {
        self.emit(Instruction::WriteStr {
            buf: buf_ptr.clone().into(),
            string: text.into(),
            write_fn: write_str_to_buf,
        });
    }
}
