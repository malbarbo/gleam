// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `==`: a function generated for each type that compares the fields of two
//! values. The equality of a number is an instruction, and the one of a type of
//! the runtime is its hook, see `runtime`.

use super::*;

#[derive(Clone, Copy)]
pub(super) enum Eq {
    I32,
    Int,
    Float,
    /// The bits of the external numbers `I64`, `F32` and `F64`.
    I64,
    F32,
    F64,
    Ref,
    Call(FunctionId),
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn eq(&mut self, eq: Eq) -> &mut Self {
        match eq {
            Eq::I32 => self.i32_eq(),
            Eq::Int => self.int_eq(),
            Eq::Float => self.float_eq(),
            Eq::Ref => self.ref_eq(),
            Eq::I64 => {
                let _ = self.seq.as_mut().binop(BinaryOp::I64Eq);
                self
            }
            Eq::F32 => {
                let _ = self.seq.as_mut().binop(BinaryOp::F32Eq);
                self
            }
            Eq::F64 => {
                let _ = self.seq.as_mut().binop(BinaryOp::F64Eq);
                self
            }
            Eq::Call(func) => self.call(func),
        }
    }

    /// `[a, b] -> [Bool]`, returning the result: a tail call when the
    /// equality is a call.
    pub(super) fn eq_tail(&mut self, eq: Eq) -> &mut Self {
        match eq {
            Eq::Call(func) => self.return_call(func),
            Eq::I32 | Eq::Int | Eq::Float | Eq::I64 | Eq::F32 | Eq::F64 | Eq::Ref => self.eq(eq),
        }
    }
}

impl<'a> Generator<'a> {
    pub(super) fn function_eq(&mut self, type_: &Arc<Type>) -> Eq {
        if let Some(representation) = self.representation(type_) {
            return self.function_eq(&representation);
        } else if let Some((module, hooks)) = self.type_hooks(type_) {
            let fn_type = type_::fn_(vec![type_.clone(), type_.clone()], type_::bool());
            return Eq::Call(self.function_hook(&module, hooks.equal, fn_type));
        } else if type_.fn_types().is_some() {
            // Functions are equal when they are the same closure
            return Eq::Ref;
        } else if type_.is_int() {
            return Eq::Int;
        } else if type_.is_float() {
            return Eq::Float;
        } else if type_.is_utf_codepoint() {
            return Eq::I32;
        } else if let Some((CustomType::Enum { .. }, _)) = self.custom_type(type_) {
            return Eq::I32;
        } else if let Some((CustomType::External { val_type, .. }, _)) = self.custom_type(type_) {
            return match val_type {
                ValType::I32 => Eq::I32,
                ValType::I64 => Eq::I64,
                ValType::F32 => Eq::F32,
                ValType::F64 => Eq::F64,
                ValType::V128 | ValType::Ref(_) => {
                    panic!("values of type {val_type:?} can't be compared")
                }
            };
        }

        let builtin = BuiltinFunction::Equal(self.val_type(type_), TypeKey::new(type_));
        let index = if self.is_struct(type_) {
            let struct_type = type_.clone();
            self.get_function_constructor(builtin, type_, 0, move |s| s.code_eq(&struct_type))
        } else {
            let type_ = type_.clone();
            self.get_function_builtin(builtin, |s| s.code_eq(&type_))
        };
        Eq::Call(index)
    }

    fn function_variant_eq(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        constructor: &TypedRecordConstructor,
        args: &[Arc<Type>],
    ) -> (TypeId, FunctionId) {
        let (_, type_index, types) =
            self.union_subtype_index(type_, custom_type, constructor, args);
        let layout = self.union_layout(type_);
        let variant_index = custom_type
            .constructors
            .iter()
            .position(|c| c.name == constructor.name)
            .expect("constructor in union");
        let mapping = layout.fields(variant_index).to_vec();
        let key = TypeKey::variant(type_, &constructor.name);
        let builtin = BuiltinFunction::Equal(self.val_type_ref(type_index), key);
        let union_type = type_.clone();
        let eq_index = self.get_function_constructor(builtin, type_, variant_index, move |s| {
            s.code_composite_or_union_eq(type_index, Some(&mapping), types, Some(&union_type))
        });
        (type_index, eq_index)
    }

    fn code_eq(&mut self, type_: &Arc<Type>) -> FunctionId {
        if type_.is_string() {
            self.code_string_eq()
        } else if let Some(types) = type_.tuple_types() {
            let type_index = self.tuple_type_index(types.clone());
            self.code_composite_or_union_eq(type_index, None, types, None)
        } else if is_never_type(type_) {
            let val_type = self.val_type(type_);
            self.code_never(&[val_type, val_type], &[BOOL_VALTYPE])
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            match custom_type {
                CustomType::Struct {
                    custom_type,
                    constructor,
                } => {
                    let (type_index, types) =
                        self.mono_struct_type_index(type_, &custom_type, &constructor, &args);
                    self.code_composite_or_union_eq(type_index, None, types, Some(type_))
                }
                CustomType::Union { custom_type, .. } => {
                    let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                    self.code_union_eq(type_, supertype_index, &custom_type, &args)
                }
                CustomType::Array => {
                    let element = args.first().expect("array element type");
                    self.code_array_eq(element)
                }
                CustomType::External { .. }
                | CustomType::Runtime { .. }
                | CustomType::Enum { .. } => {
                    panic!("external/enum types should not reach code generation")
                }
            }
        } else {
            panic!("unexpected type should not reach equality code generation")
        }
    }

    /// The equality of the fields `types` of a struct, a tuple or a variant
    /// of the union `parent`. The last field compared is a field of type
    /// `parent` when there is one (the rest of a list), otherwise the last
    /// field, and it is compared with a tail call, so comparing a long list
    /// doesn't grow the stack.
    fn code_composite_or_union_eq(
        &mut self,
        type_index: TypeId,
        field_mapping: Option<&[Option<u32>]>,
        types: Vec<Arc<Type>>,
        parent: Option<&Arc<Type>>,
    ) -> FunctionId {
        // The fields of unit types are not stored, and are always equal.
        let field_indices = field_mapping.map_or_else(|| self.field_indices(&types), <[_]>::to_vec);
        let fields = types
            .iter()
            .zip(field_indices)
            .filter_map(|(type_, field)| Some((type_, field?)))
            .collect_vec();
        let composite_vt = self.val_type_ref(type_index);
        // params
        let a = self.wasm_local(composite_vt); // composite
        let b = self.wasm_local(composite_vt); // composite
        // return Bool
        let mut function = Function::new(self, "_equal_composite", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(a)
            .local_get(b)
            .ref_eq()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .bool_const(true)
                    .return_();
            });
        let last = parent
            .and_then(|parent| fields.iter().rposition(|(type_, _)| type_.same_as(parent)))
            .or(fields.len().checked_sub(1));
        let order = fields
            .iter()
            .enumerate()
            .filter(|(index, _)| Some(*index) != last)
            .chain(last.and_then(|last| fields.get(last).map(|field| (last, field))));
        for (index, (type_, field_index)) in order {
            let field_index = *field_index;
            let eq = self.function_eq(type_);
            let _ = instructions
                .local_get(a)
                .struct_get(type_index, field_index)
                .local_get(b)
                .struct_get(type_index, field_index);
            if Some(index) == last {
                let _ = instructions.eq_tail(eq).end();
                return function.finish(self);
            }
            #[rustfmt::skip]
            let _ = instructions
                .eq(eq)
                .bool_not()
                .if_(InstrSeqType::Simple(None), |body| {
                    let _ = body
                        .bool_const(false)
                        .return_();
                });
        }
        let _ = instructions.bool_const(true).end();
        function.finish(self)
    }

    fn code_union_eq(
        &mut self,
        type_: &Arc<Type>,
        supertype_index: TypeId,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> FunctionId {
        let layout = self.union_layout(type_);
        let null_tag = layout.null_tag;
        let tagged = layout.tagged;
        let composite_vt = if null_tag.is_some() {
            self.val_type_ref_nullable(supertype_index)
        } else {
            self.val_type_ref(supertype_index)
        };
        // params
        let a = self.wasm_local(composite_vt); // union
        let b = self.wasm_local(composite_vt); // union
        // locals
        let tag = self.wasm_local(ValType::I32);
        // return Bool

        // Pre-compute variant eq pairs for non-null constructors
        let mut variant_eqs: Vec<Option<(TypeId, FunctionId)>> =
            Vec::with_capacity(custom_type.constructors.len());
        for (i, constructor) in custom_type.constructors.iter().enumerate() {
            if null_tag == Some(i) {
                variant_eqs.push(None);
            } else {
                let (type_index, eq_index) =
                    self.function_variant_eq(type_, custom_type, constructor, args);
                variant_eqs.push(Some((type_index, eq_index)));
            }
        }

        let mut function = Function::new(self, "_equal_union", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(a).local_get(b).ref_eq().if_(
            InstrSeqType::Simple(None),
            |body| {
                let _ = body.bool_const(true).return_();
            },
        );

        if null_tag.is_some() {
            // If either is null but not both (ref_eq already handled both-null)
            let _ = instructions
                .local_get(a)
                .ref_is_null()
                .local_get(b)
                .ref_is_null()
                .i32_or()
                .if_(InstrSeqType::Simple(None), |body| {
                    let _ = body.bool_const(false).return_();
                });
        }

        if !tagged {
            // The values are of the only variant that is not null.
            let (type_index, eq_index) = variant_eqs
                .into_iter()
                .flatten()
                .exactly_one()
                .expect("one variant that is not null");
            let _ = instructions
                .local_get(a)
                .ref_cast_non_null(HeapType::Concrete(type_index))
                .local_get(b)
                .ref_cast_non_null(HeapType::Concrete(type_index))
                .return_call(eq_index)
                .end();
            return function.finish(self);
        }

        let _ = instructions
            .local_get(a)
            .ref_as_non_null()
            .struct_get(supertype_index, 0)
            .local_tee(tag)
            .local_get(b)
            .ref_as_non_null()
            .struct_get(supertype_index, 0)
            .i32_ne()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body.bool_const(false).return_();
            });

        // Dispatch on tag: for each non-null variant, check tag == i and call its eq.
        for (i, info) in variant_eqs.iter().enumerate() {
            if let Some((type_index, eq_index)) = info {
                let type_index = *type_index;
                let eq_index = *eq_index;
                let _ = instructions
                    .local_get(tag)
                    .i32_const(i as i32)
                    .i32_eq()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .local_get(a)
                            .ref_cast_non_null(HeapType::Concrete(type_index))
                            .local_get(b)
                            .ref_cast_non_null(HeapType::Concrete(type_index))
                            .return_call(eq_index);
                    });
            }
        }
        let _ = instructions.bool_const(false).end();
        function.finish(self)
    }
}
