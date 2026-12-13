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
    fn eq_tail(&mut self, eq: Eq) -> &mut Self {
        match eq {
            Eq::Call(func) => self.return_call(func),
            Eq::I32 | Eq::Int | Eq::Float | Eq::I64 | Eq::F32 | Eq::F64 | Eq::Ref => self.eq(eq),
        }
    }
}

impl<'a> Generator<'a> {
    pub(super) fn function_eq(&mut self, type_: &Arc<Type>) -> Eq {
        let (type_, kind) = self.value_kind(type_);
        let function = match kind {
            ValueKind::Int => return Eq::Int,
            ValueKind::Float => return Eq::Float,
            ValueKind::UtfCodepoint | ValueKind::Enum(_) => return Eq::I32,
            ValueKind::Number(number) => {
                return match number {
                    WasmNumber::I32 => Eq::I32,
                    WasmNumber::I64 => Eq::I64,
                    WasmNumber::F32 => Eq::F32,
                    WasmNumber::F64 => Eq::F64,
                };
            }
            // Functions are equal when they are the same closure.
            ValueKind::Function { .. } => return Eq::Ref,
            ValueKind::Runtime(runtime_type) => {
                let fn_type = type_::fn_(vec![type_.clone(), type_], type_::bool());
                self.function_hook(runtime_type, runtime_type.hooks().equal, fn_type)
            }
            ValueKind::String => self.function_equal(&type_, Self::code_string_eq),
            ValueKind::Tuple(types) => self.function_equal(&type_, |s| {
                let record = s.tuple_record(types);
                s.code_record_eq(record, None)
            }),
            ValueKind::Array(element) => self.function_equal(&type_, |s| s.code_array_eq(&element)),
            ValueKind::Struct { custom_type, args } => {
                let builtin = BuiltinFunction::Equal(self.val_type(&type_), TypeKey::new(&type_));
                let parent = type_.clone();
                self.get_function_constructor(builtin, &type_, 0, move |s| {
                    let record = s.struct_record(&parent, &custom_type, &args);
                    s.code_record_eq(record, Some(&parent))
                })
            }
            ValueKind::Union { custom_type, args } => {
                self.function_equal(&type_, |s| s.code_union_eq(&type_, &custom_type, &args))
            }
            ValueKind::Never => self.function_equal(&type_, |s| {
                let val_type = s.val_type(&type_);
                s.code_never(&[val_type, val_type], &[BOOL_VALTYPE])
            }),
        };
        Eq::Call(function)
    }

    /// The function that compares values of `type_`, with the body of `code`.
    fn function_equal(
        &mut self,
        type_: &Arc<Type>,
        code: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        let builtin = BuiltinFunction::Equal(self.val_type(type_), TypeKey::new(type_));
        self.get_function_builtin(builtin, code)
    }

    fn function_variant_eq(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        index: usize,
        args: &[Arc<Type>],
    ) -> (TypeId, FunctionId) {
        let record = self.variant_record(type_, custom_type, index, args);
        let type_index = record.type_index;
        let key = TypeKey::variant(type_, &constructor_at(custom_type, index).name);
        let builtin = BuiltinFunction::Equal(val_type_ref(type_index), key);
        let union_type = type_.clone();
        let eq_index = self.get_function_constructor(builtin, type_, index, move |s| {
            s.code_record_eq(record, Some(&union_type))
        });
        (type_index, eq_index)
    }

    /// The equality of the fields of a struct, a tuple or a variant of the
    /// union `parent`. The last field compared is a field of type
    /// `parent` when there is one (the rest of a list), otherwise the last
    /// field, and it is compared with a tail call, so comparing a long list
    /// doesn't grow the stack.
    fn code_record_eq(&mut self, record: Record, parent: Option<&Arc<Type>>) -> FunctionId {
        // The fields of unit types are not stored, and are always equal.
        let Record { type_index, fields } = record;
        let fields = fields
            .iter()
            .filter_map(|field| Some((&field.type_, field.index?)))
            .collect_vec();
        let composite_vt = val_type_ref(type_index);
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
            .return_if(true);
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
                let _ = instructions.eq_tail(eq);
                return function.finish(self);
            }
            #[rustfmt::skip]
            let _ = instructions
                .eq(eq)
                .bool_not()
                .return_if(false);
        }
        let _ = instructions.bool_const(true);
        function.finish(self)
    }

    fn code_union_eq(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> FunctionId {
        let supertype_index = self.mono_union_supertype_index(type_, custom_type);
        let layout = self.union_layout(type_);
        let null_tag = layout.null();
        let tagged = layout.is_tagged();
        let composite_vt = if null_tag.is_some() {
            val_type_ref_nullable(supertype_index)
        } else {
            val_type_ref(supertype_index)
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
        for i in 0..custom_type.constructors.len() {
            if null_tag == Some(i) {
                variant_eqs.push(None);
            } else {
                let (type_index, eq_index) = self.function_variant_eq(type_, custom_type, i, args);
                variant_eqs.push(Some((type_index, eq_index)));
            }
        }

        let mut function = Function::new(self, "_equal_union", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(a)
            .local_get(b)
            .ref_eq()
            .return_if(true);

        if null_tag.is_some() {
            // If either is null but not both (ref_eq already handled both-null)
            let _ = instructions
                .local_get(a)
                .ref_is_null()
                .local_get(b)
                .ref_is_null()
                .i32_or()
                .return_if(false);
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
                .return_call(eq_index);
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
            .return_if(false);

        // Dispatch on tag: for each non-null variant, check tag == i and call its eq.
        for (i, info) in variant_eqs.iter().enumerate() {
            if let Some((type_index, eq_index)) = info {
                let type_index = *type_index;
                let eq_index = *eq_index;
                let _ = instructions
                    .local_get(tag)
                    .i32_const(i as i32)
                    .i32_eq()
                    .if_(|body| {
                        let _ = body
                            .local_get(a)
                            .ref_cast_non_null(HeapType::Concrete(type_index))
                            .local_get(b)
                            .ref_cast_non_null(HeapType::Concrete(type_index))
                            .return_call(eq_index);
                    });
            }
        }
        let _ = instructions.bool_const(false);
        function.finish(self)
    }
}
