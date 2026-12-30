// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `==`: a function generated for each type that compares the fields of two
//! values. The equality of a number is an instruction, and the one of a type of
//! the runtime is its hook, see `runtime`.

use super::*;

#[derive(Clone, Copy)]
pub(super) enum EqMethod {
    Number(WasmNumber),
    Ref,
    Call(FunctionId),
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn eq(&mut self, eq: EqMethod) -> &mut Self {
        let op = match eq {
            EqMethod::Number(WasmNumber::I32) => BinaryOp::I32Eq,
            EqMethod::Number(WasmNumber::I64) => BinaryOp::I64Eq,
            EqMethod::Number(WasmNumber::F32) => BinaryOp::F32Eq,
            EqMethod::Number(WasmNumber::F64) => BinaryOp::F64Eq,
            EqMethod::Ref => return self.ref_eq(),
            EqMethod::Call(function) => return self.call(function),
        };
        let _ = self.seq.as_mut().binop(op);
        self
    }

    /// `[a, b] -> [Bool]`, returning the result: a tail call when the
    /// equality is a call.
    fn eq_tail(&mut self, eq: EqMethod) -> &mut Self {
        match eq {
            EqMethod::Call(function) => self.return_call(function),
            EqMethod::Number(_) | EqMethod::Ref => self.eq(eq),
        }
    }
}

impl<'a> Generator<'a> {
    pub(super) fn eq_method(&mut self, type_: &Arc<Type>) -> EqMethod {
        let (type_, kind) = self.value_kind(type_);
        let function = match kind {
            ValueKind::Int => match self.base.program_int {
                ProgramInt::Machine(int) => return EqMethod::Number(int.number()),
                ProgramInt::Big => self.function_integer_equal(),
            },
            ValueKind::Float => return EqMethod::Number(self.base.float.number()),
            ValueKind::UtfCodepoint | ValueKind::Enum(_) => {
                return EqMethod::Number(WasmNumber::I32);
            }
            ValueKind::Number(number) => return EqMethod::Number(number),
            // Functions are equal when they are the same closure.
            ValueKind::Function { .. } => return EqMethod::Ref,
            ValueKind::Runtime(runtime_type) => {
                self.function_hook(runtime_type, Hook::Equal, &type_)
            }
            ValueKind::String => self.function_eq(&type_, Self::code_string_eq),
            ValueKind::Tuple(types) => self.function_eq(&type_, |s| {
                let record = s.tuple_record(types);
                s.code_record_eq(record, None)
            }),
            ValueKind::Array(element) => self.function_eq(&type_, |s| s.code_array_eq(&element)),
            ValueKind::Struct { custom_type, args } => {
                let generated =
                    GeneratedFunction::Equal(self.val_type(&type_), TypeKey::new(&type_));
                let parent = type_.clone();
                self.function_generated_when_constructed(generated, &type_, 0, move |s| {
                    let record = s.struct_record(&parent, &custom_type, &args);
                    s.code_record_eq(record, Some(&parent))
                })
            }
            ValueKind::Union { custom_type, args } => {
                self.function_eq(&type_, |s| s.code_union_eq(&type_, &custom_type, &args))
            }
            ValueKind::Never => self.function_eq(&type_, |s| {
                let val_type = s.val_type(&type_);
                s.code_never(&[val_type, val_type], &[BOOL_VALTYPE])
            }),
        };
        EqMethod::Call(function)
    }

    /// The function that compares values of `type_`, with the body of `code`.
    fn function_eq(
        &mut self,
        type_: &Arc<Type>,
        code: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        let generated = GeneratedFunction::Equal(self.val_type(type_), TypeKey::new(type_));
        self.function_generated(generated, code)
    }

    /// The equality of the fields of a struct, a tuple or a variant of the
    /// union `parent`. The last field compared is a field of type
    /// `parent` when there is one (the rest of a list), otherwise the last
    /// field, and it is compared with a tail call, so comparing a long list
    /// doesn't grow the stack.
    fn code_record_eq(&mut self, record: Record, parent: Option<&Arc<Type>>) -> FunctionId {
        // The fields of unit types are not stored, and are always equal.
        let Record { type_id, fields } = record;
        let fields = fields
            .iter()
            .filter_map(|field| Some((&field.type_, field.index?)))
            .collect_vec();
        let composite_vt = val_type_ref(type_id);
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
            let eq = self.eq_method(type_);
            let _ = instructions
                .local_get(a)
                .struct_get(type_id, field_index)
                .local_get(b)
                .struct_get(type_id, field_index);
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
        custom_type: &Rc<TypedCustomType>,
        args: &[Arc<Type>],
    ) -> FunctionId {
        let functions =
            self.union_functions(type_, custom_type, args, |s, index, constructor, record| {
                let key = TypeKey::variant(type_, &constructor.name);
                let generated = GeneratedFunction::Equal(val_type_ref(record.type_id), key);
                let parent = type_.clone();
                s.function_generated_when_constructed(generated, type_, index, move |s| {
                    s.code_record_eq(record, Some(&parent))
                })
            });
        let union_vt = self.val_type(type_);
        // params
        let a = self.wasm_local(union_vt);
        let b = self.wasm_local(union_vt);
        let has_null = self.union_layout(type_).null().is_some();
        let mut function = Function::new(self, "_equal_union", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(a)
            .local_get(b)
            .ref_eq()
            .return_if(true);

        if has_null {
            // If either is null but not both (ref_eq already handled both-null)
            let _ = instructions
                .local_get(a)
                .ref_is_null()
                .local_get(b)
                .ref_is_null()
                .i32_or()
                .return_if(false);
        }

        if let UnionFunctions::Tagged { union, tag, .. } = functions {
            let _ = instructions
                .local_get(a)
                .ref_as_non_null()
                .union_tag_get(union)
                .local_tee(tag)
                .local_get(b)
                .ref_as_non_null()
                .union_tag_get(union)
                .i32_ne()
                .return_if(false);
        }
        let _ = instructions.union_tail_call(functions, &[a, b], &[]);
        function.finish(self)
    }
}
