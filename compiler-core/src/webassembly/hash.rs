// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `hash(T)`: a structural hash generated for each type, consistent with
//! `_equal(T)` (equal values have equal hashes). It mirrors the code of the
//! equality, with the same dispatch on tags and the same field mapping. The
//! standard library declares it as
//! `@external(webassembly, "builtins", "hash") fn hash(x: a) -> Int` and uses
//! it for its hash tries.

use super::*;

pub(super) const HASH: &str = "hash";

/// How to hash a value of a type: inline for the types that are numbers in
/// wasm, by calling a generated function otherwise.
#[derive(Clone, Copy)]
pub(super) enum HashMethod {
    /// The bits of a float.
    Number(WasmNumber),
    /// A function is equal only to the same closure, which has no stable value
    /// to hash, so they all hash the same.
    Constant,
    Call(FunctionId),
    /// A hook of the runtime, which returns an `Int`.
    Hook(FunctionId),
}

pub(super) const SEED: i32 = 0x2545_F491;
const MULTIPLIER: i32 = 0x0100_0193;

impl Instructions<'_, '_> {
    /// Combines into the local `h` the hash that `hash` pushes:
    /// `h = (h ^ hash) * MULTIPLIER`.
    pub(super) fn hash_combine(&mut self, h: LocalId, hash: impl FnOnce(&mut Self)) -> &mut Self {
        hash(self.local_get(h));
        self.i32_xor().i32_const(MULTIPLIER).i32_mul().local_set(h)
    }
}

impl<'a> Generator<'a> {
    /// The `hash` external with the type `fn(T) -> Int`, for the `Int` `int`.
    pub(super) fn function_hash_external(
        &mut self,
        fn_type: &Arc<Type>,
        int: ProgramInt,
    ) -> FunctionId {
        let arg_type = only_param(fn_type);
        let generated =
            GeneratedFunction::HashExternal(self.val_type(&arg_type), int, TypeKey::new(&arg_type));
        self.function_generated(generated, |s| s.code_hash_external(&arg_type, int))
    }

    fn code_hash_external(&mut self, arg_type: &Arc<Type>, int: ProgramInt) -> FunctionId {
        let hash = self.hash_method(arg_type);
        let arg_vt = self.val_type(arg_type);
        let int_vt = int.val_type();
        // params
        let value = self.wasm_local(arg_vt);
        let mut function = Function::new(self, "_hash", &[value], &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(value);
        self.push_hash(&mut instructions, hash);
        let _ = instructions.i32_to_int();
        self.machine_to_int(&mut instructions, int);
        function.finish(self)
    }

    /// `[value] -> [i32]`.
    pub(super) fn push_hash(&mut self, instructions: &mut Instructions<'_, '_>, hash: HashMethod) {
        let mix = self.function_hash_mix();
        let _ = match hash {
            HashMethod::Number(WasmNumber::I32) => instructions.call(mix),
            HashMethod::Constant => instructions.drop().i32_const(SEED),
            HashMethod::Number(WasmNumber::I64) => {
                let fold = self.function_fold_i64();
                instructions.call(fold).call(mix)
            }
            // `-0.0 + 0.0` is `0.0`, as `0.0 == -0.0`
            HashMethod::Number(WasmNumber::F32) => instructions
                .f32_const(0.0)
                .f32_add()
                .f32_reinterpret()
                .call(mix),
            HashMethod::Number(WasmNumber::F64) => {
                let fold = self.function_fold_i64();
                instructions
                    .f64_const(0.0)
                    .f64_add()
                    .f64_reinterpret()
                    .call(fold)
                    .call(mix)
            }
            HashMethod::Call(function) => instructions.call(function),
            HashMethod::Hook(function) => {
                let _ = instructions.call(function);
                match self.base.int {
                    MachineInt::I32 => instructions,
                    MachineInt::I64 => {
                        let fold = self.function_fold_i64();
                        instructions.call(fold)
                    }
                }
            }
        };
    }

    /// `(i64) -> i32`: the two halves xored.
    fn function_fold_i64(&mut self) -> FunctionId {
        self.function_generated(GeneratedFunction::FoldI64, |s| {
            // params
            let value = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, "_fold_i64", &[value], &[ValType::I32]);
            let _ = function.extend_instructions(s).fold_i64(value);
            function.finish(s)
        })
    }

    pub(super) fn hash_method(&mut self, type_: &Arc<Type>) -> HashMethod {
        let (type_, kind) = self.value_kind(type_);
        let function = match kind {
            ValueKind::Int => match self.base.program_int {
                ProgramInt::Machine(int) => return HashMethod::Number(int.number()),
                ProgramInt::Big => self.function_integer_hash(),
            },
            ValueKind::Float => return HashMethod::Number(self.base.float.number()),
            ValueKind::Number(number) => return HashMethod::Number(number),
            ValueKind::UtfCodepoint | ValueKind::Enum(_) => {
                return HashMethod::Number(WasmNumber::I32);
            }
            ValueKind::Function { .. } => return HashMethod::Constant,
            ValueKind::Runtime(runtime_type) => {
                return HashMethod::Hook(self.function_hook(runtime_type, Hook::Hash, &type_));
            }
            ValueKind::String => self.function_hash(&type_, Self::code_string_hash),
            ValueKind::Tuple(types) => self.function_hash(&type_, |s| {
                let record = s.tuple_record(types);
                s.code_record_hash(&record)
            }),
            ValueKind::Array(element) => {
                self.function_hash(&type_, |s| s.code_array_hash(&element))
            }
            ValueKind::Struct { custom_type, args } => {
                let generated =
                    GeneratedFunction::Hash(self.val_type(&type_), TypeKey::new(&type_));
                let struct_type = type_.clone();
                self.function_generated_when_constructed(generated, &type_, 0, move |s| {
                    let record = s.struct_record(&struct_type, &custom_type, &args);
                    s.code_record_hash(&record)
                })
            }
            ValueKind::Union { .. } => self.function_hash(&type_, |s| s.code_union_hash(&type_)),
            ValueKind::Never => self.function_hash(&type_, |s| {
                let val_type = s.val_type(&type_);
                s.code_never(&[val_type], &[ValType::I32])
            }),
        };
        HashMethod::Call(function)
    }

    /// The function that hashes a value of `type_`, with the body of `code`.
    fn function_hash(
        &mut self,
        type_: &Arc<Type>,
        code: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        let generated = GeneratedFunction::Hash(self.val_type(type_), TypeKey::new(type_));
        self.function_generated(generated, code)
    }

    /// The finalizer of MurmurHash3, `(i32) -> i32`.
    pub(super) fn function_hash_mix(&mut self) -> FunctionId {
        self.function_generated(GeneratedFunction::HashMix, |s| s.code_hash_mix())
    }

    fn code_hash_mix(&mut self) -> FunctionId {
        // params
        let h = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_hash_mix", &[h], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        for (shift, multiplier) in [(16, 0x85eb_ca6b_u32 as i32), (13, 0xc2b2_ae35_u32 as i32)] {
            let _ = instructions
                .local_get(h)
                .local_get(h)
                .i32_const(shift)
                .i32_shr_u()
                .i32_xor()
                .i32_const(multiplier)
                .i32_mul()
                .local_set(h);
        }
        let _ = instructions
            .local_get(h)
            .local_get(h)
            .i32_const(16)
            .i32_shr_u()
            .i32_xor();
        function.finish(self)
    }

    /// FNV-1a over the code units, then mixed: over the bytes of the view
    /// with `utf8`, and over the UTF-16 units with `js_string`, which are not
    /// converted.
    fn code_string_hash(&mut self) -> FunctionId {
        let string_vt = self.base.string.val_type();
        let bytes_vt = self.base.bytes.val_type();
        let mix = self.function_hash_mix();
        // params
        let s = self.wasm_local(string_vt);
        // locals
        let bytes = self.wasm_local(bytes_vt);
        let i = self.wasm_local(ValType::I32);
        let end = self.wasm_local(ValType::I32);
        let h = self.wasm_local(ValType::I32);
        let utf8 = matches!(self.base.string, StringType::Utf8(_));
        let mut function = Function::new(self, "_hash_string", &[s], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.i32_const(0x811c_9dc5_u32 as i32).local_set(h);
        let _ = if utf8 {
            instructions
                .string_utf8_view(s, bytes, i, end)
                .local_get(i)
                .advance(end)
        } else {
            instructions.local_get(s).string_len().local_set(end)
        };
        #[rustfmt::skip]
        let _ = instructions
            .for_index(i, end, |loop_s| {
                let _ = loop_s.hash_combine(h, |unit| {
                    let _ = if utf8 {
                        unit.local_get(bytes).local_get(i).bytes_get()
                    } else {
                        unit.local_get(s).local_get(i).string_get()
                    };
                });
            })
            .local_get(h)
            .call(mix);
        function.finish(self)
    }

    /// Combines the hashes of the fields in order.
    fn code_record_hash(&mut self, record: &Record) -> FunctionId {
        let composite_vt = val_type_ref(record.type_id);
        let mix = self.function_hash_mix();
        // params
        let value = self.wasm_local(composite_vt);
        // locals
        let h = self.wasm_local(ValType::I32);
        let hashes = record
            .fields
            .iter()
            .map(|field| (field.index, self.hash_method(&field.type_)))
            .collect_vec();
        let mut function = Function::new(self, "_hash_composite", &[value], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.i32_const(SEED).local_set(h);
        for (field, hash) in hashes {
            let _ = instructions.hash_combine(h, |instructions| {
                let _ = instructions
                    .local_get(value)
                    .field_get(record.type_id, field);
                self.push_hash(instructions, hash);
            });
        }
        let _ = instructions.local_get(h).call(mix);
        function.finish(self)
    }

    /// `mix(_hash_into(value, SEED))`.
    fn code_union_hash(&mut self, type_: &Arc<Type>) -> FunctionId {
        let hash_into = self.function_union_hash_into(type_);
        let union_vt = self.val_type(type_);
        let mix = self.function_hash_mix();
        // params
        let value = self.wasm_local(union_vt);
        let mut function = Function::new(self, "_hash_union", &[value], &[ValType::I32]);
        let _ = function
            .extend_instructions(self)
            .local_get(value)
            .i32_const(SEED)
            .call(hash_into)
            .call(mix);
        function.finish(self)
    }

    /// `_hash_into(T)` of a union: `fn(T, h) -> h`, combining the hash of the
    /// value into `h`.
    fn function_union_hash_into(&mut self, type_: &Arc<Type>) -> FunctionId {
        let generated = GeneratedFunction::HashInto(self.val_type(type_), TypeKey::new(type_));
        let type_ = type_.clone();
        self.function_generated(generated, |s| s.code_union_hash_into(&type_))
    }

    /// Dispatches on the tag to the `_hash_into` of the variant, with a tail
    /// call.
    fn code_union_hash_into(&mut self, type_: &Arc<Type>) -> FunctionId {
        let (custom_type, args) = self.definition_expect(type_);
        let functions = self.union_functions(
            type_,
            &custom_type,
            &args,
            |s, index, constructor, record| {
                let key = TypeKey::variant(type_, &constructor.name);
                let generated = GeneratedFunction::HashInto(val_type_ref(record.type_id), key);
                let parent = type_.clone();
                s.function_generated_when_constructed(generated, type_, index, move |s| {
                    s.code_variant_hash_into(record, index as i32, &parent)
                })
            },
        );
        let union_vt = self.val_type(type_);
        // params
        let value = self.wasm_local(union_vt);
        let h = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_hash_into_union", &[value, h], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        if let Some(null_tag) = self.union_layout(type_).null() {
            // The fields of the null variant, of unit types, have the value 0.
            let hashes = self
                .variant_record(type_, &custom_type, null_tag, &args)
                .types()
                .map(|type_| self.hash_method(type_))
                .collect_vec();
            let _ = instructions.local_get(value).ref_is_null().if_(|body| {
                let _ = body.hash_combine(h, |body| {
                    let _ = body.i32_const(SEED ^ null_tag as i32);
                });
                for hash in hashes {
                    let _ = body.hash_combine(h, |body| {
                        let _ = body.i32_const(0);
                        self.push_hash(body, hash);
                    });
                }
                let _ = body.local_get(h).return_();
            });
        }
        let _ =
            instructions
                .union_tag(&functions, value)
                .union_tail_call(functions, &[value], &[h]);
        function.finish(self)
    }

    /// `fn(variant, h) -> h`: combines the tag and the hashes of the fields
    /// into `h`. A field of the type of the union (the rest of a list) is
    /// combined last, with a tail call, so that long lists don't overflow the
    /// stack.
    fn code_variant_hash_into(
        &mut self,
        record: Record,
        tag: i32,
        parent: &Arc<Type>,
    ) -> FunctionId {
        let Record { type_id, fields } = record;
        let variant_vt = val_type_ref(type_id);
        // params
        let value = self.wasm_local(variant_vt);
        let h = self.wasm_local(ValType::I32);
        let last = fields.iter().rposition(|field| field.type_.same_as(parent));
        let hashes = fields
            .iter()
            .enumerate()
            .filter(|(position, _)| Some(*position) != last)
            .map(|(_, field)| (field.index, self.hash_method(&field.type_)))
            .collect_vec();
        let mut function = Function::new(self, "_hash_into_variant", &[value, h], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.hash_combine(h, |instructions| {
            let _ = instructions.i32_const(SEED ^ tag);
        });
        for (field, hash) in hashes {
            let _ = instructions.hash_combine(h, |instructions| {
                let _ = instructions.local_get(value).field_get(type_id, field);
                self.push_hash(instructions, hash);
            });
        }
        if let Some(last) = last.and_then(|last| fields.get(last)) {
            let hash_into = self.function_union_hash_into(parent);
            let _ = instructions
                .local_get(value)
                .field_get(type_id, last.index)
                .local_get(h)
                .return_call(hash_into);
        } else {
            let _ = instructions.local_get(h);
        }
        function.finish(self)
    }
}
