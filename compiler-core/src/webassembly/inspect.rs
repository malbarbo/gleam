// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `string.inspect` and the text of the values that `echo` and the failures
//! show: a function generated for each type writes the text of a value, its
//! repr, to the linear memory.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn function_inspect(&mut self, fn_type: &Arc<Type>) -> FunctionId {
        let arg_type = only_param(fn_type);
        let builtin = BuiltinFunction::Inspect(self.val_type(&arg_type), TypeKey::new(&arg_type));
        self.get_function_builtin(builtin, |s| s.code_inspect(&arg_type))
    }

    /// `string.inspect` with `inspect = { module, function }`, the call of
    /// the function with the value as `Dynamic`.
    pub(super) fn function_inspect_hook(
        &mut self,
        fn_type: &Arc<Type>,
        hook: &HookFunction,
    ) -> FunctionId {
        let arg_type = only_param(fn_type);
        let builtin =
            BuiltinFunction::InspectHook(self.val_type(&arg_type), TypeKey::new(&arg_type));
        self.get_function_builtin(builtin, |s| {
            let cast = s.function_dynamic_cast(&arg_type);
            let function = s.function_named(&hook.module, &hook.name, &hook.type_);
            let arg_vt = s.val_type(&arg_type);
            let value = s.wasm_local(arg_vt);
            let string_vt = s.repr.string.val_type();
            let mut code = Function::new(s, "_inspect", &[value], &[string_vt]);
            let _ = code
                .extend_instructions(s)
                .local_get(value)
                .call(cast)
                .call(function);
            code.finish(s)
        })
    }

    fn code_inspect(&mut self, arg_type: &Arc<Type>) -> FunctionId {
        let repr_index = self.function_repr(arg_type);
        let arena_mark = self.rust_function(ARENA_MARK);
        let memory_to_string =
            self.get_function_builtin_external(BuiltinFunctionExternal::MemoryToString);

        let arg_vt = self.val_type(arg_type);
        let string_vt = self.repr.string.val_type();
        // params
        let value = self.wasm_local(arg_vt);
        // locals
        let ptr = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_inspect", &[value], &[string_vt]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .call(arena_mark)
            .local_set(ptr)
            .local_get(ptr)
            .local_get(value)
            .local_get(ptr)
            .call(repr_index)
            .call(memory_to_string);
        function.finish(self)
    }

    /// The function that writes the text of a value of `type_` to the memory.
    /// It takes the value and the address, and gives the number of bytes.
    pub(super) fn function_repr(&mut self, type_: &Arc<Type>) -> FunctionId {
        let (type_, kind) = self.value_kind(type_);
        let builtin = BuiltinFunction::Repr(self.val_type(&type_), TypeKey::new(&type_));
        match kind {
            ValueKind::Int => self.get_function_builtin(builtin, |s| {
                s.code_number_repr("_repr_int", s.repr.int.number())
            }),
            ValueKind::Float => self.get_function_builtin(builtin, |s| {
                s.code_number_repr("_repr_float", s.repr.float.number())
            }),
            ValueKind::String => self.get_function_builtin(builtin, Self::code_string_repr),
            ValueKind::UtfCodepoint => {
                self.get_function_builtin(builtin, |s| {
                    // `//utfcodepoint(c)` has at most 20 bytes
                    s.code_rust_repr("_repr_utf_code_point", ValType::I32, UTF_CODEPOINT_REPR, 20)
                })
            }
            ValueKind::Function { params } => {
                self.get_function_builtin(builtin, |s| s.code_function_repr(&type_, params))
            }
            ValueKind::Tuple(types) => {
                self.get_function_builtin(builtin, |s| s.code_tuple_repr(types))
            }
            ValueKind::Array(element) => {
                self.get_function_builtin(builtin, |s| s.code_array_repr(&element))
            }
            ValueKind::Number(number) => {
                self.get_function_builtin(builtin, |s| s.code_number_repr("_repr_external", number))
            }
            ValueKind::Enum(values) => {
                self.get_function_builtin(builtin, |s| s.code_enum_repr(&values))
            }
            ValueKind::Struct { custom_type, args } => {
                let struct_type = type_.clone();
                self.get_function_constructor(builtin, &type_, 0, move |s| {
                    let constructor = constructor_at(&custom_type, 0);
                    let record = s.struct_record(&struct_type, &custom_type, &args);
                    s.code_record_repr(&constructor.name, &labels(constructor), record)
                })
            }
            ValueKind::Union { custom_type, args } => {
                self.get_function_builtin(builtin, |s| match type_.list_type() {
                    Some(item) if item.is_int() => s.code_charlist_repr(),
                    Some(item) => s.code_list_repr(&item),
                    None => s.code_union_repr(&type_, &custom_type, &args),
                })
            }
            ValueKind::Runtime(runtime_type) => self.get_function_builtin(builtin, |s| {
                let fn_type = type_::fn_(vec![type_.clone()], type_::string());
                let inspect = s.function_hook(runtime_type, runtime_type.hooks().inspect, fn_type);
                s.code_repr_hook(&type_, inspect)
            }),
            ValueKind::Never => self.get_function_builtin(builtin, |s| {
                let val_type = s.val_type(&type_);
                s.code_never(&[val_type, ValType::I32], &[ValType::I32])
            }),
        }
    }

    fn code_number_repr(&mut self, name: &str, number: WasmNumber) -> FunctionId {
        let to_str = match number {
            WasmNumber::I32 => I32_TO_STR,
            WasmNumber::I64 => I64_TO_STR,
            WasmNumber::F32 => F32_TO_STR,
            WasmNumber::F64 => F64_TO_STR,
        };
        // The longest text of a number is shorter than 64 bytes.
        self.code_rust_repr(name, number.val_type(), to_str, 64)
    }

    /// The repr `name` of a value of type `value_vt` whose text, of at most
    /// `max_size` bytes, the function `to_str` of the runtime in Rust writes.
    fn code_rust_repr(
        &mut self,
        name: &str,
        value_vt: ValType,
        to_str: &str,
        max_size: i32,
    ) -> FunctionId {
        let to_str = self.rust_function(to_str);
        // params
        let value = self.wasm_local(value_vt);
        let ptr = self.wasm_local(ValType::I32);
        // locals
        let needed = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, name, &[value, ptr], &[ValType::I32]);
        let _ = function
            .extend_instructions(self)
            .local_get(ptr)
            .i32_const(max_size)
            .i32_add()
            .ensure_memory(needed)
            .local_get(value)
            .local_get(ptr)
            .call(to_str);
        function.finish(self)
    }

    fn code_string_repr(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        // params
        let s = self.wasm_local(string_vt); // String
        let ptr = self.wasm_local(ValType::I32); // I32
        // locals
        let bytes = self.wasm_local(self.repr.bytes.val_type());
        let off = self.wasm_local(ValType::I32); // I32
        let len = self.wasm_local(ValType::I32); // I32
        let i = self.wasm_local(ValType::I32); // I32
        let dest = self.wasm_local(ValType::I32); // I32
        let needed = self.wasm_local(ValType::I32); // I32
        let escape = Escape {
            bytes,
            off,
            len,
            i,
            byte: self.wasm_local(ValType::I32),
            next: self.wasm_local(ValType::I32),
            digit: self.wasm_local(ValType::I32),
            dest,
        };
        // return I32 - number of written bytes

        let mut function = Function::new(self, "_repr_string", &[s, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .string_utf8_view(s, bytes, off, len)
            // max output = ptr + 2 + len * 8, as a byte can become `\u{00XX}`
            .local_get(ptr)
            .local_get(len)
            .i32_const(8)
            .i32_mul()
            .i32_add()
            .i32_const(2)
            .i32_add()
            .ensure_memory(needed)
            .local_get(ptr)
            .local_tee(dest)
            .byte_store(b'"')
            .i32_inc(dest)
            .i32_const(0)
            .local_set(i)
            // while i <= len
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .local_get(len)
                    .i32_lt_u()
                    .if_(|body| {
                        let _ = body
                            .write_escaped(&escape)
                            .i32_inc(i)
                            .br(loop_id);
                    });
            })
            .write_byte(dest, b'"')
            .local_get(dest)
            .local_get(ptr)
            .i32_sub();

        function.finish(self)
    }

    /// The repr of a type whose text is given by its `inspect` hook, a Gleam
    /// function of the runtime. The hook can inspect values itself, which
    /// writes after the top of the arena, so the top is first moved past
    /// `ptr`, where this repr writes.
    fn code_repr_hook(&mut self, type_: &Arc<Type>, inspect: FunctionId) -> FunctionId {
        let arena_mark = self.rust_function(ARENA_MARK);
        let arena_release = self.rust_function(ARENA_RELEASE);
        let cabi_realloc = self.rust_function(CABI_REALLOC);
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let value_vt = self.val_type(type_);
        let string_vt = self.repr.string.val_type();
        // params
        let value = self.wasm_local(value_vt);
        let ptr = self.wasm_local(ValType::I32);
        // locals
        let mark = self.wasm_local(ValType::I32);
        let text = self.wasm_local(string_vt);
        let mut function = Function::new(self, "_repr_hook", &[value, ptr], &[ValType::I32]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            .call(arena_mark)
            .local_set(mark)
            // cabi_realloc(0, 0, 1, ptr - mark)
            .i32_const(0)
            .i32_const(0)
            .i32_const(1)
            .local_get(ptr)
            .local_get(mark)
            .i32_sub()
            .call(cabi_realloc)
            .drop()
            .local_get(value)
            .call(inspect)
            .local_set(text)
            .local_get(mark)
            .call(arena_release)
            .local_get(text)
            .local_get(ptr)
            .call(string_to_memory);
        function.finish(self)
    }

    /// The repr of a `List(Int)`. As on Erlang and JavaScript, a list of
    /// printable ASCII codes is shown as `charlist.from_string("...")`.
    fn code_charlist_repr(&mut self) -> FunctionId {
        let list_type = type_::list(type_::int());
        let (custom_type, args) = self.definition_expect(&list_type);
        let struct_index = self
            .variant_record(&list_type, &custom_type, CONS_INDEX, &args)
            .type_index;
        let (rest_field, first_field) = self.list_cons_fields(&list_type);
        let list_repr = self.code_list_repr(&type_::int());
        let list_vt = self.val_type(&list_type);
        let int_vt = self.repr.int.val_type();
        let prefix = b"charlist.from_string(\"";
        // params
        let list = self.wasm_local(list_vt); // List(Int)
        let ptr = self.wasm_local(ValType::I32); // I32
        // locals
        let current = self.wasm_local(list_vt); // List(Int)
        let item = self.wasm_local(int_vt); // Int
        let count = self.wasm_local(ValType::I32); // I32
        let dest = self.wasm_local(ValType::I32); // I32
        let needed = self.wasm_local(ValType::I32); // I32
        // return I32 - number of written bytes
        let mut function = Function::new(self, "_repr_charlist", &[list, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let first = |s: &mut Instructions<'_, '_>, list: LocalId| {
            let _ = s
                .local_get(list)
                .variant_field_get(struct_index, first_field);
        };
        let rest = |s: &mut Instructions<'_, '_>, list: LocalId| {
            let _ = s
                .local_get(list)
                .ref_cast_non_null(HeapType::Concrete(struct_index))
                .struct_get(struct_index, rest_field);
        };
        #[rustfmt::skip]
        let _ = instructions
            // an empty list is `[]`
            .local_get(list)
            .ref_is_null()
            .if_(|then_s| {
                let _ = then_s
                    .local_get(list)
                    .local_get(ptr)
                    .return_call(list_repr);
            })
            // count the items, falling back to the list repr on the first
            // that is not printable
            .local_get(list)
            .local_set(current)
            .block_(InstrSeqType::Simple(None), |block_s| {
                let block_id = block_s.id();
                let _ = block_s.loop_(InstrSeqType::Simple(None), |loop_s| {
                    let loop_id = loop_s.id();
                    let _ = loop_s.local_get(current).ref_is_null().br_if(block_id);
                    first(loop_s, current);
                    let _ = loop_s
                        .local_tee(item)
                        .int_const(&32.into())
                        .int_lt()
                        .local_get(item)
                        .int_const(&126.into())
                        .int_gt()
                        .i32_or()
                        .if_(|then_s| {
                            let _ = then_s
                                .local_get(list)
                                .local_get(ptr)
                                .return_call(list_repr);
                        })
                        .i32_inc(count);
                    rest(loop_s, current);
                    let _ = loop_s.local_set(current).br(loop_id);
                });
            })
            // ptr + prefix + count + `")`
            .local_get(ptr)
            .local_get(count)
            .i32_add()
            .i32_const(prefix.len() as i32 + 2)
            .i32_add()
            .ensure_memory(needed)
            .local_get(ptr)
            .local_set(dest);
        for byte in prefix {
            let _ = instructions.write_byte(dest, *byte);
        }
        #[rustfmt::skip]
        let _ = instructions
            .local_get(list)
            .local_set(current)
            .block_(InstrSeqType::Simple(None), |block_s| {
                let block_id = block_s.id();
                let _ = block_s.loop_(InstrSeqType::Simple(None), |loop_s| {
                    let loop_id = loop_s.id();
                    let _ = loop_s
                        .local_get(current)
                        .ref_is_null()
                        .br_if(block_id)
                        .local_get(dest);
                    first(loop_s, current);
                    let _ = loop_s
                        .int_to_i32()
                        .i32_store8(mem_arg(0))
                        .i32_inc(dest);
                    rest(loop_s, current);
                    let _ = loop_s.local_set(current).br(loop_id);
                });
            })
            .write_byte(dest, b'"')
            .write_byte(dest, b')')
            .local_get(dest)
            .local_get(ptr)
            .i32_sub();
        function.finish(self)
    }

    fn code_list_repr(&mut self, item_type: &Arc<Type>) -> FunctionId {
        let list_type = type_::list(item_type.clone());
        let (custom_type, args) = self.definition_expect(&list_type);
        let struct_index = self
            .variant_record(&list_type, &custom_type, CONS_INDEX, &args)
            .type_index;
        let (rest_field, first_field) = self.list_cons_fields(&list_type);
        let item_repr = self.function_repr(item_type);
        let list_vt = self.val_type(&list_type);
        // params
        let lst = self.wasm_local(list_vt); // List(a)
        let ptr = self.wasm_local(ValType::I32); // I32
        // locals
        let dest = self.wasm_local(ValType::I32); // I32
        // return I32 - number of written bytes
        let mut function = Function::new(self, "_repr_list", &[lst, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(ptr)
            .local_set(dest)
            .write_byte(dest, b'[')
            .local_get(lst)
            .ref_is_null()
            .if_else(
                InstrSeqType::Simple(None),
                |then_s| {
                    let _ = then_s.write_byte(dest, b']').i32_const(2).return_();
                },
                |else_s| {
                    let _ = else_s
                        .local_get(lst)
                        .variant_field_get(struct_index, first_field)
                        .local_get(dest)
                        .call(item_repr)
                        .advance(dest);
                },
            )
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(lst)
                    .ref_cast_non_null(HeapType::Concrete(struct_index))
                    .struct_get(struct_index, rest_field)
                    .local_tee(lst)
                    .ref_is_null()
                    .if_else(
                        InstrSeqType::Simple(None),
                        |then_s| {
                            let _ = then_s
                                .write_byte(dest, b']');
                        },
                        |else_s| {
                            let _ = else_s
                                .write_byte(dest, b',')
                                .write_byte(dest, b' ')
                                .local_get(lst)
                                .variant_field_get(struct_index, first_field)
                                .local_get(dest)
                                .call(item_repr)
                                .advance(dest)
                                .br(loop_id);
                        },
                    );
            })
            .local_get(dest)
            .local_get(ptr)
            .i32_sub();
        function.finish(self)
    }

    fn code_tuple_repr(&mut self, types: Vec<Arc<Type>>) -> FunctionId {
        let record = self.tuple_record(types);
        if record.fields.is_empty() {
            let value_vt = val_type_ref(record.type_index);
            return self.code_constant_repr(value_vt, "#()");
        }
        self.code_record_repr(&"#".into(), &[], record)
    }

    /// A repr that writes `text` for any value.
    fn code_constant_repr(&mut self, value_vt: ValType, text: &str) -> FunctionId {
        // params
        let value = self.wasm_local(value_vt);
        let ptr = self.wasm_local(ValType::I32); // I32
        // return I32 - number of written bytes
        let string_index = self.string_index(&text.into());
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let mut function = Function::new(self, "_repr_constant", &[value, ptr], &[ValType::I32]);
        let _ = function
            .extend_instructions(self)
            .global_as_non_null(string_index)
            .local_get(ptr)
            .call(string_to_memory);
        function.finish(self)
    }

    /// The repr of a record or a tuple, `name(value, ...)`. A value with a label
    /// in `labels` is written `label: value`, as on JavaScript.
    fn code_record_repr(
        &mut self,
        name: &EcoString,
        labels: &[Option<EcoString>],
        record: Record,
    ) -> FunctionId {
        let value_vt = val_type_ref(record.type_index);
        // params
        let value = self.wasm_local(value_vt);
        let ptr = self.wasm_local(ValType::I32); // I32
        // local
        let dest = self.wasm_local(ValType::I32); // I32
        // return I32 - number of written bytes
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let string_index = self.string_index(name);
        let mut function = Function::new(self, "_repr_composite", &[value, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .global_as_non_null(string_index)
            .local_get(ptr)
            .local_tee(dest)
            .call(string_to_memory)
            .advance(dest);

        for (position, field) in record.fields.iter().enumerate() {
            let repr = self.function_repr(&field.type_);
            if position == 0 {
                let _ = instructions.write_byte(dest, b'(');
            } else {
                let _ = instructions.write_byte(dest, b',').write_byte(dest, b' ');
            }
            if let Some(Some(label)) = labels.get(position) {
                let label_index = self.string_index(&ecow::eco_format!("{label}: "));
                let _ = instructions
                    .global_as_non_null(label_index)
                    .local_get(dest)
                    .call(string_to_memory)
                    .advance(dest);
            }
            let _ = instructions
                .local_get(value)
                .field_get(record.type_index, field.index)
                .local_get(dest)
                .call(repr)
                .advance(dest);
        }
        if !record.fields.is_empty() {
            let _ = instructions.write_byte(dest, b')');
        }

        let _ = instructions.local_get(dest).local_get(ptr).i32_sub();
        function.finish(self)
    }

    fn code_function_repr(&mut self, type_: &Arc<Type>, params: usize) -> FunctionId {
        // As on Erlang and JavaScript, only the arity is shown, with the
        // parameters named by the characters from `a` on.
        let names = (0..params as u32)
            .map(|index| char::from_u32(u32::from('a') + index).expect("a character"))
            .join(", ");
        let fn_vt = self.val_type(type_);
        self.code_constant_repr(fn_vt, &format!("//fn({names}) {{ ... }}"))
    }

    fn code_enum_repr(&mut self, values: &[EcoString]) -> FunctionId {
        // params
        let value = self.wasm_local(ValType::I32);
        let ptr = self.wasm_local(ValType::I32);
        // return I32 - number of written bytes
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let string_vt = self.repr.string.val_type();
        let string_indices: Vec<GlobalId> =
            values.iter().map(|name| self.string_index(name)).collect();
        let mut function = Function::new(self, "_repr_enum", &[value, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .block_(InstrSeqType::Simple(Some(string_vt)), |block_b| {
                let block_id = block_b.id();
                for (enum_value, string_index) in string_indices.iter().enumerate() {
                    let _ = block_b
                        .local_get(value)
                        .i32_const(enum_value as i32)
                        .i32_eq()
                        .if_(|body| {
                            let _ = body
                                .global_as_non_null(*string_index)
                                .br(block_id);
                        });
                }
                let _ = block_b.unreachable();
            })
            .local_get(ptr)
            .call(string_to_memory);
        function.finish(self)
    }

    fn code_union_repr(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> FunctionId {
        let value_vt = self.val_type(type_);
        // params
        let value = self.wasm_local(value_vt);
        let ptr = self.wasm_local(ValType::I32);
        // return I32 - number of written bytes
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        // The text of the null variant, whose fields have unit types,
        // is a constant.
        let null_text = self.union_layout(type_).null().map(|null_tag| {
            let constructor = constructor_at(custom_type, null_tag);
            let mut text = constructor.name.clone();
            let record = self.variant_record(type_, custom_type, null_tag, args);
            if !record.fields.is_empty() {
                let mut values = record
                    .types()
                    .zip(labels(constructor))
                    .map(|(type_, label)| {
                        let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) else {
                            panic!("unit type expected")
                        };
                        let value = values.first().expect("unit value");
                        match label {
                            Some(label) => ecow::eco_format!("{label}: {value}"),
                            None => value.clone(),
                        }
                    });
                text += "(";
                text += values.join(", ").as_str();
                text += ")";
            }
            self.string_index(&text)
        });

        let functions =
            self.union_functions(type_, custom_type, args, |s, index, constructor, record| {
                let key = TypeKey::variant(type_, &constructor.name);
                let builtin = BuiltinFunction::Repr(val_type_ref(record.type_index), key);
                let constructor = constructor.clone();
                s.get_function_constructor(builtin, type_, index, move |s| {
                    s.code_record_repr(&constructor.name, &labels(&constructor), record)
                })
            });

        let tag = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_repr_union", &[value, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        if let Some(string_index) = null_text {
            let _ = instructions.local_get(value).ref_is_null().if_(|body| {
                let _ = body
                    .global_as_non_null(string_index)
                    .local_get(ptr)
                    .call(string_to_memory)
                    .return_();
            });
        }
        let _ = instructions
            .union_tag(&functions, value, tag)
            .union_tail_call(functions, tag, |variant, type_index| {
                let _ = variant
                    .local_get(value)
                    .ref_cast_non_null(HeapType::Concrete(type_index))
                    .local_get(ptr);
            });
        function.finish(self)
    }
}

/// The locals of the code that writes the bytes of a string as in its literal.
struct Escape {
    /// The UTF-8 bytes of the string, `len` of them from `off` on.
    bytes: LocalId,
    off: LocalId,
    len: LocalId,
    /// The index of the byte to write.
    i: LocalId,
    byte: LocalId,
    next: LocalId,
    digit: LocalId,
    dest: LocalId,
}

impl Instructions<'_, '_> {
    /// Writes the byte `i`, or the escape of its character, which can also take
    /// the next byte and then increments `i`.
    #[rustfmt::skip]
    fn write_escaped(&mut self, escape: &Escape) -> &mut Self {
        let Escape { bytes, off, len, i, byte, next, digit, dest } = *escape;
        self.local_get(bytes)
            .local_get(off)
            .local_get(i)
            .i32_add()
            .bytes_get()
            .local_set(byte)
            .block_(InstrSeqType::Simple(None), |block| {
                let block_id = block.id();
                for (character, letter) in [
                    (b'"', b'"'),
                    (b'\\', b'\\'),
                    (b'\x0C', b'f'),
                    (b'\n', b'n'),
                    (b'\r', b'r'),
                    (b'\t', b't'),
                ] {
                    let _ = block
                        .local_get(byte)
                        .try_escape(dest, character, letter)
                        .br_if(block_id);
                }
                let _ = block
                    // The other control characters, as on Erlang: below 32,
                    // 127, and from 128 to 159, which are 0xC2 followed by 0x80
                    // to 0x9F.
                    .local_get(byte)
                    .i32_const(32)
                    .i32_lt_u()
                    .local_get(byte)
                    .i32_const(127)
                    .i32_eq()
                    .i32_or()
                    .and_then(|then_s| {
                        let _ = then_s
                            .escape_unicode(dest, byte, digit)
                            .i32_const(1);
                    })
                    .br_if(block_id)
                    .local_get(byte)
                    .i32_const(0xC2)
                    .i32_eq()
                    .local_get(i)
                    .i32_const(1)
                    .i32_add()
                    .local_get(len)
                    .i32_lt_u()
                    .i32_and()
                    .and_then(|then_s| {
                        let _ = then_s
                            .local_get(bytes)
                            .local_get(off)
                            .local_get(i)
                            .i32_add()
                            .i32_const(1)
                            .i32_add()
                            .bytes_get()
                            .local_tee(next)
                            .i32_const(0x80)
                            .i32_sub()
                            .i32_const(0x20)
                            .i32_lt_u()
                            .and_then(|then_s| {
                                let _ = then_s
                                    .escape_unicode(dest, next, digit)
                                    .i32_inc(i)
                                    .i32_const(1);
                            });
                    })
                    .br_if(block_id)
                    .local_get(dest)
                    .local_get(byte)
                    .i32_store8(mem_arg(0))
                    .i32_inc(dest);
            })
    }

    /// `[bool] -> [bool]`: the boolean that `then` pushes when the one on the
    /// stack is true, or else false.
    fn and_then(&mut self, then: impl FnOnce(&mut Instructions<'_, '_>)) -> &mut Self {
        self.if_else(ValType::I32, then, |else_| {
            let _ = else_.i32_const(0);
        })
    }

    /// `[byte] -> [bool]`: writes the escape `\\letter` when the byte is
    /// `character`, and tells if it is.
    #[rustfmt::skip]
    fn try_escape(&mut self, dest: LocalId, character: u8, letter: u8) -> &mut Self {
        self.i32_const(character as i32)
            .i32_eq()
            .and_then(|then_s| {
                let _ = then_s
                    .write_byte(dest, b'\\')
                    .write_byte(dest, letter)
                    .i32_const(1);
            })
    }

    /// Writes `\u{00XX}`, with `XX` the hex digits of `code`, a byte.
    #[rustfmt::skip]
    fn escape_unicode(&mut self, dest: LocalId, code: LocalId, digit: LocalId)
    -> &mut Self {
        for byte in *b"\\u{00" {
            let _ = self.write_byte(dest, byte);
        }
        self.local_get(code)
            .i32_const(4)
            .i32_shr_u()
            .local_set(digit)
            .hex_digit(dest, digit)
            .local_get(code)
            .i32_const(15)
            .i32_and()
            .local_set(digit)
            .hex_digit(dest, digit)
            .write_byte(dest, b'}')
    }

    /// Writes the uppercase hex digit of `digit`.
    #[rustfmt::skip]
    fn hex_digit(&mut self, dest: LocalId, digit: LocalId) -> &mut Self {
        self.local_get(dest)
            .local_get(digit)
            .local_get(digit)
            .i32_const(10)
            .i32_lt_u()
            .if_else(
                ValType::I32,
                |then_s| {
                    let _ = then_s.i32_const(b'0' as i32);
                },
                |else_s| {
                    let _ = else_s.i32_const(b'A' as i32 - 10);
                },
            )
            .i32_add()
            .i32_store8(mem_arg(0))
            .i32_inc(dest)
    }
}
