// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `string.inspect` and the text of the values that `echo` and the failures
//! show: a function generated for each type writes the text of a value, its
//! repr, to the linear memory.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn function_inspect(&mut self, fn_type: &Arc<Type>) -> Id {
        let (params, _) = fn_type.fn_types().expect("inspect must be a function type");
        let arg_type = params
            .into_iter()
            .next()
            .expect("inspect takes one argument");

        let builtin = BuiltinFunction::Inspect(self.val_type(&arg_type), TypeKey::new(&arg_type));
        let name = builtin.name();
        let index = self.get_function_builtin(builtin, |s| s.code_inspect(&arg_type));
        let _ = self.add_function_to_globals(name.clone(), index);
        Id::func(name, index)
    }

    /// `string.inspect` with `inspect = { module, function }`, the call of
    /// the function with the value as `Dynamic`.
    pub(super) fn function_inspect_hook(&mut self, fn_type: &Arc<Type>, hook: &HookFunction) -> Id {
        let (params, _) = fn_type.fn_types().expect("inspect must be a function type");
        let arg_type = params
            .into_iter()
            .next()
            .expect("inspect takes one argument");
        let builtin =
            BuiltinFunction::InspectHook(self.val_type(&arg_type), TypeKey::new(&arg_type));
        let name = builtin.name();
        let index = self.get_function_builtin(builtin, |s| {
            let cast = s.function_dynamic_cast(&arg_type);
            let function = s
                .function_imported(&hook.module, &hook.name, &hook.type_)
                .func_id();
            let arg_vt = s.val_type(&arg_type);
            let value = s.wasm_local(arg_vt);
            let string_vt = s.repr.string.val_type();
            let mut code = Function::new(s, "_inspect", &[value], &[string_vt]);
            let _ = code
                .extend_instructions(s)
                .local_get(value)
                .call(cast)
                .call(function)
                .end();
            code.finish(s)
        });
        let _ = self.add_function_to_globals(name.clone(), index);
        Id::func(name, index)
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
            .call(memory_to_string)
            .end();
        function.finish(self)
    }

    pub(super) fn function_repr(&mut self, type_: &Arc<Type>) -> FunctionId {
        if let Some(representation) = self.representation(type_) {
            return self.function_repr(&representation);
        }
        if let Some((module, hooks)) = self.type_hooks(type_) {
            let builtin =
                BuiltinFunction::CustomTypeRepr(self.val_type(type_), TypeKey::new(type_));
            let fn_type = type_::fn_(vec![type_.clone()], type_::string());
            let type_ = type_.clone();
            return self.get_function_builtin(builtin, |s| {
                let inspect = s.function_hook(&module, hooks.inspect, fn_type);
                s.code_repr_hook(&type_, inspect)
            });
        }
        if type_.is_int() {
            let builtin = BuiltinFunction::IntRepr(self.repr.int.val_type());
            return self.get_function_builtin(builtin, Self::code_int_repr);
        }
        if type_.is_float() {
            let builtin = BuiltinFunction::FloatRepr(self.repr.float.val_type());
            return self.get_function_builtin(builtin, Self::code_float_repr);
        }
        if type_.is_string() {
            let builtin = BuiltinFunction::StringRepr(self.repr.string.val_type());
            return self.get_function_builtin(builtin, Self::code_string_repr);
        }
        if type_.is_utf_codepoint() {
            let builtin = BuiltinFunction::UtfCodepointRepr;
            return self.get_function_builtin(builtin, Self::code_utf_codepoint_repr);
        }

        let val_type = self.val_type(type_);
        let key = TypeKey::new(type_);
        let repr = if type_.is_list() {
            BuiltinFunction::ListRepr(val_type, key)
        } else if type_.is_tuple() {
            BuiltinFunction::TupleRepr(val_type, key)
        } else if type_.fn_types().is_some() {
            BuiltinFunction::FunctionRepr(val_type, key)
        } else if is_never_type(type_) || self.custom_type(type_).is_some() {
            BuiltinFunction::CustomTypeRepr(val_type, key)
        } else {
            panic!("unexpected type should not reach repr: {type_:#?}");
        };

        if self.is_struct(type_) {
            let struct_type = type_.clone();
            self.get_function_constructor(repr, type_, 0, move |s| s.code_repr(&struct_type))
        } else {
            let type_ = type_.clone();
            self.get_function_builtin(repr, |s| s.code_repr(&type_))
        }
    }

    fn code_int_repr(&mut self) -> FunctionId {
        let int_vt = self.repr.int.val_type();
        let value = self.wasm_local(int_vt);
        let ptr = self.wasm_local(ValType::I32);
        let id = match self.repr.int {
            WasmInt::I32 => self.rust_function(I32_TO_STR),
            WasmInt::I64 => self.rust_function(I64_TO_STR),
        };
        let needed = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_repr_int", &[value, ptr], &[ValType::I32]);
        let _ = function
            .extend_instructions(self)
            // the longest text of a number is shorter than 64 bytes
            .local_get(ptr)
            .i32_const(64)
            .i32_add()
            .ensure_memory(needed)
            .local_get(value)
            .local_get(ptr)
            .call(id)
            .end();
        function.finish(self)
    }

    fn code_float_repr(&mut self) -> FunctionId {
        let float_vt = self.repr.float.val_type();
        let value = self.wasm_local(float_vt);
        let ptr = self.wasm_local(ValType::I32);
        let id = match self.repr.float {
            WasmFloat::F32 => self.rust_function(F32_TO_STR),
            WasmFloat::F64 => self.rust_function(F64_TO_STR),
        };
        let needed = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_repr_float", &[value, ptr], &[ValType::I32]);
        let _ = function
            .extend_instructions(self)
            // the longest text of a number is shorter than 64 bytes
            .local_get(ptr)
            .i32_const(64)
            .i32_add()
            .ensure_memory(needed)
            .local_get(value)
            .local_get(ptr)
            .call(id)
            .end();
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
        let s_i = self.wasm_local(ValType::I32); // I32
        let dest = self.wasm_local(ValType::I32); // I32
        let needed = self.wasm_local(ValType::I32); // I32
        let next = self.wasm_local(ValType::I32); // I32
        let digit = self.wasm_local(ValType::I32); // I32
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
                    .if_(InstrSeqType::Simple(None), |body| {
                        // value = s[i]
                        let _ = body
                            .local_get(bytes)
                            .local_get(off)
                            .local_get(i)
                            .i32_add()
                            .bytes_get()
                            .local_set(s_i)
                            .block_(InstrSeqType::Simple(None), |b| {
                                let block_id = b.id();
                                let _ = b
                                    .local_get(s_i)
                                    .try_escape(dest, b'"', b'"')
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .try_escape(dest, b'\\', b'\\')
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .try_escape(dest, b'\x0C', b'f')
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .try_escape(dest, b'\n', b'n')
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .try_escape(dest, b'\r', b'r')
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .try_escape(dest, b'\t', b't')
                                    .br_if(block_id)
                                    // the other control characters, as on Erlang:
                                    // below 32, 127, and from 128 to 159, which
                                    // are 0xC2 followed by 0x80 to 0x9F
                                    .local_get(s_i)
                                    .i32_const(32)
                                    .i32_lt_u()
                                    .local_get(s_i)
                                    .i32_const(127)
                                    .i32_eq()
                                    .i32_or()
                                    .if_else(
                                        ValType::I32,
                                        |then_s| {
                                            let _ = then_s
                                                .escape_unicode(dest, s_i, digit)
                                                .i32_const(1);
                                        },
                                        |else_s| {
                                            let _ = else_s.i32_const(0);
                                        },
                                    )
                                    .br_if(block_id)
                                    .local_get(s_i)
                                    .i32_const(0xC2)
                                    .i32_eq()
                                    .local_get(i)
                                    .i32_const(1)
                                    .i32_add()
                                    .local_get(len)
                                    .i32_lt_u()
                                    .i32_and()
                                    .if_else(
                                        ValType::I32,
                                        |then_s| {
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
                                                .if_else(
                                                    ValType::I32,
                                                    |then_s| {
                                                        let _ = then_s
                                                            .escape_unicode(dest, next, digit)
                                                            .i32_inc(i)
                                                            .i32_const(1);
                                                    },
                                                    |else_s| {
                                                        let _ = else_s.i32_const(0);
                                                    },
                                                );
                                        },
                                        |else_s| {
                                            let _ = else_s.i32_const(0);
                                        },
                                    )
                                    .br_if(block_id)
                                    // default, do not escape
                                    .local_get(dest)
                                    .local_get(s_i)
                                    .i32_store8(MemArg { offset: 0, align: 0 })
                                    .i32_inc(dest);
                            })
                            .i32_inc(i)
                            .br(loop_id);
                    });
            })
            .write_byte(dest, b'"')
            .local_get(dest)
            .local_get(ptr)
            .i32_sub()
            .end();

        trait Escape {
            fn try_escape(&mut self, dest: LocalId, byte: u8, escape: u8) -> &mut Self;
            fn escape_unicode(&mut self, dest: LocalId, code: LocalId, digit: LocalId)
            -> &mut Self;
            fn hex_digit(&mut self, dest: LocalId, digit: LocalId) -> &mut Self;
        }

        impl<'a, 'b> Escape for Instructions<'a, 'b> {
            #[rustfmt::skip]
            fn try_escape(&mut self, dest: LocalId, byte: u8, escape: u8) -> &mut Self {
                self.i32_const(byte as i32)
                    .i32_eq()
                    .if_else(
                        ValType::I32,
                        |then_s| {
                            let _ = then_s
                                .write_byte(dest, b'\\')
                                .write_byte(dest, escape)
                                .i32_const(1);
                        },
                        |else_s| {
                            let _ = else_s.i32_const(0);
                        },
                    )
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
                    .i32_store8(MemArg { offset: 0, align: 0 })
                    .i32_inc(dest)
            }
        }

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
            .call(string_to_memory)
            .end();
        function.finish(self)
    }

    fn code_repr(&mut self, type_: &Arc<Type>) -> FunctionId {
        if let Some(item_type) = type_.list_type()
            && item_type.is_int()
        {
            self.code_charlist_repr()
        } else if let Some(item_type) = type_.list_type() {
            self.code_list_repr(&item_type)
        } else if let Some(types) = type_.tuple_types() {
            self.code_tuple_repr(&types)
        } else if type_.fn_types().is_some() {
            self.code_function_repr(type_)
        } else if is_never_type(type_) {
            let val_type = self.val_type(type_);
            self.code_never(&[val_type, ValType::I32], &[ValType::I32])
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            self.code_custom_type_repr(type_, &custom_type, &args)
        } else {
            panic!("unexpected type should not reach repr: {type_:#?}");
        }
    }

    /// The repr of a `List(Int)`. As on Erlang and JavaScript, a list of
    /// printable ASCII codes is shown as `charlist.from_string("...")`.
    fn code_charlist_repr(&mut self) -> FunctionId {
        let list_type = type_::list(type_::int());
        let (custom_type, cons, _, args) = self.list_type_cons(&list_type);
        let (_, struct_index, _) = self.union_subtype_index(&list_type, &custom_type, &cons, &args);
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
            .if_(InstrSeqType::Simple(None), |then_s| {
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
                        .if_(InstrSeqType::Simple(None), |then_s| {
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
                        .i32_store8(MemArg { offset: 0, align: 0 })
                        .i32_inc(dest);
                    rest(loop_s, current);
                    let _ = loop_s.local_set(current).br(loop_id);
                });
            })
            .write_byte(dest, b'"')
            .write_byte(dest, b')')
            .local_get(dest)
            .local_get(ptr)
            .i32_sub()
            .end();
        function.finish(self)
    }

    fn code_list_repr(&mut self, item_type: &Arc<Type>) -> FunctionId {
        let list_type = type_::list(item_type.clone());
        let (custom_type, cons, _, args) = self.list_type_cons(&list_type);
        let (_, struct_index, _) = self.union_subtype_index(&list_type, &custom_type, &cons, &args);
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
                        .local_get(dest)
                        .i32_add()
                        .local_set(dest);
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
                                .local_get(dest)
                                .i32_add()
                                .local_set(dest)
                                .br(loop_id);
                        },
                    );
            })
            .local_get(dest)
            .local_get(ptr)
            .i32_sub()
            .end();
        function.finish(self)
    }

    fn code_tuple_repr(&mut self, types: &[Arc<Type>]) -> FunctionId {
        let type_index = self.tuple_type_index(types.iter().cloned());
        if types.is_empty() {
            let value_vt = self.val_type_ref(type_index);
            return self.code_constant_repr(value_vt, "#()");
        }
        self.code_composite_repr(&"#".into(), &[], None, type_index, types)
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
            .call(string_to_memory)
            .end();
        function.finish(self)
    }

    /// The repr of a record or a tuple, `name(field, ...)`. A field with a
    /// label in `labels` is written `label: value`, as on JavaScript.
    fn code_composite_repr(
        &mut self,
        name: &EcoString,
        labels: &[Option<EcoString>],
        field_mapping: Option<&[Option<u32>]>,
        type_index: TypeId,
        types: &[Arc<Type>],
    ) -> FunctionId {
        let wasm_indices = field_mapping.map_or_else(|| self.field_indices(types), <[_]>::to_vec);
        let value_vt = self.val_type_ref(type_index);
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
            .local_get(dest)
            .i32_add()
            .local_set(dest);

        for (position, (type_, &field_index)) in types.iter().zip(wasm_indices.iter()).enumerate() {
            let repr = self.function_repr(type_);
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
                    .local_get(dest)
                    .i32_add()
                    .local_set(dest);
            }
            let _ = instructions
                .local_get(value)
                .field_get(type_index, field_index)
                .local_get(dest)
                .call(repr)
                .local_get(dest)
                .i32_add()
                .local_set(dest);
        }
        if !types.is_empty() {
            let _ = instructions.write_byte(dest, b')');
        }

        let _ = instructions.local_get(dest).local_get(ptr).i32_sub().end();
        function.finish(self)
    }

    fn code_function_repr(&mut self, type_: &Arc<Type>) -> FunctionId {
        // As on Erlang and JavaScript, only the arity is shown, with the
        // parameters named by the characters from `a` on.
        let (arguments, _) = type_.fn_types().expect("function type");
        let names = (0..arguments.len() as u32)
            .map(|index| char::from_u32(u32::from('a') + index).expect("a character"))
            .join(", ");
        let fn_vt = self.val_type(type_);
        self.code_constant_repr(fn_vt, &format!("//fn({names}) {{ ... }}"))
    }

    fn code_utf_codepoint_repr(&mut self) -> FunctionId {
        // params
        let codepoint = self.wasm_local(ValType::I32);
        let ptr = self.wasm_local(ValType::I32);
        // locals
        let needed = self.wasm_local(ValType::I32);
        let repr = self.rust_function(UTF_CODEPOINT_REPR);
        let mut function = Function::new(
            self,
            "_repr_utf_code_point",
            &[codepoint, ptr],
            &[ValType::I32],
        );
        let _ = function
            .extend_instructions(self)
            // `//utfcodepoint(c)` has at most 20 bytes
            .local_get(ptr)
            .i32_const(20)
            .i32_add()
            .ensure_memory(needed)
            .local_get(codepoint)
            .local_get(ptr)
            .call(repr)
            .end();
        function.finish(self)
    }

    fn code_custom_type_repr(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &CustomType,
        args: &[Arc<Type>],
    ) -> FunctionId {
        let value_vt = self.val_type(type_);
        // params
        let value = self.wasm_local(value_vt); // value
        let ptr = self.wasm_local(ValType::I32); // I32
        // return I32 - number of written bytes
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        match custom_type {
            CustomType::Runtime { .. } => {
                panic!("runtime types should be replaced by their representation")
            }
            CustomType::Array => {
                let element = args.first().expect("array element type");
                self.code_array_repr(element)
            }
            CustomType::External { to_str, .. } => {
                let to_str = to_str.expect("external type with a text");
                let to_str_fn = self.rust_function(to_str);
                let needed = self.wasm_local(ValType::I32);
                let mut function =
                    Function::new(self, "_repr_external", &[value, ptr], &[ValType::I32]);
                let _ = function
                    .extend_instructions(self)
                    // the longest text of a number is shorter than 64 bytes
                    .local_get(ptr)
                    .i32_const(64)
                    .i32_add()
                    .ensure_memory(needed)
                    .local_get(value)
                    .local_get(ptr)
                    .call(to_str_fn)
                    .end();
                function.finish(self)
            }
            CustomType::Enum { values } => {
                let string_vt = self.repr.string.val_type();
                let string_indices: Vec<GlobalId> =
                    values.iter().map(|name| self.string_index(name)).collect();
                let mut function =
                    Function::new(self, "_repr_enum", &[value, ptr], &[ValType::I32]);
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
                                .if_(InstrSeqType::Simple(None), |body| {
                                    let _ = body
                                        .global_as_non_null(*string_index)
                                        .br(block_id);
                                });
                        }
                        let _ = block_b.unreachable();
                    })
                    .local_get(ptr)
                    .call(string_to_memory)
                    .end();
                function.finish(self)
            }
            CustomType::Struct {
                custom_type,
                constructor,
            } => {
                let custom_type = custom_type.clone();
                let constructor = constructor.clone();
                let (type_index, types) =
                    self.mono_struct_type_index(type_, &custom_type, &constructor, args);
                self.code_composite_repr(
                    &constructor.name,
                    &labels(&constructor),
                    None,
                    type_index,
                    &types,
                )
            }
            CustomType::Union { custom_type, .. } => {
                let custom_type = custom_type.clone();
                let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                let layout = self.union_layout(type_);
                let null_tag = layout.null_tag;
                let tagged = layout.tagged;

                // The text of the null variant, whose fields have unit types,
                // is a constant.
                let null_name_and_index = null_tag.map(|null_tag| {
                    let constructor = custom_type
                        .constructors
                        .get(null_tag)
                        .expect("null variant for union type");
                    let mut text = constructor.name.clone();
                    let types = Monomorphizer::variant_constructor(&custom_type, constructor, args);
                    if !types.is_empty() {
                        let mut values =
                            types.iter().zip(labels(constructor)).map(|(type_, label)| {
                                let Some((CustomType::Enum { values }, _)) =
                                    self.custom_type(type_)
                                else {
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

                let mut variant_reprs: Vec<Option<(TypeId, FunctionId)>> =
                    Vec::with_capacity(custom_type.constructors.len());
                for (i, constructor) in custom_type.constructors.iter().enumerate() {
                    if null_tag == Some(i) {
                        variant_reprs.push(None);
                    } else {
                        let (type_index, repr_index) =
                            self.function_variant_repr(type_, &custom_type, constructor, args);
                        variant_reprs.push(Some((type_index, repr_index)));
                    }
                }

                let tag_local = self.wasm_local(ValType::I32);
                let mut function =
                    Function::new(self, "_repr_union", &[value, ptr], &[ValType::I32]);
                let mut instructions = function.extend_instructions(self);
                if let Some(string_index) = null_name_and_index {
                    let _ = instructions.local_get(value).ref_is_null().if_(
                        InstrSeqType::Simple(None),
                        |body| {
                            let _ = body
                                .global_as_non_null(string_index)
                                .local_get(ptr)
                                .call(string_to_memory)
                                .return_();
                        },
                    );
                }
                if !tagged {
                    // The value is of the only variant that is not null.
                    let (type_index, repr_index) = variant_reprs
                        .into_iter()
                        .flatten()
                        .exactly_one()
                        .expect("one variant that is not null");
                    let _ = instructions
                        .local_get(value)
                        .ref_cast_non_null(HeapType::Concrete(type_index))
                        .local_get(ptr)
                        .return_call(repr_index)
                        .end();
                    return function.finish(self);
                }
                let _ = instructions
                    .local_get(value)
                    .ref_as_non_null()
                    .struct_get(supertype_index, 0)
                    .local_set(tag_local);
                for (i, info) in variant_reprs.iter().enumerate() {
                    if let Some((type_index, repr_index)) = info {
                        let type_index = *type_index;
                        let repr_index = *repr_index;
                        let _ = instructions
                            .local_get(tag_local)
                            .i32_const(i as i32)
                            .i32_eq()
                            .if_(InstrSeqType::Simple(None), |body| {
                                let _ = body
                                    .local_get(value)
                                    .ref_cast_non_null(HeapType::Concrete(type_index))
                                    .local_get(ptr)
                                    .call(repr_index)
                                    .return_();
                            });
                    }
                }
                let _ = instructions.unreachable().end();
                function.finish(self)
            }
        }
    }

    fn function_variant_repr(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        constructor: &TypedRecordConstructor,
        args: &[Arc<Type>],
    ) -> (TypeId, FunctionId) {
        let (_, type_index, types) =
            self.union_subtype_index(type_, custom_type, constructor, args);
        let constructor_name = constructor.name.clone();
        let builtin = BuiltinFunction::CustomTypeRepr(
            self.val_type_ref(type_index),
            TypeKey::variant(type_, &constructor_name),
        );
        let layout = self.union_layout(type_);
        let variant_index = custom_type
            .constructors
            .iter()
            .position(|c| c.name == constructor.name)
            .expect("constructor in union");
        let mapping = layout.fields(variant_index).to_vec();
        let labels = labels(constructor);
        let repr_index = self.get_function_constructor(builtin, type_, variant_index, move |s| {
            s.code_composite_repr(
                &constructor_name,
                &labels,
                Some(&mapping),
                type_index,
                &types,
            )
        });
        (type_index, repr_index)
    }
}
