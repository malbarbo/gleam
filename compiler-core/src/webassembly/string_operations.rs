// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions on strings that the compiler generates: `<>`, the equality, and
//! the ones that the standard library declares. Some use the functions of
//! `js_string` when the strings are JavaScript ones.

use super::*;

/// The cons of `List(String)`, which `string_join` walks.
#[derive(Clone, Copy)]
pub(super) struct StringListCons {
    pub(super) list_vt: ValType,
    index: TypeId,
    rest_field: u32,
    first_field: Option<u32>,
}

impl Instructions<'_, '_> {
    /// `[] -> []`: runs `body` for each element of the list `strings`, in
    /// `item`, walking it with `l`.
    pub(super) fn string_list_for_each(
        &mut self,
        cons: StringListCons,
        strings: LocalId,
        l: LocalId,
        item: LocalId,
        body: &dyn Fn(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.local_get(strings)
            .local_set(l)
            .block_(InstrSeqType::Simple(None), |block_s| {
                let block_id = block_s.id();
                let _ = block_s.loop_(InstrSeqType::Simple(None), |loop_s| {
                    let loop_id = loop_s.id();
                    let _ = loop_s
                        .local_get(l)
                        .ref_is_null()
                        .br_if(block_id)
                        .local_get(l)
                        .variant_field_get(cons.index, cons.first_field)
                        .local_set(item);
                    body(loop_s);
                    let _ = loop_s
                        .local_get(l)
                        .ref_cast_non_null(HeapType::Concrete(cons.index))
                        .struct_get(cons.index, cons.rest_field)
                        .local_set(l)
                        .br(loop_id);
                });
            })
    }

    /// `[] -> []`: runs `body` when an element was `seen`, so that the
    /// separator goes before every element but the first.
    pub(super) fn separator_before(
        &mut self,
        seen: LocalId,
        body: &dyn Fn(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.local_get(seen)
            .if_(InstrSeqType::Simple(None), |then_s| body(then_s))
            .i32_const(1)
            .local_set(seen)
    }
}

impl<'a> Generator<'a> {
    /// The function of `<>`.
    pub(super) fn function_string_concat(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        self.get_function_builtin(BuiltinFunction::StringConcat(string_vt), |s| {
            s.code_string_concat()
        })
    }

    /// `a <> b`, written after `a` in its bytes when `a` ends where they are
    /// written and they have room, and otherwise in new bytes, with room for
    /// as many bytes more when `a` has a `Cell` (see `Utf8String`).
    fn code_string_concat(&mut self) -> FunctionId {
        let utf8 = match self.repr.string {
            StringType::Utf8(utf8) => utf8,
            StringType::Js(js) => return self.code_js_string_concat(js),
        };
        let string_vt = self.repr.string.val_type();
        let cell_vt = ValType::Ref(RefType {
            heap_type: HeapType::Concrete(utf8.cell),
            nullable: true,
        });
        // params
        let a = self.wasm_local(string_vt); // String
        let b = self.wasm_local(string_vt); // String
        // locals
        let len_a = self.wasm_local(ValType::I32); // I32
        let len_b = self.wasm_local(ValType::I32); // I32
        let end = self.wasm_local(ValType::I32); // I32: where a ends
        let written = self.wasm_local(cell_vt); // the Cell of a
        let bytes = self.wasm_local(self.repr.bytes.val_type()); // the bytes of a
        let len = self.wasm_local(ValType::I32); // I32: len_a + len_b
        // result bytes
        let r = self.wasm_local(self.repr.bytes.val_type());
        let mut function = Function::new(self, "_string_concat", &[a, b], &[string_vt]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            // len_a = a.len
            .local_get(a)
            .string_len()
            .local_tee(len_a)
            // if len_a == 0: return b
            .i32_eqz()
            .if_(InstrSeqType::Simple(None), |then_s| {
                let _ = then_s.local_get(b).return_();
            })
            // len_b = b.len
            .local_get(b)
            .string_len()
            .local_tee(len_b)
            // if len_b == 0: return a
            .i32_eqz()
            .if_(InstrSeqType::Simple(None), |then_s| {
                let _ = then_s.local_get(a).return_();
            })
            .local_get(len_a)
            .local_get(len_b)
            .i32_add()
            .local_set(len)
            // bytes = a.bytes; end = a.off + len_a; written = a.written
            .local_get(a)
            .struct_get(utf8.type_index, 0)
            .local_set(bytes)
            .local_get(a)
            .struct_get(utf8.type_index, 1)
            .local_get(len_a)
            .i32_add()
            .local_set(end)
            .local_get(a)
            .struct_get(utf8.type_index, 3)
            .local_tee(written)
            .ref_is_null()
            .i32_eqz()
            .if_(InstrSeqType::Simple(None), |then_s| {
                let _ = then_s
                    // written.value == end
                    .local_get(written)
                    .struct_get(utf8.cell, 0)
                    .i32_wrap_i64()
                    .local_get(end)
                    .i32_eq()
                    // len_b <= bytes.len - end
                    .local_get(len_b)
                    .local_get(bytes)
                    .array_len()
                    .local_get(end)
                    .i32_sub()
                    .i32_le_u()
                    .i32_and()
                    .if_(InstrSeqType::Simple(None), |then_s| {
                        let _ = then_s
                            // bytes[end..] = b
                            .local_get(bytes)
                            .local_get(end)
                            .local_get(b)
                            .i32_const(0)
                            .local_get(len_b)
                            .bytes_copy_from_string()
                            // written.value = end + len_b
                            .local_get(written)
                            .local_get(end)
                            .local_get(len_b)
                            .i32_add()
                            .i64_extend_i32_u()
                            .struct_set(utf8.cell, 0)
                            // return { bytes, a.off, len, written }
                            .local_get(bytes)
                            .local_get(a)
                            .struct_get(utf8.type_index, 1)
                            .local_get(len)
                            .local_get(written)
                            .struct_new(utf8.type_index)
                            .return_();
                    });
            })
            // r = array.new_default(len), or 2 * len when a has a Cell
            .local_get(len)
            .local_get(len)
            .i32_const(1)
            .i32_shl()
            .local_get(written)
            .ref_is_null()
            .select(None)
            .bytes_new()
            .local_set(r)
            // r[0..] = a
            .local_get(r)
            .i32_const(0)
            .local_get(a)
            .i32_const(0)
            .local_get(len_a)
            .bytes_copy_from_string()
            // r[len_a..] = b
            .local_get(r)
            .local_get(len_a)
            .local_get(b)
            .i32_const(0)
            .local_get(len_b)
            .bytes_copy_from_string()
            // { r, 0, len, Cell(len) }
            .local_get(r)
            .i32_const(0)
            .local_get(len)
            .local_get(len)
            .i64_extend_i32_u()
            .struct_new(utf8.cell)
            .struct_new(utf8.type_index)
            .end();
        function.finish(self)
    }

    pub(super) fn code_string_eq(&mut self) -> FunctionId {
        if let StringType::Js(js) = self.repr.string {
            return self.code_js_string_eq(js);
        }
        let string_vt = self.repr.string.val_type();
        // params
        let a = self.wasm_local(string_vt); // String
        let b = self.wasm_local(string_vt); // String
        // locals
        let i = self.wasm_local(ValType::I32); // I32
        let len = self.wasm_local(ValType::I32); // I32
        // return Bool
        let mut function = Function::new(self, "_equal_string", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(a)
            .local_get(b)
            .ref_eq()
            // if ref a == ref b
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .bool_const(true)
                    .return_();
            })
            // len = a.len; push len
            .local_get(a)
            .string_len()
            .local_tee(len)
            // b.len
            .local_get(b)
            .string_len()
            .i32_ne()
            // if a.len != b.len
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .bool_const(false)
                    .return_();
            })
            // i = 0
            .i32_const(0)
            .local_set(i)
            // loop
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .local_get(len)
                    .i32_ge_u()
                    // if i >= len
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .bool_const(true)
                            .return_();
                    })
                    // a[i]
                    .local_get(a)
                    .local_get(i)
                    .string_get()
                    // b[i]
                    .local_get(b)
                    .local_get(i)
                    .string_get()
                    .i32_ne()
                    // if a[i] != b[i]
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .bool_const(false)
                            .return_();
                    })
                    .i32_inc(i)
                    // loop
                    .br(loop_id);
            })
            .bool_const(true)
            .end();
        function.finish(self)
    }

    pub(super) fn code_string_starts_with(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        // params
        let a = self.wasm_local(string_vt); // String
        let b = self.wasm_local(string_vt); // String
        // locals
        let i = self.wasm_local(ValType::I32); // I32
        let prefix_len = self.wasm_local(ValType::I32); // I32
        let mut function = Function::new(self, "_string_starts_with", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(b)
            .string_len()
            .local_set(prefix_len)
            // if a.len < prefix_len
            .local_get(a)
            .string_len()
            .local_get(prefix_len)
            .i32_lt_u()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .bool_const(false)
                    .return_();
            })
            .i32_const(0)
            .local_set(i)
            // loop
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .local_get(prefix_len)
                    .i32_ge_u()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .bool_const(true)
                            .return_();
                    })
                    // a[i]
                    .local_get(a)
                    .local_get(i)
                    .string_get()
                    // b[i]
                    .local_get(b)
                    .local_get(i)
                    .string_get()
                    .i32_ne()
                    // if a[i] != b[i]
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .bool_const(false)
                            .return_();
                    })
                    .i32_inc(i)
                    // loop
                    .br(loop_id);
            })
            .bool_const(true)
            .end();
        function.finish(self)
    }

    /// `string_codeunit_slice(s, start, length)`: the caller guarantees that
    /// the slice is in `s` and starts and ends at boundaries of code points;
    /// otherwise the result is not specified. A view over `s` unless the slice
    /// is small.
    pub(super) fn code_string_codeunit_slice(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        let int_vt = self.repr.int.val_type();
        // params
        let s = self.wasm_local(string_vt); // String
        let start = self.wasm_local(int_vt); // Int
        let len = self.wasm_local(int_vt); // Int
        let mut function = Function::new(
            self,
            "_string_codeunit_slice",
            &[s, start, len],
            &[string_vt],
        );
        let _ = function
            .extend_instructions(self)
            .local_get(s)
            .local_get(start)
            .int_to_i32()
            .local_get(len)
            .int_to_i32()
            .string_slice()
            .end();
        function.finish(self)
    }

    /// `string_codeunit_at(s, index)`: the code unit at `index`, or -1 when it
    /// is out of range.
    pub(super) fn code_string_codeunit_at(&mut self) -> FunctionId {
        let int_vt = self.repr.int.val_type();
        // params
        let s = self.wasm_local(self.repr.string.val_type()); // String
        let index = self.wasm_local(int_vt); // Int
        let mut function = Function::new(self, "string_codeunit_at", &[s, index], &[int_vt]);
        let _ = function
            .extend_instructions(self)
            .return_if_out_of_range(s, index)
            .local_get(s)
            .local_get(index)
            .int_to_i32()
            .string_get()
            .i32_to_int()
            .end();
        function.finish(self)
    }

    /// `string_codepoint_at(s, index)`: the code point that starts at the code
    /// unit `index`, or -1 when it is out of range. A lone surrogate, and a
    /// byte in the middle of a code point, give U+FFFD.
    pub(super) fn code_string_codepoint_at(&mut self) -> FunctionId {
        let int_vt = self.repr.int.val_type();
        // params
        let s = self.wasm_local(self.repr.string.val_type()); // String
        let index = self.wasm_local(int_vt); // Int
        // locals
        let i = self.wasm_local(ValType::I32);
        let c = self.wasm_local(ValType::I32);
        let string = self.repr.string;
        let mut function = Function::new(self, "string_codepoint_at", &[s, index], &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .return_if_out_of_range(s, index)
            .local_get(index)
            .int_to_i32()
            .local_set(i);
        let _ = match string {
            StringType::Utf8(_) => instructions.utf8_code_point(s, i, c),
            StringType::Js(js) => instructions
                .i32_const(0xFFFD)
                .local_get(s)
                .local_get(i)
                .call(js.code_point_at)
                .local_tee(c)
                // a surrogate
                .local_get(c)
                .i32_const(0xD800)
                .i32_sub()
                .i32_const(0x800)
                .i32_lt_u()
                .select(None),
        };
        let _ = instructions.i32_to_int().end();
        function.finish(self)
    }

    /// `string_codepoint_start(s, end)`: the index of the code point that ends
    /// before the code unit `end`, or -1 when there is none.
    pub(super) fn code_string_codepoint_start(&mut self) -> FunctionId {
        let int_vt = self.repr.int.val_type();
        // params
        let s = self.wasm_local(self.repr.string.val_type()); // String
        let end = self.wasm_local(int_vt); // Int
        // locals
        let i = self.wasm_local(ValType::I32);
        // The units after the first one of a code point: the bytes 10xxxxxx,
        // and the low surrogates.
        let (mask, value) = match self.repr.string {
            StringType::Utf8(_) => (0xC0, 0x80),
            StringType::Js(_) => (0xFC00, 0xDC00),
        };
        let string = self.repr.string;
        let mut function = Function::new(self, "string_codepoint_start", &[s, end], &[int_vt]);
        let _ = function
            .extend_instructions(self)
            .local_get(end)
            .int_const(&1.into())
            .int_sub()
            .local_set(end)
            .return_if_out_of_range(s, end)
            .local_get(end)
            .int_to_i32()
            .local_set(i)
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .if_(InstrSeqType::Simple(None), |then_s| {
                        let _ = then_s
                            .local_get(s)
                            .local_get(i)
                            .string_get()
                            .i32_const(mask)
                            .i32_and()
                            .i32_const(value)
                            .i32_eq();
                        // A low surrogate without a high one before it is a
                        // code point.
                        if let StringType::Js(js) = string {
                            let _ = then_s
                                .local_get(s)
                                .local_get(i)
                                .i32_const(1)
                                .i32_sub()
                                .call(js.code_point_at)
                                .i32_const(0x10000)
                                .i32_ge_u()
                                .i32_and();
                        }
                        let _ = then_s.if_(InstrSeqType::Simple(None), |then_s| {
                            let _ = then_s
                                .local_get(i)
                                .i32_const(1)
                                .i32_sub()
                                .local_set(i)
                                .br(loop_id);
                        });
                    });
            })
            .local_get(i)
            .i32_to_int()
            .end();
        function.finish(self)
    }

    /// `string_codepoint_size(codepoint)`: the number of code units of a code
    /// point, 0 for the -1 that `string_codepoint_at` gives out of range.
    pub(super) fn code_string_codepoint_size(&mut self) -> FunctionId {
        let int_vt = self.repr.int.val_type();
        let codepoint = self.wasm_local(int_vt); // Int
        let limits: &[i32] = match self.repr.string {
            StringType::Utf8(_) => &[0x80, 0x800, 0x10000],
            StringType::Js(_) => &[0x10000],
        };
        let mut function = Function::new(self, "string_codepoint_size", &[codepoint], &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(codepoint)
            .int_const(&0.into())
            .int_ge();
        for limit in limits {
            let _ = instructions
                .local_get(codepoint)
                .int_const(&(*limit).into())
                .int_ge()
                .i32_add();
        }
        let _ = instructions.i32_to_int().end();
        function.finish(self)
    }

    /// `string_find(haystack, needle, from)`: the index of the first match
    /// of `needle` in `haystack` from `from`, or -1, in the code units of
    /// `string_codeunit_slice`. A match of valid UTF-8 or UTF-16 starts at
    /// the start of a code point, so comparing code units is enough. The
    /// caller guarantees that `from` is in the bounds.
    pub(super) fn code_string_find(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        let int_vt = self.repr.int.val_type();
        // params
        let haystack = self.wasm_local(string_vt); // String
        let needle = self.wasm_local(string_vt); // String
        let from = self.wasm_local(int_vt); // Int
        // locals
        let i = self.wasm_local(ValType::I32);
        let j = self.wasm_local(ValType::I32);
        let needle_len = self.wasm_local(ValType::I32);
        let last = self.wasm_local(ValType::I32); // the last start of a match
        let first = self.wasm_local(ValType::I32); // needle[0]
        let mut function =
            Function::new(self, "_string_find", &[haystack, needle, from], &[int_vt]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            .local_get(from)
            .int_to_i32()
            .local_set(i)
            .local_get(needle)
            .string_len()
            .local_tee(needle_len)
            .i32_eqz()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .local_get(from)
                    .return_();
            })
            .local_get(haystack)
            .string_len()
            .local_get(needle_len)
            .i32_sub()
            .local_set(last)
            .local_get(needle)
            .i32_const(0)
            .string_get()
            .local_set(first)
            .loop_(InstrSeqType::Simple(None), |outer| {
                let outer_id = outer.id();
                let _ = outer
                    // if i > last
                    .local_get(i)
                    .local_get(last)
                    .i32_gt_s()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .int_const(&(-1).into())
                            .return_();
                    })
                    // if haystack[i] == first
                    .local_get(haystack)
                    .local_get(i)
                    .string_get()
                    .local_get(first)
                    .i32_eq()
                    .if_(InstrSeqType::Simple(None), |then_s| {
                        let _ = then_s
                            .i32_const(1)
                            .local_set(j)
                            .block_(InstrSeqType::Simple(None), |block_s| {
                                let block_id = block_s.id();
                                let _ = block_s.loop_(InstrSeqType::Simple(None), |inner| {
                                    let inner_id = inner.id();
                                    let _ = inner
                                        // if j >= needle_len
                                        .local_get(j)
                                        .local_get(needle_len)
                                        .i32_ge_u()
                                        .if_(InstrSeqType::Simple(None), |body| {
                                            let _ = body
                                                .local_get(i)
                                                .i32_to_int()
                                                .return_();
                                        })
                                        // haystack[i + j] != needle[j]
                                        .local_get(haystack)
                                        .local_get(i)
                                        .local_get(j)
                                        .i32_add()
                                        .string_get()
                                        .local_get(needle)
                                        .local_get(j)
                                        .string_get()
                                        .i32_ne()
                                        .br_if(block_id)
                                        .i32_inc(j)
                                        .br(inner_id);
                                });
                            });
                    })
                    .i32_inc(i)
                    .br(outer_id);
            })
            .unreachable()
            .end();
        function.finish(self)
    }

    pub(super) fn code_string_ends_with(&mut self) -> FunctionId {
        let string_vt = self.repr.string.val_type();
        // params
        let a = self.wasm_local(string_vt); // String
        let b = self.wasm_local(string_vt); // String
        // locals
        let i = self.wasm_local(ValType::I32); // I32
        let offset = self.wasm_local(ValType::I32); // I32
        let b_len = self.wasm_local(ValType::I32); // I32
        let mut function = Function::new(self, "_string_ends_with", &[a, b], &[BOOL_VALTYPE]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            // offset = a.len - b.len
            .local_get(a)
            .string_len()
            .local_get(b)
            .string_len()
            .local_tee(b_len)
            .i32_sub()
            .local_tee(offset)
            .i32_const(0)
            .i32_lt_s()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body.bool_const(false).return_();
            })
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .local_get(b_len)
                    .i32_ge_u()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body.bool_const(true).return_();
                    })
                    // a[offset + i] != b[i]
                    .local_get(a)
                    .local_get(offset)
                    .local_get(i)
                    .i32_add()
                    .string_get()
                    .local_get(b)
                    .local_get(i)
                    .string_get()
                    .i32_ne()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body.bool_const(false).return_();
                    })
                    .i32_inc(i)
                    .br(loop_id);
            })
            .unreachable()
            .end();
        function.finish(self)
    }

    /// In the order of the code points, as on Erlang: byte-wise with UTF8.
    /// With JSString, the order of the UTF-16 units differs from it when the
    /// first different units are a surrogate and a unit from 0xE000, which
    /// comes first as a code point.
    pub(super) fn code_string_less_than(&mut self) -> FunctionId {
        let utf16 = matches!(self.repr.string, StringType::Js(_));
        let string_vt = self.repr.string.val_type();
        // params
        let a = self.wasm_local(string_vt); // String
        let b = self.wasm_local(string_vt); // String
        // locals
        let i = self.wasm_local(ValType::I32); // I32
        let a_len = self.wasm_local(ValType::I32); // I32
        let b_len = self.wasm_local(ValType::I32); // I32
        let x = self.wasm_local(ValType::I32); // I32
        let y = self.wasm_local(ValType::I32); // I32
        // Pushes `unit`, with the surrogates moved after the units from
        // 0xE000 with UTF-16, which keeps the order of the code points of
        // different units.
        let code_point_order = |s: &mut Instructions<'_, '_>, unit: LocalId| {
            if !utf16 {
                let _ = s.local_get(unit);
                return;
            }
            #[rustfmt::skip]
            let _ = s
                .local_get(unit)
                .i32_const(0xE000)
                .i32_ge_u()
                .if_else(
                    ValType::I32,
                    |then_s| {
                        let _ = then_s.local_get(unit).i32_const(0x800).i32_sub();
                    },
                    |else_s| {
                        let _ = else_s
                            .local_get(unit)
                            .i32_const(0xD800)
                            .i32_ge_u()
                            .if_else(
                                ValType::I32,
                                |then_s| {
                                    let _ = then_s.local_get(unit).i32_const(0x2000).i32_add();
                                },
                                |else_s| {
                                    let _ = else_s.local_get(unit);
                                },
                            );
                    },
                );
        };
        let mut function = Function::new(self, "_string_less_than", &[a, b], &[BOOL_VALTYPE]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            .local_get(a)
            .string_len()
            .local_set(a_len)
            .local_get(b)
            .string_len()
            .local_set(b_len)
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    // the shorter string is less when it is a prefix
                    .local_get(i)
                    .local_get(b_len)
                    .i32_ge_u()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body.bool_const(false).return_();
                    })
                    .local_get(i)
                    .local_get(a_len)
                    .i32_ge_u()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body.bool_const(true).return_();
                    })
                    .local_get(a)
                    .local_get(i)
                    .string_get()
                    .local_tee(x)
                    .local_get(b)
                    .local_get(i)
                    .string_get()
                    .local_tee(y)
                    .i32_ne()
                    .if_(InstrSeqType::Simple(None), |body| {
                        code_point_order(body, x);
                        code_point_order(body, y);
                        let _ = body.i32_lt_u().return_();
                    })
                    .i32_inc(i)
                    .br(loop_id);
            })
            .unreachable()
            .end();
        function.finish(self)
    }

    pub(super) fn string_list_cons(&mut self) -> StringListCons {
        let list_type = type_::list(type_::string());
        let list_vt = self.val_type(&list_type);
        let (custom_type, cons, _, args) = self.list_type_cons(&list_type);
        let (_, index, _) = self.mono_union_subtype_index(&list_type, &custom_type, &cons, &args);
        let (rest_field, first_field) = self.list_cons_fields(&list_type);
        StringListCons {
            list_vt,
            index,
            rest_field,
            first_field,
        }
    }

    /// `string_join(strings, separator)`: one pass to size the result and
    /// another to copy, so the cost is linear in the total size instead of quadratic as with repeated `<>`.
    pub(super) fn code_string_join(&mut self) -> FunctionId {
        if let StringType::Js(js) = self.repr.string {
            return self.code_js_string_join(js);
        }
        let string_vt = self.repr.string.val_type();
        let cons = self.string_list_cons();
        // params
        let strings = self.wasm_local(cons.list_vt); // List(String)
        let separator = self.wasm_local(string_vt); // String
        // locals
        let l = self.wasm_local(cons.list_vt); // List(String)
        let item = self.wasm_local(string_vt); // String
        let total = self.wasm_local(ValType::I32); // I32
        let pos = self.wasm_local(ValType::I32); // I32
        let seen = self.wasm_local(ValType::I32); // Bool
        let r = self.wasm_local(self.repr.bytes.val_type());
        let mut function = Function::new(self, "_string_join", &[strings, separator], &[string_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.string_list_for_each(cons, strings, l, item, &|s| {
            let _ = s.separator_before(seen, &|s| {
                let _ = s
                    .local_get(total)
                    .local_get(separator)
                    .string_len()
                    .i32_add()
                    .local_set(total);
            });
            let _ = s
                .local_get(total)
                .local_get(item)
                .string_len()
                .i32_add()
                .local_set(total);
        });
        let _ = instructions
            .local_get(total)
            .bytes_new()
            .local_set(r)
            .i32_const(0)
            .local_set(seen);
        let _ = instructions.string_list_for_each(cons, strings, l, item, &|s| {
            let _ = s.separator_before(seen, &|s| {
                let _ = s
                    .local_get(r)
                    .local_get(pos)
                    .local_get(separator)
                    .i32_const(0)
                    .local_get(separator)
                    .string_len()
                    .bytes_copy_from_string()
                    .local_get(pos)
                    .local_get(separator)
                    .string_len()
                    .i32_add()
                    .local_set(pos);
            });
            let _ = s
                .local_get(r)
                .local_get(pos)
                .local_get(item)
                .i32_const(0)
                .local_get(item)
                .string_len()
                .bytes_copy_from_string()
                .local_get(pos)
                .local_get(item)
                .string_len()
                .i32_add()
                .local_set(pos);
        });
        let _ = instructions.local_get(r).string_from_bytes().end();
        function.finish(self)
    }
}
