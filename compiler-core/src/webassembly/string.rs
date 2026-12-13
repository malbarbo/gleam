// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The representation of `String` and the operations that depend on it.

use super::*;

/// Slices of up to this many bytes are copied instead of sharing the bytes of
/// the original string.
pub(super) const STRING_SLICE_COPY_MAX: i32 = 64;

/// The byte array of strings.
#[derive(Clone, Copy)]
pub(super) struct BytesType {
    pub(super) index: TypeId,
}

impl BytesType {
    pub(super) fn new(module: &mut walrus::Module) -> BytesType {
        let index = module.types.add_array(FieldType {
            element_type: StorageType::I8,
            mutable: true,
        });
        module.types.get_mut(index).name = Some("Bytes".into());
        BytesType { index }
    }

    pub(super) fn wasm_type() -> WasmType {
        WasmType::array(StorageType::I8)
    }

    pub(super) fn val_type(&self) -> ValType {
        ValType::Ref(RefType {
            heap_type: HeapType::Concrete(self.index),
            nullable: false,
        })
    }
}

/// How a `String` is represented, see `WasmString`.
#[derive(Clone, Copy)]
pub(super) enum StringType {
    Utf8(Utf8String),
    Js(JsString),
}

impl StringType {
    pub(super) fn new(
        module: &mut walrus::Module,
        bytes: BytesType,
        cell: TypeId,
        string: WasmString,
    ) -> Self {
        match string {
            WasmString::Utf8 => StringType::Utf8(Utf8String::new(module, bytes, cell)),
            WasmString::JsString => StringType::Js(JsString::new(module, bytes)),
        }
    }

    pub(super) fn val_type(&self) -> ValType {
        ValType::Ref(RefType {
            heap_type: self.heap_type(),
            nullable: false,
        })
    }

    pub(super) fn val_type_nullable(&self) -> ValType {
        ValType::Ref(RefType {
            heap_type: self.heap_type(),
            nullable: true,
        })
    }

    pub(super) fn heap_type(&self) -> HeapType {
        match self {
            StringType::Utf8(utf8) => HeapType::Concrete(utf8.type_index),
            StringType::Js(_) => HeapType::Abstract(walrus::AbstractHeapType::Extern),
        }
    }

    /// The initial value of a string global, set by the start function.
    pub(super) fn null_const(&self) -> ConstExpr {
        ConstExpr::RefNull(RefType {
            nullable: true,
            heap_type: self.heap_type(),
        })
    }
}

/// `String` is a view `{ bytes, off, len }` over an immutable byte array, so
/// slicing is O(1). Small slices, and slices smaller than a quarter of the
/// array they come from, are copied: tokens never retain big strings and a
/// view retains at most 4 times its size, while consuming a string from the
/// start stays linear (the copies form a geometric series).
///
/// A string made by `<>` also has the `Cell` of its bytes, with
/// the end of the bytes written so far, as a bit array (see
/// `runtime/bit_array.gleam`): a string that ends there is extended by
/// writing after it, in the same bytes, which makes `acc <> s` in a loop
/// linear. The other strings have no `Cell`, and are copied to bytes of
/// their exact size, so a single `<>` does not take twice its memory.
#[derive(Clone, Copy)]
pub(super) struct Utf8String {
    /// The `String` struct, `{ bytes, off, len, written: (ref null Cell) }`.
    pub(super) type_index: TypeId,
    /// The `Cell` of the runtime.
    pub(super) cell: TypeId,
    /// `(s: String, i: i32) -> i32`: the byte at `i`.
    byte_at: FunctionId,
    /// `(bytes) -> String`: a string with all of `bytes`.
    from_bytes: FunctionId,
    /// `(dst: bytes, dst_off: i32, src: String, src_off: i32, len: i32)`.
    copy_to_bytes: FunctionId,
    /// `(s: String, start: i32, len: i32) -> String`, applying the slice
    /// rule.
    slice: FunctionId,
}

impl Utf8String {
    fn new(module: &mut walrus::Module, bytes: BytesType, cell: TypeId) -> Utf8String {
        let bytes_index = bytes.index;
        let bytes_vt = bytes.val_type();
        let immutable = |val_type| FieldType {
            element_type: StorageType::Val(val_type),
            mutable: false,
        };
        let type_index = module.types.add_struct(vec![
            immutable(bytes_vt),
            immutable(ValType::I32),
            immutable(ValType::I32),
            immutable(ValType::Ref(RefType {
                heap_type: HeapType::Concrete(cell),
                nullable: true,
            })),
        ]);
        module.types.get_mut(type_index).name = Some("String".into());
        let string_vt = ValType::Ref(RefType {
            heap_type: HeapType::Concrete(type_index),
            nullable: false,
        });

        let byte_at = {
            let s = module.locals.add(string_vt);
            let i = module.locals.add(ValType::I32);
            let mut fb = FunctionBuilder::new(
                &mut module.types,
                &[string_vt, ValType::I32],
                &[ValType::I32],
            );
            let _ = fb.name("_string_byte_at".into());
            let _ = fb
                .func_body()
                .local_get(s)
                .struct_get(type_index, 0)
                .local_get(s)
                .struct_get(type_index, 1)
                .local_get(i)
                .binop(BinaryOp::I32Add)
                .array_get_u(bytes_index);
            fb.finish(vec![s, i], &mut module.funcs)
        };

        let from_bytes = {
            let bytes = module.locals.add(bytes_vt);
            let mut fb = FunctionBuilder::new(&mut module.types, &[bytes_vt], &[string_vt]);
            let _ = fb.name("_string_from_bytes".into());
            let _ = fb
                .func_body()
                .local_get(bytes)
                .i32_const(0)
                .local_get(bytes)
                .array_len()
                .ref_null(RefType {
                    heap_type: HeapType::Concrete(cell),
                    nullable: true,
                })
                .struct_new(type_index);
            fb.finish(vec![bytes], &mut module.funcs)
        };

        let copy_to_bytes = {
            let dst = module.locals.add(bytes_vt);
            let dst_off = module.locals.add(ValType::I32);
            let src = module.locals.add(string_vt);
            let src_off = module.locals.add(ValType::I32);
            let len = module.locals.add(ValType::I32);
            let mut fb = FunctionBuilder::new(
                &mut module.types,
                &[
                    bytes_vt,
                    ValType::I32,
                    string_vt,
                    ValType::I32,
                    ValType::I32,
                ],
                &[],
            );
            let _ = fb.name("_string_copy_to_bytes".into());
            let _ = fb
                .func_body()
                .local_get(dst)
                .local_get(dst_off)
                .local_get(src)
                .struct_get(type_index, 0)
                .local_get(src)
                .struct_get(type_index, 1)
                .local_get(src_off)
                .binop(BinaryOp::I32Add)
                .local_get(len)
                .array_copy(bytes_index, bytes_index);
            fb.finish(vec![dst, dst_off, src, src_off, len], &mut module.funcs)
        };

        let slice = {
            let s = module.locals.add(string_vt);
            let start = module.locals.add(ValType::I32);
            let len = module.locals.add(ValType::I32);
            let bytes = module.locals.add(bytes_vt);
            let copy = module.locals.add(bytes_vt);
            let mut fb = FunctionBuilder::new(
                &mut module.types,
                &[string_vt, ValType::I32, ValType::I32],
                &[string_vt],
            );
            let _ = fb.name("_string_slice".into());
            let mut body = fb.func_body();
            let _ = body
                .local_get(s)
                .struct_get(type_index, 0)
                .local_set(bytes)
                // len <= 64 || len < bytes.len / 4
                .local_get(len)
                .i32_const(STRING_SLICE_COPY_MAX)
                .binop(BinaryOp::I32LeU)
                .local_get(len)
                .local_get(bytes)
                .array_len()
                .i32_const(2)
                .binop(BinaryOp::I32ShrU)
                .binop(BinaryOp::I32LtU)
                .binop(BinaryOp::I32Or)
                .if_else(
                    string_vt,
                    |then_s| {
                        let _ = then_s
                            .local_get(len)
                            .array_new_default(bytes_index)
                            .local_tee(copy)
                            .i32_const(0)
                            .local_get(bytes)
                            .local_get(s)
                            .struct_get(type_index, 1)
                            .local_get(start)
                            .binop(BinaryOp::I32Add)
                            .local_get(len)
                            .array_copy(bytes_index, bytes_index)
                            .local_get(copy)
                            .i32_const(0)
                            .local_get(len)
                            .ref_null(RefType {
                                heap_type: HeapType::Concrete(cell),
                                nullable: true,
                            })
                            .struct_new(type_index);
                    },
                    |else_s| {
                        let _ = else_s
                            .local_get(bytes)
                            .local_get(s)
                            .struct_get(type_index, 1)
                            .local_get(start)
                            .binop(BinaryOp::I32Add)
                            .local_get(len)
                            .local_get(s)
                            .struct_get(type_index, 3)
                            .struct_new(type_index);
                    },
                );
            fb.finish(vec![s, start, len], &mut module.funcs)
        };

        Utf8String {
            type_index,
            cell,
            byte_at,
            from_bytes,
            copy_to_bytes,
            slice,
        }
    }
}

impl<'a, 'b> Instructions<'a, 'b> {
    /// `[dst: bytes, dst_off, src: String, src_off, len] -> []`.
    pub(super) fn bytes_copy_from_string(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self.call(utf8.copy_to_bytes),
            StringType::Js(_) => unreachable!("a JavaScript string has no bytes"),
        }
    }

    /// `[bytes] -> [String]`: the string of all the bytes, which must not be
    /// changed afterwards.
    pub(super) fn string_from_bytes(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self.call(utf8.from_bytes),
            StringType::Js(js) => self.call(js.from_bytes),
        }
    }

    /// `[bytes, off, len] -> [String]`: the string of the UTF-8 bytes
    /// `bytes[off..off + len]`, which must not be changed afterwards.
    pub(super) fn string_from_utf8(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self
                .ref_null(HeapType::Concrete(utf8.cell))
                .struct_new(utf8.type_index),
            StringType::Js(js) => self.call(js.from_utf8),
        }
    }

    /// `[s, i] -> [unit]`: the code unit `i` of `s`, a byte with UTF8 and a
    /// UTF-16 unit with JSString.
    pub(super) fn string_get(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self.call(utf8.byte_at),
            StringType::Js(js) => self.call(js.char_code_at),
        }
    }

    /// `[s] -> [len]`: the number of code units of `s`.
    pub(super) fn string_len(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self.struct_get(utf8.type_index, 2),
            StringType::Js(js) => self.call(js.length),
        }
    }

    /// `[s] -> [len]`: the number of UTF-8 bytes of `s`.
    pub(super) fn string_utf8_len(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(_) => self.string_len(),
            StringType::Js(js) => self.call(js.utf8_len),
        }
    }

    /// `[] -> []`: sets `len` to the number of UTF-8 bytes of `s`, which are
    /// in `bytes` from `off` and must not be changed, converting a JavaScript
    /// string only once, to a new array.
    pub(super) fn string_utf8_view(
        &mut self,
        s: LocalId,
        bytes: LocalId,
        off: LocalId,
        len: LocalId,
    ) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self
                .local_get(s)
                .struct_get(utf8.type_index, 0)
                .local_set(bytes)
                .local_get(s)
                .struct_get(utf8.type_index, 1)
                .local_set(off)
                .local_get(s)
                .string_len()
                .local_set(len),
            StringType::Js(js) => self
                .local_get(s)
                .call(js.to_utf8)
                .local_tee(bytes)
                .array_len()
                .local_set(len)
                .i32_const(0)
                .local_set(off),
        }
    }

    /// `[s, start, len] -> [String]`: the `len` code units from `start`,
    /// sharing the bytes of `s` when the slice is big with UTF8.
    pub(super) fn string_slice(&mut self) -> &mut Self {
        match self.repr.string {
            StringType::Utf8(utf8) => self.call(utf8.slice),
            StringType::Js(js) => self.call(js.slice),
        }
    }

    /// `[] -> []`: returns the `Int` -1 when `index`, an `Int`, is not the
    /// index of a code unit of `s`.
    pub(super) fn return_if_out_of_range(&mut self, s: LocalId, index: LocalId) -> &mut Self {
        self.local_get(index)
            .local_get(s)
            .string_len()
            .i32_to_int()
            .int_ge_u()
            .if_(InstrSeqType::Simple(None), |then_s| {
                let _ = then_s.int_const(&(-1).into()).return_();
            })
    }

    /// `[] -> [c]`: the code point that starts at the byte `i` of `s`, or
    /// U+FFFD when the byte is in the middle of one. `first` is a temporary.
    pub(super) fn utf8_code_point(&mut self, s: LocalId, i: LocalId, first: LocalId) -> &mut Self {
        let i32_type = ValType::I32;
        self.local_get(s)
            .local_get(i)
            .string_get()
            .local_tee(first)
            .i32_const(0x80)
            .i32_lt_u()
            .if_else(
                i32_type,
                |then_s| {
                    let _ = then_s.local_get(first);
                },
                |else_s| {
                    let _ = else_s.local_get(first).i32_const(0xC0).i32_lt_u().if_else(
                        i32_type,
                        |then_s| {
                            let _ = then_s.i32_const(0xFFFD);
                        },
                        |else_s| else_s.utf8_sequence(s, i, first, 2),
                    );
                },
            )
    }

    /// `[] -> [c]`: the code point of the `size` or more bytes of `s` from
    /// `i`, whose first one is `first`.
    fn utf8_sequence(&mut self, s: LocalId, i: LocalId, first: LocalId, size: i32) {
        // 110xxxxx, 1110xxxx or 11110xxx.
        let decode = |seq: &mut Instructions<'_, '_>| {
            let _ = seq.local_get(first).i32_const(0xFF >> (size + 1)).i32_and();
            for offset in 1..size {
                let _ = seq
                    .i32_const(6)
                    .i32_shl()
                    .local_get(s)
                    .local_get(i)
                    .i32_const(offset)
                    .i32_add()
                    .string_get()
                    .i32_const(0x3F)
                    .i32_and()
                    .i32_or();
            }
        };
        if size == 4 {
            return decode(self);
        }
        let _ = self
            .local_get(first)
            // The first byte of a longer sequence has one more bit.
            .i32_const(0x80 >> size)
            .i32_and()
            .if_else(
                ValType::I32,
                |then_s| then_s.utf8_sequence(s, i, first, size + 1),
                decode,
            );
    }

    /// `[] -> [rest]`: `s` without `prefix`, which it starts with.
    pub(super) fn string_drop_prefix(&mut self, s: LocalId, prefix: &str) -> &mut Self {
        let prefix_len = match self.repr.string {
            StringType::Utf8(_) => prefix.len(),
            StringType::Js(_) => prefix.encode_utf16().count(),
        } as i32;
        self.local_get(s)
            .i32_const(prefix_len)
            .local_get(s)
            .string_len()
            .i32_const(prefix_len)
            .i32_sub()
            .string_slice()
    }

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

    /// `[len] -> [bytes]`: a zeroed byte array to build a string.
    pub(super) fn bytes_new(&mut self) -> &mut Self {
        self.array_new_default(self.repr.bytes.index)
    }

    /// `[bytes, i, byte] -> []`.
    pub(super) fn bytes_set(&mut self) -> &mut Self {
        self.array_set(self.repr.bytes.index)
    }

    /// `[bytes, i] -> [byte]`.
    pub(super) fn bytes_get(&mut self) -> &mut Self {
        self.array_get_u(self.repr.bytes.index)
    }
}

/// The cons of `List(String)`, which `string_join` walks.
#[derive(Clone, Copy)]
pub(super) struct StringListCons {
    pub(super) list_vt: ValType,
    index: TypeId,
    rest_field: u32,
    first_field: Option<u32>,
}

impl<'a> Generator<'a> {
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

    /// Sets the globals of the string literals, see `string_index`.
    pub(super) fn code_string_literals(&mut self, instructions: &mut Instructions<'_, '_>) {
        if let StringType::Js(_) = self.string {
            return;
        }
        for (string, index) in self.strings.clone() {
            self.push_bytes(instructions, string.as_bytes().to_vec());
            let _ = instructions.string_from_bytes().global_set(index);
        }
    }

    pub(super) fn string_index(&mut self, string: &EcoString) -> GlobalId {
        let string = convert_string_escape_chars(string);
        if let Some(id) = self.strings.get(string.as_str()) {
            return *id;
        }
        let id = match self.string {
            StringType::Utf8(_) => {
                let val_type = self.string.val_type_nullable();
                let init = self.string.null_const();
                self.wasm_module
                    .globals
                    .add_local(val_type, true, false, init)
            }
            StringType::Js(_) => self.js_string_literal(&string),
        };
        // Named after the text it holds. A module carries one of these per
        // distinct literal and they are otherwise identical, so a disassembly
        // reading `global.set 7` says nothing about which literal that is.
        self.wasm_module.globals.get_mut(id).name = Some(format!(
            "string@{}<{}>",
            self.strings.len(),
            string_tag(&string)
        ));
        let _ = self.strings.insert(string, id);
        id
    }

    /// Pushes a new array with `bytes`, which are put in a data segment.
    pub(super) fn push_bytes(&mut self, instructions: &mut Instructions<'_, '_>, bytes: Vec<u8>) {
        let length = bytes.len() as i32;
        let data = self.wasm_module.data.add(walrus::DataKind::Passive, bytes);
        let _ = instructions
            .i32_const(0)
            .i32_const(length)
            .array_new_data(self.bytes.index, data);
    }
}

/// A few characters of a string literal, safe to put in a wasm name. The
/// name section is read by hand and by `wasm-tools print`, so this only has
/// to be legible, not injective -- the index in `string@{i}<{tag}>` is what
/// tells two literals apart.
fn string_tag(s: &str) -> String {
    s.chars()
        .take(16)
        .map(|c| match c.is_ascii_alphanumeric() {
            true => c,
            false => '_',
        })
        .collect()
}
