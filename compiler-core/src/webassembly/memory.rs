// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The linear memory, which the functions in Rust, the ones of the environment
//! and the text of the values use: the copies of strings and bytes between it
//! and the values of the program, and the writes that make it grow.

use super::*;

impl<'a, 'b> Instructions<'a, 'b> {
    fn memory_size(&mut self) -> &mut Self {
        let memory = self.repr.memory.expect("memory available");
        let _ = self.seq.as_mut().memory_size(memory);
        self
    }

    fn memory_grow(&mut self) -> &mut Self {
        let memory = self.repr.memory.expect("memory available");
        let _ = self.seq.as_mut().memory_grow(memory);
        self
    }

    /// Ensure linear memory is large enough to access the given address.
    /// Takes the required end address on the stack, leaves nothing.
    pub(super) fn ensure_memory(&mut self, local: LocalId) -> &mut Self {
        #[rustfmt::skip]
        let _ = self
            .memory_size()
            .i32_const(16)
            .i32_shl()
            .i32_sub()
            .local_tee(local)
            .i32_const(0)
            .i32_gt_s()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body
                    .local_get(local)
                    .i32_const(65535)
                    .i32_add()
                    .i32_const(16)
                    .i32_shr_u()
                    .memory_grow()
                    .drop();
            });
        self
    }

    /// Writes `byte` at the address in `dest` and increments it, growing the
    /// memory when `dest` is past its end.
    pub(super) fn write_byte(&mut self, dest: LocalId, byte: u8) -> &mut Self {
        #[rustfmt::skip]
        let _ = self
            .local_get(dest)
            .memory_size()
            .i32_const(16)
            .i32_shl()
            .i32_ge_u()
            .if_(InstrSeqType::Simple(None), |body| {
                let _ = body.i32_const(1).memory_grow().drop();
            })
            .local_get(dest)
            .byte_store(byte)
            .i32_inc(dest);
        self
    }

    pub(super) fn byte_store(&mut self, byte: u8) -> &mut Self {
        self.i32_const(byte as i32).i32_store8(MemArg {
            offset: 0,
            align: 0,
        })
    }
}

impl<'a> Generator<'a> {
    pub(super) fn code_string_to_memory(&mut self) -> FunctionId {
        let string_vt = self.string.val_type();
        // params
        let s = self.wasm_local(string_vt); // String
        let dest = self.wasm_local(ValType::I32); // I32
        // locals
        let bytes = self.wasm_local(self.bytes.val_type());
        let off = self.wasm_local(ValType::I32); // I32
        let len = self.wasm_local(ValType::I32); // I32
        let i = self.wasm_local(ValType::I32); // I32
        let needed = self.wasm_local(ValType::I32); // I32
        // result len - I32
        let mut function = Function::new(self, "_string_to_memory", &[s, dest], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .string_utf8_view(s, bytes, off, len)
            .local_get(dest)
            .local_get(len)
            .i32_add()
            .ensure_memory(needed)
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
                        let _ = body
                            .local_get(dest)
                            // value
                            .local_get(bytes)
                            .local_get(off)
                            .local_get(i)
                            .i32_add()
                            .bytes_get()
                            // store
                            .i32_store8(MemArg { offset: 0, align: 0 })
                            .i32_inc(dest)
                            .i32_inc(i)
                            .br(loop_id);
                    });
            })
            .local_get(len)
            .end();
        function.finish(self)
    }

    pub(super) fn code_memory_to_string(&mut self) -> FunctionId {
        let string_vt = self.string.val_type();
        // params
        let src = self.wasm_local(ValType::I32); // I32
        let len = self.wasm_local(ValType::I32); // I32
        // locals
        let i = self.wasm_local(ValType::I32); // I32
        // result bytes
        let s = self.wasm_local(self.bytes.val_type());
        let mut function = Function::new(self, "_memory_to_string", &[src, len], &[string_vt]);
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(len)
            .bytes_new()
            .local_set(s)
            .i32_const(0)
            .local_set(i)
            .loop_(InstrSeqType::Simple(None), |loop_s| {
                let loop_id = loop_s.id();
                let _ = loop_s
                    .local_get(i)
                    .local_get(len)
                    .i32_lt_u()
                    .if_(InstrSeqType::Simple(None), |body| {
                        let _ = body
                            .local_get(s)
                            .local_get(i)
                            .local_get(src)
                            .i32_load8_u(MemArg { offset: 0, align: 0 })
                            .bytes_set()
                            .i32_inc(src)
                            .i32_inc(i)
                            .br(loop_id);
                    });
            })
            .local_get(s)
            .string_from_bytes()
            .end();
        function.finish(self)
    }

    /// `bytes_to_memory(words, start, size, address)`: writes `size` bytes
    /// of `words` from `start` at `address` of the linear memory.
    pub(super) fn code_bytes_to_memory(&mut self) -> FunctionId {
        // params
        let words = self.wasm_local(self.words.val_type());
        let start_int = self.wasm_local(self.int.val_type());
        let size_int = self.wasm_local(self.int.val_type());
        let dest = self.wasm_local(ValType::I32);
        // locals
        let start = self.wasm_local(ValType::I32);
        let size = self.wasm_local(ValType::I32);
        let needed = self.wasm_local(ValType::I32);
        let mut function = Function::new(
            self,
            "_bytes_to_memory",
            &[words, start_int, size_int, dest],
            &[BOOL_VALTYPE],
        );
        let mut instructions = function.extend_instructions(self);
        #[rustfmt::skip]
        let _ = instructions
            .local_get(start_int).int_to_i32().local_set(start)
            .local_get(size_int).int_to_i32().local_set(size)
            .local_get(dest)
            .local_get(size)
            .i32_add()
            .ensure_memory(needed);
        self.words_unpack(
            &mut instructions,
            words,
            start,
            size,
            |instructions, k, byte| {
                let _ = instructions
                    .local_get(dest)
                    .local_get(k)
                    .i32_add()
                    .local_get(byte)
                    .i32_store8(MemArg {
                        offset: 0,
                        align: 0,
                    });
            },
        );
        // Nil
        let _ = instructions.i32_const(0).end();
        function.finish(self)
    }

    /// `bytes_from_memory(address, size)`: words with the `size` bytes at
    /// `address` of the linear memory.
    pub(super) fn code_bytes_from_memory(&mut self) -> FunctionId {
        // params
        let src = self.wasm_local(ValType::I32);
        let size = self.wasm_local(self.int.val_type());
        // locals
        let words = self.wasm_local(self.words.val_type());
        let len = self.wasm_local(ValType::I32);
        let at = self.wasm_local(ValType::I32);
        let mut function = Function::new(
            self,
            "_bytes_from_memory",
            &[src, size],
            &[self.words.val_type()],
        );
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(size)
            .int_to_i32()
            .local_tee(len)
            .words_new()
            .local_set(words)
            .i32_const(0)
            .local_set(at);
        self.words_pack(&mut instructions, words, at, len, |instructions, k| {
            let _ = instructions
                .local_get(src)
                .local_get(k)
                .i32_add()
                .i32_load8_u(MemArg {
                    offset: 0,
                    align: 0,
                });
        });
        let _ = instructions.local_get(words).end();
        function.finish(self)
    }
}

/// The access to the memory at any address, `offset` bytes after it.
pub(super) fn mem_arg(offset: u64) -> MemArg {
    MemArg { align: 1, offset }
}
