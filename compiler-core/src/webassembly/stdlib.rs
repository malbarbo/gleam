// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Compiler builtins used by the standard library: operations that map to a
//! few wasm instructions or that work directly on GC values. See
//! `builtins-wasm/ABI.md` for their contract.

use super::*;

/// The direction of a shift of an `Int`, arithmetic to the right.
#[derive(Clone, Copy, Debug)]
pub(super) enum Shift {
    Left,
    Right,
}

impl Shift {
    fn opposite(self) -> Shift {
        match self {
            Shift::Left => Shift::Right,
            Shift::Right => Shift::Left,
        }
    }
}

impl Instructions<'_, '_> {
    /// Emits `builtin` over its arguments on the stack when it is a few
    /// instructions that need no locals, so that a call to it is replaced by
    /// them. Returns false, emitting nothing, for any other builtin.
    pub(super) fn builtin_inline(&mut self, builtin: CompilerBuiltin) -> bool {
        use CompilerBuiltin as B;
        let _ = match builtin {
            B::IntBitwiseAnd => self.int_and(),
            B::IntBitwiseOr => self.int_or(),
            B::IntBitwiseExclusiveOr => self.int_xor(),
            B::IntToFloat => self.int_to_float(),
            B::IntPopcount => self.int_popcnt(),
            B::FloatFloor => self.float_floor(),
            B::FloatCeiling => self.float_ceil(),
            B::FloatSquareRoot => self.float_sqrt(),
            B::FloatTruncate => self.float_to_int_sat(),
            B::I32ToInt | B::UtfCodepointToInt => self.i32_to_int(),
            B::IntToI32 | B::UnsafeIntToUtfCodepoint => self.int_to_i32(),
            B::I64ToInt => self.i64_to_int(),
            B::IntToI64 => self.int_to_i64(),
            // With an `Int` of any size these four are functions.
            B::IntToInteger => {
                let ProgramInt::Machine(to) = self.base.program_int else {
                    return false;
                };
                let from = self.base.int;
                self.convert_int(IntConversion::Machine { from, to })
            }
            B::IntegerToInt => {
                let ProgramInt::Machine(from) = self.base.program_int else {
                    return false;
                };
                let to = self.base.int;
                self.convert_int(IntConversion::Machine { from, to })
            }
            B::IntegerToF64 => {
                let ProgramInt::Machine(int) = self.base.program_int else {
                    return false;
                };
                let _ = self.with_int(int).int_to_float().float_to_f64();
                self
            }
            B::IntegerFromF64 => {
                let ProgramInt::Machine(int) = self.base.program_int else {
                    return false;
                };
                let _ = self.with_int(int).f64_to_float().float_to_int_sat();
                self
            }
            B::IntegerIsSmall => self.integer_is_small(),
            B::IntegerSmall => self.integer_small().i32_to_int(),
            // The same value, in a type that has all of the ones of the other.
            B::IntegerFromBig | B::IntegerChecked => self,
            B::IntegerTooLarge => self.ref_null(HeapType::Abstract(walrus::AbstractHeapType::Eq)),
            B::DigitsNew => self.array_new_default(self.base.digits),
            B::DigitsSize => self.array_len().i32_to_int(),
            B::DigitsGet => {
                let digits = self.base.digits;
                self.array_get(digits).i64_extend_i32_u().i64_to_int()
            }
            B::DigitsSet => self.array_set(self.base.digits).nil_const(),
            B::DigitsCopy => self
                .array_copy(self.base.digits, self.base.digits)
                .nil_const(),
            B::IntDivideUnsigned => self.int_div_u(),
            B::IntLessThanUnsigned => self.int_lt_u(),
            B::IntShiftRightUnsigned => self.int_shr_u(),
            B::IntLeadingZeros => self.int_clz(),
            B::F32ToFloat => self.f32_to_float(),
            B::FloatToF32 => self.float_to_f32(),
            B::F64ToFloat => self.f64_to_float(),
            B::FloatToF64 => self.float_to_f64(),
            B::I32Add => self.i32_add(),
            B::I32Sub => self.i32_sub(),
            B::I32Mul => self.i32_mul(),
            B::I32And => self.i32_and(),
            B::I32Or => self.i32_or(),
            B::I32Xor => self.i32_xor(),
            B::I32ShiftLeft => self.i32_shl(),
            B::I32ShiftRight => self.i32_shr_s(),
            B::I32ShiftRightUnsigned => self.i32_shr_u(),
            B::I64Add => self.i64_add(),
            B::I64Sub => self.i64_sub(),
            B::I64Mul => self.i64_mul(),
            B::I64And => self.i64_and(),
            B::I64Or => self.i64_or(),
            B::I64Xor => self.i64_xor(),
            B::I64ShiftLeft => self.i64_shl(),
            B::I64ShiftRight => self.i64_shr_s(),
            B::I64ShiftRightUnsigned => self.i64_shr_u(),
            B::StringByteSize => self.string_utf8_len().i32_to_int(),
            B::StringCodeunitSize => self.string_len().i32_to_int(),
            B::BytesNew => self.words_new(),
            B::BytesSize => self.array_len().i32_const(3).i32_shl().i32_to_int(),
            B::Float64Byte => self
                .i64_shr_u()
                .i32_wrap_i64()
                .i32_const(0xFF)
                .i32_and()
                .i32_to_int(),
            B::Float32Byte => self.i32_shr_u().i32_const(0xFF).i32_and().i32_to_int(),
            B::Float64FromBits => self.i64_or().f64_reinterpret_i64().f64_to_float(),
            B::Float32FromBits => self.f32_reinterpret_i32().f32_to_float(),
            B::CellNew => self.struct_new(self.base.cell),
            B::CellGet => self.struct_get(self.base.cell, CELL_VALUE).i64_to_int(),
            B::CellSet => self.struct_set(self.base.cell, CELL_VALUE).i32_const(0),
            B::MemoryLoadU32 => self.i32_load(mem_arg(0)),
            B::MemoryLoadI64 => self.i64_load(mem_arg(0)),
            B::MemoryStoreU32 => self.i32_store(mem_arg(0)).nil_const(),
            B::MemoryStoreI64 => self.i64_store(mem_arg(0)).nil_const(),
            B::StringToMemory
            | B::MemoryToString
            | B::IntBitwiseShiftLeft
            | B::IntBitwiseShiftRight
            | B::FloatRound
            | B::StringCodeunitSlice
            | B::StringCodeunitAt
            | B::StringCodepointAt
            | B::StringCodepointStart
            | B::StringCodepointSize
            | B::StringFind
            | B::StringToBits
            | B::BytesGet
            | B::BytesSet
            | B::BitsCopy
            | B::BytesWriteString
            | B::BytesToString
            | B::BytesIsUtf8
            | B::BytesToMemory
            | B::BytesFromMemory
            | B::StringStartsWith
            | B::StringEndsWith
            | B::StringLessThan
            | B::StringJoin
            | B::GlobalGet
            | B::GlobalSet
            | B::IntegerBig
            | B::InterruptCount => return false,
        };
        true
    }

    /// Converts the argument at `index` of `builtin`, just pushed, to the
    /// type that `builtin_inline` expects: the `Int` positions and sizes of
    /// `Words` are `i32`, a float whose bytes are taken is its bits, and the
    /// bits of a float are `i64` or `i32`, and the value of a cell is `i64`.
    /// Only builtins that `builtin_inline` emits convert their arguments.
    pub(super) fn builtin_argument(&mut self, builtin: CompilerBuiltin, index: usize) -> &mut Self {
        use CompilerBuiltin as B;
        match (builtin, index) {
            // The bits of the float, shifted by the second argument.
            (B::Float64Byte, 0) => self.float_to_f64().f64_reinterpret(),
            (B::Float64Byte, _) => self.int_to_i64(),
            (B::Float32Byte, 0) => self.float_to_f32().f32_reinterpret(),
            // The value of a cell is an `i64`.
            (B::CellNew, 0) | (B::CellSet, 1) => self.int_to_i64(),
            // The high and the low 32 bits of the float, joined.
            (B::Float64FromBits, 0) => self.int_to_i64().i64_const(32).i64_shl(),
            (B::Float64FromBits, _) => self.int_to_i64().i64_const(0xFFFF_FFFF).i64_and(),
            // The indexes, the sizes and the values of digits.
            (B::DigitsNew, _)
            | (B::DigitsGet, 1)
            | (B::DigitsSet, 1 | 2)
            | (B::DigitsCopy, 1 | 3 | 4) => self.int_to_i32(),
            // Sizes of bytes, and the bits of an `f32`.
            (B::BytesNew | B::Float32FromBits, _) | (B::Float32Byte, 1) => self.int_to_i32(),
            // The amount of a shift, which wasm takes modulo the width.
            (B::I32ShiftLeft | B::I32ShiftRight | B::I32ShiftRightUnsigned, 1) => self.int_to_i32(),
            (B::I64ShiftLeft | B::I64ShiftRight | B::I64ShiftRightUnsigned, 1) => self.int_to_i64(),
            _ => self,
        }
    }

    /// Shifts the `Int` of `x` by the `Int` of `n`, which it changes, by any
    /// amount: a negative shift goes the other way, and shifting by the
    /// width of `Int` or more gives 0 (or -1 for an arithmetic right shift
    /// of a negative number), unlike the wasm instructions that take the
    /// shift modulo the width.
    fn int_shift(&mut self, shift: Shift, x: LocalId, n: LocalId) -> &mut Self {
        let int_vt = self.base.int.val_type();
        let bits = self.int_bits();
        // `n` is non negative or `MIN` (whose negation is itself);
        // compared unsigned, `MIN` is out of range like any big shift.
        let shift_by_n = |s: &mut Instructions<'_, '_>, shift: Shift| {
            let _ = s.local_get(n).int_const(&bits.into()).int_ge_u().if_else(
                int_vt,
                |then_s| {
                    let _ = match shift {
                        Shift::Left => then_s.int_const(&0.into()),
                        Shift::Right => then_s
                            .local_get(x)
                            .int_const(&(bits - 1).into())
                            .int_shr_s(),
                    };
                },
                |else_s| {
                    let _ = else_s.local_get(x).local_get(n).int_shift_raw(shift);
                },
            );
        };
        #[rustfmt::skip]
        let _ = self
            .local_get(n)
            .int_const(&0.into())
            .int_lt()
            .if_else(
                int_vt,
                |then_s| {
                    let _ = then_s
                        .int_const(&0.into())
                        .local_get(n)
                        .int_sub()
                        .local_set(n);
                    shift_by_n(then_s, shift.opposite());
                },
                |else_s| shift_by_n(else_s, shift),
            );
        self
    }

    /// Shifts the `Int` on the stack by the constant `amount`, like
    /// `int_shift` does for any amount.
    pub(super) fn int_shift_by(&mut self, shift: Shift, amount: &BigInt) -> &mut Self {
        let (shift, amount) = if *amount < BigInt::from(0) {
            (shift.opposite(), -amount)
        } else {
            (shift, amount.clone())
        };
        let bits = self.int_bits();
        if amount < BigInt::from(bits) {
            return self.int_const(&amount).int_shift_raw(shift);
        }
        match shift {
            Shift::Left => self.drop().int_const(&0.into()),
            Shift::Right => self.int_const(&(bits - 1).into()).int_shr_s(),
        }
    }

    /// The wasm instruction of `shift`, which takes the amount modulo the width.
    pub(super) fn int_shift_raw(&mut self, shift: Shift) -> &mut Self {
        match shift {
            Shift::Left => self.int_shl(),
            Shift::Right => self.int_shr_s(),
        }
    }
}

impl<'a> Generator<'a> {
    /// The call of `builtin`, of the `Int` `int`, with `arguments` in place, if it needs locals for
    /// them, which `builtin_inline` has not. Returns `false`, with nothing
    /// emitted, for the other ones.
    pub(super) fn builtin_with_locals(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        builtin: CompilerBuiltin,
        int: MachineInt,
        arguments: &[TypedCallArg],
    ) -> bool {
        use CompilerBuiltin as B;
        if builtin == B::BytesGet {
            let [words, i] = arguments else {
                panic!("wrong number of arguments of {builtin:?}")
            };
            let index = self.wasm_local(ValType::I32);
            let _ = instructions
                .expression(self, scope, &words.value)
                .expression(self, scope, &i.value)
                .int_to_i32()
                .words_get_byte(index)
                .i32_to_int();
            return true;
        }
        if builtin == B::IntegerBig {
            let [value] = arguments else {
                panic!("wrong number of arguments of {builtin:?}")
            };
            let big = self.type_id(&big_type());
            let _ = instructions
                .expression(self, scope, &value.value)
                .ref_cast_non_null(HeapType::Concrete(big));
            return true;
        }
        // Without the call of an empty function in each pass. The argument is a
        // number of digits, which has no effect.
        if builtin == B::InterruptCount && !self.config.check_interrupt {
            let _ = instructions.nil_const();
            return true;
        }
        let shift = if builtin == B::IntBitwiseShiftLeft {
            Shift::Left
        } else if builtin == B::IntBitwiseShiftRight {
            Shift::Right
        } else {
            return false;
        };
        let [x, n] = arguments else {
            panic!("wrong number of arguments of {builtin:?}")
        };
        let _ = instructions.expression(self, scope, &x.value);
        if let TypedExpr::Int { int_value, .. } = &n.value {
            let _ = instructions.with_int(int).int_shift_by(shift, int_value);
        } else {
            let value = self.wasm_local(int.val_type());
            let amount = self.wasm_local(int.val_type());
            let _ = instructions
                .local_set(value)
                .expression(self, scope, &n.value)
                .local_set(amount)
                .with_int(int)
                .int_shift(shift, value, amount);
        }
        true
    }

    /// A builtin that `builtin_inline` emits, as a function to call it as a
    /// value.
    pub(super) fn code_builtin_inline(
        &mut self,
        builtin: CompilerBuiltin,
        int: MachineInt,
    ) -> FunctionId {
        let (params, result) = builtin.type_();
        let params: Vec<_> = params
            .iter()
            .map(|type_| self.builtin_val_type(type_, ProgramInt::Machine(int)))
            .collect();
        let params = self.wasm_locals(&params);
        let result = self.builtin_val_type(&result, ProgramInt::Machine(int));
        let mut function = Function::new(self, builtin.name(), &params, &[result]);
        let mut instructions = function.extend_instructions(self);
        let mut instructions = instructions.with_int(int);
        for (index, param) in params.into_iter().enumerate() {
            let _ = instructions
                .local_get(param)
                .builtin_argument(builtin, index);
        }
        assert!(instructions.builtin_inline(builtin));
        function.finish(self)
    }

    /// `(Int) -> Big`, for the `Int` of any size, see `builtin_with_locals`.
    pub(super) fn code_integer_big(&mut self) -> FunctionId {
        let big = self.type_id(&big_type());
        let result = self.val_type(&big_type());
        let value = self.wasm_local(EQ);
        let mut function = Function::new(self, "integer_big", &[value], &[result]);
        let _ = function
            .extend_instructions(self)
            .local_get(value)
            .ref_cast_non_null(HeapType::Concrete(big));
        function.finish(self)
    }

    /// Shifts by any amount, see `Instructions::int_shift`.
    pub(super) fn code_int_shift(&mut self, shift: Shift, int: MachineInt) -> FunctionId {
        let int_vt = int.val_type();
        // params
        let x = self.wasm_local(int_vt); // Int
        let n = self.wasm_local(int_vt); // Int
        let name = match shift {
            Shift::Left => "_int_bitwise_shift_left",
            Shift::Right => "_int_bitwise_shift_right",
        };
        let mut function = Function::new(self, name, &[x, n], &[int_vt]);
        let _ = function
            .extend_instructions(self)
            .with_int(int)
            .int_shift(shift, x, n);
        function.finish(self)
    }

    pub(super) fn code_float_round(&mut self, int: MachineInt) -> FunctionId {
        let int_vt = int.val_type();
        let x = self.wasm_local(self.base.float.val_type());
        let mut function = Function::new(self, "_float_round", &[x], &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        self.push_float_rounded(&mut instructions, x);
        let _ = instructions.with_int(int).float_to_int_sat();
        function.finish(self)
    }

    /// `[] -> [Float]`: `x` without its fraction, as `builtin`, which is
    /// `float.truncate` or `float.round`, does.
    pub(super) fn push_float_to_whole(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        builtin: CompilerBuiltin,
        x: LocalId,
    ) {
        if builtin == CompilerBuiltin::FloatRound {
            self.push_float_rounded(instructions, x);
        } else {
            let _ = instructions.local_get(x).float_trunc();
        }
    }

    /// `[] -> [Float]`: `x` rounded half away from zero. `floor(x + 0.5)`
    /// would be wrong for `0.49999999999999994` (the sum rounds up to 1.0)
    /// and `nearest` rounds half to even, so the fraction is compared
    /// instead.
    pub(super) fn push_float_rounded(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        x: LocalId,
    ) {
        let float_vt = self.base.float.val_type();
        let abs = self.wasm_local(float_vt);
        let t = self.wasm_local(float_vt);
        #[rustfmt::skip]
        let _ = instructions
            // t = trunc(|x|)
            .local_get(x)
            .float_abs()
            .local_tee(abs)
            .float_trunc()
            .local_tee(t)
            // |x| - t >= 0.5 ? t + 1 : t
            .local_get(abs)
            .local_get(t)
            .float_sub()
            .float_const("0.5")
            .float_ge()
            .if_else(
                float_vt,
                |then_s| {
                    let _ = then_s.float_const("1.0");
                },
                |else_s| {
                    let _ = else_s.float_const("0.0");
                },
            )
            .float_add()
            // restore the sign
            .local_get(x)
            .float_copysign();
    }
}
