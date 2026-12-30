// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The numbers: the wasm type of `Int` and of `Float`, which the
//! configuration chooses, and the instructions that work on both choices.

use super::*;

/// An `Int` that is a wasm number.
#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub(super) enum MachineInt {
    I32,
    I64,
}

/// The `Int` of the program.
#[derive(Debug, PartialEq, Eq, Hash, Clone, Copy)]
pub(super) enum ProgramInt {
    Machine(MachineInt),
    /// Of any size, see `integers`.
    Big,
}

impl From<WasmInt> for ProgramInt {
    fn from(int: WasmInt) -> Self {
        match int {
            WasmInt::I32 => ProgramInt::Machine(MachineInt::I32),
            WasmInt::I64 => ProgramInt::Machine(MachineInt::I64),
            WasmInt::Big => ProgramInt::Big,
        }
    }
}

/// The number of bits of the largest literal of an `Int` of any size: its
/// digits are the operands of one `array.new_fixed`, which takes 10000 in the
/// engines.
const BIG_LITERAL_BITS: u64 = 10_000 * 32;

impl ProgramInt {
    pub(super) fn val_type(self) -> ValType {
        match self {
            ProgramInt::Machine(int) => int.val_type(),
            ProgramInt::Big => EQ,
        }
    }

    pub(super) fn name(self) -> &'static str {
        match self {
            ProgramInt::Machine(int) => int.name(),
            ProgramInt::Big => "big",
        }
    }

    /// Whether `value` can be a literal of an `Int`.
    pub(super) fn fits(self, value: &BigInt) -> bool {
        match self {
            ProgramInt::Machine(int) => int.fits(value),
            ProgramInt::Big => value.bits() <= BIG_LITERAL_BITS,
        }
    }
}

impl MachineInt {
    pub(super) fn bits(self) -> i32 {
        match self {
            MachineInt::I32 => 32,
            MachineInt::I64 => 64,
        }
    }

    pub(super) fn number(self) -> WasmNumber {
        match self {
            MachineInt::I32 => WasmNumber::I32,
            MachineInt::I64 => WasmNumber::I64,
        }
    }

    pub(super) fn val_type(self) -> ValType {
        self.number().val_type()
    }

    /// The name of the external type with the same values.
    pub(super) fn name(self) -> &'static str {
        self.number().into()
    }

    /// Whether `value` is an `Int`.
    pub(super) fn fits(self, value: &BigInt) -> bool {
        match self {
            MachineInt::I32 => i32::try_from(value).is_ok(),
            MachineInt::I64 => i64::try_from(value).is_ok(),
        }
    }

    pub(super) fn int_const(self, value: &BigInt) -> ConstExpr {
        match self {
            MachineInt::I32 => ConstExpr::Value(Value::I32(int_to_i32(value))),
            MachineInt::I64 => ConstExpr::Value(Value::I64(int_to_i64(value))),
        }
    }
}

fn int_to_i32(value: &BigInt) -> i32 {
    value.try_into().expect("int literal to fit in i32")
}

fn int_to_i64(value: &BigInt) -> i64 {
    value.try_into().expect("int literal to fit in i64")
}

macro_rules! int_op {
    ($name:ident, $i32:ident, $i64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.base.int {
                MachineInt::I32 => BinaryOp::$i32,
                MachineInt::I64 => BinaryOp::$i64,
            };
            let _ = self.seq.as_mut().binop(op);
            self
        }
    };
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn int_const(&mut self, value: &BigInt) -> &mut Self {
        let _ = match self.base.int {
            MachineInt::I32 => self.seq.as_mut().i32_const(int_to_i32(value)).id(),
            MachineInt::I64 => self.seq.as_mut().i64_const(int_to_i64(value)).id(),
        };
        self
    }

    /// Gleam division: `x / 0` is 0 and `MIN / -1` wraps to `MIN` instead of
    /// trapping like `div_s`.
    pub(super) fn int_div(&mut self, dividend: LocalId, divisor: LocalId) -> &mut Self {
        let int_vt = self.base.int.val_type();
        #[rustfmt::skip]
        let _ = self
            .local_set(divisor)
            .local_set(dividend)
            .local_get(divisor)
            .int_eqz()
            .if_else(
                int_vt,
                |then_s| {
                    let _ = then_s.int_const(&0.into());
                },
                |else_s| {
                    let _ = else_s
                        .local_get(divisor)
                        .int_const(&(-1).into())
                        .int_eq()
                        .if_else(
                            int_vt,
                            |then_s| {
                                let _ = then_s
                                    .int_const(&0.into())
                                    .local_get(dividend)
                                    .int_sub();
                            },
                            |else_s| {
                                let _ = else_s
                                    .local_get(dividend)
                                    .local_get(divisor)
                                    .int_div_s();
                            },
                        );
                },
            );
        self
    }

    /// Gleam remainder: `x % 0` is 0 instead of trapping like `rem_s`.
    pub(super) fn int_rem(&mut self, dividend: LocalId, divisor: LocalId) -> &mut Self {
        let int_vt = self.base.int.val_type();
        #[rustfmt::skip]
        let _ = self
            .local_set(divisor)
            .local_set(dividend)
            .local_get(divisor)
            .int_eqz()
            .if_else(
                int_vt,
                |then_s| {
                    let _ = then_s.int_const(&0.into());
                },
                |else_s| {
                    let _ = else_s
                        .local_get(dividend)
                        .local_get(divisor)
                        .int_rem_s();
                },
            );
        self
    }

    pub(super) fn int_eqz(&mut self) -> &mut Self {
        let op = match self.base.int {
            MachineInt::I32 => UnaryOp::I32Eqz,
            MachineInt::I64 => UnaryOp::I64Eqz,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    pub(super) fn i32_to_int(&mut self) -> &mut Self {
        if let MachineInt::I64 = self.base.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I64ExtendSI32);
        }
        self
    }

    pub(super) fn int_to_i32(&mut self) -> &mut Self {
        if let MachineInt::I64 = self.base.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I32WrapI64);
        }
        self
    }

    pub(super) fn i64_to_int(&mut self) -> &mut Self {
        if let MachineInt::I32 = self.base.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I32WrapI64);
        }
        self
    }

    pub(super) fn int_to_i64(&mut self) -> &mut Self {
        if let MachineInt::I32 = self.base.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I64ExtendSI32);
        }
        self
    }

    pub(super) fn f32_to_float(&mut self) -> &mut Self {
        if let WasmFloat::F64 = self.base.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F64PromoteF32);
        }
        self
    }

    pub(super) fn float_to_f32(&mut self) -> &mut Self {
        if let WasmFloat::F64 = self.base.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F32DemoteF64);
        }
        self
    }

    pub(super) fn f64_to_float(&mut self) -> &mut Self {
        if let WasmFloat::F32 = self.base.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F32DemoteF64);
        }
        self
    }

    pub(super) fn float_to_f64(&mut self) -> &mut Self {
        if let WasmFloat::F32 = self.base.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F64PromoteF32);
        }
        self
    }

    pub(super) fn int_to_float(&mut self) -> &mut Self {
        let op = match (self.base.int, self.base.float) {
            (MachineInt::I32, WasmFloat::F32) => UnaryOp::F32ConvertSI32,
            (MachineInt::I32, WasmFloat::F64) => UnaryOp::F64ConvertSI32,
            (MachineInt::I64, WasmFloat::F32) => UnaryOp::F32ConvertSI64,
            (MachineInt::I64, WasmFloat::F64) => UnaryOp::F64ConvertSI64,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// Saturating conversion: NaN gives 0 and out of range values give the
    /// minimum or maximum `Int`.
    pub(super) fn float_to_int_sat(&mut self) -> &mut Self {
        let op = match (self.base.float, self.base.int) {
            (WasmFloat::F32, MachineInt::I32) => UnaryOp::I32TruncSSatF32,
            (WasmFloat::F64, MachineInt::I32) => UnaryOp::I32TruncSSatF64,
            (WasmFloat::F32, MachineInt::I64) => UnaryOp::I64TruncSSatF32,
            (WasmFloat::F64, MachineInt::I64) => UnaryOp::I64TruncSSatF64,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// `[] -> [i32]`: the two halves of the i64 `value` xored.
    pub(super) fn fold_i64(&mut self, value: LocalId) -> &mut Self {
        let _ = self
            .seq
            .as_mut()
            .local_get(value)
            .local_get(value)
            .i64_const(32)
            .binop(BinaryOp::I64ShrU)
            .binop(BinaryOp::I64Xor)
            .unop(UnaryOp::I32WrapI64);
        self
    }

    /// `[f32] -> [i32]`: the bits.
    pub(super) fn f32_reinterpret(&mut self) -> &mut Self {
        let _ = self.seq.as_mut().unop(UnaryOp::I32ReinterpretF32);
        self
    }

    /// `[f64] -> [i64]`: the bits.
    pub(super) fn f64_reinterpret(&mut self) -> &mut Self {
        let _ = self.seq.as_mut().unop(UnaryOp::I64ReinterpretF64);
        self
    }

    /// `[Float] -> [i32 or i64]`: the bits of a `Float`.
    pub(super) fn float_reinterpret(&mut self) -> &mut Self {
        let op = match self.base.float {
            WasmFloat::F32 => UnaryOp::I32ReinterpretF32,
            WasmFloat::F64 => UnaryOp::I64ReinterpretF64,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// The number of bits set in an `Int`, in its width.
    pub(super) fn int_popcnt(&mut self) -> &mut Self {
        let op = match self.base.int {
            MachineInt::I32 => UnaryOp::I32Popcnt,
            MachineInt::I64 => UnaryOp::I64Popcnt,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// The number of zeros before the first bit set of an `Int`, in its width.
    pub(super) fn int_clz(&mut self) -> &mut Self {
        let op = match self.base.int {
            MachineInt::I32 => UnaryOp::I32Clz,
            MachineInt::I64 => UnaryOp::I64Clz,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// The number of bits of `Int`.
    pub(super) fn int_bits(&self) -> i32 {
        self.base.int.bits()
    }

    int_op!(int_add, I32Add, I64Add);
    int_op!(int_sub, I32Sub, I64Sub);
    int_op!(int_mul, I32Mul, I64Mul);
    int_op!(int_div_s, I32DivS, I64DivS);
    int_op!(int_rem_s, I32RemS, I64RemS);
    int_op!(int_eq, I32Eq, I64Eq);
    int_op!(int_ne, I32Ne, I64Ne);
    int_op!(int_lt, I32LtS, I64LtS);
    int_op!(int_le, I32LeS, I64LeS);
    int_op!(int_gt, I32GtS, I64GtS);
    int_op!(int_ge, I32GeS, I64GeS);
    int_op!(int_ge_u, I32GeU, I64GeU);
    int_op!(int_and, I32And, I64And);
    int_op!(int_or, I32Or, I64Or);
    int_op!(int_xor, I32Xor, I64Xor);
    int_op!(int_shl, I32Shl, I64Shl);
    int_op!(int_shr_s, I32ShrS, I64ShrS);
    int_op!(int_shr_u, I32ShrU, I64ShrU);
    int_op!(int_div_u, I32DivU, I64DivU);
    int_op!(int_lt_u, I32LtU, I64LtU);
}

impl WasmFloat {
    pub(super) fn number(self) -> WasmNumber {
        match self {
            WasmFloat::F32 => WasmNumber::F32,
            WasmFloat::F64 => WasmNumber::F64,
        }
    }

    pub(super) fn val_type(self) -> ValType {
        self.number().val_type()
    }

    /// The name of the external type with the same values.
    pub(super) fn name(self) -> &'static str {
        self.number().into()
    }

    /// The value of the float literal `value` in this type, if it is finite, as
    /// an `f64`, which is exact for `F32`.
    pub(super) fn literal(self, value: &str) -> Option<f64> {
        let value = value.replace("_", "");
        let value = match self {
            WasmFloat::F32 => f64::from(value.parse::<f32>().ok()?),
            WasmFloat::F64 => value.parse().ok()?,
        };
        value.is_finite().then_some(value)
    }

    /// The one of a literal of a program, see `validate_numeric_literals`.
    pub(super) fn literal_value(self, value: &str) -> f64 {
        self.literal(value).expect("float literal to fit in Float")
    }

    pub(super) fn float_const(self, value: &str) -> ConstExpr {
        let value = self.literal_value(value);
        match self {
            WasmFloat::F32 => ConstExpr::Value(Value::F32(value as f32)),
            WasmFloat::F64 => ConstExpr::Value(Value::F64(value)),
        }
    }
}

macro_rules! float_op {
    ($name:ident, $f32:ident, $f64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.base.float {
                WasmFloat::F32 => BinaryOp::$f32,
                WasmFloat::F64 => BinaryOp::$f64,
            };
            let _ = self.seq.as_mut().binop(op);
            self
        }
    };
}

macro_rules! float_unop {
    ($name:ident, $f32:ident, $f64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.base.float {
                WasmFloat::F32 => UnaryOp::$f32,
                WasmFloat::F64 => UnaryOp::$f64,
            };
            let _ = self.seq.as_mut().unop(op);
            self
        }
    };
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn float_const(&mut self, value: &str) -> &mut Self {
        let value = self.base.float.literal_value(value);
        let _ = match self.base.float {
            WasmFloat::F32 => self.seq.as_mut().f32_const(value as f32).id(),
            WasmFloat::F64 => self.seq.as_mut().f64_const(value).id(),
        };
        self
    }

    pub(super) fn float_div(&mut self, dividend: LocalId, divisor: LocalId) -> &mut Self {
        let float_vt = self.base.float.val_type();
        self.local_set(divisor)
            .local_set(dividend)
            .local_get(divisor)
            .float_const("0.0")
            .float_ne()
            .if_else(
                float_vt,
                |then_s| {
                    let _ = then_s
                        .local_get(dividend)
                        .local_get(divisor)
                        .float_div_raw();
                },
                |else_s| {
                    let _ = else_s.float_const("0.0");
                },
            )
    }

    float_op!(float_add, F32Add, F64Add);
    float_op!(float_sub, F32Sub, F64Sub);
    float_op!(float_mul, F32Mul, F64Mul);
    float_op!(float_div_raw, F32Div, F64Div);
    float_op!(float_ne, F32Ne, F64Ne);
    float_op!(float_lt, F32Lt, F64Lt);
    float_op!(float_le, F32Le, F64Le);
    float_op!(float_gt, F32Gt, F64Gt);
    float_op!(float_ge, F32Ge, F64Ge);
    float_op!(float_copysign, F32Copysign, F64Copysign);

    float_unop!(float_floor, F32Floor, F64Floor);
    float_unop!(float_ceil, F32Ceil, F64Ceil);
    float_unop!(float_trunc, F32Trunc, F64Trunc);
    float_unop!(float_sqrt, F32Sqrt, F64Sqrt);
    float_unop!(float_abs, F32Abs, F64Abs);
}
