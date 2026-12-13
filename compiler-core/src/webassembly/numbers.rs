// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The numbers: the wasm type of `Int` and of `Float`, which the
//! configuration chooses, and the instructions that work on both choices.

use super::*;

#[allow(unused)]
#[derive(Debug, Copy, Clone)]
pub(super) enum IntType {
    I32,
    I64,
}

impl IntType {
    pub(super) fn val_type(&self) -> ValType {
        match self {
            IntType::I32 => ValType::I32,
            IntType::I64 => ValType::I64,
        }
    }

    /// Whether `value` is an `Int`.
    pub(super) fn fits(&self, value: &BigInt) -> bool {
        match self {
            IntType::I32 => i32::try_from(value).is_ok(),
            IntType::I64 => i64::try_from(value).is_ok(),
        }
    }

    fn to_i32(self, value: &BigInt) -> i32 {
        value.try_into().expect("int literal to fit in i32")
    }

    fn to_i64(self, value: &BigInt) -> i64 {
        value.try_into().expect("int literal to fit in i64")
    }

    pub(super) fn int_const(&self, value: &BigInt) -> ConstExpr {
        match self {
            IntType::I32 => ConstExpr::Value(Value::I32(self.to_i32(value))),
            IntType::I64 => ConstExpr::Value(Value::I64(self.to_i64(value))),
        }
    }
}

macro_rules! int_op {
    ($name:ident, $i32:ident, $i64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.repr.int {
                IntType::I32 => BinaryOp::$i32,
                IntType::I64 => BinaryOp::$i64,
            };
            let _ = self.seq.as_mut().binop(op);
            self
        }
    };
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn int_const(&mut self, value: &BigInt) -> &mut Self {
        let int = self.repr.int;
        let _ = match int {
            IntType::I32 => self.seq.as_mut().i32_const(int.to_i32(value)).id(),
            IntType::I64 => self.seq.as_mut().i64_const(int.to_i64(value)).id(),
        };
        self
    }

    /// Gleam division: `x / 0` is 0 and `MIN / -1` wraps to `MIN` instead of
    /// trapping like `div_s`.
    pub(super) fn int_div(&mut self, dividend: LocalId, divisor: LocalId) -> &mut Self {
        let int_vt = self.repr.int.val_type();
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
        let int_vt = self.repr.int.val_type();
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
        let op = match self.repr.int {
            IntType::I32 => UnaryOp::I32Eqz,
            IntType::I64 => UnaryOp::I64Eqz,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    pub(super) fn i32_to_int(&mut self) -> &mut Self {
        if let IntType::I64 = self.repr.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I64ExtendSI32);
        }
        self
    }

    pub(super) fn int_to_i32(&mut self) -> &mut Self {
        if let IntType::I64 = self.repr.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I32WrapI64);
        }
        self
    }

    pub(super) fn i64_to_int(&mut self) -> &mut Self {
        if let IntType::I32 = self.repr.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I32WrapI64);
        }
        self
    }

    pub(super) fn int_to_i64(&mut self) -> &mut Self {
        if let IntType::I32 = self.repr.int {
            let _ = self.seq.as_mut().unop(UnaryOp::I64ExtendSI32);
        }
        self
    }

    pub(super) fn f32_to_float(&mut self) -> &mut Self {
        if let FloatType::F64 = self.repr.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F64PromoteF32);
        }
        self
    }

    pub(super) fn float_to_f32(&mut self) -> &mut Self {
        if let FloatType::F64 = self.repr.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F32DemoteF64);
        }
        self
    }

    pub(super) fn f64_to_float(&mut self) -> &mut Self {
        if let FloatType::F32 = self.repr.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F32DemoteF64);
        }
        self
    }

    pub(super) fn float_to_f64(&mut self) -> &mut Self {
        if let FloatType::F32 = self.repr.float {
            let _ = self.seq.as_mut().unop(UnaryOp::F64PromoteF32);
        }
        self
    }

    pub(super) fn int_to_float(&mut self) -> &mut Self {
        let op = match (self.repr.int, self.repr.float) {
            (IntType::I32, FloatType::F32) => UnaryOp::F32ConvertSI32,
            (IntType::I32, FloatType::F64) => UnaryOp::F64ConvertSI32,
            (IntType::I64, FloatType::F32) => UnaryOp::F32ConvertSI64,
            (IntType::I64, FloatType::F64) => UnaryOp::F64ConvertSI64,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// Saturating conversion: NaN gives 0 and out of range values give the
    /// minimum or maximum `Int`.
    pub(super) fn float_to_int_sat(&mut self) -> &mut Self {
        let op = match (self.repr.float, self.repr.int) {
            (FloatType::F32, IntType::I32) => UnaryOp::I32TruncSSatF32,
            (FloatType::F64, IntType::I32) => UnaryOp::I32TruncSSatF64,
            (FloatType::F32, IntType::I64) => UnaryOp::I64TruncSSatF32,
            (FloatType::F64, IntType::I64) => UnaryOp::I64TruncSSatF64,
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
        let op = match self.repr.float {
            FloatType::F32 => UnaryOp::I32ReinterpretF32,
            FloatType::F64 => UnaryOp::I64ReinterpretF64,
        };
        let _ = self.seq.as_mut().unop(op);
        self
    }

    /// The number of bits of `Int`.
    pub(super) fn int_bits(&self) -> i32 {
        match self.repr.int {
            IntType::I32 => 32,
            IntType::I64 => 64,
        }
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
}

#[allow(unused)]
#[derive(Debug, Copy, Clone)]
pub(super) enum FloatType {
    F32,
    F64,
}

impl FloatType {
    pub(super) fn val_type(&self) -> ValType {
        match self {
            FloatType::F32 => ValType::F32,
            FloatType::F64 => ValType::F64,
        }
    }

    /// Whether the float literal `value` is a finite `Float`.
    pub(super) fn fits(&self, value: &str) -> bool {
        let value = value.replace("_", "");
        match self {
            FloatType::F32 => value.parse::<f32>().is_ok_and(f32::is_finite),
            FloatType::F64 => value.parse::<f64>().is_ok_and(f64::is_finite),
        }
    }

    /// The value of the float literal `value` in this type, as an `f64`,
    /// which is exact for `F32`.
    pub(super) fn literal_value(self, value: &str) -> f64 {
        let value = value.replace("_", "");
        match self {
            FloatType::F32 => f64::from(value.parse::<f32>().expect("float literal to fit in f32")),
            FloatType::F64 => value.parse().expect("float literal to fit in f64"),
        }
    }

    pub(super) fn float_const(&self, value: &str) -> ConstExpr {
        let value = self.literal_value(value);
        match self {
            FloatType::F32 => ConstExpr::Value(Value::F32(value as f32)),
            FloatType::F64 => ConstExpr::Value(Value::F64(value)),
        }
    }
}

macro_rules! float_op {
    ($name:ident, $f32:ident, $f64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.repr.float {
                FloatType::F32 => BinaryOp::$f32,
                FloatType::F64 => BinaryOp::$f64,
            };
            let _ = self.seq.as_mut().binop(op);
            self
        }
    };
}

macro_rules! float_unop {
    ($name:ident, $f32:ident, $f64:ident) => {
        pub(super) fn $name(&mut self) -> &mut Self {
            let op = match self.repr.float {
                FloatType::F32 => UnaryOp::$f32,
                FloatType::F64 => UnaryOp::$f64,
            };
            let _ = self.seq.as_mut().unop(op);
            self
        }
    };
}

impl<'a, 'b> Instructions<'a, 'b> {
    pub(super) fn float_const(&mut self, value: &str) -> &mut Self {
        let value = self.repr.float.literal_value(value);
        let _ = match self.repr.float {
            FloatType::F32 => self.seq.as_mut().f32_const(value as f32).id(),
            FloatType::F64 => self.seq.as_mut().f64_const(value).id(),
        };
        self
    }

    pub(super) fn float_div(&mut self, dividend: LocalId, divisor: LocalId) -> &mut Self {
        match self.repr.float {
            FloatType::F32 => {
                #[rustfmt::skip]
                let _ = self
                    .local_set(divisor)
                    .local_set(dividend)
                    .local_get(divisor)
                    .f32_const(0.0)
                    .float_ne()
                    .if_else(
                        ValType::F32,
                        |then_s| {
                            let _ = then_s
                                .local_get(dividend)
                                .local_get(divisor)
                                .f32_div();
                        },
                        |else_s| {
                            let _ = else_s.f32_const(0.0);
                        },
                    );
            }
            FloatType::F64 => {
                #[rustfmt::skip]
                let _ = self
                    .local_set(divisor)
                    .local_set(dividend)
                    .local_get(divisor)
                    .f64_const(0.0)
                    .float_ne()
                    .if_else(
                        ValType::F64,
                        |then_s| {
                            let _ = then_s
                                .local_get(dividend)
                                .local_get(divisor)
                                .f64_div();
                        },
                        |else_s| {
                            let _ = else_s.f64_const(0.0);
                        },
                    );
            }
        }
        self
    }

    float_op!(float_add, F32Add, F64Add);
    float_op!(float_sub, F32Sub, F64Sub);
    float_op!(float_mul, F32Mul, F64Mul);
    float_op!(float_div_raw, F32Div, F64Div);
    float_op!(float_eq, F32Eq, F64Eq);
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
