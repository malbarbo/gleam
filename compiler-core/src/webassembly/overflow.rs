// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `int_overflow = "fail"`: an `Int` operation of the program whose result
//! does not fit in the `Int` is a failure at the operation, like a `panic`.
//! Each operation calls a function that checks its result, and that is
//! given the location of the operation for the failure. `float.truncate`
//! and `float.round` fail at their declaration, as they also are values.
//! The modules of the runtime keep the modular operations, as their hashes
//! wrap.

use super::*;

/// An `Int` operation that can overflow.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum IntOperation {
    Add,
    Sub,
    Mul,
    /// The smallest `Int` divided by -1, as `x / 0` is 0. The modular division
    /// stores its operands in the two locals.
    Div {
        dividend: LocalId,
        divisor: LocalId,
    },
}

impl IntOperation {
    /// The name of the function that checks the operation.
    fn checked_name(self) -> &'static str {
        match self {
            IntOperation::Add => "_int_add_checked",
            IntOperation::Sub => "_int_sub_checked",
            IntOperation::Mul => "_int_mul_checked",
            IntOperation::Div { .. } => "_int_div_checked",
        }
    }
}

impl Generator<'_> {
    /// Returns `true` if the `Int` operations of the module that is being
    /// compiled fail when they overflow, `false` otherwise.
    pub(super) fn checks_int_overflow(&self) -> bool {
        self.config.int_overflow == WasmIntOverflow::Fail && !self.in_runtime()
    }

    /// `[Int Int] -> [Int]`: `operation` of the two `Int`s. When the module
    /// checks, it fails at `start` when the result does not fit, and otherwise
    /// the result wraps.
    pub(super) fn int_operation(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        operation: IntOperation,
        start: u32,
    ) {
        let int = match self.context_int() {
            ProgramInt::Machine(int) => int,
            ProgramInt::Big => {
                let operation = match operation {
                    IntOperation::Add => IntegerOperation::Add,
                    IntOperation::Sub => IntegerOperation::Subtract,
                    IntOperation::Mul => IntegerOperation::Multiply,
                    IntOperation::Div { .. } => IntegerOperation::Divide,
                };
                return self.integer_operation(instructions, operation, start);
            }
        };
        if self.checks_int_overflow() {
            self.push_failure_location(instructions, start);
            let name = operation.checked_name().into();
            let function = self.function_once(&name, |s| s.code_checked_int(operation, int));
            let _ = instructions.call(function);
            return;
        }
        let instructions = &mut instructions.with_int(int);
        let _ = match operation {
            IntOperation::Add => instructions.int_add(),
            IntOperation::Sub => instructions.int_sub(),
            IntOperation::Mul => instructions.int_mul(),
            IntOperation::Div { dividend, divisor } => instructions.int_div(dividend, divisor),
        };
    }

    /// The function of `builtin`, which is `float.truncate` or
    /// `float.round`, that `function` of `module` declares. It fails at the
    /// declaration when the result does not fit in the `Int`. NaN is 0, as
    /// in the conversion without the check.
    pub(super) fn function_checked_float_to_int(
        &mut self,
        builtin: CompilerBuiltin,
        function: &TypedFunction,
        module: &EcoString,
        int: MachineInt,
    ) -> FunctionId {
        let name = ecow::eco_format!("{}_checked@{module}", builtin.name());
        self.function_once(&name, |s| {
            s.code_checked_float_to_int(&name, builtin, function, module, int)
        })
    }

    fn code_checked_float_to_int(
        &mut self,
        name: &str,
        builtin: CompilerBuiltin,
        function: &TypedFunction,
        module: &EcoString,
        int: MachineInt,
    ) -> FunctionId {
        let int_vt = int.val_type();
        let float_vt = self.base.float.val_type();
        let x = self.wasm_local(float_vt);
        let result = self.wasm_local(float_vt);
        let mut code = Function::new(self, name, &[x], &[int_vt]);
        let mut instructions = code.extend_instructions(self);
        if builtin == CompilerBuiltin::FloatRound {
            self.push_float_rounded(&mut instructions, x);
        } else {
            let _ = instructions.local_get(x).float_trunc();
        }
        // The limits are powers of 2, which a float has exactly.
        let limit = BigInt::from(1) << (int.bits() - 1);
        let _ = instructions
            .local_tee(result)
            .float_const(&format!("{limit}.0"))
            .float_ge()
            .local_get(result)
            .float_const(&format!("-{limit}.0"))
            .float_lt()
            .i32_or()
            .if_(|then_| {
                self.int_overflow_failure_at(then_, function, module);
            });
        let _ = instructions
            .local_get(result)
            .with_int(int)
            .float_to_int_sat();
        code.finish(self)
    }

    /// `checked_name(a, b, location..)`, with the values of `push_failure_location`.
    fn code_checked_int(&mut self, operation: IntOperation, int: MachineInt) -> FunctionId {
        let int_vt = int.val_type();
        let a = self.wasm_local(int_vt);
        let b = self.wasm_local(int_vt);
        let location = self.failure_location_locals();
        let result = self.wasm_local(int_vt);
        let mut params = vec![a, b];
        params.extend(&location);
        let name = operation.checked_name();
        let mut function = Function::new(self, name, &params, &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        let mut instructions = instructions.with_int(int);
        let min = -(BigInt::from(1) << (int.bits() - 1));
        let fail = |generator: &mut Generator<'_>, instructions: &mut Instructions<'_, '_>| {
            let _ = instructions.if_(|then_| {
                generator.int_overflow_failure(then_, &location);
            });
        };
        match operation {
            IntOperation::Add | IntOperation::Sub => {
                // The sum overflows when the result has not the sign of
                // either operand, `((a ^ r) & (b ^ r)) < 0`, and the
                // difference when the operands have different signs and the
                // result has not the sign of `a`, `((a ^ b) & (a ^ r)) < 0`.
                let (sign, signs) = if operation == IntOperation::Add {
                    let _ = instructions.local_get(a).local_get(b).int_add();
                    ([a, result], [b, result])
                } else {
                    let _ = instructions.local_get(a).local_get(b).int_sub();
                    ([a, b], [a, result])
                };
                let _ = instructions
                    .local_set(result)
                    .local_get(sign[0])
                    .local_get(sign[1])
                    .int_xor()
                    .local_get(signs[0])
                    .local_get(signs[1])
                    .int_xor()
                    .int_and()
                    .int_const(&0.into())
                    .int_lt();
                fail(self, &mut instructions);
            }
            IntOperation::Mul => match int {
                MachineInt::I32 => {
                    let product = self.wasm_local(ValType::I64);
                    let _ = instructions
                        .local_get(a)
                        .builder()
                        .unop(UnaryOp::I64ExtendSI32)
                        .local_get(b)
                        .unop(UnaryOp::I64ExtendSI32)
                        .binop(BinaryOp::I64Mul)
                        .local_tee(product)
                        .unop(UnaryOp::I32WrapI64)
                        .local_tee(result)
                        .unop(UnaryOp::I64ExtendSI32)
                        .local_get(product)
                        .binop(BinaryOp::I64Ne);
                    fail(self, &mut instructions);
                }
                MachineInt::I64 => {
                    let _ = instructions
                        .local_get(a)
                        .local_get(b)
                        .int_mul()
                        .local_set(result)
                        // Two operands in the range of an `i32` give a
                        // product in the range of an `i64`, without the
                        // division below: an operand is in it when adding
                        // `2^31` leaves its high 32 bits at zero.
                        .local_get(a)
                        .int_const(&(BigInt::from(1) << 31))
                        .int_add()
                        .local_get(b)
                        .int_const(&(BigInt::from(1) << 31))
                        .int_add()
                        .int_or()
                        .i64_const(32)
                        .builder()
                        .binop(BinaryOp::I64ShrU)
                        .unop(UnaryOp::I64Eqz);
                    let _ = instructions.if_(|then_| {
                        let _ = then_.local_get(result).return_();
                    });
                    let _ = instructions
                        // `MIN / -1` traps, so `-1 * MIN` is checked first.
                        .local_get(a)
                        .int_const(&(-1).into())
                        .int_eq()
                        .local_get(b)
                        .int_const(&min)
                        .int_eq()
                        .i32_and();
                    fail(self, &mut instructions);
                    // Otherwise the product overflows when dividing it by
                    // `a` does not give `b` back.
                    let _ = instructions.local_get(a).int_eqz().if_(|then_| {
                        let _ = then_.local_get(result).return_();
                    });
                    let _ = instructions
                        .local_get(result)
                        .local_get(a)
                        .int_div_s()
                        .local_get(b)
                        .int_ne();
                    fail(self, &mut instructions);
                }
            },
            IntOperation::Div { .. } => {
                let _ = instructions
                    .local_get(a)
                    .int_const(&min)
                    .int_eq()
                    .local_get(b)
                    .int_const(&(-1).into())
                    .int_eq()
                    .i32_and();
                fail(self, &mut instructions);
                let _ = instructions.local_get(a).local_get(b).int_div(a, b);
                let _ = instructions.local_set(result);
            }
        }
        let _ = instructions.local_get(result);
        function.finish(self)
    }
}
