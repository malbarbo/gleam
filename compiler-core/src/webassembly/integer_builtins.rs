// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The builtins of `gleam/int` and `gleam/float` whose result depends on the
//! width of the `Int`, when it has any size: the operations on bits, the
//! shifts, the conversions with `Float` and the text.
//!
//! As in `integers.rs`, the operands and the results of 64 bits are computed
//! here, and the others by `runtime/integer.gleam`. A result of more bits than
//! an `Int` can have fails at the declaration of the builtin, as it also is a
//! value.

use super::{runtime::INTEGER_MODULE, *};

/// The names in `gleam/int` of an operation on bits, here and in the runtime,
/// and its instructions.
struct Bitwise {
    builtin: CompilerBuiltin,
    runtime: &'static str,
    i32_op: BinaryOp,
    i64_op: BinaryOp,
}

const BITWISE: [Bitwise; 3] = [
    Bitwise {
        builtin: CompilerBuiltin::IntBitwiseAnd,
        runtime: "integer_and",
        i32_op: BinaryOp::I32And,
        i64_op: BinaryOp::I64And,
    },
    Bitwise {
        builtin: CompilerBuiltin::IntBitwiseOr,
        runtime: "integer_or",
        i32_op: BinaryOp::I32Or,
        i64_op: BinaryOp::I64Or,
    },
    Bitwise {
        builtin: CompilerBuiltin::IntBitwiseExclusiveOr,
        runtime: "integer_exclusive_or",
        i32_op: BinaryOp::I32Xor,
        i64_op: BinaryOp::I64Xor,
    },
];

/// Where an external function fails: the function of a module that declares it.
#[derive(Clone, Copy)]
pub(super) struct Declaration<'a> {
    pub(super) function: &'a TypedFunction,
    pub(super) module: &'a EcoString,
}

impl Declaration<'_> {
    fn name(self, builtin: CompilerBuiltin) -> EcoString {
        ecow::eco_format!("{}_integer@{}", builtin.name(), self.module)
    }
}

impl Generator<'_> {
    /// The function for an `Int` of any size of the builtin `name`, that
    /// `function` of `module` declares with the type `type_`. None when the
    /// builtin does not depend on the width.
    pub(super) fn function_integer_builtin(
        &mut self,
        name: &str,
        implementation: &Implementation,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
    ) -> Option<FunctionId> {
        if name == "int_to_string" {
            return Some(self.function_inspect(type_));
        }
        let Implementation::Compiler(builtin) = *implementation else {
            return None;
        };
        if !builtin.is_of_int() {
            return None;
        }
        let declaration = Declaration { function, module };
        if let Some(bitwise) = BITWISE.iter().find(|bitwise| bitwise.builtin == builtin) {
            return Some(self.function_integer_bitwise(bitwise, declaration));
        }
        let is = |builtins: [CompilerBuiltin; 2]| builtins.contains(&builtin);
        Some(
            if is([
                CompilerBuiltin::IntBitwiseShiftLeft,
                CompilerBuiltin::IntBitwiseShiftRight,
            ]) {
                self.function_integer_shift(builtin, declaration)
            } else if is([CompilerBuiltin::FloatTruncate, CompilerBuiltin::FloatRound]) {
                self.function_float_to_integer(builtin, declaration)
            } else if builtin == CompilerBuiltin::IntToFloat {
                self.function_integer_to_float(self.base.float)
            } else {
                // `int_popcount`: a negative number has no count.
                self.unsupported_with_big(function, type_)
            },
        )
    }

    fn function_integer_bitwise(
        &mut self,
        bitwise: &Bitwise,
        declaration: Declaration<'_>,
    ) -> FunctionId {
        let name = declaration.name(bitwise.builtin);
        self.function_once(&name, |s| {
            let runtime = s.function_integer(bitwise.runtime, 2, checked_integer_type());
            let from_machine = s.function_integer_from_machine();
            let medium = s.medium();
            let a = s.wasm_local(EQ);
            let b = s.wasm_local(EQ);
            let x = s.wasm_local(ValType::I64);
            let y = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, &name, &[a, b], &[EQ]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .integers_are_small(a, b)
                .if_(|then_| {
                    let _ = then_
                        .local_get(a)
                        .integer_small()
                        .local_get(b)
                        .integer_small()
                        .builder()
                        .binop(bitwise.i32_op);
                    let _ = then_.integer_from_small().return_();
                })
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block
                        .integer_to_i64(medium, a, x, large)
                        .integer_to_i64(medium, b, y, large)
                        .local_get(x)
                        .local_get(y)
                        .builder()
                        .binop(bitwise.i64_op);
                    let _ = block.return_call(from_machine);
                })
                .local_get(a)
                .local_get(b)
                .call(runtime);
            s.checked_or_failure(&mut instructions, declaration);
            function.finish(s)
        })
    }

    /// The shift `builtin`. A negative amount shifts to the other side.
    fn function_integer_shift(
        &mut self,
        builtin: CompilerBuiltin,
        declaration: Declaration<'_>,
    ) -> FunctionId {
        let is_left = builtin == CompilerBuiltin::IntBitwiseShiftLeft;
        let name = declaration.name(builtin);
        self.function_once(&name, |s| {
            let runtime_name = if is_left {
                "integer_shift_left"
            } else {
                "integer_shift_right"
            };
            let params = vec![type_::int(), s.machine_int()];
            let runtime =
                s.function_runtime(INTEGER_MODULE, runtime_name, params, checked_integer_type());
            let from_machine = s.function_integer_from_machine();
            // An amount that does not fit is as good as the nearest one.
            let saturated = s.function_integer_saturated();
            let medium = s.medium();
            let value = s.wasm_local(EQ);
            let amount = s.wasm_local(EQ);
            let x = s.wasm_local(ValType::I64);
            let n = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, &name, &[value, amount], &[EQ]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .local_get(amount)
                .call(saturated)
                .local_set(n)
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block.integer_to_i64(medium, value, x, large).local_get(n);
                    if is_left {
                        // The bits that leave are only copies of the sign.
                        let _ = block.i64_magnitude_clz(x);
                    } else {
                        let _ = block.i64_const(64);
                    }
                    let _ = block.int_ge_u().br_if(large).local_get(x).local_get(n);
                    let _ = if is_left {
                        block.i64_shl()
                    } else {
                        block.i64_shr_s()
                    };
                    let _ = block.return_call(from_machine);
                })
                .local_get(value)
                .local_get(n)
                .call(runtime);
            s.checked_or_failure(&mut instructions, declaration);
            function.finish(s)
        })
    }

    /// `float.truncate` and `float.round`, which are exact. NaN is 0, and an
    /// infinity fails.
    fn function_float_to_integer(
        &mut self,
        builtin: CompilerBuiltin,
        declaration: Declaration<'_>,
    ) -> FunctionId {
        let name = declaration.name(builtin);
        self.function_once(&name, |s| {
            let runtime = s.function_integer_of_bits("integer_from_float", checked_integer_type());
            let float_vt = s.base.float.val_type();
            let x = s.wasm_local(float_vt);
            let whole = s.wasm_local(float_vt);
            let mut function = Function::new(s, &name, &[x], &[EQ]);
            let mut instructions = function.extend_instructions(s);
            s.push_float_to_whole(&mut instructions, builtin, x);
            let _ = instructions.local_set(whole);
            s.return_float_of_64_bits(&mut instructions, whole);
            let _ = instructions
                .local_get(whole)
                .float_to_f64()
                .f64_reinterpret()
                .call(runtime);
            s.checked_or_failure(&mut instructions, declaration);
            function.finish(s)
        })
    }

    /// `(f64) -> Int`: the whole part of a number of the JavaScript host. NaN is
    /// 0, and an infinity is a panic.
    pub(super) fn function_integer_from_f64(&mut self) -> FunctionId {
        self.function_once(&"_integer_from_f64".into(), |s| {
            let runtime = s.function_integer_of_bits("integer_from_host", type_::int());
            let x = s.wasm_local(ValType::F64);
            let whole = s.wasm_local(ValType::F64);
            let mut function = Function::new(s, "_integer_from_f64", &[x], &[EQ]);
            let mut instructions = function.extend_instructions(s);
            let mut instructions = instructions.with_float(WasmFloat::F64);
            let _ = instructions.local_get(x).float_trunc().local_set(whole);
            s.return_float_of_64_bits(&mut instructions, whole);
            let _ = instructions
                .local_get(whole)
                .f64_reinterpret()
                .return_call(runtime);
            function.finish(s)
        })
    }

    /// The function `name` of `runtime/integer.gleam`, which takes the bits of
    /// an `f64`.
    fn function_integer_of_bits(&mut self, name: &str, return_: Arc<Type>) -> FunctionId {
        self.function_runtime(INTEGER_MODULE, name, vec![self.machine_int()], return_)
    }

    /// Returns the `Int` of `whole`, a float without a fraction, if it fits in
    /// 64 bits, or 0 if it is NaN.
    fn return_float_of_64_bits(&mut self, instructions: &mut Instructions<'_, '_>, whole: LocalId) {
        let from_machine = self.function_integer_from_machine();
        let _ = instructions
            .local_get(whole)
            .float_abs()
            .float_const("9223372036854775808.0")
            .float_lt()
            // NaN is not in any order.
            .local_get(whole)
            .local_get(whole)
            .float_ne()
            .i32_or()
            .if_(|then_| {
                let _ = then_
                    .local_get(whole)
                    .float_to_int_sat()
                    .return_call(from_machine);
            });
    }

    /// The nearest `float`, the even one of two, or an infinity past the range.
    pub(super) fn function_integer_to_float(&mut self, float: WasmFloat) -> FunctionId {
        let name = match float {
            WasmFloat::F32 => "_integer_to_f32",
            WasmFloat::F64 => "_integer_to_f64",
        };
        self.function_once(&name.into(), |s| {
            let first_bits = s.function_integer("integer_first_bits", 1, s.machine_int());
            let scale = s.function_integer("integer_scale", 1, s.machine_int());
            let medium = s.medium();
            let value = s.wasm_local(EQ);
            let x = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, name, &[value], &[float.val_type()]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .with_float(float)
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block
                        .integer_to_i64(medium, value, x, large)
                        .local_get(x)
                        .int_to_float()
                        .return_();
                })
                // The conversion rounds, and the product is exact.
                .local_get(value)
                .call(first_bits)
                .int_to_float()
                .local_get(value)
                .call(scale)
                .f64_reinterpret_i64()
                .f64_to_float()
                .float_mul();
            function.finish(s)
        })
    }

    /// A new local with the value of the `Int` `value`, which fails at
    /// `declaration` when it does not fit in 64 bits.
    pub(super) fn checked_i64(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        value: LocalId,
        declaration: Declaration<'_>,
    ) -> LocalId {
        let medium = self.medium();
        let result = self.wasm_local(ValType::I64);
        let _ = instructions.block_(None, |block| {
            let end = block.id();
            let _ = block.block_(None, |block| {
                let large = block.id();
                let _ = block.integer_to_i64(medium, value, result, large).br(end);
            });
            self.int_overflow_failure_at(block, declaration.function, declaration.module);
        });
        result
    }

    /// `[CheckedInteger] -> [Int]`: fails at `declaration` when it is too large.
    fn checked_or_failure(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        declaration: Declaration<'_>,
    ) {
        let checked = self.wasm_local(EQREF);
        let _ = instructions.local_set(checked).block_(EQ, |block| {
            let id = block.id();
            let _ = block.local_get(checked).br_on_non_null(id);
            self.int_overflow_failure_at(block, declaration.function, declaration.module);
        });
    }
}
