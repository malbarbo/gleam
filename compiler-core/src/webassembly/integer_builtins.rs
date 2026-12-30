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

use super::*;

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
        let runtime = match name {
            "int_parse" => Some("integer_parse"),
            "int_to_base_string" => Some("integer_to_base_string"),
            _ => None,
        };
        if let Some(runtime) = runtime {
            let module = INTEGER_MODULE.into();
            return Some(self.function_runtime_declared(&module, &runtime.into(), type_));
        }
        use CompilerBuiltin as B;
        let Implementation::Compiler(builtin) = *implementation else {
            return None;
        };
        let declaration = Declaration { function, module };
        #[expect(
            clippy::wildcard_enum_match_arm,
            reason = "only these depend on the width of the Int"
        )]
        let id = match builtin {
            B::IntBitwiseAnd => {
                let ops = [BinaryOp::I32And, BinaryOp::I64And];
                self.function_integer_bitwise(builtin, "integer_and", ops, declaration)
            }
            B::IntBitwiseOr => {
                let ops = [BinaryOp::I32Or, BinaryOp::I64Or];
                self.function_integer_bitwise(builtin, "integer_or", ops, declaration)
            }
            B::IntBitwiseExclusiveOr => {
                let ops = [BinaryOp::I32Xor, BinaryOp::I64Xor];
                self.function_integer_bitwise(builtin, "integer_exclusive_or", ops, declaration)
            }
            B::IntBitwiseShiftLeft => self.function_integer_shift(Shift::Left, declaration),
            B::IntBitwiseShiftRight => self.function_integer_shift(Shift::Right, declaration),
            B::FloatTruncate | B::FloatRound => {
                self.function_float_to_integer(builtin, declaration)
            }
            B::IntToFloat => self.function_integer_to_float(self.base.float),
            // A negative number has no count.
            B::IntPopcount => self.unsupported_with_big(function, type_),
            _ => return None,
        };
        Some(id)
    }

    /// `builtin`, an operation on bits, by the function `runtime` or by the
    /// instructions `ops` of 32 and 64 bits.
    fn function_integer_bitwise(
        &mut self,
        builtin: CompilerBuiltin,
        runtime: &str,
        [i32_op, i64_op]: [BinaryOp; 2],
        declaration: Declaration<'_>,
    ) -> FunctionId {
        let name = integer_builtin_name(builtin, declaration);
        self.function_once(&name, |s| {
            let runtime = s.function_integer(runtime, 2, checked_integer_type());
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
                        .binop_of_small(i32_op, [a, b])
                        .integer_from_small()
                        .return_();
                })
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block
                        .binop_of_i64(i64_op, medium, [a, b], [x, y], large)
                        .return_call(from_machine);
                })
                .checked_integer(
                    |block| {
                        let _ = block.local_get(a).local_get(b).call(runtime);
                    },
                    |block| s.int_overflow_failure_at(block, declaration),
                );
            function.finish(s)
        })
    }

    /// The shift to the side `shift`, or to the other one when the amount is
    /// negative.
    fn function_integer_shift(&mut self, shift: Shift, declaration: Declaration<'_>) -> FunctionId {
        let (builtin, runtime) = match shift {
            Shift::Left => (CompilerBuiltin::IntBitwiseShiftLeft, "integer_shift_left"),
            Shift::Right => (CompilerBuiltin::IntBitwiseShiftRight, "integer_shift_right"),
        };
        let name = integer_builtin_name(builtin, declaration);
        self.function_once(&name, |s| {
            let params = vec![type_::int(), s.machine_int()];
            let runtime =
                s.function_runtime(INTEGER_MODULE, runtime, params, checked_integer_type());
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
                    let _ = match shift {
                        // The bits that leave are only copies of the sign.
                        Shift::Left => block
                            .i64_magnitude_clz(x)
                            .int_ge_u()
                            .br_if(large)
                            .local_get(x)
                            .local_get(n),
                        // More than 63 gives only copies of the sign too.
                        Shift::Right => block
                            .i64_const(0)
                            .i64_lt_s()
                            .br_if(large)
                            .local_get(x)
                            .local_get(n)
                            .i64_const(63)
                            .local_get(n)
                            .i64_const(63)
                            .i64_lt_s()
                            .select(None),
                    };
                    let _ = block.int_shift_raw(shift).return_call(from_machine);
                })
                .checked_integer(
                    |block| {
                        let _ = block.local_get(value).local_get(n).call(runtime);
                    },
                    |block| s.int_overflow_failure_at(block, declaration),
                );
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
        let name = integer_builtin_name(builtin, declaration);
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
            let _ = instructions.checked_integer(
                |block| {
                    let _ = block
                        .local_get(whole)
                        .float_to_f64()
                        .f64_reinterpret()
                        .call(runtime);
                },
                |block| s.int_overflow_failure_at(block, declaration),
            );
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
            self.int_overflow_failure_at(block, declaration);
        });
        result
    }

    /// Records that `function` has no code yet for an `Int` of any size.
    fn unsupported_with_big(
        &mut self,
        function: &TypedFunction,
        required_type: &Arc<Type>,
    ) -> FunctionId {
        self.record_error(|_| Error::UnsupportedFeature {
            location: function.location,
            feature: ecow::eco_format!("{} with int = \"big\"", function_name(function)),
        });
        // The error stops the compilation, so the function never runs.
        let (params, return_) = required_type.fn_types().expect("a function type");
        let params = self.val_types(params);
        let return_ = self.val_type(&return_);
        self.code_never(&params, &[return_])
    }
}

/// The name of the function of `builtin` for an `Int` of any size, which fails at
/// `declaration`.
fn integer_builtin_name(builtin: CompilerBuiltin, declaration: Declaration<'_>) -> EcoString {
    ecow::eco_format!("{}_integer@{}", builtin.name(), declaration.module)
}
