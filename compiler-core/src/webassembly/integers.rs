// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The `Int` of any size of the program, with `int = "big"`: a `(ref eq)` that
//! is an `i31ref` for a value of 31 bits, and otherwise a `Big` of
//! `runtime/integer.gleam`. A value has only one form.
//!
//! Each operation is a function that computes with two small operands, and calls
//! another one for the others and for a result that is not small. That one
//! computes in 64 bits, and calls the one of the runtime when they do not do.

use super::*;

/// An operation of two `Int`s that gives an `Int`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum IntegerOperation {
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
}

impl IntegerOperation {
    /// The names of the function that the compiler writes and of the one of the
    /// runtime.
    fn names(self) -> (&'static str, &'static str) {
        match self {
            IntegerOperation::Add => ("_integer_add", "integer_add"),
            IntegerOperation::Subtract => ("_integer_subtract", "integer_subtract"),
            IntegerOperation::Multiply => ("_integer_multiply", "integer_multiply"),
            IntegerOperation::Divide => ("_integer_divide", "integer_divide"),
            IntegerOperation::Remainder => ("_integer_remainder", "integer_remainder"),
        }
    }

    /// Whether the operation is given the location of its failure, see
    /// `push_failure_location`.
    fn can_fail(self) -> bool {
        match self {
            IntegerOperation::Add | IntegerOperation::Subtract | IntegerOperation::Multiply => true,
            IntegerOperation::Divide | IntegerOperation::Remainder => false,
        }
    }
}

/// An order of two `Int`s.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum IntegerOrder {
    Less,
    LessOrEqual,
    Greater,
    GreaterOrEqual,
}

impl IntegerOrder {
    /// The order of the operator `operator`, if it is one of `Int`.
    pub(super) fn of(operator: BinOp) -> Option<Self> {
        match operator {
            BinOp::LtInt => Some(IntegerOrder::Less),
            BinOp::LtEqInt => Some(IntegerOrder::LessOrEqual),
            BinOp::GtInt => Some(IntegerOrder::Greater),
            BinOp::GtEqInt => Some(IntegerOrder::GreaterOrEqual),
            BinOp::And
            | BinOp::Or
            | BinOp::Eq
            | BinOp::NotEq
            | BinOp::LtFloat
            | BinOp::LtEqFloat
            | BinOp::GtFloat
            | BinOp::GtEqFloat
            | BinOp::AddInt
            | BinOp::AddFloat
            | BinOp::SubInt
            | BinOp::SubFloat
            | BinOp::MultInt
            | BinOp::MultFloat
            | BinOp::DivInt
            | BinOp::DivFloat
            | BinOp::RemainderInt
            | BinOp::Concatenate => None,
        }
    }

    /// The order of `b` and `a` when `a` and `b` are in this one.
    pub(super) fn mirrored(self) -> Self {
        match self {
            IntegerOrder::Less => IntegerOrder::Greater,
            IntegerOrder::LessOrEqual => IntegerOrder::GreaterOrEqual,
            IntegerOrder::Greater => IntegerOrder::Less,
            IntegerOrder::GreaterOrEqual => IntegerOrder::LessOrEqual,
        }
    }

    /// The instruction of two machine `Int`s.
    pub(super) fn machine_op(self, int: MachineInt) -> BinaryOp {
        match int {
            MachineInt::I32 => self.i32_op(),
            MachineInt::I64 => self.i64_op(),
        }
    }

    fn name(self) -> &'static str {
        match self {
            IntegerOrder::Less => "_integer_lt",
            IntegerOrder::LessOrEqual => "_integer_le",
            IntegerOrder::Greater => "_integer_gt",
            IntegerOrder::GreaterOrEqual => "_integer_ge",
        }
    }

    fn i32_op(self) -> BinaryOp {
        match self {
            IntegerOrder::Less => BinaryOp::I32LtS,
            IntegerOrder::LessOrEqual => BinaryOp::I32LeS,
            IntegerOrder::Greater => BinaryOp::I32GtS,
            IntegerOrder::GreaterOrEqual => BinaryOp::I32GeS,
        }
    }

    fn i64_op(self) -> BinaryOp {
        match self {
            IntegerOrder::Less => BinaryOp::I64LtS,
            IntegerOrder::LessOrEqual => BinaryOp::I64LeS,
            IntegerOrder::Greater => BinaryOp::I64GtS,
            IntegerOrder::GreaterOrEqual => BinaryOp::I64GeS,
        }
    }
}

/// The type of an `Int` that is not small.
pub(super) fn big_type() -> Arc<Type> {
    runtime_named_type(INTEGER_MODULE, "Big", vec![])
}

pub(super) fn checked_integer_type() -> Arc<Type> {
    runtime_named_type(INTEGER_MODULE, "CheckedInteger", vec![])
}

/// `value`, when it fits in 31 bits.
pub(super) fn small_value(value: &BigInt) -> Option<i32> {
    let value = i32::try_from(value).ok()?;
    (-(1 << 30)..1 << 30).contains(&value).then_some(value)
}

/// The struct of a number that fits in 64 bits, and not in 31.
#[derive(Clone, Copy)]
pub(super) struct Medium {
    type_id: TypeId,
    tag: Option<i32>,
    field: u32,
}

const I31: HeapType = HeapType::Abstract(walrus::AbstractHeapType::I31);

impl Instructions<'_, '_> {
    /// `[Int] -> [i32]`: whether it is small.
    pub(super) fn integer_is_small(&mut self) -> &mut Self {
        self.ref_test(false, I31)
    }

    /// `[Int] -> [i32]`: the value of a small one.
    pub(super) fn integer_small(&mut self) -> &mut Self {
        let _ = self
            .ref_cast(false, I31)
            .seq
            .as_mut()
            .instr(walrus::ir::I31GetS {});
        self
    }

    /// `[i32] -> [Int]`: the value has to fit in 31 bits.
    pub(super) fn integer_from_small(&mut self) -> &mut Self {
        let _ = self.seq.as_mut().instr(walrus::ir::RefI31 {});
        self
    }

    /// `[] -> [i32]`: whether the two are small.
    pub(super) fn integers_are_small(&mut self, a: LocalId, b: LocalId) -> &mut Self {
        self.local_get(a)
            .integer_is_small()
            .local_get(b)
            .integer_is_small()
            .i32_and()
    }

    /// `[] -> [Int]`: the `CheckedInteger` that `push` pushes, or `fail`, which
    /// does not return, when it is null, as it is too large.
    pub(super) fn checked_integer(
        &mut self,
        push: impl FnOnce(&mut Instructions<'_, '_>),
        fail: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.block_(EQ, |block| {
            let id = block.id();
            push(block);
            let _ = block.br_on_non_null(id);
            fail(block);
        })
    }

    /// `[] -> [i32]`: `op` of the two, which are small.
    pub(super) fn binop_of_small(&mut self, op: BinaryOp, [a, b]: [LocalId; 2]) -> &mut Self {
        let _ = self
            .local_get(a)
            .integer_small()
            .local_get(b)
            .integer_small()
            .builder()
            .binop(op);
        self
    }

    /// `op` of the values of the two, which it puts in the locals `values`. It goes
    /// to `large` when one does not fit in 64 bits.
    pub(super) fn binop_of_i64(
        &mut self,
        op: BinaryOp,
        medium: Medium,
        [a, b]: [LocalId; 2],
        [x, y]: [LocalId; 2],
        large: InstrSeqId,
    ) -> &mut Self {
        let _ = self
            .integer_to_i64(medium, a, x, large)
            .integer_to_i64(medium, b, y, large)
            .local_get(x)
            .local_get(y)
            .builder()
            .binop(op);
        self
    }

    /// Puts the value of the `Int` `from`, which is not small, in `to`, or goes
    /// to `large` when it does not fit in 64 bits.
    fn medium_to_i64(
        &mut self,
        medium: Medium,
        from: LocalId,
        to: LocalId,
        large: InstrSeqId,
    ) -> &mut Self {
        let heap_type = HeapType::Concrete(medium.type_id);
        self.block_(val_type_ref(medium.type_id), |block| {
            let id = block.id();
            let _ = block
                .local_get(from)
                .br_on_cast(id, heap_type)
                .drop()
                .br(large);
        })
        .struct_get(medium.type_id, medium.field)
        .local_set(to)
    }

    /// `medium_to_i64` of any `Int`.
    pub(super) fn integer_to_i64(
        &mut self,
        medium: Medium,
        from: LocalId,
        to: LocalId,
        large: InstrSeqId,
    ) -> &mut Self {
        self.local_get(from).integer_is_small().if_else(
            None,
            |then_| {
                let _ = then_
                    .local_get(from)
                    .integer_small()
                    .i64_extend_i32_s()
                    .local_set(to);
            },
            |else_| {
                let _ = else_.medium_to_i64(medium, from, to, large);
            },
        )
    }

    /// `[] -> [i64]`: the number of zeros before the first bit that is 1 of the
    /// absolute value of `value`.
    pub(super) fn i64_magnitude_clz(&mut self, value: LocalId) -> &mut Self {
        // `(value ^ sign) - sign`, where `sign` is 0 or -1.
        let sign = |instructions: &mut Self| {
            let _ = instructions.local_get(value).i64_const(63).i64_shr_s();
        };
        let _ = self.local_get(value);
        sign(self);
        let _ = self.i64_xor();
        sign(self);
        self.i64_sub().int_clz()
    }

    /// Returns the `i32` in `value`, if it fits in 31 bits.
    fn return_if_small(&mut self, value: LocalId) -> &mut Self {
        self.local_get(value)
            .local_get(value)
            .i32_const(1)
            .i32_shl()
            .i32_const(1)
            .i32_shr_s()
            .i32_eq()
            .if_(|then_| {
                let _ = then_.local_get(value).integer_from_small().return_();
            })
    }
}

impl Generator<'_> {
    /// Pushes `value`, an `Int` of the code that is being generated.
    pub(super) fn push_int(&mut self, instructions: &mut Instructions<'_, '_>, value: &BigInt) {
        match self.context_int() {
            ProgramInt::Machine(int) => {
                let _ = instructions.with_int(int).int_const(value);
            }
            ProgramInt::Big => match small_value(value) {
                Some(value) => {
                    let _ = instructions.i32_const(value).integer_from_small();
                }
                None => {
                    let global = self.integer_global(value);
                    let _ = instructions.global_get(global);
                }
            },
        }
    }

    /// `[Int, Int] -> [i32]`: whether the second one, `value`, is another
    /// number than the first one, in the code that is being generated.
    pub(super) fn int_not_equal(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        value: &BigInt,
    ) {
        self.push_int(instructions, value);
        let _ = match self.context_int() {
            ProgramInt::Machine(int) => {
                let _ = instructions.with_int(int).int_ne();
                return;
            }
            // Only the same `i31ref` is equal to a small one.
            ProgramInt::Big if small_value(value).is_some() => instructions.ref_eq(),
            ProgramInt::Big => {
                let equal = self.function_integer_equal();
                instructions.call(equal)
            }
        };
        let _ = instructions.bool_not();
    }

    /// The value of a global for the literal `value` of the code that is being
    /// generated.
    pub(super) fn int_const_expr(&mut self, value: &BigInt) -> ConstExpr {
        match self.context_int() {
            ProgramInt::Machine(int) => int.int_const(value),
            ProgramInt::Big => match small_value(value) {
                Some(value) => ConstExpr::Extended(vec![
                    walrus::ConstOp::I32Const(value),
                    walrus::ConstOp::RefI31,
                ]),
                None => ConstExpr::Global(self.integer_global(value)),
            },
        }
    }

    /// The global of the literal `value`, which is not small.
    fn integer_global(&mut self, value: &BigInt) -> GlobalId {
        if let Some(global) = self.integers.get(value) {
            return *global;
        }
        let expr = self.big_const_expr(value);
        let name = format!("integer@{}", self.integers.len());
        let global = self.add_global(&name, EQ, expr, false);
        let _ = self.integers.insert(value.clone(), global);
        global
    }

    /// The `Big` of `value`, with its fields in the order of
    /// `runtime/integer.gleam`.
    fn big_const_expr(&mut self, value: &BigInt) -> ConstExpr {
        use walrus::ConstOp;
        let (constructor, fields) = match i64::try_from(value) {
            Ok(value) => ("Medium", vec![vec![ConstOp::I64Const(value)]]),
            Err(_) => {
                let (sign, digits) = value.to_u32_digits();
                let new = ConstOp::ArrayNewFixed {
                    ty: self.base.digits,
                    len: digits.len() as u32,
                };
                let digits = digits
                    .into_iter()
                    .map(|digit| ConstOp::I32Const(digit as i32));
                let negative = i32::from(sign == num_bigint::Sign::Minus);
                (
                    "Large",
                    vec![
                        vec![ConstOp::I32Const(negative)],
                        digits.chain([new]).collect(),
                    ],
                )
            }
        };
        let (tag, record) = self.big_variant(constructor);
        let ops = tag
            .map(ConstOp::I32Const)
            .into_iter()
            .chain(record.stored(fields).flatten())
            .chain([ConstOp::StructNew(record.type_id)])
            .collect();
        ConstExpr::Extended(ops)
    }

    /// `[Int Int] -> [Int]`: fails at `start` when the result has more bits than
    /// an `Int` can have.
    pub(super) fn integer_operation(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        operation: IntegerOperation,
        start: u32,
    ) {
        if operation.can_fail() {
            self.push_failure_location(instructions, start);
        }
        let (name, _) = operation.names();
        let function = self.function_once(&name.into(), |s| s.code_integer_operation(operation));
        let _ = instructions.call(function);
    }

    /// `name(a, b)`, with the values of `push_failure_location` too when the
    /// operation can fail. It has only the case of two small operands, so it is
    /// short, and an engine can put it in place of its call.
    fn code_integer_operation(&mut self, operation: IntegerOperation) -> FunctionId {
        let other = self.code_integer_operation_other(operation);
        let (name, _) = operation.names();
        let a = self.wasm_local(EQ);
        let b = self.wasm_local(EQ);
        let location = self.integer_operation_location(operation);
        let result = self.wasm_local(ValType::I32);
        let product = self.wasm_local(ValType::I64);
        let mut params = vec![a, b];
        params.extend(&location);
        let mut function = Function::new(self, name, &params, &[EQ]);
        let mut instructions = function.extend_instructions(self);
        let small = |instructions: &mut Instructions<'_, '_>, local| {
            let _ = instructions.local_get(local).integer_small();
        };
        let _ = instructions.integers_are_small(a, b).if_(|then_| {
            match operation {
                IntegerOperation::Add | IntegerOperation::Subtract => {
                    small(then_, a);
                    small(then_, b);
                    let _ = if operation == IntegerOperation::Add {
                        then_.i32_add()
                    } else {
                        then_.i32_sub()
                    };
                    let _ = then_.local_set(result).return_if_small(result);
                }
                IntegerOperation::Multiply => {
                    small(then_, a);
                    let _ = then_.i64_extend_i32_s();
                    small(then_, b);
                    let _ = then_
                        .i64_extend_i32_s()
                        .i64_mul()
                        .local_tee(product)
                        .i32_wrap_i64()
                        .local_tee(result)
                        .i64_extend_i32_s()
                        .local_get(product)
                        .i64_eq();
                    let _ = then_.if_(|then_| {
                        let _ = then_.return_if_small(result);
                    });
                }
                IntegerOperation::Divide | IntegerOperation::Remainder => {
                    // The division by 0 gives 0.
                    small(then_, b);
                    let _ = then_.i32_eqz().if_(|then_| {
                        let _ = then_.i32_const(0).integer_from_small().return_();
                    });
                    small(then_, a);
                    small(then_, b);
                    if operation == IntegerOperation::Divide {
                        // The smallest one by -1 is the only quotient that is
                        // not small.
                        let _ = then_.with_int(MachineInt::I32).int_div_s();
                        let _ = then_.local_set(result).return_if_small(result);
                    } else {
                        let _ = then_.with_int(MachineInt::I32).int_rem_s();
                        let _ = then_.integer_from_small().return_();
                    }
                }
            };
        });
        for param in params {
            let _ = instructions.local_get(param);
        }
        let _ = instructions.return_call(other);
        function.finish(self)
    }

    /// The locals of the values of `push_failure_location` that `operation` is
    /// given.
    fn integer_operation_location(&mut self, operation: IntegerOperation) -> Vec<LocalId> {
        if operation.can_fail() {
            self.failure_location_locals()
        } else {
            vec![]
        }
    }

    /// The part of `code_integer_operation` for the operands and the results
    /// that are not small: in 64 bits, and by the runtime when they do not fit.
    fn code_integer_operation_other(&mut self, operation: IntegerOperation) -> FunctionId {
        let (name, runtime_name) = operation.names();
        let result_type = if operation.can_fail() {
            checked_integer_type()
        } else {
            type_::int()
        };
        let runtime = self.function_integer(runtime_name, 2, result_type);
        let from_machine = self.function_integer_from_machine();
        let medium = self.medium();
        let a = self.wasm_local(EQ);
        let b = self.wasm_local(EQ);
        let location = self.integer_operation_location(operation);
        let x = self.wasm_local(ValType::I64);
        let y = self.wasm_local(ValType::I64);
        let result = self.wasm_local(ValType::I64);
        let mut params = vec![a, b];
        params.extend(&location);
        let name = format!("{name}_other");
        let mut function = Function::new(self, &name, &params, &[EQ]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.block_(None, |block| {
            let large = block.id();
            let _ = block
                .integer_to_i64(medium, a, x, large)
                .integer_to_i64(medium, b, y, large);
            let _ = match operation {
                IntegerOperation::Add => block.int_sum_overflows(false, x, y, result).br_if(large),
                IntegerOperation::Subtract => {
                    block.int_sum_overflows(true, x, y, result).br_if(large)
                }
                // Without their signs, the two have 63 bits at most, and so has
                // the product.
                IntegerOperation::Multiply => block
                    .i64_magnitude_clz(x)
                    .i64_magnitude_clz(y)
                    .i64_add()
                    .i64_const(65)
                    .i64_lt_s()
                    .br_if(large)
                    .local_get(x)
                    .local_get(y)
                    .i64_mul()
                    .local_set(result),
                IntegerOperation::Divide | IntegerOperation::Remainder => {
                    // By 0, and by -1, whose quotient may not fit.
                    let _ = block
                        .local_get(y)
                        .i64_const(1)
                        .i64_add()
                        .i64_const(2)
                        .int_lt_u()
                        .br_if(large)
                        .local_get(x)
                        .local_get(y);
                    let _ = if operation == IntegerOperation::Divide {
                        block.int_div_s()
                    } else {
                        block.int_rem_s()
                    };
                    block.local_set(result)
                }
            };
            let _ = block.local_get(result).return_call(from_machine);
        });
        if operation.can_fail() {
            let _ = instructions.checked_integer(
                |block| {
                    let _ = block.local_get(a).local_get(b).call(runtime);
                },
                |block| self.int_overflow_failure(block, &location),
            );
        } else {
            let _ = instructions.local_get(a).local_get(b).return_call(runtime);
        }
        function.finish(self)
    }

    /// The tag, if it has one, and the struct of the variant `name` of `Big`.
    fn big_variant(&mut self, name: &str) -> (Option<i32>, Record) {
        let type_ = big_type();
        let index = self.constructor_index(&type_, name);
        let (value, record) = self.constructed_value(&type_, index);
        let ConstructedValue::Struct { tag } = value else {
            panic!("a variant of Big without fields")
        };
        (tag, record)
    }

    /// The struct of the numbers of 64 bits, and its field.
    pub(super) fn medium(&mut self) -> Medium {
        let (tag, record) = self.big_variant("Medium");
        Medium {
            type_id: record.type_id,
            tag,
            field: record.field(0).index.expect("a field that is stored"),
        }
    }

    /// The function that says if two `Int`s are in `order`.
    pub(super) fn function_integer_order(&mut self, order: IntegerOrder) -> FunctionId {
        self.function_once(&order.name().into(), |s| {
            let compare = s.function_integer("integer_compare", 2, s.machine_int());
            let medium = s.medium();
            let a = s.wasm_local(EQ);
            let b = s.wasm_local(EQ);
            let x = s.wasm_local(ValType::I64);
            let y = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, order.name(), &[a, b], &[BOOL_VALTYPE]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .integers_are_small(a, b)
                .if_(|then_| {
                    let _ = then_.binop_of_small(order.i32_op(), [a, b]).return_();
                })
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block
                        .binop_of_i64(order.i64_op(), medium, [a, b], [x, y], large)
                        .return_();
                })
                .local_get(a)
                .local_get(b)
                .call(compare)
                .i64_const(0)
                .builder()
                .binop(order.i64_op());
            function.finish(s)
        })
    }

    /// `[Int] -> [Bool]`: whether it is in `order` with the small `value`. The
    /// case of two small ones is in place of the call.
    pub(super) fn integer_order_of_small(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        order: IntegerOrder,
        value: i32,
    ) {
        let function = self.function_integer_order(order);
        let left = self.wasm_local(EQ);
        let _ = instructions.local_tee(left).integer_is_small().if_else(
            BOOL_VALTYPE,
            |then_| {
                let _ = then_
                    .local_get(left)
                    .integer_small()
                    .i32_const(value)
                    .builder()
                    .binop(order.i32_op());
            },
            |else_| {
                let _ = else_
                    .local_get(left)
                    .i32_const(value)
                    .integer_from_small()
                    .call(function);
            },
        );
    }

    /// The function of `==` of two `Int`s.
    pub(super) fn function_integer_equal(&mut self) -> FunctionId {
        self.function_once(&"_integer_equal".into(), |s| {
            let equal = s.function_integer("integer_equal", 2, type_::bool());
            let medium = s.medium();
            let a = s.wasm_local(EQ);
            let b = s.wasm_local(EQ);
            let x = s.wasm_local(ValType::I64);
            let y = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, "_integer_equal", &[a, b], &[BOOL_VALTYPE]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .local_get(a)
                .local_get(b)
                .ref_eq()
                .if_(|then_| {
                    let _ = then_.i32_const(1).return_();
                })
                // A small one is equal only to itself.
                .local_get(a)
                .integer_is_small()
                .local_get(b)
                .integer_is_small()
                .i32_or()
                .if_(|then_| {
                    let _ = then_.i32_const(0).return_();
                })
                .block_(None, |block| {
                    let large = block.id();
                    let _ = block
                        .medium_to_i64(medium, a, x, large)
                        .medium_to_i64(medium, b, y, large)
                        .local_get(x)
                        .local_get(y)
                        .i64_eq()
                        .return_();
                })
                .local_get(a)
                .local_get(b)
                .return_call(equal);
            function.finish(s)
        })
    }

    /// `(Int) -> i32`: the hash of an `Int`.
    pub(super) fn function_integer_hash(&mut self) -> FunctionId {
        self.function_once(&"_integer_hash".into(), |s| {
            let hash = s.function_integer("integer_hash", 1, s.machine_int());
            let mix = s.function_hash_mix();
            let value = s.wasm_local(EQ);
            let mut function = Function::new(s, "_integer_hash", &[value], &[ValType::I32]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .local_get(value)
                .integer_is_small()
                .if_(|then_| {
                    let _ = then_.local_get(value).integer_small().call(mix).return_();
                });
            let _ = instructions.local_get(value).call(hash);
            s.push_hash(&mut instructions, HashMethod::Number(WasmNumber::I64));
            function.finish(s)
        })
    }

    /// The function that writes the text of an `Int`, see `function_repr`.
    pub(super) fn code_integer_repr(&mut self) -> FunctionId {
        let small = self.code_number_repr("_repr_small_int", WasmNumber::I32);
        let to_string = self.function_integer("integer_to_string", 1, type_::string());
        let other = self.code_repr_hook(&type_::int(), to_string);
        let value = self.wasm_local(EQ);
        let ptr = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_repr_int", &[value, ptr], &[ValType::I32]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(value)
            .integer_is_small()
            .if_(|then_| {
                let _ = then_
                    .local_get(value)
                    .integer_small()
                    .local_get(ptr)
                    .return_call(small);
            })
            .local_get(value)
            .local_get(ptr)
            .return_call(other);
        function.finish(self)
    }

    /// `(i64) -> Int`
    pub(super) fn function_integer_from_machine(&mut self) -> FunctionId {
        self.function_once(&"_integer_from_machine".into(), |s| {
            let medium = s.medium();
            let value = s.wasm_local(ValType::I64);
            let mut function = Function::new(s, "_integer_from_machine", &[value], &[EQ]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .local_get(value)
                .local_get(value)
                .i64_const(33)
                .i64_shl()
                .i64_const(33)
                .i64_shr_s()
                .i64_eq()
                .if_(|then_| {
                    let _ = then_
                        .local_get(value)
                        .i32_wrap_i64()
                        .integer_from_small()
                        .return_();
                });
            if let Some(tag) = medium.tag {
                let _ = instructions.i32_const(tag);
            }
            let _ = instructions.local_get(value).struct_new(medium.type_id);
            function.finish(s)
        })
    }

    /// `(Int) -> i64`: the nearest machine `Int`.
    pub(super) fn function_integer_saturated(&mut self) -> FunctionId {
        self.function_integer_to_machine("_integer_saturated", "integer_saturated")
    }

    /// `(Int) -> i64`: the low bits.
    pub(super) fn function_integer_low_bits(&mut self) -> FunctionId {
        self.function_integer_to_machine("_integer_low_bits", "integer_low_bits")
    }

    fn function_integer_to_machine(&mut self, name: &'static str, runtime: &str) -> FunctionId {
        self.function_once(&name.into(), |s| {
            let convert = s.function_integer(runtime, 1, s.machine_int());
            let value = s.wasm_local(EQ);
            let mut function = Function::new(s, name, &[value], &[ValType::I64]);
            let mut instructions = function.extend_instructions(s);
            let _ = instructions
                .local_get(value)
                .integer_is_small()
                .if_(|then_| {
                    let _ = then_
                        .local_get(value)
                        .integer_small()
                        .i64_extend_i32_s()
                        .return_();
                })
                .local_get(value)
                .return_call(convert);
            function.finish(s)
        })
    }

    /// The function `name` of `runtime/integer.gleam`, which takes `arity`
    /// `Int`s of the program.
    pub(super) fn function_integer(
        &mut self,
        name: &str,
        arity: usize,
        return_: Arc<Type>,
    ) -> FunctionId {
        self.function_runtime(INTEGER_MODULE, name, vec![type_::int(); arity], return_)
    }
}
