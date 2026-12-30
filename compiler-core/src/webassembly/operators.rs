// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The binary operators, the same in an expression and in a guard, except
//! `&&` and `||`: the right operand of the ones of an expression can be in a
//! tail position.

use super::*;

/// An operand of a binary operator.
#[derive(Clone, Copy)]
pub(super) enum Operand<'a> {
    Expression(&'a TypedExpr),
    Guard(&'a TypedClauseGuard),
}

impl Operand<'_> {
    fn location(self) -> SrcSpan {
        match self {
            Operand::Expression(expression) => expression.location(),
            Operand::Guard(guard) => guard.location(),
        }
    }

    /// The name of the local variable that the operand is, if it is one.
    fn local_variable(&self) -> Option<&EcoString> {
        match self {
            Operand::Expression(expression) if expression.is_local_var() => expression.var_name(),
            Operand::Guard(ClauseGuard::Var { name, .. }) => Some(name),
            Operand::Expression(_) | Operand::Guard(_) => None,
        }
    }

    /// The value of the operand, if it is a literal of `Int`.
    fn int_literal(&self) -> Option<&BigInt> {
        match self {
            Operand::Expression(TypedExpr::Int { int_value, .. })
            | Operand::Guard(ClauseGuard::Constant(Constant::Int { int_value, .. })) => {
                Some(int_value)
            }
            Operand::Expression(_) | Operand::Guard(_) => None,
        }
    }

    /// Whether the operand is a literal for which the wasm instruction of the
    /// division `operator` by it gives the Gleam result: not 0, which gives 0
    /// instead of trapping (or an infinity), nor -1 for `/`, as `MIN / -1`
    /// wraps.
    fn is_safe_divisor(self, operator: BinOp) -> bool {
        match self {
            Operand::Expression(TypedExpr::Int { int_value, .. })
            | Operand::Guard(ClauseGuard::Constant(Constant::Int { int_value, .. })) => {
                *int_value != 0.into() && (operator != BinOp::DivInt || *int_value != (-1).into())
            }
            // Also not 0 as an `f32`.
            Operand::Expression(TypedExpr::Float { float_value, .. })
            | Operand::Guard(ClauseGuard::Constant(Constant::Float { float_value, .. })) => {
                float_value.value() as f32 != 0.0
            }
            Operand::Expression(_) | Operand::Guard(_) => false,
        }
    }
}

/// An operator of two `Int`s of any size.
enum IntegerOperator {
    Operation(IntegerOperation),
    Order(IntegerOrder),
}

impl IntegerOperator {
    fn of(operator: BinOp) -> Option<Self> {
        Some(match operator {
            BinOp::AddInt => IntegerOperator::Operation(IntegerOperation::Add),
            BinOp::SubInt => IntegerOperator::Operation(IntegerOperation::Subtract),
            BinOp::MultInt => IntegerOperator::Operation(IntegerOperation::Multiply),
            BinOp::DivInt => IntegerOperator::Operation(IntegerOperation::Divide),
            BinOp::RemainderInt => IntegerOperator::Operation(IntegerOperation::Remainder),
            BinOp::LtInt => IntegerOperator::Order(IntegerOrder::Less),
            BinOp::LtEqInt => IntegerOperator::Order(IntegerOrder::LessOrEqual),
            BinOp::GtInt => IntegerOperator::Order(IntegerOrder::Greater),
            BinOp::GtEqInt => IntegerOperator::Order(IntegerOrder::GreaterOrEqual),
            BinOp::And
            | BinOp::Or
            | BinOp::Eq
            | BinOp::NotEq
            | BinOp::LtFloat
            | BinOp::LtEqFloat
            | BinOp::GtFloat
            | BinOp::GtEqFloat
            | BinOp::AddFloat
            | BinOp::SubFloat
            | BinOp::MultFloat
            | BinOp::DivFloat
            | BinOp::Concatenate => return None,
        })
    }
}

impl Generator<'_> {
    /// Pushes the result of `operator`, at `location`, which is not `&&` nor
    /// `||`.
    pub(super) fn binary_operation(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        operator: BinOp,
        location: SrcSpan,
        [left, right]: [Operand<'_>; 2],
    ) {
        let int = match self.context_int() {
            ProgramInt::Machine(int) => int,
            ProgramInt::Big => {
                if let Some(operator) = IntegerOperator::of(operator) {
                    self.operand(instructions, scope, left);
                    if let IntegerOperator::Order(order) = operator
                        && let Some(value) = right.int_literal().and_then(small_value)
                    {
                        return self.integer_order_of_small(instructions, order, value);
                    }
                    self.operand(instructions, scope, right);
                    return self.integer_operator(instructions, operator, location.start);
                }
                // The operators of the other types do not depend on it.
                self.base.int
            }
        };
        let division = self.division_locals(scope, operator, left, right);
        self.operand(instructions, scope, left);
        self.operand(instructions, scope, right);
        let start = location.start;
        let operation = match (operator, division) {
            (BinOp::AddInt, _) => Some(IntOperation::Add),
            (BinOp::SubInt, _) => Some(IntOperation::Sub),
            (BinOp::MultInt, _) => Some(IntOperation::Mul),
            (BinOp::DivInt, Some((dividend, divisor))) => {
                Some(IntOperation::Div { dividend, divisor })
            }
            _ => None,
        };
        if let Some(operation) = operation {
            return self.int_operation(instructions, operation, start);
        }
        let instructions = &mut instructions.with_int(int);
        let _ = match operator {
            BinOp::And | BinOp::Or => {
                unreachable!("an operator that does not always evaluate its right operand")
            }
            BinOp::AddInt | BinOp::SubInt | BinOp::MultInt => {
                unreachable!("an operation that can overflow")
            }
            // Int
            BinOp::DivInt => instructions.int_div_s(),
            BinOp::RemainderInt => match division {
                Some((dividend, divisor)) => instructions.int_rem(dividend, divisor),
                None => instructions.int_rem_s(),
            },
            BinOp::LtInt => instructions.int_lt(),
            BinOp::LtEqInt => instructions.int_le(),
            BinOp::GtInt => instructions.int_gt(),
            BinOp::GtEqInt => instructions.int_ge(),
            // Float
            BinOp::AddFloat => instructions.float_add(),
            BinOp::SubFloat => instructions.float_sub(),
            BinOp::MultFloat => instructions.float_mul(),
            BinOp::DivFloat => match division {
                Some((dividend, divisor)) => instructions.float_div(dividend, divisor),
                None => instructions.float_div_raw(),
            },
            BinOp::LtFloat => instructions.float_lt(),
            BinOp::LtEqFloat => instructions.float_le(),
            BinOp::GtFloat => instructions.float_gt(),
            BinOp::GtEqFloat => instructions.float_ge(),
            BinOp::Concatenate => {
                let concat = self.function_string_concat();
                instructions.call(concat)
            }
            BinOp::Eq => {
                let eq = self.eq_method(&self.operand_type(left));
                instructions.eq(eq)
            }
            BinOp::NotEq => {
                let eq = self.eq_method(&self.operand_type(left));
                instructions.eq(eq).bool_not()
            }
        };
    }

    fn integer_operator(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        operator: IntegerOperator,
        start: u32,
    ) {
        match operator {
            IntegerOperator::Operation(operation) => {
                self.integer_operation(instructions, operation, start);
            }
            IntegerOperator::Order(order) => {
                let order = self.function_integer_order(order);
                let _ = instructions.call(order);
            }
        }
    }

    fn operand_type(&self, operand: Operand<'_>) -> Arc<Type> {
        match operand {
            Operand::Expression(expression) => expression.type_(),
            Operand::Guard(guard) => self.guard_type(guard),
        }
    }

    fn operand(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        operand: Operand<'_>,
    ) {
        let _ = match operand {
            Operand::Expression(expression) => instructions.expression(self, scope, expression),
            Operand::Guard(guard) => instructions.clause_guard(self, scope, guard),
        };
    }

    /// The locals for the operands of a division that checks its divisor, which
    /// reads them again. An operand that is a local variable is read from its
    /// local, and another one is stored in a new local.
    fn division_locals(
        &mut self,
        scope: &Scope,
        operator: BinOp,
        left: Operand<'_>,
        right: Operand<'_>,
    ) -> Option<(LocalId, LocalId)> {
        if !matches!(
            operator,
            BinOp::DivInt | BinOp::RemainderInt | BinOp::DivFloat
        ) || right.is_safe_divisor(operator)
        {
            return None;
        }
        let mut local = |operand: Operand<'_>, prefix| match operand.local_variable() {
            Some(name) => scope.local(name),
            None => {
                let type_ = self.operand_type(operand);
                self.named_local(&type_, prefix, operand.location())
            }
        };
        Some((local(left, "div_left"), local(right, "div_right")))
    }
}
