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
    fn type_(self) -> Arc<Type> {
        match self {
            Operand::Expression(expression) => expression.type_(),
            Operand::Guard(guard) => guard.type_(),
        }
    }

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

    /// Whether the operand is a literal for which the wasm instruction of the
    /// division `operator` by it gives the Gleam result: not 0, which gives 0
    /// instead of trapping (or an infinity), nor -1 for `/`, as `MIN / -1`
    /// wraps.
    fn is_safe_divisor(self, operator: &BinOp) -> bool {
        match self {
            Operand::Expression(TypedExpr::Int { int_value, .. })
            | Operand::Guard(ClauseGuard::Constant(Constant::Int { int_value, .. })) => {
                *int_value != 0.into() && (*operator != BinOp::DivInt || *int_value != (-1).into())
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

impl Generator<'_> {
    /// Pushes the result of `operator`, at `location`, which is not `&&` nor
    /// `||`.
    pub(super) fn binary_operation(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        operator: &BinOp,
        location: SrcSpan,
        [left, right]: [Operand<'_>; 2],
    ) {
        let division = self.division_locals(scope, operator, left, right);
        self.operand(scope, instructions, left);
        self.operand(scope, instructions, right);
        let start = location.start;
        let _ = match operator {
            BinOp::And | BinOp::Or => {
                unreachable!("an operator that does not always evaluate its right operand")
            }
            // Int
            BinOp::AddInt => {
                self.int_operation(instructions, IntOperation::Add, start);
                instructions
            }
            BinOp::SubInt => {
                self.int_operation(instructions, IntOperation::Sub, start);
                instructions
            }
            BinOp::MultInt => {
                self.int_operation(instructions, IntOperation::Mul, start);
                instructions
            }
            BinOp::DivInt => match division {
                Some((dividend, divisor)) => {
                    let operation = IntOperation::Div { dividend, divisor };
                    self.int_operation(instructions, operation, start);
                    instructions
                }
                None => instructions.int_div_s(),
            },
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
                let eq = self.function_eq(&left.type_());
                instructions.eq(eq)
            }
            BinOp::NotEq => {
                let eq = self.function_eq(&left.type_());
                instructions.eq(eq).bool_not()
            }
        };
    }

    fn operand(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        operand: Operand<'_>,
    ) {
        let _ = match operand {
            Operand::Expression(expression) => {
                instructions.expression(self, scope.clone(), expression)
            }
            Operand::Guard(guard) => instructions.clause_guard(self, scope, guard),
        };
    }

    /// The locals for the operands of a division that checks its divisor, which
    /// reads them again. An operand that is a local variable is read from its
    /// local, and another one is stored in a new local.
    fn division_locals(
        &mut self,
        scope: &Scope,
        operator: &BinOp,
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
            None => self.named_local(&operand.type_(), prefix, operand.location()),
        };
        Some((local(left, "div_left"), local(right, "div_right")))
    }
}
