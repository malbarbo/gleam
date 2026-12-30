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

    /// The value of the operand, if it is a literal of `Int` that fits in 31
    /// bits.
    fn small_literal(self) -> Option<i32> {
        match self {
            Operand::Expression(TypedExpr::Int { int_value, .. })
            | Operand::Guard(ClauseGuard::Constant(Constant::Int { int_value, .. })) => {
                small_value(int_value)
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

/// The value of the operand that is a small literal, if there is one, and the
/// other operand.
fn small_literal<'a>(left: Operand<'a>, right: Operand<'a>) -> Option<(i32, Operand<'a>)> {
    let value = |operand: Operand<'a>, other| Some((operand.small_literal()?, other));
    value(right, left).or_else(|| value(left, right))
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
        if let Some(order) = IntegerOrder::of(operator) {
            return self.int_order(instructions, scope, order, left, right);
        }
        if self.context_int() == ProgramInt::Big
            && matches!(operator, BinOp::Eq | BinOp::NotEq)
            && let Some((value, other)) = small_literal(left, right)
        {
            // A small value has one form.
            self.operand(instructions, scope, other);
            let _ = instructions.i32_const(value).integer_from_small().ref_eq();
            if operator == BinOp::NotEq {
                let _ = instructions.bool_not();
            }
            return;
        }
        let division = self.division_locals(scope, operator, left, right);
        self.operand(instructions, scope, left);
        self.operand(instructions, scope, right);
        let mut int_operation =
            |operation| self.int_operation(instructions, operation, location.start);
        let _ = match operator {
            BinOp::And | BinOp::Or => {
                unreachable!("an operator that does not always evaluate its right operand")
            }
            // Int
            BinOp::AddInt => return int_operation(IntOperation::Add),
            BinOp::SubInt => return int_operation(IntOperation::Sub),
            BinOp::MultInt => return int_operation(IntOperation::Mul),
            BinOp::DivInt => return int_operation(IntOperation::Div(division)),
            BinOp::RemainderInt => return int_operation(IntOperation::Rem(division)),
            BinOp::LtInt | BinOp::LtEqInt | BinOp::GtInt | BinOp::GtEqInt => {
                unreachable!("an order of Ints")
            }
            // Float
            BinOp::AddFloat => instructions.float_add(),
            BinOp::SubFloat => instructions.float_sub(),
            BinOp::MultFloat => instructions.float_mul(),
            BinOp::DivFloat => match division {
                Some(locals) => instructions.float_div(locals.dividend, locals.divisor),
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

    /// Pushes whether the two operands, of type `Int`, are in `order`.
    fn int_order(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        order: IntegerOrder,
        left: Operand<'_>,
        right: Operand<'_>,
    ) {
        let int = self.context_int();
        if int == ProgramInt::Big {
            if let Some(value) = right.small_literal() {
                self.operand(instructions, scope, left);
                return self.integer_order_of_small(instructions, order, value);
            }
            if let Some(value) = left.small_literal() {
                self.operand(instructions, scope, right);
                return self.integer_order_of_small(instructions, order.mirrored(), value);
            }
        }
        self.operand(instructions, scope, left);
        self.operand(instructions, scope, right);
        match int {
            ProgramInt::Machine(int) => {
                let _ = instructions.builder().binop(order.machine_op(int));
            }
            ProgramInt::Big => {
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
    ) -> Option<DivisionLocals> {
        if !matches!(
            operator,
            BinOp::DivInt | BinOp::RemainderInt | BinOp::DivFloat
        ) || right.is_safe_divisor(operator)
            || (operator != BinOp::DivFloat && self.context_int() == ProgramInt::Big)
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
        Some(DivisionLocals {
            dividend: local(left, "div_left"),
            divisor: local(right, "div_right"),
        })
    }
}
