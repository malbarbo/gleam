// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `assert`, whose failure has the values of its operands, and
//! `assert = { module, function }` in `[webassembly]`: each `assert` of the
//! package of the program becomes a call of the function with the file, the
//! function and the line of the `assert`, and the `assert` in an anonymous
//! function, so a test library can catch its failure, count it and go on to
//! the next `assert`. A failure without a location, like a stack overflow,
//! can use the location of the `assert`. An `assert` in a module that the
//! module of the function of `assert`, `echo` or `inspect` imports, directly
//! or not, or in one of these modules, is not wrapped, see `hook_imports`.

use super::rewrite::{Place, Rewrite, import, rewrite_statement, thunk};
use super::*;
use crate::ast::TypedAssert;

/// The function of `assert = { module, function }`, found in its module.
pub(super) struct AssertFunction {
    function: WasmFunction,
    /// Where it is defined.
    location: SrcSpan,
}

/// `fn(String, String, Int, fn() -> Nil) -> Nil`.
fn assert_function_type() -> Arc<Type> {
    type_::fn_(
        vec![
            type_::string(),
            type_::string(),
            type_::int(),
            type_::fn_(vec![], type_::nil()),
        ],
        type_::nil(),
    )
}

/// The function of `assert = { module, function }`, which must have the
/// type `fn(String, String, Int, fn() -> Nil) -> Nil`.
pub(super) fn assert_function(
    assert: &WasmFunction,
    all_modules: &HashMap<EcoString, &TypedModule>,
    failure: WasmFailure,
) -> Result<AssertFunction, Error> {
    if failure != WasmFailure::Exception {
        return Err(Error::AssertWithoutException);
    }
    let definition = hook_function("assert", assert, all_modules, &assert_function_type())?;
    Ok(AssertFunction {
        function: assert.clone(),
        location: definition.location,
    })
}

/// Wraps each `assert` of `module`, whose lines are `lines`, in a call of
/// `function`. Returns `true` if `module` has an `assert`, `false`
/// otherwise.
pub(super) fn wrap_asserts(
    module: &mut TypedModule,
    function: &AssertFunction,
    lines: &LineNumbers,
) -> bool {
    let mut wrap = Wrap {
        function,
        place: Place::new(module, lines),
        wrapped: false,
    };
    for definition in &mut module.definitions.functions {
        wrap.place.function = function_name(definition).clone();
        for statement in &mut definition.body {
            wrap.statement(statement);
        }
    }
    if wrap.wrapped {
        import(module, &function.function.module);
    }
    wrap.wrapped
}

/// The function of the `assert`s and where they are.
struct Wrap<'a> {
    function: &'a AssertFunction,
    place: Place<'a>,
    wrapped: bool,
}

impl Rewrite for Wrap<'_> {
    fn statement(&mut self, statement: &mut TypedStatement) {
        rewrite_statement(self, statement);
        if let Statement::Assert(assert) = statement {
            *statement = Statement::Expression(call(assert.clone(), self));
            self.wrapped = true;
        }
    }
}

/// `function(file, name, line, fn() { assert })`. The anonymous function has the location of
/// the `assert`, where no other function starts. The `assert` keeps its
/// location, so its failure has the line and the function of the source.
fn call(assert: TypedAssert, wrap: &Wrap<'_>) -> TypedExpr {
    let location = assert.location;
    let assertion = thunk(location, Statement::Assert(assert), type_::nil());
    let AssertFunction {
        function,
        location: definition,
    } = wrap.function;
    wrap.place.call(
        location,
        function,
        *definition,
        vec![assertion],
        type_::nil(),
    )
}

impl<'a> Generator<'a> {
    /// `assert value`, whose error has the values of the operands of `value`,
    /// like on JavaScript: the arguments of a call and the operands of a
    /// binary operator, which are stored in locals before the operation.
    /// The operands of `&&` and `||` are known by the one that failed.
    pub(super) fn assert(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        assert: &TypedAssert,
    ) {
        let value = &assert.value;
        assert!(value.type_().is_bool());
        let asserted = |expression, value| Asserted { expression, value };
        let kind = match value {
            TypedExpr::BinOp {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                self.assert_and(instructions, scope, assert, left, right);
                return;
            }
            TypedExpr::BinOp {
                operator: BinOp::Or,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, scope, value);
                AssertKind::BinaryOperator {
                    operator: BinOp::Or.name(),
                    left: asserted(left, AssertedValue::Bool(false)),
                    right: asserted(right, AssertedValue::Bool(false)),
                }
            }
            TypedExpr::BinOp {
                location,
                operator,
                operator_start,
                type_,
                left,
                right,
            } => {
                let mut scope = scope.clone();
                let (left_var, left_value) = self.asserted_operand(instructions, &mut scope, left);
                let (right_var, right_value) =
                    self.asserted_operand(instructions, &mut scope, right);
                let operation = TypedExpr::BinOp {
                    location: *location,
                    operator: *operator,
                    operator_start: *operator_start,
                    type_: type_.clone(),
                    left: Box::new(left_var),
                    right: Box::new(right_var),
                };
                let _ = instructions.expression(self, &scope, &operation);
                AssertKind::BinaryOperator {
                    operator: operator.name(),
                    left: asserted(left, left_value),
                    right: asserted(right, right_value),
                }
            }
            TypedExpr::Call { fun, arguments, .. } => {
                let mut scope = scope.clone();
                let (arguments_vars, values): (Vec<_>, Vec<_>) = arguments
                    .iter()
                    .map(|argument| {
                        let (var, value) =
                            self.asserted_operand(instructions, &mut scope, &argument.value);
                        let argument_var = CallArg {
                            label: argument.label.clone(),
                            location: argument.location,
                            value: var,
                            implicit: argument.implicit,
                        };
                        (argument_var, asserted(&argument.value, value))
                    })
                    .unzip();
                self.expression_call(instructions, &scope, fun, &arguments_vars, false);
                AssertKind::FunctionCall(values)
            }
            TypedExpr::Int { .. }
            | TypedExpr::Float { .. }
            | TypedExpr::String { .. }
            | TypedExpr::Block { .. }
            | TypedExpr::Pipeline { .. }
            | TypedExpr::Var { .. }
            | TypedExpr::Fn { .. }
            | TypedExpr::List { .. }
            | TypedExpr::Case { .. }
            | TypedExpr::RecordAccess { .. }
            | TypedExpr::PositionalAccess { .. }
            | TypedExpr::ModuleSelect { .. }
            | TypedExpr::Tuple { .. }
            | TypedExpr::TupleIndex { .. }
            | TypedExpr::Todo { .. }
            | TypedExpr::Panic { .. }
            | TypedExpr::Echo { .. }
            | TypedExpr::BitArray { .. }
            | TypedExpr::RecordUpdate { .. }
            | TypedExpr::NegateBool { .. }
            | TypedExpr::NegateInt { .. }
            | TypedExpr::Invalid { .. } => {
                let _ = instructions.expression(self, scope, value);
                AssertKind::Expression(asserted(value, AssertedValue::Bool(false)))
            }
        };
        let _ = instructions.if_else(
            BOOL_VALTYPE,
            |then_s| {
                let _ = then_s.bool_const(true);
            },
            |else_s| self.assert_fail(else_s, scope, assert, kind),
        );
    }

    /// `assert left && right`, whose error has the operand that failed.
    ///
    /// ```wat
    /// block outer (result Bool):
    ///   block short:
    ///     left; br_if.eqz short
    ///     right; if { true; br outer }
    ///     fail, left true and right false
    ///   end short
    ///   fail, left false and right unevaluated
    /// end outer
    /// ```
    fn assert_and(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        assert: &TypedAssert,
        left: &TypedExpr,
        right: &TypedExpr,
    ) {
        let kind = |left_value, right_value| AssertKind::BinaryOperator {
            operator: BinOp::And.name(),
            left: Asserted {
                expression: left,
                value: left_value,
            },
            right: Asserted {
                expression: right,
                value: right_value,
            },
        };
        let _ = instructions.block_(BOOL_VALTYPE, |outer| {
            let outer_id = outer.id();
            let _ = outer.block_(InstrSeqType::Simple(None), |short| {
                let short_id = short.id();
                let _ = short
                    .expression(self, scope, left)
                    .i32_eqz()
                    .br_if(short_id)
                    .expression(self, scope, right)
                    .if_(|then_s| {
                        let _ = then_s.bool_const(true).br(outer_id);
                    });
                let kind = kind(AssertedValue::Bool(true), AssertedValue::Bool(false));
                self.assert_fail(short, scope, assert, kind);
            });
            let kind = kind(AssertedValue::Bool(false), AssertedValue::Unevaluated);
            self.assert_fail(outer, scope, assert, kind);
        });
    }

    /// The failure of `assert`, whose error has `kind`.
    fn assert_fail(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        assert: &TypedAssert,
        kind: AssertKind<'_>,
    ) {
        let value = &assert.value;
        self.panic(
            instructions,
            scope,
            Failure::Assert { value, kind },
            assert.location.start,
            assert.message.as_ref(),
        );
    }

    /// Evaluates the operand `operand` of an asserted expression to a new
    /// local, and gives a variable of it in `scope` and where the error finds
    /// its value. A variable is its own.
    fn asserted_operand(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &mut Scope,
        operand: &TypedExpr,
    ) -> (TypedExpr, AssertedValue) {
        if operand.is_var() {
            return (operand.clone(), AssertedValue::Var);
        }
        let local =
            self.expression_local(instructions, scope, operand, "asserted", operand.location());
        let name: EcoString = ecow::eco_format!("asserted@{}", operand.location().start);
        *scope = scope.insert_local(name.clone(), local);
        let location = operand.location();
        let var = TypedExpr::Var {
            location,
            constructor: ValueConstructor::local_variable(
                location,
                VariableOrigin {
                    syntax: VariableSyntax::Generated,
                    declaration: VariableDeclaration::Generated,
                },
                operand.type_(),
            ),
            name,
        };
        (var, AssertedValue::Local(local))
    }
}
