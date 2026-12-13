// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `assert`, whose failure has the values of its operands, and
//! `assert = { module, function }` in `[webassembly]`: each `assert` of the
//! package of the program becomes a call of the function with the file, the
//! function and the line of the `assert`, and the `assert` in an anonymous
//! function, so a test library can catch its failure, count it and go on to
//! the next `assert`. A failure without a location, like a stack overflow,
//! can use the location of the `assert`.

use vec1::vec1;

use super::*;
use crate::{
    ast::{FunctionLiteralKind, Import, Module, TypedAssert, TypedDefinitions},
    type_::expression::Purity,
};

/// The function of `assert = { module, function }`, found in its module.
pub(super) struct AssertFunction {
    module: EcoString,
    name: EcoString,
    location: SrcSpan,
    type_: Arc<Type>,
}

impl AssertFunction {
    pub(super) fn new(assert: &WasmFunction, location: SrcSpan) -> Self {
        AssertFunction {
            module: assert.module.clone(),
            name: assert.function.clone(),
            location,
            type_: assert_function_type(),
        }
    }

    pub(super) fn module(&self) -> &EcoString {
        &self.module
    }
}

/// `fn(String, String, Int, fn() -> Nil) -> Nil`.
pub(super) fn assert_function_type() -> Arc<Type> {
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

/// A copy of `module`, whose `assert`s `wrap_asserts` can change.
pub(super) fn clone_module(module: &TypedModule) -> TypedModule {
    let definitions = &module.definitions;
    Module {
        name: module.name.clone(),
        documentation: module.documentation.clone(),
        type_info: module.type_info.clone(),
        definitions: TypedDefinitions {
            imports: definitions.imports.clone(),
            constants: definitions.constants.clone(),
            custom_types: definitions.custom_types.clone(),
            type_aliases: definitions.type_aliases.clone(),
            functions: definitions.functions.clone(),
        },
        names: module.names.clone(),
        unused_definition_positions: module.unused_definition_positions.clone(),
    }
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
        file: ecow::eco_format!(
            "{}/{}.gleam",
            module.type_info.origin.folder_name(),
            module.name
        ),
        name: EcoString::new(),
        lines,
        wrapped: false,
    };
    for definition in &mut module.definitions.functions {
        wrap.name = definition
            .name
            .as_ref()
            .map(|(_, name)| name.clone())
            .unwrap_or_default();
        statements(definition.body.iter_mut(), &mut wrap);
    }
    if wrap.wrapped {
        // A module calls only the functions of the modules it imports.
        module.definitions.imports.push(Import {
            documentation: None,
            location: SrcSpan::default(),
            module_location: SrcSpan::default(),
            module: function.module.clone(),
            as_name: None,
            unqualified_values: vec![],
            unqualified_types: vec![],
            package: EcoString::new(),
        });
    }
    wrap.wrapped
}

/// The function of the `assert`s and where they are.
struct Wrap<'a> {
    function: &'a AssertFunction,
    /// The path of the module from the root of its package.
    file: EcoString,
    /// The function at the top level of the module that is being wrapped.
    name: EcoString,
    lines: &'a LineNumbers,
    wrapped: bool,
}

fn statements<'a>(statements: impl Iterator<Item = &'a mut TypedStatement>, wrap: &mut Wrap<'_>) {
    for statement in statements {
        match statement {
            Statement::Expression(expression) => expr(expression, wrap),
            Statement::Assignment(assignment) => {
                expr(&mut assignment.value, wrap);
                if let AssignmentKind::Assert {
                    message: Some(message),
                    ..
                } = &mut assignment.kind
                {
                    expr(message, wrap);
                }
            }
            Statement::Use(use_) => expr(&mut use_.call, wrap),
            Statement::Assert(assert) => {
                expr(&mut assert.value, wrap);
                if let Some(message) = &mut assert.message {
                    expr(message, wrap);
                }
                let call = call(assert.clone(), wrap);
                *statement = Statement::Expression(call);
                wrap.wrapped = true;
            }
        }
    }
}

fn expr(expression: &mut TypedExpr, wrap: &mut Wrap<'_>) {
    let mut go = |expression: &mut TypedExpr| expr(expression, wrap);
    match expression {
        TypedExpr::Block {
            statements: body, ..
        }
        | TypedExpr::Fn { body, .. } => statements(body.iter_mut(), wrap),
        TypedExpr::Pipeline {
            first_value,
            assignments,
            finally,
            ..
        } => {
            go(&mut first_value.value);
            for (assignment, _) in assignments {
                go(&mut assignment.value);
            }
            go(finally);
        }
        TypedExpr::List { elements, tail, .. } => {
            elements.iter_mut().for_each(&mut go);
            if let Some(tail) = tail {
                go(tail);
            }
        }
        TypedExpr::Call { fun, arguments, .. } => {
            go(fun);
            arguments
                .iter_mut()
                .for_each(|argument| go(&mut argument.value));
        }
        TypedExpr::BinOp { left, right, .. } => {
            go(left);
            go(right);
        }
        TypedExpr::Case {
            subjects, clauses, ..
        } => {
            subjects.iter_mut().for_each(&mut go);
            clauses.iter_mut().for_each(|clause| go(&mut clause.then));
        }
        TypedExpr::RecordAccess { record, .. } | TypedExpr::PositionalAccess { record, .. } => {
            go(record)
        }
        TypedExpr::Tuple { elements, .. } => elements.iter_mut().for_each(&mut go),
        TypedExpr::TupleIndex { tuple, .. } => go(tuple),
        TypedExpr::Todo { message, .. } | TypedExpr::Panic { message, .. } => {
            if let Some(message) = message {
                go(message);
            }
        }
        TypedExpr::Echo {
            expression,
            message,
            ..
        } => {
            if let Some(expression) = expression {
                go(expression);
            }
            if let Some(message) = message {
                go(message);
            }
        }
        TypedExpr::BitArray { segments, .. } => {
            segments
                .iter_mut()
                .for_each(|segment| go(&mut segment.value));
        }
        TypedExpr::RecordUpdate {
            updated_record,
            constructor,
            arguments,
            ..
        } => {
            go(updated_record);
            go(constructor);
            arguments
                .iter_mut()
                .for_each(|argument| go(&mut argument.value));
        }
        TypedExpr::NegateBool { value, .. } | TypedExpr::NegateInt { value, .. } => go(value),
        TypedExpr::Int { .. }
        | TypedExpr::Float { .. }
        | TypedExpr::String { .. }
        | TypedExpr::Var { .. }
        | TypedExpr::ModuleSelect { .. }
        | TypedExpr::Invalid { .. } => {}
    }
}

/// `function(file, name, line, fn() { assert })`. The anonymous function has the location of
/// the `assert`, where no other function starts, as the name of a function
/// comes from its location. The `assert` keeps its location, so its failure
/// has the line and the function of the source.
fn call(assert: TypedAssert, wrap: &Wrap<'_>) -> TypedExpr {
    let function = wrap.function;
    let location = assert.location;
    let line = wrap.lines.line_number(location.start);
    let string = |value: &EcoString| TypedExpr::String {
        location,
        type_: type_::string(),
        value: value.clone(),
    };
    let line = TypedExpr::Int {
        location,
        type_: type_::int(),
        value: line.to_string().into(),
        int_value: line.into(),
    };
    let nil = type_::nil();
    let run = TypedExpr::ModuleSelect {
        location,
        field_start: location.start,
        type_: function.type_.clone(),
        label: function.name.clone(),
        module_name: function.module.clone(),
        module_alias: function
            .module
            .split('/')
            .next_back()
            .unwrap_or_default()
            .into(),
        constructor: ModuleValueConstructor::Fn {
            location: function.location,
            module: function.module.clone(),
            name: function.name.clone(),
            external_erlang: None,
            external_javascript: None,
            field_map: None,
            documentation: None,
            purity: Purity::Impure,
        },
    };
    let assertion = TypedExpr::Fn {
        location,
        type_: type_::fn_(vec![], nil.clone()),
        kind: FunctionLiteralKind::Anonymous { head: location },
        arguments: vec![],
        body: vec1![Statement::Assert(assert)],
        return_annotation: None,
        purity: Purity::Impure,
    };
    TypedExpr::Call {
        location,
        type_: nil,
        fun: Box::new(run),
        arguments: [string(&wrap.file), string(&wrap.name), line, assertion]
            .into_iter()
            .map(|value| CallArg {
                label: None,
                location,
                value,
                implicit: None,
            })
            .collect(),
        open_parenthesis: None,
    }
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
        locals: &Locals,
        assert: &crate::ast::Assert<TypedExpr>,
    ) {
        let value = &assert.value;
        assert!(value.type_().is_bool());
        let fail = |this: &mut Self, instructions: &mut Instructions<'_, '_>, kind| {
            this.panic(
                instructions,
                locals,
                scope.clone(),
                Failure::Assert { value, kind },
                assert.location.start,
                assert.message.as_ref(),
            );
        };
        let asserted = |expression, value| Asserted { expression, value };
        let operand = |expression: &TypedExpr| {
            if expression.is_var() {
                AssertedValue::Var
            } else {
                AssertedValue::Local(locals.for_asserted(expression))
            }
        };
        let kind = match value {
            TypedExpr::BinOp {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                // block outer
                //   block short
                //     left; br_if.eqz short
                //     right; if { true; br outer }
                //     fail, left true and right false
                //   end
                //   fail, left false and right unevaluated
                // end
                let _ = instructions.block_(BOOL_VALTYPE, |outer| {
                    let outer_id = outer.id();
                    let _ = outer.block_(InstrSeqType::Simple(None), |short| {
                        let short_id = short.id();
                        let _ = short
                            .expression(self, locals, scope.clone(), left)
                            .i32_eqz()
                            .br_if(short_id)
                            .expression(self, locals, scope.clone(), right)
                            .if_(InstrSeqType::Simple(None), |then_s| {
                                let _ = then_s.bool_const(true).br(outer_id);
                            });
                        let kind = AssertKind::BinaryOperator {
                            operator: BinOp::And.name(),
                            left: asserted(left, AssertedValue::Bool(true)),
                            right: asserted(right, AssertedValue::Bool(false)),
                        };
                        fail(self, short, kind);
                    });
                    let kind = AssertKind::BinaryOperator {
                        operator: BinOp::And.name(),
                        left: asserted(left, AssertedValue::Bool(false)),
                        right: asserted(right, AssertedValue::Unevaluated),
                    };
                    fail(self, outer, kind);
                });
                return;
            }
            TypedExpr::BinOp {
                operator: BinOp::Or,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, locals, scope.clone(), value);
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
                let left_var = self.asserted_operand(instructions, locals, &mut scope, left);
                let right_var = self.asserted_operand(instructions, locals, &mut scope, right);
                let operation = TypedExpr::BinOp {
                    location: *location,
                    operator: *operator,
                    operator_start: *operator_start,
                    type_: type_.clone(),
                    left: Box::new(left_var),
                    right: Box::new(right_var),
                };
                let _ = instructions.expression(self, locals, scope, &operation);
                AssertKind::BinaryOperator {
                    operator: operator.name(),
                    left: asserted(left, operand(left)),
                    right: asserted(right, operand(right)),
                }
            }
            TypedExpr::Call { fun, arguments, .. } => {
                let mut scope = scope.clone();
                let arguments_vars: Vec<_> = arguments
                    .iter()
                    .map(|argument| CallArg {
                        label: argument.label.clone(),
                        location: argument.location,
                        value: self.asserted_operand(
                            instructions,
                            locals,
                            &mut scope,
                            &argument.value,
                        ),
                        implicit: argument.implicit,
                    })
                    .collect();
                self.expression_call(locals, scope, instructions, fun, &arguments_vars, false);
                AssertKind::FunctionCall(
                    arguments
                        .iter()
                        .map(|argument| asserted(&argument.value, operand(&argument.value)))
                        .collect(),
                )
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
                let _ = instructions.expression(self, locals, scope.clone(), value);
                AssertKind::Expression(asserted(value, AssertedValue::Bool(false)))
            }
        };
        let _ = instructions.if_else(
            BOOL_VALTYPE,
            |then_s| {
                let _ = then_s.bool_const(true);
            },
            |else_s| fail(self, else_s, kind),
        );
    }

    /// Evaluates the operand `operand` of an asserted expression to its local,
    /// see `Locals::for_asserted`, and gives a variable of it in `scope`. A
    /// variable is its own.
    fn asserted_operand(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: &mut Scope,
        operand: &TypedExpr,
    ) -> TypedExpr {
        if operand.is_var() {
            return operand.clone();
        }
        let local = locals.for_asserted(operand);
        let _ = instructions
            .expression(self, locals, scope.clone(), operand)
            .local_set(local);
        let name: EcoString = ecow::eco_format!("asserted@{}", operand.location().start);
        *scope = scope.insert_local(name.clone(), local);
        let location = operand.location();
        TypedExpr::Var {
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
        }
    }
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
    let function = hook_function("assert", assert, all_modules, &assert_function_type())?;
    Ok(AssertFunction::new(assert, function.location))
}
