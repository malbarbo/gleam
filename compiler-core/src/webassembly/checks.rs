// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `check = { module, run }` in `[webassembly]`: in the package of the program,
//! a call of a public function `f` of `module` becomes a call of the function
//! `f` of `run`, with the file, the function and the line of the call, and each
//! argument in an anonymous function. So `run` can catch a failure of an
//! argument and say where the check is.
//!
//! A function of `module` used as a value becomes a function that makes that
//! call, with the place where its name is written: an anonymous function in an
//! expression, and a new function of the module in a constant, which has no
//! anonymous functions.
//!
//! The modules of `hook_imports` do not change, as in `asserts`. This rewrite
//! comes before the one of `asserts`, which wraps the `assert` of a check.

use vec1::Vec1;

use super::captures::is_generated;
use super::rewrite::{Place, Rewrite, import, rewrite_expression, rewrite_statement, thunk};
use super::*;
use crate::{
    ast::{ArgNames, Assignment, FunctionLiteralKind},
    config::WasmCheck,
    exhaustiveness::CompiledCase,
    type_::expression::{Implementations, Purity},
};

/// The functions of `check = { module, run }`, found in their modules.
pub(super) struct CheckFunctions<'a> {
    check: &'a WasmCheck,
    /// Where each function of `run` that takes the place of one of `module` is
    /// defined.
    definitions: HashMap<EcoString, SrcSpan>,
}

/// The functions of `check`. `run` must have each public function of `module`,
/// with the type that `run_type` gives.
pub(super) fn check_functions<'a>(
    check: &'a WasmCheck,
    all_modules: &HashMap<EcoString, &TypedModule>,
) -> Result<CheckFunctions<'a>, Error> {
    let Some(module) = all_modules.get(&check.module) else {
        return Err(Error::UnknownCheckModule {
            module: check.module.clone(),
        });
    };
    let definitions = module
        .definitions
        .functions
        .iter()
        .filter(|function| function.publicity.is_importable())
        .map(|function| {
            let name = function_name(function);
            let run = WasmFunction {
                module: check.run.clone(),
                function: name.clone(),
            };
            let type_ = run_type(&function_type(function));
            let definition = hook_function("check", &run, all_modules, &type_)?;
            Ok((name.clone(), definition.location))
        })
        .try_collect()?;
    Ok(CheckFunctions { check, definitions })
}

/// The type of the function of `run` for the function of `module` with the type
/// `type_`: `fn(String, String, Int, fn() -> a, fn() -> b) -> c` for
/// `fn(a, b) -> c`.
fn run_type(type_: &Arc<Type>) -> Arc<Type> {
    let (arguments, return_) = type_.fn_types().expect("the type of a function");
    let arguments = arguments
        .into_iter()
        .map(|argument| type_::fn_(vec![], argument));
    type_::fn_(
        [type_::string(), type_::string(), type_::int()]
            .into_iter()
            .chain(arguments)
            .collect(),
        return_,
    )
}

/// Changes the checks of `module`, whose lines are `lines`, into calls of
/// `functions`. `changes` tells if a module, by its name, has its checks changed.
/// Returns `true` if `module` has a check, `false` otherwise.
pub(super) fn rewrite_checks(
    module: &mut TypedModule,
    functions: &CheckFunctions<'_>,
    lines: &LineNumbers,
    changes: &dyn Fn(&EcoString) -> bool,
) -> bool {
    let mut checks = Checks {
        functions,
        changes,
        module: module.name.clone(),
        place: Place::new(module, lines),
        new_functions: vec![],
        changed: false,
    };
    for constant in &mut module.definitions.constants {
        checks.constant(&constant.name, &mut constant.value);
    }
    for definition in &mut module.definitions.functions {
        checks.place.function = function_name(definition).clone();
        for statement in &mut definition.body {
            checks.statement(statement);
        }
    }
    let Checks {
        new_functions,
        changed,
        ..
    } = checks;
    module.definitions.functions.extend(new_functions);
    if changed {
        import(module, &functions.check.run);
    }
    changed
}

struct Checks<'a> {
    functions: &'a CheckFunctions<'a>,
    changes: &'a dyn Fn(&EcoString) -> bool,
    module: EcoString,
    place: Place<'a>,
    /// The functions of the checks in constants, see `value_function`.
    new_functions: Vec<TypedFunction>,
    changed: bool,
}

impl Rewrite for Checks<'_> {
    fn statement(&mut self, statement: &mut TypedStatement) {
        let Statement::Assert(assert) = statement else {
            return rewrite_statement(self, statement);
        };
        let is_check = matches!(
            &assert.value,
            TypedExpr::Call { fun, .. } if self.check_named(fun).is_some()
        );
        rewrite_statement(self, statement);
        // The failure of an `assert` of a call shows the arguments, and here
        // they would be the file and the line. The one of a block shows none.
        if is_check && let Statement::Assert(assert) = statement {
            assert.value = block(
                assert.value.location(),
                vec![],
                Statement::Expression(assert.value.clone()),
            );
        }
    }

    fn expression(&mut self, expression: &mut TypedExpr) {
        if let TypedExpr::Call {
            location,
            type_,
            fun,
            arguments,
            ..
        } = expression
            && let Some(name) = self.check_named(fun)
        {
            for argument in arguments.iter_mut() {
                self.expression(&mut argument.value);
            }
            let values = arguments.drain(..).map(|argument| argument.value).collect();
            *expression = self.call(*location, &name, fun.location(), values, type_.clone());
            return;
        }
        if let Some(name) = self.check_named(expression) {
            *expression = self.value(expression.location(), &name, &expression.type_());
            return;
        }
        // The value of a constant is also in each use of it.
        if let TypedExpr::Var { constructor, .. } = expression {
            self.literal(&mut constructor.variant);
        } else if let TypedExpr::ModuleSelect {
            module_name,
            label,
            constructor: ModuleValueConstructor::Constant { literal, .. },
            ..
        } = expression
        {
            self.literal_of(module_name, label, literal);
        } else {
            rewrite_expression(self, expression);
        }
    }

    fn guard(&mut self, guard: &mut TypedClauseGuard) {
        match guard {
            ClauseGuard::Block { value, .. } => self.guard(value),
            ClauseGuard::BinaryOperator { left, right, .. } => {
                self.guard(left);
                self.guard(right);
            }
            ClauseGuard::Not { expression, .. } => self.guard(expression),
            ClauseGuard::TupleIndex { tuple, .. } => self.guard(tuple),
            ClauseGuard::FieldAccess { container, .. } => self.guard(container),
            ClauseGuard::ModuleSelect {
                module_name,
                label,
                literal,
                ..
            } => self.literal_of(module_name, label, literal),
            ClauseGuard::Constant(constant) => {
                // No constant has a name with `@`, and each guard is seen once.
                let name = ecow::eco_format!("guard@{}", self.new_functions.len());
                self.constant(&name, constant);
            }
            ClauseGuard::Var { .. } | ClauseGuard::Invalid { .. } => {}
        }
    }
}

impl Checks<'_> {
    /// The function of the module of the checks that `expression` names.
    fn check_named(&self, expression: &TypedExpr) -> Option<EcoString> {
        let (module, name) = if let TypedExpr::ModuleSelect {
            constructor: ModuleValueConstructor::Fn { module, name, .. },
            ..
        } = expression
        {
            (module, name)
        } else if let TypedExpr::Var { constructor, .. } = expression
            && let ValueConstructorVariant::ModuleFn { module, name, .. } = &constructor.variant
        {
            (module, name)
        } else {
            return None;
        };
        (*module == self.functions.check.module).then(|| name.clone())
    }

    /// The call of the function `name` of `run` with `thunks` and the place of
    /// `location`.
    fn run(
        &mut self,
        location: SrcSpan,
        name: &EcoString,
        thunks: Vec<TypedExpr>,
        return_: Arc<Type>,
    ) -> TypedExpr {
        self.changed = true;
        let run = WasmFunction {
            module: self.functions.check.run.clone(),
            function: name.clone(),
        };
        let definition = *self
            .functions
            .definitions
            .get(name)
            .unwrap_or_else(|| panic!("the check {name} to be public"));
        self.place.call(location, &run, definition, thunks, return_)
    }

    /// The call of the function `name` of `run` for a check with the values
    /// `values`, whose name is written at `name_location`.
    fn call(
        &mut self,
        location: SrcSpan,
        name: &EcoString,
        name_location: SrcSpan,
        values: Vec<TypedExpr>,
        return_: Arc<Type>,
    ) -> TypedExpr {
        let mut bindings = vec![];
        let thunks = values
            .into_iter()
            .enumerate()
            .map(|(index, value)| {
                let type_ = value.type_();
                if !is_generated_variable(&value) {
                    // No other function starts at the byte before a value.
                    let value_location = value.location();
                    let location = SrcSpan::new(value_location.start - 1, value_location.end);
                    return thunk(location, Statement::Expression(value), type_);
                }
                // The variable of a pipe or of a capture is not captured, so a
                // function takes another one, see `captures`.
                let variable = Variable::new(name_location, index, type_);
                let thunk = variable.thunk();
                bindings.push(variable.bind(value));
                thunk
            })
            .collect();
        let call = self.run(location, name, thunks, return_);
        if bindings.is_empty() {
            call
        } else {
            block(location, bindings, Statement::Expression(call))
        }
    }

    /// The arguments and the body of a function that makes the check `name`, of
    /// type `type_`, written at `location` as a value.
    fn value_function(
        &mut self,
        location: SrcSpan,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> (Vec<TypedArg>, TypedExpr, Arc<Type>) {
        let (arguments, return_) = type_.fn_types().expect("the type of a check");
        let variables = arguments
            .into_iter()
            .enumerate()
            .map(|(index, type_)| Variable::new(location, index, type_))
            .collect_vec();
        let thunks = variables.iter().map(Variable::thunk).collect();
        let call = self.run(location, name, thunks, return_.clone());
        let arguments = variables.into_iter().map(Variable::argument).collect();
        (arguments, call, return_)
    }

    /// The anonymous function for the check `name` used as a value.
    fn value(&mut self, location: SrcSpan, name: &EcoString, type_: &Arc<Type>) -> TypedExpr {
        let (arguments, call, _) = self.value_function(location, name, type_);
        TypedExpr::Fn {
            location,
            type_: type_.clone(),
            kind: FunctionLiteralKind::Anonymous { head: location },
            arguments,
            body: Vec1::new(Statement::Expression(call)),
            return_annotation: None,
            purity: Purity::Impure,
        }
    }

    /// Changes the checks in `constant`, the value of the constant `name` of the
    /// module, into new functions.
    fn constant(&mut self, name: &EcoString, constant: &mut TypedConstant) {
        let mut found = vec![];
        self.rename(&self.module.clone(), name, constant, &mut found);
        for Found {
            name,
            location,
            check,
            type_,
        } in found
        {
            let (arguments, call, return_type) = self.value_function(location, &check, &type_);
            self.new_functions.push(TypedFunction {
                location,
                body_start: None,
                end_position: location.end,
                name: Some((location, name)),
                arguments,
                body: vec![Statement::Expression(call)],
                // Another module calls it when it uses the constant.
                publicity: Publicity::Internal {
                    attribute_location: None,
                },
                deprecation: Deprecation::NotDeprecated,
                return_annotation: None,
                return_type,
                documentation: None,
                external_erlang: None,
                external_javascript: None,
                external_webassembly: None,
                implementations: Implementations::supporting_all(),
                purity: Purity::Impure,
            });
        }
    }

    /// Changes the value of the constant that `variant` names.
    fn literal(&mut self, variant: &mut ValueConstructorVariant) {
        if let ValueConstructorVariant::ModuleConstant {
            module,
            name,
            literal,
            ..
        } = variant
        {
            self.literal_of(module, name, literal);
        }
    }

    /// Changes `literal`, the value of the constant `name` of `module`, which has
    /// the new functions.
    fn literal_of(&mut self, module: &EcoString, name: &EcoString, literal: &mut TypedConstant) {
        self.rename(module, name, literal, &mut vec![]);
    }

    /// Changes each check in `constant`, a part of the value of the constant
    /// `name` of `module`, into its new function in `module`, and adds it to
    /// `found`.
    ///
    /// The name of the function comes from the one of the constant and the order
    /// of the check in it. A location would not do, as a record update copies one
    /// of another module, and a module can come from another version of the source,
    /// with the same constants, than the modules that have a copy of its value.
    fn rename(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        constant: &mut TypedConstant,
        found: &mut Vec<Found>,
    ) {
        if !(self.changes)(module) {
            return;
        }
        match constant {
            Constant::Var {
                location,
                constructor: Some(constructor),
                type_,
                ..
            } => match &mut constructor.variant {
                ValueConstructorVariant::ModuleFn {
                    module: check_module,
                    name: check_name,
                    ..
                } if *check_module == self.functions.check.module => {
                    self.changed = true;
                    let name = ecow::eco_format!("check@{name}@{}", found.len());
                    let check = std::mem::replace(check_name, name.clone());
                    *check_module = module.clone();
                    found.push(Found {
                        name,
                        location: *location,
                        check,
                        type_: type_.clone(),
                    });
                }
                variant @ (ValueConstructorVariant::LocalVariable { .. }
                | ValueConstructorVariant::ModuleConstant { .. }
                | ValueConstructorVariant::ModuleFn { .. }
                | ValueConstructorVariant::Record { .. }) => self.literal(variant),
            },
            Constant::Tuple { elements, .. } => {
                for element in elements {
                    self.rename(module, name, element, found);
                }
            }
            Constant::List { elements, tail, .. } => {
                for element in elements.iter_mut().chain(tail.as_deref_mut()) {
                    self.rename(module, name, element, found);
                }
            }
            Constant::Record { arguments, .. } => {
                for argument in arguments.iter_mut().flatten() {
                    self.rename(module, name, &mut argument.value, found);
                }
            }
            // None of these has a function inside, and a record update is a
            // record after the analysis.
            Constant::Int { .. }
            | Constant::Float { .. }
            | Constant::String { .. }
            | Constant::BitArray { .. }
            | Constant::BinaryOperator { .. }
            | Constant::RecordUpdate { .. }
            | Constant::Var {
                constructor: None, ..
            }
            | Constant::Invalid { .. }
            | Constant::Todo { .. } => {}
        }
    }
}

/// A check used as a value in a constant.
struct Found {
    /// The name of its new function.
    name: EcoString,
    location: SrcSpan,
    check: EcoString,
    type_: Arc<Type>,
}

/// Whether `value` is a variable that the compiler makes, as `_pipe`.
fn is_generated_variable(value: &TypedExpr) -> bool {
    matches!(
        value,
        TypedExpr::Var { name, constructor, .. }
            if is_generated(name) && constructor.is_local_variable()
    )
}

/// `{ ..bindings  last }`
fn block(location: SrcSpan, bindings: Vec<TypedStatement>, last: TypedStatement) -> TypedExpr {
    TypedExpr::Block {
        location,
        statements: Vec1::from_vec_push(bindings, last),
    }
}

/// A new variable, with a value that a check compares.
struct Variable {
    name: EcoString,
    /// Where the name of the check is written, which binds the variable.
    location: SrcSpan,
    index: usize,
    type_: Arc<Type>,
}

impl Variable {
    /// The variable of the argument `index` of the check with its name at
    /// `location`.
    fn new(location: SrcSpan, index: usize, type_: Arc<Type>) -> Self {
        Variable {
            name: ecow::eco_format!("check@{}@{index}", location.start),
            location,
            index,
            type_,
        }
    }

    /// `let variable = value`
    fn bind(self, value: TypedExpr) -> TypedStatement {
        let Variable {
            name,
            location,
            type_,
            ..
        } = self;
        Statement::Assignment(Box::new(Assignment {
            location,
            value,
            compiled_case: CompiledCase::simple_variable_assignment(name.clone(), type_.clone()),
            pattern: Pattern::Variable {
                location,
                name,
                type_,
                origin: VariableOrigin::generated(),
            },
            kind: AssignmentKind::Generated,
            annotation: None,
        }))
    }

    /// The variable as an argument of a function.
    fn argument(self) -> TypedArg {
        TypedArg {
            names: ArgNames::Named {
                name: self.name,
                location: self.location,
            },
            location: self.location,
            annotation: None,
            type_: self.type_,
        }
    }

    /// `fn() { variable }`. The function ends where the name of the check starts
    /// and starts after it, as no function of the source does, so no other one
    /// has its location.
    fn thunk(&self) -> TypedExpr {
        let location = SrcSpan {
            start: self.location.end + self.index as u32,
            end: self.location.start,
        };
        let variable = TypedExpr::Var {
            location: self.location,
            constructor: ValueConstructor::local_variable(
                self.location,
                VariableOrigin::generated(),
                self.type_.clone(),
            ),
            name: self.name.clone(),
        };
        thunk(
            location,
            Statement::Expression(variable),
            self.type_.clone(),
        )
    }
}
