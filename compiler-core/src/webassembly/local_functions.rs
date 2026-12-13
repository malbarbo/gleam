// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The function literals and the functions bound by `let`. A local function that
//! is only called receives its captures as params, and it has a closure when it
//! is used as a value.

use super::*;

/// The name of a function literal in the lines of the calls, see `lines`.
const ANONYMOUS: &str = "<anonymous>";

pub(super) struct LocalFunction {
    name: EcoString,
    /// Where the function is bound.
    definition: SrcSpan,
    /// Where the function literal is.
    location: SrcSpan,
    enclosing: Monomorphizer,
    type_: Arc<Type>,
    pub(super) arguments: Vec<TypedArg>,
    pub(super) body: Vec<TypedStatement>,
    /// See `Generator::local_function_captures`.
    captures: OnceCell<Rc<[Capture]>>,
    /// Whether the function is used as a value, and not only called. With
    /// captures, the definition then creates its closure, bound to the hidden
    /// name `closure_name`, so every use is the same value.
    pub(super) is_value: bool,
}

impl LocalFunction {
    /// The type of the function, which is used with a single type, see
    /// `Monomorphizer::bind_pattern_variables`.
    pub(super) fn type_(&self) -> Arc<Type> {
        self.enclosing.type_(&self.type_)
    }
}

impl<'a> Generator<'a> {
    /// The function `name`, a function literal with the code `function`, see
    /// `code_function`.
    fn function_local(
        &mut self,
        name: EcoString,
        function: FunctionCode<'_>,
        closure: Option<ClosureType>,
        captures: &[Capture],
    ) -> FunctionId {
        if let Some(id) = self.find_function(&name) {
            return id;
        }
        self.code_function(name, ANONYMOUS.into(), function, closure, captures)
    }

    /// The code of the closures of the function literal `function`, with their
    /// type and their captures.
    pub(super) fn function_literal(
        &mut self,
        function: FunctionCode<'_>,
    ) -> (FunctionId, ClosureType, Vec<Capture>) {
        let name = self.function_literal_name(function.location, function.type_);
        let captures =
            self.function_literal_captures(function.location, function.arguments, function.body);
        let (params, return_) = function.type_.fn_types().expect("function type");
        let closure = self.closure_type(params, return_);
        let id = self.function_local(name, function, Some(closure), &captures);
        (id, closure, captures)
    }

    /// The name of the code of the function literal at `location` of the
    /// module function that is being generated.
    fn function_literal_name(&self, location: SrcSpan, type_: &Arc<Type>) -> EcoString {
        let specialization = self.context.specialization;
        let type_name = qualified_type_name(type_).replace(" ", "");
        ecow::eco_format!(
            "anonymous@{}-{}#{specialization}:{type_name}",
            location.start,
            location.end
        )
    }

    /// The captures of a function literal.
    fn function_literal_captures(
        &self,
        location: SrcSpan,
        arguments: &[TypedArg],
        body: &[TypedStatement],
    ) -> Vec<Capture> {
        self.expand_captures(captures::captures(location, arguments, body))
    }

    /// Replaces the captured local functions by their captures, named by
    /// `hidden_name`, as they are called directly, and by their closures,
    /// named by `closure_name`, when they are used as values.
    fn expand_captures(&self, captures: Vec<Capture>) -> Vec<Capture> {
        let mut names = HashSet::new();
        let mut expanded: Vec<Capture> = vec![];
        for capture in captures {
            let captures = if let Some(info) = self.context.local_functions.get(&capture.definition)
            {
                let captures = self.local_function_captures(info);
                let closure = (capture.is_value && !captures.is_empty()).then(|| Capture {
                    name: closure_name(info),
                    type_: info.type_(),
                    definition: info.definition,
                    is_value: true,
                });
                captures
                    .iter()
                    .map(|inner| Capture {
                        name: hidden_name(info, &inner.name),
                        ..inner.clone()
                    })
                    .chain(closure)
                    .collect()
            } else {
                vec![capture]
            };
            for capture in captures {
                if names.insert(capture.name.clone()) {
                    expanded.push(capture);
                }
            }
        }
        expanded
    }

    /// The captures of the local function `info`, typed by the enclosing
    /// function. The definition of the local function binds each one to a
    /// hidden name, so the calls far from it find the right variable.
    pub(super) fn local_function_captures(&self, info: &LocalFunction) -> Rc<[Capture]> {
        info.captures
            .get_or_init(|| {
                let captures = captures::captures(info.location, &info.arguments, &info.body)
                    .into_iter()
                    .map(|capture| Capture {
                        type_: info.enclosing.type_(&capture.type_),
                        ..capture
                    })
                    .collect();
                self.expand_captures(captures).into()
            })
            .clone()
    }

    /// The locals with the captures of the local function `info`, bound by
    /// its definition in `scope`.
    pub(super) fn local_function_captures_locals(
        &self,
        scope: &Scope,
        info: &LocalFunction,
    ) -> Vec<LocalId> {
        let captures = self.local_function_captures(info);
        let names = captures
            .iter()
            .map(|capture| hidden_name(info, &capture.name));
        scope_locals(scope, names)
    }

    /// Pushes the value of the local function `info`. With captures, it is
    /// the closure created by the definition, or a new one when the function
    /// is not used as a value, but is the result of the block that defines
    /// it.
    pub(super) fn local_function_value(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        info: &LocalFunction,
    ) {
        if let Some(local) = scope.find_local(&closure_name(info)) {
            let _ = instructions.local_get(local);
            return;
        }
        let type_ = info.type_();
        let id = self.local_function_code(info);
        let captures = self.local_function_captures(info);
        if captures.is_empty() {
            self.push_closure_of(instructions, id, &type_);
        } else {
            let (params, return_) = type_.fn_types().expect("function type");
            let closure = self.closure_type(params, return_);
            let adapter = self.closure_adapter(id, &type_, &captures);
            let locals = self.local_function_captures_locals(scope, info);
            self.closure_new(instructions, &closure, adapter, &captures, locals);
        }
    }

    /// The locals of `scope` with the values of `captures`.
    pub(super) fn captures_locals(&self, scope: &Scope, captures: &[Capture]) -> Vec<LocalId> {
        scope_locals(scope, captures.iter().map(|capture| capture.name.clone()))
    }

    /// Calls the function literal `fun` directly, without creating its
    /// closure: its captures are the first arguments.
    pub(super) fn function_literal_call<'e>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        locals: &Locals,
        scope: Scope,
        fun: &TypedExpr,
        arguments: impl IntoIterator<Item = &'e TypedExpr>,
        tail: bool,
    ) {
        let TypedExpr::Fn {
            location,
            type_,
            arguments: parameters,
            body,
            ..
        } = fun
        else {
            panic!("function literal");
        };
        let name = self.function_literal_name(*location, type_) + "@direct";
        let captures = self.function_literal_captures(*location, parameters, body);
        let function = FunctionCode {
            location: *location,
            type_,
            arguments: parameters,
            body,
        };
        let id = self.function_local(name, function, None, &captures);
        for local in self.captures_locals(&scope, &captures) {
            let _ = instructions.local_get(local);
        }
        let _ = instructions.expressions(self, locals, scope, arguments);
        let _ = instructions.call_maybe_tail(id, tail);
    }

    /// The code of the local function `info`, whose first params are its
    /// captures.
    pub(super) fn local_function_code(&mut self, info: &LocalFunction) -> FunctionId {
        let type_ = info.type_();
        let name = self.function_literal_name(info.location, &type_);
        if let Some(id) = self.find_function(&name) {
            return id;
        }
        let variables = Variables::of(&info.arguments, &info.body);
        let nested = collect_local_functions(&variables, &info.enclosing);
        let (args, body) = info.enclosing.function_local(info);
        let captures = self.local_function_captures(info);
        let nested_locations: Vec<_> = nested.keys().copied().collect();
        self.context.local_functions.extend(nested);
        let function = FunctionCode {
            location: info.location,
            type_: &type_,
            arguments: &args,
            body: &body,
        };
        let id = self.code_function(name, ANONYMOUS.into(), function, None, &captures);
        for location in nested_locations {
            let _ = self.context.local_functions.remove(&location);
        }
        id
    }

    pub(super) fn local_function_definition(
        &self,
        assignment: &TypedAssignment,
    ) -> Option<&Rc<LocalFunction>> {
        if let Pattern::Variable { location, .. } = &assignment.pattern {
            self.context.local_functions.get(location)
        } else {
            None
        }
    }

    /// The local function that `expr` names, if any.
    pub(super) fn local_function_of(&self, expr: &TypedExpr) -> Option<&Rc<LocalFunction>> {
        captures::local_variable_definition(expr)
            .and_then(|location| self.context.local_functions.get(&location))
    }

    /// Whether `expr` is a variable bound to a local function, which must be
    /// monomorphized for the type of each use instead of read from its local.
    pub(super) fn is_local_function(&self, expr: &TypedExpr) -> bool {
        self.local_function_of(expr).is_some()
    }
}

/// The name of the scope entry with the capture `capture` of the local
/// function `info`.
pub(super) fn hidden_name(info: &LocalFunction, capture: &str) -> EcoString {
    format!("{}@{}.{capture}", info.name, info.definition.start).into()
}

/// The locals of `scope` with the captured variables `names`.
fn scope_locals(scope: &Scope, names: impl IntoIterator<Item = EcoString>) -> Vec<LocalId> {
    names.into_iter().map(|name| scope.local(&name)).collect()
}

/// The name of the scope entry with the closure of the local function `info`.
pub(super) fn closure_name(info: &LocalFunction) -> EcoString {
    hidden_name(info, "#closure")
}

/// The functions bound to a variable by `let` in `variables`, keyed by the
/// location of the variable definition. Generic type vars are preserved for
/// later monomorphization. The functions defined in their bodies are not
/// included, they are collected when they are specialized.
pub(super) fn collect_local_functions(
    variables: &Variables<'_>,
    enclosing: &Monomorphizer,
) -> HashMap<SrcSpan, Rc<LocalFunction>> {
    let values: HashSet<SrcSpan> = variables
        .references
        .iter()
        .filter(|reference| !reference.called)
        .map(|reference| reference.definition)
        .collect();
    variables
        .let_functions
        .iter()
        .filter(|function| !function.nested)
        .filter_map(|function| {
            let TypedExpr::Fn {
                location,
                type_,
                arguments,
                body,
                ..
            } = &function.assignment.value
            else {
                return None;
            };
            let Pattern::Variable {
                location: definition,
                name,
                ..
            } = &function.assignment.pattern
            else {
                return None;
            };
            let info = LocalFunction {
                name: name.clone(),
                definition: *definition,
                location: *location,
                enclosing: enclosing.clone(),
                type_: type_.clone(),
                arguments: arguments.clone(),
                body: body.to_vec(),
                captures: OnceCell::new(),
                is_value: values.contains(definition),
            };
            Some((*definition, Rc::new(info)))
        })
        .collect()
}
