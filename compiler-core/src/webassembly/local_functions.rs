// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The function literals and the functions bound by `let`. A local function that
//! is only called receives its captures as params, and it has a closure when it
//! is used as a value.

use super::*;

/// The code of a function literal.
pub(super) struct AnonymousFunction<'a> {
    pub(super) location: SrcSpan,
    pub(super) type_: &'a Arc<Type>,
    pub(super) arguments: &'a [TypedArg],
    pub(super) body: &'a [TypedStatement],
}

pub(super) struct LocalFunction {
    name: EcoString,
    /// Where the function is bound.
    definition: SrcSpan,
    /// Where the function literal is.
    location: SrcSpan,
    specialization: u32,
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
    /// Generates a local function that uses `captures`. With `closure`, it is
    /// the code of a closure: its first param is the closure, which
    /// `arguments` don't include, and the captures are read from its
    /// environment. Without it, the captures are the first params.
    fn _function_local(
        &mut self,
        name: EcoString,
        function: AnonymousFunction<'_>,
        closure: Option<ClosureType>,
        captures: &[Capture],
    ) -> Id {
        let AnonymousFunction {
            location,
            type_,
            arguments,
            body,
        } = function;
        let (gleam_params, return_) = type_.fn_types().expect("function type");
        let captures_val_types =
            self.val_types(captures.iter().map(|capture| capture.type_.clone()));
        let closure_param = closure.map(|closure| self.val_type_ref(closure.type_index));
        let captures_params = if closure.is_some() {
            vec![]
        } else {
            captures_val_types.clone()
        };
        let params = closure_param
            .into_iter()
            .chain(captures_params)
            .chain(self.val_types(gleam_params))
            .collect_vec();
        let results = self.val_types(iter::once(return_.clone()));
        let index = self.allocate_placeholder_function(&name, &params, &results);
        let id = self.add_function_to_globals(name.clone(), index);
        let locals = Locals::new(self, arguments, body);
        let param_ids = locals.param_ids();
        let closure_local = closure_param.map(|val_type| self.wasm_local(val_type));
        let captures_locals = captures_val_types
            .into_iter()
            .map(|val_type| self.wasm_local(val_type))
            .collect_vec();
        let captures_param_ids = if closure.is_some() {
            vec![]
        } else {
            captures_locals.clone()
        };
        let all_param_ids = closure_local
            .into_iter()
            .chain(captures_param_ids)
            .chain(param_ids.iter().copied())
            .collect_vec();
        let mut code = Function::new(self, &name, &all_param_ids, &results);
        let counts_stack_depth = self.counts_stack_depth();
        if counts_stack_depth {
            code.count_stack_depth(self.stack_depth().0);
        }
        let mut instructions = code.extend_instructions(self);
        if let (Some(closure), Some(closure_local)) = (closure, closure_local) {
            // Copy the captures from the environment to their locals
            self.closure_environment_values(&mut instructions, &closure, closure_local, captures);
            for local in captures_locals.iter().rev() {
                let _ = instructions.local_set(*local);
            }
        }
        // The variables bound in the body shadow the captures
        let mut scope = Scope::Global(self.globals.clone());
        for (capture, local) in captures.iter().zip(captures_locals) {
            scope = scope.insert_local(capture.name.clone(), local);
            self.wasm_module.locals.get_mut(local).name = Some(capture.name.to_string());
        }
        let scope = Scope::with_params(scope, arguments, &param_ids);
        let line = self.set_call_line(None);
        if counts_stack_depth {
            self.enter_stack_depth(&mut instructions, &locals, scope.clone(), location.start);
        }
        self.statements(&mut instructions, scope.clone(), &locals, body, true);
        self.restore_call_line(line);
        let _ = instructions.leave_stack_depth();
        self.record_return(&scope, index, &return_, body);
        let _ = instructions.end();

        for (local_id, lname) in locals.names() {
            self.wasm_module.locals.get_mut(local_id).name = Some(lname.to_string());
        }
        let real_id = code.finish(self);
        replace_function_body(&mut self.wasm_module, index, real_id);
        self.record_call_lines_function(index, "<anonymous>".into());
        id
    }

    pub(super) fn function_local(
        &mut self,
        name: EcoString,
        function: AnonymousFunction<'_>,
        closure: Option<ClosureType>,
        captures: &[Capture],
    ) -> Id {
        if let Some(id) = self.find_global(&name) {
            return id;
        }
        self._function_local(name, function, closure, captures)
    }

    /// The name of the code of the function literal at `location`.
    pub(super) fn function_literal_name(&self, location: SrcSpan, type_: &Arc<Type>) -> EcoString {
        function_literal_name(location, type_, self.specialization)
    }

    /// The captures of a function literal.
    pub(super) fn function_literal_captures(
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
            let captures = if let Some(info) = self.local_functions.get(&capture.definition) {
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
            let closure = self.closure_of(id, &type_);
            let _ = instructions.global_get(closure);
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
        let function = AnonymousFunction {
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
        let _ = instructions.call_maybe_tail(id.func_id(), tail);
    }

    /// The code of the local function `info`, whose first params are its
    /// captures.
    pub(super) fn local_function_code(&mut self, info: &LocalFunction) -> FunctionId {
        let type_ = info.type_();
        let name = function_literal_name(info.location, &type_, info.specialization);
        if let Some(id) = self.find_global(&name) {
            return id.func_id();
        }
        let variables = Variables::of(&info.arguments, &info.body);
        let nested = collect_local_functions(&variables, info.specialization, &info.enclosing);
        let (args, body) = info.enclosing.function_local(info);
        let captures = self.local_function_captures(info);
        let nested_locations: Vec<_> = nested.keys().copied().collect();
        self.local_functions.extend(nested);
        let function = AnonymousFunction {
            location: info.location,
            type_: &type_,
            arguments: &args,
            body: &body,
        };
        let id = self._function_local(name, function, None, &captures);
        for location in nested_locations {
            let _ = self.local_functions.remove(&location);
        }
        id.func_id()
    }

    pub(super) fn local_function_definition(
        &self,
        assignment: &TypedAssignment,
    ) -> Option<&Rc<LocalFunction>> {
        if let Pattern::Variable { location, .. } = &assignment.pattern {
            self.local_functions.get(location)
        } else {
            None
        }
    }

    /// The local function that `expr` names, if any.
    pub(super) fn local_function_of(&self, expr: &TypedExpr) -> Option<&Rc<LocalFunction>> {
        captures::local_variable_definition(expr)
            .and_then(|location| self.local_functions.get(&location))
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
    names
        .into_iter()
        .map(|name| {
            scope
                .find_local(&name)
                .unwrap_or_else(|| panic!("captured variable {name} should be in scope"))
        })
        .collect()
}

/// The name of the scope entry with the closure of the local function `info`.
pub(super) fn closure_name(info: &LocalFunction) -> EcoString {
    hidden_name(info, "#closure")
}

/// The name of the code of the function literal at `location` in the
/// function generated with `specialization`.
fn function_literal_name(location: SrcSpan, type_: &Arc<Type>, specialization: u32) -> EcoString {
    let type_name = qualified_type_name(type_).replace(" ", "");
    format!(
        "anonymous@{}-{}#{specialization}:{type_name}",
        location.start, location.end
    )
    .into()
}

/// The functions bound to a variable by `let` in `variables`, keyed by the
/// location of the variable definition. Generic type vars are preserved for
/// later monomorphization. The functions defined in their bodies are not
/// included, they are collected when they are specialized.
pub(super) fn collect_local_functions(
    variables: &Variables<'_>,
    specialization: u32,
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
                specialization,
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
