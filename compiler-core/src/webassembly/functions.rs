// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the modules, each one generated for the types it is used
//! with, and what a name refers to: a variable, a function or a constructor.

use super::*;

/// What a function value statically names.
#[derive(Debug, Clone, Copy)]
pub(super) enum StaticTarget<'a> {
    /// The function `name` of the module `module`.
    Function {
        module: &'a EcoString,
        name: &'a EcoString,
    },
    /// The record constructor with the real name `name`.
    Constructor(&'a EcoString),
}

/// What the code of a module function depends on while it is generated. The
/// functions in its body, which are generated apart, share it.
pub(super) struct FunctionContext {
    pub(super) module: EcoString,
    /// The name of the function, for the errors, see `panic`.
    pub(super) name: EcoString,
    pub(super) specialization: SpecializationId,
    /// The functions bound by `let`, by the location of the variable.
    pub(super) local_functions: HashMap<SrcSpan, Rc<LocalFunction>>,
    /// The known function arguments, by the location where the parameter, or
    /// a variable bound to it, is defined.
    pub(super) known_arguments: HashMap<SrcSpan, Known>,
    /// How many locals of the wasm function that is being generated have each
    /// name, see `named_local`. A function literal has its own.
    pub(super) local_names: HashMap<EcoString, usize>,
}

impl FunctionContext {
    /// The context of the code of `module` that is not in a function.
    pub(super) fn outside(module: &EcoString) -> Self {
        FunctionContext {
            module: module.clone(),
            name: EcoString::new(),
            specialization: SpecializationId::OUTSIDE,
            local_functions: HashMap::new(),
            known_arguments: HashMap::new(),
            local_names: HashMap::new(),
        }
    }
}

/// The code of a function of the program, with its types already bound: a
/// module function, a function bound by `let` or a function literal.
pub(super) struct FunctionCode<'a> {
    pub(super) location: SrcSpan,
    pub(super) type_: &'a Arc<Type>,
    pub(super) arguments: &'a [TypedArg],
    pub(super) body: &'a [TypedStatement],
}

impl<'a> FunctionCode<'a> {
    /// The code of `expression`, when it is a function literal.
    pub(super) fn of_literal(expression: &'a TypedExpr) -> Option<Self> {
        let TypedExpr::Fn {
            location,
            type_,
            arguments,
            body,
            ..
        } = expression
        else {
            return None;
        };
        Some(FunctionCode {
            location: *location,
            type_,
            arguments,
            body,
        })
    }
}

impl<'a> Generator<'a> {
    /// Names the function `id` in `functions`. Two functions with the same
    /// name would be two functions where the program has one.
    pub(super) fn register_function(&mut self, name: &EcoString, id: FunctionId) {
        let previous = self.functions.insert(name.clone(), id);
        assert!(previous.is_none(), "two functions have the name {name}");
    }

    pub(super) fn find_function(&self, name: &str) -> Option<FunctionId> {
        self.functions.get(name).copied()
    }

    /// The function `name`, with the code that `code` generates on first use.
    /// The code does not call the function, which is registered after it.
    pub(super) fn function_once(
        &mut self,
        name: &EcoString,
        code: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        if let Some(id) = self.find_function(name) {
            return id;
        }
        let id = code(self);
        self.register_function(name, id);
        id
    }

    pub(super) fn generate_functions(&mut self) {
        for function in &self.program.module.definitions.functions {
            if !function.publicity.is_public() {
                // Private functions are compiled by each use.
                continue;
            }
            if self.session.is_some() && !is_main_function(function) {
                // Only `main` is called by the host.
                continue;
            }
            if !function.implementations.supports(Target::WebAssembly) {
                // An external of another target, or a function that calls
                // one. Without target support enforced, the analyser lets it
                // through, and no code of this target calls it.
                continue;
            }
            let base_name: EcoString = function_name(function).into();
            let mut type_ = function_type(function);
            let generic = is_generic_type(&type_);
            if generic {
                if !function.arguments.is_empty() {
                    // Other generic functions are compiled by each use.
                    continue;
                }
                type_ = if self.session.is_some() {
                    // As `Once` has the value with the variables left open.
                    open_type(function)
                } else {
                    // The host calls the functions without arguments, like
                    // `main` and the tests, so they are exported with their
                    // type variables as `Nil`, like a generic result of a
                    // `panic`.
                    Monomorphizer::with_variables_bound(&type_, &type_::nil()).type_(&type_)
                };
            }
            let module = &self.program.module.name;
            let id = if function.external_webassembly.is_some() {
                self.function_external(function, module, &type_)
            } else {
                self.function(function, module, &type_, !generic)
            };
            if generic || function.external_webassembly.is_some() {
                self.export_public(&base_name, id);
            }
            if is_main_function(function) {
                self.entry = Some(self.entry(id, &type_));
            }
        }
    }

    /// The id of the function `target` used with type `type_`.
    pub(super) fn function_static_target(
        &mut self,
        target: StaticTarget<'_>,
        type_: &Arc<Type>,
    ) -> FunctionId {
        match target {
            StaticTarget::Function { module, name } => self.function_named(module, name, type_),
            StaticTarget::Constructor(name) => self.function_constructor_named(name, type_),
        }
    }

    /// The function of the constructor `name` used with type `type_`, the one
    /// of its values when it has no fields.
    pub(super) fn function_constructor_named(
        &mut self,
        name: &str,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let return_ = type_.return_type().unwrap_or_else(|| type_.clone());
        let index = self.constructor_index(&return_, name);
        self.function_variant_constructor(&return_, index)
    }

    pub(super) fn allocate_placeholder_function(
        &mut self,
        name: &str,
        params: &[ValType],
        results: &[ValType],
    ) -> FunctionId {
        let mut fb = FunctionBuilder::new(&mut self.wasm_module.types, params, results);
        let _ = fb.func_body().unreachable();
        let id = fb.finish(vec![], &mut self.wasm_module.funcs);
        self.wasm_module.funcs.get_mut(id).name = Some(name.to_string());
        id
    }

    /// Runs `generate` with `context` in place of the current one.
    pub(super) fn in_function<T>(
        &mut self,
        context: FunctionContext,
        generate: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let previous = std::mem::replace(&mut self.context, context);
        let result = generate(self);
        self.context = previous;
        result
    }

    /// Generates the function `name` with the code `function`, which uses
    /// `captures`. With `closure`, it is the code of a closure: its first param
    /// is the closure, and the captures are read from its environment. Without
    /// it, the captures are the first params. `shown_name` is the name in the
    /// lines of the calls, see `lines`.
    pub(super) fn code_function(
        &mut self,
        name: &EcoString,
        shown_name: EcoString,
        function: &FunctionCode<'_>,
        closure: Option<ClosureType>,
        captures: &[Capture],
    ) -> FunctionId {
        let &FunctionCode {
            location,
            type_,
            arguments,
            body,
        } = function;
        let (gleam_params, return_) = type_.fn_types().expect("function type");
        let captures_val_types =
            self.val_types(captures.iter().map(|capture| capture.type_.clone()));
        let first_params = match &closure {
            Some(closure) => vec![val_type_ref(closure.type_id)],
            None => captures_val_types.clone(),
        };
        let params = first_params
            .iter()
            .copied()
            .chain(self.val_types(gleam_params))
            .collect_vec();
        let results = self.val_types(iter::once(return_.clone()));
        let id = self.allocate_placeholder_function(name, &params, &results);
        self.register_function(name, id);
        if self.error.is_some() {
            // The code is not used, see `val_type`.
            return id;
        }
        let local_names = std::mem::take(&mut self.context.local_names);
        let (param_ids, mut scope) = self.params(arguments);
        let first_locals = self.wasm_locals(&first_params);
        let all_param_ids = first_locals.iter().chain(&param_ids).copied().collect_vec();
        let mut code = Function::new(self, name, &all_param_ids, &results);
        let counts_stack_depth = self.counts_stack_depth();
        if counts_stack_depth {
            code.count_stack_depth(self.stack_depth().depth);
        }
        code.record_call_lines(self);
        let mut instructions = code.extend_instructions(self);
        let captures_locals = match (closure, first_locals.as_slice()) {
            (None, captures_locals) => captures_locals.to_vec(),
            (Some(closure), [closure_local]) => {
                // Copy the captures from the environment to their locals
                let captures_locals = self.wasm_locals(&captures_val_types);
                self.push_environment_values(&mut instructions, &closure, *closure_local, captures);
                for local in captures_locals.iter().rev() {
                    let _ = instructions.local_set(*local);
                }
                captures_locals
            }
            (Some(_), _) => panic!("the code of a closure has one param before its own"),
        };
        // No capture has the name of a param, which would hide it.
        for (capture, local) in captures.iter().zip(captures_locals) {
            scope = scope.insert_local(capture.name.clone(), local);
            self.wasm_module.locals.get_mut(local).name = Some(capture.name.to_string());
        }
        let line = self.set_call_line(None);
        if counts_stack_depth {
            self.enter_stack_depth(&mut instructions, &scope, location.start);
        }
        self.count_for_interrupt(&mut instructions);
        self.statements(&mut instructions, &scope, body, true);
        self.restore_call_line(line);
        let _ = instructions.leave_stack_depth();
        self.record_return(id, &return_, body);

        self.context.local_names = local_names;
        let real_id = code.finish(self);
        replace_function_body(&mut self.wasm_module, id, real_id);
        self.record_call_lines_function(id, shown_name);
        id
    }

    /// The function `function` of the module `module` used with type `type_`.
    fn function(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
        export: bool,
    ) -> FunctionId {
        let base_name = self.base_name(module, function_name(function));
        let name = instance_name(&base_name, function, type_);
        if let Some(id) = self.find_function(&name) {
            return id;
        }
        if let Some(id) = self.function_of_first_program(function, module, &name) {
            return id;
        }
        if let Some(id) = self.function_computed_once(function, module, type_, &name) {
            return id;
        }
        let specialization = self.specializations.allocate();
        let id = self.code_instance(
            function,
            module,
            type_,
            &name,
            specialization,
            HashMap::new(),
        );
        if export {
            self.export_public(&name, id);
        }
        id
    }

    /// Generates the function `name`, which is `function` of the module
    /// `module` used with type `type_`, for the arguments `known_arguments`.
    pub(super) fn code_instance(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        type_: &Arc<Type>,
        name: &EcoString,
        specialization: SpecializationId,
        known_arguments: HashMap<SrcSpan, Known>,
    ) -> FunctionId {
        let generic_type = function_type(function);
        let mut mono = if is_generic_type(&generic_type) {
            Monomorphizer::with_bound(&generic_type, type_)
        } else {
            Monomorphizer::new()
        }
        .with_ints(self.module_ints(module));
        let variables = Variables::of(&function.arguments, &function.body);
        self.bind_pattern_variables(&mut mono, &variables, module);
        let context = FunctionContext {
            module: module.clone(),
            name: function_name(function).clone(),
            specialization,
            local_functions: collect_local_functions(&variables, &mono),
            known_arguments,
            local_names: HashMap::new(),
        };
        let function = mono.function(function);
        self.in_function(context, |s| {
            let code = FunctionCode {
                location: function.location,
                type_: &function_type(&function),
                arguments: &function.arguments,
                body: &function.body,
            };
            s.code_function(name, function_name(&function).clone(), &code, None, &[])
        })
    }

    /// Binds the type variables of the variables of a function used with a
    /// single type (see `Monomorphizer::bind_pattern_variables`), and records
    /// an error for a variable used with different types. `module` is the
    /// module of the function.
    pub(super) fn bind_pattern_variables(
        &mut self,
        mono: &mut Monomorphizer,
        variables: &Variables<'_>,
        module: &EcoString,
    ) {
        mono.bind_pattern_variables(variables);
        if let Some(reference) = mono.conflicting_reference(variables) {
            self.record_error(|_| Error::GenericLocalVariable {
                module: module.clone(),
                location: reference.location,
                name: reference.name.clone(),
            });
        }
    }

    /// The function `name` of the module `module` used with type `type_`.
    pub(super) fn function_named(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let function = self.program.function(module, name);
        if function.external_webassembly.is_some() {
            return self.function_external(function, module, type_);
        }
        let is_main = *module == self.program.module.name;
        let export = is_main && function.publicity.is_public();
        self.function(function, module, type_, export)
    }

    /// The name in the WebAssembly module of the function `name` of the module
    /// `module`, which is qualified when it is not in the main one.
    pub(super) fn base_name(&self, module: &EcoString, name: &EcoString) -> EcoString {
        if *module == self.program.module.name {
            name.clone()
        } else {
            ecow::eco_format!("{module}.{name}")
        }
    }

    /// Returns the function `fun` statically names, if any, so a call to it
    /// can be emitted as a direct `call` instead of a `call_ref` on a
    /// function reference.
    pub(super) fn static_callee(&mut self, fun: &TypedExpr) -> Option<FunctionId> {
        // Local functions take their captures, see `local_function_of`
        let target = static_target(fun)?;
        Some(self.function_static_target(target, &fun.type_()))
    }
}

/// Replace the body (kind/name) of `dest` with the body of `src`, then
/// delete `src`. Used to honour pre-allocated FunctionIds for recursive
/// references when building functions and types.
pub(super) fn replace_function_body(
    module: &mut walrus::Module,
    dest: FunctionId,
    src: FunctionId,
) {
    let dest_ty = module.funcs.get(dest).ty();
    let signature = |id| {
        let type_ = module.types.get(module.funcs.get(id).ty());
        (type_.params(), type_.results())
    };
    debug_assert_eq!(
        signature(src),
        signature(dest),
        "the body of {:?}",
        module.funcs.get(dest).name
    );
    let placeholder = walrus::FunctionKind::Uninitialized(dest_ty);
    let src_kind = std::mem::replace(&mut module.funcs.get_mut(src).kind, placeholder);
    let src_name = module.funcs.get_mut(src).name.take();
    module.funcs.get_mut(dest).kind = src_kind;
    if let Some(name) = src_name {
        module.funcs.get_mut(dest).name = Some(name);
    }
    module.funcs.delete(src);
}

/// The type of `function` with its variables left open.
pub(super) fn open_type(function: &TypedFunction) -> Arc<Type> {
    Monomorphizer::new().type_(&function_type(function))
}

fn is_main_function(function: &TypedFunction) -> bool {
    function.name.as_ref().is_some_and(|(_, name)| name == MAIN) && function.arguments.is_empty()
}

/// The name in the WebAssembly module of `function`, whose `Generator::base_name`
/// is `base_name`, used with type `type_`.
pub(super) fn instance_name(
    base_name: &EcoString,
    function: &TypedFunction,
    type_: &Arc<Type>,
) -> EcoString {
    if is_generic_type(&function_type(function)) {
        mangle(base_name, type_)
    } else {
        base_name.clone()
    }
}

pub(super) fn mangle(name: &EcoString, type_: &Arc<Type>) -> EcoString {
    let type_name = qualified_type_name(type_);
    // Only the name of a function type starts with `fn(`.
    match type_name.strip_prefix("fn(") {
        Some(signature) => ecow::eco_format!("{name}({signature}"),
        None => ecow::eco_format!("{name}::{}", type_name.replace(" ", "")),
    }
}

/// The name of the constructor `constructor`, written as `name`: an imported
/// constructor can be written with an alias.
pub(super) fn constructor_name<'a>(
    name: &'a EcoString,
    constructor: &'a ValueConstructor,
) -> &'a EcoString {
    match &constructor.variant {
        ValueConstructorVariant::Record { name, .. } => name,
        ValueConstructorVariant::LocalVariable { .. }
        | ValueConstructorVariant::ModuleConstant { .. }
        | ValueConstructorVariant::ModuleFn { .. } => name,
    }
}

/// What the expression `fun` statically names, following constant aliases.
pub(super) fn static_target(fun: &TypedExpr) -> Option<StaticTarget<'_>> {
    if let TypedExpr::Var { constructor, .. } = fun {
        variant_target(&constructor.variant)
    } else if let TypedExpr::ModuleSelect {
        constructor,
        module_name,
        label,
        ..
    } = fun
    {
        match constructor {
            ModuleValueConstructor::Fn { .. } => Some(StaticTarget::Function {
                module: module_name,
                name: label,
            }),
            ModuleValueConstructor::Record { name, .. } => Some(StaticTarget::Constructor(name)),
            ModuleValueConstructor::Constant { literal, .. } => constant_target(literal),
        }
    } else {
        None
    }
}

/// What the constant `constant` statically names, following constant aliases.
pub(super) fn constant_target(constant: &TypedConstant) -> Option<StaticTarget<'_>> {
    match constant {
        Constant::Var {
            constructor: Some(constructor),
            ..
        } => variant_target(&constructor.variant),
        Constant::Record {
            name,
            arguments: None,
            record_constructor,
            ..
        } => Some(StaticTarget::Constructor(record_constant_name(
            name,
            record_constructor.as_deref(),
        ))),
        Constant::Int { .. }
        | Constant::Float { .. }
        | Constant::String { .. }
        | Constant::Tuple { .. }
        | Constant::List { .. }
        | Constant::Record { .. }
        | Constant::RecordUpdate { .. }
        | Constant::BitArray { .. }
        | Constant::Var { .. }
        | Constant::BinaryOperator { .. }
        | Constant::Invalid { .. }
        | Constant::Todo { .. } => None,
    }
}

/// What a value with the variant `variant` statically names. A local
/// variable names nothing statically.
fn variant_target(variant: &ValueConstructorVariant) -> Option<StaticTarget<'_>> {
    match variant {
        ValueConstructorVariant::ModuleFn { module, name, .. } => {
            Some(StaticTarget::Function { module, name })
        }
        ValueConstructorVariant::Record { name, .. } => Some(StaticTarget::Constructor(name)),
        ValueConstructorVariant::ModuleConstant { literal, .. } => constant_target(literal),
        ValueConstructorVariant::LocalVariable { .. } => None,
    }
}

pub(super) fn function_type(function: &TypedFunction) -> Arc<Type> {
    Type::Fn {
        arguments: function_params_types(function),
        return_: function.return_type.clone(),
    }
    .into()
}

pub(super) fn function_params_types(function: &TypedFunction) -> Vec<Arc<Type>> {
    function
        .arguments
        .iter()
        .map(|arg| arg.type_.clone())
        .collect()
}

pub(super) fn function_name(function: &TypedFunction) -> &EcoString {
    &function.name.as_ref().expect("function to have a name").1
}
