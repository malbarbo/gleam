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

impl<'a> Generator<'a> {
    /// Names the function `id` in `functions`. Two functions with the same
    /// name would be two functions where the program has one.
    pub(super) fn register_function(&mut self, name: EcoString, id: FunctionId) {
        let previous = self.functions.insert(name.clone(), id);
        assert!(previous.is_none(), "two functions have the name {name}");
    }

    pub(super) fn find_function(&self, name: &str) -> Option<FunctionId> {
        self.functions.get(name).copied()
    }

    pub(super) fn functions(&mut self) {
        for function in &self.program.module.definitions.functions {
            if !function.publicity.is_public() {
                // Private functions are compiled by each use.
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
                // The host calls the functions without arguments, like `main`
                // and the tests, so they are exported with their type
                // variables as `Nil`, like a generic result of a `panic`.
                type_ = Monomorphizer::with_variables_bound(&type_, &type_::nil()).type_(&type_);
            }
            let module = &self.program.module.name;
            let id = if function.external_webassembly.is_some() {
                self.function_external(function, module, &type_)
            } else if generic {
                self.function_generic(function, module, &type_, false, base_name.clone())
            } else {
                self.function(function, module, true, base_name.clone())
            };
            if generic || function.external_webassembly.is_some() {
                let _ = self.wasm_module.exports.add(&base_name, id);
            }
            if is_main_funtion(function) {
                self.main = Some(id);
                self.main_start = self.main_start(id, &type_);
            }
        }
    }

    /// The id of the function `target` used with type `type_`.
    pub(super) fn static_target_id(
        &mut self,
        target: StaticTarget<'_>,
        type_: &Arc<Type>,
    ) -> FunctionId {
        match target {
            StaticTarget::Function { module, name } => self.function_named(module, name, type_),
            StaticTarget::Constructor(name) => self.constructor_function(name, type_),
        }
    }

    /// The function of the constructor `name` used with type `type_`, the one
    /// of its values when it has no fields.
    pub(super) fn constructor_function(
        &mut self,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let (params, return_) = type_.fn_types().unwrap_or_else(|| (vec![], type_.clone()));
        let (module, _, _) = return_
            .named_type_information()
            .expect("the type of a constructor");
        let variant = self.variant_expect(module, name.clone());
        self.variant_constructor(params, return_, variant)
    }

    pub(super) fn allocate_specialization(&mut self) -> u32 {
        self.next_specialization += 1;
        self.next_specialization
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

    /// Generates `function`, of the module `module`.
    pub(super) fn _function(
        &mut self,
        function: TypedFunction,
        module: &EcoString,
        name: EcoString,
        specialization: u32,
        local_functions: HashMap<SrcSpan, Rc<LocalFunction>>,
        known_arguments: HashMap<SrcSpan, Known>,
    ) -> FunctionId {
        let params = self.val_types(function_params_types(&function));
        let results = self.val_types(iter::once(function.return_type.clone()));
        let index = self.allocate_placeholder_function(&name, &params, &results);
        self.register_function(name.clone(), index);
        if self.error.is_some() {
            // The code is not used, see `val_type`.
            return index;
        }
        let saved_module_name = std::mem::replace(&mut self.current_module_name, module.clone());
        let saved_local_functions = std::mem::replace(&mut self.local_functions, local_functions);
        let saved_specialization = std::mem::replace(&mut self.specialization, specialization);
        let saved_known_arguments =
            std::mem::replace(&mut self.specializations.known_arguments, known_arguments);
        let saved_function_name = std::mem::replace(
            &mut self.current_function_name,
            function_name(&function).clone(),
        );
        let locals = Locals::new(self, &function.arguments, &function.body);
        let param_ids = locals.param_ids();
        let mut code = Function::new(self, &name, &param_ids, &results);
        let counts_stack_depth = self.counts_stack_depth();
        if counts_stack_depth {
            code.count_stack_depth(self.stack_depth().0);
        }
        let mut instructions = code.extend_instructions(self);
        let scope = Scope::default().with_params(&function.arguments, &param_ids);
        let line = self.set_call_line(None);
        if counts_stack_depth {
            self.enter_stack_depth(
                &mut instructions,
                &locals,
                scope.clone(),
                function.location.start,
            );
        }
        self.statements(&mut instructions, scope, &locals, &function.body, true);
        self.restore_call_line(line);
        let _ = instructions.leave_stack_depth();
        self.record_return(index, &function.return_type, &function.body);
        self.local_functions = saved_local_functions;
        self.specialization = saved_specialization;
        self.specializations.known_arguments = saved_known_arguments;
        self.current_function_name = saved_function_name;
        let _ = instructions.end();

        for (local_id, lname) in locals.names() {
            self.wasm_module.locals.get_mut(local_id).name = Some(lname.to_string());
        }
        let real_id = code.finish(self);
        replace_function_body(&mut self.wasm_module, index, real_id);
        self.record_call_lines_function(index, function_name(&function).clone());
        self.current_module_name = saved_module_name;
        index
    }

    fn function(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        export: bool,
        base_name: EcoString,
    ) -> FunctionId {
        if let Some(id) = self.find_function(&base_name) {
            return id;
        }
        let specialization = self.allocate_specialization();
        let mut mono = Monomorphizer::new();
        let variables = Variables::of(&function.arguments, &function.body);
        self.bind_pattern_variables(&mut mono, &variables, module);
        let local_functions = collect_local_functions(&variables, specialization, &mono);
        // Resolve Generic type vars (from inner lambdas) to Nil for valid WASM types.
        let function = mono.function(function);
        let id = self._function(
            function,
            module,
            base_name.clone(),
            specialization,
            local_functions,
            HashMap::new(),
        );
        if export {
            let _ = self.wasm_module.exports.add(&base_name, id);
        }
        id
    }

    fn function_generic(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        required_type: &Arc<Type>,
        export: bool,
        base_name: EcoString,
    ) -> FunctionId {
        let name = mangle(&base_name, required_type);
        if let Some(id) = self.find_function(&name) {
            return id;
        }
        let specialization = self.allocate_specialization();
        let mut mono = Monomorphizer::with_bound(&function_type(function), required_type);
        let variables = Variables::of(&function.arguments, &function.body);
        self.bind_pattern_variables(&mut mono, &variables, module);
        let local_functions = collect_local_functions(&variables, specialization, &mono);
        let function = mono.function(function);
        let id = self._function(
            function,
            module,
            name.clone(),
            specialization,
            local_functions,
            HashMap::new(),
        );
        if export {
            let _ = self.wasm_module.exports.add(&name, id);
        }
        id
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
        if self.error.is_none()
            && let Some(reference) = mono.conflicting_reference(variables)
        {
            self.error = Some(Error::GenericLocalVariable {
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
        let base_name = self.base_name(module, name);
        if is_generic_type(&function_type(function)) {
            self.function_generic(function, module, type_, export, base_name)
        } else {
            self.function(function, module, export, base_name)
        }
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
        Some(self.static_target_id(target, &fun.type_()))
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
    let placeholder = walrus::FunctionKind::Uninitialized(dest_ty);
    let src_kind = std::mem::replace(&mut module.funcs.get_mut(src).kind, placeholder);
    let src_name = module.funcs.get_mut(src).name.take();
    module.funcs.get_mut(dest).kind = src_kind;
    if let Some(name) = src_name {
        module.funcs.get_mut(dest).name = Some(name);
    }
    module.funcs.delete(src);
}

fn is_main_funtion(function: &TypedFunction) -> bool {
    function
        .name
        .as_ref()
        .map(|name| name.1 == MAIN)
        .unwrap_or(false)
        && function.arguments.is_empty()
}

pub(super) fn mangle(name: &EcoString, type_: &Arc<Type>) -> EcoString {
    let type_name = qualified_type_name(type_);
    if type_.fn_types().is_some() {
        name.clone() + &type_name[2..]
    } else {
        name.clone() + "::" + type_name.replace(" ", "")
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
            record_constructor,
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
