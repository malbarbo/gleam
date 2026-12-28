// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the program that `[webassembly]` gives to the compiler,
//! such as `echo = { module, function }`, and the check of their types. The
//! `Hooks` of `runtime` are another thing: the functions of a type of the
//! runtime.

use super::*;

/// The module of `Option`, in the type of the `echo` function.
pub(super) const OPTION_MODULE: &str = "gleam/option";

/// The module of `Dynamic` in the standard library, in the types of the
/// `echo` and `inspect` functions.
const DYNAMIC_STDLIB_MODULE: &str = "gleam/dynamic";

/// The functions that `[webassembly]` names, except the one of `assert`, see
/// `asserts`.
#[derive(Debug)]
pub(super) struct HookFunctions {
    /// The function that each `echo` calls, see `expression_echo_hook`.
    pub(super) echo: Option<HookFunction>,
    /// The function that `string.inspect` calls, see `function_inspect_hook`.
    pub(super) inspect: Option<HookFunction>,
    /// The function that `_start` calls with `main`, see `generate_command_start`.
    pub(super) start: Option<HookFunction>,
    /// The modules of the functions of `assert`, `echo` and `inspect`, and
    /// the modules that these import, directly or not. An `assert` or an
    /// `echo` in one of them runs without its function, which it could call
    /// again without end, directly or through another of these functions.
    pub(super) hook_imports: HashSet<EcoString>,
}

impl HookFunctions {
    pub(super) fn new(
        config: &WebAssemblyConfig,
        all_modules: &HashMap<EcoString, &TypedModule>,
    ) -> Result<Self, Error> {
        let echo = hook(
            "echo",
            config.echo.as_ref(),
            all_modules,
            &echo_function_type(),
        )?;
        let inspect = hook(
            "inspect",
            config.inspect.as_ref(),
            all_modules,
            &inspect_function_type(),
        )?;
        let start = hook(
            "start",
            config.start.as_ref(),
            all_modules,
            &start_function_type(),
        )?;
        // The function of `assert` is checked before, see `assert_function`.
        let hook_modules = [&config.assert, &config.echo, &config.inspect]
            .into_iter()
            .flatten()
            .map(|function| find_module(all_modules, &function.module))
            .collect();
        let hook_imports = imported_modules(hook_modules, all_modules)
            .into_iter()
            .map(|module| module.name.clone())
            .collect();
        Ok(HookFunctions {
            echo,
            inspect,
            start,
            hook_imports,
        })
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = &HookFunction> {
        [&self.echo, &self.inspect, &self.start]
            .into_iter()
            .flatten()
    }
}

/// The function of `echo`, `inspect` or `start = { module, function }`.
#[derive(Debug)]
pub(super) struct HookFunction {
    pub(super) module: EcoString,
    pub(super) name: EcoString,
    pub(super) type_: Arc<Type>,
}

/// The type `name` of the module `module` of the standard library.
fn stdlib_type(module: &str, name: &str, arguments: Vec<Arc<Type>>) -> Arc<Type> {
    Arc::new(Type::Named {
        publicity: Publicity::Public,
        package: STDLIB_PACKAGE_NAME.into(),
        module: module.into(),
        name: name.into(),
        arguments,
        inferred_variant: None,
    })
}

/// `fn(String, Int, Option(String), Dynamic) -> Nil`, the type of the
/// function of `echo = { module, function }`. It takes the file and the line
/// of the `echo`, its message and its value.
fn echo_function_type() -> Arc<Type> {
    type_::fn_(
        vec![
            type_::string(),
            type_::int(),
            stdlib_type(OPTION_MODULE, "Option", vec![type_::string()]),
            stdlib_type(DYNAMIC_STDLIB_MODULE, "Dynamic", vec![]),
        ],
        type_::nil(),
    )
}

/// `fn(Dynamic) -> String`, the type of the function of
/// `inspect = { module, function }`.
fn inspect_function_type() -> Arc<Type> {
    type_::fn_(
        vec![stdlib_type(DYNAMIC_STDLIB_MODULE, "Dynamic", vec![])],
        type_::string(),
    )
}

/// `fn(fn() -> a) -> Nil`, the type of the function of
/// `start = { module, function }`, where `a` is the type of the result of
/// `main`.
fn start_function_type() -> Arc<Type> {
    type_::fn_(
        vec![type_::fn_(vec![], type_::generic_var(0))],
        type_::nil(),
    )
}

/// The function of `option` of `[webassembly]`, when it has one, with its
/// type checked against `expected`.
fn hook(
    option: &str,
    hook: Option<&WasmFunction>,
    all_modules: &HashMap<EcoString, &TypedModule>,
    expected: &Arc<Type>,
) -> Result<Option<HookFunction>, Error> {
    let Some(hook) = hook else {
        return Ok(None);
    };
    let function = hook_function(option, hook, all_modules, expected)?;
    Ok(Some(HookFunction {
        module: hook.module.clone(),
        name: hook.function.clone(),
        type_: function_type(function),
    }))
}

/// The function of `option = { module, function }` of `[webassembly]`,
/// which must be public, have a WebAssembly implementation and have the type
/// `expected`.
pub(super) fn hook_function<'a>(
    option: &str,
    hook: &WasmFunction,
    all_modules: &HashMap<EcoString, &'a TypedModule>,
    expected: &Arc<Type>,
) -> Result<&'a TypedFunction, Error> {
    let Some(function) = public_function(all_modules, hook) else {
        return Err(Error::UnknownHookFunction {
            option: option.into(),
            module: hook.module.clone(),
            function: hook.function.clone(),
        });
    };
    if !function.implementations.supports(Target::WebAssembly) {
        return Err(Error::HookFunctionWithoutWebAssembly {
            option: option.into(),
            module: hook.module.clone(),
            function: hook.function.clone(),
            location: function.location,
        });
    }
    let type_ = function_type(function);
    if !same_hook_type(&type_, expected) {
        let names = &find_module(all_modules, &hook.module).names;
        return Err(Error::WrongHookFunctionSignature {
            option: option.into(),
            module: hook.module.clone(),
            function: hook.function.clone(),
            location: function.location,
            expected: type_pretty_name(names, expected),
            got: type_pretty_name(names, &type_),
        });
    }
    Ok(function)
}

/// The definition of `function`, when `all_modules` have it and it is public.
pub(super) fn public_function<'a>(
    all_modules: &HashMap<EcoString, &'a TypedModule>,
    function: &WasmFunction,
) -> Option<&'a TypedFunction> {
    all_modules
        .get(&function.module)?
        .definitions
        .functions
        .iter()
        .find(|f| function_name(f) == &function.function && f.publicity.is_importable())
}

/// Returns `true` if `got` is `expected`, where a type variable of
/// `expected` in a function type matches only a type variable, `false`
/// otherwise. `same_as` would take any type for a type variable.
fn same_hook_type(got: &Arc<Type>, expected: &Arc<Type>) -> bool {
    let got = type_::collapse_links(got.clone());
    let expected = type_::collapse_links(expected.clone());
    match (&*got, &*expected) {
        (Type::Var { .. }, Type::Var { .. }) => true,
        (
            Type::Fn { arguments, return_ },
            Type::Fn {
                arguments: expected_arguments,
                return_: expected_return,
            },
        ) => {
            arguments.len() == expected_arguments.len()
                && arguments
                    .iter()
                    .zip(expected_arguments)
                    .all(|(one, other)| same_hook_type(one, other))
                && same_hook_type(return_, expected_return)
        }
        _ => got.same_as(&expected),
    }
}
