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
    /// The modules of the functions of `assert`, `check`, `echo` and `inspect`,
    /// and the modules that these import, directly or not. An `assert`, a check
    /// or an `echo` in one of them runs without its function, which it could call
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
        // Nor is the module of the functions of `check`, see `check_functions`.
        let hook_modules = [&config.assert, &config.echo, &config.inspect]
            .into_iter()
            .flatten()
            .map(|function| &function.module)
            .chain(config.check.as_ref().map(|check| &check.run))
            .map(|module| find_module(all_modules, module))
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
    if !same_hook_type(&type_, expected, &mut vec![]) {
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

/// Returns `true` if `got` is `expected`, where each type variable of one is
/// always the same type variable of the other, `false` otherwise. `pairs` has
/// the ones already seen. `same_as` would take any type for a type variable.
fn same_hook_type(got: &Arc<Type>, expected: &Arc<Type>, pairs: &mut Vec<(u64, u64)>) -> bool {
    let got = type_::collapse_links(got.clone());
    let expected = type_::collapse_links(expected.clone());
    let mut all_same = |got: &[Arc<Type>], expected: &[Arc<Type>]| {
        got.len() == expected.len()
            && got
                .iter()
                .zip(expected)
                .all(|(one, other)| same_hook_type(one, other, pairs))
    };
    match (&*got, &*expected) {
        (Type::Var { type_ }, Type::Var { type_: other }) => {
            let (Some(got), Some(expected)) = (variable_id(type_), variable_id(other)) else {
                return false;
            };
            let seen = pairs
                .iter()
                .find(|(one, other)| *one == got || *other == expected);
            match seen {
                Some(pair) => *pair == (got, expected),
                None => {
                    pairs.push((got, expected));
                    true
                }
            }
        }
        (
            Type::Fn { arguments, return_ },
            Type::Fn {
                arguments: expected_arguments,
                return_: expected_return,
            },
        ) => {
            all_same(arguments, expected_arguments)
                && same_hook_type(return_, expected_return, pairs)
        }
        (
            Type::Tuple { elements },
            Type::Tuple {
                elements: expected_elements,
            },
        ) => all_same(elements, expected_elements),
        (
            Type::Named {
                module,
                name,
                arguments,
                ..
            },
            Type::Named {
                module: expected_module,
                name: expected_name,
                arguments: expected_arguments,
                ..
            },
        ) => {
            module == expected_module
                && name == expected_name
                && all_same(arguments, expected_arguments)
        }
        _ => false,
    }
}

/// The id of a type variable, which has none when it is another type.
fn variable_id(variable: &RefCell<TypeVar>) -> Option<u64> {
    match &*variable.borrow() {
        TypeVar::Unbound { id } | TypeVar::Generic { id } => Some(*id),
        TypeVar::Link { .. } => None,
    }
}
