// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The external functions: the module that each one names, the check of its
//! type, and the function that implements it.
//!
//! A table has the functions that the standard library and the runtime may
//! declare as `@external(webassembly, "builtins", name)`, and who implements
//! each one. The name says nothing about it, so a function can move between Rust, Gleam
//! and the compiler without a change in the ones that declare it.

use std::sync::LazyLock;

use strum::IntoEnumIterator;

use super::*;

/// The module of the imports of WASI.
const WASI_MODULE: &str = "wasi_snapshot_preview1";

pub(super) const BUILTINS_MODULE: &str = "builtins";

/// What the module of an `@external(webassembly, module, name)` of a function
/// is, which decides how the function is compiled.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExternalModule {
    /// `"builtins"`, the functions of the compiler and of the runtime.
    Builtins,
    /// A JavaScript module, whose functions receive and return the values of
    /// the JavaScript target, see `host`.
    JavaScript,
    /// A module that whoever instantiates the program provides, like WASI,
    /// whose functions receive and return wasm values.
    Environment,
    /// Any other name, like `./ffi.cjs` or `node:fs`.
    Invalid,
}

impl ExternalModule {
    /// The kind of the module `module` of an external of the package
    /// `package`. Only the runtime reaches `gleam:js`, the JavaScript
    /// module that `host.mjs` provides for the conversions.
    pub fn of(module: &str, package: &str) -> ExternalModule {
        if module == BUILTINS_MODULE {
            ExternalModule::Builtins
        } else if module.ends_with(".mjs")
            || module.ends_with(".js")
            || (module == host::GLEAM_JS && package == RUNTIME_PACKAGE)
        {
            ExternalModule::JavaScript
        } else if is_environment_module(module) {
            ExternalModule::Environment
        } else {
            ExternalModule::Invalid
        }
    }
}

/// Who implements a function of the module `"builtins"`.
#[derive(Debug, Clone, Copy)]
pub(super) enum Implementation {
    /// The public function of the runtime written in Gleam with the name.
    Runtime,
    /// The function of `builtins-wasm` with the name, whose values are
    /// converted by glue, see `glue`.
    Rust,
    /// The function of `builtins-wasm` with the name, which takes and returns
    /// only external types of numbers, and is called without glue.
    RustNumbers,
    /// Code that the compiler generates for the type that the function is
    /// used with.
    Inspect,
    Hash,
    DynamicCast,
    FailureCatch,
    StackOverflowTry,
    Array(ArrayFunction),
    /// Code that the compiler generates, the same for every use.
    Compiler(BuiltinFunctionExternal),
}

impl Implementation {
    /// Who implements the function `name`, if there is one.
    pub(super) fn of(name: &str) -> Option<Implementation> {
        IMPLEMENTATIONS.get(name).copied()
    }
}

static IMPLEMENTATIONS: LazyLock<HashMap<&'static str, Implementation>> = LazyLock::new(|| {
    let mut implementations = HashMap::new();
    for (name, implementation) in implementations_list() {
        let previous = implementations.insert(name, implementation);
        assert!(previous.is_none(), "two builtins named {name}");
    }
    implementations
});

fn implementations_list() -> impl Iterator<Item = (&'static str, Implementation)> {
    let all = |names: &'static [&'static str], implementation| {
        names.iter().map(move |name| (*name, implementation))
    };
    let array_functions = ArrayFunction::all()
        .iter()
        .map(|function| (function.name(), Implementation::Array(*function)));
    let compiler = BuiltinFunctionExternal::iter()
        .map(|builtin| (builtin.name(), Implementation::Compiler(builtin)));
    let implementations = all(RUNTIME, Implementation::Runtime)
        .chain(all(RUST, Implementation::Rust))
        .chain(all(RUST_NUMBERS, Implementation::RustNumbers))
        .chain([
            (INSPECT, Implementation::Inspect),
            (HASH, Implementation::Hash),
            (DYNAMIC_CAST, Implementation::DynamicCast),
            (FAILURE_CATCH, Implementation::FailureCatch),
            (STACK_OVERFLOW_TRY, Implementation::StackOverflowTry),
        ])
        .chain(array_functions)
        .chain(compiler);
    #[cfg(test)]
    let implementations = implementations.chain(all(RUNTIME_TESTED, Implementation::Runtime));
    implementations
}

/// The names of the functions of the module `"builtins"`, sorted.
pub fn builtin_function_names() -> Vec<EcoString> {
    IMPLEMENTATIONS
        .keys()
        .map(|name| (*name).into())
        .sorted()
        .collect()
}

const RUNTIME: &[&str] = &[
    "asserted_view",
    "bit_array_bit_size",
    "bit_array_byte_at",
    "bit_array_compare",
    "bit_array_concat",
    "bit_array_slice",
    "bit_array_to_string",
    "dict_combine",
    "dict_delete",
    "dict_filter",
    "dict_fold",
    "dict_get",
    "dict_identity",
    "dict_insert",
    "dict_map_values",
    "dict_new",
    "dict_size",
    "dynamic_array",
    "dynamic_decode_dict",
    "dynamic_index",
    "dynamic_inspect",
    "dynamic_view",
    "failure_view",
    "memory_read_bits",
    "memory_write_bits",
    "string_tree_byte_size",
    "string_tree_concat",
    "string_tree_from_string",
    "string_tree_to_string",
];

/// Functions of the runtime that only its tests declare.
#[cfg(test)]
const RUNTIME_TESTED: &[&str] = &[
    "dict_check_invariants",
    "dict_delete_with_hash",
    "dict_get_with_hash",
    "dict_insert_with_hash",
];

const RUST: &[&str] = &[
    "float_atan2",
    "float_cos",
    "float_exponential",
    "float_hypot",
    "float_logarithm",
    "float_parse",
    "float_power",
    "float_random",
    "float_sin",
    "float_to_string",
    "grapheme_break",
    "int_to_string",
    "io_print",
    "string_length",
    "string_lowercase",
    "string_uppercase",
];

const RUST_NUMBERS: &[&str] = &["arena_alloc", "arena_base", "arena_mark", "arena_release"];

impl<'a> Generator<'a> {
    pub(super) fn functions_external(&mut self) -> Result<(), Error> {
        let mut available: HashMap<EcoString, (Vec<ValType>, Vec<ValType>)> = HashMap::new();
        let func_info: Vec<(EcoString, FunctionId, Vec<ValType>, Vec<ValType>)> = self
            .linker
            .exports()
            .map(|(name, id, params, results)| (name.into(), id, params.to_vec(), results.to_vec()))
            .collect();
        for (name, id, params, results) in func_info {
            let _ = self.rust_functions.insert(name.clone(), id);
            let _ = available.insert(name, (params, results));
        }

        // Validate external function signatures
        self.validate_externals(&available)
    }

    fn validate_externals(
        &mut self,
        available: &HashMap<EcoString, (Vec<ValType>, Vec<ValType>)>,
    ) -> Result<(), Error> {
        let functions: Vec<_> = self.module.definitions.functions.iter().collect();
        for function in functions {
            if let Some((module, name, location)) = &function.external_webassembly {
                if module == WASI_MODULE {
                    self.validate_wasi_external(function, name, *location)?;
                    continue;
                }
                if module != BUILTINS_MODULE {
                    // A function of the host or of the environment.
                    continue;
                }
                if !reaches_builtins(&self.module.type_info.package) {
                    return Err(Error::ExternalOutsideStdlib {
                        location: function.location,
                    });
                }
                self.validate_builtin(function, name, available)?;
            }
        }
        Ok(())
    }

    /// A function of WASI that builtins-wasm imports too has to have the
    /// same signature, or the host could not provide both.
    fn validate_wasi_external(
        &mut self,
        function: &TypedFunction,
        name: &EcoString,
        location: SrcSpan,
    ) -> Result<(), Error> {
        let Some((params, results)) = self.linker.import_type(WASI_MODULE, name).cloned() else {
            return Ok(());
        };
        let (got_params, got_results) =
            self.environment_signature(&function_params_types(function), &function.return_type);
        if (&got_params, &got_results) == (&params, &results) {
            return Ok(());
        }
        let signature = |params: &[ValType], results: &[ValType]| -> EcoString {
            ecow::eco_format!(
                "({}) -> ({})",
                params.iter().map(|p| format!("{p:?}")).join(", "),
                results.iter().map(|r| format!("{r:?}")).join(", "),
            )
        };
        Err(Error::WrongWasiFunctionSignature {
            location,
            name: name.clone(),
            expected: signature(&params, &results),
            got: signature(&got_params, &got_results),
        })
    }

    /// Checks that the external `function` of the module `"builtins"` exists
    /// and has the type of its implementation.
    fn validate_builtin(
        &mut self,
        function: &TypedFunction,
        name: &EcoString,
        available: &HashMap<EcoString, (Vec<ValType>, Vec<ValType>)>,
    ) -> Result<(), Error> {
        let wrong_signature = |expected: &str| Error::WrongBuiltinFunctionSignature {
            location: function.location,
            name: name.clone(),
            expected: expected.into(),
            got: self.type_pretty_name(&function_type(function)),
        };
        // `fn(a) -> b`, whatever `b` is.
        let takes_any = match function.arguments.as_slice() {
            [argument] => is_generic_type(&argument.type_),
            _ => false,
        };
        let unknown = || Error::UnknownBuiltinFunction {
            location: function.location,
            name: name.clone(),
        };
        let (is_valid, expected) = match Implementation::of(name).ok_or_else(unknown)? {
            Implementation::Runtime => {
                let (_, runtime_function) = self.runtime_function(name);
                return self.validate_runtime_external(function, name, runtime_function);
            }
            Implementation::Rust => return self.validate_rust_external(function, name, available),
            Implementation::RustNumbers => {
                return self.validate_rust_numbers_external(function, name, available);
            }
            Implementation::Array(array_function) => {
                if self.module.type_info.package != RUNTIME_PACKAGE {
                    return Err(unknown());
                }
                return self.validate_array_external(function, name, array_function);
            }
            Implementation::Compiler(builtin) => {
                return self.validate_builtin_external(function, name, builtin);
            }
            Implementation::Inspect => (
                takes_any && function.return_type.is_string(),
                "fn(a) -> String",
            ),
            Implementation::Hash => (takes_any && function.return_type.is_int(), "fn(a) -> Int"),
            Implementation::DynamicCast => {
                let dynamic = self.runtime_named_type(DYNAMIC_MODULE, "Dynamic", vec![]);
                (
                    takes_any && self.represent(&function.return_type).same_as(&dynamic),
                    "fn(a) -> Dynamic",
                )
            }
            Implementation::FailureCatch => (
                run_error_type(function)
                    .is_some_and(|error| self.represent(&error).same_as(&self.failure_type())),
                "fn(fn() -> a) -> Result(a, Failure)",
            ),
            Implementation::StackOverflowTry => (
                run_error_type(function).is_some_and(|error| error.is_nil()),
                "fn(fn() -> a) -> Result(a, Nil)",
            ),
        };
        if is_valid {
            Ok(())
        } else {
            Err(wrong_signature(expected))
        }
    }

    /// Checks that the type of the external `function` is the type of
    /// `builtin`.
    fn validate_builtin_external(
        &self,
        function: &TypedFunction,
        name: &EcoString,
        builtin: BuiltinFunctionExternal,
    ) -> Result<(), Error> {
        let (params, result) = builtin.type_();
        let types = function
            .arguments
            .iter()
            .map(|arg| &arg.type_)
            .chain(iter::once(&function.return_type));
        let is_valid = function.arguments.len() == params.len()
            && params
                .iter()
                .chain(iter::once(&result))
                .zip(types)
                .all(|(expected, type_)| match expected {
                    // `BitArray` is `Bits` in the runtime
                    BuiltinType::Gleam(expected) => {
                        self.represent(expected).same_as(&self.represent(type_))
                    }
                    BuiltinType::External(name) => {
                        self.external_val_type(type_)
                            == self.wasm_external(name).map(|(val_type, _)| val_type)
                    }
                });
        if is_valid {
            return Ok(());
        }
        let show = |type_: &BuiltinType| match type_ {
            BuiltinType::Gleam(type_) => self.type_pretty_name(type_),
            BuiltinType::External(name) => (*name).into(),
        };
        Err(Error::WrongBuiltinFunctionSignature {
            location: function.location,
            name: name.clone(),
            expected: format!(
                "fn({}) -> {}",
                params.iter().map(show).join(", "),
                show(&result)
            )
            .into(),
            got: self.type_pretty_name(&function_type(function)),
        })
    }

    /// Checks that the type of the external `function` is an instance of
    /// the type of the function of the runtime that implements it, once its
    /// external types are replaced by their representation.
    fn validate_runtime_external(
        &self,
        function: &TypedFunction,
        name: &EcoString,
        runtime_function: &TypedFunction,
    ) -> Result<(), Error> {
        let external = self.represent(&function_type(function));
        let runtime = function_type(runtime_function);
        if is_instance(&runtime, &external, &mut HashMap::new()) {
            Ok(())
        } else {
            Err(Error::WrongBuiltinFunctionSignature {
                location: function.location,
                name: name.clone(),
                expected: self.type_pretty_name(&runtime),
                got: self.type_pretty_name(&function_type(function)),
            })
        }
    }

    /// Checks that the external `function` takes and returns the wasm numbers
    /// that the function of builtins-wasm does, or returns `Nil` when that
    /// function has no result.
    fn validate_rust_numbers_external(
        &mut self,
        function: &TypedFunction,
        name: &EcoString,
        available: &HashMap<EcoString, (Vec<ValType>, Vec<ValType>)>,
    ) -> Result<(), Error> {
        let (params, results) = available.get(name).expect("a function of builtins-wasm");
        let arguments = function
            .arguments
            .iter()
            .map(|argument| argument.type_.clone())
            .collect_vec();
        let return_ = &function.return_type;
        let is_external = arguments.iter().all(|type_| self.is_external_type(type_))
            && (return_.is_nil() || self.is_external_type(return_));
        if is_external
            && self.environment_signature(&arguments, return_) == (params.clone(), results.clone())
        {
            return Ok(());
        }
        Err(Error::WrongBuiltinFunctionSignature {
            location: function.location,
            name: name.clone(),
            expected: wasm_signature(params, results),
            got: self.type_pretty_name(&function_type(function)),
        })
    }

    fn validate_rust_external(
        &self,
        function: &TypedFunction,
        name: &EcoString,
        available: &HashMap<EcoString, (Vec<ValType>, Vec<ValType>)>,
    ) -> Result<(), Error> {
        let params = function
            .arguments
            .iter()
            .map(|arg| arg.type_.clone())
            .collect_vec();
        let Some(expected) = rust_signature(&params, &function.return_type) else {
            return Err(Error::UnsupportedFeature {
                location: function.location,
                feature: format!(
                    "the type {} in a Rust builtin",
                    self.type_pretty_name(&function_type(function))
                )
                .into(),
            });
        };
        let Some(got) = available.get(name) else {
            return Err(Error::UnknownBuiltinFunction {
                location: function.location,
                name: name.clone(),
            });
        };
        if &expected != got {
            return Err(Error::WrongBuiltinFunctionSignature {
                location: function.location,
                name: name.clone(),
                expected: wasm_signature(&got.0, &got.1),
                got: wasm_signature(&expected.0, &expected.1),
            });
        }
        Ok(())
    }

    /// The function that implements the external `function` of the module
    /// `module`, used with type `required_type`.
    pub(super) fn function_external(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        required_type: &Arc<Type>,
    ) -> Id {
        let (external_module, fname, _) = function
            .external_webassembly
            .as_ref()
            .expect("an external function");
        match ExternalModule::of(external_module, self.module_package(module)) {
            ExternalModule::Builtins => {}
            ExternalModule::JavaScript => {
                return self.function_host(external_module, fname, module, required_type);
            }
            ExternalModule::Environment => {
                return self.function_environment(external_module, fname, function);
            }
            ExternalModule::Invalid => {
                panic!("the analyser to reject the module {external_module}")
            }
        }
        let implementation = Implementation::of(fname).expect("a validated external function");
        match implementation {
            Implementation::Runtime => {
                let (runtime_module, _) = self.runtime_function(fname);
                self.function_runtime(&runtime_module, fname, required_type)
            }
            Implementation::Rust => self.function_rust(fname, &function_type(function)),
            Implementation::RustNumbers => {
                self.function_rust_numbers(fname, &function_type(function))
            }
            Implementation::Inspect => {
                // The runtime shows a value with its own text, see `inspect` of
                // `dynamic`.
                if let Some(hook) = self.inspect.clone()
                    && self.module_package(module) != RUNTIME_PACKAGE
                {
                    return self.function_inspect_hook(required_type, hook);
                }
                self.function_inspect(required_type)
            }
            Implementation::Hash => self.function_hash_external(required_type),
            Implementation::DynamicCast => self.function_dynamic_cast_external(required_type),
            Implementation::FailureCatch => {
                self.function_failure_catch(function, module, required_type)
            }
            Implementation::StackOverflowTry => self.function_stack_overflow_try(required_type),
            Implementation::Array(array_function) => {
                self.function_array_external(array_function, required_type)
            }
            Implementation::Compiler(builtin) => {
                if matches!(
                    builtin,
                    BuiltinFunctionExternal::FloatTruncate | BuiltinFunctionExternal::FloatRound
                ) && self.int_overflow == WasmIntOverflow::Fail
                    && self.module_package(module) != RUNTIME_PACKAGE
                {
                    return self.function_checked_float_to_int(builtin, function, module);
                }
                // Created on first use, also for externals declared in
                // imported modules.
                Id::func(fname.clone(), self.get_function_builtin_external(builtin))
            }
        }
    }

    /// The function `name` of the host module `host_module`, declared in
    /// the module `module`, used with type `type_`. It is imported for each
    /// type it is used with, see `host.rs`.
    fn function_host(
        &mut self,
        host_module: &EcoString,
        name: &EcoString,
        module: &EcoString,
        type_: &Arc<Type>,
    ) -> Id {
        self.calls_host |= self.module_package(module) != RUNTIME_PACKAGE;
        let host_module = self.host_module_path(host_module, module);
        let import_name = mangle(&ecow::eco_format!("{host_module}#{name}"), type_);
        if let Some(id) = self.find_global(&import_name) {
            return id;
        }
        let index = self.function_host_call(&host_module, name, type_);
        self.add_function_to_globals(import_name, index)
    }
}

/// The type of a wasm function as a message shows it, `fn(I32) -> Nil`.
fn wasm_signature(params: &[ValType], results: &[ValType]) -> EcoString {
    let names = |types: &[ValType]| types.iter().map(|type_| format!("{type_:?}")).join(", ");
    let result = if results.is_empty() {
        "Nil".into()
    } else {
        names(results)
    };
    ecow::eco_format!("fn({}) -> {result}", names(params))
}

/// Whether the modules of `package` may declare external functions and types
/// of the builtins: the standard library and the runtime, which build on them
/// the API of programs.
pub(super) fn reaches_builtins(package: &str) -> bool {
    package == STDLIB_PACKAGE_NAME || package == RUNTIME_PACKAGE
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The names of the table that `is_implemented` refuses.
    fn missing(
        is_kind: fn(Implementation) -> bool,
        is_implemented: impl Fn(&str) -> bool,
    ) -> Vec<&'static str> {
        implementations_list()
            .filter(|(name, implementation)| is_kind(*implementation) && !is_implemented(name))
            .map(|(name, _)| name)
            .collect()
    }

    #[test]
    fn the_runtime_has_its_functions() {
        let runtime = runtime::modules();
        let is_public = |name: &str| {
            runtime
                .iter()
                .flat_map(|module| &module.module.definitions.functions)
                .any(|function| {
                    function_name(function) == name && function.publicity.is_importable()
                })
        };
        let is_kind = |kind| matches!(kind, Implementation::Runtime);
        assert_eq!(missing(is_kind, is_public), Vec::<&str>::new());
    }

    #[test]
    fn builtins_wasm_has_its_functions() {
        let mut module = walrus::Module::default();
        let linker = link::Linker::new(&mut module);
        let is_exported = |name: &str| linker.exports().any(|(export, _, _, _)| export == name);
        let is_kind = |kind| matches!(kind, Implementation::Rust | Implementation::RustNumbers);
        assert_eq!(missing(is_kind, is_exported), Vec::<&str>::new());
    }

    /// `ABI.md` lists the functions in the first column of its tables. Only the
    /// generated code calls the ones whose name starts with `_`, and
    /// `cabi_realloc`, a name of the component model.
    #[test]
    fn the_abi_lists_the_functions() {
        let abi = include_str!("../../../builtins-wasm/ABI.md");
        let is_function = |name: &str| {
            name != "cabi_realloc"
                && name.starts_with(|c: char| c.is_ascii_lowercase())
                && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
        };
        let listed: Vec<&str> = abi
            .lines()
            .filter_map(|line| line.strip_prefix("| `")?.split(" | ").next())
            .flat_map(|cell| cell.split('`'))
            .filter(|name| is_function(name))
            .sorted()
            .collect();
        let names: Vec<&str> = implementations_list()
            .map(|(name, _)| name)
            .filter(|name| !RUNTIME_TESTED.contains(name))
            .sorted()
            .collect();
        assert_eq!(listed, names);
    }
}
