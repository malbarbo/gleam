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
    /// The same, or, for an `Int` of any size, the function `big` of
    /// `runtime/integer.gleam`, whose type has an `Integer` for each `Int`
    /// that is a number.
    RuntimeOfInt {
        big: &'static str,
    },
    /// The function of `builtins-wasm` with the name, whose values are
    /// converted by glue, see `glue`.
    Rust,
    /// Code that the compiler generates for the type that the function is
    /// used with.
    Inspect,
    Hash,
    DynamicCast,
    DynamicUnsafeCast,
    FailureCatch,
    StackOverflowTry,
    Array(ArrayFunction),
    /// Code that the compiler generates, the same for every use.
    Compiler(CompilerBuiltin),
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
    let compiler =
        CompilerBuiltin::iter().map(|builtin| (builtin.name(), Implementation::Compiler(builtin)));
    let of_int = RUNTIME_OF_INT
        .iter()
        .map(|(name, big)| (*name, Implementation::RuntimeOfInt { big }));
    let implementations = all(RUNTIME, Implementation::Runtime)
        .chain(of_int)
        .chain(all(RUST, Implementation::Rust))
        .chain([
            (INSPECT, Implementation::Inspect),
            (HASH, Implementation::Hash),
            (DYNAMIC_CAST, Implementation::DynamicCast),
            (DYNAMIC_UNSAFE_CAST, Implementation::DynamicUnsafeCast),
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

/// Functions of the runtime that depend on the `Int` of the program, and the ones
/// of `runtime/integer.gleam` for one of any size.
const RUNTIME_OF_INT: &[(&str, &str)] = &[
    ("int_parse", "integer_parse"),
    ("int_to_base_string", "integer_to_base_string"),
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
    "arena_alloc",
    "arena_base",
    "arena_mark",
    "arena_release",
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

impl<'a> Generator<'a> {
    /// Checks the external functions of the main module.
    pub(super) fn validate_externals(&mut self) -> Result<(), Error> {
        for function in &self.program.module.definitions.functions {
            if let Some((module, name, location)) = &function.external_webassembly {
                if module == WASI_MODULE {
                    self.validate_wasi_external(function, name, *location)?;
                    continue;
                }
                if module != BUILTINS_MODULE {
                    // A function of the host or of the environment.
                    continue;
                }
                if !reaches_builtins(&self.program.module.type_info.package) {
                    return Err(Error::ExternalOutsideStdlib {
                        module: self.program.module.name.clone(),
                        location: function.location,
                    });
                }
                self.validate_builtin(function, name)?;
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
        let Some(expected) = link::import_type(WASI_MODULE, name) else {
            return Ok(());
        };
        let got =
            self.environment_signature(&function_params_types(function), &function.return_type);
        if got == *expected {
            return Ok(());
        }
        Err(Error::WrongWasiFunctionSignature {
            location,
            name: name.clone(),
            expected: wasm_signature(expected),
            got: wasm_signature(&got),
        })
    }

    /// Checks that the external `function` of the module `"builtins"` exists
    /// and has the type of its implementation.
    fn validate_builtin(
        &mut self,
        function: &TypedFunction,
        name: &EcoString,
    ) -> Result<(), Error> {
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
            Implementation::Runtime | Implementation::RuntimeOfInt { .. } => {
                let (_, runtime_function) = self.program.runtime_function(name);
                return self.validate_runtime_external(function, name, runtime_function);
            }
            Implementation::Rust => return self.validate_rust_external(function, name),
            Implementation::Array(array_function) => {
                if !self.program.is_runtime(&self.program.module.name) {
                    return Err(unknown());
                }
                return self.validate_array_external(function, name, array_function);
            }
            Implementation::Compiler(builtin)
                if builtin.is_of_runtime()
                    && !self.program.is_runtime(&self.program.module.name) =>
            {
                return Err(unknown());
            }
            Implementation::Compiler(builtin) => {
                return self.validate_builtin_external(function, name, builtin);
            }
            Implementation::Inspect => (
                takes_any && function.return_type.is_string(),
                "fn(a) -> String",
            ),
            Implementation::Hash => (takes_any && function.return_type.is_int(), "fn(a) -> Int"),
            Implementation::DynamicCast => (
                takes_any
                    && self
                        .represent(&function.return_type)
                        .same_as(&dynamic_type()),
                "fn(a) -> Dynamic",
            ),
            Implementation::DynamicUnsafeCast => (
                match function.arguments.as_slice() {
                    [argument] => self.represent(&argument.type_).same_as(&dynamic_type()),
                    _ => false,
                } && is_generic_type(&function.return_type),
                "fn(Dynamic) -> a",
            ),
            Implementation::FailureCatch => (
                run_error_type(function)
                    .is_some_and(|error| self.represent(&error).same_as(&failure_type())),
                "fn(fn() -> a) -> Result(a, Failure)",
            ),
            Implementation::StackOverflowTry => (
                run_error_type(function).is_some_and(|error| error.is_nil()),
                "fn(fn() -> a) -> Result(a, Nil)",
            ),
        };
        self.check_signature(function, name, is_valid, || expected.into())
    }

    /// The error of the external `function`, with the name `name`, when its type
    /// is not valid for its implementation, whose type is `expected`.
    pub(super) fn check_signature(
        &self,
        function: &TypedFunction,
        name: &EcoString,
        is_valid: bool,
        expected: impl FnOnce() -> EcoString,
    ) -> Result<(), Error> {
        if is_valid {
            return Ok(());
        }
        Err(Error::WrongBuiltinFunctionSignature {
            location: function.location,
            name: name.clone(),
            expected: expected(),
            got: self.type_pretty_name(&function_type(function)),
        })
    }

    /// Checks that the type of the external `function` is the type of
    /// `builtin`.
    fn validate_builtin_external(
        &self,
        function: &TypedFunction,
        name: &EcoString,
        builtin: CompilerBuiltin,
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
                    BuiltinType::Integer => is_integer(type_),
                    BuiltinType::External(external) => {
                        self.external_val_type(type_)
                            == Some(self.wasm_external_val_type(*external))
                    }
                });
        let show = |type_: &BuiltinType| match type_ {
            BuiltinType::Gleam(type_) => self.type_pretty_name(type_),
            BuiltinType::Integer => "Integer".into(),
            BuiltinType::External(external) => external.name().into(),
        };
        self.check_signature(function, name, is_valid, || {
            let params = params.iter().map(show).join(", ");
            ecow::eco_format!("fn({params}) -> {}", show(&result))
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
        // Another module of the runtime declares it as the runtime does.
        let runtime = if self.program.is_runtime(&self.program.module.name) {
            function_type(runtime_function)
        } else {
            declared_type(&self.runtime_ints(), runtime_function)
        };
        let is_valid = is_instance(&runtime, &external, &mut HashMap::new());
        self.check_signature(function, name, is_valid, || self.type_pretty_name(&runtime))
    }

    fn validate_rust_external(
        &self,
        function: &TypedFunction,
        name: &EcoString,
    ) -> Result<(), Error> {
        let params = function_params_types(function);
        let Some(declared) = self.rust_signature(&params, &function.return_type) else {
            return Err(Error::UnsupportedFeature {
                location: function.location,
                feature: format!(
                    "the type {} in a Rust builtin",
                    self.type_pretty_name(&function_type(function))
                )
                .into(),
            });
        };
        let Some(exported) = self.linker.export_type(name) else {
            return Err(Error::UnknownBuiltinFunction {
                location: function.location,
                name: name.clone(),
            });
        };
        if declared != *exported {
            return Err(Error::WrongBuiltinFunctionSignature {
                location: function.location,
                name: name.clone(),
                expected: wasm_signature(exported),
                got: wasm_signature(&declared),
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
    ) -> FunctionId {
        let (external_module, fname, _) = function
            .external_webassembly
            .as_ref()
            .expect("an external function");
        match ExternalModule::of(external_module, self.program.module_package(module)) {
            // `validate_externals` checks the ones of the main module only. The
            // standard library is checked when it is compiled.
            ExternalModule::Builtins => {
                if !reaches_builtins(self.program.module_package(module))
                    && self.validate_builtin(function, fname).is_err()
                {
                    self.record_error(|_| Error::ExternalOutsideStdlib {
                        module: module.clone(),
                        location: function.location,
                    });
                    return self.allocate_placeholder_function(fname, &[], &[]);
                }
            }
            ExternalModule::JavaScript => {
                return self.function_host(external_module, fname, module, required_type);
            }
            ExternalModule::Environment => {
                return self.function_environment(external_module, fname, function, module);
            }
            ExternalModule::Invalid => {
                panic!("the analyser to reject the module {external_module}")
            }
        }
        let implementation = Implementation::of(fname).expect("a validated external function");
        let in_runtime = self.program.is_runtime(module);
        if !in_runtime
            && self.base.program_int == ProgramInt::Big
            && let Some(id) = self.function_integer_builtin(
                fname,
                &implementation,
                function,
                module,
                required_type,
            )
        {
            return id;
        }
        match implementation {
            Implementation::Runtime | Implementation::RuntimeOfInt { .. } => {
                let (runtime_module, _) = self.program.runtime_function(fname);
                if in_runtime {
                    self.function_runtime_external(&runtime_module, fname, required_type)
                } else {
                    self.function_runtime_declared(&runtime_module, fname, required_type)
                }
            }
            Implementation::Rust => {
                let type_ = function_type(function);
                match self.module_ints(module) {
                    Some(ints) => self.function_rust_glue(fname, &ints.type_(&type_)),
                    None => self.function_rust_glue(fname, &type_),
                }
            }
            Implementation::Inspect => {
                // The runtime shows a value with its own text, see `inspect` of
                // `dynamic`.
                if let Some(hook) = &self.program.hooks.inspect
                    && !in_runtime
                {
                    return self.function_inspect_hook(required_type, hook);
                }
                self.function_inspect(required_type)
            }
            Implementation::Hash => {
                self.function_hash_external(required_type, self.module_int(module))
            }
            Implementation::DynamicCast => self.function_dynamic_cast_external(required_type),
            Implementation::DynamicUnsafeCast => {
                self.function_dynamic_unsafe_cast_external(function, module, required_type)
            }
            Implementation::FailureCatch => {
                self.function_failure_catch(function, module, required_type)
            }
            Implementation::StackOverflowTry => self.function_stack_overflow_try(required_type),
            Implementation::Array(array_function) => {
                self.function_array_external(array_function, required_type)
            }
            Implementation::Compiler(builtin) => {
                if builtin.is_of_int() && !in_runtime {
                    let ProgramInt::Machine(int) = self.base.program_int else {
                        unreachable!("{} is of `function_integer_builtin`", builtin.name())
                    };
                    if matches!(
                        builtin,
                        CompilerBuiltin::FloatTruncate | CompilerBuiltin::FloatRound
                    ) && self.config.int_overflow == WasmIntOverflow::Fail
                    {
                        let declaration = Declaration { function, module };
                        return self.function_checked_float_to_int(builtin, declaration, int);
                    }
                    return self.function_builtin_of(builtin, int);
                }
                // Created on first use, also for externals declared in
                // imported modules.
                if in_runtime {
                    self.function_compiler_builtin(builtin)
                } else {
                    self.function_builtin_declared(builtin)
                }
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
    ) -> FunctionId {
        self.calls_host |= !self.program.is_runtime(module);
        let host_module = self.host_module_path(host_module, module);
        let import_name = mangle(&ecow::eco_format!("{host_module}#{name}"), type_);
        self.function_once(&import_name, |s| {
            s.code_host_call(&host_module, name, type_)
        })
    }
}

/// The type of a wasm function as a message shows it, `fn(I32) -> Nil`.
fn wasm_signature(Signature { params, results }: &Signature) -> EcoString {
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
        let is_kind = |kind| {
            matches!(
                kind,
                Implementation::Runtime | Implementation::RuntimeOfInt { .. }
            )
        };
        assert_eq!(missing(is_kind, is_public), Vec::<&str>::new());
        for (_, big) in RUNTIME_OF_INT {
            assert!(is_public(big), "{big}");
        }
    }

    #[test]
    fn builtins_wasm_has_its_functions() {
        let mut module = walrus::Module::default();
        let linker = link::Linker::new(&mut module, None);
        let is_exported = |name: &str| linker.export_type(name).is_some();
        let is_kind = |kind| matches!(kind, Implementation::Rust);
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
