// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions that the standard library and the runtime may declare as
//! `@external(webassembly, "builtins", name)`, and who implements each one.
//! The name says nothing about it, so a function can move between Rust, Gleam
//! and the compiler without a change in the ones that declare it.

use std::sync::LazyLock;

use strum::IntoEnumIterator;

use super::*;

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
    "bit_array_is_utf8",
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
