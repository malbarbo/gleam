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
    Catch,
    Try,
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
            (CATCH, Implementation::Catch),
            (TRY, Implementation::Try),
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
    "bit_array_base16_decode",
    "bit_array_base16_encode",
    "bit_array_base64_decode",
    "bit_array_base64_encode",
    "bit_array_base64_url_decode",
    "bit_array_base64_url_encode",
    "bit_array_bit_size",
    "bit_array_byte_at",
    "bit_array_byte_size",
    "bit_array_compare",
    "bit_array_concat",
    "bit_array_from_string",
    "bit_array_inspect",
    "bit_array_is_utf8",
    "bit_array_pad_to_bytes",
    "bit_array_slice",
    "bit_array_starts_with",
    "bit_array_to_string",
    "dict_combine",
    "dict_delete",
    "dict_drop",
    "dict_filter",
    "dict_fold",
    "dict_from_list",
    "dict_get",
    "dict_has_key",
    "dict_identity",
    "dict_insert",
    "dict_keys",
    "dict_map_values",
    "dict_merge",
    "dict_new",
    "dict_size",
    "dict_take",
    "dict_to_list",
    "dict_transient_delete",
    "dict_transient_insert",
    "dict_transient_update_with",
    "dict_values",
    "dynamic_array",
    "dynamic_bit_array",
    "dynamic_bool",
    "dynamic_classify",
    "dynamic_decode_bit_array",
    "dynamic_decode_dict",
    "dynamic_decode_float",
    "dynamic_decode_int",
    "dynamic_decode_list_items",
    "dynamic_decode_string",
    "dynamic_dict",
    "dynamic_float",
    "dynamic_index",
    "dynamic_inspect",
    "dynamic_int",
    "dynamic_is_null",
    "dynamic_list",
    "dynamic_string",
    "dynamic_view",
    "memory_read_bits",
    "memory_write_bits",
    "string_contains",
    "string_crop",
    "string_replace",
    "string_split",
    "string_split_once",
    "string_tree_append",
    "string_tree_byte_size",
    "string_tree_concat",
    "string_tree_from_string",
    "string_tree_from_strings",
    "string_tree_is_empty",
    "string_tree_is_equal",
    "string_tree_lowercase",
    "string_tree_replace",
    "string_tree_reverse",
    "string_tree_split",
    "string_tree_to_string",
    "string_tree_uppercase",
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
    "float_sqrt",
    "float_to_string",
    "grapheme_break",
    "int_base_parse",
    "int_parse",
    "int_to_base_string",
    "int_to_string",
    "io_print",
    "io_print_error",
    "io_println",
    "io_println_error",
    "string_drop_end",
    "string_drop_start",
    "string_first",
    "string_from_utf_codepoints",
    "string_inspect",
    "string_last",
    "string_length",
    "string_lowercase",
    "string_reverse",
    "string_slice",
    "string_to_graphemes",
    "string_to_utf_codepoints",
    "string_trim",
    "string_trim_end",
    "string_trim_start",
    "string_uppercase",
    "uri_parse_query",
    "uri_percent_decode",
    "uri_percent_encode",
];

const RUST_NUMBERS: &[&str] = &[
    "_arena_alloc",
    "_arena_base",
    "_arena_mark",
    "_heap_base",
    "_memory_load_i64",
    "_memory_load_u32",
    "_memory_release",
    "_memory_store_i64",
    "_memory_store_u32",
];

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
}
