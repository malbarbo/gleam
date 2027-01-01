// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `@external(webassembly, "builtins", ...)`: glue to the functions of
//! builtins-wasm.

use std::collections::HashSet;

use super::{run_ok, run_ok_i64};
use crate::config::{WasmFloat, WasmInt};

const RUST: &str = r#"
@external(webassembly, "builtins", "string_codeunit_slice")
fn codeunit_slice(a: String, start: Int, size: Int) -> String
@external(webassembly, "builtins", "int_to_string")
fn int_to_string(a: Int) -> String
@external(webassembly, "builtins", "float_parse")
fn float_parse(a: String) -> Result(Float, Nil)
@external(webassembly, "builtins", "float_to_string")
fn float_to_string(a: Float) -> String
@external(webassembly, "builtins", "float_power")
fn power(a: Float, b: Float) -> Float
@external(webassembly, "builtins", "string_length")
fn length(a: String) -> Int
@external(webassembly, "builtins", "string_lowercase")
fn lowercase(a: String) -> String
"#;

#[test]
fn rust_numbers() {
    run_ok(&format!(
        r#"{RUST}
pub fn main() {{
    let assert "-2147483648" = int_to_string(-2147483648)
    let assert Ok(1.5) = float_parse("1.5")
    let assert Error(Nil) = float_parse("1")
    let assert Error(Nil) = float_parse("1.0e400")
    let assert "100000.0" = float_to_string(100000.0)
    let assert "1.0e21" = float_to_string(1.0e21)
    let assert "1.5e-7" = float_to_string(1.5e-7)
    let assert "0.1" = float_to_string(0.1)
    let assert 8.0 = power(2.0, 3.0)
}}
"#
    ));
}

/// A function whose values cross as they are, as a `Float` when it is an
/// `f64`, is called without glue.
#[test]
fn rust_numbers_without_glue() {
    let wasm = super::compile_wasm(
        &format!(
            r#"{RUST}
pub fn main() {{
    power(2.0, 3.0)
}}
"#
        ),
        vec![],
    );
    let mut functions = HashSet::new();
    super::for_each_operator(&wasm, |function, _| {
        let _ = functions.insert(function.to_string());
    });
    assert!(functions.contains("main"), "{functions:?}");
    assert!(!functions.contains("float_power@glue"), "{functions:?}");
}

/// The glue of a function that takes and returns only numbers leaves the
/// arena alone, as nothing crosses through memory: it calls only the function.
#[test]
fn rust_numbers_without_the_arena() {
    let wasm = super::compile_wasm_with_config(
        &format!(
            r#"{RUST}
pub fn main() {{
    power(2.0, 3.0)
}}
"#
        ),
        vec![],
        super::wasm_config(WasmInt::I32, WasmFloat::F32),
    );
    let mut calls = 0;
    super::for_each_operator(&wasm, |function, op| {
        if function == "float_power@glue" && matches!(op, wasmparser::Operator::Call { .. }) {
            calls += 1;
        }
    });
    assert_eq!(calls, 1);
}

#[test]
fn rust_numbers_i64() {
    run_ok_i64(&format!(
        r#"{RUST}
pub fn main() {{
    let assert "2147483648" = int_to_string(2147483648)
    let assert "-9223372036854775808" = int_to_string(-9223372036854775808)
}}
"#
    ));
}

#[test]
fn rust_strings() {
    run_ok(&format!(
        r#"{RUST}
pub fn main() {{
    let assert 2 = length("e\u{{0301}}x")
    let assert "οδος" = lowercase("ΟΔΟΣ")
}}
"#
    ));
}

#[test]
fn rust_with_views() {
    run_ok(&format!(
        r#"{RUST}
pub fn main() {{
    let s = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ,abcdefghijklmnopqrstuvwxyz,0123456789abcdefghijklmnopqrstuvwxyz"
    let view = codeunit_slice(s, 10, 80)
    let assert 80 = length(view)
    let assert "abcdefghijklmnopqrstuvwxyz,abcdefghijklmnopqrstuvwxyz,0123456789abcdefghijklmnop" = lowercase(view)
}}
"#
    ));
}

/// The builtins that read the UTF-8 bytes of a string start at the offset of
/// a view.
#[test]
fn utf8_of_views() {
    run_ok(&format!(
        r#"{RUST}
@external(webassembly, "builtins", "inspect")
fn inspect(a: a) -> String
@external(webassembly, "builtins", "hash")
fn hash(a: a) -> Int

pub fn main() {{
    let s = "ABCDEFGHIJ0000000000000000000000000000000000000000000000000000000000000000000000042.5KLMNOPQRSTUVWXYZ"
    let number = codeunit_slice(s, 10, 75)
    let assert Ok(42.5) = float_parse(number)
    let assert True = hash(number) == hash("0000000000000000000000000000000000000000000000000000000000000000000000042.5")
    let s = "ABCDEFGHIJ\u{{0085}}\"abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyz"
    let view = codeunit_slice(s, 10, 80)
    let assert "\"\\u{{0085}}\\\"abcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxyzabcdefghijklmnopqrstuvwxy\"" = inspect(view)
}}
"#
    ));
}

/// A function of builtins-wasm that takes and returns only numbers is called
/// without glue, with the wasm values of the external types.
#[test]
fn rust_with_wasm_values() {
    run_ok(
        r#"
@external(webassembly, "builtins", "I32")
pub type I32

@external(webassembly, "builtins", "int_to_i32")
fn to_i32(a: Int) -> I32

@external(webassembly, "builtins", "i32_to_int")
fn to_int(a: I32) -> Int

@external(webassembly, "builtins", "arena_alloc")
fn alloc(size: I32) -> I32

@external(webassembly, "builtins", "memory_store_u32")
fn store(address: I32, value: I32) -> Nil

@external(webassembly, "builtins", "memory_load_u32")
fn load(address: I32) -> I32

pub fn main() {
  let address = alloc(to_i32(8))
  store(address, to_i32(42))
  assert to_int(load(address)) == 42
}
"#,
    );
}

#[test]
fn unused_builtins_are_removed() {
    // The Rust exports and their data are not roots of the program.
    let size = super::compile_wasm("pub fn main() { 1 }", vec![]).len();
    assert!(size < 1000, "{size} bytes");
}

#[test]
fn externals_of_imported_modules() {
    let output = super::run_wasm(
        r#"
import other

pub fn main() {
    let assert 2.0 = other.floor(2.5)
    let assert "abc" = other.lowercase("ABC")
}
"#,
        vec![(
            "other_package",
            "other",
            r#"
@external(webassembly, "builtins", "float_floor")
pub fn floor(a: Float) -> Float

@external(webassembly, "builtins", "string_lowercase")
pub fn lowercase(a: String) -> String
"#,
        )],
    );
    assert!(output.status.success(), "{}", output.stderr);
}

/// A Rust builtin can't take or return a value of a type that has no layout
/// in linear memory, also inside a `Result`.
#[test]
fn rust_builtins_with_unsupported_types() {
    for type_ in [
        "Result(Float, Color)",
        "Result(Color, Nil)",
        "Result(List(Int), Nil)",
        "List(Int)",
        "#(Int, Int)",
    ] {
        let error = super::compile_wasm_error(&format!(
            r#"
pub type Color {{
    Red
}}

@external(webassembly, "builtins", "float_parse")
fn float_parse(a: String) -> {type_}

pub fn main() {{
    float_parse("1")
}}
"#
        ));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::UnsupportedFeature { ref feature, .. }
                    if feature.contains("in a Rust builtin")
            ),
            "{type_}: {error:?}"
        );
    }
}

#[test]
fn rust_builtins_with_unsupported_params() {
    for type_ in ["List(Int)", "#(Int, Int)", "Result(Int, Nil)"] {
        let error = super::compile_wasm_error(&format!(
            r#"
@external(webassembly, "builtins", "string_length")
fn length(a: {type_}) -> Int

pub fn main() {{
    length
}}
"#
        ));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::UnsupportedFeature { ref feature, .. }
                    if feature.contains("in a Rust builtin")
            ),
            "{type_}: {error:?}"
        );
    }
}

/// The data segments of builtins-wasm, the active ones, are emitted only when
/// a function of the program reads them, which the code of the functions
/// tells.
#[test]
fn data_of_builtins_only_when_read() {
    let data = |src: &str| {
        let wasm = super::compile_wasm(src, vec![]);
        wasmparser::Parser::new(0)
            .parse_all(&wasm)
            .any(|payload| match payload {
                Ok(wasmparser::Payload::DataSection(reader)) => reader.into_iter().any(|data| {
                    matches!(data, Ok(data) if matches!(data.kind, wasmparser::DataKind::Active { .. }))
                }),
                _ => false,
            })
    };
    // A panic prints its message and exits.
    assert!(!data("pub fn main() { let assert 1 = 2 }"));
    assert!(!data(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

@external(webassembly, "builtins", "int_to_string")
fn int_to_string(n: Int) -> String

pub fn main() { inspect(#(1, "a", [True])) == int_to_string(12) }
"#
    ));
    assert!(data(&format!(
        r#"{RUST}
pub fn main() {{
    lowercase("ABC")
}}
"#
    )));
}
