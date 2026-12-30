// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The text of an `Int` in a base from 2 to 36, with each `int` and each
//! `string`. `integers.rs` has the large numbers.

use super::{TEST_PACKAGE, run_wasm_in, run_wasm_js_with_config, wasm_config};
use crate::config::{WasmFloat, WasmInt, WasmIntOverflow, WebAssemblyConfig};

/// Runs `src` with `int`, with each `int_overflow` and each `string`.
#[track_caller]
fn run_ok(int: WasmInt, src: &str) {
    for int_overflow in [WasmIntOverflow::Wrap, WasmIntOverflow::Fail] {
        let config = WebAssemblyConfig {
            int_overflow,
            ..wasm_config(int, WasmFloat::F64)
        };
        let results = [
            run_wasm_in(TEST_PACKAGE, src, vec![], config.clone()),
            run_wasm_js_with_config(src, vec![], config, &[]),
        ];
        for result in results {
            assert!(result.status.success(), "{}", result.stderr);
        }
    }
}

const TO_BASE_STRING: &str = r#"
@external(webassembly, "builtins", "int_to_base_string")
fn to_base_string(number: Int, base: Int) -> String
"#;

const TEXTS: &str = r#"
  let assert "0" = to_base_string(0, 2)
  let assert "0" = to_base_string(0, 10)
  let assert "Z" = to_base_string(35, 36)
  let assert "-10" = to_base_string(-36, 36)
  let assert "9A" = to_base_string(154, 16)
  let assert "1111111111111111111111111111111" = to_base_string(2_147_483_647, 2)
  let assert "-10000000000000000000000000000000" =
    to_base_string(-2_147_483_648, 2)
  let assert "-2147483648" = to_base_string(-2_147_483_648, 10)
  let assert "-ZIK0ZK" = to_base_string(-2_147_483_648, 36)
  // As a value.
  let text = to_base_string
  let assert "-1F" = text(-31, 16)
"#;

const TEXTS_OF_64_BITS: &str = r#"
  let assert "777777777777777777777" = to_base_string(9_223_372_036_854_775_807, 8)
  let assert "-9223372036854775808" =
    to_base_string(-9_223_372_036_854_775_808, 10)
  let assert "-1000000000000000000000000000000000000000000000000000000000000000" =
    to_base_string(-9_223_372_036_854_775_808, 2)
  let assert "-1Y2P0IJ32E8E8" = to_base_string(-9_223_372_036_854_775_808, 36)
"#;

#[test]
fn to_base_string() {
    run_ok(
        WasmInt::I32,
        &format!("{TO_BASE_STRING}pub fn main() {{{TEXTS}}}"),
    );
}

#[test]
fn to_base_string_of_64_bits() {
    let src = format!("{TO_BASE_STRING}pub fn main() {{{TEXTS}{TEXTS_OF_64_BITS}}}");
    run_ok(WasmInt::I64, &src);
    run_ok(WasmInt::Big, &src);
}
