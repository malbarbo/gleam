// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The text of an `Int` in a base from 2 to 36, and its parse, with each `int` and each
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

const PARSE: &str = r#"
@external(webassembly, "builtins", "int_parse")
fn parse(string: String, base: Int) -> Result(Int, Nil)
"#;

const PARSES: &str = r#"
  let assert Ok(0) = parse("0", 10)
  let assert Ok(0) = parse("-0", 10)
  let assert Ok(0) = parse("00000000000000000000", 10)
  let assert Ok(0) = parse("-00000000000000000000", 7)
  let assert Ok(12) = parse("+0000000000000000000012", 10)
  let assert Ok(-12) = parse("-12", 10)
  let assert Ok(1295) = parse("zZ", 36)
  let assert Ok(-255) = parse("-000000000000000000fF", 16)
  let assert Ok(2_147_483_647) = parse("2147483647", 10)
  let assert Ok(-2_147_483_648) = parse("-2147483648", 10)
  let assert Ok(-2_147_483_648) =
    parse("-10000000000000000000000000000000", 2)
  let assert Ok(2_147_483_647) = parse("zik0zj", 36)
  let assert Ok(-2_147_483_648) = parse("-ZIK0ZK", 36)

  let assert Error(Nil) = parse("", 10)
  let assert Error(Nil) = parse("-", 10)
  let assert Error(Nil) = parse("+", 36)
  let assert Error(Nil) = parse("--1", 10)
  let assert Error(Nil) = parse("+-1", 10)
  let assert Error(Nil) = parse(" 1", 10)
  let assert Error(Nil) = parse("1_0", 10)
  let assert Error(Nil) = parse("\u{0661}", 10)
  let assert Error(Nil) = parse("2", 2)
  let assert Error(Nil) = parse("1a", 10)
  // The characters next to the digits and to the letters.
  let assert Error(Nil) = parse("/", 36)
  let assert Error(Nil) = parse(":", 36)
  let assert Error(Nil) = parse("@", 36)
  let assert Error(Nil) = parse("[", 36)
  let assert Error(Nil) = parse("`", 36)
  let assert Error(Nil) = parse("{", 36)
  // As a value.
  let int = parse
  let assert Ok(31) = int("1F", 16)
"#;

/// Past the limits of 32 bits.
const TOO_LARGE_FOR_32_BITS: &str = r#"
  let assert Error(Nil) = parse("2147483648", 10)
  let assert Error(Nil) = parse("-2147483649", 10)
  let assert Error(Nil) = parse("21474836470", 10)
  let assert Error(Nil) = parse("4294967296", 10)
  let assert Error(Nil) = parse("4294967297", 10)
  let assert Error(Nil) = parse("ZIK0ZK", 36)
  let assert Error(Nil) = parse("-ZIK0ZL", 36)
  let assert Error(Nil) = parse("10000000000000000000000000000000", 2)
  let assert Error(Nil) = parse("-18446744073709551616", 10)
"#;

const PARSES_OF_64_BITS: &str = r#"
  let assert Ok(2_147_483_648) = parse("2147483648", 10)
  let assert Ok(4_738_381_338_321_616_895) = parse("ZZZZZZZZZZZZ", 36)
  let assert Ok(9_223_372_036_854_775_807) = parse("9223372036854775807", 10)
  let assert Ok(-9_223_372_036_854_775_808) = parse("-9223372036854775808", 10)
  let assert Ok(9_223_372_036_854_775_807) = parse("1Y2P0IJ32E8E7", 36)
  let assert Ok(-9_223_372_036_854_775_808) = parse("-1Y2P0IJ32E8E8", 36)
"#;

const TOO_LARGE_FOR_64_BITS: &str = r#"
  let assert Error(Nil) = parse("9223372036854775808", 10)
  let assert Error(Nil) = parse("-9223372036854775809", 10)
  let assert Error(Nil) = parse("92233720368547758070", 10)
  let assert Error(Nil) = parse("18446744073709551617", 10)
  let assert Error(Nil) = parse("1Y2P0IJ32E8E8", 36)
  let assert Error(Nil) = parse("-1Y2P0IJ32E8E9", 36)
"#;

#[test]
fn parse() {
    run_ok(
        WasmInt::I32,
        &format!("{PARSE}pub fn main() {{{PARSES}{TOO_LARGE_FOR_32_BITS}}}"),
    );
}

#[test]
fn parse_of_64_bits() {
    let parses = format!("{PARSE}pub fn main() {{{PARSES}{PARSES_OF_64_BITS}");
    run_ok(WasmInt::I64, &format!("{parses}{TOO_LARGE_FOR_64_BITS}}}"));
    run_ok(WasmInt::Big, &format!("{parses}}}"));
}
