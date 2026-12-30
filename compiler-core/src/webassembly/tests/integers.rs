// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `int = "big"`: an `Int` of any size.

use super::{
    DYNAMIC, TEST_PACKAGE, WasmOutput, run_wasm_node, run_wasm_with_config, runtime::DICT,
    wasm_config,
};
use crate::config::{WasmFloat, WasmInt, WasmIntOverflow, WebAssemblyConfig};

fn config() -> WebAssemblyConfig {
    wasm_config(WasmInt::Big, WasmFloat::F64)
}

fn run(src: &str) -> WasmOutput {
    let deps = vec![
        (TEST_PACKAGE, "dict", DICT),
        (TEST_PACKAGE, "dynamic", DYNAMIC),
        (
            TEST_PACKAGE,
            "numbers",
            include_str!("integers/numbers.gleam"),
        ),
    ];
    run_wasm_with_config(src, deps, config())
}

#[track_caller]
fn run_ok(src: &str) {
    let result = run(src);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// Checks that `src` prints with `echo`, without the lines of the locations,
/// `expected`, which `integers/expected.sh` gets from Erlang.
#[track_caller]
fn assert_prints(src: &str, expected: &str) {
    let result = run(src);
    let stderr = result.stderr_without_colour();
    assert!(result.status.success(), "{stderr}");
    let printed: Vec<_> = stderr
        .lines()
        .filter(|line| !line.starts_with("src/"))
        .collect();
    let expected: Vec<_> = expected.lines().collect();
    assert_eq!(printed.len(), expected.len());
    for (printed, expected) in printed.iter().zip(&expected) {
        assert_eq!(printed, expected);
    }
}

#[test]
fn operations() {
    assert_prints(
        include_str!("integers/operations.gleam"),
        include_str!("integers/operations.txt"),
    );
}

#[test]
fn bits() {
    assert_prints(
        include_str!("integers/bits.gleam"),
        include_str!("integers/bits.txt"),
    );
}

#[test]
fn decimal() {
    assert_prints(
        include_str!("integers/decimal.gleam"),
        include_str!("integers/decimal.txt"),
    );
}

#[test]
fn bases() {
    assert_prints(
        include_str!("integers/bases.gleam"),
        include_str!("integers/bases.txt"),
    );
}

/// A wrong character in each place of the groups, and the limit, in the bases
/// that go by groups and by bits. `gleam-stdlib` tests the limit in base 10.
#[test]
fn parse_errors() {
    run_ok(&format!(
        r#"{BITS}
@external(webassembly, "builtins", "int_parse")
fn parse(string: String, base: Int) -> Result(Int, Nil)

fn repeat(string: String, count: Int) -> String {{
  case count {{
    0 -> ""
    _ -> {{
      let half = repeat(string, count / 2)
      case count % 2 {{
        0 -> half <> half
        _ -> half <> half <> string
      }}
    }}
  }}
}}

fn check(base: Int, before: Int) -> Nil {{
  let digits = repeat("1", before) <> "/" <> repeat("1", 40 - before)
  let assert Error(Nil) = parse(digits, base)
  let assert Error(Nil) = parse("-" <> digits, base)
  case before {{
    40 -> Nil
    _ -> check(base, before + 1)
  }}
}}

pub fn main() {{
  check(3, 0)
  check(8, 0)
  check(10, 0)
  check(16, 0)
  let assert Error(Nil) = parse("--11111111111111111111", 10)
  let assert Error(Nil) = parse("+-11111111111111111111", 16)

  let largest = shift_left(shift_left(1, 4_194_239) - 1, 1) + 1
  let assert True = parse(repeat("1", 4_194_240), 2) == Ok(largest)
  let assert True = parse(repeat("F", 1_048_560), 16) == Ok(largest)
  let assert True = parse("-" <> repeat("F", 1_048_560), 16) == Ok(-largest)
  let assert True = parse(repeat("7", 1_398_080), 8) == Ok(largest)
  let assert Error(Nil) = parse("1" <> repeat("0", 4_194_240), 2)
  let assert Error(Nil) = parse("1" <> repeat("0", 1_048_560), 16)
  let assert Error(Nil) = parse("1" <> repeat("0", 1_398_080), 8)
  // More than the limit in bits, and as many digits as a number that fits.
  let assert Error(Nil) = parse(repeat("V", 838_849), 32)
  let assert Ok(12) = parse(repeat("0", 4_194_240) <> "12", 10)
  let assert Error(Nil) = parse(repeat("9", 4_194_240), 10)
}}
"#
    ));
}

#[test]
fn segments() {
    assert_prints(
        include_str!("integers/segments.gleam"),
        include_str!("integers/segments.txt"),
    );
}

const BITS: &str = r#"
@external(webassembly, "builtins", "int_bitwise_and")
fn and(a: Int, b: Int) -> Int

@external(webassembly, "builtins", "int_bitwise_shift_left")
fn shift_left(a: Int, b: Int) -> Int

@external(webassembly, "builtins", "int_bitwise_shift_right")
fn shift_right(a: Int, b: Int) -> Int

@external(webassembly, "builtins", "int_to_float")
fn to_float(a: Int) -> Float

@external(webassembly, "builtins", "float_truncate")
fn truncate(a: Float) -> Int

@external(webassembly, "builtins", "float_round")
fn round(a: Float) -> Int
"#;

/// What Erlang does not answer: the amounts that it refuses, and the floats that
/// it does not have.
#[test]
fn bits_beyond_erlang() {
    run_ok(&format!(
        r#"{BITS}
pub fn main() {{
  let huge = shift_left(1, 4_000_000)
  let assert 0 = shift_right(huge, huge)
  let assert -1 = shift_right(-huge, huge)
  let assert 0 = shift_left(huge, -huge)
  let assert -1 = shift_left(-huge, -9_223_372_036_854_775_808)
  let assert 0 = shift_left(0, huge)
  let assert 0 = shift_right(0, -huge)
  let infinity = to_float(huge)
  let assert True = infinity >. 1.7976931348623157e308
  let assert True = to_float(-huge) <. -1.7976931348623157e308
  let assert 0 = truncate(infinity -. infinity)
  let assert 0 = round(infinity -. infinity)
  // The largest number of bits.
  let largest = shift_left(shift_left(1, 4_194_239) - 1, 1) + 1
  let assert 1 = shift_right(largest, 4_194_239)
  let assert True = largest > huge
}}
"#
    ));
}

/// With a `Float` of 32 bits a number is rounded once, and not to one of 64
/// bits before.
#[test]
fn to_float_32_rounds_once() {
    let config = wasm_config(WasmInt::Big, WasmFloat::F32);
    let src = format!(
        r#"{BITS}
pub fn main() {{
  // 2^100 + 2^76 + 1 is above the middle of two floats, by a bit that one of
  // 64 bits does not keep.
  let above = shift_left(1, 100) + shift_left(1, 76) + 1
  let assert True =
    truncate(to_float(above)) == shift_left(1, 100) + shift_left(1, 77)
  let assert True =
    truncate(to_float(above - 1)) == shift_left(1, 100)
  let assert True = to_float(shift_left(1, 128)) == to_float(shift_left(1, 200))
}}
"#
    );
    let result = run_wasm_with_config(&src, vec![], config);
    assert!(result.status.success(), "{}", result.stderr);
}

/// A result of more than 4194240 bits fails, and so does the integer of an
/// infinity: an operator at its line, and a function at its declaration.
#[test]
fn too_large() {
    let half = "shift_left(1, 4_194_239)";
    let largest = format!("{{ {half} - 1 + {half} }}");
    for (expression, line) in [
        (format!("{largest} + 1"), 21),
        (format!("-{largest} - 1"), 21),
        (
            "shift_left(1, 2_097_152) * shift_left(1, 2_097_152)".into(),
            21,
        ),
        (format!("and(-{largest}, -2 - {half})"), 3),
        ("shift_left(1, 4_194_240)".into(), 6),
        ("shift_left(1, shift_left(1, 70))".into(), 6),
        ("shift_right(1, -4_194_240)".into(), 9),
        ("truncate(1.0e308 *. 10.0)".into(), 15),
        ("round(-1.0e308 *. 10.0)".into(), 18),
    ] {
        let result = run(&format!("{BITS}\npub fn main() {{\n  {expression}\n}}\n"));
        assert_eq!(result.status.code(), Some(1), "{expression}");
        assert_eq!(
            result.stderr.trim_end(),
            format!("int_overflow at src/my/mod.gleam:{line}\n  Int overflow."),
            "{expression}"
        );
    }
}

/// The segment of a pattern reads an `Int` of 4194240 bits, and fails with a
/// larger one, unless it is a literal, which does not match.
#[test]
fn too_large_segment() {
    let read = |size: &str, bits: &str| {
        run(&format!(
            "
pub fn main() {{
  let size = {size}
  let bits = <<{bits}>>
  let assert False = case bits {{
    <<1:size(size)>> -> True
    _ -> False
  }}
  let assert <<n:size(size)>> = bits
  let assert True = <<n:size(size)>> == bits
}}
"
        ))
    };
    // The bits that are 0 before the first 1 do not count.
    for (size, bits) in [
        ("4_194_240", "-1:size(size)"),
        ("4_194_304", "0:64, -1:size(size - 64)"),
    ] {
        let result = read(size, bits);
        assert!(result.status.success(), "{size}: {}", result.stderr);
    }
    let result = read("4_194_241", "-1:size(size)");
    assert_eq!(result.status.code(), Some(1));
    assert_eq!(
        result.stderr.trim_end(),
        "int_overflow at src/my/mod.gleam:9\n  Int overflow."
    );
}

/// The size of a segment, or the sum of them, that is too large for an array
/// fails in an expression, and does not match in a pattern.
#[test]
fn segment_size_too_large_for_an_array() {
    let prelude = "
fn id(n: Int) { n }
fn matches(bits: BitArray, n: Int) -> Bool {
  case bits {
    <<_:8, _:size(n), _:8>> -> True
    <<_:8, _:size(n), _:size(n), _:bits>> -> True
    <<_:8, _:size(n)>> -> True
    _ -> False
  }
}
pub fn main() {
";
    for size in [
        "size(1_180_591_620_717_411_303_424)",
        "size(id(1_180_591_620_717_411_303_424))",
        "size(1_099_511_627_776)",
        "size(id(1_099_511_627_776))",
        "size(id(4_611_686_018_427_387_904))-unit(8)",
        // Only the sum is too large.
        "size(id(17_179_869_176)), 1:size(id(17_179_869_176))",
        "size(17_179_869_176), 1:size(17_179_869_176)",
    ] {
        for segments in [
            format!("<<0:{size}>>"),
            format!("<<0, <<id(1)>>:bits, 0:{size}>>"),
        ] {
            let result = run(&format!("{prelude}  {segments}\n}}\n"));
            assert_eq!(result.status.code(), Some(1), "{segments}");
            assert_eq!(
                result.stderr.trim_end(),
                "int_overflow at src/my/mod.gleam:12\n  Int overflow.",
                "{segments}"
            );
        }
    }
    // The size of a bit array is checked by the runtime.
    let result = run(&format!(
        "{prelude}  <<{{ <<id(1)>> }}:bits-size(-1_180_591_620_717_411_303_424)>>\n}}\n"
    ));
    assert_eq!(result.status.code(), Some(1), "{}", result.stderr);
    run_ok(&format!(
        "{prelude}
  let assert False = matches(<<1, 2, 3>>, 1_180_591_620_717_411_303_424)
  let assert False = matches(<<1, 2, 3>>, 9_223_372_036_854_775_807)
  let assert False = matches(<<1, 2, 3>>, -1_180_591_620_717_411_303_424)
  let assert True = matches(<<1, 2, 3>>, 8)
  let assert <<>> = <<0:size(-1_180_591_620_717_411_303_424)>>
}}
"
    ));
}

/// The JavaScript host receives the nearest number, and an integer that it gives
/// is exact, also with a `Float` of 32 bits.
#[test]
fn host_numbers() {
    let src = r#"
@external(webassembly, "./ffi.mjs", "is_power")
fn is_power(n: Int, exponent: Int) -> Bool

@external(webassembly, "./ffi.mjs", "power")
fn power(exponent: Int) -> Int

@external(webassembly, "./ffi.mjs", "same")
fn same(n: Int) -> Int

@external(webassembly, "./ffi.mjs", "number")
fn number(name: String) -> Int

pub fn main() {
  let assert 1_267_650_600_228_229_401_496_703_205_376 = power(100)
  let assert True = is_power(1_267_650_600_228_229_401_496_703_205_376, 100)
  let assert True = is_power(1_267_650_600_228_229_401_496_703_205_377, 100)
  let assert True = is_power(-power(100) * power(1000), 0) == False
  let assert True = is_power(power(1000) * power(1000), 5000)
  let assert True = same(-power(1000)) == -power(1000)
  let assert 16_777_217 = same(16_777_217)
  let assert -9_007_199_254_740_991 = same(-9_007_199_254_740_991)
  let assert -9_223_372_036_854_775_808 = same(-9_223_372_036_854_775_808)
  let assert 9_223_372_036_854_775_808 = same(9_223_372_036_854_775_807)
  let assert 0 = number("nan")
  let assert -1 = number("fraction")
  number("infinity")
}
"#;
    let ffi = r#"
export const is_power = (n, exponent) => n === 2 ** exponent;
export const power = (exponent) => 2 ** exponent;
export const same = (n) => n;
export const number = (name) =>
  ({ nan: NaN, fraction: -1.75, infinity: -Infinity })[name];
"#;
    for float in [WasmFloat::F64, WasmFloat::F32] {
        let config = wasm_config(WasmInt::Big, float);
        let result = run_wasm_node(src, vec![], config, &[("ffi.mjs", ffi)]);
        assert_eq!(result.status.code(), Some(1), "{}", result.stderr);
        assert!(
            result
                .stderr
                .contains("the host gave an infinity as an Int"),
            "{float:?}: {}",
            result.stderr
        );
    }
}

/// `==`, `hash` and a pattern rely on a number having only one form, whatever
/// operation made it.
#[test]
fn a_number_has_one_form() {
    run_ok(
        r#"
import dict

const big = 340_282_366_920_938_463_463_374_607_431_768_211_456

@external(webassembly, "builtins", "hash")
fn hash(value: a) -> Int

pub fn main() {
  check([
    0, 1, 1_073_741_823, 1_073_741_824, 1_073_741_825, 4_294_967_296,
    9_223_372_036_854_775_807, 9_223_372_036_854_775_808,
    9_223_372_036_854_775_809, 18_446_744_073_709_551_616, big,
  ])
  // The smallest one of 64 bits, by each way to it.
  let min = -9_223_372_036_854_775_808
  let assert True = same(-9_223_372_036_854_775_807 - 1, min)
  let assert True = same(-9_223_372_036_854_775_809 + 1, min)
  let assert True = same(4_294_967_296 * -2_147_483_648, min)
  let assert True = same(9_223_372_036_854_775_808 / -1, min)
  let assert True = same(-{ min }, 9_223_372_036_854_775_808)
  let assert True = same(-1_073_741_824 / -1, 1_073_741_824)
}

fn check(numbers: List(Int)) -> Nil {
  case numbers {
    [] -> Nil
    [n, ..rest] -> {
      let assert True = same({ n + big } - big, n)
      let assert True = same({ -n - big } + big, -n)
      let assert True = same(n * big / big, n)
      let assert True = same({ big * 7 + n } % { big * 7 }, n)
      let assert True = same(-{ -n }, n)
      let assert 0 = { n + big } - n - big
      let assert 1 = { n + big + 1 } - n - big
      check(rest)
    }
  }
}

/// Whether they are the same number for `==`, for `hash`, as the keys of a
/// `Dict` and in a value.
fn same(a: Int, b: Int) -> Bool {
  a == b
  && !{ a != b }
  && hash(a) == hash(b)
  && Ok(a) == Ok(b)
  && dict.get(dict.from_list([#(a, "a")]), b) == Ok("a")
  && dict.size(dict.from_list([#(a, 1), #(b, 2)])) == 1
  && dict.get(dict.from_list([#([a], 1)]), [b + 1]) == Error(Nil)
}
"#,
    );
}

/// A literal in an expression, a constant, a pattern and a guard, in each form.
#[test]
fn literals() {
    run_ok(
        r#"
const small = 7

const medium = -1_099_511_627_776

const large = 1_000_000_000_000_000_000_000

const same = large

const numbers = [small, medium, large, same]

pub fn main() {
  let assert "small" = name(7)
  let assert "medium" = name({ 0 - 1_099_511_627_775 } - 1)
  let assert "large" = name(1_000_000_000_000 * 1_000_000_000)
  let assert "negative" = name(-1_000_000_000_000 * 1_000_000_000)
  let assert "guard" = name(large + 1)
  let assert "other" = name(large + 2)
  let assert "other" = name(8)
  let assert [7, -1_099_511_627_776, 1_000_000_000_000_000_000_000, x] = numbers
  let assert True = x == large
  let assert True = medium < small && small < large
}

fn name(n: Int) -> String {
  case n {
    7 -> "small"
    -1_099_511_627_776 -> "medium"
    1_000_000_000_000_000_000_000 -> "large"
    -1_000_000_000_000_000_000_000 -> "negative"
    _ if n == large + 1 -> "guard"
    _ -> "other"
  }
}
"#,
    );
}

/// The order of a number and a small literal is computed in place.
#[test]
fn order_with_a_literal() {
    run_ok(
        r#"
pub fn main() {
  let assert #(True, True, False, False) = order(1)
  let assert #(False, True, False, True) = order(2)
  let assert #(False, False, True, True) = order(3)
  let assert #(True, True, False, False) = order(-1_099_511_627_776)
  let assert #(False, False, True, True) = order(1_099_511_627_776)
  let assert #(True, True, False, False) =
    order(-1_000_000_000_000_000_000_000)
  let assert #(False, False, True, True) =
    order(1_000_000_000_000_000_000_000)
  let assert "less" = guard(-1_000_000_000_000_000_000_000)
  let assert "less" = guard(-3)
  let assert "other" = guard(1_099_511_627_776)
  // The literal is the other operand, or is not small.
  let assert #(False, False, True, True) = order_of_literal(1)
  let assert #(False, True, False, True) = order_of_literal(2)
  let assert #(True, True, False, False) = order_of_literal(3)
  let assert #(True, True, False, False) =
    order_of_literal(1_000_000_000_000_000_000_000)
  let assert #(True, False, True, False) = equal(2)
  let assert #(False, True, False, True) = equal(3)
  let assert #(False, True, False, True) = equal(1_099_511_627_776)
  let assert True = id(3) < 1_099_511_627_776
}

fn id(n: Int) -> Int {
  n
}

fn order(n: Int) -> #(Bool, Bool, Bool, Bool) {
  #(n < 2, n <= 2, n > 2, n >= 2)
}

fn order_of_literal(n: Int) -> #(Bool, Bool, Bool, Bool) {
  #(2 < n, 2 <= n, 2 > n, 2 >= n)
}

fn equal(n: Int) -> #(Bool, Bool, Bool, Bool) {
  #(n == 2, n != 2, 2 == n, 2 != n)
}

fn guard(n: Int) -> String {
  case n {
    _ if n < -2 -> "less"
    _ -> "other"
  }
}
"#,
    );
}

/// A literal that is the only `Big` of the program is compared with its fields.
#[test]
fn literals_are_constructed() {
    run_ok(
        r#"
pub fn main() {
  let assert False = same(1_099_511_627_776, 1_099_511_627_777)
  let assert True = same(1_099_511_627_776, 1_099_511_627_776)
}

fn same(a: a, b: a) -> Bool {
  a == b
}
"#,
    );
}

#[test]
fn text() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
  let assert "-1000000000000000000000" = inspect(-1_000_000_000_000_000_000_000)
  let assert "1000000001000000000000000007" =
    inspect(1_000_000_001_000_000_000_000_000_007)
  let assert "-1073741825" = inspect(-1_073_741_824 - 1)
  let assert "charlist.from_string(\"Hi\")" = inspect([72, 105])
  // Neither is a character, though its low bits are.
  let assert "[72, 18446744073709551681]" =
    inspect([72, 18_446_744_073_709_551_681])
  let assert "[72, 4294967361]" = inspect([72, 4_294_967_361])
}
"#,
    );
}

#[test]
fn dynamic() {
    run_ok(
        r#"
import dict
import dynamic

const large = 1_000_000_000_000_000_000_000

@external(webassembly, "builtins", "unsafe_int_to_utf_codepoint")
fn codepoint(n: Int) -> UtfCodepoint

pub fn main() {
  let assert Ok(1_000_000_000_000_000_000_000) =
    dynamic.int(dynamic.cast(large))
  let assert Ok(-5) = dynamic.int(dynamic.cast(-5))
  let assert True = dynamic.cast([large]) == dynamic.cast([large * 2 / 2])
  // A codepoint is the `Int` for `==` and `hash`.
  let codepoint = dynamic.cast(codepoint(955))
  let assert True = codepoint == dynamic.cast(955)
  let assert 955 = dynamic.unsafe_cast(codepoint)
  let numbers = dict.from_list([#(dynamic.cast(955), "a")])
  let assert Ok("a") = dict.get(numbers, codepoint)
}
"#,
    );
}

/// A builtin of the runtime takes the nearest machine `Int`, and the one that
/// wraps, the low bits.
#[test]
fn adapters() {
    run_ok(
        r#"
type I32

type I64

@external(webassembly, "builtins", "int_to_i32")
fn to_i32(n: Int) -> I32

@external(webassembly, "builtins", "i32_to_int")
fn from_i32(n: I32) -> Int

@external(webassembly, "builtins", "int_to_i64")
fn to_i64(n: Int) -> I64

@external(webassembly, "builtins", "i64_to_int")
fn from_i64(n: I64) -> Int

@external(webassembly, "builtins", "i64_shift_left")
fn shift_left(n: I64, amount: Int) -> I64

@external(webassembly, "builtins", "string_codeunit_at")
fn codeunit_at(string: String, index: Int) -> Int

@external(webassembly, "builtins", "string_length")
fn length(string: String) -> Int

@external(webassembly, "builtins", "int_to_string")
fn to_string(n: Int) -> String

pub fn main() {
  let assert 98 = codeunit_at("abc", 1)
  let assert -1 = codeunit_at("abc", 18_446_744_073_709_551_617)
  let assert -1 = codeunit_at("abc", -18_446_744_073_709_551_615)
  let assert 3 = length("abc")
  let assert 5 = from_i32(to_i32(18_446_744_073_709_551_621))
  let assert -5 = from_i32(to_i32(-18_446_744_073_709_551_621))
  let assert 5 = from_i64(to_i64(18_446_744_073_709_551_621))
  let assert -9_223_372_036_854_775_808 =
    from_i64(to_i64(9_223_372_036_854_775_808))
  let assert 4 = from_i64(shift_left(to_i64(1), 18_446_744_073_709_551_618))
  let assert "18446744073709551621" = to_string(18_446_744_073_709_551_621)
  let assert "-42" = to_string(-42)
}
"#,
    );
}

/// The options of overflow change nothing: there is nothing to wrap to.
#[test]
fn int_overflow_fail() {
    let src = r#"
pub fn main() {
  let assert True = 9_223_372_036_854_775_807 + 1 == 9_223_372_036_854_775_808
  let assert True = -{ -9_223_372_036_854_775_808 } > 9_223_372_036_854_775_807
}
"#;
    let config = WebAssemblyConfig {
        int_overflow: WasmIntOverflow::Fail,
        ..config()
    };
    let result = run_wasm_with_config(src, vec![], config);
    assert!(result.status.success(), "{}", result.stderr);
}

/// The size of a segment that no machine `Int` has fails when the program runs,
/// as one from a variable does.
#[test]
fn literal_segment_size_out_of_64_bits() {
    for size in ["size(9_223_372_036_854_775_808)", "size(n)"] {
        let result = run(&format!(
            r#"
pub fn main() {{
  bits(<<1, 2>>, 9_223_372_036_854_775_808)
}}

fn bits(x: BitArray, n: Int) -> #(BitArray, Int) {{
  #(<<x:bits-{size}>>, n)
}}
"#
        ));
        assert_eq!(result.status.code(), Some(1), "{}", result.stderr);
        assert!(
            result
                .stderr
                .contains("Bit array segment size is larger than its value"),
            "{}",
            result.stderr
        );
    }
}
