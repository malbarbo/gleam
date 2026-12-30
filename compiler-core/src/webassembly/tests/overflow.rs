// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `int_overflow = "fail"`, see `overflow`.

use super::{TEST_PACKAGE, WasmOutput, failure_modules, run_wasm_in, wasm_config};
use crate::config::{WasmFailure, WasmFloat, WasmInt, WasmIntOverflow, WebAssemblyConfig};

fn fail(int: WasmInt) -> WebAssemblyConfig {
    WebAssemblyConfig {
        int_overflow: WasmIntOverflow::Fail,
        ..wasm_config(int, WasmFloat::F64)
    }
}

fn run(src: &str, config: WebAssemblyConfig) -> WasmOutput {
    run_wasm_in(TEST_PACKAGE, src, failure_modules(), config)
}

/// `src` with the largest and the smallest `Int` of `int` for `MAX` and
/// `MIN`, called `max()` and `min()` so the operations happen when the
/// program runs.
fn with_bounds(src: &str, int: WasmInt) -> String {
    let (max, min) = match int {
        WasmInt::I32 => (i64::from(i32::MAX), i64::from(i32::MIN)),
        WasmInt::I64 => (i64::MAX, i64::MIN),
        WasmInt::Big => panic!("an Int of any size does not overflow at a width"),
    };
    format!("fn max() -> Int {{ {max} }}\nfn min() -> Int {{ {min} }}\n{src}")
}

/// The program fails with an `Int` overflow at `line` of `src`, with each
/// `Int`.
#[track_caller]
fn overflows_at(src: &str, line: u32) {
    for int in [WasmInt::I32, WasmInt::I64] {
        let result = run(&with_bounds(src, int), fail(int));
        assert!(!result.status.success(), "{int:?} did not fail");
        // `with_bounds` adds two lines.
        let expected = format!(".gleam:{}\n  Int overflow.", line + 2);
        assert!(
            result.stderr.contains("int_overflow at ") && result.stderr.contains(&expected),
            "{int:?}: expected {expected:?} in:\n{}",
            result.stderr
        );
    }
}

/// The program runs, with each `Int`.
#[track_caller]
fn runs(src: &str, config: impl Fn(WasmInt) -> WebAssemblyConfig) {
    for int in [WasmInt::I32, WasmInt::I64] {
        let result = run(&with_bounds(src, int), config(int));
        assert!(result.status.success(), "{int:?}:\n{}", result.stderr);
    }
}

#[test]
fn add() {
    overflows_at("pub fn main() {\n  max() + 1\n}", 2);
}

#[test]
fn sub() {
    overflows_at("pub fn main() {\n  min() - 1\n}", 2);
}

#[test]
fn mul() {
    overflows_at("pub fn main() {\n  max() * 2\n}", 2);
    overflows_at("pub fn main() {\n  min() * -1\n}", 2);
    overflows_at("pub fn main() {\n  -1 * min()\n}", 2);
}

/// With an `I64` `Int`, operands in the range of an `i32` take a path without
/// a division, and the ones just past it still fail when the product does not
/// fit.
#[test]
fn mul_near_the_range_of_i32() {
    let ok = run(
        r#"fn id(n: Int) -> Int { n }
pub fn main() {
  assert id(2147483647) * id(2147483647) == 4611686014132420609
  assert id(-2147483648) * id(-2147483648) == 4611686018427387904
  assert id(-2147483648) * id(2147483647) == -4611686016279904256
  assert id(2147483648) * id(-4294967296) == -9223372036854775808
}"#,
        fail(WasmInt::I64),
    );
    assert!(ok.status.success(), "{}", ok.stderr);
    for (a, b) in [("2147483648", "4294967296"), ("-2147483649", "4294967296")] {
        let src =
            format!("fn id(n: Int) -> Int {{ n }}\npub fn main() {{\n  id({a}) * id({b})\n}}");
        let result = run(&src, fail(WasmInt::I64));
        assert!(
            !result.status.success() && result.stderr.contains("Int overflow."),
            "{a} * {b}:\n{}",
            result.stderr
        );
    }
}

#[test]
fn negate() {
    overflows_at("pub fn main() {\n  let n = min()\n  let m = -n\n  m\n}", 3);
}

#[test]
fn div() {
    overflows_at("pub fn main() {\n  let d = -1\n  min() / d\n}", 3);
}

#[test]
fn guard() {
    overflows_at(
        "pub fn main() {\n  let n = max()\n  case n {\n    _ if n + 1 > 0 -> 1\n    _ -> 0\n  }\n}",
        4,
    );
}

/// The smallest `Int` divided by a literal -1 fails in a guard, and by another
/// literal it does not.
#[test]
fn division_in_guard() {
    let src = |divisor: &str| {
        format!(
            "pub fn main() {{\n  let n = min()\n  case n {{\n    _ if n / {divisor} > 0 -> 1\n    _ -> 0\n  }}\n}}"
        )
    };
    overflows_at(&src("-1"), 4);
    runs(&src("-2"), fail);
    runs(&src("0"), fail);
}

/// The results that fit are the ones of the modular operations.
#[test]
fn results_that_fit() {
    runs(
        r#"pub fn main() {
  assert max() - 1 + 1 == max()
  assert min() + 1 - 1 == min()
  assert min() + max() == -1
  assert -1 * { min() + 1 } == max()
  assert max() * -1 == min() + 1
  assert min() * 1 == min()
  assert 0 * min() == 0
  assert min() / 1 == min()
  assert min() / 0 == 0
  assert 7 / -1 == -7
  let n = max()
  assert -n == min() + 1
}"#,
        fail,
    );
}

/// Without the option, the operations wrap.
#[test]
fn wraps_by_default() {
    runs(
        r#"pub fn main() {
  assert max() + 1 == min()
  assert min() - 1 == max()
  let d = -1
  assert min() / d == min()
}"#,
        |int| wasm_config(int, WasmFloat::F64),
    );
}

/// The hashes of the runtime wrap, also with the option.
#[test]
fn runtime_wraps() {
    let src = r#"
@external(webassembly, "builtins", "Dict")
pub type Dict(key, value)

@external(webassembly, "builtins", "dict_new")
fn new() -> Dict(k, v)

@external(webassembly, "builtins", "dict_insert")
fn insert(dict: Dict(k, v), key: k, value: v) -> Dict(k, v)

@external(webassembly, "builtins", "dict_size")
fn size(dict: Dict(k, v)) -> Int

pub fn main() {
  // The hash of a dict, a key here, multiplies a hash of 32 bits by 31.
  let dicts =
    new()
    |> insert(insert(new(), "a", max()), 1)
    |> insert(insert(new(), "b", min()), 2)
    |> insert(insert(new(), "c", max()), 3)
  assert size(dicts) == 3
}
"#;
    runs(src, fail);
}

/// With `failure = "exception"`, `catch` catches an overflow.
#[test]
fn catch() {
    let src = r#"
import failure

pub fn main() {
  let assert Error(failure) = failure.catch(fn() { max() + 1 })
  assert failure.cause == failure.IntOverflow
}
"#;
    runs(src, |int| WebAssemblyConfig {
        failure: WasmFailure::Exception,
        ..fail(int)
    });
}

const FLOAT_TO_INT: &str = r#"
@external(webassembly, "builtins", "float_truncate")
fn truncate(x: Float) -> Int

@external(webassembly, "builtins", "float_round")
fn round(x: Float) -> Int

fn apply(f: fn(Float) -> Int, x: Float) -> Int {
  f(x)
}
"#;

/// A `Float` that is too large for the `Int` fails at the declaration of
/// the function that converts it, also when the function is a value.
#[test]
fn float_to_int() {
    let main = |body: &str| format!("{FLOAT_TO_INT}\npub fn main() {{ {body} }}");
    overflows_at(&main("truncate(1.0e30)"), 3);
    overflows_at(&main("truncate(-1.0e30)"), 3);
    overflows_at(&main("round(1.0e30)"), 6);
    overflows_at(&main("round(-1.0e30)"), 6);
    overflows_at(&main("apply(truncate, 1.0e30)"), 3);
    runs(
        &main(
            "assert truncate(2147483647.9) == 2147483647
  assert truncate(-2147483648.9) == -2147483648
  assert round(2147483647.4) == 2147483647
  assert round(-2147483648.4) == -2147483648
  assert apply(round, -2.5) == -3",
        ),
        fail,
    );
    let result = run(&main("round(2147483647.5)"), fail(WasmInt::I32));
    assert!(
        result.stderr.contains(".gleam:6\n  Int overflow."),
        "{}",
        result.stderr
    );
}

/// Without the option, the conversion gives the nearest `Int`.
#[test]
fn float_to_int_saturates_by_default() {
    runs(
        &format!("{FLOAT_TO_INT}\npub fn main() {{ assert truncate(1.0e30) == max() }}"),
        |int| wasm_config(int, WasmFloat::F64),
    );
}

/// The size of a segment times its unit, and the operations in the size.
#[test]
fn bit_array_segment_size() {
    overflows_at(
        "pub fn main() {\n  let n = max() / 2 + 1\n  <<1:size(n)-unit(4)>>\n}",
        3,
    );
    overflows_at(
        "pub fn main() {
  let n = max()
  case <<1>> {
    <<_:size(n)-unit(2), _:bits>> -> 1
    _ -> 0
  }
}",
        4,
    );
    overflows_at(
        "pub fn main() {
  let n = max()
  case <<1>> {
    <<_:size(n + 1), _:bits>> -> 1
    _ -> 0
  }
}",
        4,
    );
    overflows_at(
        "pub fn main() {
  let n = min()
  let d = -1
  case <<1>> {
    <<_:size(n / d), _:bits>> -> 1
    _ -> 0
  }
}",
        5,
    );
    runs(
        "pub fn main() {
  let n = 2
  assert <<1:size(n)-unit(4)>> == <<1>>
  let assert <<a:size(n * 2)-unit(2)>> = <<7>>
  assert a == 7
}",
        fail,
    );
}

/// A literal size times its unit that does not fit in the `Int` fails as a
/// size from a variable does.
#[test]
fn bit_array_literal_segment_size() {
    for (int, segments) in [
        (WasmInt::I64, "x:size(4_611_686_018_427_387_904)-unit(8)"),
        (WasmInt::I64, "x:size(1_152_921_504_606_846_976)-unit(8)"),
        (WasmInt::I32, "x:size(1_000_000_000)-unit(4)"),
    ] {
        let src = format!(
            "fn one() -> Int {{ 1 }}\npub fn main() {{\n  let x = one()\n  <<{segments}>>\n}}"
        );
        let result = run(&src, fail(int));
        assert!(!result.status.success(), "{int:?} {segments} did not fail");
        assert!(
            result.stderr.contains("int_overflow at ") && result.stderr.contains("Int overflow."),
            "{int:?} {segments}:\n{}",
            result.stderr
        );
    }
}

/// An `Int` segment that a pattern reads fails when its integer does not
/// fit in the `Int`. A literal or a discard does not fail.
#[test]
fn bit_array_read() {
    for (int, bits) in [(WasmInt::I32, 32), (WasmInt::I64, 64)] {
        let bytes = |byte: &str, count: usize| vec![byte; count].join(", ");
        let ones = bytes("255", bits / 8);
        let max = bytes("255", bits / 8 - 1);
        let wide = bits + 8;
        for read in [
            format!("let assert <<x:{bits}>> = <<{ones}>>"),
            format!("let assert <<x:{bits}-little>> = <<{ones}>>"),
            format!("let assert <<x:{wide}>> = <<1, {}>>", bytes("0", bits / 8)),
            format!(
                "let assert <<x:{wide}-signed>> = <<0, 128, {}>>",
                bytes("0", bits / 8 - 1)
            ),
            format!("let assert <<x:{wide}-little-signed>> = <<{max}, 127, 255>>"),
            format!("let n = {bits}\n  let assert <<x:size(n)>> = <<{ones}>>"),
            format!("let assert <<_, x:{bits}>> = <<0, {ones}>>"),
        ] {
            let src = format!("pub fn main() {{\n  {read}\n  x\n}}");
            let line = 2 + read.lines().count() - 1;
            let result = run(&src, fail(int));
            let expected = format!(".gleam:{line}\n  Int overflow.");
            assert!(
                result.stderr.contains(&expected),
                "{int:?} {read}: expected {expected:?} in:\n{}",
                result.stderr
            );
        }
        let src = format!(
            "pub fn main() {{
  let assert <<x:{bits}-signed>> = <<{ones}>>
  assert x == -1
  let assert <<x:{wide}-signed>> = <<255, {ones}>>
  assert x == -1
  let assert <<x:{wide}>> = <<0, 127, {max}>>
  assert x > 0
  let assert <<y:{wide}-little>> = <<{max}, 127, 0>>
  assert x == y
  let assert <<_:{bits}>> = <<{ones}>>
  let assert Error(Nil) = case <<{ones}>> {{
    <<1:{bits}>> -> Ok(Nil)
    _ -> Error(Nil)
  }}
  let n = {}
  let assert <<x:size(n)>> = <<127, {max}>>
  assert x > 0
}}",
            bits
        );
        let result = run(&src, fail(int));
        assert!(result.status.success(), "{int:?}:\n{}", result.stderr);
        let result = run(
            &format!(
                "pub fn main() {{\n  let assert <<x:{bits}>> = <<{ones}>>\n  assert x == -1\n}}"
            ),
            wasm_config(int, WasmFloat::F64),
        );
        assert!(result.status.success(), "{int:?} wraps:\n{}", result.stderr);
    }
}

/// An `Int` literal segment whose size is known only when the program runs
/// does not match bits whose integer does not fit in the `Int`, with or
/// without the check of overflow. Read with wrapping, the bits would be the
/// literal.
#[test]
fn bit_array_read_literal_that_does_not_fit() {
    for (int, bits) in [(WasmInt::I32, 32), (WasmInt::I64, 64)] {
        let zeros = vec!["0"; bits / 8 - 1].join(", ");
        let wide = bits + 8;
        let src = format!(
            "pub fn main() {{
  let n = {wide}
  assert case <<1, {zeros}, 1>> {{
    <<1:size(n)>> -> False
    _ -> True
  }}
  assert case <<1, {zeros}, 1>> {{
    <<1 as x:size(n)>> -> x == 0
    _ -> True
  }}
  assert case <<0, {zeros}, 1>> {{
    <<1:size(n)>> -> True
    _ -> False
  }}
  assert case <<0, {zeros}, 1>> {{
    <<1 as x:size(n)>> -> x == 1
    _ -> False
  }}
}}"
        );
        for config in [fail(int), wasm_config(int, WasmFloat::F64)] {
            let overflow = config.int_overflow;
            let result = run(&src, config);
            assert!(
                result.status.success(),
                "{int:?} {overflow:?}:\n{}",
                result.stderr
            );
        }
    }
}
