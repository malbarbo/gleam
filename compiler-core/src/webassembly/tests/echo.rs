// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::{run_ok, run_wasm, run_wasm_js};

#[test]
fn inspect_int() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect(42) == "42"
}
"#,
    );
}

/// As on Erlang and JavaScript, the parameters of a function are named by
/// consecutive characters, so they pass `z` after the 26th.
#[test]
fn inspect_function_of_many_parameters() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    let f = fn(_0, _1, _2, _3, _4, _5, _6, _7, _8, _9, _10, _11, _12, _13, _14, _15, _16, _17, _18, _19, _20, _21, _22, _23, _24, _25, _26, _27) { 0 }
    assert inspect(f) == "//fn(a, b, c, d, e, f, g, h, i, j, k, l, m, n, o, p, q, r, s, t, u, v, w, x, y, z, {, |) { ... }"
}
"#,
    );
}

#[test]
fn inspect_string() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect("hello") == "\"hello\""
}
"#,
    );
}

#[test]
fn inspect_string_control_characters() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect("\t\f\r\n") == "\"\\t\\f\\r\\n\""
    assert inspect("a\u{0008}b") == "\"a\\u{0008}b\""
    assert inspect("\u{001B}\u{0000}") == "\"\\u{001B}\\u{0000}\""
    assert inspect("\u{007F}\u{0080}\u{009F}") == "\"\\u{007F}\\u{0080}\\u{009F}\""
    assert inspect("\u{00A0}é") == "\"\u{00A0}é\""
}
"#,
    );
}

#[test]
fn inspect_list() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect([1, 2, 3]) == "[1, 2, 3]"
}
"#,
    );
}

#[test]
fn inspect_bool() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect(True) == "True"
    assert inspect(False) == "False"
}
"#,
    );
}

/// The location is grey and the message is written as is, like in the other
/// targets.
#[test]
fn echo_location_and_message() {
    let src = r#"
pub fn main() {
    echo 1 as "olá"
    echo 2
}
"#;
    let expected = "\u{1b}[90msrc/my/mod.gleam:3\u{1b}[39m olá\n1\n\
                    \u{1b}[90msrc/my/mod.gleam:4\u{1b}[39m\n2\n";
    assert_eq!(run_wasm(src, vec![]).stderr, expected);
    assert_eq!(run_wasm_js(src, &[]).stderr, expected);
}

#[test]
fn echo_various_types() {
    assert_wasm_echo!(
        r#"
pub fn main() {
    let x = 10
    echo echo x
    echo ["1\n2", echo "10", "9"]
    echo []
    echo #(1, 2.0, "home", #(), main)
    True
}
"#,
    );
}

#[test]
fn echo_in_pipes() {
    assert_wasm_echo!(
        r#"
fn inc(x: Int) -> Int {
    x + 1
}

pub fn main() {
    let n = 1
    let f = fn(x: Int) { x + n }
    let y = 1 |> echo
    let z = y |> echo |> inc |> echo as "inc"
    let g = f |> echo
    assert g(z) == 3
}
"#,
    );
}

/// The text of a big value needs more memory than there is at the start.
#[test]
fn inspect_grows_the_memory() {
    run_ok(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

@external(webassembly, "builtins", "string_byte_size")
fn byte_size(string: String) -> Int

type Nested {
  Nested(Nested, Int)
  Leaf
}

fn nest(n: Int, acc: Nested) -> Nested {
  case n {
    0 -> acc
    _ -> nest(n - 1, Nested(acc, 123_456_789))
  }
}

fn numbers(n: Int, acc: List(Int)) -> List(Int) {
  case n {
    0 -> acc
    _ -> numbers(n - 1, [n * 1000, ..acc])
  }
}

pub fn main() {
  let assert 38_004 = byte_size(inspect(nest(2000, Leaf)))
  let assert True = byte_size(inspect(numbers(20_000, []))) > 150_000
}
"#,
    );
}

/// An `echo` where the generated code keeps the value in a local, as the
/// divisor, the subject of a `case`, the called function and the record of
/// an update.
#[test]
fn echo_of_a_value_kept_in_a_local() {
    let output = run_wasm(
        r#"
pub type Rec {
    Rec(a: Int, b: Int)
}

fn inc(x: Int) -> Int {
    x + 1
}

pub fn main() {
    let x = 2
    let assert 3 = 6 / echo x
    let assert 2 = case echo x {
        _ -> x
    }
    let assert 3 = { echo inc }(x)
    let r = Rec(1, 2)
    let assert Rec(3, 2) = Rec(..echo r, a: 3)
    Nil
}
"#,
        vec![],
    );
    assert!(output.status.success(), "{}", output.stderr);
}

/// The message is computed before the location is written, as computing it
/// can use the same memory, like `inspect` does.
#[test]
fn echo_message_that_uses_the_memory() {
    let src = r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    echo 1 as inspect([2, 3])
}
"#;
    let expected = "\u{1b}[90msrc/my/mod.gleam:6\u{1b}[39m [2, 3]\n1\n";
    assert_eq!(run_wasm(src, vec![]).stderr, expected);
}

/// The text of an `echo` that ends exactly at the end of the memory is
/// followed by its `\n`, for which the memory grows. The program makes the
/// message, and then the repr of the value, as long as needed to end at the
/// end of a page past the memory, which the write grows to.
#[test]
fn echo_text_that_ends_at_the_end_of_the_memory() {
    run_ok(
        r#"
@external(webassembly, "builtins", "I32")
pub type I32

@external(webassembly, "builtins", "i32_to_int")
fn to_int(a: I32) -> Int

@external(webassembly, "builtins", "arena_mark")
fn arena_mark() -> I32

fn repeat(s: String, n: Int) -> String {
  case n {
    0 -> ""
    _ -> {
      let half = repeat(s <> s, n / 2)
      case n % 2 {
        0 -> half
        _ -> s <> half
      }
    }
  }
}

/// The length that ends `prefix` bytes and then it at the end of the page
/// `pages` pages after the arena, past the end of the memory.
fn length(prefix: Int, pages: Int) -> Int {
  let page = 65_536
  let end = to_int(arena_mark()) + prefix
  { end / page + pages } * page - end
}

pub fn main() {
  // "\u{1b}[90msrc/my/mod.gleam:34\u{1b}[39m "
  let message = repeat("a", length(30, 64))
  echo 1 as message
  // "\u{1b}[90msrc/my/mod.gleam:40\u{1b}[39m\n" and the two quotes, around
  // the 8 bytes of `\u{0001}` for each byte, as many as the repr reserves
  let bytes = length(32, 128)
  let assert 0 = bytes % 8
  let value = repeat("\u{0001}", bytes / 8)
  echo value
}
"#,
    );
}
