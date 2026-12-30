// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `echo = { module, function }`, see `expression_echo_hook`.

use super::{DYNAMIC, TEST_PACKAGE, WasmOutput, codegen_in, run_wasm_in, run_wasm_node};
use crate::config::{WasmFailure, WasmFunction, WasmInt, WebAssemblyConfig};
use crate::webassembly::Error;

fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        echo: Some(WasmFunction {
            module: "my/debug".into(),
            function: "print".into(),
        }),
        ..WebAssemblyConfig::default()
    }
}

const OPTION: &str = r#"
pub type Option(a) {
  Some(a)
  None
}
"#;

/// `print` adds a line for each `echo` to the global, which `printed`
/// returns.
const DEBUG: &str = r#"
import gleam/dynamic.{type Dynamic}
import gleam/option.{type Option, None, Some}

@external(webassembly, "builtins", "global_get")
fn global_get() -> Dynamic
@external(webassembly, "builtins", "global_set")
fn global_set(value: Dynamic) -> Nil
@external(webassembly, "builtins", "dynamic_inspect")
fn inspect(data: Dynamic) -> String
@external(webassembly, "builtins", "inspect")
fn inspect_int(value: Int) -> String

pub fn print(file: String, line: Int, message: Option(String), value: Dynamic) -> Nil {
  let message = case message {
    Some(message) -> " " <> message
    None -> ""
  }
  let line = file <> ":" <> inspect_int(line) <> message <> " " <> inspect(value)
  global_set(dynamic.cast(printed() <> line <> "\n"))
}

pub fn printed() -> String {
  case dynamic.string(global_get()) {
    Ok(printed) -> printed
    Error(_) -> ""
  }
}
"#;

/// Runs `src` with the modules of `print` and `other`, also with an `Int` of any
/// size, which has to print the same.
#[track_caller]
fn run_ok(src: &str, debug: &str, other: &str) -> WasmOutput {
    let big = WebAssemblyConfig {
        int: WasmInt::Big,
        ..config()
    };
    let output = run_with(src, debug, other, config());
    assert_eq!(output.stderr, run_with(src, debug, other, big).stderr);
    output
}

#[track_caller]
fn run_with(src: &str, debug: &str, other: &str, config: WebAssemblyConfig) -> WasmOutput {
    let output = run_wasm_in(
        TEST_PACKAGE,
        src,
        vec![
            (TEST_PACKAGE, "gleam/option", OPTION),
            (TEST_PACKAGE, "gleam/dynamic", DYNAMIC),
            (TEST_PACKAGE, "my/debug", debug),
            (TEST_PACKAGE, "other", other),
        ],
        config,
    );
    assert!(
        output.status.success(),
        "WASM execution failed:\n{}",
        output.stderr
    );
    output
}

#[test]
fn echo_calls_the_function() {
    let output = run_ok(
        r#"
import my/debug

type Point {
  Point(x: Int, y: Int)
}

pub fn main() {
  let two = echo 1 + 1
  assert two == 2
  assert echo Point(1, 2) as "point" == Point(1, 2)
  let x = "a"
  let y = echo x
  assert y == "a"
  assert 3 |> echo |> fn(n) { n + 1 } == 4
  assert debug.printed() == "src/my/mod.gleam:9 2
src/my/mod.gleam:11 point Point(x: 1, y: 2)
src/my/mod.gleam:13 \"a\"
src/my/mod.gleam:15 3
"
}
"#,
        DEBUG,
        "",
    );
    assert_eq!(output.stderr, "");
}

/// `other` calls the function without importing its module.
#[test]
fn echo_in_a_module_that_does_not_import_the_function() {
    let _ = run_ok(
        r#"
import my/debug
import other

pub fn main() {
  assert other.f() == 1
  assert debug.printed() == "src/other.gleam:3 1\n"
}
"#,
        DEBUG,
        "pub fn f() {\n  // `echo`\n  echo 1\n}",
    );
}

/// An `echo` in the module of the function would call it again without
/// end, so it prints.
#[test]
fn echo_in_the_module_of_the_function_prints() {
    let output = run_ok(
        r#"
import my/debug

pub fn main() {
  assert echo debug.f() == 1
}
"#,
        r#"
import gleam/dynamic.{type Dynamic}
import gleam/option.{type Option}

pub fn print(_file: String, _line: Int, _message: Option(String), _value: Dynamic) -> Nil {
  f()
  Nil
}

pub fn f() -> Int {
  echo 1
}
"#,
        "",
    );
    assert!(
        output.stderr.contains("src/my/debug.gleam:11"),
        "{}",
        output.stderr
    );
}

/// An `echo` in a module that the module of the function imports would call
/// it again without end too, so it prints.
#[test]
fn echo_in_a_module_imported_by_the_function_prints() {
    let debug = DEBUG.replace(
        "pub fn print(file: String, line: Int, message: Option(String), value: Dynamic) -> Nil {\n",
        "import other\n\npub fn print(file: String, line: Int, message: Option(String), value: Dynamic) -> Nil {\n  other.f()\n",
    );
    let output = run_ok_with(
        r#"
import my/debug

pub fn main() {
  echo 2
  assert debug.printed() == "src/my/mod.gleam:5 2\n"
}
"#,
        vec![("other", "pub fn f() {\n  echo 1\n}"), ("my/debug", &debug)],
        config(),
    );
    assert_eq!(output.stderr, "\u{1b}[90msrc/other.gleam:2\u{1b}[39m\n1\n");
}

/// Runs `src` with `modules` of the test package and `config`.
#[track_caller]
fn run_ok_with(src: &str, modules: Vec<(&str, &str)>, config: WebAssemblyConfig) -> WasmOutput {
    let mut deps = vec![
        (TEST_PACKAGE, "gleam/option", OPTION),
        (TEST_PACKAGE, "gleam/dynamic", DYNAMIC),
    ];
    deps.extend(
        modules
            .into_iter()
            .map(|(name, src)| (TEST_PACKAGE, name, src)),
    );
    let output = run_wasm_in(TEST_PACKAGE, src, deps, config);
    assert!(
        output.status.success(),
        "WASM execution failed:\n{}",
        output.stderr
    );
    output
}

/// The `echo` that the function of `assert` reaches and the `assert` that
/// the function of `echo` reaches run without them, or each would call the
/// other without end.
#[test]
fn echo_and_assert_reached_by_the_other_function() {
    let config = WebAssemblyConfig {
        failure: WasmFailure::Exception,
        assert: Some(WasmFunction {
            module: "my/check".into(),
            function: "run".into(),
        }),
        ..config()
    };
    let check = r#"
import loud

pub fn run(_file: String, _name: String, _at: Int, assertion: fn() -> Nil) -> Nil {
  loud.f()
  assertion()
}
"#;
    let debug = DEBUG.replace(
        "pub fn print(file: String, line: Int, message: Option(String), value: Dynamic) -> Nil {\n",
        "import quiet\n\npub fn print(file: String, line: Int, message: Option(String), value: Dynamic) -> Nil {\n  quiet.f()\n",
    );
    let output = run_ok_with(
        r#"
import my/debug

pub fn main() {
  assert echo 1 == 1
  assert debug.printed() == "src/my/mod.gleam:5 True\n"
}
"#,
        vec![
            ("loud", "pub fn f() {\n  echo 10\n  Nil\n}"),
            ("quiet", "pub fn f() {\n  assert 1 == 1\n}"),
            ("my/check", check),
            ("my/debug", &debug),
        ],
        config,
    );
    let loud = "\u{1b}[90msrc/loud.gleam:2\u{1b}[39m\n10\n";
    assert_eq!(output.stderr, format!("{loud}{loud}"));
}

/// The `echo` that the function of `inspect` reaches, from `string.inspect`
/// in the function of `echo`, runs without the function of `echo`, or each
/// would call the other without end.
#[test]
fn echo_reached_by_the_inspect_function() {
    let config = WebAssemblyConfig {
        inspect: Some(WasmFunction {
            module: "my/show".into(),
            function: "show".into(),
        }),
        ..config()
    };
    let show = r#"
import gleam/dynamic.{type Dynamic}
import loud

@external(webassembly, "builtins", "dynamic_inspect")
fn inspect(data: Dynamic) -> String

pub fn show(value: Dynamic) -> String {
  loud.f()
  "<" <> inspect(value) <> ">"
}
"#;
    let output = run_ok_with(
        r#"
import my/debug

pub fn main() {
  echo 1
  assert debug.printed() == "src/my/mod.gleam:<5> 1\n"
}
"#,
        vec![
            ("loud", "pub fn f() {\n  echo 10\n  Nil\n}"),
            ("my/debug", DEBUG),
            ("my/show", show),
        ],
        config,
    );
    assert_eq!(output.stderr, "\u{1b}[90msrc/loud.gleam:2\u{1b}[39m\n10\n");
}

fn codegen_error(debug: &str) -> Error {
    codegen_in(
        TEST_PACKAGE,
        "pub fn main() { echo 1 }",
        vec![
            (TEST_PACKAGE, "gleam/option", OPTION),
            (TEST_PACKAGE, "gleam/dynamic", DYNAMIC),
            (TEST_PACKAGE, "my/debug", debug),
        ],
        config(),
    )
    .expect_err("expected codegen error")
}

#[test]
fn unknown_echo_function() {
    let error = codegen_error("fn print() { Nil }");
    assert!(
        matches!(error, Error::UnknownHookFunction { .. }),
        "got {error:?}"
    );
}

#[test]
fn wrong_echo_function_signature() {
    let error = codegen_error("pub fn print(value: Int) -> Nil { Nil }");
    assert!(
        matches!(error, Error::WrongHookFunctionSignature { .. }),
        "got {error:?}"
    );
}

/// The program does not import the module of the function, whose literals
/// have to fit like the ones of any module of the program.
#[test]
fn literal_overflow_in_the_module_of_the_function() {
    let error = codegen_error(
        r#"
import gleam/dynamic.{type Dynamic}
import gleam/option.{type Option}

pub fn print(_file: String, line: Int, _message: Option(String), _value: Dynamic) -> Nil {
  let _ = line + 9_223_372_036_854_775_808
  Nil
}
"#,
    );
    assert!(
        matches!(&error, Error::IntLiteralOutOfRange { module, .. } if module == "my/debug"),
        "got {error:?}"
    );
}

/// The program does not import the module of the function, the only one that
/// calls the host.
#[test]
fn function_that_calls_the_host() {
    let output = run_wasm_node(
        "pub fn main() { echo 1 }",
        vec![
            (TEST_PACKAGE, "gleam/option", OPTION),
            (TEST_PACKAGE, "gleam/dynamic", DYNAMIC),
            (
                TEST_PACKAGE,
                "my/debug",
                r#"
import gleam/dynamic.{type Dynamic}
import gleam/option.{type Option}

@external(webassembly, "./ffi.mjs", "object")
fn object() -> a
@external(webassembly, "./ffi.mjs", "log")
fn log(text: String) -> Nil
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn print(_file: String, _line: Int, _message: Option(String), _value: Dynamic) -> Nil {
  log(inspect(object()))
}
"#,
            ),
        ],
        config(),
        &[(
            "ffi.mjs",
            r#"export const object = () => ({ a: 1 });
export const log = (text) => console.log(text);
"#,
        )],
    );
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stdout, "//js({ \"a\": 1 })\n");
}
