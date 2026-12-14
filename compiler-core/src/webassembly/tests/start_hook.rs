// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `start = { module, function }`, see `generate_command_start`.

use super::{TEST_PACKAGE, WasmOutput, codegen_in, failure_modules, run_wasm_in};
use crate::config::{WasmFailure, WasmFunction, WebAssemblyConfig};
use crate::webassembly::Error;

fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        start: Some(WasmFunction {
            module: "my/run".into(),
            function: "start".into(),
        }),
        ..WebAssemblyConfig::default()
    }
}

/// `start` fails with the text of the result of `main`, so the test sees
/// it in stderr.
const SHOW_RESULT: &str = r#"
@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn start(main: fn() -> a) -> Nil {
  let result = main()
  panic as { "main gave " <> inspect(result) }
}
"#;

/// Runs `src`, which the module of `start` does not import.
fn run(src: &str, run: &str) -> WasmOutput {
    let mut deps = failure_modules();
    deps.push((TEST_PACKAGE, "my/run", run));
    run_wasm_in(TEST_PACKAGE, src, deps, config())
}

#[test]
fn start_calls_main() {
    let output = run("pub fn main() { 1 + 2 }", SHOW_RESULT);
    assert!(output.stderr.contains("main gave 3"), "{}", output.stderr);
    let output = run("pub fn main() { \"a\" }", SHOW_RESULT);
    assert!(
        output.stderr.contains("main gave \"a\""),
        "{}",
        output.stderr
    );
}

#[test]
fn start_catches_a_failure_of_main() {
    let output = run(
        r#"
pub fn main() {
  panic as "boom"
}
"#,
        r#"
import failure

pub fn start(main: fn() -> a) -> Nil {
  let assert Error(failure) = failure.catch(main)
  assert failure.cause == failure.Panic
  assert failure.message == Ok("boom")
}
"#,
    );
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

/// Nothing catches a failure of `start`, which `_start` prints.
#[test]
fn failure_of_start_is_printed() {
    let output = run(
        "pub fn main() { 1 }",
        "pub fn start(main: fn() -> a) -> Nil {\n  panic as \"in start\"\n}",
    );
    assert!(!output.status.success());
    assert!(
        output.stderr.contains("src/my/run.gleam:2\n  in start"),
        "{}",
        output.stderr
    );
}

fn codegen_error(run: &str) -> Error {
    codegen_in(
        TEST_PACKAGE,
        "pub fn main() { Nil }",
        vec![(TEST_PACKAGE, "my/run", run)],
        config(),
    )
    .expect_err("expected codegen error")
}

#[test]
fn unknown_start_function() {
    let error = codegen_error("fn start(main: fn() -> a) -> Nil { Nil }");
    assert!(
        matches!(error, Error::UnknownHookFunction { .. }),
        "got {error:?}"
    );
}

/// `main` may give a value of any type, so `start` must take any.
#[test]
fn wrong_start_function_signature() {
    let error = codegen_error("pub fn start(main: fn() -> Nil) -> Nil { main() }");
    assert!(
        matches!(error, Error::WrongHookFunctionSignature { .. }),
        "got {error:?}"
    );
}

/// A function of the main module that only the module of `start` calls is
/// generated with the lines of its own module.
#[test]
fn failure_of_a_function_of_the_main_module_that_start_calls() {
    let output = run(
        "pub fn main() { Nil }\n\npub fn last() {\n  echo 1\n  panic as \"in last\"\n}",
        "import my/mod\n\npub fn start(main: fn() -> a) -> Nil {\n  main()\n  mod.last()\n}",
    );
    assert!(!output.status.success());
    for expected in ["src/my/mod.gleam:4", "src/my/mod.gleam:5\n  in last"] {
        assert!(output.stderr.contains(expected), "{}", output.stderr);
    }
}
