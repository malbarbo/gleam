// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `assert = { module, function }`, see `asserts`.

use super::{
    TEST_PACKAGE, WasmOutput, codegen_in, failure_modules, run_also_with_big, run_wasm_in,
};
use crate::config::{WasmFailure, WasmFunction, WebAssemblyConfig};
use crate::webassembly::Error;

fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        assert: Some(WasmFunction {
            module: "my/check".into(),
            function: "run".into(),
        }),
        ..WebAssemblyConfig::default()
    }
}

/// `run` counts in the global the `assert`s that pass, by 1, and the ones
/// that fail, by 100, and keeps the line of the last failure. A false
/// `assert` somewhere else than the location that `run` takes counts by
/// 10000.
const CHECK: &str = r#"
import dynamic.{type Dynamic}
import failure.{Failure}

@external(webassembly, "builtins", "global_get")
fn global_get() -> Dynamic
@external(webassembly, "builtins", "global_set")
fn global_set(value: Dynamic) -> Nil
@external(webassembly, "builtins", "dynamic_array")
fn array(values: List(Dynamic)) -> Dynamic
@external(webassembly, "builtins", "int_to_string")
fn int_to_string(n: Int) -> String

pub fn run(file: String, name: String, at: Int, assertion: fn() -> Nil) -> Nil {
  case failure.catch(assertion) {
    Ok(Nil) -> add(1, "")
    Error(Failure(cause: failure.Panic, function:, line:, ..)) ->
      add(100, function <> ":" <> int_to_string(line))
    Error(failure) if failure.file == file
      && failure.function == name
      && failure.line == at
    -> add(100, name <> ":" <> int_to_string(at))
    Error(_) -> add(10_000, "")
  }
}

fn add(n: Int, failure: String) -> Nil {
  let #(count, last) = state()
  let last = case failure {
    "" -> last
    _ -> failure
  }
  global_set(array([dynamic.cast(count + n), dynamic.cast(last)]))
}

pub fn state() -> #(Int, String) {
  case dynamic.items(global_get()) {
    Ok([count, last]) -> {
      let assert Ok(count) = dynamic.int(count)
      let assert Ok(last) = dynamic.string(last)
      #(count, last)
    }
    _ -> #(0, "")
  }
}
"#;

/// Runs `src` also with an `Int` of any size, which has to print the same.
fn run(src: &str, deps: Vec<(&str, &str, &str)>) -> WasmOutput {
    run_also_with_big(config(), |config| run_with(src, deps.clone(), config))
}

fn run_with(src: &str, deps: Vec<(&str, &str, &str)>, config: WebAssemblyConfig) -> WasmOutput {
    let mut deps = deps;
    deps.extend(failure_modules());
    deps.push((TEST_PACKAGE, "my/check", CHECK));
    run_wasm_in(TEST_PACKAGE, src, deps, config)
}

#[track_caller]
fn run_ok(src: &str, deps: Vec<(&str, &str, &str)>) {
    let result = run(src, deps);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// The `assert`s after one that fails run too, and a `panic` in the value
/// of an `assert` counts only for that `assert`. The `panic` of `main` is
/// not wrapped, so the program fails when the counts are not right.
#[test]
fn each_assert_runs() {
    run_ok(
        r#"
import my/check

fn boom() -> Int {
  panic
}

pub fn main() {
  assert 1 == 1
  assert 1 == 2
  assert boom() == 3
  let x = 2
  assert x == 2
  case check.state() {
    #(202, _) -> Nil
    _ -> panic
  }
}
"#,
        vec![],
    );
}

/// An `assert` in the size of a segment of a bit array is wrapped too.
#[test]
fn assert_in_the_size_of_a_segment() {
    run_ok(
        r#"
import my/check

pub fn main() {
  let bits = <<1:size({
    assert 1 == 2
    8
  })>>
  assert bits == <<1>>
  case check.state() {
    #(101, _) -> Nil
    _ -> panic
  }
}
"#,
        vec![],
    );
}

/// The `assert`s inside a block, an anonymous function and a `case` are
/// wrapped too, and the failure has the line and the function of the source,
/// which `run` takes too.
#[test]
fn nested_asserts_keep_their_location() {
    run_ok(
        r#"
import my/check

fn helper(n: Int) -> Nil {
  case n {
    0 -> Nil
    _ -> {
      let f = fn() {
        assert n == 0
      }
      f()
    }
  }
}

pub fn main() {
  helper(0)
  helper(1)
  case check.state() {
    #(100, "helper:9") -> Nil
    _ -> panic
  }
}
"#,
        vec![],
    );
}

/// The `assert`s of another package are not wrapped, so the failure ends
/// the program.
#[test]
fn asserts_of_dependencies_are_not_wrapped() {
    let other = r#"
pub fn fails() -> Nil {
  assert 1 == 2
}
"#;
    let result = run(
        r#"
import other

pub fn main() {
  other.fails()
}
"#,
        vec![("other_package", "other", other)],
    );
    assert!(!result.status.success());
}

/// The module of the function does not need to be imported.
#[test]
fn module_of_the_function_is_added() {
    run_ok(
        r#"
pub fn main() {
  assert 1 == 2
}
"#,
        vec![],
    );
}

/// The `assert`s of a module that the module of the function imports are
/// not wrapped, or the function would call itself without end. They pass,
/// so the counts have only the `assert`s of `main`.
#[test]
fn asserts_of_a_module_imported_by_the_function_are_not_wrapped() {
    let check = CHECK.replace(
        "pub fn run(file: String, name: String, at: Int, assertion: fn() -> Nil) -> Nil {\n",
        "import my/helper\n\npub fn run(file: String, name: String, at: Int, assertion: fn() -> Nil) -> Nil {\n  helper.positive(1)\n",
    );
    let mut deps = failure_modules();
    deps.push((
        TEST_PACKAGE,
        "my/helper",
        "pub fn positive(n: Int) -> Nil {\n  assert n > 0\n}",
    ));
    deps.push((TEST_PACKAGE, "my/check", &check));
    let result = run_wasm_in(
        TEST_PACKAGE,
        r#"
import my/check

pub fn main() {
  assert 1 == 1
  assert 1 == 2
  case check.state() {
    #(101, "main:6") -> Nil
    _ -> panic
  }
}
"#,
        deps,
        config(),
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

fn codegen_error(config: WebAssemblyConfig, check: &str) -> Error {
    let mut deps = failure_modules();
    deps.push((TEST_PACKAGE, "my/check", check));
    codegen_in(TEST_PACKAGE, "pub fn main() { assert True }", deps, config)
        .expect_err("expected codegen error")
}

#[test]
fn assert_without_exception() {
    let config = WebAssemblyConfig {
        failure: WasmFailure::Exit,
        ..config()
    };
    let error = codegen_error(config, CHECK);
    assert!(
        matches!(error, Error::AssertWithoutException),
        "got {error:?}"
    );
}

#[test]
fn unknown_assert_function() {
    let error = codegen_error(
        config(),
        "fn run(_: String, _: String, _: Int, assertion: fn() -> Nil) -> Nil { assertion() }",
    );
    assert!(
        matches!(error, Error::UnknownHookFunction { .. }),
        "got {error:?}"
    );
}

#[test]
fn wrong_assert_function_signature() {
    let error = codegen_error(
        config(),
        "pub fn run(assertion: fn() -> Nil) -> Nil { assertion() }",
    );
    assert!(
        matches!(error, Error::WrongHookFunctionSignature { .. }),
        "got {error:?}"
    );
}
