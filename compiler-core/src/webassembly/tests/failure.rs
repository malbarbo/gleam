// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The failures with `failure = "exception"`, see `panic`.

use super::{TEST_PACKAGE, WasmOutput, failure_modules, run_wasm_in};
use crate::config::{WasmFailure, WebAssemblyConfig};

fn exception() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        ..WebAssemblyConfig::default()
    }
}

fn run_exception(src: &str) -> WasmOutput {
    run_wasm_in(TEST_PACKAGE, src, failure_modules(), exception())
}

#[track_caller]
fn run_exception_ok(src: &str) {
    let result = run_exception(&format!("{CATCH}{src}"));
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// The imports of the modules of `failure_modules`.
const CATCH: &str = "
import dynamic
import failure.{Evaluated, Failure, Unevaluated, catch}
";

/// A failure that nothing catches is printed as without the option.
#[test]
fn uncaught_failure_is_printed() {
    let src = r#"
pub fn main() {
  panic as "crashed"
}
"#;
    let exit = super::run_wasm(src, vec![]);
    let exception = run_exception(src);
    assert!(!exception.status.success());
    assert_eq!(exception.status.code(), exit.status.code());
    assert_eq!(exception.stderr, exit.stderr);
}

#[test]
fn catch_returns_the_value() {
    run_exception_ok(
        r#"
pub fn main() {
  assert catch(fn() { 1 + 2 }) == Ok(3)
}
"#,
    );
}

#[test]
fn catch_a_panic() {
    run_exception_ok(
        r#"
fn fail() -> Int {
  panic as "crashed"
}

pub fn main() {
  let assert Error(failure) = catch(fail)
  assert failure
    == Failure(
      failure.Panic,
      "src/my/mod.gleam",
      "my/mod",
      "fail",
      6,
      Ok("crashed"),
    )
}
"#,
    );
}

#[test]
fn catch_the_kinds() {
    run_exception_ok(
        r#"
pub fn main() {
  let assert Error(Failure(cause: failure.Todo, message: Error(Nil), ..)) =
    catch(fn() { todo })
  let assert Error(Failure(cause: failure.LetAssert(value), ..)) =
    catch(fn() {
      let assert Ok(n) = Error(1)
      n
    })
  assert value == dynamic.cast(Error(1))
  let assert Error(Failure(cause: failure.BinaryOperator(..), message: Error(Nil), ..)) =
    catch(fn() { assert 1 == 2 })
  let assert Error(Failure(cause: failure.BinaryOperator(..), message: Ok("no"), ..)) =
    catch(fn() { assert 1 == 2 as "no" })
}
"#,
    );
}

/// A failure deep in the calls of `run` goes to the innermost `catch`, and
/// the program goes on after it.
#[test]
fn nested_catch() {
    run_exception_ok(
        r#"
fn deep(n: Int) -> Int {
  case n {
    0 -> panic as "bottom"
    _ -> 1 + deep(n - 1)
  }
}

pub fn main() {
  let outer =
    catch(fn() {
      let inner = catch(fn() { deep(100) })
      let assert Error(Failure(message: Ok("bottom"), ..)) = inner
      deep(5)
    })
  let assert Error(Failure(message: Ok("bottom"), ..)) = outer
  assert catch(fn() { 7 }) == Ok(7)
}
"#,
    );
}

/// `catch` gives back the arena that `run` took before it failed.
#[test]
fn catch_releases_the_arena() {
    run_exception_ok(
        r#"
type I32

@external(webassembly, "builtins", "_arena_mark")
fn arena_mark() -> I32
@external(webassembly, "builtins", "_arena_alloc")
fn alloc(size: I32) -> I32
@external(webassembly, "builtins", "_int_to_i32")
fn to_i32(n: Int) -> I32

pub fn main() {
  let mark = arena_mark()
  let _ =
    catch(fn() {
      let _ = alloc(to_i32(1024))
      panic
    })
  assert arena_mark() == mark
}
"#,
    );
}

#[test]
fn catch_without_exception() {
    let src = format!(
        "{CATCH}{}",
        r#"
pub fn main() {
  catch(fn() { 1 })
}
"#
    );
    let error = super::codegen_in(
        TEST_PACKAGE,
        &src,
        failure_modules(),
        WebAssemblyConfig::default(),
    )
    .expect_err("expected codegen error");
    assert!(
        matches!(
            error,
            crate::webassembly::Error::CatchWithoutException { .. }
        ),
        "got {error:?}"
    );
}

/// The global keeps what `run` set before it failed.
#[test]
fn catch_keeps_the_global() {
    run_exception_ok(
        r#"
@external(webassembly, "builtins", "_global_get")
fn global_get() -> dynamic.Dynamic
@external(webassembly, "builtins", "_global_set")
fn global_set(value: dynamic.Dynamic) -> Nil

pub fn main() {
  let _ =
    catch(fn() {
      global_set(dynamic.cast(1))
      panic
    })
  assert global_get() == dynamic.cast(1)
}
"#,
    );
}

/// `catch` gives the values that explain the failure: the one that did not
/// match, and the operands of an `assert`.
#[test]
fn catch_gives_the_values() {
    run_exception_ok(
        r#"
fn cause(run: fn() -> a) -> failure.Cause {
  let assert Error(failure) = catch(run)
  failure.cause
}

fn is_equal(a: Int, b: Int) -> Bool {
  a == b
}

pub fn main() {
  let no = False
  assert cause(fn() {
      let assert Ok(n) = Error("boom")
      n
    })
    == failure.LetAssert(dynamic.cast(Error("boom")))
  assert cause(fn() { assert 1 + 2 == 4 })
    == failure.BinaryOperator(
      "==",
      Evaluated(dynamic.cast(3), False),
      Evaluated(dynamic.cast(4), True),
    )
  assert cause(fn() { assert no && True })
    == failure.BinaryOperator(
      "&&",
      Evaluated(dynamic.cast(False), False),
      Unevaluated,
    )
  assert cause(fn() { assert is_equal(1 + 2, 4) })
    == failure.FunctionCall([
      Evaluated(dynamic.cast(3), False),
      Evaluated(dynamic.cast(4), True),
    ])
  assert cause(fn() { assert no })
    == failure.Expression(Evaluated(dynamic.cast(False), False))
  assert cause(fn() { panic }) == failure.Panic
}
"#,
    );
}
