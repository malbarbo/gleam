// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `check = { module, run }`, see `checks`.

use itertools::Itertools;

use super::{TEST_PACKAGE, codegen_in, failure_modules, run_also_with_big, run_wasm_in};
use crate::config::{WasmCheck, WasmFailure, WasmFunction, WebAssemblyConfig};
use crate::webassembly::Error;

fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        check: Some(WasmCheck {
            module: "my/check".into(),
            run: "my/run".into(),
        }),
        ..WebAssemblyConfig::default()
    }
}

/// A check that the compiler does not change stops the program.
const CHECK: &str = r#"
pub fn eq(a: x, b: x) -> Bool {
  let _ = a == b
  panic as "a check that did not change"
}

pub fn near(a: Int, b b: Int, distance distance: Int) -> Bool {
  let _ = a - b < distance
  panic as "a check that did not change"
}

pub fn true(a: Bool) -> Bool {
  let _ = a
  panic as "a check that did not change"
}
"#;

/// Each check prints its place and what it gives.
const RUN: &str = r#"
import failure

@external(webassembly, "builtins", "int_to_string")
fn int_to_string(n: Int) -> String

fn run(file: String, name: String, at: Int, check: fn() -> Bool) -> Bool {
  let #(result, shown) = case failure.catch(check) {
    Ok(True) -> #(True, "ok")
    Ok(False) -> #(False, "false")
    Error(_) -> #(False, "error")
  }
  echo "check " <> file <> " " <> name <> ":" <> int_to_string(at) <> " " <> shown
  result
}

pub fn eq(file: String, name: String, at: Int, a: fn() -> x, b: fn() -> x) -> Bool {
  run(file, name, at, fn() { a() == b() })
}

pub fn near(
  file: String,
  name: String,
  at: Int,
  a: fn() -> Int,
  b: fn() -> Int,
  distance: fn() -> Int,
) -> Bool {
  run(file, name, at, fn() { a() - b() < distance() })
}

pub fn true(file: String, name: String, at: Int, a: fn() -> Bool) -> Bool {
  run(file, name, at, a)
}
"#;

/// The modules of the checks, and `deps`, which can import them.
fn with_checks<'a>(deps: Vec<(&'a str, &'a str, &'a str)>) -> Vec<(&'a str, &'a str, &'a str)> {
    let mut modules = failure_modules();
    modules.push((TEST_PACKAGE, "my/check", CHECK));
    modules.push((TEST_PACKAGE, "my/run", RUN));
    modules.extend(deps);
    modules
}

/// The checks that `src` and `deps` ran, each as `function:line result`, with
/// the file before when it is not the one of `src`.
#[track_caller]
fn checks_with(src: &str, deps: Vec<(&str, &str, &str)>, config: WebAssemblyConfig) -> Vec<String> {
    let deps = with_checks(deps);
    let result = run_also_with_big(config, |config| {
        run_wasm_in(TEST_PACKAGE, src, deps.clone(), config)
    });
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
    result
        .stderr
        .lines()
        .filter_map(|line| line.trim_matches('"').strip_prefix("check "))
        .map(|line| line.trim_start_matches("src/my/mod.gleam ").to_string())
        .collect_vec()
}

#[track_caller]
fn checks(src: &str) -> Vec<String> {
    checks_with(src, vec![], config())
}

/// A check has its place, a failure of an argument stays in the check, and the
/// next one runs. The arguments with a label can be in any order.
#[test]
fn calls() {
    let src = r#"import my/check.{eq as equal}
fn boom() -> Int { panic }
pub fn main() {
  check.eq(1, 1)
  check.eq(
    boom(),
    1,
  )
  equal("a", "b")
  let n = 5
  let f = fn() { check.near(1, distance: n, b: 2) }
  f()
  case check.true(n == 5) {
    True -> check.eq([n], [5])
    False -> False
  }
}
"#;
    assert_eq!(
        checks(src),
        [
            "main:4 ok",
            "main:5 error",
            "main:9 false",
            "main:11 ok",
            "main:13 ok",
            "main:14 ok"
        ]
    );
}

/// A check inside an argument of another one.
#[test]
fn nested_checks() {
    let src = r#"import my/check
pub fn main() {
  check.true(check.eq(check.true(True), check.eq(1, 2)))
}
"#;
    assert_eq!(
        checks(src),
        ["main:3 ok", "main:3 false", "main:3 false", "main:3 false"]
    );
}

/// The variable of a pipe and of a capture is an argument of the check.
#[test]
fn pipes_and_captures() {
    let src = r#"import my/check
fn add(a: Int, b: Int) -> Int { a + b }
fn apply(a, f) { f(a) }
pub fn main() {
  1 |> check.eq(1)
  1
  |> add(2)
  |> check.eq(1 |> add(2), _)
  let f = check.eq(_, 2)
  f(3)
  check.near(1, _, 5)(4)
  1 |> check.eq(1) |> check.eq(True) |> check.true
  True |> check.true
  1 |> check.near(2, 5) |> check.true |> check.eq(2 |> check.eq(2))
  use a <- apply(3)
  a |> check.eq(3)
}
"#;
    assert_eq!(
        checks(src),
        [
            "main:5 ok",
            "main:8 ok",
            "main:9 false",
            "main:11 ok",
            "main:12 ok",
            "main:12 ok",
            "main:12 ok",
            "main:13 ok",
            "main:14 ok",
            "main:14 ok",
            "main:14 ok",
            "main:14 ok",
            "main:16 ok"
        ]
    );
}

/// A check used as a value has the place where its name is written, also with
/// names of one letter side by side.
#[test]
fn values() {
    let src = r#"import my/check.{eq as e, near as n, true as t}
fn apply(f: fn(a, a) -> Bool, a: a, b: a) -> Bool { f(a, b) }
pub fn main() {
  apply(check.eq, 1, 1)
  apply(e, "a", "b")
  let fs = #(n,e,t,n)
  fs.0(1, 2, 3)
  fs.1(1, 1)
  fs.2(False)
  fs.3(9, 2, 3)
  let f = check.true
  f(True)
}
"#;
    assert_eq!(
        checks(src),
        [
            "main:4 ok",
            "main:5 false",
            "main:6 ok",
            "main:6 ok",
            "main:6 false",
            "main:6 false",
            "main:11 ok"
        ]
    );
}

/// A constant has a new function for each check, with no function in its place,
/// and a use of the constant has it too, in another module, through another
/// constant, in a guard and with two types.
#[test]
fn constants() {
    let table = r#"import my/check
pub type Box { Box(run: fn(Int, Int) -> Bool) }
pub const equal = check.eq
pub const list = [check.true,
  check.true]
pub const box = Box(check.eq)
pub const pair = #(1, equal, box)
const hidden: fn(Int, Int) -> Bool = check.eq
pub fn call_hidden() { hidden(1, 2) }
"#;
    let src = r#"import my/check
import my/table
const three = [3]
const here = [check.eq]
const again = table.equal
fn first(list: List(a)) -> a {
  let assert [first, ..] = list
  first
}
pub fn main() {
  table.equal(1, 1)
  table.equal("a", "b")
  again(three, [3])
  first(here)(1.0, 1.0)
  first(here)("a", "a")
  let assert [_, second] = table.list
  second(True)
  table.box.run(1, 2)
  table.pair.2.run(1, 1)
  table.pair.1([1], [])
  table.call_hidden()
  case True {
    a if a && table.list != [] -> check.true(a)
    _ -> False
  }
}
"#;
    assert_eq!(
        checks_with(src, vec![(TEST_PACKAGE, "my/table", table)], config()),
        [
            "src/my/table.gleam :3 ok",
            "src/my/table.gleam :3 false",
            "src/my/table.gleam :3 ok",
            ":4 ok",
            ":4 ok",
            "src/my/table.gleam :5 ok",
            "src/my/table.gleam :6 false",
            "src/my/table.gleam :6 ok",
            "src/my/table.gleam :3 false",
            "src/my/table.gleam :8 false",
            "main:23 ok"
        ]
    );
}

/// The type of a check in a generic function is the one of each use of the
/// function.
#[test]
fn generic_functions() {
    let src = r#"import my/check
fn same(a: a, b: a) -> Bool {
  let f = fn(x) { check.eq(x, b) }
  f(a) && a |> check.eq(b)
}
pub fn main() {
  same(1, 1)
  same("a", "a")
}
"#;
    assert_eq!(
        checks(src),
        ["same:3 ok", "same:4 ok", "same:3 ok", "same:4 ok"]
    );
}

/// The failure of an `assert` of a check does not show the file and the line,
/// which the program did not write, with the option `assert` and without it.
#[test]
fn asserts_of_checks() {
    let src = r#"import my/check
pub fn main() {
  assert check.eq(1, 1)
  assert 1 |> check.eq(1)
  assert check.eq(1, 2) as "different"
}
"#;
    let runner = r#"import failure
pub fn run(_: String, _: String, _: Int, assertion: fn() -> Nil) -> Nil {
  let _ = failure.catch(assertion)
  Nil
}
"#;
    let with_assert = WebAssemblyConfig {
        assert: Some(WasmFunction {
            module: "my/runner".into(),
            function: "run".into(),
        }),
        ..config()
    };
    let deps = vec![(TEST_PACKAGE, "my/runner", runner)];
    assert_eq!(
        checks_with(src, deps, with_assert),
        ["main:3 ok", "main:4 ok", "main:5 false"]
    );

    let result = run_wasm_in(TEST_PACKAGE, src, with_checks(vec![]), config());
    assert!(!result.status.success());
    let (_, failure) = result
        .stderr
        .rsplit_once("check src/my/mod.gleam main:5 false")
        .expect("the last check");
    insta::assert_snapshot!(failure);
}

/// A check in a module of another package, or in one that `run` imports, does
/// not change, so it stops the program.
#[test]
fn checks_that_do_not_change() {
    let other = "import my/check\npub fn f() { check.true(True) }";
    let deps = with_checks(vec![("other", "other", other)]);
    let src = "import other\npub fn main() { other.f() }";
    let result = run_wasm_in(TEST_PACKAGE, src, deps, config());
    assert!(
        result.stderr.contains("a check that did not change"),
        "{}",
        result.stderr
    );
}

fn check_error(check: &str, run: &str) -> Error {
    let deps = vec![
        (TEST_PACKAGE, "my/check", check),
        (TEST_PACKAGE, "my/run", run),
    ];
    codegen_in(TEST_PACKAGE, "pub fn main() { Nil }", deps, config())
        .expect_err("expected codegen error")
}

const EQ: &str = "pub fn eq(a: x, b: x) -> Bool { a == b }";

#[test]
fn unknown_modules() {
    for (module, run) in [("my/other", "my/run"), ("my/check", "my/other")] {
        let config = WebAssemblyConfig {
            check: Some(WasmCheck {
                module: module.into(),
                run: run.into(),
            }),
            ..config()
        };
        let deps = vec![(TEST_PACKAGE, "my/check", EQ), (TEST_PACKAGE, "my/run", "")];
        let error = codegen_in(TEST_PACKAGE, "pub fn main() { Nil }", deps, config)
            .expect_err("expected codegen error");
        assert!(
            matches!(
                error,
                Error::UnknownCheckModule { .. } | Error::UnknownHookFunction { .. }
            ),
            "got {error:?}"
        );
    }
}

/// `run` needs only the public functions of the module.
#[test]
fn unknown_run_function() {
    let error = check_error(&format!("{EQ}\nfn hidden() {{ Nil }}"), "");
    assert!(
        matches!(&error, Error::UnknownHookFunction { function, .. } if function == "eq"),
        "got {error:?}"
    );
}

/// The type variables have to be the same ones, not only at the same places.
#[test]
fn wrong_run_function_signature() {
    for run in [
        "pub fn eq(a: x, b: x) -> Bool { a == b }",
        "pub fn eq(_: String, _: String, _: Int, _: fn() -> x, _: fn() -> y) -> Bool { True }",
        "pub fn eq(_: String, _: String, _: Int, _: fn() -> Int, _: fn() -> Int) -> Bool { True }",
    ] {
        let error = check_error(EQ, run);
        assert!(
            matches!(error, Error::WrongHookFunctionSignature { .. }),
            "got {error:?} for {run}"
        );
    }
}

/// A record update in a constant copies the check of the base with its place in
/// the other module, where this module has another check.
#[test]
fn a_record_update_copies_the_check_of_another_module() {
    let table = r#"import my/check
pub type Box {
  Box(run: fn(Int, Int) -> Bool, name: String)
}
pub const base = Box(check.eq, "a")
"#;
    let start = r#"import my/check
import my/table.{Box}
"#;
    let near = "const t = [";
    let padding = table.find("check.eq").expect("the check") - start.len() - near.len() - 4;
    let src = format!(
        r#"{start}//{:padding$}
{near} check.near]
const other = Box(..table.base, name: "b")
pub fn main() {{
  let assert [near] = t
  near(1, 2, 3)
  other.run(1, 1)
  table.base.run(1, 2)
}}
"#,
        ""
    );
    assert_eq!(
        src.find("check.near"),
        table.find("check.eq"),
        "the two checks have the same place"
    );
    let results = checks_with(&src, vec![(TEST_PACKAGE, "my/table", table)], config())
        .into_iter()
        .map(|check| check.rsplit(' ').next().map(str::to_string))
        .collect_vec();
    assert_eq!(
        results,
        ["ok", "ok", "false"].map(|result| Some(result.to_string()))
    );
}
