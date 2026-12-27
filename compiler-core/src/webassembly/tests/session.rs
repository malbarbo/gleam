// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, see `session`. The host is node, which links
//! the programs by the names that they export.

use super::{
    TEST_PACKAGE, WasmOutput, all_line_numbers, codegen_session, compile, failure_modules,
    unique_name, wasm_exports, wasm_function_imports,
};
use crate::config::{WasmFailure, WebAssemblyConfig};
use crate::webassembly::{Error, FailureTag, Once, Session};
use pretty_assertions::assert_eq;

/// Runs the programs in order. A program that ends with an exit code other
/// than 0 publishes nothing, and the next one runs.
const RUNNER: &str = r#"
import { readFileSync } from "node:fs";
import { WASI } from "node:wasi";
const repl = {};
for (const path of process.argv.slice(2)) {
  const wasi = new WASI({ version: "preview1", returnOnExit: true });
  const { instance } = await WebAssembly.instantiate(readFileSync(path), {
    wasi_snapshot_preview1: wasi.wasiImport,
    repl,
  });
  const { memory, run, ...published } = instance.exports;
  wasi.finalizeBindings(instance, { memory: memory ?? new WebAssembly.Memory({ initial: 0 }) });
  try {
    run();
  } catch (error) {
    // The exit of WASI throws a symbol.
    if (typeof error !== "symbol") throw error;
    console.error("exit");
    continue;
  }
  Object.assign(repl, published);
}
"#;

const VALUES: &str = "values";

fn values() -> Once {
    Once {
        module: VALUES.into(),
        function: "values".into(),
    }
}

fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        ..WebAssemblyConfig::default()
    }
}

/// The program with the main module `main`, which can import `values`, the
/// module with the function `values` that the session computes once.
fn program(values: &str, main: &str, session: &Session<'_>) -> Result<Vec<u8>, Error> {
    let mut deps = failure_modules();
    deps.push((TEST_PACKAGE, VALUES, values));
    let lines = all_line_numbers(main, &deps);
    let (module, dep_modules) = compile(main, deps);
    codegen_session(&module, &dep_modules, &lines, &config(), Some(session))
}

/// The first program of a session, which computes `values`.
fn first(values_module: &str, main: &str) -> Result<Vec<u8>, Error> {
    let session = Session {
        computes: Some(&values()),
        computed: &[],
        tag: FailureTag::Defined,
    };
    program(values_module, main, &session)
}

/// Runs a program with the main module `first_main`, which computes `values`,
/// and then a program for each of `mains`, which read it.
fn run(values_module: &str, first_main: &str, mains: &[&str]) -> WasmOutput {
    let session = Session {
        computes: None,
        computed: &[values()],
        tag: FailureTag::Imported,
    };
    let programs = std::iter::once(first(values_module, first_main))
        .chain(
            mains
                .iter()
                .map(|main| program(values_module, main, &session)),
        )
        .map(|wasm| wasm.expect("wasm codegen failed"));
    let dir = std::env::temp_dir().join(unique_name("gleam_wasm_session_test"));
    std::fs::create_dir_all(&dir).expect("failed to create the test directory");
    std::fs::write(dir.join("run.mjs"), RUNNER).expect("failed to write the runner");
    let mut command = std::process::Command::new("node");
    let _ = command.arg("--no-warnings").arg(dir.join("run.mjs"));
    for (index, wasm) in programs.enumerate() {
        super::validate_wasm(&wasm);
        let path = dir.join(format!("{index}.wasm"));
        std::fs::write(&path, wasm).expect("failed to write a program");
        let _ = command.arg(path);
    }
    let output = command.output().expect("node not found");
    if output.status.success() {
        let _ = std::fs::remove_dir_all(&dir);
    }
    output.into()
}

const READ: &str = "import values pub fn main() { values.values() }";

#[test]
fn value_of_each_kind_of_type() {
    let values = r#"
pub type Color { Red Green }
pub type Shape { Circle(radius: Float) Square(side: Int) Dot }
pub type Tree { Leaf Node(left: Tree, value: Int, right: Tree) }
pub type Step { Step(next: fn(Step) -> Step, count: Int) }
pub type A { A(b: B, c: C) }
pub type B { B(f: fn() -> A) }
pub type C { C(f: fn() -> A) }

fn step(s: Step) { Step(..s, count: s.count + 1) }
fn a() { A(B(a), C(a)) }

pub fn values() {
  echo "computed"
  #(
    #(1, 2.5, "text", <<1, 2>>, [1, 2], Nil, True),
    #(Green, Circle(1.5), Dot, Node(Leaf, 3, Leaf)),
    fn(x) { x + 1 },
    Step(step, 1),
    a(),
  )
}
"#;
    // The second starts from the types that the first makes last.
    let main = r##"
import values.{B, C, Circle, Dot, Green, Leaf, Node, Red, Square}

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
  let c = C(fn() { values.values().4 })
  let assert C(_) = c.f().c
  let assert B(_) = c.f().c.f().b
  let #(simple, custom, add, step, _) = values.values()
  assert simple == #(1, 2.5, "text", <<1, 2>>, [1, 2], Nil, True)
  assert custom == #(Green, Circle(1.5), Dot, Node(Leaf, 3, Leaf))
  assert custom != #(Red, Square(1), Dot, Leaf)
  assert inspect(#(simple, custom)) == "#(#(1, 2.5, \"text\", <<1, 2>>, [1, 2], Nil, True), #(Green, Circle(radius: 1.5), Dot, Node(left: Leaf, value: 3, right: Leaf)))"
  assert add(1) == 2
  assert step.next(step.next(step)).count == 3
}
"##;
    let output = run(values, READ, &[main, main]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr.matches("computed").count(), 1);
    assert!(!output.stderr.contains("exit"), "{}", output.stderr);
}

/// The second program has no `panic`, and prints the failure and exits.
#[test]
fn closure_of_an_earlier_program_fails() {
    let values = r#"pub fn values() { #(fn() -> Int { panic as "boom" }) }"#;
    let output = run(
        values,
        READ,
        &["import values pub fn main() { values.values().0() }"],
    );
    assert!(output.status.success(), "{}", output.stderr);
    assert!(output.stderr.contains("boom"), "{}", output.stderr);
    assert!(output.stderr.contains("exit"), "{}", output.stderr);
}

#[test]
fn failure_of_a_closure_of_an_earlier_program_is_caught() {
    let values = r#"pub fn values() { #(fn() -> Int { panic as "boom" }) }"#;
    let main = r#"
import failure
import values

pub fn main() {
  let assert Error(failure) = failure.catch(values.values().0)
  assert failure.message == Ok("boom")
}
"#;
    let output = run(values, READ, &[main]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

/// Only the second program constructs a `Square` and shows a `Shape`.
#[test]
fn closure_receives_a_variant_that_only_a_later_program_makes() {
    let values = r#"
pub type Shape { Circle(Int) Square(Int, String) }

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn values() {
  #(fn(a: Shape, b: Shape) { a == b }, fn(a: Shape) { inspect(a) })
}
"#;
    let main = r#"
import values.{Square}

pub fn main() {
  let #(equal, show) = values.values()
  assert equal(Square(1, "a"), Square(1, "a"))
  assert !equal(Square(1, "a"), Square(1, "b"))
  assert show(Square(1, "a")) == "Square(1, \"a\")"
}
"#;
    let output = run(values, READ, &[main]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

#[test]
fn failure_leaves_the_value_without_being_computed() {
    let values = r#"
pub fn values() {
  echo "computed"
  let assert [x] = [1, 2]
  #(x)
}
"#;
    let main = r#"
import failure
import values

pub fn main() {
  let assert Error(_) = failure.catch(values.values)
  let assert Error(_) = failure.catch(values.values)
}
"#;
    let output = run(values, main, &[]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr.matches("computed").count(), 2);
}

/// The value with the type left open is read, and each other type evaluates
/// the body again.
#[test]
fn value_with_an_open_type() {
    let values = r#"pub fn values() { echo "computed" #(1, [], fn(x) { x }) }"#;
    let open = r#"
import values

pub fn main() {
  let #(n, _, _) = values.values()
  assert n == 1
}
"#;
    let output = run(values, READ, &[open, open]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr.matches("computed").count(), 1);

    let types = r#"
import values

fn ints() -> #(Int, List(Int), fn(Int) -> Int) { values.values() }
fn strings() -> #(Int, List(String), fn(String) -> String) { values.values() }

pub fn main() {
  assert [ints().2(1), ..ints().1] == [1]
  assert [strings().2("a"), ..strings().1] == ["a"]
}
"#;
    let output = run(values, READ, &[types]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr.matches("computed").count(), 5);
}

#[test]
fn program_exports_only_what_the_session_uses() {
    let wasm = first(
        "pub fn values() { #(1) }",
        r#"
pub type Color { Red Green }
pub const one = 1
pub fn run() { 1 }
pub fn memory() { [] }
pub fn main() { Nil }
"#,
    )
    .expect("wasm codegen failed");
    let mut names: Vec<_> = wasm_exports(&wasm)
        .into_iter()
        .map(|(name, ..)| name)
        .collect();
    names.sort();
    assert_eq!(names, ["failure", "memory", "run", "values.values"]);
    let modules: Vec<_> = wasm_function_imports(&wasm)
        .into_iter()
        .map(|(module, _)| module)
        .collect();
    assert!(!modules.contains(&"repl".to_string()));
}

#[test]
fn value_that_can_be_null() {
    for body in ["1", "Nil", "[1]"] {
        let error = first(&format!("pub fn values() {{ {body} }}"), READ).expect_err("an error");
        assert!(
            matches!(&error, Error::WrongOnceFunction { module, .. } if module == VALUES),
            "got {error:?}"
        );
    }
}

/// Another program can make any value of `T`, so the equality needs the one
/// of a type without end.
#[test]
fn equality_of_a_type_that_grows() {
    let error = first(
        "pub type T(a) { T(a, List(T(#(a, a)))) } pub fn values() { #(T(1, [])) }",
        "import values pub fn main() { values.values() == values.values() }",
    )
    .expect_err("an error");
    assert!(matches!(error, Error::TypeTooLarge { .. }), "got {error:?}");
}

#[test]
fn session_without_exception() {
    let (module, dep_modules) = compile("pub fn main() { 1 }", vec![]);
    let session = Session {
        computes: None,
        computed: &[],
        tag: FailureTag::Defined,
    };
    let error = codegen_session(
        &module,
        &dep_modules,
        &all_line_numbers("pub fn main() { 1 }", &[]),
        &WebAssemblyConfig::default(),
        Some(&session),
    )
    .expect_err("an error");
    assert_eq!(error, Error::SessionWithoutException);
}
