// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, see `session`. The host is node, which links
//! the programs by the names that they export.

use super::{
    MAIN_MODULE, TEST_PACKAGE, WasmOutput, all_line_numbers, codegen_session, compile,
    failure_modules, unique_name, wasm_exports, wasm_function_imports,
};
use crate::config::{WasmFailure, WasmFunction, WasmStackOverflow, WebAssemblyConfig};
use crate::webassembly::{Error, Once, Place, Session};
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

/// The program with the main module `main`, which can import the module `name`
/// with the source `source`.
fn program(
    (name, source): (&str, &str),
    main: &str,
    session: &Session<'_>,
) -> Result<Vec<u8>, Error> {
    let mut deps = failure_modules();
    deps.push((TEST_PACKAGE, name, source));
    let lines = all_line_numbers(main, &deps);
    let (module, dep_modules) = compile(main, deps);
    codegen_session(&module, &dep_modules, &lines, &config(), Some(session))
}

/// The first program of a session, which computes `values`.
fn first(values_module: &str, main: &str) -> Result<Vec<u8>, Error> {
    let session = Session {
        place: Place::First,
        shared: &[],
        computes: Some(&values()),
    };
    program((VALUES, values_module), main, &session)
}

/// Runs a program with the main module `first_main`, which computes `values`,
/// and then a program for each of `mains`, which read it.
fn run(values_module: &str, first_main: &str, mains: &[&str]) -> WasmOutput {
    let session = Session {
        place: Place::Later {
            computed: &[values()],
        },
        shared: &[],
        computes: None,
    };
    let programs = std::iter::once(first(values_module, first_main))
        .chain(
            mains
                .iter()
                .map(|main| program((VALUES, values_module), main, &session)),
        )
        .map(|wasm| wasm.expect("wasm codegen failed"));
    run_programs(programs)
}

/// Runs the programs in order.
fn run_programs(programs: impl IntoIterator<Item = Vec<u8>>) -> WasmOutput {
    let dir = std::env::temp_dir().join(unique_name("gleam_wasm_session_test"));
    std::fs::create_dir_all(&dir).expect("failed to create the test directory");
    std::fs::write(dir.join("run.mjs"), RUNNER).expect("failed to write the runner");
    let mut command = std::process::Command::new("node");
    let _ = command.arg("--no-warnings").arg(dir.join("run.mjs"));
    for (index, wasm) in programs.into_iter().enumerate() {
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
fn exports_of_each_place() {
    let functions = shared(&["one", "two"]);
    let deps = "pub fn one() { 1 } pub fn two() { 2 } pub fn once() { #(1) }";
    let once = Once {
        module: SHARED.into(),
        function: "once".into(),
    };
    let later = Place::Later { computed: &[] };
    for (place, computes, expected) in [
        (
            Place::First,
            Some(&once),
            &["failure", "shared.one", "shared.two", "shared.once"][..],
        ),
        (Place::First, None, &["failure", "shared.one", "shared.two"]),
        (later, Some(&once), &["shared.once"]),
        (later, None, &[]),
    ] {
        let session = Session {
            place,
            shared: &functions,
            computes,
        };
        assert_eq!(session.exports(), expected);
        let wasm =
            program((SHARED, deps), "pub fn main() { 1 }", &session).expect("wasm codegen failed");
        let mut names: Vec<_> = wasm_exports(&wasm)
            .into_iter()
            .map(|(name, ..)| name)
            .filter(|name| name != "run" && name != "memory")
            .collect();
        names.sort();
        let mut expected = expected.to_vec();
        expected.sort();
        assert_eq!(names, expected);
    }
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
        place: Place::First,
        shared: &[],
        computes: None,
    };
    let codegen = |config| {
        codegen_session(
            &module,
            &dep_modules,
            &all_line_numbers("pub fn main() { 1 }", &[]),
            &config,
            Some(&session),
        )
    };
    assert_eq!(
        codegen(WebAssemblyConfig::default()),
        Err(Error::SessionWithoutException)
    );
    let counts_calls = WebAssemblyConfig {
        stack_overflow: WasmStackOverflow::Fail,
        ..config()
    };
    assert_eq!(
        codegen(counts_calls),
        Err(Error::SessionWithStackOverflowFail)
    );
}

const SHARED: &str = "shared";

fn shared(functions: &[&str]) -> Vec<WasmFunction> {
    functions
        .iter()
        .map(|function| WasmFunction {
            module: SHARED.into(),
            function: (*function).into(),
        })
        .collect()
}

/// The programs of a session that shares `functions` of the module `shared`.
/// The `main` of the first one does nothing, and does not import the module.
fn sharing(shared_module: &str, functions: &[&str], mains: &[&str]) -> Vec<Vec<u8>> {
    let functions = shared(functions);
    let session = |place| Session {
        place,
        shared: &functions,
        computes: None,
    };
    let later = session(Place::Later { computed: &[] });
    std::iter::once(("pub fn main() { Nil }", session(Place::First)))
        .chain(mains.iter().map(|main| (*main, later)))
        .map(|(main, session)| {
            program((SHARED, shared_module), main, &session).expect("wasm codegen failed")
        })
        .collect()
}

/// The names of the functions of `wasm` that are of the module `shared`.
fn shared_functions(wasm: &[u8]) -> Vec<String> {
    let mut names: Vec<_> = super::wasm_function_names(wasm)
        .into_iter()
        .filter(|name| name.starts_with("shared."))
        .collect();
    names.sort();
    names
}

#[test]
fn programs_share_a_function_that_prints() {
    let module = r#"
pub type Shape { Circle(radius: Int) Named(name: String, inner: Shape) }

pub fn print(shape: Shape) -> Shape {
  echo shape
  Named("outer", inner(shape))
}

fn inner(shape: Shape) { shape }
"#;
    let main = r#"
import shared.{Circle, Named}

pub fn main() {
  assert shared.print(Circle(1)) == Named("outer", Circle(1))
  shared.print(Named("a", Circle(2)))
}
"#;
    let programs = sharing(module, &["print"], &[main, main]);
    let [first, later @ ..] = programs.as_slice() else {
        panic!("a first program");
    };
    assert_eq!(shared_functions(first), ["shared.inner", "shared.print"]);
    for wasm in later {
        assert_eq!(shared_functions(wasm), ["shared.print"]);
        let imports = wasm_function_imports(wasm);
        assert!(imports.contains(&("repl".into(), "shared.print".into())));
    }
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    assert!(!output.stderr.contains("exit"), "{}", output.stderr);
    assert_eq!(output.stderr.matches("Circle(radius: 1)").count(), 2);
    assert_eq!(output.stderr.matches("Named(name: \"a\"").count(), 2);
}

/// A function that is called with a function literal is specialized for it, but
/// not when it is shared.
#[test]
fn shared_function_receives_a_closure() {
    let main = r#"
import shared

pub fn main() {
  let n = 10
  assert shared.twice(fn(x) { x + n }, 1) == 21
  assert shared.twice(fn(x) { x * 2 }, 1) == 4
}
"#;
    let programs = sharing(
        "pub fn twice(f: fn(Int) -> Int, x: Int) -> Int { f(f(x)) }",
        &["twice"],
        &[main],
    );
    let [_, later] = programs.as_slice() else {
        panic!("two programs");
    };
    assert_eq!(shared_functions(later), ["shared.twice"]);
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

#[test]
fn shared_function_is_a_value() {
    let main = r#"
import shared

const double = shared.double

fn apply(f: fn(Int) -> Int, x: Int) { f(x) }

pub fn main() {
  let functions = #(shared.double, double)
  assert functions.0(1) == 2
  assert functions.1(2) == 4
  assert apply(shared.double, 3) == 6
  assert apply(double, 4) == 8
}
"#;
    let programs = sharing(
        "pub fn double(x: Int) -> Int { x * 2 }",
        &["double"],
        &[main],
    );
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

#[test]
fn failure_goes_through_a_shared_function() {
    let module = r#"
import failure

pub fn fail() -> Nil { panic as "in shared" }

pub fn message(run: fn() -> Nil) -> Result(String, Nil) {
  let assert Error(failure) = failure.catch(run)
  failure.message
}
"#;
    let main = r#"
import failure
import shared

pub fn main() {
  let assert Error(failure) = failure.catch(shared.fail)
  assert failure.message == Ok("in shared")
  assert shared.message(fn() { panic as "in main" }) == Ok("in main")
  assert shared.message(shared.fail) == Ok("in shared")
}
"#;
    let uncaught = "import shared pub fn main() { shared.fail() }";
    let programs = sharing(module, &["fail", "message"], &[main]);
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
    let output = run_programs(sharing(module, &["fail", "message"], &[uncaught]));
    assert!(output.status.success(), "{}", output.stderr);
    assert!(output.stderr.contains("in shared"), "{}", output.stderr);
    assert!(output.stderr.contains("exit"), "{}", output.stderr);
}

#[test]
fn function_that_cannot_be_shared() {
    let module = r#"
@external(webassembly, "builtins", "inspect")
pub fn external(value: Int) -> String

pub fn generic(value: a) -> a { value }

pub fn good() -> Nil { Nil }

fn private() -> Nil { Nil }
"#;
    let codegen = |functions: &[&str], computes: Option<&Once>| {
        let functions = shared(functions);
        let session = Session {
            place: Place::First,
            shared: &functions,
            computes,
        };
        program((SHARED, module), "pub fn main() { 1 }", &session)
    };
    assert!(codegen(&["good"], None).is_ok());
    for name in ["external", "generic"] {
        let error = codegen(&["good", name], None).expect_err("an error");
        assert!(
            matches!(&error, Error::WrongSharedFunction { function, .. } if function == name),
            "got {error:?}"
        );
    }
    for name in ["private", "missing"] {
        assert_eq!(
            codegen(&[name], None),
            Err(Error::UnknownSharedFunction {
                module: SHARED.into(),
                function: name.into(),
            })
        );
    }
    let other_target = [WasmFunction {
        module: MAIN_MODULE.into(),
        function: "other".into(),
    }];
    let session = Session {
        place: Place::First,
        shared: &other_target,
        computes: None,
    };
    let main = r#"
@external(javascript, "./ffi.mjs", "other")
pub fn other() -> Int

pub fn main() { 1 }
"#;
    let error = program((SHARED, module), main, &session).expect_err("an error");
    assert!(
        matches!(&error, Error::WrongSharedFunction { function, .. } if function == "other"),
        "got {error:?}"
    );
    let repeated = Err(Error::RepeatedSharedFunction {
        module: SHARED.into(),
        function: "good".into(),
    });
    assert_eq!(codegen(&["good", "good"], None), repeated);
    let once = Once {
        module: SHARED.into(),
        function: "good".into(),
    };
    assert_eq!(codegen(&["good"], Some(&once)), repeated);
}
