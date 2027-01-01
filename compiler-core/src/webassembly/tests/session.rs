// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The programs of a session, see `session`. The host is node, which links
//! the programs by the names that they export.

use super::global::GLOBAL;
use super::{
    DYNAMIC, MAIN_MODULE, TEST_PACKAGE, WASM_TRY, WasmOutput, all_line_numbers, codegen_session,
    compile, failure_modules, run_also_with_big, unique_name, wasm_exports, wasm_function_imports,
    wasm_global_imports,
};
use crate::config::{WasmFailure, WasmFunction, WasmStackOverflow, WebAssemblyConfig};
use crate::webassembly::{Error, Generated, Once, OnceValue, Place, Session};
use pretty_assertions::assert_eq;
use src_span::SrcSpan;
use std::collections::HashSet;

/// Runs the programs in order. A program that ends with an exit code other
/// than 0 publishes nothing, and the next one runs. A write to the descriptor 9
/// throws, as the trap of a Stop, inside the Rust that calls it, and the program
/// ends too. It prints the address of the bytes, which is in the stack of Rust.
/// `env.check_interrupt` asks for a Stop in the third time that a program calls it.
const RUNNER: &str = r#"
import { readFileSync } from "node:fs";
import { WASI } from "node:wasi";
const repl = {};
let asked = 0;
const env = { wasm_try, check_interrupt: () => (++asked >= 3 ? 1 : 0) };
for (const path of process.argv.slice(2)) {
  const wasi = new WASI({ version: "preview1", returnOnExit: true });
  const { instance } = await WebAssembly.instantiate(readFileSync(path), {
    wasi_snapshot_preview1: {
      ...wasi.wasiImport,
      fd_write(fd, address, ...args) {
        if (fd === 9) {
          console.error(address);
          throw Symbol("stop");
        }
        return wasi.wasiImport.fd_write(fd, address, ...args);
      },
    },
    env,
    repl,
  });
  const { run, ...published } = instance.exports;
  wasi.finalizeBindings(instance);
  asked = 0;
  try {
    run();
  } catch (error) {
    if (asked >= 3 && error.message === "unreachable") {
      console.error("stopped");
      continue;
    }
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
        value: OnceValue::FunctionOrName,
        location: LOCATION,
    }
}

/// Nothing reads the place but the error.
const LOCATION: SrcSpan = SrcSpan { start: 1, end: 2 };

pub(super) fn config() -> WebAssemblyConfig {
    WebAssemblyConfig {
        failure: WasmFailure::Exception,
        ..WebAssemblyConfig::default()
    }
}

/// The program with the main module `main`, which can import the module `name`
/// with the source `source`.
fn program(module: (&str, &str), main: &str, session: &Session<'_>) -> Result<Generated, Error> {
    program_with(&config(), module, main, session)
}

/// Like `program`, with the configuration `config`.
fn program_with(
    config: &WebAssemblyConfig,
    (name, source): (&str, &str),
    main: &str,
    session: &Session<'_>,
) -> Result<Generated, Error> {
    let mut deps = failure_modules();
    deps.push((TEST_PACKAGE, "gleam/dynamic", DYNAMIC));
    deps.push((TEST_PACKAGE, name, source));
    let lines = all_line_numbers(main, &deps);
    let (module, dep_modules) = compile(main, deps);
    codegen_session(&module, &dep_modules, &lines, config, Some(session))
}

/// The first program of a session, which computes `source` as
/// `values`, with the definitions `types` in its module.
fn first_computes(types: &str, source: &str, value: OnceValue) -> Result<Generated, Error> {
    let once = Once { value, ..values() };
    let session = Session {
        place: Place::First,
        shared: &[],
        computes: Some(&once),
    };
    let module = format!("{types} pub fn values() {{ #({source}) }}");
    program((VALUES, &module), READ, &session)
}

/// The first program of a session, which computes `values`.
fn first(values_module: &str, main: &str) -> Result<Generated, Error> {
    first_with(&config(), values_module, main)
}

/// Like `first`, with the configuration `config`.
fn first_with(
    config: &WebAssemblyConfig,
    values_module: &str,
    main: &str,
) -> Result<Generated, Error> {
    let session = Session {
        place: Place::First,
        shared: &[],
        computes: Some(&values()),
    };
    program_with(config, (VALUES, values_module), main, &session)
}

/// Runs a program with the main module `first_main`, which computes `values`,
/// and then a program for each of `mains`, which read it. It also runs them with
/// an `Int` of any size, which has to print the same.
fn run(values_module: &str, first_main: &str, mains: &[&str]) -> WasmOutput {
    run_also_with_big(config(), |config| {
        run_with(&config, values_module, first_main, mains)
    })
}

fn run_with(
    config: &WebAssemblyConfig,
    values_module: &str,
    first_main: &str,
    mains: &[&str],
) -> WasmOutput {
    run_programs(programs_of_values(config, values_module, first_main, mains))
}

/// The programs of `run`.
pub(super) fn programs_of_values(
    config: &WebAssemblyConfig,
    values_module: &str,
    first_main: &str,
    mains: &[impl AsRef<str>],
) -> Vec<Vec<u8>> {
    let first = first_with(config, values_module, first_main).expect("wasm codegen failed");
    programs_after(first, mains, |main, place| {
        let session = Session {
            place,
            shared: &[],
            computes: None,
        };
        program_with(config, (VALUES, values_module), main, &session)
    })
}

/// The program `first` and one for each of `mains`, which `generate` gives. Each
/// one can import what the ones before it export.
fn programs_after(
    first: Generated,
    mains: &[impl AsRef<str>],
    generate: impl Fn(&str, Place<'_>) -> Result<Generated, Error>,
) -> Vec<Vec<u8>> {
    let mut exported = HashSet::from_iter(first.exports);
    let mut programs = vec![first.wasm];
    for main in mains {
        let place = Place::Later {
            exported: &exported,
        };
        let program = generate(main.as_ref(), place).expect("wasm codegen failed");
        exported.extend(program.exports);
        programs.push(program.wasm);
    }
    programs
}

/// Runs the programs in order.
pub(super) fn run_programs(programs: impl IntoIterator<Item = Vec<u8>>) -> WasmOutput {
    let dir = std::env::temp_dir().join(unique_name("gleam_wasm_session_test"));
    std::fs::create_dir_all(&dir).expect("failed to create the test directory");
    std::fs::write(dir.join("run.mjs"), format!("{RUNNER}{WASM_TRY}"))
        .expect("failed to write the runner");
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

pub(super) const READ: &str = "import values pub fn main() { values.values() }";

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

/// The value is computed once, and read at any type.
#[test]
fn value_with_an_open_type() {
    let values = r#"
@external(webassembly, "builtins", "Dict")
pub type Dict(k, v)

@external(webassembly, "builtins", "dict_new")
fn dict_new() -> Dict(k, v)

@external(webassembly, "builtins", "dict_insert")
pub fn insert(dict: Dict(k, v), key: k, value: v) -> Dict(k, v)

@external(webassembly, "builtins", "dict_delete")
fn delete(dict: Dict(k, v), key: k) -> Dict(k, v)

@external(webassembly, "builtins", "dict_map_values")
fn map_values(dict: Dict(k, v), with: fn(k, v) -> a) -> Dict(k, a)

pub type Three(a) { None3 One(a) Two(a, Int) }
pub type Box(a) { Box(Int, List(a), Result(a, Nil)) }
pub type Shared(a) { Left(items: List(a), n: Int) Right(items: List(a)) }

pub fn values() {
  echo "computed"
  #(
    #(Ok(1), Error(Ok([])), None3, [None3]),
    #(Box(3, [], Error(Nil)), Left([], 1), [[]]),
    #(dict_new(), map_values(delete(insert(dict_new(), 1, 2), 1), fn(_, _) { [] })),
    fn(x: Int) { x + 1 },
  )
}
"#;
    let open = r#"
import values

pub fn main() {
  let #(data, _, _, _) = values.values()
  assert data.0 == Ok(1)
}
"#;
    // Each type of the variables, and a value of it.
    let read = |type_: &str, value: &str| {
        format!(
            r#"
import values.{{
  type Box, type Dict, type Shared, type Three, Box, Left, None3, One, Right, Two,
  insert,
}}

type T = {type_}

fn read() -> #(
  #(Result(Int, T), Result(Nil, Result(List(T), T)), Three(T), List(Three(T))),
  #(Box(T), Shared(T), List(List(T))),
  #(Dict(T, T), Dict(Int, List(T))),
  fn(Int) -> Int,
) {{
  values.values()
}}

pub fn main() {{
  let value = {value}
  let #(#(ok, error, none, nones), #(box, left, lists), #(empty, emptied), add) = read()
  assert ok == Ok(1) && ok != Error(value)
  assert error == Error(Ok([])) && error != Error(Error(value))
  assert none == None3 && none != One(value)
  assert [Two(value, 1), ..nones] == [Two(value, 1), None3]
  assert box == Box(3, [], Error(Nil)) && box != Box(3, [value], Ok(value))
  assert left == Left([], 1) && left != Right([value])
  assert [[value], ..lists] == [[value], []]
  assert insert(empty, value, value) != empty
  assert insert(emptied, 2, [value]) != emptied
  assert add(1) == 2
}}
"#
        )
    };
    let mains = [
        open.to_string(),
        read("Int", "1"),
        read("String", "\"a\""),
        read("Nil", "Nil"),
        read("#(Float, Nil)", "#(1.5, Nil)"),
    ];
    let mains: Vec<_> = mains.iter().map(String::as_str).collect();
    let output = run(values, READ, &mains);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(
        output.stderr.matches("computed").count(),
        1,
        "{}",
        output.stderr
    );
    assert!(!output.stderr.contains("exit"), "{}", output.stderr);
}

/// The closure is only in a variant, so the union is not in its rec group.
#[test]
fn value_with_an_open_type_and_a_function_of_its_type() {
    let values = "
pub type Stream(a) { End More(next: fn(Stream(Int)) -> Stream(Int), items: List(a)) }
pub fn values() {
  echo \"computed\"
  #(More(fn(_) { End }, []), End)
}";
    let main = |type_: &str, item: &str| {
        format!(
            r#"
import values.{{type Stream, End, More}}

fn read() -> #(Stream({type_}), Stream({type_})) {{ values.values() }}

pub fn main() {{
  let assert More(next, items) = read().0
  assert [{item}, ..items] == [{item}]
  assert next(End) == End
  assert read().1 == End
}}
"#
        )
    };
    let output = run(values, READ, &[&main("Int", "1"), &main("String", "\"a\"")]);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr.matches("computed").count(), 1);
}

/// Two types in one program, which imports the value once.
#[test]
fn value_with_an_open_type_at_two_types() {
    let main = r#"
import values

fn ints() -> #(List(Int)) { values.values() }
fn strings() -> #(List(String)) { values.values() }

pub fn main() {
  assert [1, ..ints().0] == [1]
  assert ["a", ..strings().0] == ["a"]
}
"#;
    let programs = programs_of_values(&config(), "pub fn values() { #([]) }", READ, &[main]);
    let imports = wasm_global_imports(programs.last().expect("a program"))
        .iter()
        .filter(|(_, name)| name == "values.values")
        .count();
    assert_eq!(imports, 1);
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

/// The code of a function depends on its type, so only a value that is a
/// function is made again at each type.
#[test]
fn function_with_an_open_type_in_a_value() {
    let compute = |source, value| {
        first_computes(
            "
pub type Box(a) { Box(run: fn(a) -> a) Empty }
pub type Own(a) { Own(next: fn(Own(Int)) -> Own(String), items: List(a)) }
pub type Stream(a) { End More(next: fn(Stream(Int)) -> Stream(Int), items: List(a)) }
pub type Grows(a) { Grows(List(Grows(#(a, a))), fn(a) -> a) Stop }
fn make() { fn(x) { x } }",
            source,
            value,
        )
    };
    for value in [
        "fn(x) { x }",
        "[fn(x) { x }]",
        "make()",
        "Box(fn(x) { x })",
        "#([], fn(own) { case own { Own(..) -> own } })",
        "Own(fn(_) { panic }, [])",
    ] {
        let error = compute(value, OnceValue::Expression).expect_err(value);
        assert!(
            matches!(
                &error,
                Error::OpenFunctionInOnce { module, location: LOCATION } if module == VALUES
            ),
            "{value}: got {error:?}"
        );
    }
    for value in [
        "fn(x: Int) { x }",
        "#([], fn(items: List(Int)) { items })",
        "#([], fn(pair: #(Int, Int)) { pair.0 })",
        "End",
        "More(fn(_) { End }, [])",
        "Empty",
        "Stop",
    ] {
        assert!(compute(value, OnceValue::Expression).is_ok(), "{value}");
    }
    assert!(compute("fn(x) { x }", OnceValue::FunctionOrName).is_ok());
    assert!(compute("[fn(x) { x }]", OnceValue::FunctionOrName).is_err());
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
    .expect("wasm codegen failed")
    .wasm;
    let mut names: Vec<_> = wasm_exports(&wasm)
        .into_iter()
        .map(|(name, ..)| name)
        .collect();
    names.sort();
    assert_eq!(
        names,
        [
            "failure",
            "memory",
            "run",
            "stack_pointer",
            "state",
            "values.values"
        ]
    );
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
        value: OnceValue::Expression,
        location: LOCATION,
    };
    let later = Place::Later {
        exported: &HashSet::new(),
    };
    for (place, computes, expected) in [
        (
            Place::First,
            Some(&once),
            &[
                "memory",
                "stack_pointer",
                "failure",
                "state",
                "shared.one",
                "shared.two",
                "shared.once",
            ][..],
        ),
        (
            Place::First,
            None,
            &[
                "memory",
                "stack_pointer",
                "failure",
                "state",
                "shared.one",
                "shared.two",
            ],
        ),
        (later, Some(&once), &["shared.once"]),
        (later, None, &[]),
    ] {
        let session = Session {
            place,
            shared: &functions,
            computes,
        };
        let Generated {
            wasm,
            mut exports,
            leaves_values,
        } = program((SHARED, deps), "pub fn main() { 1 }", &session).expect("wasm codegen failed");
        assert_eq!(
            leaves_values,
            computes.is_some() || matches!(place, Place::First)
        );
        let mut names: Vec<_> = wasm_exports(&wasm)
            .into_iter()
            .map(|(name, ..)| name)
            .filter(|name| name != "run")
            // Every program has it, and only the first one gives it.
            .filter(|name| name != "memory" || matches!(place, Place::First))
            .collect();
        names.sort();
        let mut expected = expected.to_vec();
        expected.sort();
        assert_eq!(names, expected);
        exports.sort();
        assert_eq!(exports, expected);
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
    let generate = |main: &str, place: Place<'_>| {
        let session = Session {
            place,
            shared: &functions,
            computes: None,
        };
        program((SHARED, shared_module), main, &session)
    };
    let first = generate("pub fn main() { Nil }", Place::First).expect("wasm codegen failed");
    programs_after(first, mains, generate)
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
        value: OnceValue::Expression,
        location: LOCATION,
    };
    assert_eq!(codegen(&["good"], Some(&once)), repeated);
}

/// The functions of the memory and of the arena.
const MEMORY: &str = r#"
pub type I32

@external(webassembly, "builtins", "arena_base")
pub fn arena_base() -> I32
@external(webassembly, "builtins", "arena_mark")
pub fn arena_mark() -> I32
@external(webassembly, "builtins", "arena_alloc")
pub fn arena_alloc(size: I32) -> I32
@external(webassembly, "builtins", "memory_load_u32")
pub fn load(address: I32) -> I32
@external(webassembly, "builtins", "memory_store_u32")
pub fn store(address: I32, value: I32) -> Nil
@external(webassembly, "builtins", "i32_to_int")
pub fn to_int(n: I32) -> Int
@external(webassembly, "builtins", "int_to_i32")
pub fn to_i32(n: Int) -> I32
@external(webassembly, "builtins", "io_print")
pub fn print(descriptor: Int, text: String) -> Nil

/// Allocates `size` bytes and gives the address of the last 8.
pub fn grow(size: Int) -> Int {
  to_int(arena_alloc(to_i32(size))) + size - 8
}
"#;

/// The programs of a session that shares `functions` of `MEMORY`, whose module
/// is `shared`.
fn with_memory(functions: &[&str], mains: &[&str]) -> Vec<Vec<u8>> {
    sharing(MEMORY, functions, mains)
}

fn assert_success(output: &WasmOutput) {
    assert!(output.status.success(), "{}", output.stderr);
    assert_eq!(output.stderr, "");
}

/// The first program does not use the memory, and exports it with the data that
/// the text of a float uses.
#[test]
fn only_the_first_program_defines_the_memory() {
    let main = r#"
import shared
@external(webassembly, "builtins", "float_to_string")
fn text(value: Float) -> String
pub fn main() { shared.print(1, text(0.1)) }
"#;
    let programs = with_memory(&[], &[main, "pub fn main() { 1 }"]);
    for (index, wasm) in programs.iter().enumerate() {
        let mut memories = 0;
        let mut globals = 0;
        let mut data = 0;
        for payload in wasmparser::Parser::new(0).parse_all(wasm) {
            #[expect(
                clippy::wildcard_enum_match_arm,
                reason = "Only these sections matter."
            )]
            match payload.expect("valid wasm") {
                wasmparser::Payload::MemorySection(reader) => memories += reader.count(),
                wasmparser::Payload::DataSection(reader) => {
                    data += reader
                        .into_iter()
                        .map(|data| data.expect("valid wasm").kind)
                        .filter(|kind| matches!(kind, wasmparser::DataKind::Active { .. }))
                        .count();
                }
                wasmparser::Payload::GlobalSection(reader) => {
                    // The stack pointer is the only one with this value.
                    globals += reader
                        .into_iter()
                        .map(|global| global.expect("valid wasm").init_expr)
                        .filter(|init| {
                            matches!(
                                init.get_operators_reader().read(),
                                Ok(wasmparser::Operator::I32Const { value: 1048576 })
                            )
                        })
                        .count();
                }
                _ => {}
            }
        }
        let defined = u32::from(index == 0);
        assert_eq!((memories, globals), (defined, defined as usize), "{index}");
        assert_eq!(data > 0, index == 0, "{index}");
        let exports: Vec<_> = wasm_exports(wasm).into_iter().map(|e| e.0).collect();
        assert!(exports.contains(&"memory".into()), "{index}: {exports:?}");
        assert_eq!(exports.contains(&"stack_pointer".into()), index == 0);
    }
    let output = run_programs(programs);
    assert_success(&output);
    assert_eq!(output.stdout, "0.1");
}

#[test]
fn a_program_reads_what_an_earlier_one_wrote() {
    let write = r#"
import shared
pub fn main() { shared.store(shared.arena_alloc(shared.to_i32(8)), shared.to_i32(77)) }
"#;
    let read = r#"
import shared
pub fn main() {
  assert shared.to_int(shared.load(shared.arena_base())) == 77
}
"#;
    assert_success(&run_programs(with_memory(&[], &[write, read])));
}

const ARENA_IS_EMPTY: &str = r#"
import shared
pub fn main() {
  assert shared.to_int(shared.arena_mark()) == shared.to_int(shared.arena_base())
}
"#;

#[test]
fn a_program_starts_with_the_arena_empty() {
    let leak = r#"
import shared
pub fn main() { shared.grow(1000) }
"#;
    assert_success(&run_programs(with_memory(&[], &[leak, ARENA_IS_EMPTY])));
}

/// The text of the print stays in the arena, and the frames of its functions in
/// the stack of Rust.
#[test]
fn a_trap_in_rust_leaves_nothing_for_the_next_program() {
    let trap = r#"
import shared
pub fn main() { shared.print(9, "text") }
"#;
    let programs = with_memory(&[], &[trap, ARENA_IS_EMPTY, trap, trap]);
    let output = run_programs(programs);
    assert!(output.status.success(), "{}", output.stderr);
    let (stop, _) = output.stderr.split_once("exit\n").expect("a stop");
    assert_eq!(output.stderr, format!("{stop}exit\n").repeat(3));
    assert_eq!(output.stdout, "");
}

#[test]
fn a_shared_function_grows_the_memory_in_the_middle_of_a_program() {
    let main = r#"
import shared

pub fn main() {
  let address = shared.to_i32(shared.grow(8_000_000))
  shared.store(address, shared.to_i32(5))
  assert shared.to_int(shared.load(address)) == 5
  shared.print(1, "ok")
}
"#;
    let output = run_programs(with_memory(&["grow"], &[main, main]));
    assert_success(&output);
    assert_eq!(output.stdout, "okok");
}

/// The module of `values` in the tests of the equality of functions.
const FUNCTIONS: &str = r#"
pub type W { W(Int) }
pub type P(a) { P(value: a) }

@external(webassembly, "builtins", "inspect")
pub fn show(value: a) -> String
@external(webassembly, "builtins", "inspect")
pub fn show_again(value: a) -> String

pub fn inc(x: Int) { x + 1 }
pub fn dec(x: Int) { x - 1 }
pub fn id(x: a) -> a { x }
pub fn make() { fn(x: Int) { x } }
pub const constant = #(inc, W)
"#;

fn functions(values: &str) -> String {
    format!("{FUNCTIONS} pub fn values() {{ {values} }}")
}

/// The function of a module, a constructor and an external are the same in
/// every program, and each evaluation of an `fn` is another function.
#[test]
fn functions_are_equal_between_programs() {
    let values = functions(
        "let p: fn(Int) -> P(Int) = P
  let at_int: fn(Int) -> Int = id
  let at_string: fn(String) -> String = id
  let show: fn(Int) -> String = show
  #(inc, dec, W, p, at_int, show, make(), #(at_string, 1), constant, [inc])",
    );
    let main = r#"
import values.{type P, P, W, constant, dec, id, inc, make, show, show_again}

const local = inc

fn equal(a: a, b: a) { a == b }

pub fn main() {
  let #(f_inc, f_dec, w, p, f_id, f_show, made, #(id_again, _), pair, list) =
    values.values()
  assert equal(f_inc, inc) && equal(f_inc, local) && equal(list, [inc])
  assert equal(pair, constant) && equal(pair, #(inc, W))
  assert equal(f_dec, dec) && !equal(f_inc, dec) && !equal(f_dec, inc)
  assert equal(w, W) && !equal(w, fn(x) { W(x) })
  let p: fn(Int) -> P(Int) = p
  assert equal(p, P)
  let f_id: fn(Int) -> Int = f_id
  assert equal(f_id, id) && !equal(f_id, inc)
  let id_again: fn(String) -> String = id_again
  assert equal(id_again, id)
  let f_show: fn(Int) -> String = f_show
  assert equal(f_show, show) && equal(f_show, show_again)
  assert equal(made, made) && !equal(made, make())
  assert f_inc(1) == 2 && w(1) == W(1) && p(1) == P(1) && f_show(1) == "1"
}
"#;
    let output = run(&values, READ, &[main, main]);
    assert_success(&output);
}

/// The value of `let k = fn(x) { x }` at one type is the same in every program.
#[test]
fn function_with_an_open_type_is_equal_to_itself() {
    let main = r#"
import values

fn int() -> fn(Int) -> Int { values.values().0 }
fn string() -> fn(String) -> String { values.values().0 }

pub fn main() {
  assert int() == int() && string() == string()
"#;
    let set = format!("{main} values.global_set(values.cast(int())) }}");
    let get = format!("{main} assert values.global_get() == values.cast(int()) }}");
    let values = format!("{GLOBAL} pub fn values() {{ #(fn(x) {{ x }}) }}");
    let output = run(&values, READ, &[&set, &get]);
    assert_success(&output);
}

/// The global is one for the session, also for a closure of an earlier program,
/// and a program that sets it gives its closures.
#[test]
fn programs_share_the_global() {
    let values = format!(
        "{GLOBAL}
pub fn set(value: Dynamic) -> Nil {{ global_set(value) }}
pub fn inc(x: Int) {{ x + 1 }}
pub fn values() {{ #(set, global_get) }}"
    );
    let set = "import values pub fn main() { values.set(values.cast(values.inc)) }";
    let get = r#"
import values

pub fn main() {
  assert values.global_get() == values.cast(values.inc)
  let #(set, get) = values.values()
  set(values.cast(1))
  assert values.global_get() == values.cast(1)
  values.set(values.cast(2))
  assert get() == values.cast(2)
}
"#;
    let output = run(&values, READ, &[set, get]);
    assert_success(&output);
}

/// A closure of an earlier program sets the global with a function that only the
/// second program has as a value.
#[test]
fn closure_of_an_earlier_program_sets_the_global() {
    let values = format!(
        "{GLOBAL}
pub fn inc(x: Int) {{ x + 1 }}
pub fn values() {{ #(fn(value) {{ global_set(value) }}) }}"
    );
    let set = "import values pub fn main() { values.values().0(values.cast(values.inc)) }";
    let get =
        "import values pub fn main() { assert values.global_get() == values.cast(values.inc) }";
    let output = run(&values, READ, &[set, get]);
    assert_success(&output);
}

/// The functions of `inspect` with a hook and of `int_to_string` have the same
/// name in the WebAssembly module, with an `Int` of any size.
#[test]
fn externals_with_the_same_type_are_different() {
    let config = WebAssemblyConfig {
        inspect: Some(WasmFunction {
            module: VALUES.into(),
            function: "hook".into(),
        }),
        ..config()
    };
    let values = r#"
import gleam/dynamic.{type Dynamic}

@external(webassembly, "builtins", "inspect")
pub fn inspect(value: a) -> String
@external(webassembly, "builtins", "int_to_string")
pub fn to_string(value: Int) -> String

pub fn hook(_value: Dynamic) -> String { "hook" }
pub fn values() { #(inspect) }
"#;
    let main = r#"
import values

pub fn main() {
  let inspect: fn(Int) -> String = values.values().0
  let functions = [values.to_string, values.inspect]
  let assert [to_string, again] = functions
  assert inspect == again && inspect != to_string
  assert inspect(1) == "hook" && to_string(1) == "1"
}
"#;
    let output = run_also_with_big(config, |config| {
        run_with(&config, values, READ, &[main, main])
    });
    assert_success(&output);
}

/// The import of such a function is used as it is, and has no name.
#[test]
fn function_of_the_environment_is_a_value() {
    let functions = r#"
@external(webassembly, "env", "sqrt")
pub fn sqrt(value: Float) -> Float
pub fn values() { #(sqrt) }
"#;
    let program = first(functions, READ).expect("wasm codegen failed");
    let name = "external env sqrt: fn(Float) -> Float";
    assert!(program.exports.iter().any(|export| export == name));
}

/// Only a program that can leave a closure to the later ones exports it, and
/// only when no other one did.
#[test]
fn closures_that_a_program_exports() {
    let functions = functions("#(inc)");
    let main = "import values fn call(f: fn(Int) -> Int) { [f] }
        pub fn main() { call(values.inc) call(values.dec) }";
    let first = first(&functions, READ).expect("wasm codegen failed");
    let inc = "fn values.inc: fn(Int) -> Int";
    assert!(first.exports.iter().any(|name| name == inc));
    let exported = HashSet::from_iter(first.exports);
    let once = Once {
        module: VALUES.into(),
        function: "again".into(),
        value: OnceValue::Expression,
        location: LOCATION,
    };
    let module = format!("{functions} pub fn again() {{ #(inc, dec) }}");
    let generate = |computes| {
        let session = Session {
            place: Place::Later {
                exported: &exported,
            },
            shared: &[],
            computes,
        };
        program((VALUES, &module), main, &session).expect("wasm codegen failed")
    };
    assert_eq!(generate(None).exports, [""; 0]);
    let mut exports = generate(Some(&once)).exports;
    exports.sort();
    assert_eq!(exports, ["fn values.dec: fn(Int) -> Int", "values.again"]);
}

/// The types of the tests of the values whose type can have a function.
const EVENTS: &str = "
pub type Event(a) { NoEvent On(fn(a) -> a) }
pub type Config(a) { Config(name: String, event: Event(a)) }
pub type Tag(a) { Tag1 Tag2 }
pub type R { R(run: fn(#(List(Int), R)) -> #(List(String), R)) }
pub type Dicts { Dicts(run: fn(#(Dict(Int, Int), Dicts)) -> #(Dict(Int, String), Dicts)) }
pub type One { One(run: fn(#(List(Int), One)) -> Int) }
pub type P(a, b) { P(items: List(a), b: b) }
pub type Bx(a, b) { Bx(p: P(a, b)) }
pub type S { S(run: fn(P(Int, S)) -> P(String, S)) }

@external(webassembly, \"builtins\", \"Dict\")
pub type Dict(k, v)

@external(webassembly, \"builtins\", \"dict_new\")
pub fn dict_new() -> Dict(k, v)

@external(webassembly, \"builtins\", \"dict_insert\")
pub fn insert(dict: Dict(k, v), key: k, value: v) -> Dict(k, v)

pub const config = Config(\"c\", NoEvent)
pub fn id(x) { x }
pub fn make(name) { Config(name, NoEvent) }
pub fn on(f) { On(f) }
pub fn empty() -> List(fn(a) -> a) { [] }
";

fn computes(source: &str) -> Result<Generated, Error> {
    first_computes(EVENTS, source, OnceValue::Expression)
}

/// The value is the one of every type when it has no function with an open type,
/// also when its type can have one.
#[test]
fn value_without_a_function_that_its_type_can_have() {
    let values = [
        ("#(NoEvent, 1)", "#(Event(T), Int)"),
        ("[NoEvent]", "List(Event(T))"),
        ("Config(\"x\", NoEvent)", "Config(T)"),
        ("{ echo 1 NoEvent }", "Event(T)"),
        ("Config(..make(\"x\"), name: \"y\")", "Config(T)"),
        ("config", "Config(T)"),
        (
            "#(make(\"x\").event, NoEvent |> id)",
            "#(Event(T), Event(T))",
        ),
        (
            "case 1 { 2 -> panic _ -> [make(\"x\")] }",
            "List(Config(T))",
        ),
        ("insert(dict_new(), 1, NoEvent)", "Dict(Int, Event(T))"),
        ("empty()", "List(fn(T) -> T)"),
        ("#(Tag2, [])", "#(Tag(fn(T) -> T), List(T))"),
        (
            "#([], fn(x: #(Int, Int)) { x.0 })",
            "#(List(T), fn(#(Int, Int)) -> Int)",
        ),
        ("#([], One(fn(_) { 1 }))", "#(List(T), One)"),
        ("#([], 1, R(fn(_) { panic }))", "#(List(T), Int, R)"),
    ];
    let check = |value: &str, type_: &str| {
        assert!(computes(value).is_ok(), "{value}");
        let module = format!("{EVENTS} pub fn values() {{ #({value}) }}");
        let reads = ["Int", "String", "R"].map(|argument| {
            format!(
                "import values.{{type Config, type Dict, type Event, type One, type R, type Tag}}
type T = {argument}
fn read() -> #({type_}) {{ values.values() }}
pub fn main() {{ assert read() == read() }}"
            )
        });
        let output = run(&module, READ, &reads.each_ref().map(String::as_str));
        assert!(output.status.success(), "{value}: {}", output.stderr);
        assert!(
            !output.stderr.contains("exit"),
            "{value}: {}",
            output.stderr
        );
    };
    // Each value runs programs of its own.
    std::thread::scope(|scope| {
        for (value, type_) in values {
            let _ = scope.spawn(move || check(value, type_));
        }
    });
}

/// The type of the part is in the rec group of its function at two types, so the one
/// of the value is not the one of both.
#[test]
fn value_with_a_type_in_the_group_of_its_function() {
    for value in [
        "#([], R(fn(_) { panic }))",
        "[#([], R(fn(_) { panic }))]",
        "#(dict_new(), Dicts(fn(_) { panic }))",
        "Bx(P([], S(fn(_) { panic })))",
        "on(fn(x) { x })",
        "#(On, 1)",
        "#(id(_), 1)",
        "{ let f = fn(x) { x } Config(\"x\", On(f)) }",
    ] {
        assert!(
            matches!(computes(value), Err(Error::OpenFunctionInOnce { .. })),
            "{value}"
        );
    }
}

/// A function that an earlier program made, and this one calls, can give a value
/// with a function.
#[test]
fn value_from_a_function_of_an_earlier_program() {
    let once = |function: &str, value| Once {
        module: VALUES.into(),
        function: function.into(),
        value,
        location: LOCATION,
    };
    let module = format!(
        "{EVENTS}
pub fn on_values() {{ #(fn(f) {{ On(f) }}) }}
pub fn refused() {{ #(on_values().0(fn(x) {{ x }})) }}
pub fn accepted() {{ #(on_values().0(fn(x: Int) {{ x }})) }}"
    );
    let compute = |once: &Once, place| {
        let main = format!(
            "import values pub fn main() {{ values.{}() }}",
            once.function
        );
        let session = Session {
            place,
            shared: &[],
            computes: Some(once),
        };
        program((VALUES, &module), &main, &session)
    };
    let first = compute(&once("on_values", OnceValue::FunctionOrName), Place::First);
    let exported = HashSet::from_iter(first.expect("wasm codegen failed").exports);
    let later = Place::Later {
        exported: &exported,
    };
    assert!(matches!(
        compute(&once("refused", OnceValue::Expression), later),
        Err(Error::OpenFunctionInOnce { .. })
    ));
    assert!(compute(&once("accepted", OnceValue::Expression), later).is_ok());
}
