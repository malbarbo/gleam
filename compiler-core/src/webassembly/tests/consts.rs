// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::{run_ok, run_wasm};

#[test]
fn const_int() {
    run_ok(
        r#"
const i1 = 10
const i2 = i1

pub fn main() {
    assert i1 == i2
}
"#,
    );
}

#[test]
fn const_float() {
    run_ok(
        r#"
const f1 = 20.0
const f2 = f1

pub fn main() {
    assert f1 == f2
}
"#,
    );
}

#[test]
fn const_bool() {
    run_ok(
        r#"
const b1 = True
const b2 = b1

pub fn main() {
    assert b1 == b2
}
"#,
    );
}

#[test]
fn const_string() {
    run_ok(
        r#"
const s1 = "abc"
const s2 = s1

pub fn main() {
    assert s1 == s2
}
"#,
    );
}

#[test]
fn const_list() {
    run_ok(
        r#"
const b1 = True
const l1 = [b1]
const l2 = l1

pub fn main() {
    assert l1 == l2
}
"#,
    );
}

#[test]
fn const_ok() {
    run_ok(
        r#"
const s1 = "abc"
const o1 = Ok(s1)
const o2 = o1

pub fn main() {
    assert o1 == o2
}
"#,
    );
}

#[test]
fn const_error() {
    run_ok(
        r#"
const f1 = 20.0
const e1 = Error(f1)
const e2 = e1

pub fn main() {
    assert e1 == e2
}
"#,
    );
}

#[test]
fn const_record_update() {
    run_ok(
        r#"
pub type Person {
    Person(name: String, age: Int)
}

const alice = Person("Alice", 30)
const bob = Person(..alice, name: "Bob")

pub fn main() {
    assert alice.name == "Alice"
    assert alice.age == 30
    assert bob.name == "Bob"
    assert bob.age == 30
}
"#,
    );
}

#[test]
fn const_string_concatenation() {
    run_ok(
        r#"
const greeting = "Hello, " <> "World!"
const prefix = "ab"
const full = prefix <> "cd"

pub fn main() {
    assert greeting == "Hello, World!"
    assert full == "abcd"
}
"#,
    );
}

#[test]
fn const_generic_function() {
    run_ok(
        r#"
fn identity(x: a) -> a {
  x
}

fn apply(f: fn(a) -> b, x: a) -> b {
  f(x)
}

const f = identity

const g = f

const h: fn(Int) -> Int = f

pub fn main() {
    assert f(1) == 1
    assert f("a") == "a"
    assert g(1.5) == 1.5
    assert h(2) == 2
    assert apply(f, 3) == 3
    assert apply(g, "b") == "b"
    let i: fn(Int) -> Int = f
    assert i == h
    assert i == identity
}
"#,
    );
}

#[test]
fn const_generic_constructor() {
    run_ok(
        r#"
type Box(a) {
  Box(value: a)
}

const make = Box

pub fn main() {
    assert make(1) == Box(1)
    assert make("a").value == "a"
}
"#,
    );
}

#[test]
fn const_generic_values() {
    run_ok(
        r#"
const empty = []

const nothing = Error(Nil)

pub fn main() {
    assert [1, ..empty] == [1]
    assert ["a", ..empty] == ["a"]
    let r: Result(Int, Nil) = nothing
    assert r == Error(Nil)
}
"#,
    );
}

#[test]
fn const_imported_generic_function() {
    let result = run_wasm(
        r#"
import thepackage/helpers.{f}

const g = helpers.f

pub fn main() {
    assert helpers.f(1) == 1
    assert f("a") == "a"
    assert g(1.5) == 1.5
    assert helpers.g(2) == 2
    assert helpers.f == f
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub fn identity(x: a) -> a {
  x
}

pub const f = identity

pub const g = f
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn const_typed_alias_of_generic_const() {
    run_ok(
        r#"
const empty = []
const pair = #([], Error(Nil))
const xs: List(Int) = empty
pub const ys: List(String) = empty
const p: #(List(Float), Result(Int, Nil)) = pair

pub fn main() {
    assert xs == []
    assert ys == []
    assert [1, ..xs] == [1]
    assert ["a", ..ys] == ["a"]
    assert p == #([], Error(Nil))
}
"#,
    );
}

#[test]
fn const_typed_alias_of_imported_generic_const() {
    let result = run_wasm(
        r#"
import thepackage/helpers

const xs: List(Int) = helpers.empty
const ys: List(String) = helpers.alias

pub fn main() {
    assert xs == []
    assert ys == []
    assert [1, ..xs] == [1]
    assert ["a", ..ys] == ["a"]
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub const empty = []

pub const alias = empty
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn const_constructors() {
    run_ok(
        r#"
type Point {
  Point(x: Int, y: Int)
}

const make = Point

const make_again = make

pub fn main() {
    assert make(1, 2) == Point(1, 2)
    assert make_again(1, 2).y == 2
    assert make == Point
}
"#,
    );
}

#[test]
fn const_nested_generic_values() {
    run_ok(
        r#"
fn identity(x: a) -> a {
  x
}

const empty = []

const pair = #(empty, 1)

const functions = [identity, identity]

pub fn main() {
    let #(l, n) = pair
    assert ["a", ..l] == ["a"]
    assert n == 1
    let #(m, _) = pair
    assert [1.5, ..m] == [1.5]
    let assert [f, ..] = functions
    assert f(2) == 2
    let assert [_, g] = functions
    assert g("b") == "b"
}
"#,
    );
}

#[test]
fn const_imported_generic_values() {
    let result = run_wasm(
        r#"
import thepackage/helpers.{empty}

const local = helpers.pair

pub fn main() {
    assert [1, ..empty] == [1]
    assert ["a", ..helpers.empty] == ["a"]
    let #(l, n) = local
    assert [1.5, ..l] == [1.5]
    assert n == 2
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub const empty = []

pub const pair = #(empty, 2)
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn aliased_imported_constructors() {
    let result = run_wasm(
        r#"
import thepackage/helpers.{type Wrapper, Empty as Nothing, Wrap as Box}

const make = Box

const boxed = Box(3)

const nothing = Nothing

fn unwrap(wrapper: Wrapper) -> Int {
    case wrapper {
        Box(value) -> value
        Nothing -> 0
    }
}

pub fn main() {
    let h = Box
    assert unwrap(Box(1)) == 1
    assert unwrap(h(2)) == 2
    assert unwrap(make(4)) == 4
    assert unwrap(boxed) == 3
    assert unwrap(nothing) == 0
    assert unwrap(Nothing) == 0
    assert h == make
    assert unwrap(helpers.make(5)) == 5
    assert unwrap(helpers.empty) == 0
    assert helpers.make == make
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub type Wrapper {
  Empty
  Wrap(Int)
}

pub const make = Wrap

pub const empty = Empty
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// The value of `x` is only constructed by its constant, which must record
/// that the program constructs values of `B` for its inspect (see
/// `constructed`).
#[test]
fn const_variant_only_in_constants() {
    run_ok(
        r#"
type T {
    A(Int)
    B(Float)
}

const x = B(1.0)
const w = [x]

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

pub fn main() {
    assert inspect(w) == "[B(1.0)]"
}
"#,
    );
}

/// A constant whose variant is inferred by a `case` is still a constant, not
/// a local variable that an anonymous function captures.
#[test]
fn const_with_inferred_variant_in_anonymous_function() {
    run_ok(
        r#"
type T {
    A(n: Int, name: String)
    B(n: Int)
}

const a = A(1, "x")

pub fn main() {
    let f = fn() {
        case a {
            A(..) -> a.name
            B(..) -> "b"
        }
    }
    assert f() == "x"
}
"#,
    );
}

/// As above, in an imported module, with another constant of the same name in
/// the main module.
#[test]
fn imported_const_with_inferred_variant() {
    let result = run_wasm(
        r#"
import other

const a = 7

pub fn main() {
    assert a == 7
    assert other.show() == "x"
}
"#,
        vec![(
            "my_package",
            "other",
            r#"
pub type T {
    A(n: Int, name: String)
    B(n: Int)
}

const a = A(1, "x")

pub fn show() -> String {
    case a {
        A(..) -> a.name
        B(..) -> "b"
    }
}
"#,
        )],
    );
    assert!(result.status.success(), "{}", result.stderr);
}

/// A guard of the clause reads a field of the variant that its pattern
/// infers, also of a constant that is the name of another one.
#[test]
fn const_with_inferred_variant_in_guard() {
    run_ok(
        r#"
type T {
    A(n: Int, name: String)
    B(n: Int)
}

const a = A(1, "x")

const b = a

pub fn main() {
    assert "x" == case a {
        A(..) if a.name == "x" -> a.name
        _ -> "b"
    }
    assert "x" == case b {
        A(..) if b.name == "x" -> b.name
        _ -> "b"
    }
}
"#,
    );
}

/// A constant that only other constants name is a value that the program makes:
/// the functions of its constructor have their code.
#[test]
fn record_constant_reached_through_a_constant() {
    let result = run_wasm(
        r#"
pub type Point {
    Point(x: Int, y: Int)
}

pub type Empty {
    Empty(Nil)
    Full(Int)
}

const point = Point(1, 2)

const empty = Empty(Nil)

const full = Full(3)

const points = [point]

const values = [empty, full]

pub fn main() {
    echo points
    echo values
}
"#,
        vec![],
    );
    assert!(result.status.success(), "{}", result.stderr);
    assert!(
        result.stderr.contains("\n[Point(x: 1, y: 2)]\n"),
        "{}",
        result.stderr
    );
    assert!(
        result.stderr.ends_with("\n[Empty(Nil), Full(3)]\n"),
        "{}",
        result.stderr
    );
}

/// The operators of the body of the function that the module `wasm` exports
/// as `name`.
fn exported_body(wasm: &[u8], name: &str) -> Vec<String> {
    let imports = super::wasm_function_imports(wasm).len();
    let (_, _, index) = super::wasm_exports(wasm)
        .into_iter()
        .find(|(export, kind, _)| export == name && *kind == wasmparser::ExternalKind::Func)
        .expect("the exported function");
    let mut bodies = vec![];
    for payload in wasmparser::Parser::new(0).parse_all(wasm) {
        if let wasmparser::Payload::CodeSectionEntry(body) = payload.expect("valid wasm") {
            bodies.push(body);
        }
    }
    let index = index as usize - imports;
    let mut reader = bodies
        .get(index)
        .expect("the body of the exported function")
        .get_operators_reader()
        .expect("valid wasm");
    let mut operators = vec![];
    while !reader.eof() {
        operators.push(format!("{:?}", reader.read().expect("valid wasm")));
    }
    operators
}

/// A use of a constant of another module reads its global, as one of the main
/// module does.
#[test]
fn use_of_a_constant_of_another_module_reads_its_global() {
    let wasm = super::compile_wasm(
        r#"
import thepackage/helpers

pub fn f() -> helpers.P {
  helpers.p
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub type P {
  P(a: Int, b: List(Int))
}

pub const p = P(1, [2, 3])
"#,
        )],
    );
    let body = exported_body(&wasm, "f");
    assert!(
        body.iter()
            .any(|operator| operator.starts_with("GlobalGet")),
        "{body:?}"
    );
    assert!(
        !body
            .iter()
            .any(|operator| operator.starts_with("StructNew") || operator.starts_with("Call")),
        "{body:?}"
    );
}

/// The start function sets the global of a constant of another module after
/// the ones it reads, wherever they are written: in a segment of a bit array,
/// a record, a list, a tuple, or as the whole value.
#[test]
fn constants_of_another_module_read_constants_set_before() {
    let result = run_wasm(
        r#"
import thepackage/helpers

pub fn main() {
    assert helpers.all == #(<<"x":utf8>>, helpers.P("x", ["x"]), [helpers.P("x", ["x"])], "x")
    assert helpers.p == helpers.P("x", ["x"])
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub type P {
  P(name: String, names: List(String))
}

pub const all = #(bits, p, [p], alias)

pub const bits = <<name:utf8>>

pub const alias = name

pub const p = P(name, [name])

// Not a literal, so the start function sets it.
const name = "x" <> ""
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// A use of a constant of the module reads its global, which the start
/// function sets once, and does not make its value again.
#[test]
fn use_of_a_constant_reads_its_global() {
    let wasm = super::compile_wasm(
        r#"
pub type P {
  P(a: Int, b: List(Int))
}

const p = P(1, [2, 3])

pub fn f() -> P {
  p
}
"#,
        vec![],
    );
    let body = exported_body(&wasm, "f");
    assert!(
        body.iter()
            .any(|operator| operator.starts_with("GlobalGet")),
        "{body:?}"
    );
    assert!(
        !body
            .iter()
            .any(|operator| operator.starts_with("StructNew") || operator.starts_with("Call")),
        "{body:?}"
    );
}

/// A constant imported under an alias is found by its real name, in an
/// expression, in a constant and in a guard.
#[test]
fn aliased_imported_constants() {
    let result = run_wasm(
        r#"
import other.{answer as a, greeting as g}

const x = g

const y = a

fn classify(s: String, n: Int) -> String {
    case s {
        _ if s == g -> "greeting"
        _ if n == a -> "answer"
        _ -> "other"
    }
}

pub fn main() {
    echo g
    echo x
    echo y
    echo classify("hi", 0)
    echo classify("no", 42)
    echo classify("no", 0)
}
"#,
        vec![(
            "my_package",
            "other",
            r#"
pub const greeting = "hi"

pub const answer = 42
"#,
        )],
    );
    assert!(result.status.success(), "{}", result.stderr);
    let stderr = result.stderr_without_colour();
    let echoed: Vec<&str> = stderr
        .lines()
        .filter(|line| !line.starts_with("src/"))
        .collect();
    assert_eq!(
        echoed,
        [
            "\"hi\"",
            "\"hi\"",
            "42",
            "\"greeting\"",
            "\"answer\"",
            "\"other\""
        ],
        "{}",
        result.stderr
    );
}

/// The value of `table` generates `g`, the first one to use the other constants,
/// and the value of `later` generates `h`, which uses one more.
#[test]
fn const_with_a_function_that_uses_other_constants() {
    let result = run_wasm(
        r#"
import thepackage/helpers

const three = [1]

const table = [g]

fn g() { three }

pub fn main() {
    let assert [f] = table
    assert f() == [1]
    let assert [f] = helpers.table
    assert f() == [5, 1, 2]
    assert helpers.pair.1() == [5, 1, 2]
    assert helpers.boxed.run() == [5, 1, 2]
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
pub type Box {
  Box(run: fn() -> List(Int))
}

pub const table = [g]

pub const pair = #(1, g)

pub const boxed = Box(g)

const numbers = [1, 2]

const names = #("a", numbers)

const later = [h]

const five = #(5)

fn g() {
  let assert [f] = later
  [f(names.0), ..names.1]
}

fn h(name) {
  case name == "a" {
    True -> five.0
    False -> 6
  }
}
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// The value of a generic constant is written in the one that uses it, so what
/// it names comes before that one.
#[test]
fn const_that_uses_another_through_a_generic_one() {
    let result = run_wasm(
        r#"
import thepackage/helpers

const numbers = [2]

const generic = #(numbers, [])

const local: #(List(Int), List(String)) = generic

pub fn main() {
    assert helpers.table == #([1], [])
    assert helpers.text == #(#("a"), [])
    assert local == #([2], [])
    0
}
"#,
        vec![(
            "thepackage",
            "thepackage/helpers",
            r#"
const three = [1]

const generic = #(three, [])

pub const table: #(List(Int), List(String)) = generic

const name = #("a")

const names = #(name, [])

pub const text: #(#(String), List(Int)) = names
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}
