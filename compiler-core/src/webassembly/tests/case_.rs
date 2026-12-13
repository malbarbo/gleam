// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::run_ok;

/// Count the number of locals (not params) in a wasm function.
fn wasm_func_local_count(wasm_bytes: &[u8], func_name: &str) -> u32 {
    let mut func_index = None;
    let mut func_indices_order = vec![];
    let mut local_counts: Vec<u32> = vec![];
    let mut import_count = 0u32;
    for payload in wasmparser::Parser::new(0).parse_all(wasm_bytes) {
        let payload = payload.expect("valid wasm");
        if let wasmparser::Payload::ImportSection(section) = payload {
            import_count = section.count();
        } else if let wasmparser::Payload::CodeSectionEntry(body) = payload {
            let count: u32 = body
                .get_locals_reader()
                .expect("valid wasm")
                .into_iter()
                .map(|locals| locals.expect("valid wasm").0)
                .sum();
            local_counts.push(count);
        } else if let wasmparser::Payload::CustomSection(section) = payload
            && let wasmparser::KnownCustom::Name(name_section) = section.as_known()
        {
            for subsection in name_section {
                if let wasmparser::Name::Function(names) = subsection.expect("valid wasm") {
                    for naming in names {
                        let naming = naming.expect("valid wasm");
                        func_indices_order.push((naming.index, naming.name.to_string()));
                        if naming.name == func_name {
                            func_index = Some(naming.index);
                        }
                    }
                }
            }
        }
    }
    let index = func_index.expect("function not found") - import_count;
    *local_counts
        .get(index as usize)
        .expect("function with a body")
}

#[test]
fn case_var_subject_no_extra_local() {
    // With var subject: should have 1 local (x), no extra subject local
    let wasm_var = super::compile_wasm(
        r#"
pub fn f(x) {
    case x {
        1 -> x
        _ -> 0
    }
}

pub fn main() {
    echo f(1)
}
"#,
        vec![],
    );
    // With expression subject: needs a subject local
    let wasm_expr = super::compile_wasm(
        r#"
pub fn f(x) {
    case x + 0 {
        1 -> x
        _ -> 0
    }
}

pub fn main() {
    echo f(1)
}
"#,
        vec![],
    );
    let var_locals = wasm_func_local_count(&wasm_var, "f");
    let expr_locals = wasm_func_local_count(&wasm_expr, "f");
    // f(x) with "case x" should have 0 extra locals (x is a param)
    // f(x) with "case x + 0" needs 1 extra local for the subject
    assert_eq!(
        var_locals, 0,
        "case with param subject should need no extra locals"
    );
    assert_eq!(
        expr_locals, 1,
        "case with expression subject should need 1 extra local"
    );

    // Also test with let binding (local var, not param)
    let wasm_let = super::compile_wasm(
        r#"
pub fn f(x) {
    let y = x + 1
    case y {
        1 -> y
        _ -> 0
    }
}

pub fn main() {
    echo f(1)
}
"#,
        vec![],
    );
    let let_locals = wasm_func_local_count(&wasm_let, "f");
    // f(x) needs 1 local for y, but no extra for subject
    assert_eq!(
        let_locals, 1,
        "case with let-binding subject should need only 1 local (for y)"
    );
}

#[test]
fn case_float() {
    run_ok(
        r#"
pub fn main() {
    let assert 2.0 = case 2 > 1 + 1 {
        True -> 1.0
        False -> 2.0
    }
}
"#,
    );
}

#[test]
fn guard_field_access() {
    run_ok(
        r#"
pub type Pair(a, b) {
    Pair(first: a, second: b)
}

pub fn main() {
    assert case Pair(1, 2) {
        p if p.first == p.second -> False
        _ -> True
    }
}
"#,
    );
}

#[test]
fn generic_const() {
    run_ok(
        r#"
pub const ok = Ok(10)

pub fn main() {
    assert ok == ok
}
"#,
    );
}

#[test]
fn pattern_assign() {
    run_ok(
        r#"
pub fn main() {
    assert case [1, 2, 3] {
        [_, _] as the_list -> False
        [1, ..] as the_list -> the_list == [1, 2, 3]
        _ -> False
    }
}
"#,
    );
}

#[test]
fn pattern_assign_tuple() {
    run_ok(
        r#"
pub fn main() {
    let assert #(1, x) as pair = #(1, 2)
    assert x == 2
    assert pair == #(1, 2)
}
"#,
    );
}

#[test]
fn case_returns_function() {
    run_ok(
        r#"
pub fn main() {
    let f = case True {
        True -> fn(x) { x + 1 }
        False -> fn(x) { x * 2 }
    }
    assert f(10) == 11
}
"#,
    );
}

#[test]
fn list_pattern_guard_field_access() {
    run_ok(
        r#"
pub type Pair(a, b) {
    Pair(first: a, second: b)
}

pub fn lookup(lst: List(Pair(a, b)), key: a) -> Result(b, Nil) {
    case lst {
        [] -> Error(Nil)
        [p, ..] if p.first == key -> Ok(p.second)
        [_, ..rest] -> lookup(rest, key)
    }
}

pub fn main() {
    assert lookup([], "x") == Error(Nil)
    assert lookup([Pair("a", 1), Pair("b", 2)], "b") == Ok(2)
    assert lookup([Pair("a", 1), Pair("b", 2)], "c") == Error(Nil)
}
"#,
    );
}

#[test]
fn union_pattern_guard_field_access() {
    run_ok(
        r#"
pub type Box(a) {
    Empty
    Full(value: a)
}

pub fn get_or(box: Box(a), default: a) -> a {
    case box {
        Full(v) if v == default -> v
        Full(_) -> default
        Empty -> default
    }
}

pub fn main() {
    assert get_or(Full("a"), "a") == "a"
    assert get_or(Full("b"), "a") == "a"
    assert get_or(Empty, "x") == "x"
}
"#,
    );
}

#[test]
fn guard_shared_field_access() {
    run_ok(
        r#"
pub type Shape {
    Circle(name: String, radius: Int)
    Square(name: String, side: Int)
}

pub fn is_named(shape: Shape, name: String) -> Bool {
    case Nil {
        _ if shape.name == name -> True
        _ -> False
    }
}

pub fn main() {
    assert is_named(Circle("c", 1), "c")
    assert !is_named(Square("s", 1), "c")
}
"#,
    );
}

#[test]
fn let_assert_union_ref_binding() {
    run_ok(
        r#"
pub fn main() {
    let assert Ok(name) = Ok("hello")
    assert name == "hello"
}
"#,
    );
}

#[test]
fn multi_subject_case() {
    run_ok(
        r#"
pub fn main() {
    assert case 1, True {
        1, True -> 10
        _, _ -> 0
    } == 10
    assert case 2, False {
        1, True -> 10
        x, _ -> x
    } == 2
}
"#,
    );
}

#[test]
fn alternative_patterns() {
    run_ok(
        r#"
pub fn main() {
    assert case 2 {
        1 | 2 | 3 -> True
        _ -> False
    }
    assert case 5 {
        1 | 2 | 3 -> True
        _ -> False
    } == False
}
"#,
    );
}

/// The body of a clause is generated once, also with nested alternatives,
/// so its size and the locals of the function do not grow with them.
#[test]
fn body_of_alternative_patterns_is_generated_once() {
    let src = r#"
fn f(x: Int, y: Int) -> Int {
    case x {
        1 | 2 | 3 ->
            case y {
                4 | 5 -> 98765
                _ -> 0
            }
        _ -> 0
    }
}

pub fn main() {
    assert f(3, 5) == 98765
    assert f(3, 6) == 0
    assert f(4, 5) == 0
}
"#;
    run_ok(src);
    let mut bodies = 0;
    super::for_each_operator(&super::compile_wasm(src, vec![]), |name, operator| {
        if name == "f" && matches!(operator, wasmparser::Operator::I32Const { value: 98765 }) {
            bodies += 1;
        }
    });
    assert_eq!(bodies, 1);
}

/// The body sees the variables of the alternative that matched, whatever
/// their order in it, and the guard is checked for each alternative.
#[test]
fn variables_of_alternative_patterns() {
    run_ok(
        r#"
type Shape {
    Circle(name: String, radius: Int)
    Square(side: Int, name: String)
    Named(name: String, tags: List(String), nothing: Nil, next: fn(Int) -> Int)
    Empty
}

fn swapped(pair: #(Int, String, Shape)) {
    case pair {
        #(1, name, Square(side, _)) | #(side, _, Circle(name, _)) -> #(name, side)
        _ -> #("", 0)
    }
}

fn guarded(x: Int, y: Int) -> Int {
    case x, y {
        n, _ | _, n if n > 10 -> n
        _, _ -> 0
    }
}

fn captured(shape: Shape, other: Shape) -> Int {
    case shape, other {
        Named(next:, nothing:, tags: [tag, ..tags], ..), Empty
        | Empty, Named(_, [_, tag, ..tags], nothing, next) -> {
            let add = fn(x) { next(x) + case tags { [] -> 0  _ -> 100 } }
            let twice = fn(f: fn(Int) -> Int) { f(f(1)) }
            assert nothing == Nil
            assert tag == "a"
            twice(add) + add(0)
        }
        _, _ -> -1
    }
}

fn updated(shape: Shape) -> Shape {
    case shape {
        Circle(radius: 1, ..) as circle | Circle(name: "b", ..) as circle ->
            Circle(..circle, radius: circle.radius + 1)
        _ -> shape
    }
}

fn loop(n: Int, acc: Int) -> Int {
    case n {
        0 -> acc
        1 as m | 2 as m | m -> loop(m - 1, acc + 1)
    }
}

fn text(s: String) -> String {
    case s {
        "ab" as start <> rest | "b" as start <> rest -> rest <> start
        _ -> s
    }
}

fn bits(b: BitArray) -> Int {
    case b {
        <<1, x:16, _:bytes>> | <<2, _, x:8, _:bits>> -> x
        _ -> -1
    }
}

pub fn main() {
    assert swapped(#(1, "a", Square(2, "b"))) == #("a", 2)
    assert swapped(#(3, "a", Circle("b", 4))) == #("b", 3)
    assert guarded(11, 12) == 11
    assert guarded(1, 12) == 12
    assert guarded(1, 2) == 0
    let next = fn(x) { x + 1 }
    assert captured(Named("", ["a"], Nil, next), Empty) == 4
    assert captured(Empty, Named("", ["b", "a", "c"], Nil, next)) == 304
    assert captured(Empty, Empty) == -1
    assert updated(Circle("a", 1)) == Circle("a", 2)
    assert updated(Circle("b", 7)) == Circle("b", 8)
    assert updated(Circle("c", 7)) == Circle("c", 7)
    assert loop(1_000_000, 0) == 1_000_000
    assert text("abc") == "cab"
    assert text("bc") == "cb"
    assert bits(<<1, 1, 2, 3>>) == 258
    assert bits(<<2, 8, 9, 1>>) == 9
    assert bits(<<3>>) == -1
}
"#,
    );
}

#[test]
fn multi_field_struct_ref_pattern() {
    run_ok(
        r#"
pub type Pair {
    Pair(first: String, second: String)
}

pub fn main() {
    let p = Pair("hello", "world")
    assert case p {
        Pair(a, b) -> a == "hello" && b == "world"
    }
}
"#,
    );
}

#[test]
fn guard_constant_with_pattern_variable() {
    run_ok(
        r#"
pub fn main() {
    assert case True {
        a if #(a) == #(True) -> True
        _ -> False
    }
}
"#,
    );
}

#[test]
fn guard_list_with_tail() {
    run_ok(
        r#"
fn go(x: List(Int), y: List(Int)) {
    case x {
        [_, ..x] if [1, 2, ..x] == y -> True
        _ -> False
    }
}

pub fn main() {
    assert go([2, 3, 4], [1, 2, 3, 4])
    assert !go([2, 3], [1, 2])
}
"#,
    );
}

#[test]
fn let_enum_with_one_value() {
    run_ok(
        r#"
pub type NoFields {
    NoFields
}

pub fn main() {
    let result = {
        let NoFields = NoFields
    }
    assert result == NoFields
}
"#,
    );
}

/// A constant of a guard of a generic function has the types of each use.
#[test]
fn guard_constant_in_generic_function() {
    run_ok(
        r#"
fn is_empty(list: List(a)) -> Bool {
    case list {
        _ if list != [] -> False
        _ -> True
    }
}

pub fn main() {
    assert is_empty([])
    assert !is_empty([1])
    assert !is_empty(["a"])
}
"#,
    );
}

/// The type of a `case` with many arms is a long chain of links, which the
/// monomorphization followed many times for each type (minutes for a few
/// thousand arms, like in the emojis package).
#[test]
fn case_with_many_arms_compiles_fast() {
    let arms: String = (0..1500)
        .map(|i| format!("    \"{i}\" -> Ok(T(#({i}, [\"a\"])))\n"))
        .collect();
    let src = format!(
        r#"
pub type T {{
    T(#(Int, List(String)))
}}

fn f(s) {{
    case s {{
{arms}    _ -> Error(Nil)
    }}
}}

pub fn main() {{
    assert f("1") == Ok(T(#(1, ["a"])))
}}
"#
    );
    let start = std::time::Instant::now();
    run_ok(&src);
    assert!(start.elapsed() < std::time::Duration::from_secs(60));
}

/// A generic constant of another module in a guard is specialized to the
/// type of its use.
#[test]
fn guard_with_generic_constant_of_another_module() {
    let result = super::run_wasm(
        r#"
import thepackage/consts

fn is_empty(xs: List(Int)) -> Bool {
    case xs {
        _ if xs == consts.empty -> True
        _ -> False
    }
}

fn is_nothing(r: Result(String, Nil)) -> Bool {
    case r {
        _ if r == consts.nothing -> True
        _ -> False
    }
}

pub fn main() {
    let assert True = is_empty([])
    let assert False = is_empty([1])
    let assert True = is_nothing(Error(Nil))
    let assert False = is_nothing(Ok("a"))
}
"#,
        vec![(
            "thepackage",
            "thepackage/consts",
            r#"
pub const empty = []

pub const nothing = Error(Nil)
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

/// A generic constant of the module in a guard is specialized to the type
/// of its use.
#[test]
fn guard_with_generic_constant() {
    run_ok(
        r#"
const empty = []

fn is_empty(xs: List(Int)) -> Bool {
    case xs {
        _ if xs == empty -> True
        _ -> False
    }
}

pub fn main() {
    let assert True = is_empty([])
    let assert False = is_empty([1])
}
"#,
    );
}
