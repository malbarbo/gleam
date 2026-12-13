// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::{compile_wasm, run_ok, run_wasm, wasm_function_names};

#[test]
fn list_const_equality() {
    run_ok(
        r#"
const l = [1]

pub fn main() {
    assert [1] == l
}
"#,
    );
}

#[test]
fn list_construction_and_spread() {
    run_ok(
        r#"
pub fn main() {
    let a = [2, 1]
    let b = [1, 2, ..a]
    let assert [1, b, 2, a] = b
    let assert 3 = a + b
}
"#,
    );
}

#[test]
fn list_int_equality() {
    run_ok(
        r#"
pub fn main() {
    let empty = []
    let assert True = [] == empty
    let assert False = [1] == empty
    let assert False = [] != empty
    let assert True = [1] != empty
    let assert True = [1, 2, 3] == [1, 2, 3, ..empty]
    let assert False = [1, 2, 3] == [1, 2, ..empty]
    let assert False = [1, 2, 3] == [1, 2, 3, 4, ..empty]
}
"#,
    );
}

#[test]
fn list_float_equality() {
    run_ok(
        r#"
pub fn main() {
    let empty = []
    let assert True = [] == empty
    let assert False = [1.0] == empty
    let assert True = [1.0, 2.0, 3.0] == [1.0, 2.0, 3.0, ..empty]
    let assert False = [1.0, 2.0, 3.0] == [1.0, 2.0, ..empty]
}
"#,
    );
}

#[test]
fn list_string_equality() {
    run_ok(
        r#"
pub fn main() {
    let empty = []
    let assert True = [] == empty
    let assert False = ["a"] == empty
    let assert True = ["a", "b", "c"] == ["a", "b", "c", ..empty]
    let assert False = ["a", "b", "c"] == ["a", "b", ..empty]
}
"#,
    );
}

#[test]
fn list_nested_equality() {
    run_ok(
        r#"
pub fn main() {
    let empty = []
    let assert True = [] == empty
    let assert False = [["a"]] == empty
    let assert True = [["a"], ["b", "c"]] == [["a"], ["b", "c"], ..empty]
    let assert False = [["a"], ["b", "c"]] == [["a"], ["b"], ..empty]
}
"#,
    );
}

/// The hash of the rest of a list is a tail call, so long lists don't exhaust
/// the stack.
#[test]
fn long_list_hash() {
    run_ok(
        r#"
type Stream {
  Stream(head: Int, tail: Stream)
  End
}

@external(webassembly, "builtins", "hash")
fn hash(value: a) -> Int

fn range(i: Int, acc: List(Int)) -> List(Int) {
  case i {
    0 -> acc
    _ -> range(i - 1, [i, ..acc])
  }
}

fn stream(i: Int, acc: Stream) -> Stream {
  case i {
    0 -> acc
    _ -> stream(i - 1, Stream(i, acc))
  }
}

pub fn main() {
    let assert True = hash(range(1_000_000, [])) == hash(range(1_000_000, []))
    let assert False = hash(range(1_000_000, [])) == hash(range(1_000_000, [0]))
    let assert True = hash([range(1_000_000, [])]) == hash([range(1_000_000, [])])
    let assert True = hash(stream(1_000_000, End)) == hash(stream(1_000_000, End))
    let assert False =
      hash(stream(1_000_000, End)) == hash(stream(1_000_000, Stream(0, End)))
    let assert False = hash([1, 2]) == hash([2, 1])
    let assert False = hash([[1], []]) == hash([[], [1]])
    let assert False = hash([]) == hash([[]])
}
"#,
    );
}

/// The equality of the rest of a list is a tail call, so long lists don't
/// exhaust the stack.
#[test]
fn long_list_equality() {
    run_ok(
        r#"
type Stream {
  Stream(head: Int, tail: Stream)
  End
}

fn range(i: Int, acc: List(Int)) -> List(Int) {
  case i {
    0 -> acc
    _ -> range(i - 1, [i, ..acc])
  }
}

fn stream(i: Int, acc: Stream) -> Stream {
  case i {
    0 -> acc
    _ -> stream(i - 1, Stream(i, acc))
  }
}

pub fn main() {
    let a = range(1_000_000, [])
    let assert True = a == range(1_000_000, [])
    let assert False = a == range(1_000_000, [0])
    let assert True = [a] == [range(1_000_000, [])]
    let assert True = stream(1_000_000, End) == stream(1_000_000, End)
    let assert False = stream(1_000_000, End) == stream(1_000_000, Stream(0, End))
}
"#,
    );
}

#[test]
fn list_pattern_longer_than_the_list() {
    run_ok(
        r#"
fn f(list: List(Int)) -> Int {
    case list {
        [a, b, c] -> a + b + c
        [_, _] -> 2
        [_, ..] -> 1
        _ -> 0
    }
}

pub fn main() {
    let assert 0 = f([])
    let assert 1 = f([1])
    let assert 2 = f([1, 2])
    let assert 6 = f([1, 2, 3])
    let assert 1 = f([1, 2, 3, 4])
}
"#,
    );
}

/// A pattern with a discarded tail reads each of its elements from its own
/// cell, and does not check the rest after the last one.
#[test]
fn list_pattern_with_a_discarded_tail() {
    run_ok(
        r#"
fn first_two(l: List(Int)) -> Result(#(Int, Int), Nil) {
  case l {
    [a, b, ..] -> Ok(#(a, b))
    _ -> Error(Nil)
  }
}

fn third(l: List(Int)) -> Result(Int, Nil) {
  case l {
    [_, _, c, ..] -> Ok(c)
    _ -> Error(Nil)
  }
}

pub fn main() {
  assert first_two([1, 2]) == Ok(#(1, 2))
  assert first_two([1, 2, 3]) == Ok(#(1, 2))
  assert first_two([1]) == Error(Nil)
  assert third([1, 2, 3]) == Ok(3)
  assert third([1, 2, 3, 4]) == Ok(3)
  assert third([1, 2]) == Error(Nil)
}
"#,
    );
}

/// A function on a variant that no value has is only its placeholder, also when
/// the program reads the variant.
#[test]
fn list_never_constructed() {
    let src = r#"
pub type Item {
    Number(Int)
    Text(String)
}

const none: List(Item) = []

fn number(items: List(Item)) -> Result(Int, Nil) {
    case items {
        [Number(n), ..] -> Ok(n)
        [Text(_), ..rest] -> number(rest)
        [] -> Error(Nil)
    }
}

pub fn main() {
    let items: List(Item) = []
    assert number(items) == Error(Nil)
    assert items == none
    echo items
}
"#;
    let names = wasm_function_names(&compile_wasm(src, vec![]));
    for placeholder in [
        "_equal(List(my/mod.Item).Cons)",
        "_repr(my/mod.Item.Number)",
        "_repr(my/mod.Item.Text)",
    ] {
        assert!(
            names.iter().any(|name| name == placeholder),
            "{placeholder}: {names:#?}"
        );
    }
    let result = run_wasm(src, vec![]);
    assert!(result.status.success(), "{}", result.stderr);
    assert!(result.stderr.ends_with("\n[]\n"), "{}", result.stderr);
}
