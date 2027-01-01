// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Types and functions of the runtime written in Gleam, reached through
//! externals of the `"builtins"` module.

use super::run_wasm;
use crate::webassembly::runtime::RUNTIME_PACKAGE;

pub(super) const DICT: &str = r#"
@external(webassembly, "builtins", "Dict")
pub type Dict(key, value)

@external(webassembly, "builtins", "dict_new")
pub fn new() -> Dict(k, v)

@external(webassembly, "builtins", "dict_insert")
pub fn insert(dict: Dict(k, v), key: k, value: v) -> Dict(k, v)

@external(webassembly, "builtins", "dict_get")
pub fn get(dict: Dict(k, v), key: k) -> Result(v, Nil)

@external(webassembly, "builtins", "dict_size")
pub fn size(dict: Dict(k, v)) -> Int

pub fn from_list(list: List(#(k, v))) -> Dict(k, v) {
  insert_all(list, new())
}

fn insert_all(list: List(#(k, v)), dict: Dict(k, v)) -> Dict(k, v) {
  case list {
    [] -> dict
    [#(key, value), ..rest] -> insert_all(rest, insert(dict, key, value))
  }
}

@external(webassembly, "builtins", "dict_delete")
pub fn delete(dict: Dict(k, v), key: k) -> Dict(k, v)

@external(webassembly, "builtins", "dict_combine")
pub fn combine(a: Dict(k, v), b: Dict(k, v), fun: fn(v, v) -> v) -> Dict(k, v)
"#;

#[track_caller]
fn run_dict(src: &str) -> String {
    let result = run_wasm(src, vec![(super::TEST_PACKAGE, "dict", DICT)]);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
    result.stderr
}

#[test]
fn dict_functions() {
    let _ = run_dict(
        r#"
import dict

pub fn main() {
  let d = dict.new() |> dict.insert(1, "one") |> dict.insert(2, "two")
  let assert 2 = dict.size(d)
  let assert Ok("one") = dict.get(d, 1)
  let assert Error(Nil) = dict.get(d, 3)
  let assert 1 = dict.size(dict.delete(d, 1))
}
"#,
    );
}

/// The function takes the value of the first dict before the one of the
/// second, whichever is smaller.
#[test]
fn dict_combine_order_of_the_arguments() {
    let _ = run_dict(
        r#"
import dict

pub fn main() {
  let small = dict.from_list([#(1, "a"), #(2, "b")])
  let big = dict.from_list([#(2, "c"), #(3, "d"), #(4, "e")])
  let join = fn(a, b) { a <> b }

  let d = dict.combine(small, big, join)
  let assert 4 = dict.size(d)
  let assert Ok("a") = dict.get(d, 1)
  let assert Ok("bc") = dict.get(d, 2)
  let assert Ok("d") = dict.get(d, 3)

  let d = dict.combine(big, small, join)
  let assert 4 = dict.size(d)
  let assert Ok("a") = dict.get(d, 1)
  let assert Ok("cb") = dict.get(d, 2)
  let assert Ok("d") = dict.get(d, 3)
}
"#,
    );
}

/// `map_values` calls the function on the entries in the order of `fold`.
#[test]
fn dict_map_values_in_fold_order() {
    let stderr = run_dict(
        r#"
import dict.{type Dict}

@external(webassembly, "builtins", "dict_fold")
fn fold(dict: Dict(k, v), initial: acc, fun: fn(acc, k, v) -> acc) -> acc

@external(webassembly, "builtins", "dict_map_values")
fn map_values(dict: Dict(k, v), fun: fn(k, v) -> a) -> Dict(k, a)

pub fn main() {
  let d =
    dict.from_list([#(40, 0), #(4, 0), #(2, 0), #(3, 0), #(1, 0), #(77, 0)])
  let _ = map_values(d, fn(k, _) { echo #("map", k) })
  fold(d, Nil, fn(_, k, _) {
    echo #("fold", k)
    Nil
  })
}
"#,
    );
    let keys = |prefix: &str| {
        stderr
            .lines()
            .filter_map(|line| line.strip_prefix(prefix))
            .collect::<Vec<_>>()
    };
    let mapped = keys("#(\"map\", ");
    assert_eq!(mapped.len(), 6, "{stderr}");
    assert_eq!(mapped, keys("#(\"fold\", "), "{stderr}");
}

#[test]
fn dict_equality_ignores_insertion_order() {
    let _ = run_dict(
        r#"
import dict

pub fn main() {
  let a = dict.from_list([#(1, "a"), #(2, "b"), #(3, "c")])
  let b = dict.from_list([#(3, "c"), #(1, "a"), #(2, "b")])
  let assert True = a == b
  let assert False = a == dict.delete(b, 2)
  let assert True = #(a, 1) == #(b, 1)
}
"#,
    );
}

#[test]
fn dicts_of_dicts() {
    let _ = run_dict(
        r#"
import dict

pub fn main() {
  let a = dict.from_list([#(1, "a"), #(2, "b")])
  let b = dict.from_list([#(2, "b"), #(1, "a")])
  let outer = dict.new() |> dict.insert(a, dict.from_list([#("x", b)]))
  let assert Ok(inner) = dict.get(outer, b)
  let assert True = inner == dict.from_list([#("x", a)])
}
"#,
    );
}

#[test]
fn dict_inspect() {
    let stderr = run_dict(
        r#"
import dict

pub type Wrapper {
  Wrapper(dict.Dict(Int, String), Int)
}

pub fn main() {
  echo dict.from_list([#(1, "a")])
  echo Wrapper(dict.from_list([#(2, "b")]), 3)
  echo dict.from_list([#(dict.from_list([#(4, 5)]), [6])])
}
"#,
    );
    assert!(stderr.contains("dict.from_list([#(1, \"a\")])"), "{stderr}");
    assert!(
        stderr.contains("Wrapper(dict.from_list([#(2, \"b\")]), 3)"),
        "{stderr}"
    );
    assert!(
        stderr.contains("dict.from_list([#(dict.from_list([#(4, 5)]), [6])])"),
        "{stderr}"
    );
}

/// The functions of `Dynamic` that take a `Dict` or that make an array.
const DYNAMIC_DICT: &str = r#"
import dict.{type Dict}
import dynamic.{type Dynamic}

@external(webassembly, "builtins", "dynamic_decode_dict")
pub fn dict(data: Dynamic) -> Result(Dict(Dynamic, Dynamic), Nil)

@external(webassembly, "builtins", "dynamic_index")
pub fn index(data: Dynamic, key: Dynamic) -> Result(Result(Dynamic, Nil), String)

@external(webassembly, "builtins", "dynamic_array")
pub fn array(items: List(Dynamic)) -> Dynamic
"#;

#[track_caller]
fn run_dynamic(src: &str) -> String {
    let result = run_wasm(
        src,
        vec![
            (super::TEST_PACKAGE, "dict", DICT),
            (super::TEST_PACKAGE, "dynamic", super::DYNAMIC),
            (super::TEST_PACKAGE, "dynamic_dict", DYNAMIC_DICT),
        ],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
    result.stderr
}

#[test]
fn dynamic_cast_and_decode() {
    let _ = run_dynamic(
        r#"
import dict
import dynamic
import dynamic_dict

pub type Wibble {
  Wibble(Int)
  Wobble
}

pub fn main() {
  let assert "Int" = dynamic.kind(dynamic.cast(1))
  let assert "Float" = dynamic.kind(dynamic.cast(1.5))
  let assert "String" = dynamic.kind(dynamic.cast("a"))
  let assert "Bool" = dynamic.kind(dynamic.cast(True))
  let assert "Nil" = dynamic.kind(dynamic.cast(Nil))
  let assert "List" = dynamic.kind(dynamic.cast([1, 2]))
  let assert "Tuple" = dynamic.kind(dynamic.cast(#(1, "a")))
  let assert "Dict" = dynamic.kind(dynamic.cast(dict.from_list([#(1, 2)])))
  let assert "Function" = dynamic.kind(dynamic.cast(fn(x) { x + 1 }))
  let assert "Record" = dynamic.kind(dynamic.cast(Wibble(1)))
  let assert "Record" = dynamic.kind(dynamic.cast(Wobble))
  let assert Ok(1) = dynamic.int(dynamic.cast(1))
  let assert Error(Nil) = dynamic.int(dynamic.cast("1"))
  let assert Ok([a, b]) = dynamic.items(dynamic.cast(#(1, "b")))
  let assert Ok(1) = dynamic.int(a)
  let assert Ok("b") = dynamic.string(b)
  let assert Ok(d) = dynamic_dict.dict(dynamic.cast(dict.from_list([#("k", 7)])))
  let assert Ok(Ok(v)) = dynamic_dict.index(dynamic.cast(d), dynamic.cast("k"))
  let assert Ok(7) = dynamic.int(v)
  let assert Ok(Error(Nil)) = dynamic_dict.index(dynamic.cast(d), dynamic.cast("x"))
  let assert Error("Indexable") = dynamic_dict.index(dynamic.cast(1), dynamic.cast(0))
  let assert Ok(Ok(v)) = dynamic_dict.index(dynamic.cast([5, 6]), dynamic.cast(1))
  let assert Ok(6) = dynamic.int(v)
  let assert Error("Indexable") =
    dynamic_dict.index(dynamic.cast([5, 6]), dynamic.cast(2))
}
"#,
    );
}

/// A codepoint is an `Int` for `decode`, `==` and `hash`, as on Erlang.
#[test]
fn dynamic_cast_of_a_codepoint() {
    let _ = run_dynamic(
        r#"
import dict
import dynamic

@external(webassembly, "builtins", "unsafe_int_to_utf_codepoint")
fn codepoint(n: Int) -> UtfCodepoint

pub fn main() {
  let a = dynamic.cast(codepoint(97))
  let assert "UtfCodepoint" = dynamic.kind(a)
  let assert True = a == dynamic.cast(97)
  let assert True = dynamic.cast(97) == a
  let assert False = a == dynamic.cast(98)
  let assert Ok(1) = dict.get(dict.from_list([#(dynamic.cast(97), 1)]), a)
}
"#,
    );
}

/// Only a dict whose keys and values are both `Dynamic` is a dict of
/// dynamics as it is, the others have their keys and values cast.
#[test]
fn dynamic_cast_of_dicts() {
    let _ = run_dynamic(
        r#"
import dict
import dynamic
import dynamic_dict

pub fn main() {
  let keys = dict.from_list([#(dynamic.cast("k"), 7)])
  let assert Ok(Ok(v)) = dynamic_dict.index(dynamic.cast(keys), dynamic.cast("k"))
  let assert Ok(7) = dynamic.int(v)
  let values = dict.from_list([#(8, dynamic.cast("v"))])
  let assert Ok(Ok(v)) = dynamic_dict.index(dynamic.cast(values), dynamic.cast(8))
  let assert Ok("v") = dynamic.string(v)
  let both = dict.from_list([#(dynamic.cast(9), dynamic.cast(10))])
  let assert Ok(Ok(v)) = dynamic_dict.index(dynamic.cast(both), dynamic.cast(9))
  let assert Ok(10) = dynamic.int(v)
}
"#,
    );
}

const ARRAY: &str = r#"
@external(webassembly, "builtins", "Array")
pub type Array(a)

@external(webassembly, "builtins", "array_from_list")
pub fn from_list(list: List(a)) -> Array(a)
"#;

/// An `Array` is an array, as a tuple, with its elements cast too. Only the
/// runtime has arrays, so the module that creates them is in its package.
#[test]
fn dynamic_of_arrays() {
    let result = run_wasm(
        r##"
import array.{from_list}
import dict
import dynamic
import dynamic_dict

pub fn main() {
  let assert "Tuple" = dynamic.kind(dynamic.cast(from_list([1, 2])))
  let assert Ok([a, b]) = dynamic.items(dynamic.cast(from_list(["a", "b"])))
  let assert Ok("a") = dynamic.string(a)
  let assert Ok("b") = dynamic.string(b)
  let assert Ok([]) = dynamic.items(dynamic.cast(from_list([])))
  let assert True = dynamic.cast(from_list([1, 2])) == dynamic.cast(#(1, 2))
  // The items of a big array are compared without growing the stack.
  let big = from_list(range(100_000, []))
  let assert True = dynamic.cast(big) == dynamic.cast(from_list(range(100_000, [])))
  let assert False = dynamic.cast(big) == dynamic.cast(from_list(range(100_000, [0])))
  // And hashed without growing the stack.
  let d = dict.from_list([#(dynamic.cast(big), 1), #(dynamic.cast(range(100_000, [])), 2)])
  let assert Ok(1) = dict.get(d, dynamic.cast(from_list(range(100_000, []))))
  let assert Ok(2) = dict.get(d, dynamic.cast(range(100_000, [])))
  let assert Error(Nil) = dict.get(d, dynamic.cast(range(100_000, [0])))
  // And indexed in constant time.
  let assert True = index_all(dynamic.cast(big), 0)
  let assert True = index_all(dynamic_dict.array(cast_range(100_000, [])), 0)
  let assert Ok(Error(Nil)) = dynamic_dict.index(dynamic.cast(big), dynamic.cast(100_000))
  let assert Ok(Error(Nil)) = dynamic_dict.index(dynamic.cast(big), dynamic.cast(-1))
  let assert Ok(Ok(x)) = dynamic_dict.index(dynamic.cast(#(1, "a", 2.0)), dynamic.cast(1))
  let assert Ok("a") = dynamic.string(x)
  let assert Ok(Error(Nil)) = dynamic_dict.index(dynamic.cast(#(1, "a")), dynamic.cast(2))
  let assert Ok([]) = dynamic.items(dynamic.cast(#()))
  let assert "#(1, \"a\", [#()])" = inspect(dynamic.cast(#(1, "a", [#()])))
  let assert "#(1, 2)" = inspect(dynamic.cast(from_list([1, 2])))
  let assert "#()" = inspect(dynamic.cast(from_list([])))
}

/// Indexes each element of the `Dynamic` of `range(100_000, [])`.
fn index_all(data: dynamic.Dynamic, i: Int) -> Bool {
  case i == 100_000 {
    True -> True
    False -> {
      let assert Ok(Ok(x)) = dynamic_dict.index(data, dynamic.cast(i))
      let assert Ok(n) = dynamic.int(x)
      n == i + 1 && index_all(data, i + 1)
    }
  }
}

/// The casts of `range(i, acc)`.
fn cast_range(i: Int, acc: List(dynamic.Dynamic)) -> List(dynamic.Dynamic) {
  case i {
    0 -> acc
    _ -> cast_range(i - 1, [dynamic.cast(i), ..acc])
  }
}

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

fn range(i: Int, acc: List(Int)) -> List(Int) {
  case i {
    0 -> acc
    _ -> range(i - 1, [i, ..acc])
  }
}
"##,
        vec![
            (RUNTIME_PACKAGE, "array", ARRAY),
            (super::TEST_PACKAGE, "dict", DICT),
            (super::TEST_PACKAGE, "dynamic", super::DYNAMIC),
            (super::TEST_PACKAGE, "dynamic_dict", DYNAMIC_DICT),
        ],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn dynamic_equality_and_hash() {
    let _ = run_dynamic(
        r#"
import dict
import dynamic

pub type Wibble {
  Wibble(Int)
  Wobble
}

pub fn main() {
  let assert True = dynamic.cast([1, 2]) == dynamic.cast([1, 2])
  let assert False = dynamic.cast([1, 2]) == dynamic.cast([1, 3])
  let assert True = dynamic.cast(Wibble(1)) == dynamic.cast(Wibble(1))
  let assert False = dynamic.cast(Wibble(1)) == dynamic.cast(Wibble(2))
  let assert True = dynamic.cast(Wobble) == dynamic.cast(Wobble)
  let assert False = dynamic.cast(Wobble) == dynamic.cast(1)
  let d = dict.from_list([#(dynamic.cast(Wibble(1)), 1), #(dynamic.cast("a"), 2)])
  let assert Ok(1) = dict.get(d, dynamic.cast(Wibble(1)))
  let assert Ok(2) = dict.get(d, dynamic.cast("a"))
  let assert Error(Nil) = dict.get(d, dynamic.cast(Wibble(2)))
}
"#,
    );
}

/// The type arguments do not count, as on JavaScript and Erlang, which gave these
/// results.
#[test]
fn dynamic_equality_and_hash_of_values_of_different_types() {
    let _ = run_dynamic(
        r#"
import dict
import dynamic

pub type Option(a) {
  Some(a)
  None
}

pub type Two(a, b) {
  Two(a: a, b: b)
}

pub type Empty {
  None2
  Some2(Int)
}

fn same(a, b) {
  let a = dynamic.cast(a)
  let b = dynamic.cast(b)
  let d = dict.from_list([#(a, 1)])
  let found = dict.get(d, b) == Ok(1)
  let equal = a == b
  assert found == equal
  equal
}

pub fn main() {
  let open = Error(Nil)
  let closed: Result(Int, Nil) = Error(Nil)
  let int: Option(Int) = None
  let string: Option(String) = None
  let ints: List(Int) = []
  let strings: List(String) = []
  assert same(open, closed)
  assert same([open], [closed])
  assert same(int, string)
  assert same(Two(1, ints), Two(1, strings))
  assert same(Two(int, "a"), Two(string, "a"))
  assert same(Ok(1), Ok(dynamic.cast(1)))
  assert same(Some(dynamic.cast(1)), Some(1))
  assert same(Some(Some(1)), Some(dynamic.cast(Some(1))))
  assert !same(Two(1, ints), Two(2, strings))
  assert !same(Two(1, ints), Two(1, ["a"]))
  assert !same(Some(1), Some("1"))
  assert !same(Ok(1), Some(1))
  assert !same(Some2(1), Some(1))
  assert !same(None2, int)
}
"#,
    );
}

/// A bit array has its own variant, as on JavaScript.
#[test]
fn dynamic_of_bit_arrays() {
    let stderr = run_dynamic(
        r#"
import dict
import dynamic

pub fn main() {
  let assert "BitArray" = dynamic.kind(dynamic.cast(<<1, 2>>))
  let assert Ok(<<1, 2:3>>) = dynamic.bit_array(dynamic.cast(<<1, 2:3>>))
  let assert Error(_) = dynamic.bit_array(dynamic.cast("a"))
  let assert Error(_) = dynamic.string(dynamic.cast(<<"a">>))
  let assert Ok([a]) = dynamic.items(dynamic.cast([<<3>>]))
  let assert Ok(<<3>>) = dynamic.bit_array(a)
  let assert <<_, rest:bits>> = <<0, 1, 2>>
  let assert True = dynamic.cast(rest) == dynamic.cast(<<1, 2>>)
  let assert False = dynamic.cast(<<1, 2>>) == dynamic.cast(<<1, 2, 0:1>>)
  let assert False = dynamic.cast(<<>>) == dynamic.cast("")
  let d = dict.from_list([#(dynamic.cast(<<1>>), 1), #(dynamic.cast(<<1:1>>), 2)])
  let assert Ok(1) = dict.get(d, dynamic.cast(<<1>>))
  let assert Ok(2) = dict.get(d, dynamic.cast(<<1:1>>))
  let assert Error(Nil) = dict.get(d, dynamic.cast(<<2>>))
  echo dynamic.cast([<<1, 2:3>>])
}
"#,
    );
    assert!(stderr.contains("[<<1, 2:size(3)>>]"), "{stderr}");
}

#[test]
fn dynamic_inspect() {
    let stderr = run_dynamic(
        r#"
import dynamic

pub type Wibble {
  Wibble(Int)
  Wobble
}

pub fn main() {
  echo dynamic.cast(#(1, [Wibble(2), Wobble], "a"))
}
"#,
    );
    assert!(
        stderr.contains("#(1, [Wibble(2), Wobble], \"a\")"),
        "{stderr}"
    );
}

#[test]
fn dict_of_nil_values() {
    let _ = run_dict(
        r#"
import dict

pub fn main() {
  let d = dict.new() |> dict.insert(1, Nil)
  let assert Ok(Nil) = dict.get(d, 1)
}
"#,
    );
}

/// The messages of the panics of Rust in the builtins have the paths of the
/// sources of the crates, which go into the programs, and must not tell the
/// home directory of the machine that built the compiler.
#[test]
fn builtins_have_no_path_of_the_home_directory() {
    let home = std::env::home_dir().expect("a home directory");
    let home = home.to_str().expect("a home directory in UTF-8").as_bytes();
    assert!(
        !crate::webassembly::link::BUILTINS_WASM
            .windows(home.len())
            .any(|bytes| bytes == home),
        "the builtins have a path of the home directory"
    );
}

/// An external of `"builtins"` is found by name, so the names of the public
/// types and functions of the runtime must be unique, and the functions must
/// not have the name of a function of the Rust builtins.
#[test]
fn names_of_the_runtime_are_unique() {
    use std::collections::HashSet;

    let rust: HashSet<String> =
        walrus::Module::from_buffer(crate::webassembly::link::BUILTINS_WASM)
            .expect("builtins wasm to be a valid module")
            .funcs
            .iter()
            .filter_map(|f| f.name.clone())
            .collect();
    let mut types = HashSet::new();
    let mut functions = HashSet::new();
    for runtime_module in crate::webassembly::runtime::modules() {
        let definitions = &runtime_module.module.definitions;
        for custom_type in &definitions.custom_types {
            if custom_type.publicity.is_importable() {
                assert!(
                    types.insert(custom_type.name.clone()),
                    "type {} is not unique",
                    custom_type.name
                );
            }
        }
        for function in &definitions.functions {
            let Some((_, name)) = &function.name else {
                continue;
            };
            if function.publicity.is_importable() {
                assert!(functions.insert(name.clone()), "{name} is not unique");
                assert!(!rust.contains(name.as_str()), "{name} is a Rust builtin");
            }
        }
    }
}

/// The functions of the CHAMP that take the hash, to test collisions, and its
/// invariants.
const DICT_INTERNALS: &str = r#"
import dict.{type Dict}

@external(webassembly, "builtins", "dict_check_invariants")
fn check(dict: Dict(k, v)) -> Bool

@external(webassembly, "builtins", "dict_insert_with_hash")
fn insert_with_hash(dict: Dict(k, v), key: k, value: v, hash: Int) -> Dict(k, v)

@external(webassembly, "builtins", "dict_get_with_hash")
fn get_with_hash(dict: Dict(k, v), key: k, hash: Int) -> Result(v, Nil)

@external(webassembly, "builtins", "dict_delete_with_hash")
fn delete_with_hash(dict: Dict(k, v), key: k, hash: Int) -> Dict(k, v)
"#;

#[track_caller]
fn run_dict_i64(src: &str) {
    let result = super::run_wasm_with_config(
        &format!("{DICT_INTERNALS}\n{src}"),
        vec![(super::TEST_PACKAGE, "dict", DICT)],
        super::wasm_config(crate::config::WasmInt::I64, crate::config::WasmFloat::F64),
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn dict_full_collision() {
    run_dict_i64(
        r#"
pub fn main() {
  let d =
    dict.new()
    |> insert_with_hash("a", "a!", 42)
    |> insert_with_hash("b", "b!", 42)
    |> insert_with_hash("c", "c!", 42)
    |> insert_with_hash("d", "d!", 42)
    |> insert_with_hash("e", "e!", 42)
  let assert True = check(d)
  let assert 5 = dict.size(d)
  let assert Ok("c!") = get_with_hash(d, "c", 42)
  let assert Error(Nil) = get_with_hash(d, "z", 42)

  // Overwriting inside a collision node does not change the size.
  let d = insert_with_hash(d, "c", "new", 42)
  let assert 5 = dict.size(d)
  let assert Ok("new") = get_with_hash(d, "c", 42)
  let assert True = check(d)

  // Deleting shrinks the collision node until the last entry moves up.
  let assert 5 = dict.size(delete_with_hash(d, "z", 42))
  let d = delete_with_hash(d, "a", 42)
  let assert True = check(d)
  let d = delete_with_hash(d, "b", 42)
  let assert True = check(d)
  let d = delete_with_hash(d, "c", 42)
  let assert True = check(d)
  let d = delete_with_hash(d, "d", 42)
  let assert True = check(d)
  let assert 1 = dict.size(d)
  let assert Ok("e!") = get_with_hash(d, "e", 42)
  let assert Error(Nil) = get_with_hash(d, "a", 42)
}
"#,
    );
}

#[test]
fn dict_partial_collision() {
    run_dict_i64(
        r#"
pub fn main() {
  // These hashes share their lowest 30 bits, so they only differ at the last
  // level of the trie; the last two are fully equal.
  let low = 0x1234567
  let d =
    dict.new()
    |> insert_with_hash("a", 1, low)
    |> insert_with_hash("b", 2, low + 0x40000000)
    |> insert_with_hash("c", 3, low + 0x80000000)
    |> insert_with_hash("d", 4, low + 0xC0000000)
    |> insert_with_hash("e", 5, low + 0xC0000000)
    |> insert_with_hash("f", 6, low + 0x20)
  let assert True = check(d)
  let assert 6 = dict.size(d)
  let assert Ok(4) = get_with_hash(d, "d", low + 0xC0000000)
  let assert Ok(5) = get_with_hash(d, "e", low + 0xC0000000)
  let assert Error(Nil) = get_with_hash(d, "a", low + 0x40000000)
  let d = delete_with_hash(d, "e", low + 0xC0000000)
  let assert True = check(d)
  let d = delete_with_hash(d, "a", low)
  let assert True = check(d)
  let d = delete_with_hash(d, "f", low + 0x20)
  let assert True = check(d)
  let assert 3 = dict.size(d)
  let assert Ok(4) = get_with_hash(d, "d", low + 0xC0000000)
}
"#,
    );
}

#[test]
fn dict_many_insertions_and_deletions() {
    run_dict_i64(
        r#"
const n = 2003

/// Inserts the keys `i * 7919 % n`, a permutation of `0..n-1`.
fn insert_all(d: Dict(Int, Int), i: Int) -> Dict(Int, Int) {
  case i == n {
    True -> d
    False -> insert_all(dict.insert(d, i * 7919 % n, i), i + 1)
  }
}

fn delete_every_third(d: Dict(Int, Int), key: Int) -> Dict(Int, Int) {
  case key < 0 {
    True -> d
    False -> delete_every_third(dict.delete(d, key), key - 3)
  }
}

fn all_found(d: Dict(Int, Int), key: Int) -> Bool {
  case key == n {
    True -> True
    False ->
      case dict.get(d, key), key % 3 == 0 && key <= 2001 {
        Error(Nil), True -> all_found(d, key + 1)
        Ok(_), False -> all_found(d, key + 1)
        _, _ -> False
      }
  }
}

pub fn main() {
  let d = insert_all(dict.new(), 0)
  let assert True = check(d)
  let assert 2003 = dict.size(d)
  let d = delete_every_third(d, 2001)
  let assert True = check(d)
  let assert 1335 = dict.size(d)
  let assert True = all_found(d, 0)
}
"#,
    );
}

/// The hooks return an `Int`, which is folded to 32 bits for the hash of the
/// values that hold them.
#[test]
fn hash_of_nested_dicts_i64() {
    run_dict_i64(
        r#"
@external(webassembly, "builtins", "hash")
fn hash(a: a) -> Int

pub fn main() {
  let a = dict.from_list([#(1, 2)])
  let b = dict.from_list([#(1, 3)])
  let c = dict.from_list([#(2, 2)])
  let assert False = hash([a]) == hash([b])
  let assert False = hash([a]) == hash([c])
  let assert False = hash([b]) == hash([c])
  let assert True = hash([a]) == hash([dict.from_list([#(1, 2)])])
}
"#,
    );
}

#[test]
fn module_with_the_name_of_a_runtime_module() {
    let src = "import builtins/dict as d\npub fn main() { d.hello() }";
    let (main_module, dep_modules) = super::compile(
        src,
        vec![(super::TEST_PACKAGE, "builtins/dict", "pub fn hello() { 1 }")],
    );
    let mut all_modules: std::collections::HashMap<_, _> = dep_modules
        .iter()
        .map(|(name, module)| (name.clone(), module))
        .collect();
    let _ = all_modules.insert(main_module.name.clone(), &main_module);
    let error = crate::webassembly::module(
        &main_module,
        &all_modules,
        &std::collections::HashMap::new(),
        &crate::webassembly::runtime_modules(),
        &super::wasm_config(crate::config::WasmInt::I32, crate::config::WasmFloat::F64),
        None,
    )
    .expect_err("a reserved module name");
    assert_eq!(
        error,
        crate::webassembly::Error::ReservedModuleName {
            name: "builtins/dict".into()
        }
    );
}

#[test]
fn runtime_external_with_a_wrong_signature() {
    let error = super::compile_wasm_error(
        r#"
@external(webassembly, "builtins", "dict_size")
fn size(dict: a) -> Int

pub fn main() { size(1) }
"#,
    );
    assert!(
        matches!(
            error,
            crate::webassembly::Error::WrongBuiltinFunctionSignature { ref name, .. }
                if name == "dict_size"
        ),
        "{error:?}"
    );
}

/// The type of an external of the runtime must have the types of the
/// function of the runtime, of the same module and name, and with the same
/// arguments.
#[test]
fn runtime_external_with_other_types() {
    for (name, signature) in [
        ("dict_size", "(dict: Dict(k, v)) -> Float"),
        ("dict_get", "(dict: Dict(k, v), key: k) -> Result(Int, v)"),
    ] {
        let error = super::compile_wasm_error(&format!(
            r#"
{DICT}

@external(webassembly, "builtins", "{name}")
fn f{signature}
"#
        ));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::WrongBuiltinFunctionSignature { name: ref got, .. }
                    if got == name
            ),
            "{name}{signature}: {error:?}"
        );
    }
}

#[test]
fn runtime_external_with_a_specific_signature() {
    let _ = run_dict(
        r#"
@external(webassembly, "builtins", "Dict")
type Dict(k, v)

@external(webassembly, "builtins", "dict_new")
fn new() -> Dict(Int, String)

@external(webassembly, "builtins", "dict_insert")
fn insert(dict: Dict(Int, String), key: Int, value: String) -> Dict(Int, String)

@external(webassembly, "builtins", "dict_size")
fn size(dict: Dict(Int, String)) -> Int

pub fn main() {
  let assert 2 = size(new() |> insert(1, "a") |> insert(2, "b"))
}
"#,
    );
}

/// Values that are not references, like the external numbers, are boxed in
/// a struct, without losing bits.
#[test]
fn dynamic_of_external_numbers() {
    let _ = run_dynamic(
        r#"
import dynamic

@external(webassembly, "builtins", "I32")
pub type I32

@external(webassembly, "builtins", "F64")
pub type F64

@external(webassembly, "builtins", "int_to_i32")
fn to_i32(a: Int) -> I32

@external(webassembly, "builtins", "float_to_f64")
fn to_f64(a: Float) -> F64

pub fn main() {
  let big = dynamic.cast(to_i32(2_147_483_647))
  let assert True = big == dynamic.cast(to_i32(2_147_483_647))
  let assert False = big == dynamic.cast(to_i32(1_073_741_823))
  let assert True = dynamic.cast(to_f64(1.5)) == dynamic.cast(to_f64(1.5))
  let assert False = dynamic.cast(to_f64(1.5)) == dynamic.cast(to_f64(2.5))
  let assert False = big == dynamic.cast(to_f64(1.5))
}
"#,
    );
}

/// Types that grow in their recursion. The equality, hash and inspect of a
/// type only handle its constructors with values, so they do not need the
/// ones of every `#(…)` level.
#[test]
fn growing_types() {
    let _ = run_dynamic(
        r##"
import dict
import dynamic

pub type T(a) {
  T(a, List(T(#(a, a))))
}

pub type N(a) {
  Flat(a)
  Nest(N(#(a, a)))
}

pub type D(a) {
  D(a, dict.Dict(D(#(a, a)), Int))
}

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

fn t(x: Int) -> T(Int) {
  T(1, [T(#(2, 3), [T(#(#(4, 5), #(6, x)), [])])])
}

fn n(x: Int) -> N(Int) {
  Nest(Nest(Flat(#(#(1, 2), #(3, x)))))
}

fn d(x: Int) -> D(Int) {
  D(1, dict.from_list([#(D(#(2, 3), dict.new()), x)]))
}

pub fn main() {
  let assert True = t(7) == t(7)
  let assert False = t(7) == t(8)
  let assert "T(1, [T(#(2, 3), [T(#(#(4, 5), #(6, 7)), [])])])" = inspect(t(7))
  let assert True = n(7) == n(7)
  let assert False = n(7) == n(8)
  let assert False = n(7) == Flat(7)
  let assert "Nest(Nest(Flat(#(#(1, 2), #(3, 7)))))" = inspect(n(7))
  let assert True = d(7) == d(7)
  let assert False = d(7) == d(8)
  let assert "D(1, dict.from_list([#(D(#(2, 3), dict.from_list([])), 7)]))" =
    inspect(d(7))
  let keys = dict.from_list([#(t(7), "t"), #(t(8), "u")])
  let assert Ok("t") = dict.get(keys, t(7))
  let assert Ok("u") = dict.get(keys, t(8))
  let assert Error(Nil) = dict.get(keys, t(9))
  let keys = dict.from_list([#(n(7), "n"), #(n(8), "m")])
  let assert Ok("n") = dict.get(keys, n(7))
  let assert Error(Nil) = dict.get(keys, n(9))
  let keys = dict.from_list([#(d(7), "d")])
  let assert Ok("d") = dict.get(keys, d(7))
  let assert Error(Nil) = dict.get(keys, d(8))
  let assert True = dynamic.cast(t(7)) == dynamic.cast(t(7))
  let assert False = dynamic.cast(n(7)) == dynamic.cast(n(8))
  let assert True = [1, 2] == [1, 2]
}
"##,
    );
}

/// The values of constants have the derived functions of their types, and a
/// constructor used only in a pattern changes nothing.
#[test]
fn derived_functions_of_constants() {
    let _ = run_dynamic(
        r#"
pub type P {
  P(Int)
  Q(Int)
  R(Int)
}

const a = [P(1), Q(2)]

const b = [P(1), Q(2)]

const c = [P(1), P(2)]

pub type S {
  S(Int)
}

const s = [S(1)]

const t = [S(1)]

@external(webassembly, "builtins", "inspect")
fn inspect(value: a) -> String

fn is_r(p: P) -> Bool {
  case p {
    R(_) -> True
    _ -> False
  }
}

pub fn main() {
  let assert True = a == b
  let assert False = a == c
  let assert "[P(1), Q(2)]" = inspect(a)
  let assert True = s == t
  let assert "[S(1)]" = inspect(s)
  let assert [False, False] = [is_r(P(1)), is_r(Q(2))]
}
"#,
    );
}

#[test]
fn constructors_in_constants() {
    let _ = run_dynamic(
        r#"
pub type T {
  A
  B(String)
  C(String, Int)
}

pub type W {
  W(fn(String) -> T)
}

const fs = [B, B]

const t = #(C, 1)

const w = W(B)

pub fn main() {
  let assert [f, g] = fs
  let assert True = f("x") == B("x")
  let assert True = g("y") == B("y")
  let assert #(h, n) = t
  let assert True = h("z", n) == C("z", 1)
  let assert W(k) = w
  let assert True = k("w") == B("w")
  let assert True = A != B("a")
}
"#,
    );
}

/// `string_find` against a search letter by letter, in both representations.
const STRING_FIND: &str = r#"
@external(webassembly, "builtins", "string_find")
fn find(a: String, b: String, from: Int) -> Int
@external(webassembly, "builtins", "string_codeunit_size")
fn size(a: String) -> Int
@external(webassembly, "builtins", "string_codeunit_slice")
fn slice(a: String, start: Int, length: Int) -> String
@external(webassembly, "builtins", "string_starts_with")
fn starts_with(a: String, b: String) -> Bool

pub fn main() {
  assert find("olá🎉😀", "😀", 0) == size("olá🎉")
  // every haystack of up to 6 letters from {a, b} against every needle of up
  // to 3 letters, from every index
  let assert True = all(words(6), fn(h) {
    all(words(3), fn(n) { all(range(0, size(h)), fn(i) { find(h, n, i) == naive_find(h, n, i) }) })
  })
}

fn naive_find(h: String, n: String, i: Int) -> Int {
  case i > size(h) {
    True -> -1
    False -> case starts_with(slice(h, i, size(h) - i), n) {
      True -> i
      False -> naive_find(h, n, i + 1)
    }
  }
}

fn words(max: Int) -> List(String) {
  case max {
    0 -> [""]
    _ -> ["", ..flat_map(words(max - 1), fn(w) { ["a" <> w, "b" <> w] })]
  }
}

fn flat_map(l: List(a), f: fn(a) -> List(b)) -> List(b) {
  case l {
    [] -> []
    [x, ..rest] -> append(f(x), flat_map(rest, f))
  }
}

fn append(a: List(a), b: List(a)) -> List(a) {
  case a {
    [] -> b
    [x, ..rest] -> [x, ..append(rest, b)]
  }
}

fn all(l: List(a), f: fn(a) -> Bool) -> Bool {
  case l {
    [] -> True
    [x, ..rest] -> f(x) && all(rest, f)
  }
}

fn range(from: Int, to: Int) -> List(Int) {
  case from > to {
    True -> []
    False -> [from, ..range(from + 1, to)]
  }
}
"#;

#[test]
fn string_find() {
    let result = run_wasm(STRING_FIND, vec![]);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn string_find_js_string() {
    let result = super::run_wasm_js(STRING_FIND, &[]);
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}
