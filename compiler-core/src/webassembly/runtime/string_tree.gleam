//// A rope: the `StringTree` that the WebAssembly target provides to
//// `@external(webassembly, "builtins", "StringTree")`, as strings are flat
//// arrays and repeated appends would copy. Its public functions are reached
//// with `@external(webassembly, "builtins", "string_tree_...")`.
////
//// Every node stores its size in bytes, so `byte_size` is constant time.
//// Converting a rope to a string collects the leaves in a list (tail
//// recursively, with an explicit stack) and concatenates them with a single
//// builtin call.
////
//// Equality, hash and inspect are those of the content: the rope of `"a"` and
//// `"b"` and the one of `"ab"` are the same text, as on JavaScript.
////
//// It is plain Gleam that imports only `builtins/base`, so it also compiles
//// (and can be tested) on Erlang.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/base.{
  concat_strings, hash, inspect, reverse_and_prepend, string_byte_size,
}

pub opaque type StringTree {
  Leaf(size: Int, string: String)
  Many(size: Int, ropes: List(StringTree))
}

pub fn string_tree_from_string(string: String) -> StringTree {
  Leaf(string_byte_size(string), string)
}

pub fn string_tree_concat(ropes: List(StringTree)) -> StringTree {
  Many(sum_sizes(ropes, 0), ropes)
}

fn sum_sizes(ropes: List(StringTree), acc: Int) -> Int {
  case ropes {
    [] -> acc
    [rope, ..rest] -> sum_sizes(rest, acc + rope.size)
  }
}

pub fn string_tree_byte_size(rope: StringTree) -> Int {
  rope.size
}

pub fn string_tree_to_string(rope: StringTree) -> String {
  case rope {
    Leaf(string:, ..) -> string
    _ -> concat_strings(leaves([rope], []))
  }
}

/// The strings of the leaves, in order. The stack holds the ropes still to
/// visit, the rightmost on top, so the leaves are prepended in order.
fn leaves(stack: List(StringTree), acc: List(String)) -> List(String) {
  case stack {
    [] -> acc
    [Leaf(string:, ..), ..stack] -> leaves(stack, [string, ..acc])
    [Many(ropes:, ..), ..stack] ->
      leaves(reverse_and_prepend(ropes, stack), acc)
  }
}

pub fn string_tree_is_equal(a: StringTree, b: StringTree) -> Bool {
  a.size == b.size && string_tree_to_string(a) == string_tree_to_string(b)
}

// -- Type hooks ---------------------------------------------------------------

/// The hash of the content, consistent with `string_tree_is_equal`.
pub fn string_tree_hash(rope: StringTree) -> Int {
  hash(string_tree_to_string(rope))
}

/// The text of the content, as `string.inspect` shows a `String`.
pub fn string_tree_inspect(rope: StringTree) -> String {
  inspect(string_tree_to_string(rope))
}
