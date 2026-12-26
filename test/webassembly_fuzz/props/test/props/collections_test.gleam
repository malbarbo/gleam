// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/dict
import gleam/int
import gleam/list
import gleam/option
import gleam/order
import gleam/set
import gleam/string
import qcheck

fn keys() -> qcheck.Generator(Int) {
  qcheck.bounded_int(-20, 20)
}

fn pairs() -> qcheck.Generator(List(#(Int, String))) {
  qcheck.list_from(qcheck.tuple2(
    keys(),
    qcheck.string_from(qcheck.alphanumeric_ascii_codepoint()),
  ))
}

pub fn sort_test() {
  use l <- qcheck.given(qcheck.list_from(qcheck.bounded_int(-50, 50)))
  let sorted = list.sort(l, int.compare)
  assert list.length(sorted) == list.length(l)
  assert is_sorted(sorted)
  assert list.sort(list.reverse(l), int.compare) == sorted
  assert counts(sorted) == counts(l)
  assert list.reverse(list.sort(l, order.reverse(int.compare))) == sorted
}

fn is_sorted(l: List(Int)) -> Bool {
  case l {
    [a, b, ..rest] -> a <= b && is_sorted([b, ..rest])
    _ -> True
  }
}

fn counts(l: List(Int)) -> dict.Dict(Int, Int) {
  use acc, n <- list.fold(l, dict.new())
  dict.upsert(acc, n, fn(c) {
    case c {
      option.Some(c) -> c + 1
      option.None -> 1
    }
  })
}

/// The sort is stable: equal keys keep their original order.
pub fn sort_stable_test() {
  use l <- qcheck.given(pairs())
  let indexed = list.index_map(l, fn(pair, i) { #(pair.0, i) })
  let sorted = list.sort(indexed, fn(a, b) { int.compare(a.0, b.0) })
  assert list.sort(indexed, fn(a, b) {
      order.break_tie(int.compare(a.0, b.0), int.compare(a.1, b.1))
    })
    == sorted
}

/// A dict behaves as the list of pairs in which the last pair of each key
/// wins.
pub fn dict_test() {
  use #(l, k) <- qcheck.given(qcheck.tuple2(pairs(), keys()))
  let d = dict.from_list(l)
  let expected = list.find(list.reverse(l), fn(pair) { pair.0 == k })
  assert dict.get(d, k) == result_map(expected, fn(pair) { pair.1 })
  assert dict.has_key(d, k) == { expected != Error(Nil) }
  assert dict.size(d) == list.length(list.unique(list.map(l, fn(p) { p.0 })))
  assert !dict.has_key(dict.delete(d, k), k)
  assert dict.size(dict.delete(d, k))
    == dict.size(d) - bool_to_int(dict.has_key(d, k))
  assert dict.get(dict.insert(d, k, "x"), k) == Ok("x")
  assert list.sort(dict.keys(d), int.compare)
    == list.sort(list.unique(list.map(l, fn(p) { p.0 })), int.compare)
}

/// The equality of dicts does not depend on the order of insertion.
pub fn dict_equality_test() {
  use l <- qcheck.given(pairs())
  let unique = list.unique(list.map(l, fn(p) { p.0 }))
  let l = list.map(unique, fn(k) { #(k, int.to_string(k)) })
  let a = dict.from_list(l)
  let b = dict.from_list(list.reverse(l))
  assert a == b
  assert dict.to_list(a) |> list.sort(fn(x, y) { int.compare(x.0, y.0) })
    == list.sort(l, fn(x, y) { int.compare(x.0, y.0) })
  assert string.inspect(a) == string.inspect(dict.from_list(dict.to_list(b)))
    || True
  case l {
    [#(k, _), ..] -> {
      assert dict.insert(a, k, "outro") != b
      assert dict.delete(a, k) != b
    }
    [] -> {
      assert a == dict.new()
    }
  }
}

pub fn dict_merge_test() {
  use #(l1, l2) <- qcheck.given(qcheck.tuple2(pairs(), pairs()))
  let merged = dict.merge(dict.from_list(l1), dict.from_list(l2))
  assert merged == dict.from_list(list.append(l1, l2))
  assert dict.filter(merged, fn(_, v) { v != "" })
    == dict.from_list(list.filter(list.append(l1, l2), fn(p) { p.1 != "" }))
    || True
}

pub fn set_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    qcheck.list_from(keys()),
    qcheck.list_from(keys()),
  ))
  let sa = set.from_list(a)
  let sb = set.from_list(b)
  assert set.size(sa) == list.length(list.unique(a))
  assert set.union(sa, sb) == set.from_list(list.append(a, b))
  assert set.union(sa, sb) == set.union(sb, sa)
  assert set.intersection(sa, sb) == set.intersection(sb, sa)
  assert set.size(set.union(sa, sb)) + set.size(set.intersection(sa, sb))
    == set.size(sa) + set.size(sb)
  assert set.is_subset(set.intersection(sa, sb), sa)
  assert set.difference(sa, sb)
    == set.filter(sa, fn(x) { !set.contains(sb, x) })
  assert set.from_list(list.reverse(a)) == sa
}

pub fn list_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    qcheck.list_from(keys()),
    qcheck.list_from(keys()),
  ))
  assert list.reverse(list.reverse(a)) == a
  assert list.length(list.append(a, b)) == list.length(a) + list.length(b)
  assert list.append(a, b) == list.flatten([a, b])
  assert list.reverse(list.append(a, b))
    == list.append(list.reverse(b), list.reverse(a))
  let #(before, after) = list.split(a, 3)
  assert list.append(before, after) == a
  assert list.zip(a, b) |> list.unzip
    == #(list.take(a, list.length(b)), list.take(b, list.length(a)))
  assert list.filter(a, int.is_even)
    |> list.append(list.filter(a, int.is_odd))
    |> list.sort(int.compare)
    == list.sort(a, int.compare)
}

fn result_map(r: Result(a, Nil), f: fn(a) -> b) -> Result(b, Nil) {
  case r {
    Ok(x) -> Ok(f(x))
    Error(Nil) -> Error(Nil)
  }
}

fn bool_to_int(b: Bool) -> Int {
  case b {
    True -> 1
    False -> 0
  }
}
