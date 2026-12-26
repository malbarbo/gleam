// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/bit_array
import gleam/list
import gleam/order
import gleam/string
import props/gen
import qcheck

pub fn graphemes_test() {
  use s <- qcheck.given(gen.string())
  let graphemes = string.to_graphemes(s)
  assert string.concat(graphemes) == s
  assert string.length(s) == list.length(graphemes)
  assert string.reverse(s) == string.concat(list.reverse(graphemes))
  assert string.first(s) == list.first(graphemes)
  assert string.last(s) == list.last(graphemes)
}

pub fn codepoints_test() {
  use s <- qcheck.given(gen.string())
  assert string.from_utf_codepoints(string.to_utf_codepoints(s)) == s
  let bytes = bit_array.from_string(s)
  assert string.byte_size(s) == bit_array.byte_size(bytes)
  assert bit_array.to_string(bytes) == Ok(s)
  assert bit_array.is_utf8(bytes)
}

pub fn concat_test() {
  use #(a, b, c) <- qcheck.given(qcheck.tuple3(
    gen.string(),
    gen.string(),
    gen.string(),
  ))
  let s = a <> b <> c
  assert string.starts_with(s, a)
  assert string.ends_with(s, c)
  // On OTP 27, string:find does not find a part that ends in a flag followed
  // by another: string:find("a🇧🇷🇧🇷", "a🇧🇷") == nomatch.
  assert string.contains(s, b) || gen.erlang() && string.contains(b, "🇧🇷")
  assert string.byte_size(s)
    == string.byte_size(a) + string.byte_size(b) + string.byte_size(c)
  assert string.append(a, b) == a <> b
  assert string.concat([a, b, c]) == s
  assert string.join([a, b, c], "") == s
}

pub fn split_join_test() {
  use #(s, separator) <- qcheck.given(qcheck.tuple2(gen.string(), gen.string()))
  case separator {
    "" -> Nil
    _ -> {
      let parts = string.split(s, separator)
      assert string.join(parts, separator) == s
      assert list.all(parts, fn(part) { !string.contains(part, separator) })
      case string.split_once(s, separator) {
        Ok(#(before, after)) -> {
          assert before <> separator <> after == s
          assert !string.contains(before, separator)
        }
        Error(Nil) -> {
          assert !string.contains(s, separator)
        }
      }
    }
  }
}

pub fn slice_test() {
  use #(s, n) <- qcheck.given(qcheck.tuple2(
    gen.string(),
    qcheck.bounded_int(0, 8),
  ))
  assert string.slice(s, 0, n) <> string.drop_start(s, n) == s
  assert string.drop_end(s, n) <> string.slice(s, string.length(s) - n, n) == s
    || n > string.length(s)
  assert string.length(string.slice(s, 0, n)) == int_min(n, string.length(s))
  assert string.slice(s, -n, n) == string.slice(s, string.length(s) - n, n)
    || n > string.length(s)
}

fn int_min(a: Int, b: Int) -> Int {
  case a < b {
    True -> a
    False -> b
  }
}

pub fn compare_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(gen.string(), gen.string()))
  assert { a == b } == { string.compare(a, b) == order.Eq }
  assert string.compare(a, b) == order.negate(string.compare(b, a))
  assert string.compare(a, a <> b) != order.Gt
}

pub fn case_test() {
  use s <- qcheck.given(gen.string())
  let lower = string.lowercase(s)
  let upper = string.uppercase(s)
  assert string.lowercase(lower) == lower
  assert string.uppercase(upper) == upper
}

pub fn trim_pad_test() {
  use #(s, n) <- qcheck.given(qcheck.tuple2(
    gen.string(),
    qcheck.bounded_int(0, 10),
  ))
  let trimmed = string.trim(s)
  assert string.trim(trimmed) == trimmed
  assert string.trim_start(string.trim_end(s)) == trimmed
  assert string.contains(s, trimmed)
  assert string.length(string.pad_start(s, n, "-")) >= n
  assert string.ends_with(string.pad_start(s, n, "-"), s)
  assert string.starts_with(string.pad_end(s, n, "-"), s)
  assert string.repeat(s, 3) == s <> s <> s
}

pub fn replace_test() {
  use #(s, from, to) <- qcheck.given(qcheck.tuple3(
    gen.string(),
    gen.string(),
    gen.string(),
  ))
  case from {
    "" -> Nil
    _ -> {
      assert string.replace(s, from, to)
        == string.join(string.split(s, from), to)
    }
  }
}

pub fn inspect_test() {
  use s <- qcheck.given(gen.string())
  let inspected = string.inspect(s)
  assert string.starts_with(inspected, "\"")
  assert string.ends_with(inspected, "\"")
  assert string.inspect([s]) == "[" <> inspected <> "]"
}
