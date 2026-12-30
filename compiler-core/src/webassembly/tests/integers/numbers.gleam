//// What the programs of this directory make their operands with.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

/// A number of `size` digits of 32 bits.
pub fn random(size: Int, seed: Int, number: Int) -> Int {
  case size {
    0 -> number
    _ -> {
      let seed = { seed * 6_364_136_223_846_793_005 + 1 } % power(64)
      random(size - 1, seed, number * power(32) + seed / power(32))
    }
  }
}

pub fn power(bits: Int) -> Int {
  power_of(2, bits)
}

pub fn power_of(base: Int, count: Int) -> Int {
  case count {
    0 -> 1
    _ -> base * power_of(base, count - 1)
  }
}

pub fn range(from: Int, to: Int, list: List(Int)) -> List(Int) {
  case from > to {
    True -> list
    False -> range(from, to - 1, [to, ..list])
  }
}

pub fn fold(list: List(a), value: b, f: fn(b, a) -> b) -> b {
  case list {
    [] -> value
    [first, ..rest] -> fold(rest, f(value, first), f)
  }
}

pub fn each(list: List(a), f: fn(a) -> Nil) -> Nil {
  fold(list, Nil, fn(_, item) { f(item) })
}

pub fn map(list: List(a), f: fn(a) -> b) -> List(b) {
  case list {
    [] -> []
    [first, ..rest] -> [f(first), ..map(rest, f)]
  }
}

pub fn append(a: List(a), b: List(a)) -> List(a) {
  case a {
    [] -> b
    [first, ..rest] -> [first, ..append(rest, b)]
  }
}

pub fn flat_map(list: List(a), f: fn(a) -> List(b)) -> List(b) {
  fold(list, [], fn(all, item) { append(all, f(item)) })
}
