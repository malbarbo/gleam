//// Prints, for each operand, numbers made from the integers of any size that are
//// written to and read from bit arrays, which are `segments.txt` on Erlang, see
//// `expected.sh`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

const constant = <<
  1_000_000_000_000_000_000_000_000_000_000:100,
  -1_000_000_000_000_000_000_000_000_000_000:little-105, -1:70,
>>

pub fn main() {
  let sizes = [
    0, 1, 7, 8, 9, 31, 32, 33, 40, 62, 63, 64, 65, 71, 72, 95, 96, 97, 104, 128,
    131, 160, 200, 1000,
  ]
  echo digest(constant)
  each(operands(), fn(a) {
    echo #(
      a,
      total(sizes, fn(size) { digest(<<a:size(size)>>) }),
      total(sizes, fn(size) { digest(<<a:little-size(size)>>) }),
      total(sizes, fn(size) { digest(<<5:3, a:size(size), 2:6>>) }),
      total(sizes, fn(size) { digest(<<5:3, a:little-size(size), 2:6>>) }),
      digest(<<a, a:32, a:64, a:65, a:little-64, a:little-90, a:3-unit(40)>>),
      total(sizes, fn(size) { digest(<<a:size(size)-unit(3)>>) }),
    )
    Nil
  })
  each(range(1, 12, []), fn(seed) {
    let bits = <<random(33, seed, 0):1056>>
    echo #(
      total(sizes, fn(size) { read(bits, 0, size) }),
      total(sizes, fn(size) { read(bits, 3, size) }),
      constant_sizes(bits),
    )
    Nil
  })
  // Only bits that are 0 or 1, and the ends of what fits in 64 bits.
  each([0, -1, power(1000), power(1055), power(1055) + 1], fn(value) {
    let bits = <<value:1056>>
    echo total(sizes, fn(size) { read(bits, 0, size) })
    echo total(sizes, fn(size) { read(bits, 992, min(size, 64)) })
    Nil
  })
  each(sizes, fn(size) {
    echo #(
      size,
      literals(<<1:size(size)>>, size),
      literals(<<-1:size(size)>>, size),
    )
    Nil
  })
  each([99, 100, 200], fn(size) {
    let bits = <<1_000_000_000_000_000_000_000_000_000_000:size(size)>>
    echo literals(bits, size)
    Nil
  })
}

/// A number made from the integers of `size` bits of `bits` after `skip`.
fn read(bits: BitArray, skip: Int, size: Int) -> Int {
  let assert <<_:size(skip), a:size(size), _:bits>> = bits
  let assert <<_:size(skip), b:signed-size(size), _:bits>> = bits
  let assert <<_:size(skip), c:little-size(size), _:bits>> = bits
  let assert <<_:size(skip), d:little-signed-size(size), rest:bits>> = bits
  total([a, b, c, d, digest(rest)], fn(n) { n })
}

fn constant_sizes(bits: BitArray) -> #(Int, Int, Int, Int, Int, Int, Int) {
  let assert <<
    a:63,
    b:64,
    c:signed-64,
    d:signed-65,
    e:little-100,
    f:little-signed-96,
    g:signed-200,
    _:bits,
  >> = bits
  #(a, b, c, d, e, f, g)
}

/// Which literal of `size` bits is `bits`.
fn literals(bits: BitArray, size: Int) -> Int {
  case bits {
    <<1:size(size)>> -> 1
    <<-1:signed-size(size)>> -> 2
    <<1_000_000_000_000_000_000_000_000_000_000:size(size)>> -> 3
    <<1:little-size(size)>> -> 4
    _ -> 5
  }
}

/// A number made from all the bits.
fn digest(bits: BitArray) -> Int {
  digest_loop(bits, 1)
}

fn digest_loop(bits: BitArray, value: Int) -> Int {
  case bits {
    <<byte, rest:bits>> -> digest_loop(rest, mix(value, byte))
    <<bit:1, rest:bits>> -> digest_loop(rest, mix(value, bit + 256))
    _ -> value
  }
}

fn mix(value: Int, item: Int) -> Int {
  // The base is odd and the modulus is a prime, 2^89 - 1.
  { value * 1_000_003 + item } % 618_970_019_642_690_137_449_562_111
}

fn total(items: List(a), result: fn(a) -> Int) -> Int {
  fold(items, 0, fn(total, item) { mix(total, result(item)) })
}

fn min(a: Int, b: Int) -> Int {
  case a < b {
    True -> a
    False -> b
  }
}

/// The numbers around the limits of each form of an `Int`, and some with random
/// digits.
fn operands() -> List(Int) {
  let limits =
    flat_map([0, 8, 30, 31, 32, 63, 64, 96, 128], fn(bits) {
      let power = power(bits)
      [power - 1, power, power + 1]
    })
  let random = map(range(1, 8, []), fn(size) { random(size, size, 0) })
  let numbers = append(limits, random)
  append(numbers, map(numbers, fn(n) { -n }))
}

/// A number of `size` digits of 32 bits.
fn random(size: Int, seed: Int, number: Int) -> Int {
  case size {
    0 -> number
    _ -> {
      let seed = { seed * 6_364_136_223_846_793_005 + 1 } % power(64)
      random(size - 1, seed, number * power(32) + seed / power(32))
    }
  }
}

fn power(bits: Int) -> Int {
  case bits {
    0 -> 1
    _ -> 2 * power(bits - 1)
  }
}

fn range(from: Int, to: Int, list: List(Int)) -> List(Int) {
  case from > to {
    True -> list
    False -> range(from, to - 1, [to, ..list])
  }
}

fn fold(list: List(a), value: b, f: fn(b, a) -> b) -> b {
  case list {
    [] -> value
    [first, ..rest] -> fold(rest, f(value, first), f)
  }
}

fn each(list: List(a), f: fn(a) -> Nil) -> Nil {
  fold(list, Nil, fn(_, item) { f(item) })
}

fn map(list: List(a), f: fn(a) -> b) -> List(b) {
  case list {
    [] -> []
    [first, ..rest] -> [f(first), ..map(rest, f)]
  }
}

fn append(a: List(a), b: List(a)) -> List(a) {
  case a {
    [] -> b
    [first, ..rest] -> [first, ..append(rest, b)]
  }
}

fn flat_map(list: List(a), f: fn(a) -> List(b)) -> List(b) {
  fold(list, [], fn(all, item) { append(all, f(item)) })
}
