//// Prints, for each operand, numbers made from the results of the operations of
//// `gleam/int` on bits, of the shifts and of the conversions with `Float`, which
//// are `bits.txt` on Erlang, see `expected.sh`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

@external(erlang, "erlang", "band")
@external(webassembly, "builtins", "int_bitwise_and")
fn and(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bor")
@external(webassembly, "builtins", "int_bitwise_or")
fn or(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bxor")
@external(webassembly, "builtins", "int_bitwise_exclusive_or")
fn exclusive_or(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsl")
@external(webassembly, "builtins", "int_bitwise_shift_left")
fn shift_left(a: Int, b: Int) -> Int

@external(erlang, "erlang", "bsr")
@external(webassembly, "builtins", "int_bitwise_shift_right")
fn shift_right(a: Int, b: Int) -> Int

@external(erlang, "erlang", "float")
@external(webassembly, "builtins", "int_to_float")
fn to_float(a: Int) -> Float

@external(erlang, "erlang", "trunc")
@external(webassembly, "builtins", "float_truncate")
fn truncate(a: Float) -> Int

@external(erlang, "erlang", "round")
@external(webassembly, "builtins", "float_round")
fn round(a: Float) -> Int

pub fn main() {
  let operands = operands()
  let amounts = [
    0, 1, 2, 29, 30, 31, 32, 33, 61, 62, 63, 64, 65, 95, 96, 97, 128, 200, 1000,
  ]
  let amounts = append(amounts, map(amounts, fn(n) { -n }))
  each(operands, fn(a) {
    echo #(
      a,
      total(operands, fn(b) { and(a, b) }),
      total(operands, fn(b) { or(a, b) }),
      total(operands, fn(b) { exclusive_or(a, b) }),
      total(amounts, fn(n) { shift_left(a, n) }),
      total(amounts, fn(n) { shift_right(a, n) }),
      truncate(to_float(a)),
      round(to_float(a) *. 0.75),
      truncate(to_float(a) *. 1.0e200),
    )
    Nil
  })
}

/// The numbers around the limits of each form of an `Int` and of the 53 bits of
/// a `Float`, where the ones in the middle of two take the even one, and some
/// with random digits.
fn operands() -> List(Int) {
  let limits =
    flat_map([0, 30, 31, 32, 53, 54, 62, 63, 64, 96, 128], fn(bits) {
      let power = power(bits)
      [power - 1, power, power + 1]
    })
  let ties =
    flat_map([power(53) + 1, power(53) + 3], fn(odd) {
      flat_map([power(9), power(11), power(50)], fn(power) {
        [odd * power - 1, odd * power, odd * power + 1]
      })
    })
  let random = map(range(1, 8, []), fn(size) { random(size, size, 0) })
  let numbers = append(limits, append(ties, random))
  append(numbers, map(numbers, fn(n) { -n }))
}

fn total(operands: List(Int), result: fn(Int) -> Int) -> Int {
  fold(operands, 0, fn(total, operand) {
    // The base is odd and the modulus is a prime, 2^89 - 1.
    { total * 1_000_003 + result(operand) }
    % 618_970_019_642_690_137_449_562_111
  })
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
