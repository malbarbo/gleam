//// Prints, for each operand, numbers made from the results of the operations of
//// `gleam/int` on bits, of the shifts and of the conversions with `Float`, which
//// are `bits.txt` on Erlang, see `expected.sh`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import numbers.{append, each, flat_map, fold, map, power, random, range}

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
