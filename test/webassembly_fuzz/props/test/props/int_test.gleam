// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/float
import gleam/int
import gleam/list
import gleam/order
import props/gen
import qcheck

const min_int = -9_223_372_036_854_775_808

pub fn to_string_parse_test() {
  use n <- qcheck.given(gen.int(bitwise: False))
  assert int.parse(int.to_string(n)) == Ok(n)
}

pub fn to_base_string_parse_test() {
  use #(n, base) <- qcheck.given(qcheck.tuple2(
    gen.int(bitwise: False),
    qcheck.bounded_int(2, 36),
  ))
  let assert Ok(s) = int.to_base_string(n, base)
  assert int.base_parse(s, base) == Ok(n)
}

/// Truncated division and remainder: q * b + r == a, and r has the sign of a.
pub fn divide_remainder_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    gen.int(bitwise: False),
    gen.non_zero_int(bitwise: False),
  ))
  // min_int / -1 overflows in 64 bits; the targets differ by design.
  use <- skip(a == min_int && b == -1)
  let q = a / b
  let r = a % b
  assert q * b + r == a
  assert r == 0 || { r < 0 } == { a < 0 }
  assert int.absolute_value(r) < int.absolute_value(b) || b == min_int
  assert int.remainder(a, b) == Ok(r)
  assert int.divide(a, b) == Ok(q)
}

/// Floored division and modulo: m has the sign of b.
pub fn floor_divide_modulo_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    gen.int(bitwise: False),
    gen.non_zero_int(bitwise: False),
  ))
  use <- skip(a == min_int && b == -1)
  // On JavaScript, q * b can pass 2^53 and lose precision.
  use <- skip(gen.javascript() && int.absolute_value(a) > 4_503_599_627_370_496)
  let assert Ok(q) = int.floor_divide(a, b)
  let assert Ok(m) = int.modulo(a, b)
  assert q * b + m == a
  assert m == 0 || { m < 0 } == { b < 0 }
}

pub fn division_by_zero_test() {
  use a <- qcheck.given(gen.int(bitwise: False))
  assert a / 0 == 0
  assert a % 0 == 0
  assert int.modulo(a, 0) == Error(Nil)
  assert int.floor_divide(a, 0) == Error(Nil)
  assert int.remainder(a, 0) == Error(Nil)
}

pub fn bitwise_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    gen.int(bitwise: True),
    gen.int(bitwise: True),
  ))
  let not = int.bitwise_not
  assert not(not(a)) == a
  assert not(a) == -1 - a
  assert not(int.bitwise_and(a, b)) == int.bitwise_or(not(a), not(b))
  assert int.bitwise_exclusive_or(a, b)
    == int.bitwise_and(int.bitwise_or(a, b), not(int.bitwise_and(a, b)))
  assert int.bitwise_exclusive_or(int.bitwise_exclusive_or(a, b), b) == a
  assert int.bitwise_and(a, b) + int.bitwise_or(a, b) == a + b
    || gen.javascript()
}

/// The right shift is arithmetic: it rounds down.
pub fn shift_test() {
  use #(a, k) <- qcheck.given(qcheck.tuple2(
    qcheck.bounded_int(-2_147_483_648, 2_147_483_647),
    gen.shift(31),
  ))
  let power = int.bitwise_shift_left(1, k)
  let shifted = int.bitwise_shift_right(a, k)
  assert int.bitwise_shift_left(a, -k) == shifted
  assert int.floor_divide(a, power) == Ok(shifted) || gen.javascript()
  // With 64 bits, the left shift of a value of 32 bits loses nothing.
  assert int.bitwise_shift_right(int.bitwise_shift_left(a, k), k) == a
    || gen.javascript()
}

pub fn compare_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(
    gen.int(bitwise: False),
    gen.int(bitwise: False),
  ))
  assert { a < b } == !{ a >= b }
  assert { a > b } == !{ a <= b }
  assert { a == b } == { int.compare(a, b) == order.Eq }
  assert { a < b } == { int.compare(a, b) == order.Lt }
  assert list.sort([a, b], int.compare) == [int.min(a, b), int.max(a, b)]
  assert int.clamp(a, int.min(a, b), int.max(a, b)) == a
}

pub fn to_float_test() {
  use n <- qcheck.given(gen.uniform(54))
  // The integers up to 2^53 are exact in a Float.
  assert float.truncate(int.to_float(n)) == n
  assert float.round(int.to_float(n)) == n
}

pub fn sum_product_test() {
  use l <- qcheck.given(qcheck.list_from(qcheck.bounded_int(-1000, 1000)))
  assert int.sum(l) == list.fold(l, 0, fn(acc, n) { acc + n })
  assert int.sum(l) == int.sum(list.reverse(l))
}

fn skip(condition: Bool, f: fn() -> Nil) -> Nil {
  case condition {
    True -> Nil
    False -> f()
  }
}
