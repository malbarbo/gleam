//// Prints, for each operand and each operation of `Int`, a number made from
//// the results with all the operands, which is `operations.txt` on Erlang, see
//// `expected.sh`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import numbers.{append, each, flat_map, fold, map, power, random, range}

pub fn main() {
  let operands = operands()
  each(operands, fn(a) {
    echo #(
      a,
      total(operands, fn(b) { a + b }),
      total(operands, fn(b) { a - b }),
      total(operands, fn(b) { a * b }),
      total(operands, fn(b) { a / b }),
      total(operands, fn(b) { a % b }),
      total(operands, fn(b) { order(a, b) }),
    )
    Nil
  })
  // The division of longer numbers, with random digits.
  each(range(1, 40, []), fn(size) {
    let a = random(size, 7 * size + 1, 0)
    echo total(range(1, 40, []), fn(other) {
      let b = random(other, 3 * other + size, 0)
      { a * b - 1 } / b + { a * b + 1 } / -b * 3 + a % b * 5 + -a / b * 7
    })
    Nil
  })
}

/// The numbers around the limits of each form of an `Int`, and the ones with the
/// digits that take the rare steps of the division.
fn operands() -> List(Int) {
  let limits =
    flat_map([0, 30, 31, 32, 62, 63, 64, 96], fn(bits) {
      let power = power(bits)
      [power - 1, power, power + 1]
    })
  let digits = [0, 1, 2_147_483_648, 4_294_967_295]
  let two =
    flat_map(digits, fn(low) {
      flat_map(digits, fn(middle) {
        flat_map([1, 2_147_483_648, 4_294_967_295], fn(high) {
          [{ high * power(32) + middle } * power(32) + low]
        })
      })
    })
  // The digit of the quotient is guessed 1 above, and the divisor is added
  // back: 7fffffff 80000000 00000000 00000000 over 80000000 00000000 00000001.
  let add_back = [
    power(127) - power(95),
    power(95) + 1,
  ]
  let numbers = append(add_back, append(limits, two))
  append(numbers, map(numbers, fn(n) { -n }))
}

fn order(a: Int, b: Int) -> Int {
  bit(a < b)
  + 2
  * bit(a <= b)
  + 4
  * bit(a > b)
  + 8
  * bit(a >= b)
  + 16
  * bit(a == b)
  + 32
  * bit(a != b)
}

fn bit(value: Bool) -> Int {
  case value {
    True -> 1
    False -> 0
  }
}

fn total(operands: List(Int), result: fn(Int) -> Int) -> Int {
  fold(operands, 0, fn(total, operand) {
    // The base is odd and the modulus is a prime, 2^89 - 1.
    { total * 1_000_003 + result(operand) }
    % 618_970_019_642_690_137_449_562_111
  })
}
