//// Prints numbers whose text takes each number of groups of digits, which is
//// `decimal.txt` on Erlang, see `expected.sh`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import numbers.{append, each, flat_map, map, power, random, range}

pub fn main() {
  each(operands(), fn(number) {
    echo #(number, -number)
    Nil
  })
}

/// The powers of 10 and of 2^32, whose groups or digits are 0, the numbers
/// around them, and some with random digits.
fn operands() -> List(Int) {
  let powers =
    append(
      map(range(0, 60, []), power_of_10),
      map(range(1, 10, []), fn(count) { power(32 * count) }),
    )
  let around =
    flat_map(powers, fn(power) { [power - 1, power, power + 1, power * 7] })
  append(around, map(range(1, 24, []), fn(size) { random(size, size, 0) }))
}

fn power_of_10(count: Int) -> Int {
  case count {
    0 -> 1
    _ -> 10 * power_of_10(count - 1)
  }
}
