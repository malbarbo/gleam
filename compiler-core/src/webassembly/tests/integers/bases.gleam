//// Prints the text of numbers in some bases, which are `bases.txt` on Erlang,
//// see `expected.sh`, and parses it.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import numbers.{append, each, flat_map, map, power, random}

@external(erlang, "erlang", "integer_to_binary")
@external(webassembly, "builtins", "int_to_base_string")
fn to_base_string(number: Int, base: Int) -> String

@external(erlang, "erlang", "binary_to_integer")
fn binary_to_integer(string: String, base: Int) -> Int

@external(webassembly, "builtins", "int_parse")
fn parse(string: String, base: Int) -> Result(Int, Nil) {
  Ok(binary_to_integer(string, base))
}

pub fn main() {
  // The groups of digits of the bases 3 and 36 may have the high bit of 32
  // bits, and the characters of the bases 8 and 32 cross the digits.
  use base <- each([2, 3, 7, 8, 10, 16, 32, 36])
  use number <- each(operands(base))
  let text = to_base_string(number, base)
  echo #(base, text)
  let opposite = to_base_string(-number, base)
  assert opposite == { "-" <> text } || number == 0
  // The numbers were made by arithmetic.
  assert parse(text, base) == Ok(number)
  assert parse("+000" <> text, base) == Ok(number)
  assert parse(opposite, base) == Ok(-number)
}

/// The powers of `base` and of 2^32, whose digits are 0, and the numbers around
/// them, some with as many characters as one or two groups, and some with random
/// digits.
fn operands(base: Int) -> List(Int) {
  let counts = [
    0, 1, 2, 5, 6, 7, 9, 10, 11, 12, 13, 18, 19, 20, 21, 22, 23, 24, 39, 40, 41,
    63, 64, 65, 200,
  ]
  let powers =
    append(
      map(counts, fn(count) { power_of(base, count) }),
      map([1, 2, 3, 4], fn(count) { power(32 * count) }),
    )
  let around = flat_map(powers, fn(power) { [power - 1, power, power + 1] })
  append(around, map([3, 8, 13, 20], fn(size) { random(size, size, 0) }))
}

fn power_of(base: Int, count: Int) -> Int {
  case count {
    0 -> 1
    _ -> base * power_of(base, count - 1)
  }
}
