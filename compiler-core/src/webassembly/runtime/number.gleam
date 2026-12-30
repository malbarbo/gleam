//// The text in a base from 2 to 36 of an `Int` of 32 or 64 bits, how to parse
//// it, and what `builtins/integer`, for one of any size, shares with it.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/base.{
  type Integer, bitwise_shift_left, int_to_integer, integer_to_int,
}
import builtins/bit_array.{type Words}

@external(webassembly, "builtins", "string_codeunit_size")
pub fn string_codeunit_size(string: String) -> Int

/// -1 out of range.
@external(webassembly, "builtins", "string_codeunit_at")
fn string_codeunit_at(string: String, index: Int) -> Int

@external(webassembly, "builtins", "bytes_new")
pub fn number_bytes_new(size: Int) -> Words

@external(webassembly, "builtins", "bytes_set")
fn bytes_set(bytes: Words, at: Int, byte: Int) -> Nil

@external(webassembly, "builtins", "bytes_to_string")
fn bytes_to_string(bytes: Words, start: Int, size: Int) -> String

/// The most characters of an `Int` of 64 bits, in base 2 and with a sign.
const max_size = 65

/// The most digits, in any base, of a number that always fits in 64 bits.
pub const number_short_size = 12

/// The number of the digits after an optional `+` or `-`. An error when it does
/// not fit in the `Int` of the program, whose width may not be the one of the
/// runtime.
pub fn int_parse(string: String, base: Int) -> Result(Integer, Nil) {
  let end = string_codeunit_size(string)
  let start = number_start(string, end)
  let is_negative = number_is_negative(string)
  let is_short = end - start <= number_short_size && program_int(1, 62) != 0
  case is_short {
    True -> number_parse_short(string, start, end, base, is_negative)
    False -> {
      let min = min_int()
      case parse_opposite(string, start, end, base, min, min / base, 0) {
        Ok(value) if is_negative -> Ok(int_to_integer(value))
        Ok(value) if value != min && end > 0 -> Ok(int_to_integer(0 - value))
        _ -> Error(Nil)
      }
    }
  }
}

/// Where the digits of `string` start: after a `+` or a `-`, unless it is all
/// the string, and then it is not a digit.
pub fn number_start(string: String, size: Int) -> Int {
  case string_codeunit_at(string, 0) {
    0x2B | 0x2D if size > 1 -> 1
    _ -> 0
  }
}

pub fn number_is_negative(string: String) -> Bool {
  string_codeunit_at(string, 0) == 0x2D
}

/// The number of `number_short_size` digits at most. An error when there are
/// none.
pub fn number_parse_short(
  string: String,
  start: Int,
  end: Int,
  base: Int,
  is_negative: Bool,
) -> Result(Integer, Nil) {
  case number_parse_digits(string, start, end, base, 0) {
    value if value < 0 || start == end -> Error(Nil)
    value if is_negative -> Ok(int_to_integer(0 - value))
    value -> Ok(int_to_integer(value))
  }
}

/// `value` with the digits from `at` to `end` after it, which has to fit in an
/// `Int` of 64 bits, or -1 when one of them is not a digit.
pub fn number_parse_digits(
  string: String,
  at: Int,
  end: Int,
  base: Int,
  value: Int,
) -> Int {
  case at < end {
    False -> value
    True -> {
      let digit = number_digit_at(string, at)
      case digit < base {
        True ->
          number_parse_digits(string, at + 1, end, base, value * base + digit)
        False -> -1
      }
    }
  }
}

/// The value of the digit at `at` in base 36, or 36 when it is not one.
pub fn number_digit_at(string: String, at: Int) -> Int {
  case string_codeunit_at(string, at) {
    codeunit if codeunit >= 0x30 && codeunit <= 0x39 -> codeunit - 0x30
    codeunit if codeunit >= 0x41 && codeunit <= 0x5A -> codeunit - 0x37
    codeunit if codeunit >= 0x61 && codeunit <= 0x7A -> codeunit - 0x57
    _ -> 36
  }
}

/// The opposite of the number is read, as there is one more negative number
/// than positive ones. `limit` is the smallest number that can be multiplied by
/// `base`.
fn parse_opposite(
  string: String,
  at: Int,
  end: Int,
  base: Int,
  min: Int,
  limit: Int,
  value: Int,
) -> Result(Int, Nil) {
  case at < end {
    False -> Ok(value)
    True -> {
      let digit = number_digit_at(string, at)
      case digit < base && value >= limit {
        False -> Error(Nil)
        True -> {
          let value = value * base
          case value >= min + digit {
            True -> {
              let value = value - digit
              parse_opposite(string, at + 1, end, base, min, limit, value)
            }
            False -> Error(Nil)
          }
        }
      }
    }
  }
}

/// The smallest `Int` of the program, of 32 or 64 bits.
fn min_int() -> Int {
  case program_int(1, 63) {
    0 -> program_int(1, 31)
    min -> min
  }
}

/// `value` times 2 to the `amount`, in the `Int` of the program: 0 when the
/// amount is not less than its width.
fn program_int(value: Int, amount: Int) -> Int {
  integer_to_int(int_to_integer(bitwise_shift_left(value, amount)))
}

pub fn int_to_base_string(value: Int, base: Int) -> String {
  let bytes = number_bytes_new(max_size)
  let is_negative = value < 0
  // The smallest `Int` has no opposite.
  let start = case is_negative {
    True -> number_write_opposite(bytes, max_size, value, base)
    False -> number_write_opposite(bytes, max_size, 0 - value, base)
  }
  number_text(bytes, start, max_size, is_negative)
}

/// The text of the characters of `bytes` from `start` to `end`, after a `-` when
/// the number is negative, for which there is a byte before them.
pub fn number_text(
  bytes: Words,
  start: Int,
  end: Int,
  is_negative: Bool,
) -> String {
  case is_negative {
    True -> {
      bytes_set(bytes, start - 1, 0x2D)
      bytes_to_string(bytes, start - 1, end - start + 1)
    }
    False -> bytes_to_string(bytes, start, end - start)
  }
}

/// Writes the opposite of `value`, which is not positive, before `end`, and
/// returns where it starts.
pub fn number_write_opposite(
  bytes: Words,
  end: Int,
  value: Int,
  base: Int,
) -> Int {
  let rest = value / base
  number_write_digit(bytes, end - 1, rest * base - value)
  case rest {
    0 -> end - 1
    _ -> number_write_opposite(bytes, end - 1, rest, base)
  }
}

/// Writes the character of `digit`, from 0 to 35.
pub fn number_write_digit(bytes: Words, at: Int, digit: Int) -> Nil {
  let character = case digit < 10 {
    True -> digit + 0x30
    False -> digit + 0x37
  }
  bytes_set(bytes, at, character)
}
