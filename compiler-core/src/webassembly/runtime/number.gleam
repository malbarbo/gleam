//// The text in a base from 2 to 36 of an `Int` of 32 or 64 bits, and what
//// `builtins/integer`, for one of any size, shares with it.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/bit_array.{type Words}

@external(webassembly, "builtins", "bytes_new")
pub fn number_bytes_new(size: Int) -> Words

@external(webassembly, "builtins", "bytes_set")
fn bytes_set(bytes: Words, at: Int, byte: Int) -> Nil

@external(webassembly, "builtins", "bytes_to_string")
fn bytes_to_string(bytes: Words, start: Int, size: Int) -> String

/// The most characters of an `Int` of 64 bits, in base 2 and with a sign.
const max_size = 65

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
