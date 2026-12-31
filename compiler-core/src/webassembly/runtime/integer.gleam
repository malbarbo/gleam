//// The `Int` of any size of the program, with `int = "big"`: the `Integer` of
//// `builtins/base`. A value has only one form. The one that fits in 31 bits is
//// small, an `i31ref`, and the others are a `Big`.
////
//// The compiler generates a function for each operation, which computes in 64
//// bits, and calls the one of this module when an operand or the result does
//// not fit, see `integers.rs`. Here `Int` has 64 bits, and its operations
//// wrap.
////
//// The digits have 32 bits, so the product of two of them plus two others fits
//// in 64 bits without a sign. The least one comes first. The functions on
//// digits change only an array that they have just made.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/base.{
  type Integer, bitwise_and, bitwise_exclusive_or, bitwise_or,
  bitwise_shift_left, bitwise_shift_right, concat_strings, inspect,
  int_to_integer,
}
import builtins/bit_array.{
  type Bits, type Words, bit_array_read_int, bit_array_write_int, bytes_new,
}
import builtins/number.{
  int_to_base_string, number_digit_at, number_minus, number_parse_digits,
  number_parse_short, number_short_size, number_start, number_text,
  number_write_digit, number_write_opposite, string_codeunit_at,
  string_codeunit_size,
}

/// An `Integer` that does not fit in 31 bits.
pub type Big {
  /// It fits in 64 bits with a sign.
  Medium(Int)
  /// It does not. The digits are the ones of its absolute value, and the last
  /// one is not 0.
  Large(negative: Bool, digits: Digits)
}

/// An array of digits of 32 bits, read as an `Int` from 0 to 2^32 - 1. A new
/// one has only zeros.
@external(webassembly, "builtins", "Digits")
pub type Digits

/// An `Integer`, or nothing for the result of an operation that has more bits
/// than an `Int` can have.
@external(webassembly, "builtins", "CheckedInteger")
pub type CheckedInteger

/// The number of digits of the largest `Integer`, of 4194240 bits, the limit of
/// Erlang.
const max_digits = 131_070

const max_bits = 4_194_240

const digit_mask = 4_294_967_295

/// The unsigned base of the digits, 2^32.
const digit_base = 4_294_967_296

/// The decimal digits in a digit.
const chunk_length = 9

// -- Builtins -----------------------------------------------------------------

/// Whether the value fits in 31 bits.
@external(webassembly, "builtins", "integer_is_small")
fn is_small(value: Integer) -> Bool

/// The value of a small one.
@external(webassembly, "builtins", "integer_small")
fn small(value: Integer) -> Int

/// The value of one that is not small.
@external(webassembly, "builtins", "integer_big")
fn big(value: Integer) -> Big

/// Only for a value that does not fit in the smaller forms.
@external(webassembly, "builtins", "integer_from_big")
fn from_big(value: Big) -> Integer

@external(webassembly, "builtins", "integer_checked")
fn checked(value: Integer) -> CheckedInteger

@external(webassembly, "builtins", "integer_too_large")
fn too_large() -> CheckedInteger

@external(webassembly, "builtins", "digits_new")
fn digits_new(size: Int) -> Digits

@external(webassembly, "builtins", "digits_size")
fn digits_size(digits: Digits) -> Int

@external(webassembly, "builtins", "digits_get")
fn digits_get(digits: Digits, at: Int) -> Int

/// Sets the digit to the low 32 bits of `value`.
@external(webassembly, "builtins", "digits_set")
fn digits_set(digits: Digits, at: Int, value: Int) -> Nil

@external(webassembly, "builtins", "digits_copy")
fn digits_copy(to: Digits, at: Int, from: Digits, start: Int, count: Int) -> Nil

@external(webassembly, "builtins", "int_divide_unsigned")
fn divide_unsigned(a: Int, b: Int) -> Int

@external(webassembly, "builtins", "int_less_than_unsigned")
fn less_than_unsigned(a: Int, b: Int) -> Bool

/// The amount is from 0 to 63.
@external(webassembly, "builtins", "int_shift_right_unsigned")
fn shift_right_unsigned(value: Int, amount: Int) -> Int

/// The number of zeros before the first bit that is 1, of the 64 bits.
@external(webassembly, "builtins", "int_leading_zeros")
fn leading_zeros(value: Int) -> Int

/// Counts as the start of `count` functions of the program, which asks for a
/// Stop from time to time, see `interrupt.rs`. An operation counts the digits of
/// its result, in `normal`, and one with a loop of passes over the digits, which
/// can take seconds, counts them in each pass. A pass over an operand counts by
/// itself when the result can be small.
@external(webassembly, "builtins", "interrupt_count")
fn interrupt_count(count: Int) -> Nil

// -- Functions of the compiler ------------------------------------------------

/// The `Int` nearest to a value that is not small.
pub fn integer_saturated(value: Integer) -> Int {
  case big(value) {
    Medium(value) -> value
    Large(negative: True, ..) -> bitwise_shift_left(1, 63)
    Large(negative: False, ..) -> bitwise_shift_left(1, 63) - 1
  }
}

/// The low 64 bits, in two's complement, of a value that is not small.
pub fn integer_low_bits(value: Integer) -> Int {
  case big(value) {
    Medium(value) -> value
    Large(negative: True, digits:) -> 0 - low_digits(digits)
    Large(negative: False, digits:) -> low_digits(digits)
  }
}

/// `==` of two values that are not small, nor both of 64 bits.
pub fn integer_equal(a: Integer, b: Integer) -> Bool {
  case big(a), big(b) {
    Large(a_negative, a), Large(b_negative, b) ->
      a_negative == b_negative && compare_digits(a, b) == 0
    _, _ -> False
  }
}

/// A number below, equal to or above 0, as `a` is to `b`, where one of them does
/// not fit in 64 bits.
pub fn integer_compare(a: Integer, b: Integer) -> Int {
  let a_sign = large_sign(a)
  case compare(a_sign, large_sign(b)) {
    0 if a_sign < 0 -> compare_digits(digits_of(b), digits_of(a))
    0 -> compare_digits(digits_of(a), digits_of(b))
    // The number that does not fit is beyond the other one.
    order -> order
  }
}

/// The hash of a value that is not small.
pub fn integer_hash(value: Integer) -> Int {
  case big(value) {
    Medium(value) -> value
    Large(negative:, digits:) -> {
      let size = digits_size(digits)
      interrupt_count(size)
      let sign = case negative {
        True -> 1
        False -> 0
      }
      hash_digits(digits, size, sign)
    }
  }
}

pub fn integer_add(a: Integer, b: Integer) -> CheckedInteger {
  add_signed(a, b, is_negative(b))
}

pub fn integer_subtract(a: Integer, b: Integer) -> CheckedInteger {
  add_signed(a, b, !is_negative(b))
}

pub fn integer_multiply(a: Integer, b: Integer) -> CheckedInteger {
  let xs = digits_of(a)
  let ys = digits_of(b)
  let x_size = digits_size(xs)
  let y_size = digits_size(ys)
  case x_size == 0 || y_size == 0, x_size + y_size - 1 > max_digits {
    True, _ -> checked(int_to_integer(0))
    // The product has as many digits as the two, or one less.
    False, True -> too_large()
    False, False -> {
      let product = digits_new(x_size + y_size)
      // The rows are the longest ones, for the shortest loop around them.
      case x_size < y_size {
        True -> multiply_rows(product, xs, x_size, ys, y_size, 0)
        False -> multiply_rows(product, ys, y_size, xs, x_size, 0)
      }
      normal_checked(is_negative(a) != is_negative(b), product)
    }
  }
}

/// The quotient without its fraction, or 0 when `b` is 0.
pub fn integer_divide(a: Integer, b: Integer) -> Integer {
  let xs = digits_of(a)
  let ys = digits_of(b)
  let quotient = new_quotient(xs, ys)
  let _ = divide_into(quotient, xs, ys)
  normal(is_negative(a) != is_negative(b), quotient)
}

/// The rest of the division, with the sign of `a`, or 0 when `b` is 0.
pub fn integer_remainder(a: Integer, b: Integer) -> Integer {
  let xs = digits_of(a)
  let ys = digits_of(b)
  normal(is_negative(a), divide_into(new_quotient(xs, ys), xs, ys))
}

/// The bits of the infinite two's complement of the two that are 1 in both.
pub fn integer_and(a: Integer, b: Integer) -> CheckedInteger {
  // A mask of 64 bits at most, the most common one, needs only the low bits.
  let a_mask = mask(a)
  let b_mask = mask(b)
  case a_mask >= 0, b_mask >= 0 {
    True, _ -> checked(int_to_integer(bitwise_and(a_mask, low_bits(b))))
    _, True -> checked(int_to_integer(bitwise_and(low_bits(a), b_mask)))
    _, _ -> bitwise(a, b, bitwise_and)
  }
}

/// The value when it fits in 64 bits, or -1 when it does not. A negative one has
/// 1 in all the bits after its low ones.
fn mask(value: Integer) -> Int {
  case is_small(value) {
    True -> small(value)
    False ->
      case big(value) {
        Medium(value) -> value
        Large(..) -> -1
      }
  }
}

/// `integer_low_bits` of any value.
fn low_bits(value: Integer) -> Int {
  case is_small(value) {
    True -> small(value)
    False -> integer_low_bits(value)
  }
}

pub fn integer_or(a: Integer, b: Integer) -> CheckedInteger {
  bitwise(a, b, bitwise_or)
}

pub fn integer_exclusive_or(a: Integer, b: Integer) -> CheckedInteger {
  bitwise(a, b, bitwise_exclusive_or)
}

/// A negative amount shifts to the right.
pub fn integer_shift_left(value: Integer, amount: Int) -> CheckedInteger {
  case amount < 0 {
    True -> checked(shift_right(value, opposite(amount)))
    False -> shift_left(value, amount)
  }
}

/// A negative amount shifts to the left.
pub fn integer_shift_right(value: Integer, amount: Int) -> CheckedInteger {
  integer_shift_left(value, opposite(amount))
}

/// The first 62 bits of a value that does not fit in 64, with its sign, and one
/// more bit that tells if there is a 1 after them. Rounding it to a float gives
/// the same as rounding the value, over 2 to the number of the other bits.
pub fn integer_first_bits(value: Integer) -> Int {
  let digits = digits_of(value)
  let dropped = dropped_bits(digits)
  let first = low_digits(shifted_right(digits, dropped, 2))
  let first = case loses_bits(digits, dropped) {
    True -> bitwise_or(first, 1)
    False -> first
  }
  case is_negative(value) {
    True -> 0 - first
    False -> first
  }
}

/// The `f64`, by its bits, that `integer_first_bits` is multiplied by: 2 to the
/// number of the other bits, or an infinity.
pub fn integer_scale(value: Integer) -> Int {
  let dropped = dropped_bits(digits_of(value))
  let exponent = case dropped > 1024 {
    True -> 1024
    False -> dropped
  }
  bitwise_shift_left(exponent + 1023, 52)
}

/// The value of an `f64` without a fraction, by its bits, which does not fit in
/// 64 bits.
pub fn integer_from_float(bits: Int) -> CheckedInteger {
  case is_infinite(bits) {
    True -> too_large()
    False -> checked(from_finite(bits))
  }
}

/// `integer_from_float` of a number of the JavaScript host.
pub fn integer_from_host(bits: Int) -> Integer {
  case is_infinite(bits) {
    True -> panic as "the host gave an infinity as an Int"
    False -> from_finite(bits)
  }
}

/// `bit_array_write_int` of a value of any size.
pub fn integer_write(
  bytes: Words,
  at: Int,
  value: Integer,
  size: Int,
  little: Bool,
) -> Int {
  case is_small(value) {
    True -> bit_array_write_int(bytes, at, small(value), size, little)
    False ->
      case big(value) {
        Medium(value) -> bit_array_write_int(bytes, at, value, size, little)
        Large(negative:, digits:) -> {
          interrupt_count(digits_size(digits))
          // The last digit has only copies of the sign.
          let digits = resized(digits, digits_size(digits) + 1)
          write_digits(bytes, at, signed(negative, digits), size, little)
        }
      }
  }
}

/// `bit_array_read_int` of an integer of any size.
pub fn integer_read(
  bits: Bits,
  at: Int,
  size: Int,
  little: Bool,
  is_signed: Bool,
) -> CheckedInteger {
  case size <= 64 {
    True -> {
      let value = bit_array_read_int(bits, at, size, little, is_signed)
      case is_signed || value >= 0 {
        True -> checked(int_to_integer(value))
        False -> checked(normal(False, digits_of_magnitude(value)))
      }
    }
    False -> {
      let whole = size / 32
      let rest = size % 32
      let digits = digits_new(whole + 1)
      let #(rest_at, whole_at) = places(at, size, little)
      read_digits(digits, bits, whole_at, whole, little, 0)
      digits_set(
        digits,
        whole,
        bit_array_read_int(bits, rest_at, rest, little, False),
      )
      let last = digits_get(digits, { size - 1 } / 32)
      let sign = bitwise_and(shift_right_unsigned(last, { size - 1 } % 32), 1)
      let negative = is_signed && sign == 1
      case negative {
        True -> {
          let copies = bitwise_shift_left(digit_mask, rest)
          let last = bitwise_or(digits_get(digits, whole), copies)
          digits_set(digits, whole, last)
        }
        False -> Nil
      }
      normal_checked(negative, signed(negative, digits))
    }
  }
}

/// The text in a base from 2 to 36.
pub fn integer_to_base_string(value: Integer, base: Int) -> String {
  case is_small(value) {
    True -> int_to_base_string(small(value), base)
    False ->
      case big(value) {
        Medium(value) -> int_to_base_string(value, base)
        Large(negative:, digits:) -> large_text(negative, digits, base)
      }
  }
}

/// The number of the digits after an optional `+` or `-`, in a base from 2 to
/// 36. An error when it has more bits than an `Int` can have.
pub fn integer_parse(string: String, base: Int) -> Result(Integer, Nil) {
  let end = string_codeunit_size(string)
  let first = string_codeunit_at(string, 0)
  let start = number_start(first, end)
  let is_negative = first == number_minus
  let count = end - start
  case count <= number_short_size || count * digit_bits(base) <= 63 {
    True -> number_parse_short(string, start, end, base, is_negative)
    False -> {
      let start = skip_zeros(string, start, end)
      parse_large(string, start, end, base, is_negative)
    }
  }
}

/// The text in the base 10 of a value that is not small.
pub fn integer_to_string(value: Integer) -> String {
  case big(value) {
    Medium(value) -> inspect(value)
    Large(negative:, digits:) -> {
      let size = digits_size(digits)
      let rest = digits_new(size)
      digits_copy(rest, 0, digits, 0, size)
      let text = chunks(rest, size, [])
      case negative {
        True -> concat_strings(["-", ..text])
        False -> concat_strings(text)
      }
    }
  }
}

// -- The forms ----------------------------------------------------------------

fn is_negative(value: Integer) -> Bool {
  case is_small(value) {
    True -> small(value) < 0
    False ->
      case big(value) {
        Medium(value) -> value < 0
        Large(negative:, ..) -> negative
      }
  }
}

/// -1 or 1, the sign of a value that does not fit in 64 bits, or 0 for the
/// others.
fn large_sign(value: Integer) -> Int {
  case is_small(value) {
    True -> 0
    False ->
      case big(value) {
        Medium(_) -> 0
        Large(negative: True, ..) -> -1
        Large(negative: False, ..) -> 1
      }
  }
}

/// The absolute value, without a sign.
fn magnitude(value: Int) -> Int {
  case value < 0 {
    True -> 0 - value
    False -> value
  }
}

/// The digits of the absolute value. 0 has none.
fn digits_of(value: Integer) -> Digits {
  case is_small(value) {
    True -> digits_of_magnitude(magnitude(small(value)))
    False ->
      case big(value) {
        Medium(value) -> digits_of_magnitude(magnitude(value))
        Large(digits:, ..) -> digits
      }
  }
}

fn digits_of_magnitude(value: Int) -> Digits {
  let high = shift_right_unsigned(value, 32)
  case value, high {
    0, _ -> digits_new(0)
    _, 0 -> {
      let digits = digits_new(1)
      digits_set(digits, 0, value)
      digits
    }
    _, _ -> {
      let digits = digits_new(2)
      digits_set(digits, 0, value)
      digits_set(digits, 1, high)
      digits
    }
  }
}

/// The number of the first two digits, without a sign.
fn low_digits(digits: Digits) -> Int {
  case digits_size(digits) {
    0 -> 0
    1 -> digits_get(digits, 0)
    _ -> digits_get(digits, 0) + bitwise_shift_left(digits_get(digits, 1), 32)
  }
}

/// The only form of the number of `digits`, which may end with zeros and is not
/// too large.
fn normal(negative: Bool, digits: Digits) -> Integer {
  interrupt_count(digits_size(digits))
  let size = used(digits, digits_size(digits))
  case size <= 2 {
    True -> {
      let magnitude = low_digits(digits)
      let value = case negative {
        True -> 0 - magnitude
        False -> magnitude
      }
      // An absolute value of 64 bits fits only when it is the one of the
      // smallest `Int`.
      case magnitude >= 0 || { negative && is_min(value) } {
        True -> int_to_integer(value)
        False -> from_big(Large(negative, resized(digits, size)))
      }
    }
    False -> from_big(Large(negative, resized(digits, size)))
  }
}

fn is_min(value: Int) -> Bool {
  value == bitwise_shift_left(1, 63)
}

/// `normal`, when the number is not too large.
fn normal_checked(negative: Bool, digits: Digits) -> CheckedInteger {
  case used(digits, digits_size(digits)) > max_digits {
    True -> too_large()
    False -> checked(normal(negative, digits))
  }
}

/// The number of the first `size` digits without the last ones that are 0.
fn used(digits: Digits, size: Int) -> Int {
  case size > 0 && digits_get(digits, size - 1) == 0 {
    True -> used(digits, size - 1)
    False -> size
  }
}

/// `digits` itself when it has `size` digits, or a copy with the first ones, and
/// zeros after the last one.
fn resized(digits: Digits, size: Int) -> Digits {
  let old_size = digits_size(digits)
  case old_size == size {
    True -> digits
    False -> {
      let new = digits_new(size)
      let count = case old_size < size {
        True -> old_size
        False -> size
      }
      digits_copy(new, 0, digits, 0, count)
      new
    }
  }
}

// -- The operations -----------------------------------------------------------

fn compare(a: Int, b: Int) -> Int {
  case a == b, a < b {
    True, _ -> 0
    _, True -> -1
    _, False -> 1
  }
}

/// `integer_compare` of the numbers of two arrays without zeros at the end.
fn compare_digits(xs: Digits, ys: Digits) -> Int {
  let size = digits_size(xs)
  case compare(size, digits_size(ys)) {
    0 -> {
      interrupt_count(size)
      compare_digits_from(xs, ys, size - 1)
    }
    order -> order
  }
}

/// Compares the digits from `at` to the first one.
fn compare_digits_from(xs: Digits, ys: Digits, at: Int) -> Int {
  case at < 0 {
    True -> 0
    False ->
      case compare(digits_get(xs, at), digits_get(ys, at)) {
        0 -> compare_digits_from(xs, ys, at - 1)
        order -> order
      }
  }
}

fn hash_digits(digits: Digits, at: Int, hash: Int) -> Int {
  case at {
    0 -> hash
    _ -> {
      let hash = bitwise_exclusive_or(hash, digits_get(digits, at - 1))
      // The prime of the FNV-1a of 64 bits.
      hash_digits(digits, at - 1, hash * 1_099_511_628_211)
    }
  }
}

/// `a` plus the number with the digits of `b` and the sign `b_negative`.
fn add_signed(a: Integer, b: Integer, b_negative: Bool) -> CheckedInteger {
  let a_negative = is_negative(a)
  let xs = digits_of(a)
  let ys = digits_of(b)
  case a_negative == b_negative {
    True -> normal_checked(a_negative, sum_digits(xs, ys))
    False ->
      case compare_digits(xs, ys) < 0 {
        True -> checked(normal(b_negative, subtract_digits(ys, xs)))
        False -> checked(normal(a_negative, subtract_digits(xs, ys)))
      }
  }
}

fn sum_digits(xs: Digits, ys: Digits) -> Digits {
  let x_size = digits_size(xs)
  let y_size = digits_size(ys)
  case x_size < y_size {
    True -> sum_digits(ys, xs)
    False -> {
      let sum = digits_new(x_size)
      case add_from(sum, xs, x_size, ys, y_size, 0, 0) {
        0 -> sum
        carry -> {
          let sum = resized(sum, x_size + 1)
          digits_set(sum, x_size, carry)
          sum
        }
      }
    }
  }
}

/// Sets the digits of `sum` from `at` on to the ones of the sum of `carry` and
/// the numbers, where `xs` has no fewer digits. Returns the last carry.
fn add_from(
  sum: Digits,
  xs: Digits,
  x_size: Int,
  ys: Digits,
  y_size: Int,
  at: Int,
  carry: Int,
) -> Int {
  case at < y_size {
    True -> {
      let value = digits_get(xs, at) + digits_get(ys, at) + carry
      digits_set(sum, at, value)
      add_from(
        sum,
        xs,
        x_size,
        ys,
        y_size,
        at + 1,
        shift_right_unsigned(value, 32),
      )
    }
    False -> carry_from(sum, xs, x_size, at, carry)
  }
}

/// Sets the digits of `result` from `at` on to the ones of `xs` plus `carry`,
/// which is -1, 0 or 1. Returns the last carry.
fn carry_from(
  result: Digits,
  xs: Digits,
  size: Int,
  at: Int,
  carry: Int,
) -> Int {
  case at < size && carry != 0 {
    True -> {
      let value = digits_get(xs, at) + carry
      digits_set(result, at, value)
      carry_from(result, xs, size, at + 1, bitwise_shift_right(value, 32))
    }
    False -> {
      digits_copy(result, at, xs, at, size - at)
      carry
    }
  }
}

/// The digits of the difference, where the number of `ys` is not above the one
/// of `xs`. They may end with zeros.
fn subtract_digits(xs: Digits, ys: Digits) -> Digits {
  let size = digits_size(xs)
  let difference = digits_new(size)
  let _ = subtract_from(difference, xs, size, ys, digits_size(ys), 0, 0)
  difference
}

fn subtract_from(
  difference: Digits,
  xs: Digits,
  x_size: Int,
  ys: Digits,
  y_size: Int,
  at: Int,
  carry: Int,
) -> Int {
  case at < y_size {
    True -> {
      let value = digits_get(xs, at) - digits_get(ys, at) + carry
      digits_set(difference, at, value)
      let carry = bitwise_shift_right(value, 32)
      subtract_from(difference, xs, x_size, ys, y_size, at + 1, carry)
    }
    False -> carry_from(difference, xs, x_size, at, carry)
  }
}

/// Adds to `product` the one of the digits of `xs` from `at` on and `ys`.
fn multiply_rows(
  product: Digits,
  xs: Digits,
  x_size: Int,
  ys: Digits,
  y_size: Int,
  at: Int,
) -> Nil {
  case at < x_size {
    True -> {
      interrupt_count(y_size)
      let carry = add_row(product, at, ys, 0, y_size, digits_get(xs, at), 0)
      digits_set(product, at + y_size, carry)
      multiply_rows(product, xs, x_size, ys, y_size, at + 1)
    }
    False -> Nil
  }
}

/// Adds the digits of `ys` from `y` to `end` times `factor`, and `carry`, to the
/// ones of `digits` from `at` on. Returns the last carry, which is a digit.
/// `factor` and `carry` are digits.
fn add_row(
  digits: Digits,
  at: Int,
  ys: Digits,
  y: Int,
  end: Int,
  factor: Int,
  carry: Int,
) -> Int {
  case y < end {
    True -> {
      let value = digits_get(ys, y) * factor + digits_get(digits, at) + carry
      digits_set(digits, at, value)
      let carry = shift_right_unsigned(value, 32)
      add_row(digits, at + 1, ys, y + 1, end, factor, carry)
    }
    False -> carry
  }
}

/// An array for the digits of the quotient of `xs` by `ys`.
fn new_quotient(xs: Digits, ys: Digits) -> Digits {
  let size = digits_size(xs) - digits_size(ys) + 1
  case size > 0 {
    True -> digits_new(size)
    False -> digits_new(0)
  }
}

/// Puts the quotient of `xs` by `ys` into `quotient`, of `new_quotient`, and
/// returns the digits of the rest, which may end with zeros. When `ys` is 0,
/// which has no digits, the two are 0.
fn divide_into(quotient: Digits, xs: Digits, ys: Digits) -> Digits {
  let x_size = digits_size(xs)
  let y_size = digits_size(ys)
  case y_size {
    0 -> digits_new(0)
    1 -> {
      interrupt_count(x_size)
      let rest = digits_new(1)
      let last = divide_by_digit(quotient, xs, digits_get(ys, 0), x_size - 1, 0)
      digits_set(rest, 0, last)
      rest
    }
    _ if x_size < y_size -> xs
    _ -> {
      // Algorithm D of Knuth, in section 4.3.1 of volume 2 of The Art of
      // Computer Programming. The last digit of the divisor has to have its
      // high bit, so that a guess of a digit is 2 above it at most.
      let bits = leading_zeros(digits_get(ys, y_size - 1)) - 32
      let xs = shifted_left(xs, bits, x_size + 1)
      let ys = shifted_left(ys, bits, y_size + 1)
      divide_from(quotient, xs, ys, y_size, x_size - y_size)
      shifted_right(xs, bits, y_size)
    }
  }
}

/// Puts the quotient of the number of the digits of `xs` up to `at`, with the
/// digit `rest` after them, by `divisor` into `quotient`, and returns the rest.
fn divide_by_digit(
  quotient: Digits,
  xs: Digits,
  divisor: Int,
  at: Int,
  rest: Int,
) -> Int {
  case at < 0 {
    True -> rest
    False -> {
      let value = bitwise_shift_left(rest, 32) + digits_get(xs, at)
      let digit = divide_unsigned(value, divisor)
      digits_set(quotient, at, digit)
      let rest = value - digit * divisor
      divide_by_digit(quotient, xs, divisor, at - 1, rest)
    }
  }
}

/// The first `size` digits of the number times 2 to the `amount`, which has one
/// digit more at most.
fn shifted_left(digits: Digits, amount: Int, size: Int) -> Digits {
  let words = amount / 32
  let end = digits_size(digits)
  let factor = bitwise_shift_left(1, amount % 32)
  let result = digits_new(size)
  let carry = add_row(result, words, digits, 0, end, factor, 0)
  case words + end < size {
    True -> digits_set(result, words + end, carry)
    False -> Nil
  }
  result
}

/// The first `size` digits of the number over 2 to the `amount`.
fn shifted_right(digits: Digits, amount: Int, size: Int) -> Digits {
  let result = digits_new(size)
  shift_right_from(result, digits, amount / 32, amount % 32, 0)
  result
}

/// Sets the digits of `result` from `at` on to the ones of `xs` after `words` of
/// them, over 2 to the `bits`, from 0 to 31.
fn shift_right_from(
  result: Digits,
  xs: Digits,
  words: Int,
  bits: Int,
  at: Int,
) -> Nil {
  case at < digits_size(result) {
    True -> {
      let next = at + words + 1
      let high = case next < digits_size(xs) {
        True -> bitwise_shift_left(digits_get(xs, next), 32)
        False -> 0
      }
      let value = high + digits_get(xs, next - 1)
      digits_set(result, at, shift_right_unsigned(value, bits))
      shift_right_from(result, xs, words, bits, at + 1)
    }
    False -> Nil
  }
}

/// Puts the digits of the quotient of `xs` by `ys` from `at` to the first one
/// into `quotient`, and leaves the rest in `xs`. `size` is the number of digits
/// of the divisor, which has a digit 0 after them.
fn divide_from(
  quotient: Digits,
  xs: Digits,
  ys: Digits,
  size: Int,
  at: Int,
) -> Nil {
  case at < 0 {
    True -> Nil
    False -> {
      interrupt_count(size)
      let top = digits_get(xs, at + size)
      let value = bitwise_shift_left(top, 32) + digits_get(xs, at + size - 1)
      let first = digits_get(ys, size - 1)
      let guess = divide_unsigned(value, first)
      let guess =
        corrected_guess(
          guess,
          value - guess * first,
          digits_get(xs, at + size - 2),
          first,
          digits_get(ys, size - 2),
        )
      let borrow = subtract_row(xs, at, ys, 0, size, guess, 0)
      digits_set(xs, at + size, top - borrow)
      case top < borrow {
        // The guess was 1 above the digit, so the divisor is added back.
        True -> {
          digits_set(quotient, at, guess - 1)
          // The carry cancels the borrow, and what leaves the digit is dropped.
          let carry = add_row(xs, at, ys, 0, size, 1, 0)
          digits_set(xs, at + size, digits_get(xs, at + size) + carry)
        }
        False -> digits_set(quotient, at, guess)
      }
      divide_from(quotient, xs, ys, size, at - 1)
    }
  }
}

/// `guess` for the digit of the quotient, by the first digit of the divisor,
/// lowered by its second one. `rest` is the one of that division, and `third`
/// the next digit of the dividend.
fn corrected_guess(
  guess: Int,
  rest: Int,
  third: Int,
  first: Int,
  second: Int,
) -> Int {
  // `rest` and `guess` below 2^32 keep the products in 64 bits.
  case
    less_than_unsigned(rest, digit_base)
    && {
      less_than_unsigned(digit_mask, guess)
      || less_than_unsigned(
        bitwise_shift_left(rest, 32) + third,
        guess * second,
      )
    }
  {
    True -> corrected_guess(guess - 1, rest + first, third, first, second)
    False -> guess
  }
}

/// Subtracts the digits of `ys` from `y` to `end` times `factor`, and `borrow`,
/// from the ones of `xs` from `at` on. Returns what is left to subtract from
/// the next digit.
fn subtract_row(
  xs: Digits,
  at: Int,
  ys: Digits,
  y: Int,
  end: Int,
  factor: Int,
  borrow: Int,
) -> Int {
  case y < end {
    True -> {
      let product = digits_get(ys, y) * factor + borrow
      let value = digits_get(xs, at) - bitwise_and(product, digit_mask)
      digits_set(xs, at, value)
      // The value is negative when it needs 1 of the next digit.
      let borrow =
        shift_right_unsigned(product, 32) + shift_right_unsigned(value, 63)
      subtract_row(xs, at + 1, ys, y + 1, end, factor, borrow)
    }
    False -> borrow
  }
}

// -- The bits -----------------------------------------------------------------

/// The number of bits of a number that is not 0.
fn bit_size(digits: Digits) -> Int {
  let size = digits_size(digits)
  size * 32 + 32 - leading_zeros(digits_get(digits, size - 1))
}

/// The bits after the first 62 ones.
fn dropped_bits(digits: Digits) -> Int {
  bit_size(digits) - 62
}

fn is_infinite(bits: Int) -> Bool {
  exponent_of(bits) == 2047
}

fn exponent_of(bits: Int) -> Int {
  bitwise_and(bitwise_shift_right(bits, 52), 2047)
}

/// See `integer_from_float`.
fn from_finite(bits: Int) -> Integer {
  let implicit = bitwise_shift_left(1, 52)
  let mantissa = bitwise_or(bitwise_and(bits, implicit - 1), implicit)
  let digits = digits_of_magnitude(mantissa)
  normal(bits < 0, shifted_left_exact(digits, exponent_of(bits) - 1075))
}

/// The absolute value of a negative `Int`, or the nearest `Int` to it.
fn opposite(value: Int) -> Int {
  case is_min(value) {
    True -> -1 - value
    False -> 0 - value
  }
}

/// `value` times 2 to the `amount`, which is not negative.
fn shift_left(value: Integer, amount: Int) -> CheckedInteger {
  let digits = digits_of(value)
  case digits_size(digits) {
    0 -> checked(value)
    _ ->
      case amount > max_bits - bit_size(digits) {
        True -> too_large()
        False ->
          checked(normal(is_negative(value), shifted_left_exact(digits, amount)))
      }
  }
}

/// The digits of the number, which is not 0, times 2 to the `amount`.
fn shifted_left_exact(digits: Digits, amount: Int) -> Digits {
  shifted_left(digits, amount, { bit_size(digits) + amount + 31 } / 32)
}

/// The floor of `value` over 2 to the `amount`, which is not negative.
fn shift_right(value: Integer, amount: Int) -> Integer {
  let digits = digits_of(value)
  let size = case digits_size(digits) * 32 > amount {
    True -> { bit_size(digits) - amount + 31 } / 32
    False -> 0
  }
  let result = shifted_right(digits, amount, size)
  case is_negative(value), loses_bits(digits, amount) {
    True, True ->
      case carry_from(result, result, size, 0, 1) {
        0 -> normal(True, result)
        carry -> {
          let result = resized(result, size + 1)
          digits_set(result, size, carry)
          normal(True, result)
        }
      }
    negative, _ -> normal(negative, result)
  }
}

/// Whether one of the first `amount` bits is 1.
fn loses_bits(digits: Digits, amount: Int) -> Bool {
  let words = amount / 32
  case words < digits_size(digits) {
    True -> {
      interrupt_count(words)
      let mask = bitwise_shift_left(1, amount % 32) - 1
      bitwise_and(digits_get(digits, words), mask) != 0
      || used(digits, words) > 0
    }
    False -> digits_size(digits) > 0
  }
}

/// `operation` of the bits of the two's complements.
fn bitwise(
  a: Integer,
  b: Integer,
  operation: fn(Int, Int) -> Int,
) -> CheckedInteger {
  let xs = digits_of(a)
  let ys = digits_of(b)
  // One digit more has only copies of the sign.
  let size = case digits_size(xs) < digits_size(ys) {
    True -> digits_size(ys) + 1
    False -> digits_size(xs) + 1
  }
  let xs = signed(is_negative(a), resized(xs, size))
  let ys = signed(is_negative(b), resized(ys, size))
  combine(xs, ys, operation, size - 1)
  let negative = digits_get(xs, size - 1) != 0
  normal_checked(negative, signed(negative, xs))
}

/// `digits`, which it changes when the number is negative: from the absolute
/// value to the two's complement, or back.
fn signed(negative: Bool, digits: Digits) -> Digits {
  case negative {
    True -> negate(digits, digits_size(digits), 0, 1)
    False -> Nil
  }
  digits
}

/// Changes the digits from `at` on to their complement, plus `carry`.
fn negate(digits: Digits, size: Int, at: Int, carry: Int) -> Nil {
  case at < size {
    True -> {
      let digit = bitwise_exclusive_or(digits_get(digits, at), digit_mask)
      let value = digit + carry
      digits_set(digits, at, value)
      negate(digits, size, at + 1, shift_right_unsigned(value, 32))
    }
    False -> Nil
  }
}

/// Sets the digits of `xs` from `at` to the first one to `operation` of them and
/// of the ones of `ys`.
fn combine(
  xs: Digits,
  ys: Digits,
  operation: fn(Int, Int) -> Int,
  at: Int,
) -> Nil {
  case at < 0 {
    True -> Nil
    False -> {
      digits_set(xs, at, operation(digits_get(xs, at), digits_get(ys, at)))
      combine(xs, ys, operation, at - 1)
    }
  }
}

// -- The bit arrays ------------------------------------------------------------

/// Where the bits of an integer of `size` bits at `at` that do not fill a digit
/// are, its most significant ones, and where its whole digits are. A little
/// endian integer ends with the first ones.
fn places(at: Int, size: Int, little: Bool) -> #(Int, Int) {
  case little {
    True -> #(at + size - size % 32, at)
    False -> #(at, at + size % 32)
  }
}

/// Writes the `size` low bits of the two's complement `digits`, whose last digit
/// has only copies of the sign.
fn write_digits(
  bytes: Words,
  at: Int,
  digits: Digits,
  size: Int,
  little: Bool,
) -> Int {
  let whole = size / 32
  // The bits of a bit array are written in order.
  case little {
    True -> {
      let at = write_whole_digits(bytes, at, digits, whole, little, 0)
      write_digit(bytes, at, digits, whole, size % 32, little)
    }
    False -> {
      let at = write_digit(bytes, at, digits, whole, size % 32, little)
      write_whole_digits(bytes, at, digits, whole, little, 0)
    }
  }
}

/// Writes the first `count` digits but the `done` ones already written, from the
/// least one or from the last one.
fn write_whole_digits(
  bytes: Words,
  at: Int,
  digits: Digits,
  count: Int,
  little: Bool,
  done: Int,
) -> Int {
  case done == count {
    True -> at
    False -> {
      let index = digit_index(count, little, done)
      let at = write_digit(bytes, at, digits, index, 32, little)
      write_whole_digits(bytes, at, digits, count, little, done + 1)
    }
  }
}

/// Writes the `size` low bits of the digit at `index`.
fn write_digit(
  bytes: Words,
  at: Int,
  digits: Digits,
  index: Int,
  size: Int,
  little: Bool,
) -> Int {
  let last = digits_size(digits) - 1
  let index = case index < last {
    True -> index
    False -> last
  }
  case size {
    0 -> at
    _ -> bit_array_write_int(bytes, at, digits_get(digits, index), size, little)
  }
}

/// Reads `count` digits from the position `at`, where the `done` ones are
/// already read.
fn read_digits(
  digits: Digits,
  bits: Bits,
  at: Int,
  count: Int,
  little: Bool,
  done: Int,
) -> Nil {
  case done == count {
    True -> Nil
    False -> {
      let value = bit_array_read_int(bits, at + done * 32, 32, little, False)
      digits_set(digits, digit_index(count, little, done), value)
      read_digits(digits, bits, at, count, little, done + 1)
    }
  }
}

/// The index of the digit after `done` ones, of `count`, in a bit array.
fn digit_index(count: Int, little: Bool, done: Int) -> Int {
  case little {
    True -> done
    False -> count - 1 - done
  }
}

// -- The text -----------------------------------------------------------------

/// The text of the first `size` digits of `rest`, which it changes, in chunks of
/// `chunk_length` before `text`. Each pass over the digits gives two chunks.
fn chunks(rest: Digits, size: Int, text: List(String)) -> List(String) {
  interrupt_count(size)
  let rests = divide_by_chunk_twice(rest, size - 1, 0, 0)
  let low = inspect(shift_right_unsigned(rests, 32))
  let high = bitwise_and(rests, digit_mask)
  case used(rest, size), high {
    0, 0 -> [low, ..text]
    0, _ -> [inspect(high), padded(low), ..text]
    size, _ -> chunks(rest, size, [padded(inspect(high)), padded(low), ..text])
  }
}

/// Divides the digits up to `at`, with the digit `first` after them, by 10^9,
/// and the quotient, with `second` after it, by 10^9 again. Returns the first
/// rest times 2^32, plus the second one.
fn divide_by_chunk_twice(
  digits: Digits,
  at: Int,
  first: Int,
  second: Int,
) -> Int {
  case at < 0 {
    True -> bitwise_shift_left(first, 32) + second
    False -> {
      // The engines make a product of a division by a literal, and not of one
      // by a constant of the module, which takes twice the time.
      let value = bitwise_shift_left(first, 32) + digits_get(digits, at)
      let quotient = divide_unsigned(value, 1_000_000_000)
      let first = value - quotient * 1_000_000_000
      let value = bitwise_shift_left(second, 32) + quotient
      let quotient = divide_unsigned(value, 1_000_000_000)
      let second = value - quotient * 1_000_000_000
      digits_set(digits, at, quotient)
      divide_by_chunk_twice(digits, at - 1, first, second)
    }
  }
}

/// `text` with zeros before it, up to `chunk_length`.
fn padded(text: String) -> String {
  case base.string_byte_size(text) < chunk_length {
    True -> padded("0" <> text)
    False -> text
  }
}

/// The digits of a base that go in one of 32 bits: `length` of them, and
/// `power` is the base to the `length`, the largest one up to 2^32.
type Group {
  Group(base: Int, length: Int, power: Int)
}

fn new_group(base: Int) -> Group {
  largest_group(base, 1, base)
}

fn largest_group(base: Int, length: Int, power: Int) -> Group {
  case power * base <= digit_base {
    True -> largest_group(base, length + 1, power * base)
    False -> Group(base:, length:, power:)
  }
}

/// The logarithm of `number`, which is positive, in base 2, without its
/// fraction.
fn logarithm(number: Int) -> Int {
  63 - leading_zeros(number)
}

/// The bits that hold any digit of a base.
fn digit_bits(base: Int) -> Int {
  logarithm(base - 1) + 1
}

/// The text of the number of `digits`, which is not 0, in a base from 2 to 36.
fn large_text(negative: Bool, digits: Digits, base: Int) -> String {
  let size = digits_size(digits)
  interrupt_count(size)
  let bits = logarithm(base)
  // One more for the rest of the division, and one for the sign.
  let end = size * 32 / bits + 2
  let bytes = bytes_new(end)
  let start = case bitwise_shift_left(1, bits) == base {
    True -> write_bits(bytes, end, digits, bits, 0, 0, 0)
    False -> {
      let rest = digits_new(size)
      digits_copy(rest, 0, digits, 0, size)
      write_groups(bytes, end, rest, size, new_group(base))
    }
  }
  number_text(bytes, start, end, negative)
}

/// Writes the characters of the number of the first `size` digits of `rest`,
/// which it changes, before `end`. Returns where they start. Each pass over the
/// digits gives two groups.
fn write_groups(
  bytes: Words,
  end: Int,
  rest: Digits,
  size: Int,
  group: Group,
) -> Int {
  interrupt_count(size)
  let rests = divide_twice(rest, group.power, size - 1, 0, 0)
  let low = shift_right_unsigned(rests, 32)
  let high = bitwise_and(rests, digit_mask)
  case used(rest, size), high {
    0, 0 -> number_write_opposite(bytes, end, 0 - low, group.base)
    0, _ -> {
      let end = write_group(bytes, end, low, group.base, group.length)
      number_write_opposite(bytes, end, 0 - high, group.base)
    }
    size, _ -> {
      let end = write_group(bytes, end, low, group.base, group.length)
      let end = write_group(bytes, end, high, group.base, group.length)
      write_groups(bytes, end, rest, size, group)
    }
  }
}

/// `divide_by_chunk_twice`, by `power`, up to 2^32. The rests may have the high
/// bit of a digit, so nothing here has a sign.
fn divide_twice(
  digits: Digits,
  power: Int,
  at: Int,
  first: Int,
  second: Int,
) -> Int {
  case at < 0 {
    True -> bitwise_shift_left(first, 32) + second
    False -> {
      let value = bitwise_shift_left(first, 32) + digits_get(digits, at)
      let quotient = divide_unsigned(value, power)
      let first = value - quotient * power
      let value = bitwise_shift_left(second, 32) + quotient
      let quotient = divide_unsigned(value, power)
      let second = value - quotient * power
      digits_set(digits, at, quotient)
      divide_twice(digits, power, at - 1, first, second)
    }
  }
}

/// Writes `length` characters of `value`, with zeros before it, and returns
/// where they start.
fn write_group(
  bytes: Words,
  end: Int,
  value: Int,
  base: Int,
  length: Int,
) -> Int {
  case length {
    0 -> end
    _ -> {
      let rest = value / base
      number_write_digit(bytes, end - 1, value - rest * base)
      write_group(bytes, end - 1, rest, base, length - 1)
    }
  }
}

/// `write_groups` for the base 2 to the `bits`. `value` has the `count` bits
/// before the digit at `at` that are not written.
fn write_bits(
  bytes: Words,
  end: Int,
  digits: Digits,
  bits: Int,
  at: Int,
  value: Int,
  count: Int,
) -> Int {
  let is_last = at == digits_size(digits)
  case count < bits && !is_last {
    True -> {
      let value = value + bitwise_shift_left(digits_get(digits, at), count)
      write_bits(bytes, end, digits, bits, at + 1, value, count + 32)
    }
    False -> {
      let rest = shift_right_unsigned(value, bits)
      number_write_digit(bytes, end - 1, value - bitwise_shift_left(rest, bits))
      case is_last && rest == 0 {
        True -> end - 1
        False ->
          write_bits(bytes, end - 1, digits, bits, at, rest, count - bits)
      }
    }
  }
}

// -- The parse ----------------------------------------------------------------

fn skip_zeros(string: String, at: Int, end: Int) -> Int {
  case at < end && number_digit_at(string, at) == 0 {
    True -> skip_zeros(string, at + 1, end)
    False -> at
  }
}

/// The number of the digits from `start`, where there is no 0, to `end`.
fn parse_large(
  string: String,
  start: Int,
  end: Int,
  base: Int,
  is_negative: Bool,
) -> Result(Integer, Nil) {
  let count = end - start
  let bits = logarithm(base)
  // Without the time that so many digits take. In a base that is a power of 2
  // the others all fit, as `max_bits` is a multiple of its bits.
  case { count - 1 } * bits >= max_bits {
    True -> Error(Nil)
    False -> {
      // One more, as `parse_bits` writes the last one even when no bit is left.
      let digits = digits_new(count * digit_bits(base) / 32 + 1)
      let is_valid = case bitwise_shift_left(1, bits) == base {
        True -> parse_bits(digits, 0, string, start, end, base, bits, 0, 0)
        False -> {
          let group = new_group(base)
          // The first groups are the ones that may have fewer digits.
          let next = start + { count - 1 } % { 2 * group.length } + 1
          parse_groups(digits, 0, string, start, next, end, group)
        }
      }
      case is_valid {
        True -> Ok(normal(is_negative, digits))
        False -> Error(Nil)
      }
    }
  }
}

/// Puts the digits of `string` from `at` on after the number of the first `size`
/// of `digits`, and returns whether all of them are digits and the number is not
/// too large. The ones up to `next` are two groups, or fewer digits.
fn parse_groups(
  digits: Digits,
  size: Int,
  string: String,
  at: Int,
  next: Int,
  end: Int,
  group: Group,
) -> Bool {
  case at < end {
    False -> True
    True -> {
      let middle = case next - at > group.length {
        True -> next - group.length
        False -> at
      }
      let high = number_parse_digits(string, at, middle, group.base, 0)
      let low = number_parse_digits(string, middle, next, group.base, 0)
      case high >= 0 && low >= 0 {
        True -> {
          interrupt_count(size)
          let size = multiply_twice(digits, 0, size, group.power, high, low)
          case size > max_digits {
            True -> False
            False -> {
              let end_of_next = next + 2 * group.length
              parse_groups(digits, size, string, next, end_of_next, end, group)
            }
          }
        }
        False -> False
      }
    }
  }
}

/// Multiplies the number of the digits from `at` to `size` by `factor`, up to
/// 2^32, and adds `first`, a digit, and then multiplies the result by `factor`
/// again and adds `second`. Returns the new size.
fn multiply_twice(
  digits: Digits,
  at: Int,
  size: Int,
  factor: Int,
  first: Int,
  second: Int,
) -> Int {
  let is_inside = at < size
  case is_inside || first != 0 || second != 0 {
    True -> {
      let digit = case is_inside {
        True -> digits_get(digits, at)
        False -> 0
      }
      let once = digit * factor + first
      let twice = bitwise_and(once, digit_mask) * factor + second
      digits_set(digits, at, twice)
      let first = shift_right_unsigned(once, 32)
      let second = shift_right_unsigned(twice, 32)
      multiply_twice(digits, at + 1, size, factor, first, second)
    }
    False -> at
  }
}

/// Puts the number of the digits of `string` from `start` to `end`, of `bits`
/// bits each in `base`, into `digits` from `at` on. Returns whether all of them are digits.
/// `value` has the `count` bits after `end` that are not in `digits`.
fn parse_bits(
  digits: Digits,
  at: Int,
  string: String,
  start: Int,
  end: Int,
  base: Int,
  bits: Int,
  value: Int,
  count: Int,
) -> Bool {
  case count >= 32 {
    True -> {
      digits_set(digits, at, value)
      let rest = shift_right_unsigned(value, 32)
      parse_bits(
        digits,
        at + 1,
        string,
        start,
        end,
        base,
        bits,
        rest,
        count - 32,
      )
    }
    False if start < end -> {
      let digit = number_digit_at(string, end - 1)
      case digit < base {
        True -> {
          let value = value + bitwise_shift_left(digit, count)
          let count = count + bits
          parse_bits(
            digits,
            at,
            string,
            start,
            end - 1,
            base,
            bits,
            value,
            count,
          )
        }
        False -> False
      }
    }
    False -> {
      digits_set(digits, at, value)
      True
    }
  }
}
