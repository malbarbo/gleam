//// The `Int` of any size of the program, with `int = "big"`: the `Integer` of
//// `builtins/base`. A value has only one form. The one that fits in 31 bits is
//// small, an `i31ref`, and the others are a `Big`.
////
//// The compiler generates a function for each operation, which tries it with
//// small operands and calls the one of this module for the others, or for a
//// result that is not small, see `integers.rs`. Here `Int` has 64 bits, and
//// its operations wrap.
////
//// The digits have 32 bits, so the product of two of them plus two others fits
//// in 64 bits without a sign. The least one comes first. The functions on
//// digits change only an array that they have just made.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/base.{
  type Integer, bitwise_and, bitwise_exclusive_or, bitwise_shift_left,
  bitwise_shift_right, concat_strings, inspect, int_to_integer,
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

const digit_mask = 4_294_967_295

/// The unsigned base of the digits, 2^32.
const digit_base = 4_294_967_296

/// The largest power of 10 in a digit, and its exponent.
const chunk = 1_000_000_000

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

// -- Functions of the compiler ------------------------------------------------

/// The `Integer` of a value that is not small.
pub fn integer_medium(value: Int) -> Integer {
  from_big(Medium(value))
}

/// The nearest `Int`.
pub fn integer_saturated(value: Integer) -> Int {
  case fits_in_int(value), is_negative(value) {
    True, _ -> int_of(value)
    False, True -> bitwise_shift_left(1, 63)
    False, False -> bitwise_shift_left(1, 63) - 1
  }
}

/// The low 64 bits, in two's complement.
pub fn integer_low_bits(value: Integer) -> Int {
  case is_small(value) {
    True -> small(value)
    False ->
      case big(value) {
        Medium(value) -> value
        Large(negative: True, digits:) -> 0 - low_digits(digits)
        Large(negative: False, digits:) -> low_digits(digits)
      }
  }
}

/// `==` of two values that are not small.
pub fn integer_equal(a: Integer, b: Integer) -> Bool {
  case big(a), big(b) {
    Medium(a), Medium(b) -> a == b
    Large(a_negative, a), Large(b_negative, b) ->
      a_negative == b_negative && compare_digits(a, b) == 0
    _, _ -> False
  }
}

/// A number below, equal to or above 0, as `a` is to `b`.
pub fn integer_compare(a: Integer, b: Integer) -> Int {
  case fits_in_int(a), fits_in_int(b) {
    True, True -> compare(int_of(a), int_of(b))
    // The one outside 64 bits is beyond the other.
    True, False -> 0 - sign(b)
    False, True -> sign(a)
    False, False ->
      case is_negative(a), is_negative(b) {
        True, False -> -1
        False, True -> 1
        True, True -> compare_digits(digits_of(b), digits_of(a))
        False, False -> compare_digits(digits_of(a), digits_of(b))
      }
  }
}

/// The hash of a value that is not small.
pub fn integer_hash(value: Integer) -> Int {
  case big(value) {
    Medium(value) -> value
    Large(negative: True, digits:) ->
      hash_digits(digits, digits_size(digits), 1)
    Large(negative: False, digits:) ->
      hash_digits(digits, digits_size(digits), 0)
  }
}

pub fn integer_add(a: Integer, b: Integer) -> CheckedInteger {
  case fits_in_int(a) && fits_in_int(b) {
    True -> {
      let x = int_of(a)
      let y = int_of(b)
      let sum = x + y
      // A sum that overflows has a sign that neither of the two has.
      case
        bitwise_and(bitwise_exclusive_or(x, sum), bitwise_exclusive_or(y, sum))
        < 0
      {
        True -> add_signed(a, b, is_negative(b))
        False -> checked(int_to_integer(sum))
      }
    }
    False -> add_signed(a, b, is_negative(b))
  }
}

pub fn integer_subtract(a: Integer, b: Integer) -> CheckedInteger {
  case fits_in_int(a) && fits_in_int(b) {
    True -> {
      let x = int_of(a)
      let y = int_of(b)
      let difference = x - y
      case
        bitwise_and(
          bitwise_exclusive_or(x, y),
          bitwise_exclusive_or(x, difference),
        )
        < 0
      {
        True -> add_signed(a, b, !is_negative(b))
        False -> checked(int_to_integer(difference))
      }
    }
    False -> add_signed(a, b, !is_negative(b))
  }
}

pub fn integer_multiply(a: Integer, b: Integer) -> CheckedInteger {
  case fits_in_int(a) && fits_in_int(b) {
    True -> {
      let x = int_of(a)
      let y = int_of(b)
      // The absolute values have 63 bits at most, and so has the product.
      case leading_zeros(magnitude(x)) + leading_zeros(magnitude(y)) > 64 {
        True -> checked(int_to_integer(x * y))
        False -> multiply_digits(a, b)
      }
    }
    False -> multiply_digits(a, b)
  }
}

/// The quotient without its fraction, or 0 when `b` is 0.
pub fn integer_divide(a: Integer, b: Integer) -> Integer {
  case divides_in_int(a, b) {
    True -> int_to_integer(int_of(a) / int_of(b))
    False -> {
      let xs = digits_of(a)
      let ys = digits_of(b)
      let quotient = new_quotient(xs, ys)
      let _ = divide_into(quotient, xs, ys)
      normal(is_negative(a) != is_negative(b), quotient)
    }
  }
}

/// The rest of the division, with the sign of `a`, or 0 when `b` is 0.
pub fn integer_remainder(a: Integer, b: Integer) -> Integer {
  case divides_in_int(a, b) {
    True -> int_to_integer(int_of(a) % int_of(b))
    False -> {
      let xs = digits_of(a)
      let ys = digits_of(b)
      normal(is_negative(a), divide_into(new_quotient(xs, ys), xs, ys))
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

/// Whether the value fits in 64 bits.
fn fits_in_int(value: Integer) -> Bool {
  case is_small(value) {
    True -> True
    False ->
      case big(value) {
        Medium(_) -> True
        Large(..) -> False
      }
  }
}

/// The value of one that fits in 64 bits.
fn int_of(value: Integer) -> Int {
  case is_small(value) {
    True -> small(value)
    False ->
      case big(value) {
        Medium(value) -> value
        Large(..) -> panic as "an Integer of 64 bits"
      }
  }
}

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

fn sign(value: Integer) -> Int {
  case is_negative(value) {
    True -> -1
    False -> 1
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
    0 -> compare_digits_from(xs, ys, size - 1)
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

fn multiply_digits(a: Integer, b: Integer) -> CheckedInteger {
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

/// Whether the two values and their quotient fit in 64 bits.
fn divides_in_int(a: Integer, b: Integer) -> Bool {
  case fits_in_int(b) {
    True ->
      case int_of(b) {
        -1 -> fits_in_int(a) && !is_min(int_of(a))
        _ -> fits_in_int(a)
      }
    False -> False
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
      let xs = shifted_left(xs, x_size, bits)
      let ys = shifted_left(ys, y_size, bits)
      divide_from(quotient, xs, ys, y_size, x_size - y_size)
      shifted_right(xs, y_size, bits)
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

/// The first `size` digits of `xs` times 2 to the `bits`, from 0 to 31, with one
/// digit more.
fn shifted_left(xs: Digits, size: Int, bits: Int) -> Digits {
  let result = digits_new(size + 1)
  shift_left_from(result, xs, size, bits, 0, 0)
  result
}

fn shift_left_from(
  result: Digits,
  xs: Digits,
  size: Int,
  bits: Int,
  at: Int,
  carry: Int,
) -> Nil {
  case at < size {
    True -> {
      let value = bitwise_shift_left(digits_get(xs, at), bits) + carry
      digits_set(result, at, value)
      let carry = shift_right_unsigned(value, 32)
      shift_left_from(result, xs, size, bits, at + 1, carry)
    }
    False -> digits_set(result, at, carry)
  }
}

/// The first `size` digits of `xs`, with the one after them, over 2 to the
/// `bits`, from 0 to 31.
fn shifted_right(xs: Digits, size: Int, bits: Int) -> Digits {
  let result = digits_new(size)
  shift_right_from(result, xs, size, bits, 0)
  result
}

fn shift_right_from(
  result: Digits,
  xs: Digits,
  size: Int,
  bits: Int,
  at: Int,
) -> Nil {
  case at < size {
    True -> {
      let high = bitwise_shift_left(digits_get(xs, at + 1), 32)
      let value = high + digits_get(xs, at)
      digits_set(result, at, shift_right_unsigned(value, bits))
      shift_right_from(result, xs, size, bits, at + 1)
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
          add_back(xs, at, ys, 0, size, 0)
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

/// Adds the digits of `ys` from `y` to `end` to the ones of `xs` from `at` on.
/// The carry that leaves the last digit cancels the borrow, and is dropped.
fn add_back(
  xs: Digits,
  at: Int,
  ys: Digits,
  y: Int,
  end: Int,
  carry: Int,
) -> Nil {
  let value = digits_get(xs, at) + carry
  case y < end {
    True -> {
      let value = value + digits_get(ys, y)
      digits_set(xs, at, value)
      add_back(xs, at + 1, ys, y + 1, end, shift_right_unsigned(value, 32))
    }
    False -> digits_set(xs, at, value)
  }
}

// -- The text -----------------------------------------------------------------

/// The text of the first `size` digits of `rest`, which it changes, in chunks of
/// `chunk_length` before `text`.
fn chunks(rest: Digits, size: Int, text: List(String)) -> List(String) {
  let value = divide_by_digit(rest, rest, chunk, size - 1, 0)
  case used(rest, size) {
    0 -> [inspect(value), ..text]
    size -> chunks(rest, size, [padded(inspect(value)), ..text])
  }
}

/// `text` with zeros before it, up to `chunk_length`.
fn padded(text: String) -> String {
  case base.string_byte_size(text) < chunk_length {
    True -> padded("0" <> text)
    False -> text
  }
}
