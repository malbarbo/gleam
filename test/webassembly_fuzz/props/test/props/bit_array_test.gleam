// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/bit_array
import gleam/int
import gleam/order
import props/gen
import qcheck

fn bits() -> qcheck.Generator(BitArray) {
  qcheck.from_generators(qcheck.bit_array(), [
    qcheck.byte_aligned_bit_array(),
    qcheck.generic_bit_array(
      values_from: qcheck.bounded_int(0, 255),
      bit_size_from: qcheck.bounded_int(0, 200),
    ),
  ])
}

fn bytes() -> qcheck.Generator(BitArray) {
  qcheck.from_generators(qcheck.byte_aligned_bit_array(), [
    qcheck.generic_byte_aligned_bit_array(
      values_from: qcheck.bounded_int(0, 255),
      byte_size_from: qcheck.bounded_int(0, 40),
    ),
  ])
}

pub fn append_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(bits(), bits()))
  let ab = bit_array.append(a, b)
  assert bit_array.bit_size(ab) == bit_array.bit_size(a) + bit_array.bit_size(b)
  assert <<a:bits, b:bits>> == ab
  assert bit_array.concat([a, b]) == ab
  assert bit_array.starts_with(ab, a)
  let size = bit_array.bit_size(a)
  // Patterns with a size from a variable, and unaligned tails.
  let assert <<x:bits-size(size), rest:bits>> = ab
  assert x == a
  assert rest == b
}

pub fn slice_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(bytes(), bytes()))
  let ab = bit_array.append(a, b)
  let size = bit_array.byte_size(a)
  assert bit_array.slice(ab, 0, size) == Ok(a)
  assert bit_array.slice(ab, size, bit_array.byte_size(b)) == Ok(b)
  assert bit_array.slice(ab, bit_array.byte_size(ab), -bit_array.byte_size(b))
    == Ok(b)
  assert bit_array.slice(ab, 0, bit_array.byte_size(ab) + 1) == Error(Nil)
  let assert <<x:bytes-size(size), rest:bytes>> = ab
  assert x == a
  assert rest == b
}

pub fn base_encodings_test() {
  use a <- qcheck.given(bytes())
  assert bit_array.base64_decode(bit_array.base64_encode(a, True)) == Ok(a)
  assert bit_array.base64_decode(bit_array.base64_encode(a, False)) == Ok(a)
  assert bit_array.base64_url_decode(bit_array.base64_url_encode(a, True))
    == Ok(a)
  assert bit_array.base16_decode(bit_array.base16_encode(a)) == Ok(a)
}

pub fn compare_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(bits(), bits()))
  assert { a == b } == { bit_array.compare(a, b) == order.Eq }
  assert bit_array.compare(a, b) == order.negate(bit_array.compare(b, a))
  assert bit_array.compare(a, a) == order.Eq
}

pub fn pad_to_bytes_test() {
  use a <- qcheck.given(bits())
  let padded = bit_array.pad_to_bytes(a)
  assert bit_array.bit_size(padded) % 8 == 0
  assert bit_array.bit_size(padded) - bit_array.bit_size(a) < 8
  assert bit_array.starts_with(padded, a)
}

/// Integers of any size and signedness, in both byte orders, at any offset.
pub fn int_segment_test() {
  use #(n, size, offset) <- qcheck.given(qcheck.tuple3(
    gen.int(bitwise: True),
    qcheck.bounded_int(1, case gen.any_size() {
      True -> 300
      False -> 64
    }),
    qcheck.bounded_int(0, 9),
  ))
  // On JavaScript, the bitwise operations use 32 bits.
  let size = case gen.javascript() {
    True -> int.min(size, 31)
    False -> size
  }
  let data = <<0:size(offset), n:size(size), 0:3>>
  let assert <<_:size(offset), unsigned:size(size), _:3>> = data
  let assert <<_:size(offset), signed:size(size)-signed, _:3>> = data
  let modulus = int.bitwise_shift_left(1, size)
  let low = int.bitwise_and(n, modulus - 1)
  // With 64 bits, the modulus of 63 bits and more does not fit in an Int.
  let limited = !gen.any_size()
  let whole = limited && size == 64
  assert unsigned == low || whole
  assert signed == low || signed == low - modulus || whole
  let in_range = signed >= -modulus / 2 && signed < modulus / 2
  assert in_range || { limited && size >= 63 }
  case whole {
    True -> {
      assert signed == n
    }
    False -> Nil
  }
  let assert <<_:size(offset), little:size(size)-little-signed, _:3>> = <<
    0:size(offset),
    n:size(size)-little,
    0:3,
  >>
  assert little == signed
}

pub fn utf8_test() {
  use s <- qcheck.given(gen.string())
  let data = <<s:utf8>>
  assert data == bit_array.from_string(s)
  let assert Ok(text) = bit_array.to_string(<<data:bits>>)
  assert text == s
}

pub fn inspect_test() {
  use a <- qcheck.given(bits())
  let inspected = bit_array.inspect(a)
  assert inspected == bit_array.inspect(bit_array.append(a, <<>>))
}
