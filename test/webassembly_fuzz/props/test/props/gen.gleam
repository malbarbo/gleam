//// Generators shared by the properties.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/int
import qcheck

fn id(x: a) -> a {
  x
}

/// The Ints of JavaScript are Floats: exact only up to 2^53, and the bitwise
/// operations use 32 bits.
pub fn javascript() -> Bool {
  id(9_007_199_254_740_993) == id(9_007_199_254_740_992)
}

/// The largest exponent of 2 that fits in the integers of `bits` bits of the
/// target.
fn int_bits(bits: Int) -> Int {
  case javascript() {
    True -> int.min(bits, 31)
    False -> bits
  }
}

/// Integers of all sizes: small, near 32 bits and near 64 bits (up to 2^53 on
/// JavaScript, or 2^31 with `bitwise`).
pub fn int(bitwise bitwise: Bool) -> qcheck.Generator(Int) {
  let top = case javascript(), bitwise {
    True, True -> 31
    True, False -> 53
    False, _ -> 63
  }
  let max = power_of_two(top - 1) * 2 - 1
  // -2^53 is no longer exact on JavaScript.
  let min = case top {
    53 -> -max
    _ -> -max - 1
  }
  let full = qcheck.map(uniform(top + 1), int.clamp(_, min, max))
  let wide = case any_size() {
    True -> [wide_int(), wide_int(), wide_int()]
    False -> []
  }
  qcheck.from_generators(full, [
    qcheck.bounded_int(-300, 300),
    qcheck.map(qcheck.bounded_int(-3, 3), fn(k) {
      int.clamp(2_147_483_648 + k, min, max)
    }),
    qcheck.map(qcheck.bounded_int(-3, 3), fn(k) {
      int.clamp(-2_147_483_648 + k, min, max)
    }),
    qcheck.map(qcheck.bounded_int(0, top - 1), fn(k) { power_of_two(k) }),
    qcheck.map(qcheck.bounded_int(0, top), fn(k) { -power_of_two(k) }),
    qcheck.constant(max),
    qcheck.constant(min),
    ..wide
  ])
}

/// Integers of up to 264 bits, with random digits or around a power of 2.
fn wide_int() -> qcheck.Generator(Int) {
  use #(high, low, near, k) <- qcheck.map(qcheck.tuple4(
    uniform(64),
    uniform(64),
    qcheck.bounded_int(-2, 2),
    qcheck.bounded_int(0, 200),
  ))
  case low % 2 {
    0 -> high * power_of_two(k) + low
    _ if high < 0 -> near - power_of_two(k + 60)
    _ -> near + power_of_two(k + 60)
  }
}

/// Uniform signed integers of `bits` bits (32, 54 or 64). The prng of qcheck
/// only draws from ranges of up to 32 bits, so the number is built from
/// pieces of 16.
pub fn uniform(bits: Int) -> qcheck.Generator(Int) {
  let chunk = qcheck.bounded_int(0, 65_535)
  case bits {
    32 -> {
      use #(a, b) <- qcheck.map(qcheck.tuple2(
        qcheck.bounded_int(-32_768, 32_767),
        chunk,
      ))
      a * 65_536 + b
    }
    _ -> {
      let high = power_of_two(bits - 49)
      use #(a, b, c, d) <- qcheck.map(qcheck.tuple4(
        qcheck.bounded_int(-high, high - 1),
        chunk,
        chunk,
        chunk,
      ))
      { { a * 65_536 + b } * 65_536 + c } * 65_536 + d
    }
  }
}

fn power_of_two(k: Int) -> Int {
  case k {
    0 -> 1
    _ -> 2 * power_of_two(k - 1)
  }
}

pub fn non_zero_int(bitwise bitwise: Bool) -> qcheck.Generator(Int) {
  use n <- qcheck.map(int(bitwise:))
  case n {
    0 -> 1
    _ -> n
  }
}

pub fn shift(bits: Int) -> qcheck.Generator(Int) {
  qcheck.bounded_int(0, int_bits(bits))
}

/// Floats of any bit pattern, except infinity and NaN, which Gleam does not
/// have; sometimes special values.
pub fn float() -> qcheck.Generator(Float) {
  let bits = {
    use #(high, low) <- qcheck.map(qcheck.tuple2(uniform(32), uniform(32)))
    case <<high:32, low:32>> {
      <<_:1, 0x7ff:11, _:52>> -> 1.0
      <<x:float>> -> x
      _ -> 0.0
    }
  }
  qcheck.from_generators(bits, [
    qcheck.float(),
    qcheck.bounded_float(-1000.0, 1000.0),
    qcheck.map(qcheck.bounded_int(-1000, 1000), fn(n) { int.to_float(n) /. 4.0 }),
    qcheck.from_generators(qcheck.constant(0.0), [
      qcheck.constant(-0.0),
      qcheck.constant(5.0e-324),
      qcheck.constant(2.2250738585072014e-308),
      qcheck.constant(1.7976931348623157e308),
      qcheck.constant(9_007_199_254_740_993.0),
      qcheck.constant(0.1),
      qcheck.constant(0.5),
      qcheck.constant(-2.5),
    ]),
  ])
}

/// Strings with hard pieces: combining accents, emoji with ZWJ and skin tones,
/// flags, CRLF, and Unicode and ASCII spaces.
pub fn string() -> qcheck.Generator(String) {
  let piece =
    qcheck.from_generators(qcheck.string(), [
      qcheck.string_from(qcheck.printable_ascii_codepoint()),
      qcheck.from_generators(qcheck.constant("a"), [
        qcheck.constant("é"),
        qcheck.constant("e\u{301}"),
        qcheck.constant("ß"),
        qcheck.constant("İ"),
        qcheck.constant("ǅ"),
        qcheck.constant("ﬁ"),
        qcheck.constant("Σ"),
        qcheck.constant("日本"),
        qcheck.constant("😀"),
        qcheck.constant("👍🏽"),
        qcheck.constant("👨‍👩‍👧"),
        qcheck.constant("🇧🇷"),
        qcheck.constant("\r\n"),
        qcheck.constant("\n"),
        qcheck.constant(" "),
        qcheck.constant("\t"),
        qcheck.constant("\u{A0}"),
        qcheck.constant("\u{FEFF}"),
        qcheck.constant("\u{0}"),
        qcheck.constant("가"),
        qcheck.constant("Ⅻ"),
      ]),
    ])
  qcheck.generic_list(piece, qcheck.bounded_int(0, 6))
  |> qcheck.map(concat)
}

fn concat(strings: List(String)) -> String {
  case strings {
    [] -> ""
    [first, ..rest] -> first <> concat(rest)
  }
}

pub fn erlang() -> Bool {
  target_is_erlang()
}

@target(erlang)
fn target_is_erlang() -> Bool {
  True
}

@target(javascript)
fn target_is_erlang() -> Bool {
  False
}

@target(webassembly)
fn target_is_erlang() -> Bool {
  False
}

/// The Ints have no limit: on Erlang, and on WebAssembly with `int = "big"`.
pub fn any_size() -> Bool {
  id(9_223_372_036_854_775_807) + 1 > 0 && !javascript()
}
