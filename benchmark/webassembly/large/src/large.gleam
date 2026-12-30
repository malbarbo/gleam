//// The time of the operations of an `Int` of more than 64 bits. Prints one line
//// for each one, with its name and the nanoseconds of a call, separated by a
//// tab.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/float
import gleam/int
import gleam/io
import gleam/list

/// Milliseconds.
@external(erlang, "large_ffi", "now")
@external(webassembly, "./clock.mjs", "now")
fn now() -> Float

const samples = 20

/// The shortest time of a sample, in milliseconds.
const sample_time = 4.0

pub fn main() -> Nil {
  use size <- list.each([100, 1000, 10_000])
  let a = number(size, 1)
  let b = number(size, 2)
  let half = number(size / 2, 3)
  let product = a * b
  // Equal, so that all the digits are compared.
  let same = number(size, 1)
  let text = int.to_string(a)
  let name = int.to_string(size)
  run("add " <> name, fn() { a + b })
  run("subtract " <> name, fn() { a - b })
  run("multiply " <> name, fn() { a * b })
  run("multiply by a small one " <> name, fn() { a * 1_000_003 })
  run("divide by one of half the size " <> name, fn() { a / half })
  run("divide the product " <> name, fn() { product / b })
  run("divide by a small one " <> name, fn() { a / 1_000_003 })
  run("remainder of a small one " <> name, fn() { a % 1_000_003 })
  run("compare " <> name, fn() { a < same })
  run("bitwise_and " <> name, fn() { int.bitwise_and(a, b) })
  run("bitwise_and of a small one " <> name, fn() { int.bitwise_and(a, 255) })
  run("bitwise_shift_left " <> name, fn() { int.bitwise_shift_left(a, 77) })
  run("bitwise_shift_right " <> name, fn() { int.bitwise_shift_right(a, 45) })
  run("to_string " <> name, fn() { int.to_string(a) })
  run("parse " <> name, fn() { int.parse(text) })
  // In a base that is a power of 2 the text takes no division.
  list.each([7, 16], fn(base) {
    let assert Ok(text) = int.to_base_string(a, base)
    let name = " in base " <> int.to_string(base) <> " " <> name
    run("to_base_string" <> name, fn() { int.to_base_string(a, base) })
    run("parse" <> name, fn() { int.base_parse(text, base) })
  })
  // One of more than 1024 bits is an error on Erlang.
  case size <= 1000 {
    True -> run("to_float " <> name, fn() { int.to_float(a) })
    False -> Nil
  }
}

/// A number of `size` bits.
fn number(size: Int, seed: Int) -> Int {
  case size <= 16 {
    True -> int.bitwise_shift_left(1, size - 1) + seed
    False -> {
      let next = { seed * 25_173 + 13_849 } % 65_536
      number(size - 16, next) * 65_536 + next
    }
  }
}

fn run(name: String, function: fn() -> a) -> Nil {
  let calls = calibrate(function, 1)
  let time =
    list.repeat(Nil, samples)
    |> list.map(fn(_) { time(function, calls) })
    |> list.fold(1.0e30, float.min)
  let nanoseconds = time *. 1_000_000.0 /. int.to_float(calls)
  io.println(
    name <> "\t" <> float.to_string(float.to_precision(nanoseconds, 1)),
  )
}

fn calibrate(function: fn() -> a, calls: Int) -> Int {
  case time(function, calls) >=. sample_time {
    True -> calls
    False -> calibrate(function, calls * 2)
  }
}

fn time(function: fn() -> a, calls: Int) -> Float {
  let start = now()
  repeat(function, calls)
  now() -. start
}

fn repeat(function: fn() -> a, calls: Int) -> Nil {
  case calls {
    0 -> Nil
    _ -> {
      let _ = function()
      repeat(function, calls - 1)
    }
  }
}
