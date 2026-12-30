//// Each public function runs one program and says if its result is right. None
//// takes or gives an `Int`, so a host calls them whatever an `Int` is.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

/// What the process takes without the programs.
pub fn start() -> Bool {
  fib(1) == 1
}

pub fn small() -> Bool {
  fib(37) == 24_157_817
}

pub fn loops() -> Bool {
  loop(0, 50_000_000, 0) == 33_975
}

pub fn medium() -> Bool {
  loop(1_099_511_627_776, 1_099_521_627_776, 0) == 368_805
}

pub fn lists() -> Bool {
  sums(30_000, 0) == 15_015_000_000
}

fn fib(n: Int) -> Int {
  case n < 2 {
    True -> n
    False -> fib(n - 1) + fib(n - 2)
  }
}

fn loop(i: Int, n: Int, s: Int) -> Int {
  case i == n {
    True -> s
    False -> loop(i + 1, n, { s + i * 3 } % 1_000_003)
  }
}

fn sums(k: Int, total: Int) -> Int {
  case k {
    0 -> total
    _ -> sums(k - 1, total + sum(build(1000, []), 0))
  }
}

fn build(n: Int, list: List(Int)) -> List(Int) {
  case n {
    0 -> list
    _ -> build(n - 1, [n, ..list])
  }
}

fn sum(list: List(Int), total: Int) -> Int {
  case list {
    [] -> total
    [first, ..rest] -> sum(rest, { total + first } % 1_000_003)
  }
}
