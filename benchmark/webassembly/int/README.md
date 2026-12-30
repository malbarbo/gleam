<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The cost of an `Int` of any size

This measures the programs of `src/int_bench.gleam` as the compiler generates
them with `int = "i64"` and `int = "big"`, and in the prototype of
`prototype.py`, where an `Int` is a `(ref eq)`. `big_call` has the fast path of each operation in a
function, and `big_inline` has the one of the comparison of `fib` in line.

```sh
cargo build --release -p gleam
./measure.py
```

Each program runs 5 times on `node` and `wasmtime`, on one core. The table has
the least count of user cycles, without the ones of a process that does nothing,
and how many times the count of `i64` it is. It needs `perf` and
`wasm-tools`, and an idle machine. The result is in
`plans/done/011-an-int-of-any-size.md`.
