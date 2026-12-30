<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The time of the operations of large numbers

This measures the operations of an `Int` of 100, 1000 and 10000 bits, with
`int = "big"` and on Erlang. `make` prints a line for each operation, with the
nanoseconds of a call on each one, and how many times the time of Erlang the
one of WebAssembly is. Each time is the least of 20 samples.
