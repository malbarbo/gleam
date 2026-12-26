<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The cost of the dispatch of `case`

The backend tests the clauses of a `case` in order, so the tests that two
clauses share run again. This measures what a decision tree would save: each
shape of `src/shapes.gleam` has a flat variant, as code is written, and a
nested one, as a tree would test it. `src/sort_flat.gleam` is a copy of
`list.sort` of the standard library, and `src/sort_nested.gleam` the same with
its hot cases nested.

```sh
cargo build --release -p gleam
./run.sh            # on wasmtime, precompiled
./run.sh node       # through gleam run, on node
```

Each line is the variant, its output, which the two variants of a shape share,
and its count of user instructions. Subtract the count of `null1` or `null2`,
the loop alone, and divide by the calls, 2 million on wasmtime and 50 million
on node, for the cost of one dispatch. The counts need `perf` and come from
one core, as the time is noisy on a loaded machine. The result is in the line
of the decision tree in `PENDING.md`.
