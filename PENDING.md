<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Pending

What is open, one line each, with where its detail lives.

## Next

- **What the review of the backend left**: two findings of low severity, in
  `plans/review-findings.md`: F090, the inspect of a `Dict` in a value of the
  host, and F160, with `ci.yaml`. Its five fronts are done, in the plans 003 to
  007 of `plans/done/`.
- **Who may declare each builtin**: the table of `webassembly/externals.rs`
  does not say if a function is for the standard library or only for the
  runtime, so the library could use `hash` or `string_to_memory`.
- **The types in `ABI.md`** are kept by hand: the test of the table compares
  only the names, and the type of `array_get` was wrong.
- **`RustNumbers` and `Rust` could be one kind** of builtin: the glue of a
  function of numbers no longer uses the arena, so the arena functions could
  be `Rust` functions with that glue.
- **The decision tree of the analyser** for `case`: each clause is tested in
  order, and the tests that two clauses share run again. JavaScript generates
  from `CompiledCase`, in 2567 lines. Put off by a measurement: nesting the
  cases by hand halves the cost of the dispatch on wasmtime and cuts it by 12
  to 32% on node, for two enums, two unions, `Ok(Some(0))`, list shapes and a
  tag byte of a bit array (string prefixes get worse), but a copy of
  `list.sort` nested by hand ran 32.13e9 instructions against 32.02e9 on
  wasmtime, and 4.43e9 against 4.48e9 on node. A program that spends its time
  in the dispatch would bring it back. `benchmark/webassembly/case/` measures
  it.
- **The collector takes about 75% of the time of `list.sort`** of 200000 ints
  on the wasmtime CLI, which uses the copying collector, by `perf record`.
  sgleam runs `gc-drc` or WAMR, not measured: measure there before changing
  the allocations.
- **The struct of a record constant** is made in two places: `record_constant`
  for the one of a module, and `push_constant` for one inside another value. To
  send the first through `add_evaluated_const` would leave one, but changes the
  code of the programs.
- **The fork of `gleam-stdlib` is on v1.0.5** of the upstream, and v1.3.2 is
  out. Its merge stops in 20 conflicts: v1.2.0 rewrote the externals of
  `gleam/dynamic/decode`, which the fork implements in Gleam for WebAssembly,
  and v1.3.0 the slices and `split` of `gleam/string`. It needs a plan, with a
  measurement of the decoders. `string.trim` (`6c32f56`) is cherry-picked.

## Bugs

- **A specialization made inside the body of its function argument** may keep
  a `call_ref`: in `fn make(n) { case n { 0 -> add_one _ -> { apply(make, n - 1)
  add_one } } }` with `fn apply(f, n) { f(n)(5) }`, `apply$make` is generated
  before `record_return` knows what `make` returns, so `f(n)(5)` calls the
  result through its closure. Rare; a fix would find the returned identity
  before the body, or generate the specialization again.

## Checks

- **`ci.yaml` fails on this branch**, from the code of the upstream with Rust
  1.101: a lint of clippy in `hexpm`, the format of `dependency.rs`, and the
  advisories of `cargo deny`. A merge of the upstream fixes them. Its test jobs
  also need the target `wasm32-unknown-unknown`, which the `cross` containers
  lack, and `wasmtime` (F160 of `plans/review-findings.md`).
