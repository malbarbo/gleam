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
- **The glue of a function of numbers**, such as `grapheme_break`, calls
  `arena_mark` and `arena_release` with nothing to copy. With the arena used
  only when a `String` crosses, `RustNumbers` and `Rust` would be one kind.
- **The decision tree of the analyser** for `case`: each clause is tested in
  order, and the tests that two clauses share run again. JavaScript generates
  from `CompiledCase`, in 2567 lines. For speed, so it starts with a
  measurement.
- **A builtin that counts bits**: `dict.gleam` has a loop where wasm has
  `i32.popcnt` and `i64.popcnt`. Measure the operations of `Dict` before and
  after.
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

- **A call through the closure of a recursive function** may stay a `call_ref`:
  `function_closure_adapter` copies what is known about the result of the
  function when it makes the adapter, which may be before the code of the
  function. Inferred from the code, not reproduced.
- **A constant of another module is made again in each use**: only the
  constants of the main module of a program have a global, see `has_global`.

## Checks

- **`ci.yaml` fails on this branch**, from the code of the upstream with Rust
  1.101: a lint of clippy in `hexpm`, the format of `dependency.rs`, and the
  advisories of `cargo deny`. A merge of the upstream fixes them. Its test jobs
  also need the target `wasm32-unknown-unknown`, which the `cross` containers
  lack, and `wasmtime` (F160 of `plans/review-findings.md`).
- **`wasm_host.mjs` does not pass `deno fmt` and `deno lint`** (`prefer-const`
  on `memory`). `AGENTS.md` names these tools only for TypeScript, and the
  file, in JavaScript, is not in its "Exceptions".

## Cleanup

- The generators of the fuzzing and the property tests are in
  `../gleam-libs`, outside any git repository
  (`plans/done/002-testing.md`).
