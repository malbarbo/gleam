<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Other ways to test the WebAssembly backend

Status: done, 2026-10-19, last commit 76f95e16f

Until 2026-12-12 this plan was `WASM_TESTING_PLAN.md`, outside git and in
Portuguese. This is a shorter text with the same decisions.

## Problem

Running the tests of the packages of Hex had stopped finding bugs. What still
failed was mostly not a bug of the backend, such as code that works only on
JavaScript, or 64 bit ints, or the order of a dict. Each new package ran the
same code of the backend again.

The targets JavaScript and Erlang are two oracles: any Gleam program is a test
that runs on them and on WebAssembly, and whose outputs are compared.

## Steps

1. **Coverage of the generator**, with `cargo llvm-cov`, over the tests of the
   compiler, `test/language`, the standard library and the packages. Each
   region that nothing runs becomes a small test. It measures the generator in
   Rust, and not the runtime in Gleam.
2. **Differential fuzzing**, with small generators of well typed programs, one
   for each delicate area: bit arrays, arithmetic, strings, and `case` with
   guards, equality and `string.inspect`.
3. **Property tests in Gleam**, with `qcheck`.
4. **Mutation testing** of the generator, with `cargo-mutants`.

## Options

- `cargo-fuzz` with random bytes: dropped, because it would test mostly the
  parser, which belongs to the upstream.
- A general generator of Gleam programs, as Csmith is for C: dropped as too
  much work. The small generators cover the delicate areas.

## What landed

The four steps ran, and what they found became fixes and tests, such as
fee513831, faffbe93e, 0fd1f6eac and 757e4c9a9. The generators of the fuzzing
and the properties are in `../gleam-libs/fuzz` and `../gleam-libs/props`, each
with a `README.md`, outside any git repository.
