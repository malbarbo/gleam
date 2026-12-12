<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Pending

What is open, one line each, with where its detail lives.

## Next

- **Review of the backend**, in five fronts, each with a plan of its own: the
  interface to the outside, the split into files, the types and the state of
  `Generator`, the repeated decisions, and the names and params. No plan yet.
  The findings of the review of 2026-10-29 that still hold are the input, in
  `plans/review-findings.md`.

## Bugs

The numbers are the ones of `plans/review-findings.md`.

- **An invalid module** (F121): a function literal with an annotated type
  variable, bound by a pattern of a `case`, as in
  `case fn(x: c) -> c { x } { g -> io.println(g("x")) }`.
- **A crash of the compiler** (F071): an `Int` literal that does not fit, in
  the size of a pattern segment, as in `<<x:size(n * 18446744073709551616)>>`.
- **An infinity without an error** (F001, F258): a float literal that does not
  fit in `F32`, in a segment of an expression or of a constant, as in
  `<<1.0e300:float>>`.
- **The module of a hook is not checked** (F003): the literals and the
  JavaScript externals of the module of `echo`, `inspect` or `start`, when the
  program does not import it. A literal that does not fit crashes the compiler.
- **A WASI external with a `String` param is refused** (F005), when the runtime
  imports the same function, such as `random_get`. The message shows the types
  of `walrus`.
- **A false warning on WebAssembly**: "Unused value" for a call of an external
  of JavaScript only, such as `check.eq(1, 1)` of sgleam. The JavaScript target
  does not give it. Reported in the `PENDING.md` of sgleam, not reproduced
  here yet.

## Checks

- **The smoke test of `builtins-wasm` fails** (F199): `smoke.mjs` expects
  `"-0.0"`, which is `"0.0"` since 722afe7e9, and stops there. The CI runs it,
  but never on this branch (F204).
- **`#![allow]` on a whole module**: `clippy::todo` in `webassembly.rs`,
  `dead_code` in `webassembly/instructions.rs`, and
  `clippy::wildcard_enum_match_arm` in `webassembly/link.rs` and
  `webassembly/liveness.rs`.

## Cleanup

- `compiler-core/src/webassembly/tests/.bit_arrays.rs.pending-snap` is a
  temporary file of `insta` that went into git by mistake (4b36589ec). Each run
  of the tests changes it.
- `TODO` describes the backend of March 2026: what it lists as open, such as
  closures and bit arrays, is done.
- The generators of the fuzzing and the property tests are in
  `../gleam-libs`, outside any git repository
  (`plans/done/002-testing.md`).
