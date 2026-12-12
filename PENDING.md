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
- **Triage of the review of 2026-10-29**: check its 262 findings against the
  code of today. The plan of each front takes the ones that still hold. They
  are in `wasm/WASM_REVIEW.md` and `wasm/WASM_REVIEW_FINDINGS.json`, in
  Portuguese and outside git.

## Bugs

- **A false warning on WebAssembly**: "Unused value" for a call of an external
  of JavaScript only, such as `check.eq(1, 1)` of sgleam. The JavaScript target
  does not give it. Reported in the `PENDING.md` of sgleam, not reproduced
  here yet.

## Waiting for a decision

Rules of `AGENTS.md` that the code does not follow today. Each one is either
fixed or becomes an exception.

- **`cargo clippy --all-targets -- -D warnings` fails**, almost all in code of
  the upstream. `cargo clippy --workspace`, the command of the CI, passes with
  warnings, of which two are in the backend.
- **`cargo fmt --check` fails** in `compiler-core/src/dependency.rs`, a file
  equal to the one of the upstream, with rustfmt 1.11.0.
- **`#![allow]` on a whole module**: `clippy::todo` in `webassembly.rs`,
  `dead_code` in `webassembly/instructions.rs`, and
  `clippy::wildcard_enum_match_arm` in `webassembly/link.rs` and
  `webassembly/liveness.rs`.
- **The tests of the backend live in `webassembly/tests/`**, as the ones of the
  other targets do, and not in the file they test.

## Cleanup

- `compiler-core/src/webassembly/tests/.bit_arrays.rs.pending-snap` is a
  temporary file of `insta` that went into git by mistake (4b36589ec). Each run
  of the tests changes it.
- `TODO` describes the backend of March 2026: what it lists as open, such as
  closures and bit arrays, is done.
- The generators of the fuzzing and the property tests are in
  `../gleam-libs`, outside any git repository
  (`plans/done/002-testing.md`).
