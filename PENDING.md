<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Pending

What is open, one line each, with where its detail lives.

## Next

- **Review of the backend**, in five fronts, each with a plan of its own: the
  interface to the outside, the split into files, the types and the state of
  `Generator`, the repeated decisions, and the names and params. The first four
  are done, in `plans/done/003-builtins-interface.md`,
  `plans/done/004-split-files.md`, `plans/done/005-types-and-state.md` and
  `plans/done/006-repeated-decisions.md`. The plan of the last is
  `plans/007-names-and-params.md`. The findings of the review of 2026-10-29
  that still hold are the input, in `plans/review-findings.md`.
- **sgleam with this compiler**: `WebAssembly::new` takes a `CommandExecutor`
  and a `Stdio` too, in `engine/src/gleam.rs`, and `engine/build.rs` has to fix
  the commit of `gleam-stdlib` that goes with the one of the compiler. It waits
  for the push of both.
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

## Bugs

- **A false warning on WebAssembly**: "Unused value" for a call of an external
  of JavaScript only, such as `check.eq(1, 1)` of sgleam. The JavaScript target
  does not give it. Reported in the `PENDING.md` of sgleam, not reproduced
  here yet.
- **`string.trim` on JavaScript** keeps U+200E and U+200F, which its
  documentation says that it removes, as on Erlang and WebAssembly: they are
  not in `unicode_whitespaces` of `gleam_stdlib.mjs`. A bug of the upstream
  library, not reported.
- **`echo` with a message traps** when the text of the message ends exactly at
  the end of the memory: `expression_echo` writes the `\n` after it without
  growing the memory, where `write_byte` would. `echo 1 as message` with a
  message of some 1.3 MB, of the right size, reproduces it.
- **Warnings in `gleam/wasm/math`** of `gleam-stdlib`: "Unused function
  argument" for the params of its functions, whose body only panics.
- **The line of a generated function**: with `call_lines`, the functions that
  the compiler writes, such as an equality or a constructor, get the line of
  the first call that needs them. `extend_instructions` reads the lines of the
  function that is being generated: only `code_function` should turn them on,
  as it does with the depth of the calls.
- **A call through the closure of a recursive function** may stay a `call_ref`:
  `function_closure_adapter` copies what is known about the result of the
  function when it makes the adapter, which may be before the code of the
  function. Inferred from the code, not reproduced.
- **A division in the size of a bit array pattern** is not checked with
  `int_overflow = "fail"`: the smallest `Int` divided by -1 does not match, and
  in an expression or a guard it fails.
- **A constant of a custom type or a list is made again in each use**:
  `push_constant_as` writes the code of its value, and not the global of the
  constant, which only other constants read.

## Checks

- **The CI never runs on this branch** (F204 of `plans/review-findings.md`):
  it runs on a pull request or a push to `main`, so a failure of `smoke.mjs`
  of `builtins-wasm` went unseen for a month.
- **`#![allow]` on a whole module**: `clippy::wildcard_enum_match_arm` in
  `webassembly/link.rs`.
- **A build of `builtins-wasm` by hand changes the compiler**: `build.rs` of
  `compiler-core` embeds
  `builtins-wasm/target/wasm32-unknown-unknown/release/builtins_wasm.wasm`,
  built with `--no-merge-data-segments`. A `cargo build` there without the
  flag, as for `smoke.mjs`, overwrites it, and the compiler does not rebuild
  it. The programs still work, with all the data of the runtime in each one.
  The flag should live in `builtins-wasm`.
- **The programs carry paths of the machine that built the compiler**: the
  messages of the panics of Rust in `builtins_wasm.wasm` have the paths of
  `~/.cargo` and `~/.rustup`.

## Cleanup

- `bit_array_int_size`, `bit_array_utf8_size`, `bit_array_codepoint_utf8_size`
  and `bit_array_codepoint_utf16_size` of `runtime/bit_array.gleam` have no
  use.
- `compiler-core/src/webassembly/tests/.bit_arrays.rs.pending-snap` is a
  temporary file of `insta` that went into git by mistake (4b36589ec). Each run
  of the tests changes it.
- `TODO` describes the backend of March 2026: what it lists as open, such as
  closures and bit arrays, is done.
- The generators of the fuzzing and the property tests are in
  `../gleam-libs`, outside any git repository
  (`plans/done/002-testing.md`).
