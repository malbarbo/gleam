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
- **The benchmark of the decoders across plan 008**, not measured for the
  load of other jobs: `make` and `make checked` of `benchmark/webassembly`
  with `../gleam-stdlib` on `b538aa7`, `36b262d` (v1.1.0) and `fd75293`
  (v1.2.0), deleting its `manifest.toml` between them, and `make compare` of
  the lines of `decode`.
- **The cost of the decoders on WebAssembly**: `is_int` and the others of
  `decode.gleam` go through `dynamic.view` (a call of 13 arguments and a
  `call_ref`), and the cast switches on the variant again; `lookup_field`
  allocates the key, the `Ok(Ok(value))` of `dynamic_index` and `Found`.
  Measure with the item above before a `dynamic_kind` or a flat
  `dynamic_index`.
- **`string.split_once` of `gleam-stdlib`** could take the upstream shape, one
  JavaScript external and `erl_split_once` with a WebAssembly body over
  `text.split_once`; plan 008 kept the fork's, and that body builds a list of
  two per call, so measure first.
- **`classify_dynamic` of `gleam_stdlib.mjs`** spells out the int test of
  `BigInt` instead of calling `is_int`.
- **The JavaScript tests of `gleam-stdlib` warn** that two ints of
  `test/gleam/int_test.gleam` (lines 801 and 802, from the fork's `77cb371`)
  are outside the safe range of JavaScript.
- **Compile-time caches**: `union_layout`, `variant_record`,
  `variant_type_id`, `tuple_record` and `custom_type` compute again or clone
  on each call, `union_layout` on each `val_type` of a union. Measure the
  compile time of a large program, such as the tests of `gleam-stdlib`,
  before caching them by `TypeKey` or `qualified_type_name`.
- **One cast per pattern**: `match_constructor` casts a union variant, and
  `match_list` a cons cell, once per field it reads. A cast into a local
  could be cheaper; measure with `benchmark/webassembly` and its `case/`.
- **The checked `*` of an `I64` `Int`** runs an `i64.div_s` for each product.
  A fast path when both operands fit in an `i32` could skip it; measure with
  `make checked` of `benchmark/webassembly` first.
- **utf16 and utf32 segments** copy the string twice through
  `string_to_bits` in `runtime/bit_array.gleam`; walking the code units with
  `string_codepoint_at` could skip it. Measure first.
- **`dynamic_index` of a host object** converts the whole object through
  `fields` to read one key. An `index` hook in the `VTable` would change the
  host interface of `wasm_host.mjs` and sgleam; measure `decode.field` first,
  with the decoder items above.
- **`dict_pop_first` could reuse the stored hash** to delete the entry; a try
  ran slower in 7 of 8 paired runs on a loaded machine. Measure again, with
  string or tuple keys, on a quiet one.
- **`benchmark/webassembly/manifest.toml`** locks `gleam_stdlib` 1.2.0, while
  `../gleam-stdlib` is 1.3.2, so `make` there fails.
- **The `ea1ebe8` wrappers of `gleam-stdlib`**: the functions of `float`,
  `int`, `string`, `string_tree`, `bit_array` and `dict` that the fork wraps,
  and their JavaScript exports, such as `string_lowercase` and
  `int_bitwise_*`, could take the upstream shape and names, with a WebAssembly
  line. Check first that sgleam imports none of the fork's names, and keep a
  fork name where the body differs for `BigInt`.
- **`string_tree.is_empty` of `gleam-stdlib`** keeps the fork's body:
  `09b1839` measured the upstream one at 3.7 ns against 0.3 ns.

## Bugs

- **A specialization made inside the body of its function argument** may keep
  a `call_ref`: in `fn make(n) { case n { 0 -> add_one _ -> { apply(make, n - 1)
  add_one } } }` with `fn apply(f, n) { f(n)(5) }`, `apply$make` is generated
  before `record_return` knows what `make` returns, so `f(n)(5)` calls the
  result through its closure. Rare; a fix would find the returned identity
  before the body, or generate the specialization again.
- **The sum of the segment sizes of a bit array** is a plain `int_add`, so
  under `int_overflow = "fail"` it wraps instead of failing: with an `I32`
  `Int`, `<<x:size(2_000_000_000), x:size(2_000_000_000)>>` asks for 8 GB and
  traps, from a literal or a variable size.
- **The assert and echo hooks recurse**: they leave out only the module of
  the hook function, so an `assert` or `echo` in a module of the same package
  that it imports calls the hook again without end. Decision: leave out the
  whole import closure of the hook's module (in `webassembly.rs` and
  `echo.rs`), or document that the hook must not reach one; either way, a
  test with a helper module.

## Waiting for a decision

- **Values the host gives back are not checked**, as on JavaScript: a
  non-number to `to_number`, a non-string to `to_string`. Checking them, with
  a `TypeError`, goes against the recorded rule.
- **`Lines::of` swallows parse errors** of the line section; returning a
  `Result` changes an API that sgleam uses (`wasmtime.rs`,
  `wamr/call_sites.rs`).
- **A failed `random_get`** in `builtins-wasm/src/io.rs` falls back to a
  fixed seed instead of stopping the program.
- **NaN, the infinities and `-0.0` as text**: a host value that is `NaN`
  becomes a `Float` and prints `NaN.0`, where JavaScript prints `//js(NaN)`,
  and `float.to_string(-0.0)` gives `"0.0"`, as on JavaScript, where Erlang
  gives `"-0.0"` (`format_float` in `builtins-wasm/src/num.rs`).

## Checks

- **`ci.yaml` fails on this branch**, from the code of the upstream with Rust
  1.101: a lint of clippy in `hexpm`, the format of `dependency.rs`, and the
  advisories of `cargo deny`. A merge of the upstream fixes them. Its test jobs
  also need the target `wasm32-unknown-unknown`, which the `cross` containers
  lack, and `wasmtime` (F160 of `plans/review-findings.md`).
