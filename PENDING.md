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
  sgleam runs the copying collector too since its `7ef9802f8` (0.39 s for the
  sort, compile included, where `gc-drc` took 0.94 s), and on WAMR the
  collector had about 16% of the samples. Measure the share of the collector
  in sgleam before changing the allocations of the backend.
- **The cost of the decoders on WebAssembly**: `is_int` and the others of
  `decode.gleam` go through `dynamic.view` (a call of 13 arguments and a
  `call_ref`), and the cast switches on the variant again; `lookup_field`
  allocates the key, the `Ok(Ok(value))` of `dynamic_index` and `Found`.
  `decode.run` of an int takes about 6 ns with `decode.int` and 1.8 ns with
  `decode.dynamic`, so `view` is about 4 ns of each value, or about 40% of
  `decode.list` of 1000 ints, which a `dynamic_kind` could save.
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
- **`decode.field` of a host object crosses to the host three times** per
  field: `kind` of the object, `object_has` and `object_get` in
  `js_index_with` (plan 009). One import that tells a plain object and reads
  the property could make it one, at the cost of repeating the test of
  `kind` in the host; measure with `benchmark/webassembly` first.
- **`dynamic_other` builds a `VTable` on each cast** of a value of an other
  type to `Dynamic`, now of seven fields; a global table per type, made as
  `closure_global` makes closures, would not allocate it.
- **The hooks of a host value are generated per type**: `_js_fields(T)` and
  `_js_index(T)` depend only on the representation of `T`, which is
  `externref` for each type hooked as `JsValue` (check), so one per
  representation could do.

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
- **An inspect hook that reaches `string.inspect`** would call itself
  without end: the hook is chosen when the external resolves
  (`externals.rs`), in every module but the runtime, the hook's own module
  and its imports included. Read in the code, not run.

## Checks

- **`ci.yaml` fails on this branch**, from the code of the upstream with Rust
  1.101: a lint of clippy in `hexpm`, the format of `dependency.rs`, and the
  advisories of `cargo deny`. A merge of the upstream fixes them. Its test jobs
  also need the target `wasm32-unknown-unknown`, which the `cross` containers
  lack, and `wasmtime` (F160 of `plans/review-findings.md`).
