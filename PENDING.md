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
- **A panic with a builtin that does not exist, in a session**: in `sgleam
  wasm-repl`, `@external(webassembly, "builtins", "nope") fn g() -> Int` and then
  `g()` panics with "a validated external function" (`function_external` of
  `webassembly/externals.rs`), instead of an error.
- **A type without constructors in a list, in a session**: with `type Foo` and
  `fn f() -> List(Foo) { [] }`, `f()` in `sgleam wasm-repl` imports `equal` of
  `gleam:js`, which sgleam refuses. JavaScript prints `[]`.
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
  on the wasmtime CLI, which uses the copying collector, by `perf record`. In
  sgleam, which runs the copying collector too, it takes about 42% of the run
  of the program (about 215 of 515 samples of `cpu-clock` at 10 kHz, against
  0 for an empty program) but about 5.5% of `sgleam wasm`, whose time goes to
  compiling the module; on WAMR the collector had about 16% of the samples.
  Fewer allocations would help a program that runs long more than a program
  of a student, whose time is the compile.
- **The cost of the decoders on WebAssembly**: `is_int` and the others of
  `decode.gleam` go through `dynamic.view` (a call of 13 arguments and a
  `call_ref`), and the cast switches on the variant again; `lookup_field`
  allocates the key, the `Ok(Ok(value))` of `dynamic_index` and `Found`.
  `decode.run` of an int takes about 6 ns with `decode.int` and 1.8 ns with
  `decode.dynamic`, so `view` is about 4 ns of each value, or about 40% of
  `decode.list` of 1000 ints. `plans/010-dynamic-is.md`, reviewed and not
  started, saves it with five `dynamic_is_*`; put off by the user, as it
  helps only the programs that decode.
- **`classify_dynamic` of `gleam_stdlib.mjs`** spells out the int test of
  `BigInt` instead of calling `is_int`.
- **The JavaScript tests of `gleam-stdlib` warn** that two ints of
  `test/gleam/int_test.gleam` (lines 801 and 802, from the fork's `77cb371`)
  are outside the safe range of JavaScript.
- **Compile-time caches**: `union_layout`, `variant_record`,
  `variant_type_id`, `tuple_record` and `custom_type` compute again or clone
  on each call, `union_layout` on each `val_type` of a union. Put off by a
  measurement: in `gleam build --target webassembly` of `gleam-stdlib`,
  which writes 54 modules in about 0.5 s of user time, the stacks that pass
  through them are 8.8% of the samples (`union_layout` 5.1%), so caching
  them by `TypeKey` or `qualified_type_name` saves at most about 40 ms
  there, and under 1 ms for the one module of a program of sgleam.
- **One cast per pattern**: `match_constructor` casts a union variant, and
  `match_list` a cons cell, once per field it reads. Put off by a
  measurement: casting each once into a local left the counts of `case/` on
  node within its noise (the copy of `list.sort` ran 4.44e9 instructions
  against 4.43e9), as node seems to drop the repeated casts.
- **utf16 and utf32 segments** copy the string twice through
  `string_to_bits` in `runtime/bit_array.gleam`; walking the code units with
  `string_codepoint_at` could skip it. Measure first.
- **`decode.field` of a host object crosses to the host three times** per
  field: `kind` of the object, `object_has` and `object_get` in
  `js_index_with` (plan 009). One import that tells a plain object and reads
  the property could make it one, at the cost of repeating the test of
  `kind` in the host; measure with `benchmark/webassembly` first.
- **The hooks of a host value are generated per type**: `_js_fields(T)` and
  `_js_index(T)` depend only on the representation of `T`, which is
  `externref` for each type hooked as `JsValue` (check), so one per
  representation could do.
- **The product of large numbers is quadratic**: 7 times the time of Erlang
  with 10000 bits, by `benchmark/webassembly/large/`. Karatsuba would be a plan.
- **A Stop waits for the runtime with `int = "big"`**: `check_interrupt` does not
  count its functions, so the text or the parse of a number near the limit of
  4194240 bits runs to the end, from 4 to 24 s (`plans/done/012`).
- **sgleam with `int = "big"`**: a plan of its own, after measuring WAMR, which
  may be slow on `i31ref`.

## Bugs

- **A specialization made inside the body of its function argument** may keep
  a `call_ref`: in `fn make(n) { case n { 0 -> add_one _ -> { apply(make, n - 1)
  add_one } } }` with `fn apply(f, n) { f(n)(5) }`, `apply$make` is generated
  before `record_return` knows what `make` returns, so `f(n)(5)` calls the
  result through its closure. Rare; a fix would find the returned identity
  before the body, or generate the specialization again.
- **A constant with a function inside a list, a tuple or a record** crashes the
  compiler when that function uses another constant: `const three = [1]` and
  `const table = [g]`, with `fn g() { three }`, stop with "a constant created
  after the function of the constants" (`webassembly.rs`). It runs on
  JavaScript. Step 5 of `plans/014-remove-quickjs.md` of sgleam needs the fix.
- **The sum of the segment sizes of a bit array** is a plain `int_add`, so
  under `int_overflow = "fail"` it wraps instead of failing: with an `I32`
  `Int`, `<<x:size(2_000_000_000), x:size(2_000_000_000)>>` asks for 8 GB and
  traps, from a literal or a variable size.
- **An `Int` loses digits in the JavaScript host with `float = "f32"`**: with
  `i32` or `i64` it goes through a `Float`, in `integer_to_f64` and
  `integer_from_f64` of `webassembly/stdlib.rs`, so `16777217` comes back as
  `16777216`. With `int = "big"` it goes through an `f64`.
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
