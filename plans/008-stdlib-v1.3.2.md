<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The standard library on v1.3.2

Status: draft

The fork of `gleam-stdlib` (branch `sgleam-wasm`, at `b538aa7`) is on v1.0.5
of the upstream, with 17 commits of its `main` after it and 58 of its own. The
upstream released v1.1.0, v1.2.0, v1.3.0, v1.3.1 and v1.3.2. This plan takes
them into the fork. It is the item "The fork of `gleam-stdlib` is on v1.0.5" of
`PENDING.md`, which asks for a plan and a measurement of the decoders.

## Problem

A merge of `v1.3.2` into the fork, tried in a scratch worktree, stops in 21
conflicts in five files: 9 in `src/gleam/dynamic/decode.gleam`, 5 in
`src/gleam/string.gleam`, 5 in `src/gleam_stdlib.mjs`, and one each in
`test/gleam/string_test.gleam` and `CHANGELOG.md`. The merge has three kinds
of work in it:

- **v1.2.0 rewrote `gleam/dynamic/decode`.** The externals `index`, `int`,
  `float`, `string`, `bit_array`, `list` and `dict`, which the fork implements in
  Gleam for WebAssembly, are gone. In their place are `lookup_field` (gives a
  `Lookup`: `Found`, `Missing`, `InvalidIndex` or `InvalidKey`),
  `key_to_string`, `is_string`, `is_bool`, `is_int`, `is_float`,
  `is_bit_array`, a `decode_list` and a `decode_dict` that take the decoder of
  an item as a callback, and `unsafe_cast_from_dynamic`, an identity
  `Dynamic -> anything` that the decoders of one value call after the `is_x`
  test. On WebAssembly `Dynamic` is a closed sum (`DInt`, `DFloat`, ...,
  `DOther`, in `runtime/dynamic.gleam` of the compiler), not the value itself,
  so `unsafe_cast_from_dynamic` has no implementation there today.
- **v1.3.0 to v1.3.2 changed the slices and the splits of `gleam/string`.**
  `drop_start` now slices by code units, with the new public `code_unit_size`
  and a private `unsafe_code_unit_slice`; `byte_size` is deprecated; `split`
  goes to an external `do_split` (`string:split` on Erlang, `split` on
  JavaScript); `split_once`, `replace` and `split` refuse an empty pattern on
  JavaScript; `pop_grapheme` is faster on JavaScript. The fork changed the
  same functions: `split`, `split_once`, `drop_start`, `byte_size` and
  `pop_grapheme` have a WebAssembly version, and the fork fixed the bug of
  `drop_start` on JavaScript itself (`c583aab`, by slicing UTF-8 bytes), which
  v1.3.0 fixed in another way.
- **The JavaScript of the fork differs from the upstream in two ways.** A
  public Gleam function whose JavaScript external has its own name is
  generated as a reexport, which QuickJS refused when the fork was made
  (`ea1ebe8`), so the fork renamed those externals: `string_pop_grapheme`,
  `string_split_once`, `string_byte_size`, and others. And the FFI returns a
  `BigInt` for an `Int` when the host sets `globalThis.__sgleam_bigint`
  (`cbdfaea`), so it passes ints through `toInt` and compares indices with it.
  Code that the upstream added or rewrote, such as the new `lookup_field`
  (`i === key`), knows neither.

A merge without conflicts is not enough either. `v1.1.0` merges with only the
conflict in `CHANGELOG.md`, but the WebAssembly build fails: v1.1.0 renamed
`is_utf8_loop` to `is_utf8_implementation` in `gleam/bit_array`, and the fork's
`@target(webassembly) fn is_utf8_loop` kept the old name. With that name
fixed, the tests pass: 1577 on WebAssembly, 1590 on Erlang and 1579 on
JavaScript (node), counted in the scratch worktree.

## Options

### How the decoders run on WebAssembly

- **A. Keep the decoders of the fork.** The fork decodes an int, a float, a
  string or a bit array with one call to `dynamic.view` (`scalar`), which
  gives the value typed. The upstream functions `decode_int`, `decode_float`,
  `decode_string`, `decode_bool` and `decode_bit_array` have a Gleam body that
  calls `unsafe_cast_from_dynamic`, so each needs a `@target(webassembly)`
  copy, and the upstream version two copies, `@target(erlang)` and
  `@target(javascript)`. That is ten functions of the upstream changed, in the
  file that each release of the upstream rewrites.
- **B. A builtin that casts a `Dynamic` back: `dynamic_unsafe_cast`.** The
  compiler generates it for the type it returns, as it generates
  `dynamic_cast` for the type it takes: `Int` takes `DInt`, and
  `DUtfCodepoint` as its int, as `decode.int` does on the fork today; `Float`
  takes `DFloat`, `String` takes `DString`, `Bool` takes `DBool`, and
  `BitArray` takes `DBitArray`. Any other type is a compile error that names
  it, and a value of another variant fails with a message, which only a bug of
  the library reaches. `unsafe_cast_from_dynamic` gets
  `@external(webassembly, "builtins", "dynamic_unsafe_cast")`, the externals
  that have no body get a Gleam body for WebAssembly, and the functions of the
  upstream stay as they are. The backend monomorphizes, so the five calls in
  `decode.gleam` have a known type.
- **C. A typed builtin for each decoder**, `dynamic_to_int` and so on, each
  `Dynamic -> Result(T, Nil)`. Five builtins and five copies of the
  functions, as in A.

**B is chosen.** It changes no function of the upstream in `decode.gleam`,
only adds lines to externals and bodies to the ones without one, which is how
the fork already treats `bare_index` and `is_null`. It extends the mechanism
of `dynamic_cast` instead of adding a new one. The cost is a builtin more in
the compiler, and a test `is_int` and a cast in place of one `view`; the
benchmark of the decoders measures it (step 4), and if it is slower, the `is_x`
of WebAssembly can read the variant with a builtin of their own.

### How many merges

- **One merge of `v1.3.2`**: one commit with all 21 conflicts and the silent
  break of `bit_array`.
- **Three merges: `v1.1.0`, `v1.2.0`, then `v1.3.2`.** Each is a final release
  and is tested alone. The first has only the conflict of `CHANGELOG.md` and
  the rename of `is_utf8_loop`; the second the 9 conflicts of `decode.gleam`
  and 2 of the JavaScript, and is the one the benchmark measures; the third
  the 5 of `string.gleam`, 3 of the JavaScript and the one of the tests,
  counted in the scratch worktree with the earlier merges resolved by taking
  the upstream. v1.3.0, v1.3.1 and v1.3.2 go together, as they change the same
  functions of `gleam/string` one after the other.
- **A merge for each of the five tags**: the same as three, with two merges
  more over the same lines.

**Three merges are chosen.** A regression of the tests then points at one
release, and the decoders are measured without the changes of the strings.

## Steps

Each step is a commit, here or in `gleam-stdlib`. A merge commit builds and
passes the tests on the three targets: its fixes go in it, not in a commit
after it.

1. **The baseline**, without a commit. On `b538aa7` and the compiler of
   `sgleam-wasm`: the tests of `gleam-stdlib` on Erlang, JavaScript (node),
   and WebAssembly with the default options, with `string = "js_string"` and
   with `int = "i32"`; the counts of each. The benchmark of
   `benchmark/webassembly`, with `make` and `make checked`, saved in the
   scratchpad.
2. **gleam-stdlib: merge `v1.1.0`.** `CHANGELOG.md` keeps both sides.
   `is_utf8_loop` becomes `is_utf8_implementation`. The new JavaScript of
   `uri.parse` and `uri.merge`, and the Erlang of `is_utf8`, merged without
   conflict, are read for the two rules of the JavaScript of the fork.
3. **gleam: `wasm: add the builtin dynamic_unsafe_cast`.** Its generation in
   `webassembly/dynamic.rs`, next to `dynamic_cast`; its line in the table of
   `externals.rs` and in `builtins-wasm/ABI.md`; a test that casts each of the
   five types to `Dynamic` and back, and a codepoint to an `Int`; a snapshot of
   the error for another type in `tests/errors.rs`. The test prelude of
   `tests.rs` declares it as it declares `dynamic_cast`.
4. **gleam-stdlib: merge `v1.2.0`.** `decode.gleam` takes the upstream, then
   gets for WebAssembly:
   - `unsafe_cast_from_dynamic`: the external of step 3;
   - `lookup_field`: a body over the builtin `dynamic_index`, with
     `Ok(Ok(value))` as `Found`, `Ok(Error(Nil))` as `Missing`, and the errors
     `"Indexable"` and `"Dict"` as `InvalidIndex` and `InvalidKey`;
   - `key_to_string`: a body that gives an int, a float or a string as text,
     and `<` with the `classify` of anything else and `>`, as the Erlang does;
   - `is_string`, `is_bool`, `is_int`, `is_float` and `is_bit_array`: bodies
     over `dynamic.view`, with a codepoint as an int;
   - `decode_list`: a body over the `dynamic_list_items` of the fork, with a
     tuple as a list, as on Erlang;
   - `decode_dict`: a body over the builtin `dynamic_decode_dict`, which calls
     the callback for each entry and stops at the first error;
   - `is_null`: the body of the fork.

   The code of the fork that nothing calls then goes: `Scalar`, `scalar`,
   `bare_index`, `dynamic_index` of `decode.gleam`, and the `dynamic_x` of each
   decoder. In the JavaScript, `lookup_field` compares an index with `toInt`.
   The benchmark of step 1 runs again, `make` and `make checked`, and the
   lines of `decode` go in the message of the merge, before and after.
5. **gleam-stdlib: merge `v1.3.2`.** In `string.gleam`:
   - `drop_start` takes the upstream: `code_unit_size` and
     `unsafe_code_unit_slice` get the bodies `text.size` and `text.slice` for
     WebAssembly, and the fork's `unit_size`, `unsafe_unit_slice` and
     JavaScript `string_byte_slice` go. On WebAssembly a code unit is a byte,
     or a UTF-16 unit with `string = "js_string"`; the doc of `code_unit_size`
     gets a line that says so;
   - `byte_size` keeps the `@deprecated` of the upstream and the WebAssembly
     external of the fork;
   - `split` takes the upstream: `do_split` gets the body `text.split` for
     WebAssembly, and the fork's three `do_split` by target go;
   - `split_once` keeps the fork's structure, as the upstream function is
     public with a JavaScript external of its own name; its JavaScript gets
     the test of the empty pattern of v1.3.2;
   - `pop_grapheme` takes the body of the upstream under the fork's name
     `string_pop_grapheme`.

   The tests of v1.3.2 for an empty pattern run on WebAssembly too, and
   `text.split_once` and `string.replace` of WebAssembly follow them if they
   fail.
6. **gleam: the line of `PENDING.md` goes**, in a commit of its own, with the
   numbers of the benchmark in `What landed` of this plan, which closes.
7. **sgleam: `engine: update gleam-stdlib to v1.3.2`.** `engine/build.rs`
   pins the last commit of `gleam-stdlib`, and `Cargo.lock` the compiler of
   step 3. This waits for the push of the other two, which the user asks for.

## Checks

- After each merge: the tests of `gleam-stdlib` on the three targets as in
  step 1, and `gleam format --check src test`. A count that goes down is
  explained by the tests of the upstream that the merge removed.
- The reexports: the JavaScript that `gleam build --target javascript`
  generates for `gleam-stdlib` has no `export { ... } from` of
  `gleam_stdlib.mjs`.
- `BigInt`: every function of `gleam_stdlib.mjs` that the merges added or
  rewrote, and that takes or gives an `Int`, goes through `toInt` or
  `Number`.
- After step 3: the commands under "Commands" of `AGENTS.md`.
- After step 5: `make -C test/language webassembly`, which takes
  `../gleam-stdlib`, and the tests of sgleam against the local compiler and
  library: `make test-rs`, `make check`, `make test-wasm` and
  `make test-wasm-cli`. `make test-rs` runs the engine of QuickJS, which loads
  the JavaScript of the library.
- At the end, `/code-review medium` and `/simplify` over the commits here and
  in `gleam-stdlib`.

## Open questions

- Option B adds a builtin to the interface of the compiler, which only the
  library calls. The user decides between B and A.
