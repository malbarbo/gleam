<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The standard library on v1.3.2

Status: done, on 2026-12-26, at c4256a0c2 here and 0c0de56 in `gleam-stdlib`

It was reviewed on 2026-12-25 by three subagents, against 994875486, each with a
trial merge. One did the decoders and option B: it tried the bodies of step 4
in a merge of `v1.2.0` (1577 tests pass on WebAssembly), found that
`is_string` must change, kept `cast` and `dynamic_index`, made step 3
concrete, and added the benchmark of `decode.dict` and `decode.bool`. One did
the strings and the JavaScript: it showed that the compiler no longer writes
reexports, found the four functions that break with `BigInt` and the
`split_once` of WebAssembly that fails the new test, and added a run of sgleam
with and without `-n`. One did the process: it recounted the conflicts,
replaced `int = "i32"`, which does not compile, with the options of sgleam,
found `current_target` in the tests of v1.3.2, set the order of the pushes,
and split the old step 6 so the plan closes as `AGENTS.md` says.

The fork of `gleam-stdlib` (branch `sgleam-wasm`, at `b538aa7`) is on v1.0.5
of the upstream, with 17 commits of its `main` after it and 59 of its own. The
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
  JavaScript); on JavaScript, `split_once` gives `Error(Nil)` and `replace`
  the string unchanged for an empty pattern, and `replace` takes `$` in the
  substitute as it is; `pop_grapheme` is faster on JavaScript. The fork changed the
  same functions: `split`, `split_once`, `drop_start`, `byte_size` and
  `pop_grapheme` have a WebAssembly version, and the fork fixed the bug of
  `drop_start` on JavaScript itself (`c583aab`, by slicing UTF-8 bytes), which
  v1.3.0 fixed in another way.
- **The JavaScript of the fork differs from the upstream in two ways.** When
  the fork was made, a public Gleam function with only a JavaScript external
  was generated as a reexport, which QuickJS refused (`ea1ebe8`), so the fork
  gave such functions a body over a private external: `string_pop_grapheme`,
  `string_split_once`, `string_byte_size`, and others. The compiler of
  `sgleam-wasm` no longer writes a reexport: it writes
  `import { x as name } from "../gleam_stdlib.mjs"` and a local
  `export { name }` (`javascript/import.rs`), whatever the name of `x`. The
  `gleam/string.mjs` of the fork today exports `contains`, `crop` and
  `pop_grapheme` that way, and `gleam/uri.mjs` exports `parse_query` with the
  same name in both places, and sgleam loads them in QuickJS. So the rename
  is no longer needed, and the merge may take the names of the upstream. The
  other way: the FFI returns a `BigInt` for an `Int` when the host sets
  `globalThis.__sgleam_bigint` (`cbdfaea`), so it passes ints through `toInt`,
  takes them with `Number`, and tests an int with `typeof x === "bigint"`.
  sgleam sets it unless it runs with `-n`, so BigInt is its default. Of the
  JavaScript that v1.2.0 and v1.3.2 add or rewrite, four functions break with
  it: `is_int` (`Number.isInteger` of a `BigInt` is false, so `decode.int`
  refuses every int), `key_to_string` (an int key gives `<Int>`),
  `lookup_field` (`i === key`), and `string_unit_slice` (`String.slice`
  throws on a `BigInt`). `length`, which `code_unit_size` calls, has `toInt`
  on the fork already.

A merge without conflicts is not enough either. `v1.1.0` merges with only the
conflict in `CHANGELOG.md`, but the WebAssembly build fails: v1.1.0 renamed
`is_utf8_loop` to `is_utf8_implementation` in `gleam/bit_array`, and the fork's
`@target(webassembly) fn is_utf8_loop` kept the old name. With that name
fixed, the tests pass: 1577 on WebAssembly, 1590 on Erlang and 1579 on
JavaScript (node), counted in the scratch worktree. The rest of v1.1.0 that
merges without a conflict is the Gleam of `uri.parse`, `uri.merge` and
`path_segments`, which runs on WebAssembly over the fork's `codeunit_slice`
and `string.split`, the Erlang fast loop of `is_utf8`, under
`@target(erlang)`, and `is_utf8` in `gleam_stdlib.erl`. Its changes to
`gleam_stdlib.mjs` are on the fork already, from the commits of `main`.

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
  upstream stay as they are, but for `is_string` (step 4). The backend
  monomorphizes, and `function_external` gets the type of each use, so the
  calls in `decode.gleam` have a known type: the five `decode_x` cast to
  their own type, and the sixth, in the Erlang body of `is_string`, to
  `BitArray`, which the WebAssembly build does not reach. v1.2.0 and v1.3.2
  have the same `decode.gleam`.
- **C. A typed builtin for each decoder**, `dynamic_to_int` and so on, each
  `Dynamic -> Result(T, Nil)`. Five builtins and five copies of the
  functions, as in A.

**B is chosen.** It changes one function of the upstream in `decode.gleam`,
`is_string`, and only adds lines to externals and bodies to the ones without
one, which is how the fork already treats `bare_index` and `is_null`. A Gleam
body cannot give a value of a type variable, so a cast with no builtin is not
possible; A and C copy the functions that B leaves alone. It extends the mechanism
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
  counted in the scratch worktree with the earlier merges made with
  `-X theirs`, which takes the upstream only in the conflicts. v1.3.0, v1.3.1
  and v1.3.2 go together, as they change the same functions of `gleam/string`
  one after the other.
- **A merge for each of the five tags**: the same as three, with two merges
  more over the same lines.

**Three merges are chosen.** A regression of the tests then points at one
release, and the decoders are measured without the changes of the strings.

The rule of `AGENTS.md` takes the upstream only from a final release tag, and
names the newest. Its point is no commit of `main`; v1.1.0 and v1.2.0 are
final releases, and the last merge is the newest. The 17 commits of `main`
that the fork already has are all in v1.1.0, so the first merge takes them in
with no conflict but the line of `CHANGELOG.md`.

## Steps

Each step is a commit, here or in `gleam-stdlib`. A merge commit builds and
passes the tests on the three targets: its fixes go in it, not in a commit
after it.

The merges are made in `../gleam-stdlib` itself, on `sgleam-wasm`, as
`benchmark/webassembly` and `make -C test/language webassembly` take the
library from that path. The tests of the library run with the compiler of
this checkout, built with `cargo build -p gleam`:
`target/debug/gleam test --target erlang` (and `javascript`, `webassembly`).
An option of WebAssembly is a line added to `[webassembly]` of its
`gleam.toml` for the run, not committed.

Steps 4 and 5 need the compiler of step 3, so it is pushed first: the CI of
this repository on `sgleam-wasm` (`webassembly.yaml`) runs `test/language`
with the `sgleam-wasm` of `gleam-stdlib`, and fails if the library calls a
builtin that the compiler lacks. The compiler alone breaks nothing, as the
library of today does not call the new builtin. So the pushes, which the
user asks for, go in this order: `gleam`, then `gleam-stdlib`, then sgleam.

1. **The baseline**, with no commit but the one of the benchmark below. On
   `b538aa7` and the compiler of `sgleam-wasm`: the tests of `gleam-stdlib` on Erlang, JavaScript (node),
   and WebAssembly with the default options, with `string = "js_string"` and
   with the options of sgleam (`int_overflow = "fail"`, `call_lines = true`,
   `failure = "exception"`); the counts of each. With `int = "i32"` the tests
   do not compile ("Integer literal out of range"), as plan 003 found, so it
   is left out. The benchmark of `benchmark/webassembly`, with
   `make > v1.0.5.tsv` and `make checked > v1.0.5-checked.tsv`, kept in
   `benchmark/webassembly`, where git ignores `*.tsv`, as a later session
   needs them. The benchmark has lines for `decode.int`, `float`, `string`,
   `bit_array`, `list`, `optional`, a record and a wrong type, but none for
   `decode.dict` and `decode.bool`, whose code v1.2.0 rewrites too; a commit
   `wasm: add decode dict and decode bool to the benchmark` adds them before
   the baseline. The run of the decoders before the merge of `v1.2.0` is
   made again with the compiler of step 3, so that before and after differ
   only in the library.
2. **gleam-stdlib: merge `v1.1.0`.** `CHANGELOG.md` takes the upstream: the
   one line the fork added, the `string.trim` of `b538aa7`, is a cherry-pick
   that v1.1.0 already lists. `gleam.toml` merges with no conflict, to the
   version of the tag and the `[webassembly]` of the fork; its `gleam`
   requirement stays `>= 1.14.0` up to v1.3.2.
   `is_utf8_loop` becomes `is_utf8_implementation`. v1.1.0 brings no
   JavaScript that the fork lacks, so the rules of the JavaScript of the fork
   have nothing to check here.
3. **gleam: `wasm: add the builtin dynamic_unsafe_cast`.** The five casts are
   Gleam functions of `runtime/dynamic.gleam`, such as `dynamic_to_int`, a
   `case` on the variant with a `panic as` for the others; `webassembly/dynamic.rs`
   only picks one by the return type, as `dynamic_cast_plan` picks
   `dynamic_int` and the others with `function_runtime`, and reports another
   type with `record_error`, as `TypeTooLarge` is reported. Its line in the
   table of `externals.rs`, a variant of `Implementation` next to
   `DynamicCast`, whose check in `validate_builtin` is `fn(Dynamic) -> a`;
   its line in `builtins-wasm/ABI.md`; a test that casts each of the
   five types to `Dynamic` and back, and a codepoint to an `Int`; a snapshot of
   the error for another type in `tests/errors.rs`. The test prelude of
   `tests.rs` declares it as it declares `dynamic_cast`.
4. **gleam-stdlib: merge `v1.2.0`.** `decode.gleam` takes the upstream, then
   gets for WebAssembly:
   - `unsafe_cast_from_dynamic`: the external of step 3;
   - `lookup_field`: a body over the builtin `dynamic_index`, with
     `Ok(Ok(value))` as `Found`, `Ok(Error(Nil))` as `Missing`, and the errors
     `"Indexable"` and `"Dict"` as `InvalidIndex` and `InvalidKey`;
   - `key_to_string`: a body that casts the key with the fork's `cast` and
     gives an int (a codepoint too) with `int.to_string`, a float with
     `float.to_string` (`float_to_binary(_, [short])`, as the Erlang does), a
     string as it is, and `<` with the `classify` of anything else and `>`;
   - `is_bool`, `is_int`, `is_float` and `is_bit_array`: bodies over
     `dynamic.view`, through one private helper that gives the kind of the
     value, with a codepoint as an int;
   - `is_string`: its Gleam body is the Erlang one, which on WebAssembly
     would take a UTF-8 `DBitArray` as a string and refuse a `DString`, and a
     WebAssembly external can only name a builtin. So it is split in three by
     `@target`: the JavaScript external, the Erlang body, and the WebAssembly
     body over the helper. `import gleam/bit_array` then gets
     `@target(erlang)`, as on the fork today;
   - `decode_list`: a body over the `dynamic_list_items` of the fork, with a
     tuple as a list, as on Erlang, and the fork's `decode_list_items` with
     the new `prefix_errors(int.to_string(index), errors)`;
   - `decode_dict`: a body that calls the fork's external of
     `dynamic_decode_dict`, renamed, as upstream `decode_dict` now takes the
     callback, and folds the entries with `dict.fold`, which calls the
     callback until the first error and keeps that state, as
     `decode_gleam_dict` of the JavaScript does. The order of the entries is
     the one of the dict, so with two bad entries the error may name another
     key than on Erlang;
   - `is_null`: the body of the fork.

   The body of an external is analysed on every target, so `int`, `float`
   and `string` are imported without `@target`, as they are on the fork today
   (an import with `@target(webassembly)` fails the Erlang build). The fork's
   `cast` stays, which upstream no longer has, and so does the declaration
   of the builtin `dynamic_index`. The code of the fork that nothing calls
   then goes: `Scalar`, `scalar`, `bare_index`, and the `dynamic_x` of each
   decoder; `push_path`, `fold_dict` and `path_segment_to_string` go with the
   upstream. In the JavaScript, `lookup_field` compares an index with `toInt`,
   `is_int` tests `USE_BIGINT ? typeof data === "bigint" :
   Number.isInteger(data)`, as the fork's `int` did, and `key_to_string`
   gives a `bigint` key with `String`.
   The benchmark of step 1 runs again, `make` and `make checked`, and
   `make compare` of the two runs goes in the message of the merge, for the
   lines of `decode`.

   These bodies were tried in a scratch merge of `v1.2.0`, with a cast of
   `dynamic.view` in each `decode_x` standing in for step 3: the WebAssembly
   build has no warning and its 1577 tests pass.
5. **gleam-stdlib: merge `v1.3.2`.** In `string.gleam`:
   - `drop_start` takes the upstream: `code_unit_size` and
     `unsafe_code_unit_slice` get the bodies `text.size` and `text.slice` for
     WebAssembly, and the fork's `unit_size`, `unsafe_unit_slice` and
     JavaScript `string_byte_slice` go. The upstream `string_unit_slice` that
     takes its place gets `Number` on its index and length, for `BigInt`. On
     WebAssembly a code unit is a byte, or a UTF-16 unit with
     `string = "js_string"` (`text.size` is the builtin
     `string_codeunit_size`, the `length` of `wasm:js-string` there); the doc
     of `code_unit_size` gets a line that says so;
   - `byte_size` keeps the `@deprecated` of the upstream and the WebAssembly
     external of the fork;
   - `split` takes the upstream: `do_split` gets a WebAssembly body
     `text.split(string, substring)` that ignores its third parameter, the
     `SplitDirection` that `string:split` takes on Erlang, and the fork's
     three `do_split` by target go. The upstream `split` turns an empty
     pattern into `to_graphemes` before `do_split`, on every target;
   - `split_once` keeps the fork's structure: the body of the upstream
     function is the Erlang one, over `erl_split_once` (the new name of
     `erl_split`), which has no WebAssembly version. The JavaScript takes the
     upstream `split_once`, with its test of the empty pattern, and the
     fork's private external names it in place of `string_split_once`, so the
     file differs less from the upstream. `text.split_once` gets a case that
     gives `Error(Nil)` for an empty pattern: today it gives
     `Ok(#("", string))`, and the new `split_once_empty_separator_test`
     fails on WebAssembly (seen in a scratch run). Its other caller,
     `percent.gleam`, splits on `"="`;
   - `pop_grapheme` takes the JavaScript of the upstream under its name
     `pop_grapheme`, which the fork's external then names. It calls
     `Intl.Segmenter(...).segment(s).containing(0)`, which the fork's
     `intl-polyfill.mjs` has for QuickJS.

   `replace` and `string_tree.replace` need nothing on WebAssembly:
   `text.replace` gives the string for an empty pattern, and does not read
   `$` in the substitute (the new tests pass in a scratch run). On
   JavaScript, `string_replace` merges from the upstream with no conflict.

   v1.3.2 adds to `test/gleam_stdlib_test.gleam` a type `Target` and a
   `current_target`, with `@target(erlang)` and `@target(javascript)` only,
   which `string_test.gleam` imports for five tests of `code_unit_size`
   (`"字"` is 3 units on Erlang and 1 on JavaScript). Without a WebAssembly
   `current_target` the tests do not compile on WebAssembly. `Target` gets a
   variant `WebAssembly`, with `@target(webassembly) pub const
   current_target = WebAssembly`, and each of the five tests a branch
   `WebAssembly -> wasm_units(utf8: 3, utf16: 1)`, with the numbers of
   Erlang and JavaScript. Its answer depends on `string`, which no `@target`
   sees, so the helper `wasm_units` of `string_test.gleam` reads it at run
   time: `"é"` is 2 units in UTF-8 and 1 in UTF-16. The tests then pass with
   both values of `string`. The vendored `test/gleeunit*` of the fork are not
   changed by the upstream.
6. **The reviews**: `/code-review medium` and `/simplify` over the commits of
   steps 1 to 5, here and in `gleam-stdlib`, with their fixes in commits of
   their own.
7. **sgleam: `engine: update gleam-stdlib to v1.3.2`.** `engine/build.rs`
   pins the last commit of `gleam-stdlib`, and `Cargo.lock` the last commit
   of `sgleam-wasm` here, which has step 3. It runs the checks of sgleam's
   `AGENTS.md` for the end of a plan: `make check`, `make test`, and
   `cargo test -- --ignored`, and `make check-wamr` and `make test-wamr` with
   `WAMR_DIR`, as the library is WebAssembly code that WAMR runs. This waits
   for the push of the other two, which the user asks for.
8. **gleam: `plans: close plan 008`.** As `AGENTS.md` says, one commit sets
   the status to done, adds `What landed` with the counts of the tests and
   the `make compare` of the decoders, deletes the line of `PENDING.md`, and
   moves the plan to `plans/done/` with `git mv`. If the user has not asked
   for the pushes yet, step 7 is not done and its line goes to `PENDING.md`
   in this commit.

## Checks

- After each merge: the tests of `gleam-stdlib` on the three targets as in
  step 1, and `target/debug/gleam format --check src test`. A count that goes
  down is explained by the tests of the upstream that the merge removed. On
  `b538aa7` the format check already fails on `src/gleam/list.gleam`, an
  upstream guard that the formatter of the fork puts on one line; the check
  is that no other file fails, as a fix of upstream code would conflict in
  each merge. The CI of the fork of `gleam-stdlib` runs only on `main`, so
  these local runs are the only ones.
- The reexports need no check of their own: the compiler never writes
  `export { ... } from`, so a search for it proves nothing. That QuickJS
  loads the new `import` and `export { name }` is checked by sgleam's
  `make test-rs` below.
- `BigInt`: every function of `gleam_stdlib.mjs` that the merges added or
  rewrote is read: an `Int` it gives goes through `toInt`, an `Int` it takes
  goes through `Number` before a JavaScript API, and a test for an int
  accepts a `bigint`. No run covers this in the library: `gleam test` never
  sets `__sgleam_bigint`, and `sgleam test` runs a student's file, not the
  library's tests. So after step 5, with sgleam built as below, a scratch
  file of the scratchpad runs with `sgleam run` and `sgleam run -n` and
  gives the same output in both: `decode.int`, `decode.at` with an int
  index on a list, once found and once with a value of the wrong type (the
  `"0"` in the path of the error comes from `key_to_string`),
  `drop_start` and `code_unit_size` of a non-ASCII string, `split`,
  `split_once` and `replace` with an empty pattern, and `pop_grapheme`.
- After step 3: the commands under "Commands" of `AGENTS.md`.
- After step 5: `make -C test/language webassembly`, which takes
  `../gleam-stdlib`, the tests of `builtins-wasm`, and the tests of sgleam
  against the local compiler and library: `make test-rs`, `make check`,
  `make test-wasm` and `make test-wasm-cli`. `make test-rs` runs the engine
  of QuickJS, which loads the JavaScript of the library. sgleam takes both
  from GitHub, so the run overrides them with no commit: a `[patch]` of
  `https://github.com/malbarbo/gleam.git` in its `Cargo.toml` to the local
  `gleam-core`, `gleam-format` and `src-span`, and the hash of the last
  commit of `gleam-stdlib` in `engine/build.rs`, fetched from
  `../gleam-stdlib` into the clone that `build.rs` keeps under `OUT_DIR`,
  which has only what GitHub has. Both are undone after the run.
- The corpus of `../gleam-libs`, with its own command, before step 2 and
  after step 5: a package that passed before and fails after is a
  regression of the merges.
- The size of the programs of `test/language`, before step 3 and after step
  5, as plan 003 did: the casts of option B replace one `view` in each
  decoder.

## Open questions

- Option B adds a builtin to the interface of the compiler, which only the
  library calls. Decided on 2026-12-26: B.
- `is_string` on WebAssembly: the plan splits it in three by `@target`
  (step 4), which changes one upstream function. The other way is a builtin
  `dynamic_is_string`, a one-line `@external` that leaves the function as it
  is, at the cost of a second builtin. Decided on 2026-12-26: the split.
- `current_target` on WebAssembly (step 5). `Erlang` there would be wrong
  with `string = "js_string"`, and the five tests would fail in that run.
  Decided on 2026-12-26: a variant `WebAssembly`, and the five upstream tests
  change, as step 5 says.
- The names of the JavaScript (step 5): the plan takes the names of the
  upstream, `split_once` and `pop_grapheme`, in what the merge touches, as the
  compiler no longer writes the reexports that `ea1ebe8` avoided. The other
  way keeps the fork's names, `string_split_once` and `string_pop_grapheme`,
  which costs a conflict in each merge. Decided on 2026-12-26: the names of
  the upstream.
- Three merges take `v1.1.0` and `v1.2.0`, which are final releases but not
  the newest, which `AGENTS.md` names. The plan reads the rule as "no commit
  of `main`". Decided on 2026-12-26: the three merges.
- The corpus of `../gleam-libs`, which points `gleam_stdlib` to
  `../gleam-stdlib` and runs many packages on WebAssembly, would test the new
  decoders on real code, before step 2 and after step 5. It is the user's,
  and a run rewrites the `gleam.toml` of its clones and its logs. Decided on
  2026-12-26: it runs, before step 2 and after step 5 (see "Checks").

## What landed

Steps 1 to 6 and 8, from cc94581d3. Here: `8364569e7` (the benchmark lines),
`86d95919c` (the builtin `dynamic_unsafe_cast`) and `c4256a0c2` (a fix of the
review). In `gleam-stdlib`: the merges `36b262d` (v1.1.0), `fd75293` (v1.2.0)
and `24eff24` (v1.3.2), and `e550323` and `0c0de56` from the reviews.

The tests of `gleam-stdlib`:

| | Erlang | JavaScript | WebAssembly (each of the three runs) |
|---|---|---|---|
| `b538aa7`, the baseline | 1578 | 1567 | 1565 |
| v1.1.0 | 1590 | 1579 | 1577 |
| v1.2.0 | 1591 | 1580 | 1578 |
| v1.3.2 and the reviews | 1598 | 1587 | 1585 |

On v1.2.0 the runs with `js_string` and with the options of sgleam were made
before the test of `InvalidIndex` was added, with 1577. The format check
failed only on the upstream `src/gleam/list.gleam` at each step, as on the
baseline. At the end, `cargo test -p gleam-core` (4376), `make -C
test/language webassembly` (497) and the tests of `builtins-wasm` (14) pass.
The 45 programs of `test/language` have 371605 bytes before step 3 and after
step 5: they do not decode.

The corpus of `../gleam-libs`, 289 packages, gave each the same exit code
before and after (128 pass, 156 fail, 3 crash, 2 time out). Only `yumemi`
changed its summary, from 5 to 16 failures: its tests that run node over an
old JavaScript build of the clone, from which the change of version made
`remove_extra_packages` delete `gleam_stdlib` on every target. After a
`gleam build --target javascript` there, the same 5 tests fail as before.

sgleam, against this compiler and library: `make test-rs` (523), `make
check`, `make test-wasm` (50) and `make test-wasm-cli` (205, 1 ignored). The
scratch file of "Checks" gave the same output with `sgleam run` and `sgleam
run -n`, the one of `gleam run --target javascript`; WebAssembly differs only
in `code_unit_size`, which counts bytes there.

Not measured: the benchmark of the decoders. The runs made during the work
had a load average of 17 to 46 from other jobs, with lines that do not touch
the decoders changing by 0.43 to 1.9 times, so they were dropped. It goes to
`PENDING.md`, with step 7.

Decided during the work:

- `decode.gleam` imports no `string`; the kind of a value is a private `Kind`
  over `dynamic.view`.
- The third parameter of `do_split` is `_direction`, with a comment.
- `bit_array.complete_base64` calls `code_unit_size`, not the deprecated
  `byte_size`, whose JavaScript keeps the upstream name `byte_size`.
- A test, `at_index_of_a_value_that_cannot_be_indexed_test`, tells
  `InvalidIndex` from `InvalidKey`: swapping them failed no test before.
- The JavaScript of `key_to_string` and `lookup_field` calls `is_int`, and
  `wasm_units` asks `text.codepoint_size`, not the function under test.

`/code-review medium` found nothing. `/simplify` gave the three commits of
the reviews. Kept: the `case` of each `dynamic_to_*` (no runtime module uses
`let assert` yet), the error `UnsupportedUnsafeCast` (it comes per
instantiation, with a Gleam type), the two mappings of types in `dynamic.rs`,
which go in opposite directions, and `Kind` next to `dynamic_list_items`.
