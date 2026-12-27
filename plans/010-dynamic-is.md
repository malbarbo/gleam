<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The kind of a `Dynamic` without `dynamic_view`

Status: reviewed

It was reviewed on 2026-12-26, against a7ae9e1f0, by two subagents. One
reviewed the design and the process against the code and `AGENTS.md`, and
tried the change of the standard library on a scratch copy with the five
functions in a scratch build of the compiler: the import of `bit_array` was
found to need its `@target(erlang)` taken out, the test of `tests/view.rs`
got a break per function and the count, the measurement became five runs a
side with the real names of the lines, and the steps gained the start and
the close of the plan, the push order and the checks of each step. The other
reviewed the semantics and the scope against the runtime, the host and
sgleam: the reason why a `DOther` is none of the five became the structural
one, the functions of `decode.gleam` take the shape of the upstream v1.3.2
(no bodies, and `is_string` one function again), `reflect.view` joined the
list of what is out, and the test of a codepoint used as a key was added to
the standard library. The two choices they left open were decided by the
author of the plan: `is_string` takes the shape of the upstream, as the
smaller difference from it, and the test of the codepoint key is added, as
the fork already has tests of its own for WebAssembly next to it.

This is the item "The cost of the decoders on WebAssembly" of `PENDING.md`,
in the part that a `dynamic_kind` could save.

## Problem

The decoders of one value of `gleam/dynamic/decode` in the fork of the
standard library, `decode.int`, `decode.float`, `decode.string`,
`decode.bool` and `decode.bit_array`, ask for the kind of the value with
`kind`, a private function of `decode.gleam` that calls `dynamic.view` with
13 closures, one per variant of `Dynamic`, and compares the `Kind` it gets.
`dynamic_view` of `runtime/dynamic.gleam` switches on the variant and calls
one closure through a `call_ref`; the decoder then casts the value with
`unsafe_cast_from_dynamic`, which switches on the variant again.

`decode.run` of an int takes about 6 ns with `decode.int` and 1.8 ns with
`decode.dynamic`, which does nothing to the value, so asking the kind is
about 4 ns of each value, or about 40% of `decode.list` of 1000 ints
(`PENDING.md`, measured before plan 009). On Erlang and JavaScript the same
functions are externals: `erlang:is_integer` and `is_int` of
`gleam_stdlib.mjs`.

## Scope

In:

- Five functions of the runtime, `dynamic_is_int`, `dynamic_is_float`,
  `dynamic_is_string`, `dynamic_is_bool` and `dynamic_is_bit_array`, in the
  table `RUNTIME` of `externals.rs`, with a line in `builtins-wasm/ABI.md`.
- `is_int`, `is_float`, `is_string`, `is_bool` and `is_bit_array` of
  `decode.gleam` (fork `gleam-stdlib`, branch `sgleam-wasm`) declare them as
  their `webassembly` external; `kind` and `Kind` go away, and
  `key_to_string` asks with the same functions.

Out:

- `dynamic_list_items` and `dynamic.classify` (which `decode_error` calls),
  which call `dynamic.view` once per list or per error, not once per item,
  and `reflect.view` of `gleam/wasm/reflect.gleam`, which is not a decoder.
  These are the only other calls of `dynamic.view` in `src/`.
- The second switch of `unsafe_cast_from_dynamic`, which a decoder that
  returns the value would need to avoid (a function per kind that gives
  `Result(Int, Nil)`, the shape of the item "decoders" in `PENDING.md`).
  Measure what is left after this plan first.
- `lookup_field` and the allocations of `decode.field`.
- sgleam: its pins of the compiler (`Cargo.lock`) and of the standard
  library (`engine/build.rs`, now `3e15ce6`) are updated after the push,
  when the user asks. Nothing in sgleam names `kind`, `dynamic_view` or a
  `dynamic_is_*`. The compiler pin has to reach step 1 no later than the
  standard library pin reaches step 3, since a compiler without the five
  names refuses the new externals; for the same reason gleam is pushed
  before gleam-stdlib, as the CI of `sgleam-wasm` checks out the branch
  `sgleam-wasm` of the standard library.

## Options

1. **One `dynamic_kind` that gives an `Int`**, which `decode.gleam` maps to
   its `Kind`. One name in the table, but a code of numbers shared by the
   runtime and the standard library with nothing to check it, and a
   `case` on the code in each decoder.
2. **Five `dynamic_is_*` that give a `Bool`**, each the `webassembly`
   external of the function of `decode.gleam` that already has the
   externals of Erlang and JavaScript. Five names in the table, but each
   decoder has the same shape on the three targets, and `Kind` goes away.
3. **Make `dynamic.view` cheaper** in the compiler, by specializing a call
   whose closures are constant. General, but a new pass for one call site,
   against the design rule of extending what exists.

Chosen: 2. It extends the mechanism the file already uses for the other
targets, has no shared code of numbers, and makes the decoder one call that
the engine can inline.

## Design

### The runtime

In `runtime/dynamic.gleam`, next to `dynamic_view`:

```gleam
/// Whether `data` is an `Int` for `decode.int`, which a codepoint also is,
/// as on Erlang.
pub fn dynamic_is_int(data: Dynamic) -> Bool {
  case data {
    DInt(_) | DUtfCodepoint(_) -> True
    _ -> False
  }
}
```

and `dynamic_is_float` (`DFloat`), `dynamic_is_string` (`DString`),
`dynamic_is_bool` (`DBool`) and `dynamic_is_bit_array` (`DBitArray`). A
`DOther` is none of them, and this needs no look at what it holds:
`dynamic_view` of a `DOther` calls only `record`, `function` or `external`,
whatever its `view` gives, and `kind` maps the three to `OtherKind`. Nor
does a `DOther` hold a value that Erlang would call an int, a float, a
string, a boolean or a bitstring: `casts_to_other` of `dynamic.rs` keeps
ints, codepoints, floats, strings, booleans and `Nil` out of it, a
`BitArray`, a `Dict` and a `StringTree` go to `DBitArray`, `DDict` and
`DString`, and `js_dynamic_from_with` of `runtime/js.gleam` reads a number
of the host as a `DInt` or a `DFloat`, a string as a `DString`, a boolean as
a `DBool` and a `BitArray` as a `DBitArray`. A value of an external type of
WebAssembly, such as `I32`, is a `DOther` whose `view` is `RExternal`, as
now. The configurations of `Int` (I32, I64), `Float` (F32, F64) and
`String` (`StringType::Js`) change how the value inside the variant is
represented, not which variant `dynamic_cast` picks, so the five functions
are the same for all of them.

The names go in `RUNTIME` of `externals.rs`, sorted, and in the table of
`ABI.md` as one line: "`dynamic_is_int` / `dynamic_is_float` /
`dynamic_is_string` / `dynamic_is_bool` / `dynamic_is_bit_array` | whether
the value is of the kind, a codepoint being an int, as `is_integer` of
Erlang".

### The standard library

```gleam
@external(erlang, "erlang", "is_integer")
@external(javascript, "../../gleam_stdlib.mjs", "is_int")
@external(webassembly, "builtins", "dynamic_is_int")
fn is_int(data: Dynamic) -> Bool
```

and the same for the others. `is_int`, `is_float`, `is_bool` and
`is_bit_array` lose their bodies, as in the upstream (v1.3.2), where they
have none: `is_bit_array` gets no JavaScript external, as in the upstream,
since on JavaScript `decode_bit_array` is an external and does not call it.
`is_string` goes back to the one function of the upstream, the JavaScript
external over the Erlang body, with the WebAssembly external added, in place
of its three `@target` functions. Its body now type-checks on every target,
so `import gleam/bit_array` loses its `@target(erlang)`, as in the upstream.
This shape was tried on a scratch copy of the standard library, with the five
functions in a scratch build of the compiler: it compiles with no warning of
`decode.gleam` and its tests pass on Erlang, JavaScript and WebAssembly; a
bodyless `is_bit_array` with no JavaScript external compiles on JavaScript.
`key_to_string` keeps its Erlang and JavaScript
externals, and its body, used on WebAssembly only, becomes:

```gleam
  case is_int(key), is_float(key), is_string(key) {
    True, _, _ -> int.to_string(unsafe_cast_from_dynamic(key))
    _, True, _ -> float.to_string(unsafe_cast_from_dynamic(key))
    _, _, True -> unsafe_cast_from_dynamic(key)
    _, _, _ -> "<" <> dynamic.classify(key) <> ">"
  }
```

which is the same text, on the path of an error: the three kinds exclude
each other, so the order of the arms does not matter, and a codepoint key
still takes the first arm, where `dynamic_to_int` gives its value.
`Kind` and `kind` are deleted.

### Semantics

No result changes: each `dynamic_is_*` is true for the variants for which
`kind` gave its `Kind` (`IntKind` for `DInt` and `DUtfCodepoint`), and false
for the others.

## Tests

- In `tests/view.rs`, whose header becomes "`dynamic_view` and
  `dynamic_is_*`, which tell what a `Dynamic` holds", one test that casts one
  value of each variant (an int, a float, a string, a bool, nil, a bit
  array, a codepoint, a tuple, a list, a dict, a record, a function, and a
  value of an external type, such as `I32` of `view_of_functions_and_externals`,
  which covers the three kinds of `Reflection` of a `DOther`) and
  asserts the five functions on each, the codepoint true for
  `dynamic_is_int` only. The test module declares the five as externals of
  `"builtins"`, `fn(Dynamic) -> Bool`, next to `cast` of the module
  `dynamic` of `tests.rs`, and runs through `assert_views`. The test lands
  with the functions, so failing before them proves nothing; it is seen
  failing once per break: `DUtfCodepoint` taken out of `dynamic_is_int`, and
  the `_ -> False` of each of the five made `_ -> True`. The count of the
  tests of the backend goes up by one. The existing
  `the_abi_lists_the_functions` of `externals.rs` fails if `RUNTIME` and the
  line of `ABI.md` do not name the same five.
- The tests of `decode` of the standard library, on WebAssembly, cover the
  decoders through the externals; their count must not go down.
  `test/gleam/dynamic/decode_test.gleam` has an ok and an error test for
  each of the five decoders (the wrong kind is an int or a string), which
  catch an external declared with the wrong name, and
  `decode_of_a_codepoint_test` of `test/gleam/dynamic_test.gleam` decodes a
  codepoint as an int. No test reads a codepoint as a key, the one path of
  `key_to_string` that `kind` treated apart: add
  `decode_error_with_a_codepoint_key_test` to `test/gleam/dynamic_test.gleam`,
  next to `decode_of_a_codepoint_test` and with its `@target(webassembly)`,
  that decodes `dynamic.properties([#(cast(codepoint), dynamic.int(1))])`
  with `decode.dict(decode.int, decode.string)` and asserts the path
  `["97"]`. It passes before and after; it is seen failing with
  `DUtfCodepoint` taken out of `dynamic_is_int`. A value of the host
  reaches the decoders only under `node`, and is a `DOther` like a record,
  so the test of `tests/view.rs` covers it.

## Measurement

`make` and `make checked` of `benchmark/webassembly`, with the compiler of
step 1 for both sides, before (`../gleam-stdlib` at `3e15ce6`, which the
benchmark takes through its `gleam.toml`) and after (the change of step 3 in
the working copy of the standard library). The run of the whole benchmark
varies by about 19% from one run to the next, which is as large as the gain
expected on the lines where the kind is a small part, such as a record or a
dict, so each side gets five runs of `make` and five of `make checked`,
each saved to a `.tsv` outside the repository; the minimum of each line
over the five goes to one `.tsv` per side, and the two sides are compared
with `make compare`. The cases are the lines `dynamic decode int`,
`dynamic decode float`, `dynamic decode string`, `dynamic decode bool`,
`dynamic decode bit_array`, `dynamic decode wrong type`,
`dynamic decode wrong type array`, `dynamic decode list`,
`dynamic decode dict`, `dynamic decode optional`, `dynamic decode record`
and `dynamic decode host record 2`; `dynamic cast list of records` goes
through `key_to_string` of a list, which now asks three functions in place
of one view, and is watched for a loss. A line outside these that moves by
less than 20% is noise. The best of five of each case, before and after,
for `make` and `make checked`, goes in the commit message of the standard
library.

## Steps

The steps of gleam are commits with the prefix `wasm:`, but for the ones of
the plan; the commit of gleam-stdlib has no prefix, as the subjects of that
branch have none. Before step 1, `plans: start plan 010` sets the status to
`in progress, from <commit>`, and the counts of the tests of gleam-stdlib on
the three targets and of `make -C test/language webassembly` are taken with
`cargo build -p gleam` of that commit, for the comparison of "Checks".

1. gleam: `wasm: add dynamic_is_int and the other kind tests to the runtime`,
   the five functions, `RUNTIME`, `ABI.md` and the test of `tests/view.rs`,
   seen failing as "Tests" says. The compiler must know the five names before
   the standard library declares them, as a `"builtins"` name it does not
   know is an error, so this step comes first.
2. Measure before, as "Measurement" says, with the build of step 1 and the
   standard library at `3e15ce6`.
3. gleam-stdlib: `Declare the kind tests of decode as WebAssembly builtins`,
   with `Kind` and `kind` out, `is_string` and the import of `bit_array` in
   the shape of the upstream, the test of the codepoint key, and the numbers
   of the measurement of before and after in its message.
4. `/code-review medium` and `/simplify` over the commits of both
   repositories from the start, each fix in a commit of its own.
5. `plans: close plan 010`: the item of `PENDING.md` keeps only what is left
   (the second switch of the cast, and `lookup_field` with the allocations
   of `decode.field`), with the measured numbers of after in place of the
   ones of before and without "which a `dynamic_kind` could save"; "What
   landed" is added, the status set to done, and the plan moved to
   `plans/done/` with `git mv`, in one commit.

Nothing is pushed until the user asks; when it is, gleam goes before
gleam-stdlib, as "Scope" says.

## Checks

After step 1 and after each fix of step 4 in gleam:

```sh
cargo test -p gleam-core --lib webassembly
cargo fmt --all -- --check
cargo clippy --workspace --all-targets --keep-going
```

The clippy run shows the warnings of the code of the upstream too; the
check is that the backend has none.

After step 3 and after each fix of step 4 in gleam-stdlib, with
`cargo build -p gleam`, in `../gleam-stdlib`:
`../gleam/target/debug/gleam test --target webassembly`, `--target erlang`
and `--target javascript`, as `decode.gleam` changes for the three in form,
each with the count of before plus the new test on the targets that run it,
and `../gleam/target/debug/gleam format --check src test`.

Before closing the plan: `make -C test/language webassembly`, with the same
count as before, and `(cd builtins-wasm && cargo test)`, with its
`cargo fmt -- --check` and `cargo clippy --all-targets`, though the change
does not touch it, as `AGENTS.md` asks before closing a plan.
