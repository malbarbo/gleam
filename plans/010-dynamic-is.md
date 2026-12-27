<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The kind of a `Dynamic` without `dynamic_view`

Status: draft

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

- `dynamic_list_items`, `dynamic.classify` and `decode_error`, which call
  `dynamic.view` once per list or per error, not once per item.
- The second switch of `unsafe_cast_from_dynamic`, which a decoder that
  returns the value would need to avoid (a function per kind that gives
  `Result(Int, Nil)`, the shape of the item "decoders" in `PENDING.md`).
  Measure what is left after this plan first.
- `lookup_field` and the allocations of `decode.field`.
- sgleam: its pins of the compiler and of the standard library are updated
  after the push, when the user asks.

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
`DOther` is none of them, as `kind` gives `OtherKind` for every `Reflection`
of it: a value of the host is cast to its variant when it crosses
(`js_dynamic_from_with`), so a number of the host is a `DInt` or a `DFloat`,
never a `DOther`.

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

and the same for the others. `is_string` keeps its two `@target` bodies for
Erlang and JavaScript, and the one for WebAssembly becomes the external;
`is_bit_array` keeps its Erlang external and gets the WebAssembly one.
Where a body is needed for the target that has no external, the body stays
the one of the upstream. `key_to_string` becomes:

```gleam
  case is_int(key), is_float(key), is_string(key) {
    True, _, _ -> int.to_string(unsafe_cast_from_dynamic(key))
    _, True, _ -> float.to_string(unsafe_cast_from_dynamic(key))
    _, _, True -> unsafe_cast_from_dynamic(key)
    _, _, _ -> "<" <> dynamic.classify(key) <> ">"
  }
```

which is the same text, on the path of an error. `Kind` and `kind` are
deleted.

### Semantics

No result changes: each `dynamic_is_*` is true for the variants for which
`kind` gave its `Kind` (`IntKind` for `DInt` and `DUtfCodepoint`), and false
for the others.

## Tests

- In `tests/view.rs`, whose header becomes "`dynamic_view` and
  `dynamic_is_*`, which tell what a `Dynamic` holds", one test that casts one
  value of each variant (an int, a float, a string, a bool, nil, a bit
  array, a codepoint, a tuple, a list, a dict, a record, a function) and
  asserts the five functions on each, the codepoint true for
  `dynamic_is_int` only. It is seen failing with `DUtfCodepoint` taken out
  of `dynamic_is_int`.
- The tests of `decode` of the standard library, on WebAssembly, cover the
  decoders through the externals; their count must not go down.

## Measurement

`make` and `make checked` of `benchmark/webassembly`, three runs each, with
the same build, before (the runtime functions in, the standard library not
yet changed) and after the commit of the standard library. The cases are
`dynamic decode int`, `float`, `string`, `bool`, `bit_array`, `wrong type`,
`list`, `record` and `optional`; the best of three goes in the commit
message of the standard library.

## Steps

1. gleam: `wasm: add dynamic_is_int and the other kind tests to the runtime`,
   the five functions, `RUNTIME`, `ABI.md` and the test.
2. Measure before (the standard library at `3e15ce6`).
3. gleam-stdlib: `Declare the kind tests of decode as WebAssembly builtins`,
   with `Kind` and `kind` out, and the numbers of the measurement.
4. The item of `PENDING.md` keeps only what is left: the second switch of
   the cast, and `lookup_field`.
5. `/code-review medium` and `/simplify` over the commits, the fixes in
   commits of their own, and the plan closed.

## Checks

The ones of `AGENTS.md` for the backend, `make -C test/language webassembly`,
the tests of `builtins-wasm`, and `gleam test --target webassembly` of the
standard library, also on Erlang and JavaScript, as `decode.gleam` changes
for them in form (`gleam test --target erlang` and `--target javascript`).
