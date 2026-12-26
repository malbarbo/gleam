<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# An index hook for the values of the host

Status: draft

This is the item "`dynamic_index` of a host object" of `PENDING.md`.

## Problem

`dynamic_index` of `runtime/dynamic.gleam`, which `decode.field`,
`decode.at` and `decode.subfield` reach through `bare_index`, reads a key of
a `DOther` by calling the hook `fields` of its `VTable` and looking the key up
in the dict it gives. For a plain object of the host, `fields` is
`js_fields_with` of `runtime/js.gleam`: it takes `Object.entries` of the
object, converts each value with `js_dynamic_from_with` (a nested object
stays a value of the host, but a list or an array is converted item by item),
and builds a `Dict(Dynamic, Dynamic)`. So reading one key costs the whole
object, and a decoder of `n` fields converts it `n` times.

Measured with `benchmark/webassembly` (best of 3 runs on a loaded machine,
gleam-stdlib `3e15ce6`), a decoder of a record of two fields, `name` and
`age`, takes:

| data | time |
|---|---|
| `dynamic.properties` of 2 entries | 40 ns |
| a JavaScript object of 2 keys | 1.2 us |
| a JavaScript object of 102 keys | 50 us |
| a JavaScript object of 1002 keys | 0.6 ms |

On the JavaScript target, `index` of `gleam_stdlib.mjs` reads the one key.

## Scope

Only the host of `gleam run`, `compiler-core/templates/wasm_host.mjs`,
implements the imports of `gleam:js`, and only a type whose hooks are
`RuntimeType::JsValue` (see `hooked_type`) has a `fields` other than
`dynamic_no_fields`. sgleam runs its programs on wasmtime and WAMR without
`gleam:js`, so this plan does not change sgleam; the line of `PENDING.md`
that says it does is wrong, and this plan corrects it. (Reviewers: check
this against sgleam's `engine/` and `sgleam.ts`.)

The behavior of `dynamic_index` does not change: the same keys are found,
with the same values, and the same errors come out. Only its cost does.

## Options

1. **An `index` hook in the `VTable`**, next to `fields`:
   `index: fn(AnyRef, Dynamic) -> Result(Result(Dynamic, Nil), Nil)`, where
   the outer `Error(Nil)` says that the value cannot be indexed, and
   `dynamic_index` turns it into `"Indexable"` or `"Dict"` by the kind of the
   key, as it does today for a `fields` of `Error(Nil)`. The values of the
   host get `js_index_with`, which reads one property through new imports of
   `gleam:js`; the other types get `dynamic_no_index`. `fields` stays, for
   `decode.dict`, `==` and `hash`.
2. **Replace `fields` with `index` and a `keys` hook**, so that `decode.dict`
   is `keys` and `index`. `==` and `hash` of a plain object compare it as the
   dict of its properties, so they would build the dict anyway. More change
   for no gain.
3. **Cache the dict of `fields`** in the `DOther`. A `Dynamic` is immutable,
   but a JavaScript object is not: the cache would show stale values after
   the host changes the object, which the JavaScript target never does. It
   also keeps the first read at the full cost.

Choice: option 1.

## Design

### The runtime

`runtime/dynamic.gleam`:

- `VTable` gets the field `index`, after `fields`, and its doc says what the
  two levels of `Result` mean.
- `dynamic_other` takes it as a parameter, after `fields`.
- `dynamic_no_index(_value: AnyRef, _key: Dynamic)` gives `Error(Nil)`.
- The `DOther` clause of `dynamic_index` calls `vtable.index(value, key)`:
  `Ok(found)` gives `Ok(found)`, and `Error(Nil)` gives `"Indexable"` for a
  `DInt` key and `"Dict"` for any other, as now.

`runtime/js.gleam`:

- `js_index_with(value, key, string, dict_class, dict, other, to_string)`,
  with the closures of `js_fields_with` and one that converts a `String` to
  the host: when `kind(value, dict_class)` is 10 (a plain object), a
  `DString` key is looked up with the imports below, and any other key gives
  `Ok(Error(Nil))`, as a lookup in the dict of `fields` does today; any other
  kind gives `Error(Nil)`. A found value is read with `js_dynamic_from_with`.
- Two imports of `gleam:js`: `object_has(value, key) -> I32`, which is 1 when
  `key` is an own enumerable string property of `value`, the properties
  `Object.entries` gives; and `object_get(value, key) -> JsValue`.

`wasm_host.mjs` implements them as
`Object.prototype.propertyIsEnumerable.call(value, key) ? 1 : 0` and
`value[key]`, next to `object_entries`, and the comment of `kind` keeps
naming its codes.

### The compiler

`dynamic.rs`: the table of `dynamic_other` gets the closure of
`function_dynamic_index(type_)`, after the one of `fields`, typed
`fn(AnyRef, Dynamic) -> Result(Result(Dynamic, Nil), Nil)`. It is
`function_js_index` for a type hooked as `JsValue`, and `dynamic_no_index`
otherwise, the same split as `function_dynamic_fields`.

`host.rs`: `function_js_index` and `code_js_index`, built as
`function_js_fields` and `code_js_fields` are, with a new
`GeneratedFunction::JsIndex`. The closures are those of
`js_dynamic_from_closures` plus the conversion of `String` to the host. If
the two pairs of functions come out the same but for the runtime function
and the extra param, they share one helper.

### Docs

The doc of `VTable`, and of `js_fields_with`, which now serves only
`decode.dict`, `==` and `hash`. `builtins-wasm/ABI.md` lists only the
variants of `Dynamic`, so it does not change unless it names the hooks
(reviewers: check).

## Tests

A failing test first is not possible for a change of cost alone; the tests
guard that the behavior stays.

- `host_plain_objects` in `tests/host.rs` already covers a found key, a
  missing one and a nested object. Add to it, or to a new test next to it:
  an int key on a plain object (`Ok(Error(Nil))`), a key that is inherited or
  not enumerable (not found, as `Object.entries` does not give it), a value
  that is a JavaScript array (read as a `Dynamic` array), and a class
  instance (`Error("Dict")`, and `Error("Indexable")` with an int key). Each
  new assertion runs first on the code before the change, where it must
  pass, and is seen failing by breaking `js_index_with` on purpose.
- The decoders of `gleam-stdlib` on WebAssembly and
  `make -C test/language webassembly` must pass with the same counts.

## Measurement

`benchmark/webassembly` gets the three lines of a host object (2, 102 and
1002 keys) of the table above, through a `host.mjs` next to `clock.mjs`, in
a commit of their own before the change, so `make compare` shows the change.
The numbers of before and after go in the message of the commit of the
change.

## Steps

1. `benchmark/webassembly`: add the decoders of a host object.
2. The runtime, the host and the compiler, with the tests, in one commit:
   the hook cannot land in parts, as the `VTable` and `dynamic_other` must
   agree with the compiler.
3. `PENDING.md`: delete the item; the same commit closes the plan.
