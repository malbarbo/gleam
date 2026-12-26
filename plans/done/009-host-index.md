<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# An index hook for the values of the host

Status: done, on 2026-12-26, at c66d50290

It was reviewed on 2026-12-26, against 9d33c3ea0 by two subagents. One
reviewed the design and the process against the code and `AGENTS.md`: the
hooks `fields` and `index` became one generated function with an enum
`JsHook`, made first in a refactor, the closure of `String` was kept as the
mechanism `js_dynamic_with` already uses, the new tests, the refactor and
the review got steps of their own, and "Checks" and the details of the
benchmark were added. The other reviewed the semantics and the scope against
the code, sgleam and node: `bare_index` and `index` became `lookup_field`,
the scope names sgleam's `Loaded` and its refusal of unknown imports,
"Semantics" was added with the two cases where the result changes (a
throwing getter of another key, a key with a lone surrogate), and the tests
gained the key `"0"` with an int key, `toString`, `__proto__`, `undefined`,
a getter and a null-prototype object, all checked to pass on the code of
today.

This is the item "`dynamic_index` of a host object" of `PENDING.md`.

## Problem

`dynamic_index` of `runtime/dynamic.gleam`, which `decode.field`,
`decode.optional_field`, `decode.at`, `decode.optionally_at` and
`decode.subfield` reach through `lookup_field` of `decode.gleam`, reads a
key of a `DOther` by calling the hook `fields` of its `VTable` and looking
the key up in the dict it gives. For a plain object of the host, `fields` is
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

On the JavaScript target, `lookup_field` of `gleam_stdlib.mjs` reads the one
key, with `key in data` and `data[key]`. Its rules differ from the ones of
WebAssembly (it finds inherited properties, and an int key `0` finds the
property `"0"`); this plan keeps the rules of WebAssembly and changes only
their cost.

## Scope

Only the host of `gleam run`, `compiler-core/templates/wasm_host.mjs`,
implements the imports of `gleam:js`, and only a type whose hooks are
`RuntimeType::JsValue` (see `hooked_type`) has a `fields` other than
`dynamic_no_fields`. The new hook is generated in the same place as
`fields`, for the same types, so it adds imports of `gleam:js` only to a
module that already imports `kind` and `object_entries`.

sgleam does not run such a module. Its engine (`engine/src/webassembly.rs`,
and `check_program` of `engine/src/webassembly/wamr.rs`) gives a program
only WASI and `env`, and refuses one with any other import before it runs.
`wasm/sgleam.ts` is the build of sgleam itself for Deno, and the
`src/wasm_host.ts` of simplecode, which runs the programs in the browser,
implements `env` and no `gleam:js`. A type without constructors outside the
standard library, such as `Loaded` of `lib/sgleam/internal/system.gleam`, is
hooked as `JsValue` too, so a program that boxes one in a `Dynamic` already
imports `gleam:js` and is refused today; this plan does not change that. So
it does not change sgleam: the line of `PENDING.md` that says it changes the
host interface of sgleam is wrong, and this plan deletes it.

The behavior of `dynamic_index` does not change, but for the two cases of
"Semantics": the same keys are found, with the same values, and the same
errors come out. Only its cost does.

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

- `js_index_with(value, key, string, dict_class, dict, other, key_to_js)`,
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

### Semantics

Kind 10 is an object whose prototype is `Object.prototype` or `null`, so the
only inherited properties are those of `Object.prototype`. For a string key,
`propertyIsEnumerable` is true exactly for an own enumerable string property,
the set `Object.entries` gives, and `value[key]` then reads that own
property. Checked on node, the two give the same answer for: a missing key,
`toString` (inherited), `__proto__` (inherited accessor, not found) and an own
`__proto__` from `JSON.parse` (found, and `value["__proto__"]` reads the own
property), a non-enumerable property, a symbol property (never a string key),
the key `"0"`, a null-prototype object (hence `.call`, as it has no
`propertyIsEnumerable` of its own), and a value that is `undefined` (found,
as `Nil`), `null`, an array or a getter. A key that is not a `DString` is
never found, as today: `dynamic_equal` makes a `DString` equal only to a
`DString`, so the dict of `fields`, whose keys are all `DString`, has no other
key; an int key `0` does not find the property `"0"`.

Two cases change, and are accepted:

- `Object.entries` calls every enumerable getter of the object. Today a
  getter of another key that throws makes the read of any key throw, and a
  getter with an effect runs on each read of any key; after the change only
  the getter of the key read runs, as on the JavaScript target.
- With UTF-8 strings, `fields` converts each key of the host to a `String`,
  and a key with a lone surrogate becomes U+FFFD there, so today the key
  `"\u{FFFD}"` finds the property `"\uD800"`. After the change the key is
  converted to the host instead and does not find it. A `String` of the
  program never holds a lone surrogate, so only a decoder of `"\u{FFFD}"`
  sees it. With JavaScript strings nothing is converted, and both paths
  compare the same strings.

### The compiler

`dynamic.rs`: the table of `dynamic_other` gets the closure of
`function_dynamic_index(type_)`, after the one of `fields`, typed
`fn(AnyRef, Dynamic) -> Result(Result(Dynamic, Nil), Nil)`. It is
`function_js_hook(type_, JsHook::Index)` for a type hooked as `JsValue`, and
`dynamic_no_index` otherwise, the same split as `function_dynamic_fields`.

`host.rs`: the hook `index` of a type hooked as `JsValue` is a generated
function, built as the one of `fields` is (`function_js_fields` and
`code_js_fields`), and `builtins.rs` gives it its name (`_js_index(T)`) and
its params and results (`[ANYREF, Dynamic] -> [result]`). A generated
function per type is needed, as for `fields`: the hook takes the `AnyRef` of
the box of `T`, which only a function that knows `T` unboxes
(`any_ref_box(type_).unbox_value`), and `closure_of` makes a closure of a
function, not of a runtime function with its closures applied.

The two generated functions differ only in the runtime function, the param
of the key, the result, and the last closure, so they are one
function, `code_js_hook(type_, hook)`, where `hook` is an enum `JsHook` of
`host.rs` with `Fields` and `Index`, which gives the name of the runtime
function and its result: it unboxes the value, pushes the key for `Index`,
and calls the runtime function with the closures of
`js_dynamic_from_closures`, and `key_to_js` for `Index`. The variant of
`GeneratedFunction` is then one, `JsHook(JsHook, ValType, TypeKey)`, in place
of `JsFields`, and `function_js_hook(type_, hook)` replaces
`function_js_fields`. Making `JsHook` with only `Fields` is a refactor of
its own, before the change (see "Steps").

The closure of the conversion of `String` to the host is the mechanism the
runtime already has: `js_dynamic_with` takes `string: fn(String) -> JsValue`,
which `dynamic_to_js` makes with `function_conversion(string, ToJs)` and
`closure_of`. The runtime cannot call `js_string` itself, as it copies UTF-8
bytes and is wrong when the strings are JavaScript ones (`string =
"js_string"`), where the conversion is `js_to_string`; only the compiler knows
which. In `js_index_with` this param is `key_to_js`, not `to_string`, the
name of an import of `js.gleam`.

### Docs

The doc of `VTable`, and of `js_fields_with`, which now serves only
`decode.dict`, `==` and `hash`. `builtins-wasm/ABI.md` names `VTable` only
as the field of `DOther` and lists none of its hooks, so it does not change.
`AGENTS.md` names no hook either.

## Tests

A failing test first is not possible for a change of cost alone; the tests
guard that the behavior stays.

- `host_plain_objects` in `tests/host.rs` already covers a found key, a
  missing one and a nested object. Add a new test next to it, `host_index`,
  with the cases of "Semantics" that the hook could get wrong:
  `{ 0: "x" }` gives `Ok(Error(Nil))` for the int key `0` and `Ok(Ok(_))`
  for `"0"` (a hook that converts the key to a string fails it); `toString`
  and `__proto__` give `Ok(Error(Nil))` (a hook that uses `in` or
  `value[key] !== undefined` fails them); a non-enumerable property
  (`Object.defineProperty`) gives `Ok(Error(Nil))`; `{ u: undefined }` gives
  `Ok(Ok(nil))` for `"u"`, which `decode.optional_field` needs; a key whose
  value is a JavaScript array gives a value equal to `cast(#(1, 2))`; a getter
  gives its value; a float key gives `Ok(Error(Nil))`; a null-prototype
  object (`Object.create(null)`) finds its key (a hook that calls
  `value.propertyIsEnumerable` fails it); an own `__proto__` from
  `JSON.parse` is found; and an instance of a class gives `Error("Dict")`,
  and `Error("Indexable")` with an int key. A test with these assertions
  was run on the code of today, under `run_with_host` (UTF-8 and JavaScript
  strings, 64-bit and 32-bit ints), and passed. The
  new assertions land in a commit of their own before the change, as they
  pass on the code of today; in the commit of the change, each is seen
  failing by breaking `js_index_with` on purpose.
- The first case of "Semantics" changes the result, so it gets an assertion
  in the commit of the change, seen failing on the code of before: reading
  `a` of `{ a: 1, get b() { throw new Error("b"); } }` gives `Ok(Ok(_))`.
  The case of the lone surrogate gets none, as no `String` of a test can
  hold one.
- The decoders of `gleam-stdlib` on WebAssembly and
  `make -C test/language webassembly` must pass with the same counts.

## Measurement

`benchmark/webassembly` gets the three lines of a host object (2, 102 and
1002 keys) of the table above, in a commit of their own before the change,
so `make compare` shows the change. A `src/host.mjs` next to `clock.mjs`
makes the object, `object(keys: Int) -> Dynamic` with `name`, `age` and
`keys - 2` other keys, and `dynamics()` of `src/benchmark.gleam` runs
`person` on each, named as its other lines are. `make checked` copies `src`,
so it takes `host.mjs` too. The runs of before and after are `make` and
`make checked`, each saved to a `.tsv` outside the repository and compared
with `make compare`, with the same build of the compiler and the same
`gleam-stdlib`; their numbers go in the message of the commit of the change.

## Steps

Each step is a commit with the prefix `wasm:`, but for the last, which is
`plans: close plan 009`. Before step 1, `plans: start plan 009` sets the
status to `in progress, from <commit>`.

1. `benchmark/webassembly`: add the decoders of a host object. Run `make`
   and `make checked` for the numbers of before.
2. `tests/host.rs`: add the assertions of "Tests", which pass on the code of
   today. The count of the tests of the backend goes up if a new test is
   added.
3. `host.rs`: make `code_js_fields` the `code_js_hook` of `JsHook::Fields`,
   with `GeneratedFunction::JsHook`, a refactor with no change in the output.
4. The runtime, the host and the compiler, in one commit: the hook cannot
   land in parts, as the `VTable` and `dynamic_other` must agree with the
   compiler. The new assertions of step 2 are seen failing by breaking
   `js_index_with` on purpose. The numbers of before and after go in its
   message.
5. `/code-review medium` and `/simplify` over the commits from step 1, each
   fix in a commit of its own.
6. Close the plan: delete the item of `PENDING.md`, add "What landed", set
   the status to done, and move the plan to `plans/done/` with `git mv`, in
   one commit.

## Checks

After each of the steps 2 to 5:

```sh
cargo test -p gleam-core --lib webassembly
cargo fmt --all -- --check
cargo clippy --workspace --all-targets --keep-going
deno fmt --check compiler-core/templates/wasm_host.mjs
deno lint compiler-core/templates/wasm_host.mjs
```

The clippy run shows the warnings of the code of the upstream too; the
check is that the backend has none.

Before closing the plan, with `cargo build -p gleam`:

- `make -C test/language webassembly`, with the same count as before.
- The tests of `gleam-stdlib` (`sgleam-wasm`) on WebAssembly,
  `target/debug/gleam test --target webassembly` in `../gleam-stdlib`, with
  the same count as before.
- `(cd builtins-wasm && cargo test)`, and its `cargo fmt -- --check` and
  `cargo clippy --all-targets`, though the change does not touch it, as
  `AGENTS.md` asks before closing a plan.

## What landed

- `c87154d38`: the benchmark of `decode.field` of a host object.
- `0bac409dd`: the test `host_index`, which passed on the code of before.
- `3d5b3dc2d`: the refactor of the hook `fields` into a generated function
  per hook; the output of the benchmark was byte for byte the same.
- `f33f44f4b`: the hook `index`, with the imports `object_has` and
  `object_get`. A decoder of two fields of a host object takes about 360 ns
  whatever its size, from 1228 ns with 2 keys, 46510 ns with 102 and
  555725 ns with 1002. The throwing getter of another key was seen failing
  on the code of before, and the assertions of `host_index` were seen failing
  by breaking `js_index_with` in five ways.
- `/code-review medium` found nothing. `/simplify` led to `719ca62c0` (the
  docs of `fields`), `88944c0dd` (the name, params and result of a hook once,
  in `TableHook` of `dynamic.rs`, in place of `JsHook`) and `c66d50290` (the
  nesting of `js_index_with`).

Three items of the review went to `PENDING.md`: the three crossings per
field, the `VTable` built on each cast, and the hooks generated per type
where one per representation could do. The names in "Design" are the ones
of the plan; the code has `TableHook`, `dynamic_hook` and `to_js` where it
says `JsHook`, `function_dynamic_index` and the closure of `key_to_js`.
