<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Imports of the environment and the `memory` module

Status: done, 2026-11-06, last commit 99f0a522b

Until 2026-12-12 this plan was `WASM_IMPORTS.md`, outside git and in
Portuguese. This is a shorter text with the same decisions.

## Problem

An `@external(webassembly, module, name)` had two meanings: a builtin, when
the module was `"builtins"`, and otherwise a function of the JavaScript host,
whose values cross as `externref` with the representation of the JavaScript
target. So a library outside the standard library could not import a function
of WASI, or one that the environment provides: the import of
`wasi_snapshot_preview1.proc_exit` came out with conversions of JavaScript,
which wasmtime does not instantiate.

## Design

### The name of the module decides the path

| Module | Path |
|---|---|
| `"builtins"` | a builtin, only for the standard library and the runtime |
| ends in `.mjs` or `.js` | a JavaScript module |
| a plain name, `[A-Za-z_][A-Za-z0-9_]*` | an import of the environment |
| any other | a compile error |

The error covers names that a user of the JavaScript target writes by habit,
such as `"./ffi.ts"`, `"node:fs"` and `"lodash"`, which would otherwise fail
only at instantiation. It also covers `.wasm`, reserved for importing a wasm
module. `gleam:js`, the module of the conversions, is for the runtime only.

### The types of an import of the environment

| Gleam type | Param | Result |
|---|---|---|
| `I32`, `I64`, `F32`, `F64` | the wasm value | the wasm value |
| `Int` | `i64`, or `i32` with 32 bit ints | the same |
| `Float` | `f64`, or `f32` with 32 bit floats | the same |
| `Bool` | `i32`, 0 or 1 | `i32`, where any value but 0 is `True` |
| `Nil` | error | no result |
| `String` | address and size, both `i32` | error |
| any other | error | error |

A generic function is an error. `I32`, `I64`, `F32` and `F64` are the types
without constructors that have these names.

A `String` param is a copy in the arena that the function borrows during the
call. A `String` is not a result because its size is known only after the
call: the function writes to a buffer of the `memory` module and returns the
count of bytes, as WASI does.

An import of WASI that `builtins-wasm` also imports has to have the same
signature. A program with an import of the environment always exports
`memory`. The analyser reports the errors of the module name and of the types,
so they show in every module and in the language server.

### The modules of the standard library

`gleam/wasm` has the types of the wasm numbers and their conversions.

`gleam/wasm/memory` has `alloc`, `scope`, `load_u32`, `load_i64`,
`store_u32`, `store_i64`, `write` and `read`, with addresses and sizes as
`Int`. It reads and writes only in the arena, and returns `Error(Nil)` outside
it. That is the whole guarantee: the address of a `scope` that ended is valid
again once another allocation takes its place. `scope` restores the mark of
the arena when its function returns. A panic inside it does not, which only
wastes memory.

## Left out

- The import of a `.wasm` with a memory of its own and the canonical ABI.
- A `String` or a `BitArray` as the result of an import.
- A `BitArray` as a param of an import: use `memory.write`.
- A host that calls the program back during a call.

## What landed

The changes of the implementation to the design:

- A `Bool` param needs no wrapper. Only a `Bool` result, a `Nil` result and a
  `String` param have one.
- The wrapper is in `environment.rs`, and not the glue of `glue.rs` with
  another target.
- The raw functions of `memory` return an `I32` where Gleam would expect a
  `Nil`, as the validator takes only the external types in a raw builtin.
  `memory` releases the arena with `_memory_release`, and the glue with
  `_arena_release`.
- The functions of `gleam/wasm` and `gleam/wasm/memory` have a body that
  panics, so the standard library compiles for the other targets.
- The analyser trusts that the externals of the standard library have no side
  effects, except the ones of `gleam/io` and `gleam/wasm/memory`.
- The signature of WASI is checked only in the module being generated.

The commits are 69a177b54, 1bb4118a6, b081dae24 and 99f0a522b, and the fixes
of 2026-11-09 are 4e3f090d7, 5af134a7a and 719f15e09.
