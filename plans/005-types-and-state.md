<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Types and state of `Generator`

Status: draft

The third front of the review of the backend: the types that allow a value
that makes no sense, and the state that `Generator` keeps. The repeated code
and the long functions are the fourth front, and the names and params the
fifth. The input is the section "Types and state of `Generator`" of
`plans/review-findings.md`.

## Problem

- `Generator` has some 70 fields, side by side: what the program is, the
  options, the state of the function that is being generated, and the caches
  of each subject. Almost every cache is used by one file, but any file can
  change it.
- The state of the current function is five fields, saved and restored by hand
  in `_function`, `function_imported`, `function_specialized` and
  `local_function_code`. A new field is easy to forget.
- `Generator::new` gives a half built value: `module` sets five fields after
  it.
- `Locals` walks the body of a function before its generation to allocate the
  wasm locals, and the generation finds each one by the address of the node of
  the AST. The two have to agree on which nodes need a local, and a mistake is
  a panic. Some 40 functions take `locals: &Locals` only to pass it on.
- `globals` is a list with a linear search that has the Gleam names and also
  the generated functions, by a string. `Id` has a kind and an index that can
  disagree, and most of its users know which kind they have and call an
  accessor that can panic.
- `UnionFieldLayout` and `Variant` can represent a union without a tag and
  without a null variant, a tag on a struct, and so on. `CustomType` and
  `Variant` clone the AST of the type for each constructor and each query.
- Closed sets are strings, a `bool` or a bare `u32`: the external types, the
  endianness, the id of a specialization, the kinds of a host value.

## Decisions

1. **`Generator` is four things**, each a type of its own:

   ```rust
   struct Generator<'a> {
       /// The program, which does not change.
       program: &'a Program<'a>,
       config: &'a WebAssemblyConfig,
       /// How the values are represented.
       repr: Representations,
       /// The function that is being generated.
       function: FunctionContext,
       /// The module that is being made.
       wasm_module: walrus::Module,
       linker: link::Linker,
       error: Option<Error>,
       // One struct for each subject, with its caches.
       closures: Closures,
       builtins: Builtins<'a>,
       specializations: Specializations,
       ...
   }
   ```

   - `Program` has `module`, `modules`, `all_modules`, `functions`, the line
     numbers, the runtime and the hooks. `module` builds it once for the two
     passes. What only reads the program, such as `module_package`,
     `source_file` and `module_function_definition`, becomes a method of it.
   - The options are read from `config`, and not copied to a field each.
   - `Representations` becomes `Copy`, with the six types and `memory:
     MemoryId`. `stack_depth` and `call_lines` depend on the function, so they
     go to `Instructions`. `IntType` and `FloatType` are copies of `WasmInt`
     and `WasmFloat`, and go away.
2. **Each subject has a struct for its caches**, in its file and with private
   fields, as `Specializations` has today. `Generator` has one field for each:
   `Closures` (the four maps), `Constructors` (`constructed`, `pending`),
   `CustomTypes` (`types`, `variants`, `opaque_types`), `WasmTypes`,
   `Failures` (`panic`, `failure_tag`, `panic_exit`), `Literals` (`strings`,
   `bit_arrays`), `Builtins`, and so on. A field that is alone in its subject
   stays a field.
3. **`FunctionContext` is the state of a function**: the module, the name, the
   id of the specialization, the local functions and the known arguments. One
   function, `in_function(context, |s| ...)`, replaces it and puts it back.
   `_function` and `_function_local` share the code that emits the body.
4. **A local is allocated where it is used.** `Locals` and its walk go away:
   the code that needs a local calls `wasm_local`, or `named_local(type,
   prefix, location)` to keep the names that a debugger shows. The numbers of
   the locals change, so this is the only step of this plan whose programs
   are not the same bytes; they must have the same instructions, apart from
   the index of the locals. The body of a clause with alternative patterns,
   which is generated for each one, uses new locals each time.
5. **`Scope` has only local variables**, as a name and a `LocalId`. The Gleam
   names of the module are a map to `Global`, an enum with `Constant(GlobalId)`
   and `Function(FunctionId)`. The functions that the compiler generates by
   name are in a second map, to `FunctionId`. A function that always makes a
   function returns `FunctionId`, not an `Id`, and `Id`, `IdKind` and
   `IdIndex` go away.
6. **The layout of a union is an enum**: `Tagged { null: Option<usize> }` or
   `NullOrOther { null: usize, other: usize }`. `CustomType` has an
   `Rc<TypedCustomType>`, and `Variant` is the type and the index of the
   constructor, from which the tag comes.
7. **A closed set is an enum, and an id is a newtype**: `WasmExternal` for the
   external types of wasm values, `Endianness` in `Write`, `SpecializationId`,
   `InlineBuiltin` for the builtins that are a few instructions, `Kind` in
   `js.gleam`.
8. **What is left out.**
   - F220 and F224 are in code of the upstream, where a change would conflict
     in each merge.
   - The helper that chooses the variant of a union, for the equality, the
     hash, the repr, the view and the host (the second half of F228), is
     repeated code: the fourth front.

## Steps

One commit each, or a few when a step has independent parts. After each one:
`rustfmt` of the changed files, clippy, the tests of the backend, and the
programs that these tests compile are the same bytes as before, except where
the step says otherwise.

State:

1. `Representations` with `memory: MemoryId`, `Copy`, in `Generator`; `WasmInt`
   and `WasmFloat` in place of `IntType` and `FloatType` (F011, F109, F111,
   F245, F256).
2. `Program`, and `Generator::new` that takes all it needs (F012).
3. `SpecializationId` and `FunctionContext`, with the shared code of the body
   (F036, F039, F045, F255).
4. `Global` and the two maps (F058, F134, F135, F235, F253).
5. A struct for the caches of each subject.

Locals:

6. `Locals` goes away (F054, F133, F139, F254). Not the same bytes.

Types:

7. `Rc<TypedCustomType>`, `Variant` with the index, and the enum of the layout
   (F007, F019, F027, F052, F063, F228 in part, F252).
8. `WasmExternal` (F006, F069).
9. `InlineBuiltin` (F167, F169) and `Endianness` in `Write` (F074).
10. The ABI of a param and of a result (F083), and the conversions of a tuple
    and of an opaque value in each direction (F084).
11. `Dynamic`: `Cast` and the box (F147, F151).
12. The functions: the literal in `CallTarget` (F040), `statement` without
    `Assignment` (F041), the target of a pattern that fails (F053),
    `LetFunction` (F120), the signature of `identity` (F128), the keys of the
    specializations (F129).
13. Small ones: F099, F105, F117, F118, F143, F163, F259.

Runtime, not the same bytes when the code of a function changes:

14. `bit_array.gleam` and `js.gleam`: the encoding of `written` in one place,
    `Kind`, the result of `find`, the `_` (F177, F186, F189, F192, F193).
15. `builtins-wasm`: the widths and the parity (F202, F209).
16. `TargetCodegenConfiguration::WebAssembly`: an enum in place of `programs`
    (F214), in a commit of its own, as it is shared code.
17. A test that the runtime has the functions that Rust names (F244).

## How to check

- The comparison of the programs of the tests, as in plan 004.
- For step 6, the programs printed as text, without the indexes of the
  locals, are the same, and the size of the programs of `test/language` does
  not grow by more than a few bytes.
- At the end, `make -C test/language webassembly`, the tests of
  `builtins-wasm`, and `cargo test -p gleam-core`.

## Options

- **Leave the fields flat and group only the state of the function.** Less to
  change, but every file can still change every cache.
- **Keep the walk of `Locals` and share the conditions with the generation.**
  Closes F133 only, and keeps the key by address and the param.
- **A typed key for each generated function**, in place of the string of the
  second map. The string is the name of the function in the module, which has
  to be unique anyway.
