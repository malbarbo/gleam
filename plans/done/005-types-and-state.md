<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Types and state of `Generator`

Status: done, 2026-12-13, last commit 5b1ff9f5b

Reviewed on 2026-12-13 by three subagents, against 1be36ffeb. One checked the
state of `Generator`, with a prototype of the borrows and the outputs of the
tests. One removed `Locals` in a worktree, and then generated the body of a
clause once. One checked the 58 findings, with prototypes of some. They found
the two bugs and the problem of `cargo clippy`, refused five findings, found
three closed, and changed the maps of decision 5, the structs of decision 2, the
locals of a clause with alternatives, and the list of the steps that change the
bytes. The fixes of steps 1 and 2 were tried, and work. The user approved the
plan, with step 2 in the shared analyser.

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
  in `_function`, `function_imported` and `function_specialized`. A new field
  is easy to forget.
- `Generator::new` gives a half built value: `module` sets five fields after
  it.
- `Locals` walks the body of a function before its generation to allocate the
  wasm locals, and the generation finds each one by the address of the node of
  the AST. The two have to agree on which nodes need a local, and a mistake is
  a panic. Many functions take `locals: &Locals` only to pass it on.
- `globals` is a list with a linear search, by a string, that has the Gleam
  names and the generated functions. `Id` has a kind and an index that can
  disagree, and most of its users know which kind they have and call an
  accessor that can panic. The static names are searched in the scope of the
  local variables too, so in `fn h(f) { g(1) }`, with `const g = f`, the call
  of `g` is not a direct call.
- `UnionFieldLayout` and `Variant` can represent a union without a tag and
  without a null variant, a tag on a struct, and so on. `CustomType` and
  `Variant` clone the AST of the type for each constructor and each query.
- Closed sets are strings or a `bool`: the external types, the endianness and
  the encoding of a segment.

The review of this plan found two bugs that the new types would expose:

- **The variant of a constant.** The analyser infers the variant of the
  subject of a `case` by inserting it again as a local variable, even when it
  is a module constant (`set_subject_variable_variant` in `type_/pattern.rs`).
  Then `case a { A(..) -> a.name ... }`, with `const a = A(1, "x")`, crashes the
  compiler in an imported module or inside an anonymous function. Erlang
  crashes in the same programs and JavaScript does not. If the main module has
  another constant `a`, the WebAssembly program is not valid. In the main
  module it works only because the name is searched in the globals too.
- **The module of a function that a hook calls.** `static_target_id` generates
  a function of the main module without setting the current module, so an
  `echo` or a `panic` in it, called first by the module of `start`, shows the
  file and the line of that module.

## Decisions

1. **`Generator` has parts with a type of their own:**

   ```rust
   struct Generator<'a> {
       /// The program, which does not change.
       program: &'a Program<'a>,
       config: &'a WebAssemblyConfig,
       /// How the values are represented.
       repr: Representations,
       /// The function that is being generated.
       context: FunctionContext,
       /// The module that is being made.
       wasm_module: walrus::Module,
       linker: link::Linker,
       // The caches of each subject.
       types: CustomTypes,
       wasm_types: WasmTypes,
       closures: Closures,
       ...
   }
   ```

   - `Program` has `module`, `modules`, `all_modules`, `functions`, the line
     numbers, the runtime and the checked hooks. `module` builds it once for
     the two passes. What only reads the program, such as `module_package`,
     `source_file` and `module_function_definition`, becomes a method of it.
     The hooks are read from it, never from `config`, where they are not
     checked.
   - `failure`, `int_overflow`, `stack_overflow` and `stack_limit` are read
     from `config`. The lines of the calls are not: they depend on two options.
   - `javascript_host` is a param of `new`, and its guess a method of
     `Program`. `validate_numeric_literals` becomes a function that takes the
     modules and the types of the numbers, called once before the passes.
   - `Representations` becomes `Copy`, with the six types and `memory:
     MemoryId`. `stack_depth` and `call_lines` depend on the function, so they
     go to `Instructions`. `IntType` and `FloatType` are copies of `WasmInt`
     and `WasmFloat`, and go away.
2. **A struct for the caches that go together**, in the file of the subject and
   with private fields, as `Specializations` has today:

   | Struct | Fields |
   | --- | --- |
   | `WasmTypes` | `wasm_types`, `custom_type_ids`, `custom_type_definitions`, `closure_types` |
   | `CustomTypes` | `types`, `variants`, `opaque_types` |
   | `Closures` | `closure_globals`, `function_closures`, `adapters` |
   | `Builtins` | `builtins`, `builtins_external`, `builtins_external_ids` |
   | `Constructors<'a>` | `constructed`, `pending` |
   | `Failures` | `panic`, `failure_tag`, `panic_exit` |
   | `Specializations` | as today, plus `next_specialization` |
   | `LineRecords`, in `lines.rs` | `call_lines`, `call_lines_functions`, in one `Option` |
   | `BitArrays`, in `bit_array.rs` | `bit_arrays`, `bit_array_from_bytes` |

   `closure_types` is with the types, because closing a group of recursive
   types changes both. A field alone in its subject stays a field. `error`,
   set in five files as "keep the first", gets one method.
3. **`FunctionContext` is the state of a module function**: the module, the
   name, the id of the specialization, the local functions, the known
   arguments and the names of its locals. `in_function(context, |s| ...)`
   replaces it and puts it back, in one place. The context always gets its
   module as a param, and never takes it from the one before. A function
   literal or a local function belongs to the context of the function around
   it. `_function` and `_function_local` share the code that emits a body,
   with the call line and the name that `lines` shows, which is
   `<anonymous>` for the second. The stack `generating` stays in
   `Specializations`, which searches all of it.
4. **A local is allocated where it is used.** It is allocated before the code
   of the value that it keeps, with `wasm_local`, or with `named_local(type,
   prefix, location)` to keep the names that a debugger shows. `Locals` and its
   walk go away. Before that, the body of a clause with alternative patterns is
   generated once: each alternative leaves its variables as the results of a
   block, and the body reads them from new locals. Today there is a copy of the
   body for each alternative, and each copy would have its own locals, which
   the baseline compiler of V8 keeps in the frame: in the trial, the depth of a
   recursion with 200 alternatives went from 12,515 to 305 calls. Only the guard
   is generated for each alternative.
5. **`Scope` has only local variables**, as a name and a `LocalId`. `Id`,
   `IdKind` and `IdIndex` go away, and `Generator` has two maps, `constants:
   HashMap<EcoString, GlobalId>` and `functions: HashMap<EcoString,
   FunctionId>`, whose insertion asserts that the name is new. The two globals
   of `host.rs` that are found by name go to a cache there. A static name is
   not searched in the scope, so `static_target_id` returns a `FunctionId`, and
   `scope` is no longer a param of `identity`, `bind`, `call_target` and the
   others that only pass it on. `expression_var` matches on the variant of the
   variable: local, constructor, function or constant.
6. **The layout of a union is an enum**, a field of `UnionFieldLayout` next to
   the indexes of the fields: `Tagged { null: Option<usize> }` or
   `NullOrOther { null: usize, other: usize }`. `CustomType::Struct` and
   `CustomType::Union` have only an `Rc<TypedCustomType>`. `Variant` goes away:
   a constructor is its index in its type, which the functions of the unions
   take in place of the constructor, whose index they search by name today.
7. **A closed set is an enum, and an id is a newtype**: `WasmExternal` for the
   external types of wasm values, `Endianness` and an `Encoding` in `Write`,
   `SpecializationId`.
8. **What is left out**, each with its reason:
   - F220 and F224: code of the upstream, where a change would conflict in each
     merge.
   - F167 and F169: a second enum with some 50 builtins. The two matches are
     exhaustive already, and an assertion checks that they agree.
   - F189: the numbers of the kinds are read in one `case`, next to their
     documentation. An enum adds a step for each item of a value.
   - F209: code ported as it is in the reference, with the values documented.
   - F214: the flag is in seven files, most of the upstream, and a program
     without dependencies is valid.
   - F099, F163 and F192: the code has changed since, and the problem is gone.
   - The rest of F027 (a param in each caller), F083 (the ABI of a result),
     F118 (a long function, the fourth front), F177 (helpers that add calls
     where an append has to be fast), F202 (a check in every program of a value
     that only the compiler gives) and F244 (an enum of names).
   - The helper that chooses the variant of a union, the second half of F228,
     is repeated code: the fourth front.

## Steps

One commit for each change, and some steps have several. After each one:
`rustfmt` of the changed files, clippy, the tests of the backend, and the
programs that these tests compile are the same bytes as before, except where
the step says otherwise. There are three waves, each with its review at the
end: steps 1 to 8, 9 and 10, and 11 to 20.

Before:

1. `compiler-core/build.rs`: remove `RUSTC_WORKSPACE_WRAPPER` from the
   environment of the build of `builtins-wasm`. `cargo clippy` sets it, and
   leaves in the compiler a runtime with other code, 143,397 bytes in place of
   144,630.
2. The variant of a constant, in `type_/pattern.rs`, with the prefix
   `analyse:` and tests that fail before it: `set_subject_variable_variant`
   inserts the same value with the new type. The review of the wave found that a
   guard then had a copy of the value, without the variant: `type_/guard.rs`
   refers to the constant by name.
3. The module of a function that a hook calls, with a test that fails before.

State:

4. `Representations` with `memory: MemoryId`, `Copy`, in `Generator`; `WasmInt`
   and `WasmFloat` in place of `IntType` and `FloatType` (F011, F109, F111,
   F245, F256).
5. `Program`, and `Generator::new` that takes all it needs (F012).
6. `Scope` with only locals, and the two maps (F058, F134, F135, F235, F253).
   A static call that a local variable hid becomes direct.
7. `SpecializationId` and `FunctionContext`, with the shared code of the body
   (F036, F039, F045, F255).
8. The structs of decision 2, `WasmTypes` first.

Locals:

9. The body of a clause is generated once (F248, first half). In the trial,
   the program with 200 alternatives goes from 16,232 to 3,108 bytes, and a
   program with few and small alternatives grows by at most 89.
10. `Locals` goes away (F054, F133, F139, F254): 343 lines more and 980 less
    in the trial.

Types:

11. The unions, in three commits: the `Rc` and the index of the constructor
    (F019, F252); the enum of the layout (F007, F027 in part, F052, F228 in
    part); the code of a constructor (F063).
12. `WasmExternal` (F006, F069).
13. `Endianness` and `Encoding` in `Write` (F074).
14. The ABI of a param (F083 in part); the conversions of a tuple and of an
    opaque value in each direction (F084).
15. `Dynamic`: `Cast` and the box (F147, F151).
16. The functions: the literal in `CallTarget` (F040), `statement` without
    `Assignment` (F041), `LetFunction` (F120), the signature of `identity`
    (F128), the keys of the specializations (F129). For a pattern that never
    fails, the target of a failure is a sequence outside the function, so a
    wrong answer of `pattern_can_fail` stops the compiler (F053).
17. Small ones: F105, F117, F118 in part, F143, F259. Four that the findings do
    not name: an enum for the initial value of `add_const`, which takes two
    `bool`; the mapping of the fields always passed to `code_composite_repr`
    and `code_composite_or_union_eq`; names for the pairs of `stack_depth()`
    and `Failure::names()`.

Runtime:

18. `bit_array.gleam` and `js.gleam`: one constructor for the bytes that are
    never extended (F177 in part, F186), and `DOther(..)` in place of `_`
    (F193).
19. `builtins-wasm`: `FloatWidth` (F202 in part).
20. A test that the runtime has the functions of the hooks (F244 in part).

## How to check

- The comparison of the programs of the tests, as in plan 004, with more tests
  of `call_lines` and of the hooks, which it hardly covers.
- The steps that change the bytes: 2, 3 and 6 only in the programs they fix;
  9 and 10; F084, F143 and F147, where a function or a type is created at
  another point and changes its place in the module; and 18. For those, the functions
  are compared by name and text, without the indexes and the order.
- Step 9 changes only functions with alternative patterns. A block with several
  results is new in this backend, so a program with one also goes through
  `wasm-opt`.
- Step 10 keeps the number of the locals and the instructions, apart from the
  indexes of the locals and of the types, the order in which `liveness` clears
  the locals, and a redundant `local.tee` in a `let` that ends a block.
- At the end, `make -C test/language webassembly`, the tests of
  `builtins-wasm`, and `cargo test -p gleam-core`.

## Options

- **Leave the fields flat and group only the state of the function.** Less to
  change, but every file can still change every cache.
- **Fix the variant of a constant in the backend.** No change in shared code,
  but the rule would be in each place that reads a variable, and Erlang would
  still crash.
- **Use the same locals again, by name, in each copy of the body of a clause.**
  Less code than step 9, but the copies stay, and what a name refers to
  depends on a count that is saved and restored.
- **Keep the walk of `Locals` and share the conditions with the generation.**
  Closes F133 only, and keeps the key by address and the param.
- **A typed key for each generated function**, in place of the string of the
  map. The string is the name of the function in the module, which has to be
  unique anyway.

## What landed

The 20 steps, from 507a0af83. `Generator` went from 63 fields to 29. Each
commit was checked with the tests of the backend, clippy, and the outputs of
the programs that the tests compile, 2772 at the end, with three
configurations for each program. At the end, `cargo test -p gleam-core` (4347),
`make -C test/language webassembly` (497) and the tests of `builtins-wasm` (14)
pass.

Closed: the findings of the section "Types and state of `Generator`", which
left `plans/review-findings.md`, and F133. F140 left it too, as its code is
gone. The first half of F248 is closed. The second half of F228 and the long function of F118 went to the section
of the fourth front. The ones of decision 8 are refused, with the reason there.

Different from the plan:

- `Encoding` is in `SegmentKind`, the kind of a segment, and not in `Write`,
  which went away.
- `AnyRefBox` is the type of how a value is in an `anyref`.
- `bit_array_never_extended` is the constructor of step 18. `DOther(..)` adds
  33 bytes to a program that has `js_dynamic_with`, as the last variant of a
  `case` is tested too.

The reviews, each over the commits of its wave:

- The first found that a guard with a constant copied its value, without the
  variant, fixed in `type_/guard.rs` (e51f07c95), and three parts to simplify.
- The second found that a variable read only by the guard of a clause with
  alternatives stayed alive in the body. `liveness.rs` now does not store a
  value in a local that is never read (533f20330): of 2766 outputs, 2377 are
  smaller and none is larger, 318,620 bytes less in all.
- The third found that the new check of `replace_function_body` stopped a debug
  build of the compiler in a program with a type too large, in place of its
  error (722d238a4), and the seven cleanups after it.

Left for the fourth front: `params_locals` and `with_params` are always used
together. The division by a literal in a guard and the constants made again in
each use are in `PENDING.md`.
