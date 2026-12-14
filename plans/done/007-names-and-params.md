<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Names and params

Status: done on 2026-12-13, from da974e83a to fa8235fcf

Reviewed on 2026-12-13 by three subagents, against 4bd405460. One did the
methods of `Generator`: it found the `function_x` that generate on each call,
replaced the new names that were as confusing as the old ones, and cut the
renames with no gain. One did the types, the ids and the params: it added the
params that clippy does not see, moved `memory` out of the base types and took
`export` out of the constants. One did the findings, the runtime in Gleam and
the configuration: it refused F195, showed that the first check did not prove
that nothing changes, and corrected the cost of F223. The user approved the
plan on 2026-12-13, with the new values of `gleam.toml`, also in
`gleam-stdlib` and `gleam-libs`.

The fifth and last front of the review of the backend: the names of the
functions, the types and the params, and the functions that ask for more than
they need. The input is the section "Names and params" of
`plans/review-findings.md`, and a reading of every signature and every type of
the backend on 2be5d8423, as the four plans before this one changed most of
them. No step changes what a program does.

## Problem

- **The prefix of a method of `Generator` almost says what it does.**
  `function_x` gives the function that does `x` and generates it on the first
  use, `code_x` generates it, and `push_x` writes the instructions that leave a
  value on the stack. But `function_eq` and `function_hash` give an enum,
  `function_constant` a global, and `function_value` pushes. Seven others
  generate a new function on each call: `function_constants`, `function_start`,
  `function_instance`, `function_specialized`, `function_host_call`,
  `function_dynamic_self_box` and `function_variant_from_js`.
  `runtime_function_id`, `static_target_id`, `constructor_function`,
  `class_function`, `host_import`, `bit_array_from_bytes_id`,
  `closure_adapter` and `get_function_builtin` give a function with a name
  outside the scheme. `code_bit_arrays` and `code_string_literals` generate no
  function, and `code_command_start` gives none.
- **The pairs that differ by nothing**: `function_eq` and `function_equal`,
  `function_hash` and `function_hash_of`, `_constant` and `constant_value`,
  `_expression` and `expression_code`, `constant_function` and
  `function_constant`, `rust_function` (the function of Rust) and
  `function_rust` (its glue), `function_local` (a function literal) and
  `local_function_code` (a local function). `_constant`, `_expression`,
  `_pattern`, `_patterns` and `_clause_guard` have the prefix of an unused item
  of Rust, which clippy reports in 17 uses.
- **Nouns for what has an effect**: `types`, `types_prelude`, `types_runtime`,
  `types_external`, `functions_external`, `constants` and `functions` fill the
  tables of `Generator` or generate code. `functions_external` validates, and
  `constructed` records and generates pending code.
- **"Builtin" is four things**: a function that the library imports from the
  module `builtins`, a function that the compiler generates for a type
  (`BuiltinFunction`, such as an equality), the ones of the first kind that the
  compiler writes (`BuiltinFunctionExternal`), and the module of Rust
  (`Builtins` of `link.rs`, where `builtins.rs` has another `Builtins`).
- **"Repr" is two things**: the text of a value (`function_repr`) and the wasm
  types of the base types (`Generator::repr`, read in 210 places).
- **An id is called an index**: `type_index: TypeId`, `global_index: GlobalId`,
  `string_index`, which gives a global, and `union_subtype_index`, next to
  `constructor_index`, which is an index. `link.rs` has the real indexes of the
  binary, and there the difference matters.
- **Names of a type that hide another**: `Eq` and `Hash` are traits of std, and
  two constants are called `BUILTINS_MODULE`, with different values.
- **The order of the params**: 17 functions take `instructions, scope`, 22 take
  `scope, instructions`, and 6 take `match_` before `instructions`.
- **Params that the function does not need**: clippy, with the lints that are
  off by default, gives 19 values taken by value and not consumed, 7
  `&Option<T>`, 18 small `Copy` values by reference, 4 `self` not used and 3
  `&mut self` that could be `&self`, two of them among the 4. The lints do not
  see a param that another one determines, such as the `params` of
  `variant_constructor`, which follow from the type and the index.
- **`Scope` by value or by reference**, with no rule: 37 calls write
  `scope.clone()`, most of them for a function that only reads it.
- **Two flags side by side**, `add_const_global(.., mutable, export)`. `export`
  goes through five functions of `constants.rs`, always with the same value:
  if the constant is public.
- **Fields by number**: `struct_get(type_index, 1)` for the fields of a
  `String`, in 15 places of two files, and of the cells, in 7.
- The runtime in Gleam still has the words of the structures it was ported
  from: `champ` for a `Dict`, `rope` for a `StringTree`.

## Decisions

1. **What is worth a new name.** A name changes when it says something false,
   when two things have the same one, or when it breaks the scheme below. A
   name that is only not the best one stays. The short names inside one wasm
   function (`i`, `len`, `string_vt`) stay: they are the same in every file.
   No name that a program or the host can see changes: the builtins, the
   functions in the name section and the `kind` of the host keep theirs, except
   the one of F175.
2. **The scheme of the methods of `Generator`**, which goes to "Conventions in
   the code" of `AGENTS.md`, so that new code follows it:

   | Prefix | What it does | Gives |
   | --- | --- | --- |
   | `function_x` | finds the function, and generates it on the first use | `FunctionId` |
   | `code_x` | generates a function on each call | `FunctionId` |
   | `push_x` | writes instructions that leave `x` on the stack, and may take values from it | nothing |
   | `match_x` | writes the test of a pattern, which takes the value, binds the variables and branches on failure | nothing |
   | `register_x` | fills a table of `Generator` | nothing |
   | `generate_x` | generates functions and exports them | nothing |

   The scheme is a promise of the prefix, not a prefix for every method. These
   stay without one:
   - What writes instructions and is named by a construct, an operation or a
     verb: `statements`, `closure_call`, `binary_operation`, `check_room`,
     `view_constant`, `record_field_get`, and the family `expression_call`,
     `expression_echo`, `expression_bit_array`, with its pair
     `constant_bit_array`. `push_` is for the name of a value, where the
     methods next to it give that thing instead of writing it: `variant_index`
     pushes, and `constructor_index` gives a `usize`.
   - What writes instructions and gives something: `expression_local`,
     `case_subjects`, `clause_patterns`.
   - What may give no function, an `Option`: `static_callee`,
     `constant_function`, `conversion_call`, `lift_function`.
   - The placeholders, which have no code yet, and `function_literal` and its
     `_name`, `_captures` and `_call`, where "function literal" is the word of
     the language.

   The params are `instructions`, then `scope` or `match_`, then the rest.
   An `_id` is an id of `walrus`, and an `_index` is a position.
3. **The renames that follow from it:**

   | Today | New |
   | --- | --- |
   | `function_eq`, `function_equal` | `eq_method`, `function_eq` |
   | `function_hash`, `function_hash_of` | `hash_method`, `function_hash` |
   | `Eq`, `Hash` | `EqMethod`, `HashMethod` |
   | `hash_instructions` | `push_hash` |
   | `_constant`, `constant_value` | `push_constant`, `push_constant_as` |
   | `_expression`, `expression_code` | `push_expression`, `push_expression_without_line`, as it does not set the line of the call |
   | `_clause_guard` | `push_clause_guard` |
   | `_pattern`, `_patterns` | `match_pattern`, `match_patterns` |
   | `list_pattern`, `constructor_pattern`, `string_prefix_pattern`, `pattern_bit_array` | `match_list`, `match_constructor`, `match_string_prefix`, `match_bit_array` |
   | `pattern_literal`, `pattern_segment`, `pattern_assigned_string`, `pattern_codepoint`, `pattern_float_bits` | the same with `match_` |
   | `function_value`, `constructor_value`, `local_variable`, `local_function_value`, `variant_index`, `bit_array`, `bit_array_size`, `runtime_segment_size`, `float_rounded` | the same with `push_` |
   | `list_literal`, `closure_environment_values` | `push_list`, `push_environment_values` |
   | `closure_new` | `push_new_closure`, as `push_closure_of` pushes the one of a global |
   | `static_target_id` | `function_static_target` |
   | `runtime_function_id`, `function_runtime` | `function_runtime`, `function_runtime_external` |
   | `rust_function`, `function_rust` | `function_rust`, `function_rust_glue`, as its `code_rust_glue` |
   | `local_function_code`, `function_local` | `function_local`, `function_anonymous` |
   | `constructor_function` | `function_constructor_named`, as `function_named` |
   | `variant_constructor`, `ok_variant_constructor`, `error_variant_constructor`, `cons_constructor`, `failure_constructor` | the same with `function_` |
   | `class_function`, `closure_adapter`, `dynamic_constructor`, `bit_array_from_bytes_id` | `function_class`, `function_closure_adapter`, `function_dynamic`, `function_bit_array_from_bytes` |
   | `dynamic_nil`, `host_import` | `function_dynamic_nil`, `function_import` |
   | `function_constant` | `closure_constant`, next to `record_constant` |
   | `function_constants`, `function_instance`, `function_host_call`, `function_dynamic_self_box`, `function_variant_from_js` | the same with `code_` |
   | `function_specialized` | `code_specialization` |
   | `function_start`, `code_command_start` | none, as `generate` calls the two that it calls, and `generate_command_start` |
   | `code_string_literals`, `code_bit_arrays` | `set_string_globals`, `set_bit_array_globals` |
   | `string_index` | `string_global` |
   | `types`, `types_prelude`, `types_runtime`, `types_external` | `register_types`, `register_prelude_types`, `register_runtime_types`, `register_external_types` |
   | `functions_external` | `register_rust_functions`, and its caller calls `validate_externals`, which takes the signatures from the linker |
   | `constants` | `register_constants`: it creates the globals, with `register_constant` for each one, and `code_constants` generates the code |
   | `functions` | `generate_functions` |
   | `constructed` | `record_constructed` |
   | `mono_union_supertype_index`, `union_subtype_index` | `union_type_id`, `variant_type_id` |
   | `is_main_funtion` | `is_main_function` |

4. **"Builtin" is only a function or a type of the module `builtins`.**
   `BuiltinFunction` becomes `GeneratedFunction`, `get_function_builtin`
   `function_generated`, `get_function_constructor`
   `function_generated_when_constructed` (it is not the function of a
   constructor), `BuiltinFunctionExternal` `CompilerBuiltin`,
   `get_function_builtin_external` `function_compiler_builtin`. In `link.rs`,
   `Builtins`, `Function` and `Segment` become `RustModule`, `RustFunction` and
   `RustSegment`. The fields of `Builtins` of `builtins.rs`, `functions`,
   `external` and `external_of`, become `generated`, `compiler` and
   `compiler_of`, with the method of the last.
   `BUILTINS_MODULE` of `js_string.rs` becomes `JS_STRING_MODULE`.
5. **`Representations` becomes `BaseTypes`, and the field `repr` is `base`.**
   The text keeps `repr`, as the name section and the runtime use it. Its
   `memory`, which is not a type, becomes a field of `Generator`, which gives
   it to `Instructions`, the only one that reads it.
6. **`type_index`, `global_index` and the fields `index` of `BytesType` and
   `WordsType` become ids.** So do the methods `type_index`,
   `struct_type_index`, `custom_type_index` and `array_type_index`, the field
   `code_type_index`, and the locals that hold an id, such as `array_index`,
   `words_index`, `repr_index` and the `index` of a function or a global.
   The enum `CustomTypeId`, which is an id or a definition in progress, becomes
   `CustomTypeState`. `index` stays for a position: of a variant, of a
   field, of an item, and the indexes of the binary in `link.rs`.
7. **The fluent methods of `Instructions` that take the generator**, such as
   `instructions.constant(generator, ..)`, stay with their names: they exist for
   the chains, and call the `push_x` of the same name, or the `match_x` for
   `pattern` and `patterns`. The order of the params of the two is the same,
   with the receiver and the first param swapped, once step 11 puts
   `instructions` first.
8. **Params.** A param that the function does not use is removed, with `self`
   when the function becomes a free one. `&Option<T>` becomes `Option<&T>`. A
   value not consumed becomes a reference, except `InRange`, which gets `Copy`.
   A small `Copy` value goes by value: `BinOp`, `SrcSpan`, the `ValType` of
   `link.rs`, and the `self` of `WasmInt`, `WasmFloat` and
   `BuiltinFunctionExternal::type_`.
   `scope` is always `&Scope`, and only a function that adds variables, such as
   `statements`, clones it: the clone is of an `Rc`.
   The lints are not turned on, as the rest of the crate does not pass them.
   Beyond the lints, with the names of today:

   | Function | Change |
   | --- | --- |
   | `variant_constructor(params, return_, index)` | `(type_, index)`: it finds the params in the definition, as its `code_` does. The wasm types of the params are still created before the one of the return |
   | `expression_echo`, `expression_echo_hook`, `echo_value` | a struct `Echo` with the location, the type, the expression and the message, in place of the whole `TypedExpr` and two of its parts. The `allow` of `too_many_arguments` goes away |
   | `function_literal_captures(location, arguments, body)` | `&FunctionCode`, which has the three |
   | `captures_locals` | a method of `Scope` |
   | `check_room`, `push_read_arguments`, `Linker::import_type` | free functions |
   | `pattern_codepoint(segment)` | the pattern of the segment, the only part it reads |
   | `read_can_overflow(int_bits, ..)` | without `int_bits`, which is always the one of `self.repr.int` |
   | `code_run_cell(cell, run_vt, run_closure)` | without `run_vt`, the type of `run_closure` |

9. **Flags.** `module_constant` exports the global and puts it in the table,
   once, after it creates it. `export` then leaves `record_constant` and the
   `add_` functions of the constants, and today's `register_constant`, which
   only fills the table, goes away and frees its name for step 5. The
   order of the exports does not change: the constants are in the order of
   their dependencies. `tail` stays a `bool`: it has one meaning and one name
   in the 13 functions that take it, and goes unchanged from one to the next.
   `last` and `signed` stay too, always passed from a variable or a field of
   that name.
10. **The fields of a struct made by hand have constants**, next to the struct:
    `Utf8String::BYTES`, `OFFSET`, `LENGTH` and `WRITTEN`, the value of the
    `Cell`, and the two fields of the cell of `panic.rs`. The code of a closure
    and the tag of a union stay: each number is in one accessor, `call_closure`
    and `union_tag_get`, whose name says what it reads.
11. **`Bits` of `bit_array.rs` becomes `LiteralBits`**, with private fields, as
    the bits after the size have to be zero, and a method `size`, which
    `bit_array_patterns.rs` reads. `Bits` is then only the type of the
    runtime.
12. **The runtime in Gleam**: the param `champ` becomes `dict`, and `rope` and
    `ropes` become `tree` and `trees`, also the field of `Many`. The comments
    keep the two words where they name the structure. `string_tree_is_equal`
    becomes `string_tree_equal`, as the hooks of the other types; only the
    compiler uses it. `combine_loop` loses its flag, and the numbers of FNV and
    the 8 of `dynamic_index` get names. No function that the standard library
    or `builtins-wasm` declares changes its name.

## Findings

Closed before this plan: F028, F115 and F260; of F023, the search of the
variant and the recording of it; of F024, the constant for the index of `Cons`;
of F056, `for_assignment`; of F057, the comment; of F079, the place of `impl
Segment`. `MAX_LITERAL_INT_SIZE` stays where plan 004 left it.

Refused:

- F195: `dynamic_from_array` takes an `Array`, as `string_tree_from_string`
  takes a `String`, so its name is true. The one that misleads is
  `dynamic_array`, which takes a `List`, but it is in the interface of the
  standard library. `dynamic_tuple` would also make the arrays that are not
  tuples.
- F057, in part: to treat the spaces of a name in the same way in the two
  branches of `mangle` changes the names that the programs have for nothing,
  so `mangle` only loses the slice.
- F241, in part: the functions of `Utf8String` are created before the
  `Generator` exists, so they do not use `Instructions`. Only the constants are
  done.
- F024, in part: the labels of `Cons`. `ListCons` already names the two fields.
- F125, in part: the `assert` on the lengths, which is not about a name.
- F196, in part: one function for the error of a key. It would replace two
  pairs of lines.

The rest is in the steps: F013 (1), F024 (1), F029 (1, 3), F056 (1, 3), F057
(1), F159 (1 for the comment, 2), F044 and F116 (3), F023 (6), F241 (8), F079
(9), F125 and F137 (10), F175, F184, F194 and F196 (12), F223 (13).

## Steps

Each one is a commit that compiles, with the tests of the backend passing. A
rename changes the comments that name the function too, such as ``see
`constructed` ``, which the compiler does not check: search for the old name at
the end of each step. In steps 2 and 4 an old name gets a new meaning
(`function_eq`, `function_hash`, `function_rust`, `function_runtime` and
`function_local`): rename the old one first. The params of the two are
different, so a call left behind does not compile.

1. The local names and the comments that are false: `got` and `expected` in
   `validate_rust_external` of `externals.rs`, which say the opposite of the
   fields of the error, `is_main_funtion`, the second `name` of
   `closure_adapter`, the type variables of `List` in the prelude and the
   comment of `Hash::Constant`; `mangle` without the slice, `is_main_function`
   with `is_some_and` and `string_tag` with an `if`.
2. `Eq`, `Hash` and their functions.
3. `push_x` and `match_x`.
4. `function_x` and `code_x`, with the globals of the constants and literals.
5. `register_x`, `generate_x` and `record_constructed`, with the split of
   `functions_external` and the end of `function_start`. A commit before it
   takes `export` out, as decision 9 says.
6. The ids: `type_id`, `global_id`, the two of the unions and
   `CustomTypeState`.
7. `GeneratedFunction`, `CompilerBuiltin`, the names of `link.rs`, and then
   `BaseTypes`, in a commit of its own, after one that moves `memory`.
8. The constants of the fields.
9. `LiteralBits`.
10. `Monomorphizer::bound` gives nothing and is called `bind`; in
    `liveness.rs`, `leaves` becomes `harmless_callees`, and `clearable` only
    answers, with `clear` recording the local in `widened`. `clear` needs the
    type before it becomes nullable, so `clearable` gives that one.
11. The params, in five commits: the order; `&Scope`; what the lints give and
    the small changes of the table; `variant_constructor`; `Echo`.
12. The runtime in Gleam, one commit for each: `champ` and `rope`; F175; F184,
    with the constants next to `fnv`, after the two `panic`s of the file, whose
    lines are in the programs; F196, with a comment that points to the clauses
    of `index/2` of `gleam_stdlib.erl`; F194, see "Checks".
13. The values of `gleam.toml`, here, in `gleam-stdlib` and in `gleam-libs`.
14. The scheme in `AGENTS.md`. `PENDING.md` names `_constant`,
    `constant_value` and `closure_adapter`: these change in the commits of
    their renames, 3 and 4.

## Checks

A patch that is not committed, as in plan 004, makes `codegen_in` of `tests.rs`
write each result, the bytes or the error. It runs on the start commit, after
step 11 and after step 12, and not after each commit: only a difference is
searched commit by commit.

- **Steps 1 to 11**: the same bytes, with the name section. This also finds a
  string that a rename changed by mistake, such as `"{}@closure"`, and a local
  created in another order. It does not see the text of `error.rs`, which no
  step changes.
- **Step 12**: the name section has the names of the params, and the positions
  in the source of the locals and of the anonymous functions (`$hash@676:11`,
  `anonymous@877-921`), so it changes in most programs with a `Dict`. The
  programs are compared without it, with
  `wasm-tools strip --delete '^name$'`, and are the same bytes, except the ones
  with `dict_combine`.
- **F194**: no test of the backend calls `dict_combine`, so a test comes first,
  with a function that does not commute and the smaller dict on each side, with
  a key in both. It must fail with the arguments in the other order. Then the
  tests of `gleam-stdlib` run on wasm.

  With the flag gone, the branch of the smaller dict on the left passes
  `fn(existing, value) { fun(value, existing) }`. `combine_loop` is specialized
  for this literal, so the call to it is direct, and only the one to `fun`
  inside it is a `call_ref`, as today: one direct call more for each key in
  both. A copy of the two versions in a program, with 900 keys in both, shows
  no loss of time (94 and 88 µs on this side, 92 and 91 µs on the other), and
  some 160 bytes more, as there are two copies of the loop. `dict combine` of
  `benchmark/webassembly` has dicts of the same size, so it measures only the
  other branch: add a line with the smaller on the left, and compare before and
  after with `make` and `make compare`. If it is slower, the flag stays.

At the end, the suites of `AGENTS.md`, `/code-review medium` and `/simplify`.

## Options

- **`push_` for the prefix `_`**: the review proposed `push_constant` or a
  suffix. `push_` already has this meaning in 12 methods of `Generator` and 5
  free functions.
- **A prefix for every method that writes instructions**: `push_statements`,
  `push_closure_call`, `push_int_operation`, 29 in all that leave a value. A
  reader would know from the name that nothing comes back, but the signature
  already says it, and the names of constructs are not false. Not proposed.
- **No fluent method with the generator**, only `push_x`: one way less to write
  the same thing, but it breaks the chains in some 40 places. Refused.
- **`TypeId` called an index**, as the WebAssembly specification does: refused,
  as `walrus` gives ids and `link.rs` needs the two words.
- **An enum for `tail`**: refused in decision 9.
- **Only `type_` for `struct_record`, `variant_record` and the others that take
  `type_, custom_type, args`**, as the last two follow from the first: not
  proposed. Almost all the callers have just matched the type and hold the
  three, so it would search the definition again in some 25 calls.

## The values of `gleam.toml`

F223, approved by the user: the values of `int`, `float` and `string` in `gleam.toml` are `"I32"`,
`"I64"`, `"F32"`, `"F64"`, `"UTF8"` and `"JSString"`. Each other closed set of
values in the file is in lower case: `"fail"` and `"exception"` in the same
section, `"erlang"`, `"nodejs"`, `"github"`. The proposal is `"i32"`, `"i64"`,
`"f32"`, `"f64"`, `"utf8"` and `"js_string"`, with the `_` that the keys have,
as no value of today has two words. The external types `I32` and the others, in
the code of Gleam, stay. What changes:

- The projects that set them: `test/language`, `benchmark/webassembly` and
  `gleam-stdlib`, one line each, with `int = "I64"`. An old value is an error
  that lists the new ones. sgleam sets the options with the enums of Rust, so
  it does not break; only its plans name the values. The projects of
  `../gleam-libs`, outside git, set them in some 1500 files.
- `config.rs`, the message of `wasm_host.mjs` for a host without the string
  builtins, the comments and `ABI.md`, and a comment of
  `gleam/wasm/internal/text.gleam` in `gleam-stdlib`.
- Five snapshots of the configuration as JSON, as `gleam export
  package-information` prints it, one of them in `test-commands`.
- `name()` of `WasmInt` and `WasmFloat`, "the name of the type in the
  configuration", which the errors print as "does not fit in I32". It comes
  from `WasmNumber`, which also has the names of the external types, so it
  needs a text of its own. 21 snapshots of errors have it. If the errors keep
  `I32`, none changes, but the comment of `name()` has to.

The branch was pushed before, but the 260 commits after that were not, so to
change it now costs less than later.

## What landed

The 14 steps, from da974e83a. The programs that the tests of the backend
compile, 1024 outputs, have the same bytes after step 11, with the name section.
After step 12, without it, only two errors changed: their position in the source
of a test, which has a new declaration. The fixes of the reviews changed
no output of 1025, again without the name section.

At the end, `cargo test -p gleam-core` (4359 and 2), `make -C test/language
webassembly` (497), the tests of `builtins-wasm` (14) and the ones of
`gleam-stdlib` on wasm (1563) pass.

Closed: the findings of the section "Names and params", which left
`plans/review-findings.md`.

Different from the plan:

- `function_ok_variant_constructor`, `function_error_variant_constructor` and
  `expression_todo_panic` went away. Without the types of the params, the first
  two did the same as `function_constructor_named`.
- The names of functions go by reference too, such as in `function_once`: the
  lints asked for it once `register_function` took a reference.
- The errors keep "does not fit in I32", the name of the external type.
- The snapshot of `test-commands` had an old `[webassembly]`, without six keys,
  and was regenerated.
- `combine_loop` lost its flag with no loss of time, in the best of two runs of
  `benchmark/webassembly`: 108.5 us before and after with the bigger dict
  first, 107.5 and 107.6 us with the smaller first.
- In `gleam-libs`, 1581 lines of 1520 files changed, and the script and the two
  documents that write the values.

`/code-review medium` found nothing. `/simplify` gave the six commits after
45f96242f. One proposal was refused: a struct for what a nested sequence
inherits from `Instructions`, as `self.base` is read in many files and the gain
is one argument in seven calls of one file.
