<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Names and params

Status: draft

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
  `function_constant` a global and `function_constants` generates on each call.
  `runtime_function_id`, `static_target_id`, `constructor_function`,
  `class_function`, `bit_array_from_bytes_id`, `closure_adapter` and
  `get_function_builtin` give a function with a name outside the scheme.
  `code_bit_arrays` and `code_string_literals` generate no function.
- **The pairs that differ by nothing**: `function_eq` and `function_equal`,
  `function_hash` and `function_hash_of`, `_constant` and `constant_value`,
  `_expression` and `expression_code`, `constant_function` and
  `function_constant`. `_constant`, `_expression`, `_pattern`, `_patterns` and
  `_clause_guard` have the prefix of an unused item of Rust, which clippy
  reports in 17 uses.
- **Nouns for what has an effect**: `types`, `types_prelude`, `types_runtime`,
  `types_external`, `functions_external`, `constants` and `functions` fill the
  tables of `Generator` or generate code. `functions_external` validates.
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
- **The order of the params**: 17 functions take `instructions, scope`, 21 take
  `scope, instructions`, and 6 take `match_` before `instructions`.
- **Params that the function does not need**: clippy, with the lints that are
  off by default, gives 19 values taken by value and not consumed, 7
  `&Option<T>`, 4 `self` not used and 3 `&mut self` that could be `&self`.
- **Two flags side by side**, `add_const_global(.., mutable, export)`, and flags
  that a caller reads as `true`.
- **Fields by number**: `struct_get(type_index, 1)` for the fields of a
  `String`, in 16 places of two files, and of the cells, in 7.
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
   | `push_x` | writes instructions that leave a value on the stack | nothing |
   | `match_x` | writes the test of a pattern, which leaves nothing | nothing |
   | `register_x` | fills a table of `Generator` | nothing or the id |
   | `generate_x` | generates all the code of a kind | nothing |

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
   | `_expression`, `expression_code` | `push_expression`, `push_expression_code` |
   | `_clause_guard` | `push_clause_guard` |
   | `_pattern`, `_patterns` | `match_pattern`, `match_patterns` |
   | `list_pattern`, `constructor_pattern`, `string_prefix_pattern`, `pattern_bit_array` | `match_list`, `match_constructor`, `match_string_prefix`, `match_bit_array` |
   | `function_value`, `constructor_value`, `local_variable`, `local_function_value` | the same with `push_` |
   | `closure_new`, `record_field_get`, `constant_bit_array`, `expression_bit_array` | `push_closure`, `push_record_field`, `push_constant_bit_array`, `push_expression_bit_array` |
   | `static_target_id` | `function_target` |
   | `runtime_function_id` | `function_runtime_at` |
   | `constructor_function`, `variant_constructor`, `cons_constructor` and the ones of `Ok` and `Error` | `function_constructor`, `function_variant_constructor`, `function_cons`, `function_ok`, `function_error` |
   | `class_function`, `closure_adapter`, `dynamic_constructor`, `bit_array_from_bytes_id` | `function_class`, `function_closure_adapter`, `function_dynamic`, `function_bit_array_from_bytes` |
   | `function_constant`, `constant_function` | `closure_constant`, `function_of_constant` |
   | `function_constants` | `code_constants` |
   | `code_string_literals`, `code_bit_arrays` | `set_string_globals`, `set_bit_array_globals` |
   | `string_index` | `string_global` |
   | `types`, `types_prelude`, `types_runtime`, `types_external` | `register_types`, `register_prelude_types`, `register_runtime_types`, `register_external_types` |
   | `functions_external` | `register_rust_functions`, and its caller calls `validate_externals` |
   | `constants`, `functions` | `generate_constants`, `generate_functions` |
   | `mono_union_supertype_index`, `union_subtype_index` | `union_type_id`, `variant_type_id` |
   | `is_main_funtion` | `is_main_function` |

4. **"Builtin" is only a function or a type of the module `builtins`.**
   `BuiltinFunction` becomes `GeneratedFunction`, `get_function_builtin`
   `function_generated`, `get_function_constructor` `function_constructed`,
   `BuiltinFunctionExternal` `CompilerBuiltin`, `get_function_builtin_external`
   `function_compiler_builtin`. In `link.rs`, `Builtins`, `Function` and
   `Segment` become `RustModule`, `RustFunction` and `RustSegment`.
   `BUILTINS_MODULE` of `js_string.rs` becomes `JS_STRING_MODULE`.
5. **`Representations` becomes `BaseTypes`, and the field `repr` is `base`.**
   The text keeps `repr`, as the name section and the runtime use it.
6. **`type_index`, `global_index` and the fields `index` of `BytesType` and
   `WordsType` become ids.** `index` stays for a position: of a variant, of a
   field, of an item, and the indexes of the binary in `link.rs`.
7. **The fluent methods of `Instructions` that take the generator**, such as
   `instructions.constant(generator, ..)`, stay with their names: they exist for
   the chains and call the `push_x` of the same name. The order of the params of
   the two is the same, with the receiver and the first param swapped.
8. **Params.** A param that the function does not use is removed, with `self`
   when the function becomes a free one. `&Option<T>` becomes `Option<&T>`. A
   value not consumed becomes a reference, except a small closed enum, which
   gets `Copy`, and `scope` of `push_expression`, which the callers give away.
   `WasmInt` and `WasmFloat` are `Copy`, so their methods take `self`.
   The lints are not turned on: `needless_pass_by_value` refuses the
   exceptions, and the rest of the crate does not pass them.
9. **Flags.** `add_const_global` loses `export`, and a function apart exports a
   global. `tail` stays a `bool`: it has one meaning and one name in the 13
   functions that take it, and goes unchanged from one to the next. `last` and
   `signed` stay too, always passed from a variable or a field of that name.
10. **The fields of a struct made by hand have constants**, next to the struct:
    `Utf8String::BYTES`, `OFFSET`, `LENGTH` and `WRITTEN`, the value of the
    `Cell`, the code of a closure, the tag of a union, and the two fields of the
    cell of `panic.rs`.
11. **`Bits` of `bit_array.rs` becomes `LiteralBits`**, with private fields, as
    the bits after the size have to be zero. `Bits` is then only the type of the
    runtime.
12. **The runtime in Gleam**: `champ` becomes `dict` and `rope` `tree`.
    `dynamic_from_array` becomes `dynamic_tuple`, `string_tree_is_equal`
    `string_tree_equal`, `dict_combine` loses its flag, and the numbers of FNV
    and the 8 of `dynamic_index` get names.

## Findings

Closed before this plan: F028, F115 and F260, and the parts of F023 and F057
about the search of the variant and the comment.

Refused, in part: F057 proposes to treat the spaces of a name in the same way
in the two branches of `mangle`. It changes the names that the programs have
for nothing, so `mangle` only loses the slice. F241 proposes to write the
functions of `Utf8String` with `Instructions`: they are created before the
`Generator` exists, so only the constants are done.

The rest is in the steps: F013 (1), F029 (1), F056 (1), F024 (1), F057 (1),
F044 and F116 (2, 3), F023 (6), F159 (2, 1 for the comment), F079 (9), F125 and
F137 (10), F241 (8), F175, F184, F194, F195 and F196 (12), F223 (13).

## Steps

Each one is a commit that compiles, with the tests of the backend passing.

1. The local names and the comments that are false: the fields of the error in
   `externals.rs`, `is_main_funtion`, the second `name` of `closure_adapter`,
   the type variables of `List` in the prelude and the comment of
   `Hash::Constant`; `mangle` without the slice.
2. `Eq`, `Hash` and their functions.
3. `push_x` and `match_x`.
4. `function_x` and `code_x`.
5. `register_x` and `generate_x`, with the split of `functions_external`.
6. The ids: `type_id`, `global_id` and the two of the unions.
7. `GeneratedFunction`, `CompilerBuiltin`, the names of `link.rs`, and then
   `BaseTypes`, in a commit of its own.
8. The constants of the fields.
9. `LiteralBits`.
10. `Monomorphizer::bound` gives nothing and is called `bind`; in
    `liveness.rs`, `leaves` becomes `harmless_callees`, and `clearable` only
    answers, with `clear` recording the local.
11. The order of the params, and then the params that a function does not need,
    in a commit of its own with `add_const_global`.
12. The runtime in Gleam, one commit for each finding.
13. The values of `gleam.toml`, if the open decision says so.
14. The scheme in `AGENTS.md`.

At the end, one comparison of the bytes of the programs of the tests before and
after all the steps. Only the names changed by step 12 and the code of
`dict_combine` may differ. Then the suites of `AGENTS.md`, `/code-review medium`
and `/simplify`.

## Options

- **`push_` for the prefix `_`**: the review proposed `push_constant` or a
  suffix. `push_` already has this meaning in 14 functions.
- **No fluent method with the generator**, only `push_x`: one way less to write
  the same thing, but it breaks the chains in some 40 places. Refused.
- **`TypeId` called an index**, as the WebAssembly specification does: refused,
  as `walrus` gives ids and `link.rs` needs the two words.
- **An enum for `tail`**: refused in decision 9.

## Open decision

F223: the values of `int`, `float` and `string` in `gleam.toml` are `"I32"`,
`"I64"`, `"F32"`, `"F64"`, `"UTF8"` and `"JSString"`. The other values of the
file are in lower case, as `"fail"` in the same section or `"nodejs"`. The
proposal is `"i32"`, `"i64"`, `"f32"`, `"f64"`, `"utf8"` and `"js-string"`. It
breaks the projects that set them, here and in `gleam-stdlib` and sgleam, and
costs less now than after the first push. The external types `I32` and the
others, in the code of Gleam, stay.
