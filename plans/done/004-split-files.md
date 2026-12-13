<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# One subject in each file of the backend

Status: done, 2026-12-13, last commit 3228cadb0

Reviewed on 2026-12-13 by a subagent, which did the whole split by script in a
worktree, to check that it compiles and gives the same programs. It did not
check the commits one by one, nor clippy. It changed the place of some items,
the check by hash, which now uses the programs of the tests of the backend,
and the list of the findings that close only in part.

The second front of the review of the backend: where the code lives. This plan
only moves code. Types and state, repeated code and names have plans of their
own after it, which are easier to write and to review when each subject is in
one place.

## Problem

- `webassembly.rs` has 7477 lines: the errors, the entry of the backend, the
  `Generator`, and almost everything that it does, from the check of the
  externals to the code of the patterns.
- `builtins.rs` (2237 lines) has the list of the generated functions, and also
  the equality, `inspect`, the start function, the constructors and the copies
  to the linear memory.
- `bit_array.rs` (2184 lines) mixes the routines on the bytes, the bit array
  expressions and the bit array patterns.
- `instructions.rs` hides code that nothing uses with `#![allow(dead_code)]`
  on the whole module.
- One subject is in several files: the copies to the linear memory are in
  `builtins.rs`, `host.rs` and `instructions.rs`, and the local functions in
  `webassembly.rs` and `monomorphize.rs`.

## Decisions

1. **A file has one subject**, which its `//!` header says in a few lines. The
   subject is something of the language or of the output, such as patterns,
   closures or equality, and not a kind of item, such as "helpers".
2. **The size is a sign, not a rule.** Two files stay at about 1000 lines,
   `inspect.rs` and `host.rs`, as each has one subject.
3. **The files stay in one directory**, as today, each with its part of
   `impl Generator` or `impl Instructions`.
4. **Code only moves.** No item changes its name, its params or its body. What
   may change is the visibility (`pub(super)`, also of the fields of a struct),
   the `use` lines, the header of the file, a comment that says where something
   is, and a path to an item that moved. In a body, such a path is
   `captures::called_or_passed`, or `asserts::` and `runtime::` inside their
   own file, which the lint `unused_qualifications` of the crate does not
   accept. The other is the `include_bytes!` of `BUILTINS_WASM`, relative to
   its file.
5. **The long functions stay whole.** Splitting one changes code, so their
   findings go to the front of the repeated code.
6. **The tests stay where they are.** They test the backend by feature, not by
   file.

## The files

The sizes are the ones of a trial of the whole split, made by a script on
2daa55fba, without the `//!` headers. It compiles, the tests of the backend
pass, and they compile the same bytes. The trial did the split at once, not in
steps, and left `collect_local_functions`, `ANYREF`, `EXTERNREF` and `EXTERN`
where they are.

`webassembly.rs` goes from 7477 to about 820 lines. It keeps the `mod` lines,
`HOST` and its constants, the names of the generated functions, `Error`,
`validate_module`, `module`, `program_modules`, and `Generator` with `new`,
`compile`, `generate`, `module_package`, `wasm_local` and the functions of the
current file and line.

New files:

| File | Lines | What it has | From |
| --- | --- | --- | --- |
| `inspect.rs` | 1020 | `function_inspect` and the `code_*_repr` functions | `builtins.rs` |
| `string_operations.rs` | 810 | `function_string_concat` and the `code_string_*` functions | `string.rs` |
| `expressions.rs` | 790 | statements, expressions, calls, operators, variables, `let` | `webassembly.rs` |
| `words.rs` | 780 | `WordsType`, `push_words` and the routines on the bytes of a bit array | `bit_array.rs`, `instructions.rs`, `builtins.rs` |
| `bit_array_patterns.rs` | 680 | the patterns of bit arrays | `bit_array.rs` |
| `constants.rs` | 640 | `WasmConst`, the module constants, `function_constants` | `webassembly.rs`, `builtins.rs` |
| `wasm_types.rs` | 630 | `WasmType`, `val_type`, the structs, the rec groups and the constants of types | `webassembly.rs`, `js_string.rs`, `dynamic.rs`, `host.rs` |
| `custom_types.rs` | 590 | `CustomType`, `Variant`, `is_struct`, `labels`, the types of the prelude and the external ones | `webassembly.rs`, `builtins.rs` |
| `functions.rs` | 520 | the module functions, `var`, `StaticTarget`, `static_target_id`, `bind_pattern_variables` | `webassembly.rs` |
| `patterns.rs` | 460 | the patterns and `let assert` | `webassembly.rs` |
| `local_functions.rs` | 430 | `LocalFunction`, the function literals and their captures | `webassembly.rs`, `monomorphize.rs` |
| `host_classes.rs` | 350 | the conversion between the custom types and the classes of JavaScript | `host.rs` |
| `numbers.rs` | 430 | `IntType`, `FloatType` and their instructions, with the macros `int_op!`, `float_op!` and `float_unop!` | `instructions.rs` |
| `unions.rs` | 340 | `UnionFieldLayout` and the types of a union | `webassembly.rs` |
| `equality.rs` | 340 | `Eq`, `function_eq` and the `code_*_eq` functions | `builtins.rs`, `instructions.rs` |
| `case.rs` | 340 | the subjects, the clauses and the guards | `webassembly.rs` |
| `closures.rs` | 320 | `ClosureType`, the closures and their adapters | `webassembly.rs` |
| `memory.rs` | 260 | the copies between the linear memory and the strings and bytes, `write_byte`, `mem_arg` | `builtins.rs`, `host.rs`, `instructions.rs`, `glue.rs` |
| `types.rs` | 290 | what is asked of a Gleam type, its names, `TypeKey` | `webassembly.rs`, `builtins.rs` |
| `constructors.rs` | 220 | the functions of the constructors, `constructed` | `builtins.rs` |
| `literals.rs` | 190 | the check that the numeric literals fit | `webassembly.rs` |
| `echo.rs` | 180 | `echo` | `webassembly.rs` |
| `hooks.rs` | 140 | the functions given in `[webassembly]`: `echo`, `inspect`, `start` | `webassembly.rs` |
| `start.rs` | 90 | the start function and `_start` | `builtins.rs`, `webassembly.rs` |

Files that exist and receive code:

| File | Lines | What it receives |
| --- | --- | --- |
| `externals.rs` | 215 to 650 | `ExternalModule`, the checks of the external functions, `function_external`, `function_host` |
| `runtime.rs` | 180 to 360 | `represent`, `runtime_type`, `runtime_function` and the like, from `webassembly.rs` and `dynamic.rs` |
| `asserts.rs` | 320 to 550 | `assert` and `asserted_operand`, `assert_function` |
| `overflow.rs` | 217 to 290 | `checked_int_bin_op`, `guard_int_operation`, `divisor_is_safe` |
| `specialization.rs` | 586 to 660 | `called_or_passed`, `CallUses` and `stores_arguments`, from `captures.rs` |
| `environment.rs` | 137 to 180 | `is_environment_param`, `is_environment_result`, `is_wasm_number` and `is_environment_module` |
| `host.rs` | | `host_module_path` and `build_directory` |
| `builtins.rs` | | `builtin_type`, `builtin_val_type`, `get_function_builtin_external` |
| `link.rs` | | `BUILTINS_WASM` |
| `string.rs` | | `string_tag`, `BytesType`, `bytes_new`, `bytes_get`, `bytes_set`, `push_bytes` |

What is left of the big ones: `host.rs` about 1050 lines, `bit_array.rs` 830,
`instructions.rs` 660, `string.rs` 630 and `builtins.rs` 600.

Some items stay, though what is next to them leaves:

- `host_import` in `host.rs`: the panics, the environment and the conversion of
  functions call it, not only the classes.
- `code_never` in `builtins.rs`: the equality, `inspect` and the hash use it.
- `MAX_LITERAL_INT_SIZE` in `bit_array.rs`: the expressions and the patterns
  use it.
- `delegate!`, `binop!` and `unop!` in `instructions.rs`, where all their uses
  are.

`push_bytes` and `push_words` read a data segment, not the linear memory, so
they go with the type that they create. The header of `hooks.rs` says that
the `Hooks` of `runtime.rs` are another thing, the one of `literals.rs` that it
only checks literals, and the one of `asserts.rs` that the file has both the
code of `assert` and the option `assert`.

The types `ANYREF`, `EXTERNREF`, `EXTERN`, `FUNCREF` and `BOOL_VALTYPE`, now in
four files, go to `wasm_types.rs`.

## Steps

One commit per new file, with what it receives, in this order:

1. Remove the methods that nothing uses, `br_table`, `f64_store`,
   `bytes_copy`, `i32_div_s` and `i64_div_s`, with the `#![allow(dead_code)]`
   that hides them, and its name in `PENDING.md`. In a second commit, put back
   the doc comments that are on the wrong item, such as the one of
   `qualified_type_name`, above `is_instance`. These two are the only commits
   that are not a move.
2. `instructions.rs`: `numbers.rs`, `words.rs`, `memory.rs`.
3. `builtins.rs`: `equality.rs`, `inspect.rs`, `constructors.rs`.
4. `bit_array.rs`, `string.rs` and `host.rs`: `bit_array_patterns.rs`,
   `string_operations.rs`, `host_classes.rs`.
5. `webassembly.rs`, the types: `types.rs`, `wasm_types.rs`, `unions.rs`,
   `custom_types.rs`, `closures.rs`.
6. `webassembly.rs`, the functions: `hooks.rs`, `start.rs`, `literals.rs`,
   `functions.rs`, `local_functions.rs`, `constants.rs`, and the moves to
   `externals.rs`, `runtime.rs`, `environment.rs`, `specialization.rs`,
   `host.rs`, `builtins.rs`, `link.rs` and `string.rs`, one commit for each.
7. `webassembly.rs`, the code: `expressions.rs`, `case.rs`, `patterns.rs`,
   `echo.rs`, and the moves to `asserts.rs` and `overflow.rs`.
8. `AGENTS.md`: the rule of one subject per file and where the entry is. The
   findings that this plan closes leave `plans/review-findings.md`.

Each commit compiles alone: a file inside `webassembly/` sees the private
items of `webassembly.rs`, so an item may leave before or after the ones that
it uses.
The `use` of a file that has only an `impl` is a warning, so `webassembly.rs`
gets only its `mod`. `asserts.rs`, `runtime.rs` and `captures.rs` do not have
`use super::*` today, and the first two need more `use` lines.

`pub use` keeps the paths that the rest of the compiler uses, so no file
outside the backend changes. The items that move are `ExternalModule`,
`is_wasm_number`, `is_environment_param` and `is_environment_result`, all used
by `analyse.rs`. What `error.rs`, `codegen.rs` and `project_compiler.rs` use
stays where it is, as do `Lines` and `LinesFunction`, which sgleam uses. The
cli uses nothing.

## Checks

After each commit: the tests of the backend, `cargo fmt --check` and clippy,
with no warning in the backend. The format is fixed with `rustfmt` on the files
of the backend, as `cargo fmt` also changes `dependency.rs`, of the upstream.

Two checks tell that the code only moved:

- The programs that the tests of the backend compile are the same bytes as the
  ones of the commit before the moves. A patch that is not committed makes
  `codegen_in`, of `tests.rs`, write each result, the bytes or the error, to a
  file named by the hash of its package, sources and config. It gives 915
  results on 2daa55fba, the same in two runs, with many configs.
- A script compares the lines of the backend before and after, sorted, without
  `pub(super)`, the `use` and `mod` lines, the `//!` headers and the spaces.
  What differs is read by hand: the `impl` lines, the paths of decision 4, and
  some 30 signatures that `pub(super)` makes `rustfmt` break.

The second does not see a comment or an attribute that leaves its item, so the
diff is read for that.

At the end, the programs of `test/language` are compared by hash too: 45
modules, the same in two runs, but with only one config. Also
`make -C test/language webassembly`, the tests of
`builtins-wasm` and the rest of `cargo test -p gleam-core`.

## Options

- **Directories**, such as `types/`, `code/` and `runtime/`: the backend goes
  from 26 to 50 files, which is a lot for one directory. But `pub(super)` would
  stop reaching the rest of the backend, so it would become
  `pub(in crate::webassembly)` in hundreds of functions, and each file would
  need a choice of directory that several do not have, as `closures.rs`, which
  is types and code. Not chosen.
- **Fewer and larger files**, such as `types.rs` with `wasm_types.rs`,
  `custom_types.rs` and `unions.rs`: about 1800 lines. Not chosen.
- **Split the long functions on the way**: the check by hash would still hold,
  but the diff could not be read as a move. Not chosen.
- **Split `runtime/bit_array.gleam`** (F180): the text codecs would have to
  declare the external functions on bytes again. Not chosen.

## Findings

Closed by this plan: F043, F050, F066, F076, F239, F249 and F250 of
`plans/review-findings.md`. F050 asks for the static targets in
`specialization.rs`; they go to `functions.rs`, as the calls and the constants
use them too.

Closed in part, by the move alone, with what is left:

- F004: a free function, and `name()` in the two types of numbers.
- F010: the functions that should be methods of `LocalFunction` and `Scope`.
- F092: the `MemArg` that `mem_arg` would give.
- F106: a constant for the heap type of `extern`.
- F116: the names with a `_` prefix.
- F127: `Rc<Monomorphizer>`.
- F141: one polarity for value and called.
- F146: `runtime_named_type` as a free function that the others use, and
  `runtime_function_id` with `function_runtime`.

The rest of these, and the findings that ask to split or change a function
(F005, F017, F030, F037, F038, F065, F072, F073, F085, F086, F087, F100, F101,
F103, F107, F123, F124, F145, F149, F156, F157, F164 and F222), go to the
section "Repeated decisions", for the fourth front. F208 does not hold anymore,
as `codec.rs` is gone, and F180 is refused.

## What landed

`webassembly.rs` went from 7477 to 809 lines, and the backend from 26 to 50
files. The largest are `host.rs` (1034) and `inspect.rs` (1029). There is one
commit for each new file, and one for each file that received code.

Each commit that moves code was checked with the 736 tests of the backend,
clippy and the 915 results that the tests compile, which are the same bytes as
before. At the end, the 45 programs of `test/language` are the same bytes too.
A script compared the items of the backend, without `pub(super)` and spaces: of
844, the ones that changed are the paths of decision 4, the place of three doc
comments, and the three methods removed by name. The other two removed ones
were made by a macro.

Different from the plan:

- `size_operation`, `push_codepoint_size` and `push_size` stay in
  `bit_array.rs`, as the expressions use them too.
- The walk of a `List(String)`, `string_list_for_each` and the like, went to
  `string_operations.rs`, with the joins that use it.
- The lines in `plans/review-findings.md` are the ones after the move, found by
  the name of each item. F095, F098, F110, F162 and F238 left it too, as their
  code is gone.

`/code-review medium` found nothing. The cleanup review, made by two subagents
and not four, as a move has no new logic, found the items above, some
visibility wider than needed, and headers that were not exact. The test of the
copyright notices failed since the plan before this one, and was fixed.
