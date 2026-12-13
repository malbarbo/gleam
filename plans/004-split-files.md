<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# One subject in each file of the backend

Status: draft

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
   may change is the visibility (`pub(super)`), the `use` lines, the header of
   the file, and a comment that says where something is.
5. **The long functions stay whole.** Splitting one changes code, so their
   findings go to the front of the repeated code.
6. **The tests stay where they are.** They test the backend by feature, not by
   file.

## The files

The sizes are estimates, made by a script that sums the lines of the items of
2daa55fba.

`webassembly.rs` goes from 7477 to about 800 lines. It keeps the `mod` lines,
`HOST` and its constants, the names of the generated functions, `Error`,
`validate_module`, `module`, `program_modules`, and `Generator` with `new`,
`compile`, `generate` and the functions of the current file and line.

New files:

| File | Lines | What it has | From |
| --- | --- | --- | --- |
| `inspect.rs` | 1020 | `function_inspect` and the `code_*_repr` functions | `builtins.rs` |
| `string_operations.rs` | 810 | `function_string_concat` and the `code_string_*` functions | `string.rs` |
| `expressions.rs` | 790 | statements, expressions, calls, operators, variables, `let` | `webassembly.rs` |
| `words.rs` | 750 | `WordsType` and the routines on the bytes of a bit array | `bit_array.rs`, `instructions.rs` |
| `bit_array_patterns.rs` | 680 | the patterns of bit arrays | `bit_array.rs` |
| `constants.rs` | 640 | `WasmConst`, the module constants, `function_constants` | `webassembly.rs`, `builtins.rs` |
| `wasm_types.rs` | 620 | `WasmType`, `val_type`, the structs and the rec groups | `webassembly.rs` |
| `custom_types.rs` | 560 | `CustomType`, `Variant`, the types of the prelude and the external ones | `webassembly.rs` |
| `functions.rs` | 460 | the module functions, `var`, `StaticTarget` | `webassembly.rs` |
| `patterns.rs` | 450 | the patterns and `let assert` | `webassembly.rs` |
| `local_functions.rs` | 380 | `LocalFunction`, the function literals and their captures | `webassembly.rs`, `monomorphize.rs` |
| `host_classes.rs` | 360 | the conversion of the custom types to the classes of JavaScript | `host.rs` |
| `numbers.rs` | 420 | `IntType`, `FloatType` and their instructions | `instructions.rs` |
| `unions.rs` | 340 | `UnionFieldLayout` and the types of a union | `webassembly.rs` |
| `equality.rs` | 340 | `Eq`, `function_eq` and the `code_*_eq` functions | `builtins.rs`, `instructions.rs` |
| `case.rs` | 330 | the subjects, the clauses and the guards | `webassembly.rs` |
| `closures.rs` | 310 | `ClosureType`, the closures and their adapters | `webassembly.rs` |
| `memory.rs` | 280 | the copies between the linear memory and the strings and bytes | `builtins.rs`, `host.rs`, `instructions.rs` |
| `types.rs` | 270 | what is asked of a Gleam type, its names, `TypeKey` | `webassembly.rs`, `builtins.rs` |
| `constructors.rs` | 220 | the functions of the constructors, `constructed` | `builtins.rs` |
| `literals.rs` | 190 | the check that the numeric literals fit | `webassembly.rs` |
| `echo.rs` | 180 | `echo` | `webassembly.rs` |
| `hooks.rs` | 140 | the functions given in `[webassembly]`: `echo`, `inspect`, `start` | `webassembly.rs` |
| `start.rs` | 90 | the start function and `_start` | `builtins.rs`, `webassembly.rs` |

Files that exist and receive code:

| File | Lines | What it receives |
| --- | --- | --- |
| `externals.rs` | 215 to 650 | `ExternalModule`, the checks of the external functions, `function_external`, `function_host` |
| `runtime.rs` | 180 to 350 | `represent`, `runtime_type`, `runtime_function` and the like, from `webassembly.rs` and `dynamic.rs` |
| `asserts.rs` | 320 to 550 | `assert` and `asserted_operand`, `assert_function` |
| `overflow.rs` | 217 to 280 | `checked_int_bin_op`, `guard_int_operation`, `divisor_is_safe` |
| `specialization.rs` | 586 to 650 | `called_or_passed`, `CallUses` and `stores_arguments`, from `captures.rs` |
| `environment.rs` | 137 to 180 | `is_environment_param`, `is_environment_result`, `is_wasm_number` and `is_environment_module` |
| `host.rs` | | `host_module_path` and `build_directory` |
| `builtins.rs` | | `builtin_type`, `builtin_val_type`, `get_function_builtin_external` |
| `link.rs` | | `BUILTINS_WASM` |
| `string.rs` | | `string_tag` |

What is left of the big ones: `host.rs` about 1020 lines, `bit_array.rs` 830,
`instructions.rs` 700, `builtins.rs` 590 and `string.rs` 570.

The types `ANYREF`, `EXTERNREF`, `EXTERN`, `FUNCREF` and `BOOL_VALTYPE`, now in
four files, go to `wasm_types.rs`.

## Steps

One commit per new file, with what it receives, in this order:

1. Remove the methods that nothing uses, `br_table`, `f64_store`,
   `bytes_copy`, `i32_div_s` and `i64_div_s`, with the `#![allow(dead_code)]`
   that hides them. It is the only commit that is not a move.
2. `instructions.rs`: `numbers.rs`, `words.rs`, `memory.rs`.
3. `builtins.rs`: `equality.rs`, `inspect.rs`, `constructors.rs`.
4. `bit_array.rs`, `string.rs` and `host.rs`: `bit_array_patterns.rs`,
   `string_operations.rs`, `host_classes.rs`.
5. `webassembly.rs`, the types: `types.rs`, `wasm_types.rs`, `unions.rs`,
   `custom_types.rs`, `closures.rs`.
6. `webassembly.rs`, the functions: `hooks.rs`, `start.rs`, `literals.rs`,
   `functions.rs`, `local_functions.rs`, `constants.rs`, and the moves to
   `externals.rs`, `runtime.rs`, `environment.rs` and `specialization.rs`, one
   commit for each.
7. `webassembly.rs`, the code: `expressions.rs`, `case.rs`, `patterns.rs`,
   `echo.rs`, and the moves to `asserts.rs` and `overflow.rs`.
8. `AGENTS.md`: the rule of one subject per file and where the entry is.

`pub use` keeps the paths that the rest of the compiler uses, such as
`webassembly::ExternalModule`, so no file outside the backend changes.

## Checks

After each commit: the tests of the backend, `cargo fmt --check` and clippy,
with no warning in the backend.

Two checks tell that the code only moved:

- The programs of `test/language` are the same bytes, compared by hash with
  the ones of the compiler of the commit before the moves.
- A script compares the lines of the backend before and after, sorted, without
  `pub(super)`, the `use` and `mod` lines, the `//!` headers and the spaces.
  What differs is read by hand.

At the end, also `make -C test/language webassembly`, the tests of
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

Closed by this plan: F043, F050, F066, F076, F106, F141, F146, F239, F249 and
F250 of `plans/review-findings.md`. Closed in part, by the move alone: F004,
F010, F092, F116 and F127.

The rest of these, and the findings that ask to split or change a function
(F005, F017, F030, F037, F038, F065, F072, F073, F085, F086, F087, F100, F101,
F103, F107, F123, F124, F145, F149, F156, F157, F164 and F222), go to the
section "Repeated decisions", for the fourth front. F208 does not hold anymore,
as `codec.rs` is gone, and F180 is refused.
