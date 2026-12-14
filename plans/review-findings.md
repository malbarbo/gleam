<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Findings of the review of 2026-10-29 that are still open

This is not a plan: it is the input for the plans of the five fronts of the
review. 228 of the 262 findings still hold, in whole or in part, on ea1bf3578.
The lines are the ones of that commit, or, in the files of the backend, the
ones after plan 004, which moved the code. Several findings describe the same
problem from different files. Each one says what is left and a proposal, which
the plan of the front may refuse.

Agents checked each finding against the code. Others then tried to refute the
open bugs, and the closed findings of high or medium severity. The rest was
checked only by sample. A plan checks a finding again before it uses it, and
deletes it from this file when it closes it.

## Interface to the outside

- **F090**, low, `compiler-core/templates/wasm_host.mjs:264`: string.inspect
  of a host object that holds a Dict of the stdlib shows the internals of the
  Dict. Pass the Dict class and its fold to the inspect of the host, as `kind`
  and `entries` already receive them, and print dict.from_list([...]).
- **F207**, low, `builtins-wasm/src/lib.rs:118`: Two exports merged by LTO
  would lose one name in silence. Let link.rs keep all the names of a
  function, or fail when an index has two.
- **F246**, low, `compiler-core/templates/wasm_host.mjs:150`: The codes of
  kind are kept equal by hand in two files and documented only in js.gleam.
  Add a comment in the host that points to that list, or name the codes on
  both sides.

## Names and params

- **F013**, low, `compiler-core/src/webassembly/externals.rs:439`: The two local names
  say the opposite of the fields of the error. Rename them to declared and
  exported.
- **F023**, low, `compiler-core/src/webassembly/unions.rs:220`: The name hides that
  the function records a constructed variant. Rename it to
  constructed_union_subtype_index, return a named struct with the supertype,
  the subtype, the variant index and the field types, and use that index
  instead of the second search.
- **F024**, low, `compiler-core/src/webassembly/custom_types.rs:407`: The ast of the
  prelude List names type variables that do not exist, and the index of Cons
  is a magic number. Use ast_var("a") and labels rest and first, and add a
  constant for the index of Cons.
- **F028**, low, `compiler-core/src/webassembly/custom_types.rs:479`: A doc comment is on
  the wrong function. Move its first two lines to custom_type_definition.
- **F029**, low, `compiler-core/src/webassembly/constants.rs:354`: The prefix _ marks
  an unused item in Rust, and one name is misspelled. Rename _constant to
  push_constant, is_main_funtion to is_main_function, and the second name in
  closure_adapter to adapter_name.
- **F044**, low, `compiler-core/src/webassembly/functions.rs:169`: The underscore hides
  the difference between the function that looks in the cache or is the fluent
  wrapper and the one that generates the code. Rename them by one scheme,
  taking into account that expression_code already exists.
- **F056**, low, `compiler-core/src/webassembly/functions.rs:385`: Rename to
  is_main_function and for_assignment, use is_some_and and an if in
  string_tag, and rename the underscore functions together with F044.
- **F057**, low, `compiler-core/src/webassembly/types.rs:118`: Move the two lines
  above qualified_type_name. In mangle, build the suffix of a function without
  slicing the name, and treat the spaces the same way in both branches.
- **F079**, low, `compiler-core/src/webassembly/bit_array.rs:23`: Two meanings
  of Bits in one file, and an invariant (zero bits after size) that open
  fields do not protect. Rename the struct to LiteralBits with private fields,
  and put impl Segment and MAX_LITERAL_INT_SIZE next to what they belong to.
- **F115**, low, `compiler-core/src/webassembly/instructions.rs:411`: A no-op
  has the name of the wasm instruction `end` in a builder where the other
  methods emit what they name. Delete it and drop `.end()` from the chains.
- **F125**, low, `compiler-core/src/webassembly/monomorphize.rs:72`: The
  return value is noise in eight callers. Make `bound` return `()`, and
  optionally collapse the links of both types and assert that the lengths are
  equal before each `zip`.
- **F137**, low, `compiler-core/src/webassembly/liveness.rs:42`: The name
  `leaves` is wrong for functions that do not allocate, and `clearable` looks
  like a query but records the local. Rename `leaves` to something like
  `harmless_callees`, make `clearable` a pure query and record `widened` in
  `clear`.
- **F159**, low, `compiler-core/src/webassembly/hash.rs:22`: The comment gives
  a false reason and the name shadows the trait of std. Say that functions are
  equal only when they are the same closure, which has no stable value to
  hash, and rename the enum, with Eq, to names such as HashMethod and
  EqMethod.
- **F175**, low, `compiler-core/src/webassembly/runtime.rs:84`: One
  inconsistent name in a table written by hand. Rename string_tree_is_equal to
  string_tree_equal in runtime/string_tree.gleam and its users. Deriving the
  names from the module is optional.
- **F184**, low, `compiler-core/src/webassembly/runtime/bit_array.gleam:1560`:
  Add `const fnv_offset_basis = -2_128_831_035`, with a comment that it is
  0x811C9DC5 as a signed 32 bit number so that it fits a 32 bit Int, and
  `const fnv_prime = 16_777_619`. Do not use the hex form of the basis.
- **F194**, low, `compiler-core/src/webassembly/runtime/dict.gleam:776`: A
  boolean flag only chooses the order of the arguments of `fun`. In
  dict_combine pass `fun` in one branch and `fn(existing, value) { fun(value,
  existing) }` in the other, and remove the flag.
- **F195**, low, `compiler-core/src/webassembly/runtime/dynamic.gleam:146`:
  dynamic_array takes a List while dynamic_from_array takes an Array. Rename
  only the second, for example to dynamic_tuple, with
  function_dynamic_from_array in dynamic.rs and panic.rs.
- **F196**, low, `compiler-core/src/webassembly/runtime/dynamic.gleam:284`:
  The 8 is a magic number and the error choice is duplicated. Add a named
  constant with a comment that points to the clauses of gleam_stdlib:index/2,
  and one helper that gives the error for a key.
- **F223**, low, `compiler-core/src/config.rs:928`: The values of int, float
  and string break the lowercase convention of gleam.toml. Rename them to i32,
  i64, f32, f64, utf8 and js_string, with the projects that set them. It is a
  change of user-facing format, so the user has to decide it.
- **F241**, low, `compiler-core/src/webassembly/string.rs:154`: The fields of
  the String struct are bare numbers, and these functions bypass Instructions.
  Name the field indexes with constants; building the functions through
  Function/Instructions on first use is optional.
- **F260**, low, `compiler-core/src/webassembly/numbers.rs:8`: Allows that
  are obsolete. Remove the two `#[allow(unused)]` of IntType and FloatType,
  and the pub(super) with no effect in webassembly.rs.
- **F116**, low, `compiler-core/src/webassembly/words.rs:43`:
  Generator methods have a `_` prefix that reads as unused
  in Rust. Rename `_constant`, `_expression` and the others.

## Other

- **F160**, low, `compiler-core/src/webassembly/tests.rs:424`: The test job
  would fail on a pull request or a push to main, because nothing installs
  wasmtime and the cross containers have neither tool. Install wasmtime in
  .github/workflows/ci.yaml and exclude the backend tests in the cross rows.
- **F204**, low, `.github/workflows/ci.yaml:10`: The job for `builtins-wasm`
  exists, but the CI runs only on a pull request or a push to main, so never
  on this branch. Add `sgleam-wasm` to the branches of `push`.
- **F206**, low, `builtins-wasm/ABI.md:203`: Remove the references to the
  missing document and to memchr, replace the 'older exports' paragraph with a
  table of signatures, and describe the lookup by the export section.
- **F215**, low, `compiler-core/src/build/package_loader.rs:171`: gleam check
  and the language server compile all the dependencies again on each build,
  though no program is generated. PackageLoader already has the field codegen:
  CodegenRequired: bypass the cache only when it is Yes.
