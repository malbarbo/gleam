<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Repeated decisions and long functions

Status: done on 2026-12-13, last commit 593ff96fc

Reviewed on 2026-12-13 by three subagents, against 67d3a452c, each with a
prototype in a worktree and the bytes of the programs that the tests of the
backend compile. One did the types and found the crash of `echo`, showed that
the type of the box is shared, and changed the kinds, `Record` and the dispatch.
One did the expressions, the constants, `monomorphize.rs` and `liveness.rs`, and
changed the operators and the patterns. One did the loops, the host and the
runtime, checked that each finding has a place here, refused F148 with a
measurement, and found what `ListCons` alone does not give. The user approved
the plan on 2026-12-13.

The fourth front of the review of the backend: the decisions that the code
takes in more than one place, and the functions that do several jobs. The
names and the params are the fifth. The input is the section "Repeated
decisions and long functions" of `plans/review-findings.md`, and the ones of
"Other" that are about the code of the backend. Each finding was read again
against ceb498715: 18 are closed by the plans before this one.

## Problem

- **What a type is** is decided again by each operation. Equality, hash and
  repr each have a chain of tests to choose the function and a second one to
  write its code, and the impossible cases are panics. That equal values have
  equal hashes depends on two of these chains being kept in step.
- **The variant of a union** is found by the same code in equality, hash, repr
  and the `view` of `Dynamic`: the null variant, the only other variant, or a
  chain of tests of the tag.
- **Where the fields of a value are** (the struct, the index of each field, the
  types) is put together by hand in some 20 places, for tuples, records and
  variants.
- **The binary operators** exist twice, for expressions and for guards, and the
  choice between checked and modular arithmetic four times. The two copies
  differ: a division by a literal checks the divisor in a guard, and outside it
  does not (`PENDING.md`).
- **The access to a field of a record** exists three times, and one of them
  copies `union_field_get` too.
- **The wasm types** made by hand: a reference to a concrete type in some 15
  places, an immutable struct in 5, the search in the cache before adding a type
  in 5. The one of `dynamic_self_box` has the same key as a Gleam type
  `DynamicBox(value: Dynamic)`, but its field is mutable. A program with such a
  record that passes a `Dynamic` to the host declares one type for the two, the
  one added first. No program with a wrong result is known: a record crosses to
  the host as an instance of its class, so the host has none to give back in
  place of the box.
- **A crash of the compiler**: `let x: Foo = todo` and then `echo x`, where `Foo`
  is a type of the standard library without representation, is a panic in
  `function_repr`. Equality and hash report the error.
- **The same loops** over an index or a list, and the same short sequences of
  instructions, such as "return this `Bool` when", are written by hand in many
  files.
- Some functions have more than 150 lines because they do several jobs, such as
  `module_constant`, `_pattern`, `code_custom_type_repr` and
  `eliminate_dead_code`.

## Decisions

1. **What is worth to share.** A decision that has to be the same in two places
   gets one function, whatever its size. A sequence that is only repeated is
   shared when it has three copies or more and a name that says more than the
   code. A long function is split when it has several jobs. A long `match` with
   short arms, a table, or one straight sequence of wasm instructions stays.
2. **`ValueKind`, in `kinds.rs`, is what equality, hash and repr need to know
   about a type:**

   ```rust
   enum ValueKind {
       Int,
       Float,
       String,
       UtfCodepoint,
       Function { params: usize },
       Tuple(Vec<Arc<Type>>),
       Array(Arc<Type>),
       /// An external type `I32`, `I64`, `F32` or `F64`.
       Number(WasmNumber),
       Enum(Vec<EcoString>),
       Struct { custom_type: Rc<TypedCustomType>, args: Vec<Arc<Type>> },
       Union { custom_type: Rc<TypedCustomType>, args: Vec<Arc<Type>> },
       /// A type of the runtime with functions of its own, see `hooks`.
       Runtime(RuntimeType),
       /// The type has no values, or it has no representation and the error is
       /// already recorded.
       Never,
   }
   ```

   `value_kind(type_)` gives the type that represents `type_`, which is in the
   key of the generated function, and its kind. The order of
   its tests matters: the representation is the first, and the hooks come before
   the custom types, as `Dynamic` is a union, and before `Never`, which is a
   `JsValue` with a JavaScript host. `AnyRef`, `Words` and `Cell` have none of
   the three operations, so they are not a kind, and `value_kind` has the only
   panic for them. A type without representation is a `Never`, because the three
   would treat the two the same: no code is generated after the error.

   Each of the three has one exhaustive `match`, whose arms generate the
   function, so the code of the body has no second one. The text of a list, and
   the one of a list of integers, stay tests in the arm `Union` of repr.
   `val_type`, `dynamic.rs` and `host.rs` do not use it:
   the first checks limits and records errors, and the other two ask which Gleam
   type it is, not how it is stored. They share `RuntimeType`, an enum of the
   types of the runtime that the compiler knows (`Dict`, `StringTree`, `Bits`,
   `Dynamic`, `JsValue`), in place of the comparisons of module and name. It has
   only the types with hooks, so each one gives its hooks without an `Option`,
   and replaces the table `HOOKS`. `Array` is not one of them.
3. **`Record` is where the fields of a value are:** `type_index`, and one list
   with the type and the index of each field, as two lists could have different
   lengths. It is made by `tuple_record`, `struct_record` and `variant_record`.
   The functions that take the three apart take it, by value, because the code
   of the function of a constructor can be generated later (see
   `get_function_constructor`). `variant_record` does not record that the
   program constructs the variant: the places that call
   `mono_union_subtype_index`, such as the patterns, also call `constructed`,
   to keep the bytes, until step 14.
4. **One dispatch on a union**, in `unions.rs`: `union_functions` gives the
   function of each variant that is not null, through a callback that gets its
   `Record`, and `union_tail_call` writes the choice with tail calls and an
   `unreachable` at the end. The result of the first has an enum, as
   `UnionTag`: the only other variant, or the supertype and the variants with
   their tags, so nothing checks that there is exactly one. The second gets the
   tag in a local, because equality has already read it. The null variant stays
   in each operation. These functions do not count in the depth of the calls
   (see `stack`), so a tail call adds no code. `host_classes.rs` computes an
   index, and stays apart.
5. **One function for a binary operator**, `binary_operation` in `operators.rs`,
   over an `Operand`, an expression or a guard, which gives its type, its
   place, its local variable and whether it is a literal divisor that needs no
   check. `int_operation` is the only place that chooses between checked and
   modular arithmetic, also for the negation and the sizes of bit arrays, so
   `size_operation` and `guard_int_operation` are removed. `IntOperation::Div`
   has the two locals that the modular division reads again, so a division
   without them cannot be written. The functions that check are then found by
   their name with `function_once`, and the map `checked_int` is removed. `&&`
   and `||` stay apart, because only the ones of expressions have a tail
   position, with patterns of their own before the one of the other operators.
   A division in the size of a pattern is not checked today, and stays so: with
   `int_overflow = "fail"`, the smallest `Int` divided by -1 does not match, and
   anywhere else it fails. It goes to `PENDING.md`.
6. **`record_field_get`**, in `unions.rs`, replaces the record on the stack by
   its field, for an expression and for a guard. It has the only panic for a
   type without fields, and is the only user of `union_field_get`.
7. **The definition of a wasm type comes from its key**: `declare_type(key)`
   looks for the type and adds it, so the key and the type cannot disagree. It
   also takes the id reserved for a type in a cycle. The box of `Dynamic` gets a
   kind of its own. The closures leave the keys for a map of their own in
   `WasmTypes`: a closure is two types in a rec group, a kind that
   `declare_type` could not add. The key of an array has no name, as arrays of
   different Gleam types share it, so `array_type_index` names the new type.
8. **The loops have a function**, in `instructions.rs`: `loop_until(done,
   body)`, `for_index(i, limit, body)`, with the limit in a local, and
   `list_for_each(cons, list, body)`, where the body reads the item with
   `list_first`, as it may push other values before it. `js_string.rs` writes
   on the builder of walrus, so `loop_until` is a free function over it, which
   the method of `Instructions` calls. Inside the body, `id()` is the loop, for a
   branch to the next iteration. They cover 17 of the 31 loops. The others leave
   from the middle or return, and stay. `ListCons` is made of the `Record` of the
   `Cons`, and does not record that the program constructs it.
9. **What is left out**, each with its reason:
   - F248, the decision tree of the analyser: a new way to generate `case`, not
     a repetition. The one of JavaScript has 2567 lines. It goes to
     `PENDING.md`, as a plan of its own, for speed.
   - F191, a builtin to count bits: an optimisation, to `PENDING.md`.
   - F145 in part: the hash of a null variant without the fields of unit types
     saves 10 lines, but changes the order of a `Dict` with such keys.
   - F187, F188 and F185: an allocation or a closure in each step of `Dict`,
     or a function for one comparison. F080 and F232 in part: to lower a string
     through `_string_to_memory` would convert a `JSString` twice.
   - F033, F051, F114, F154, F178, and parts of F018, F022, F072, F075 and
     F113: the copies are short, or differ where it matters.
   - F082 and F257: plan 005 refused a typed key for each function and a second
     enum of the builtins.
   - F101: one straight sequence.
   - F118, `Builtins::parse`: one `match` with a short arm for each section.
   - F127, F173 and F216: only the time of the compiler or of the tests, which
     nobody measured as a problem.
   - F218, F219 and F225: a few lines inside code of the upstream, or maps with
     a user each.
   - F148, the cast of an `Array` to `Dynamic` in Gleam: it gives the same
     values in a prototype, but goes through two lists, and adds 1764 bytes to a
     program of 144,085 that casts a caught failure, whose arguments are an
     `Array`. With `for_index`, the loop in wasm is short.
   - F116, a prefix in names: the fifth front.

## Steps

One commit for each change. After each one: `rustfmt` of the changed files,
clippy, the tests of the backend, and the programs that these tests compile are
the same bytes as before, except in the steps marked with **bytes**. There are
four waves, each with its review at the end.

Wave 1, the types:

1. The shapes used everywhere: `if_` without its first param, always
   `InstrSeqType::Simple(None)`; `end`, which does nothing, removed;
   `return_if(bool)` (21 places); `advance(dest)`; `call_optional`;
   `wasm_locals`; `mem_arg` in all places (F092). Then the loops of decision 8,
   without the lists (F102, F152), as steps 6 to 8 write the same functions
   again. `ascii_prefix` stays, as it has two exits.
2. The box of `Dynamic`, with a test that fails before it: in a program with
   `DynamicBox(value: Dynamic)` and a function of the host that takes a
   `Dynamic`, `wasm_type_names` gives `DynamicBox` twice. **bytes** only in the
   programs with such a type.
3. `ref_type`, `immutable_struct`, `declare_type`, the name of a field and the
   constant for the heap type of `extern` (F020, F021, F022 in part, F026, F106).
4. The types of the runtime: the names of its modules in `runtime.rs`,
   `runtime_named_type` as a free function, `dynamic_type()` and the others, and
   `RuntimeType` (F008, F093, F146, F149, F157, F165, F243, F261), and the
   constants of `Never` (F015).
5. `Record`.
6. The crash of `echo`, with a test that fails before it, in a commit of its own.
   Then `ValueKind` in equality, hash and repr; `Repr(ValType, TypeKey)` in place
   of 8 variants; `hash_combine`; `only_param` (F060, F068, F142, F144, F158,
   F229, F251). The function that F068 asks for, which chooses between
   `get_function_constructor` and `get_function_builtin`, is not needed: only the
   arm `Struct` calls the first. `is_struct` and `WasmExternal::to_str` are
   removed, as nothing uses them.
7. The dispatch on a union (F061, F228). **bytes**: repr and `view` call the
   function of a variant with a tail call, equality ends with `unreachable`, and
   `view` asks for no struct for the null variant. In a prototype of steps 5 to
   7, 81 of the 1005 programs of the tests changed, each one smaller, 612 bytes
   in total.
8. `inspect.rs`: the repr through a function of Rust, one function for each kind
   of type, and `Escape` (F064, F065, F236). The function gets the name of the
   repr, which is in the program. **bytes** only for the external numbers, the
   order: their repr asks for `_string_to_memory` and does not use it.

Wave 2, the expressions:

9. `record_field_get` (F032, F048). The record is generated before its type is
   asked for. The programs of the tests are the same: walrus sorts the types
   that are not in a cycle. With types in a cycle the order can change.
10. The operators, in three commits (F047): the guards make the function of an
    equality, or of `<>`, after the operands, **bytes**, only the order; the
    shared function; the literal divisor of a guard, **bytes**, which closes an
    item of `PENDING.md`. No test has such a guard. The last commit needs one
    that fails before it, on the code of `n % 2 == 0`, and one that compares the
    guard with the expression: the divisors 2, -2, 0 and -1, 2.5, 0.0 and -0.0,
    and constants of the module, which keep the check in the two. The smallest
    `Int` divided by -1 wraps, or fails with `int_overflow = "fail"`. In a
    prototype, the first commit changed 15 of the 2797 programs of the tests, and
    the other two none.
11. `_pattern`: a function for the lists, the constructors and the string
    prefixes, and `&mut Scope` in all of them and in the patterns of bit arrays.
    Each function would have 8 params, one more than clippy allows, so the scope
    and the target of the failure go together in a struct, `Match`.
    `clause_patterns` still starts from a copy of the scope for each clause and
    alternative, so the variables of a pattern that fails reach no other one.
12. `expression_call` in the direct call and the call of a closure, with the
    builtins emitted in place that need locals in `stdlib.rs` (F037), and `Shift`
    in place of a `bool` (F168). The pipeline and the update of a record out of
    `expression_code`. The second loses its `match` on the type, which only
    panics: `static_callee` already fails for what is not a constructor.
13. `assert` (F038): `&&` and the failure get functions, and the `match` on the
    asserted expression stays one, as in a second one `&&` could be taken for an
    operator that evaluates its two operands. The value of an `echo`, the known
    arguments of a specialization (F123), `is_value` in `Reference` in place of
    `called` (F141), the methods of `LocalFunction` (F010), and one function for
    the params of a function in place of `params_locals` and `with_params`,
    which gives their locals and a scope with them. The captures are added to
    that scope after the params, as no capture has the name of a param.

Wave 3, the data and the host:

14. Two commits. `ListCons` and `list_for_each` (F153, F231), also in the pattern
    of a list, **bytes**, only the order. Then only what makes a value records
    that the program constructs its variant: the function of a constructor and a
    constant of a record. A pattern, the access to a field, the type of a value
    with an inferred variant and the literal `[]` do not. **bytes**: a program
    loses the functions of the variants and lists that it only reads. It needs a
    test with a list that is never constructed, read by a pattern, compared and
    shown. In a prototype, 63 of the 2797 programs of the tests are smaller and
    three are larger, by 48 bytes or less, 33,992 bytes less in total.
15. The strings: the comparison of the units (F096), with the loop for the
    equality, `starts_with` and `ends_with`, and only its test for
    `string_find`, which goes on with the next candidate; the units of UTF-16
    (F103), the constructor of `Utf8String` (F100), and the words (F075 in part).
16. `array.rs` (F155, **bytes**, only the order, and F156) and `numbers.rs`
    (F112, F113 in part).
17. `host.rs` and `host_classes.rs`: the closures passed to a call, the cast
    that gets a field, `VariantLayout`, and a function for each direction (F085,
    F086, F087, F088). **bytes**, only the order: the conversion to JavaScript no
    longer asks for the functions that only the other direction uses.
18. `bit_array.rs` and `bit_array_patterns.rs` (F072 in part, F073, F078).
19. `dynamic.rs` (F150), and a test that casts to `Dynamic` a caught failure with
    arguments, the only value of a program whose cast has an `Array`: no test of
    the backend does it.

Wave 4, the rest:

20. `constants.rs`. `add_const_at_start(name, val_type, export)` gets its first
    value from `const_expr_zero`, for the 8 constants that the start function
    sets (F017). The one that names another constant gets its type from
    `val_type`, in place of 6 branches (F025). The constant of a record and the
    one of a function get functions of their own, and the elements that are
    stored come from the `Record` of step 5 (F018 in part). The programs of the
    tests are the same.
21. `monomorphize.rs` and `types.rs`: an exhaustive `match` in `type_` (F119), an
    enum for the two passes of `bind_pattern_variables` (F124), and
    `any_variable(type_, predicate)`, the only walk for `is_generic_type`,
    `has_free_variables` and `free_variables` (F126).
22. `link.rs` (F107): `eliminate_dead_code` becomes `link`, with functions for
    what the stubs reach and for the table and the data. `add_memory` and
    `export_memory` take the module and no `Linker`, because `link` consumes it
    and the memory can be a new one. `liveness.rs` (F136, F242): one `Visitor` of
    walrus collects the `Facts` of each function, once: the calls, the
    allocations, the loops and the sets. The four walks stop early and this one
    does not, which changes no answer: a function with a loop or a `try` is
    neither a leaf nor analysed, so its other facts decide only if it allocates,
    and a `try` counts as an allocation. `assert_non_null` and the analysis,
    which change the code, stay by hand. The time to compile a program is
    measured before and after it.
23. `externals.rs` (F005), which changes the text of the error of a function of
    WASI to the form of the other ones, `literals.rs` (F004), with the `name()`
    of step 16, `custom_types.rs` (F030), where the export comes right after
    `types()` to keep the bytes, and the `allow` of `webassembly.rs` (F016).
24. The runtime in Gleam: `bit_array.gleam` (F176, F179 in part, F182),
    `js.gleam` (F190), `dict.gleam` (F197), and `_lift_string` through
    `_memory_to_string`, with a function for the new memory of `cabi_realloc`,
    which is asked for in three places (F080 in part). **bytes**, measured with
    `benchmark/webassembly`. In a prototype, the call in `_lift_string` has no
    cost above the noise in `int.to_string` (16.3 ns before and 16.6 after with
    `I64`, 15.6 and 15.9 with `I32`), and a program has some 53 bytes less, or 37
    more when it does not have `_memory_to_string` yet.
25. The tests: the walk of the names, `WasmOutput` (F170, F171), and the tests of
    a failure, which pass today when the program traps (F174): `run_fail`, with
    three users, and `run_fail_stderr` check that the status is 1, as it is 134
    for a trap, and `run_fail` takes the text that it expects.
26. The errors of the backend in `error.rs`: first a snapshot of the text of each
    one, as today only the one of a reserved module name has it, then a function
    of their own, and then their text wrapped (F222), without the lines
    `Expected` and `Got`.

When the plan closes, its findings leave `plans/review-findings.md`, and so do
the ones closed before it: F003, F009, F034, F035, F042, F055, F062, F122, F130,
F138, F164, F166, F172, F181, F183, F198, F203 and F230.

## How to check

- The comparison of the programs of the tests, as in plans 004 and 005. A step
  that changes the bytes is compared by the name and the text of each function,
  and its commit message says what changed. Each program is compiled with its
  own configuration, with `I64` and `int_overflow = "fail"`, and with
  `JSString`, as many helpers have a case for each one.
- Two differences are not a change of the code: the order of `elem declare`,
  which depends on the ids of the functions, and the positions in the names of
  locals and anonymous functions, which a new line in a file of
  `runtime/*.gleam` changes in each program that uses the file.
- The size of all the programs, in total, must not grow in steps 7, 10 and 14.
- The benchmark runs before and after step 24, in the two representations of
  `Int`. It does not need to run for wave 3, where the functions that stay have
  the same code; if one of them changes, it runs for that step. It has no case
  for `JSString`, `string.compare`, the equality of arrays or `js.gleam`. Its
  `gleam.toml` takes the standard library from `../../../gleam-stdlib`, so it
  does not run in a worktree elsewhere.
- At the end of each wave, `make -C test/language webassembly`; at the end, the
  tests of `builtins-wasm` and `cargo test -p gleam-core` too.

## Options

- **A trait for the operations of a type**, with equality, hash and repr as its
  implementations, in place of `ValueKind`. One more layer, when a `match`
  already makes the compiler check that no kind is missing.
- **One classification for `Dynamic` and the host too.** They treat `Bool`,
  `Nil`, `List` and `Result` apart, and equality does not: the enum would have
  variants that most of its users join again.
- **Wasm functions in place of the shared sequences**, such as a function that
  compares the units of two strings. Less code in the program, but a call in each
  candidate of a search.
- **The decision tree of the analyser now**, before splitting `_pattern`. The
  split is small, and a plan for the tree needs a measurement first.

## What landed

The 26 steps, from 893855d59. The programs that the tests compile were compared
before and after each commit that can change them, with three configurations for
each one, 2652 outputs at the end. At the end, `cargo test -p gleam-core` (4357
and 2), `make -C test/language webassembly` (497) and the tests of
`builtins-wasm` (14) pass.

Closed: the findings that the steps name, the ones that decision 9 refuses, and
the 18 closed before the plan. All left `plans/review-findings.md`. F116 went to
the section of the fifth front, and F248 and F191 to `PENDING.md`.

Different from the plan:

- Step 5 changed the order and the names of the types in 172 programs.
- Only `constructed_value` records that a constructor has values, and
  `constructed` is private. The plan had two places for it.
- Waves 2 and 3 had one review.

The size of the programs and their time:

- The literal `[]`, and what only reads a value, no longer make a constructor
  count as used (step 14): 166 outputs changed, 33,259 bytes less in all.
- The helpers of `js.gleam` (step 24) add some 137 bytes to a program with
  `JSString`, almost all in the section of the names: without it, the two
  programs looked at grow 3 and 48 bytes.
- `benchmark/webassembly`, 150 times, from before step 24 to the end: the median
  of after over before is 1.00 with `I32`, in four runs, and 0.96 with `I64`,
  in two. No time is slower in all the runs by more than the noise.
- The walk of step 22: 4.57 ms before and 4.46 after for `liveness.rs`, and 1.73
  in both for the link, with the modules of `test/language`.

The reviews found a bug older than the plan (e8b4304e9): a value that only
constants name was not recorded as constructed, so the functions that read it
trapped. The struct of a record constant is still made in two places, which is
in `PENDING.md`.
