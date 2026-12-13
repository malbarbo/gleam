<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Repeated decisions and long functions

Status: draft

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
  `DynamicBox(value: Dynamic)`, but its field is mutable, so the two would share
  a type that is wrong for one of them. Inferred from the code.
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
       External(WasmExternal),
       Enum(Vec<EcoString>),
       Struct { custom_type: Rc<TypedCustomType>, args: Vec<Arc<Type>> },
       Union { custom_type: Rc<TypedCustomType>, args: Vec<Arc<Type>> },
       /// A type of the runtime with functions of its own, see `hooks`.
       Runtime(RuntimeType),
       Never,
       /// The type has no representation: the error is already recorded.
       Unrepresented,
   }
   ```

   `value_kind(type_)` gives the type that represents `type_`, which is in the
   key of the generated function, and its kind. Each of the three has one
   exhaustive `match`. The code of a list of integers as text stays a test in
   the arm `Union` of repr. `val_type`, `dynamic.rs` and `host.rs` do not use it:
   the first checks limits and records errors, and the other two ask which Gleam
   type it is, not how it is stored. They share `RuntimeType`, an enum of the
   types of the runtime that the compiler knows (`Dict`, `StringTree`, `Bits`,
   `Dynamic`, `JsValue`), in place of the comparisons of module and name.
3. **`Record` is where the fields of a value are:** `type_index`, the index of
   each field and their types, made by `tuple_record`, `struct_record` and
   `variant_record`. The functions that take the three apart take it.
4. **One dispatch on a union**, in `unions.rs`: `union_functions` gives the
   function of each variant that is not null, through a callback, and
   `union_tail_call` writes the choice with tail calls and an `unreachable` at
   the end. `host_classes.rs` computes an index, and stays apart.
5. **One function for a binary operator**, in `operators.rs`, over an `Operand`,
   an expression or a guard. `int_operation` is the only place that chooses
   between checked and modular arithmetic. `&&` and `||` stay apart, because
   only the ones of expressions have a tail position.
6. **`record_field_get`** replaces the record on the stack by its field, for an
   expression and for a guard.
7. **The definition of a wasm type comes from its key**: `declare_type(key)`
   looks for the type and adds it, so the key and the type cannot disagree. The
   box of `Dynamic` gets a kind of its own.
8. **The loops have a function**, in `instructions.rs`: `loop_until(done,
   body)`, `for_index(i, limit, body)` and `list_for_each(cons, list, body)`,
   with a `ListCons` that does not record that the program constructs the
   variant. They cover 18 of the 31 loops. The others have another form, and
   stay.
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
   - F127, F173 and F216: only the time of the compiler or of the tests, which
     nobody measured as a problem.
   - F218, F219 and F225: a few lines inside code of the upstream, or maps with
     a user each.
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
   `wasm_locals`; `mem_arg` in all places (F092).
2. The box of `Dynamic`, with a test that fails before it. **bytes** only in the
   programs with such a type.
3. `ref_type`, `immutable_struct`, `declare_type`, the name of a field and the
   constant for the heap type of `extern` (F020, F021, F022 in part, F026, F106).
4. The types of the runtime: the names of its modules in `runtime.rs`,
   `runtime_named_type` as a free function, `dynamic_type()` and the others, and
   `RuntimeType` (F008, F093, F146, F149, F157, F165, F243, F261), and the
   constants of `Never` (F015).
5. `Record`.
6. `ValueKind` in equality, hash and repr; `Repr(ValType, TypeKey)` in place of
   8 variants; `get_function_of_type`; `hash_combine`; `only_param`
   (F060, F068, F142, F144, F158, F229, F251).
7. The dispatch on a union (F061, F228). **bytes**: repr calls the function of a
   variant with a tail call, and equality ends with `unreachable`.
8. `inspect.rs`: the repr through a function of Rust, one function for each kind
   of type, and `Escape` (F064, F065, F236).

Wave 2, the expressions:

9. `record_field_get` (F032, F048). **bytes**: the order of the types.
10. The operators, in three commits (F047): the guards make the function of an
    equality after the operands, **bytes**, only the order; the shared function;
    the literal divisor of a guard, **bytes**, which closes an item of
    `PENDING.md`.
11. `_pattern`: a function for the lists, the constructors and the string
    prefixes, and `&mut Scope` in all of them.
12. `expression_call` in the direct call and the call of a closure, with the
    builtins emitted in place in `stdlib.rs` (F037), and `Shift` in place of a
    `bool` (F168). The pipeline and the update of a record out of
    `expression_code`.
13. `assert` (F038), the value of an `echo`, the known arguments of a
    specialization (F123), the polarity of `Reference` (F141), the methods of
    `LocalFunction` (F010), and one function for the params of a function in
    place of `params_locals` and `with_params`.

Wave 3, the data and the host:

14. The loops (F102, F152). Then `ListCons` (F153, F231), **bytes**: some
    programs no longer have the functions of a list that they never construct.
15. The strings: the comparison of the units (F096), the units of UTF-16
    (F103), the constructor of `Utf8String` (F100), and the words (F075 in part).
16. `array.rs` (F155, **bytes**, and F156) and `numbers.rs` (F112, F113 in part).
17. `host.rs` and `host_classes.rs`: the closures passed to a call, the cast
    that gets a field, `VariantLayout`, and a function for each direction (F085,
    F086, F087, F088).
18. `bit_array.rs` and `bit_array_patterns.rs` (F072 in part, F073, F078).
19. `dynamic.rs` (F150), and the cast of an `Array` in `dynamic.gleam` (F148),
    **bytes**.

Wave 4, the rest:

20. `constants.rs` (F017, F018 in part, F025, **bytes**).
21. `monomorphize.rs` and `types.rs` (F119, F124, F126).
22. `link.rs` (F107, F118) and `liveness.rs` (F136, F242).
23. `externals.rs` (F005), `literals.rs` (F004), `custom_types.rs` (F030) and the
    `allow` of `webassembly.rs` (F016).
24. The runtime in Gleam: `bit_array.gleam` (F176, F179 in part, F182),
    `js.gleam` (F190), `dict.gleam` (F197), and `_lift_string` (F080 in part).
    **bytes**, measured with `benchmark/webassembly`.
25. The tests: the walk of the names, `WasmOutput` (F170, F171), and the tests of
    a failure, which pass today when the program traps (F174).
26. The errors of the backend in `error.rs`, in a function of their own, and then
    their text wrapped (F222).

## How to check

- The comparison of the programs of the tests, as in plans 004 and 005. A step
  that changes the bytes is compared by the name and the text of each function,
  and its commit message says what changed.
- The size of all the programs must not grow in steps 7, 10, 14 and 19.
- Steps 14 to 16 and 24 touch code that runs often: the benchmark runs before and
  after wave 3 and step 24, in the two representations of `Int`.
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
