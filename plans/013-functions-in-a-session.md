<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# One closure for each function in a session

Status: draft

In a program, a function without captures that is used as a value has one
closure, and `==` compares closures by reference, so `add == add` is `True`. In
a session, such as `sgleam repl`, each input is a program with closures of its
own, so a function that an earlier input kept is not equal to itself:

```gleam
let f = add
f == add // False
```

This plan makes the programs of a session share the closure of a function, so
`==` gives in a session what it gives in one program. It changes this compiler
and the REPL of sgleam (`engine/src/webassembly/repl.rs` there).

## What happens today

Run on 2026-12-31 in `sgleam repl`, at d9944a863 of sgleam, against sgleam
0.10.0, which ran JavaScript. In each line the first value was made in an
earlier input.

| Comparison | 0.10.0 | today | with this plan |
|---|---|---|---|
| `f == add`, after `let f = add` | True | False | True |
| `f == int.add`, after `let f = int.add` | True | False | True |
| `list.contains(l, add)`, after `let l = [add]` | True | False | True |
| `f == c`, after `const c = add` and `let f = c` | True | False | True |
| `i == id`, with `id` generic and `i: fn(Int) -> Int` | True | False | True |
| `a == k`, after `let k = fn(x) { x }` and `let a: fn(Int) -> Int = k` | True | False | True |
| `w == W`, after `let w = W`, a constructor | False | False | True |
| `q == p()`, after `let q = p()`, where `p` returns an `fn` without captures | False | False | True |
| `old == add`, after `add` was defined again | False | False | False |
| `g == h`, after `let h = g` | True | True | True |

In one program, `W == W` and `p() == p()` are already `True`, and two `fn`s
written in two places, or two closures with captures, are different. This does
not change.

The mock of `sgleam/random` compares its items with `==`, so one made in an
input refuses a right call of another input when the items have functions.

## Design

A closure that programs share has a **name** that is the same in every program
of the session, and that two functions that behave in different ways never
have. The first program that uses the closure and ends without a failure
publishes it, and the later ones import it.

1. **The name.** For a function of a module or a constructor: the module, the
   name, and the qualified name of the type it is used with, as a generic
   function has one closure for each type. For an `fn` without captures: the
   module, its location, and the type. A definition of the REPL is in a module of
   its own, which is never reused, so a function defined again has another name.
   The names go to the module `repl` with a prefix of their own, as the names of
   `Once` and of the shared functions have the form `module.function`.
2. **What has no name.** A function that the compiler makes for itself (the
   adapters of `dynamic_cast`, of the host and of `start`), as no program compares
   it. An `fn` inside a specialized instance, as two instances of one `fn` may
   call different functions, and nothing in the instance has a name that is the
   same in two programs. Its closure stays one for each program, as today.
3. **The compiler.** `closure_global` receives the name, when there is one. If
   `Place::Later` says that an earlier program published it, the global is an
   import, immutable and not null. If not, the program defines the global as
   today and exports it. A constant can still use the global in its
   initialization, as Wasm accepts an imported immutable global there. The code
   of an imported closure is not generated.
4. **What `module` returns.** The names of the closures that the program exports
   are known only after the generation, so `module` returns them with the bytes,
   and `Session::exports` stops being enough. `Place::Later` receives the ones
   that the earlier programs published.
5. **sgleam.** `Generator` keeps the published names, as it keeps `computed`, and
   adds the ones of a program only after it ends without a failure, as a program
   that fails publishes nothing. The next one that uses the function then
   defines it again, which is right: no value of the program that failed is left
   to compare.
6. **The first program** exports its closures too, as the functions of
   `Session::shared` run there.

## What it costs

To measure before and after, with release builds, in the sessions of 100 and 300
inputs of plan 012 of sgleam (`plans/done/012-shared-functions-in-a-session.md`):
the CPU and the resident memory of an input, for inputs that use no function as
a value, one that is the same in all, and one that is new in each. The page is
measured apart.

Two costs are expected, and neither is measured:

- An import and an export for each function used as a value.
- A program that publishes a closure stays loaded while the session lasts, with
  its lines (`state.programs` of `engine/src/webassembly/session.rs`), where the
  lines of one that publishes nothing go away today.

If an input that uses functions as values takes more than 10% more CPU or
memory, the work stops and the numbers go to the user.

## Options

- **An import from the first program that used the function** (chosen). It is the
  mechanism of `Once`, it costs nothing in a program without a session, and `==`
  is still one instruction.
- **An identity in each closure**, a number that `==` compares when the
  references differ. No program depends on another, but each closure of each
  program grows, `==` of functions becomes a call, and the number has to be the
  same in all the programs, so sgleam would have to give it.
- **A table in the first program**, which each program fills with the closures
  that it makes. It does not need to know if a program failed, but the closure is
  known only when the program runs, so a constant could not have it, and each use
  of a function as a value reads the table.
- **Comparing the code**, with a `ref.eq` of the two functions. A function of two
  programs is two functions, so it solves nothing.
- **An error for `==` of functions of two programs.** The type says only that it
  is a function, and not where it was made, so the compiler can not refuse it, and
  the program would have to carry the identity of the second option to fail.

## Steps

1. Tests of the compiler with two programs, seen failing: the table above, the
   first program, a closure in a constant, two names that must differ (two types,
   two locations, a module and an `fn`), and a program without a session, whose
   bytes do not change.
2. The name of a closure, and what `module` returns.
3. The import and the export.
4. sgleam: the published names, the tests of the table in
   `engine/tests/webassembly_repl.rs`, a program that fails after it used a
   function, and the same inputs on the page.
5. The measurements, in the terminal and on the page.
6. The items of `PENDING.md` that this closes, and the documents: the header of
   `webassembly/session.rs` and the one of `webassembly/closures.rs`.

The compiler is pushed before sgleam, whose `Cargo.lock` names its commit.

## Open questions

- Whether an `fn` inside a specialized instance can have a name. If the name of
  the instance can say which functions it was specialized with, `p(inc)` of two
  inputs would be equal too. The plan leaves it as today.
