<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# One closure for each function in a session

Status: reviewed, on 2026-12-31

Two subagents reviewed the draft of 544434fd6. One read the design against the
compiler and tried the import and the export of the closures in a copy, on node,
where they link and compare equal in later programs. It found that the name of an
`fn` was not unique, that an imported closure would use the state of
`gleam/wasm/global` of another program, that the reason to leave out the `fn`s of
a specialized instance was false, and that two externals of one builtin share a
closure. The other read it against sgleam, srepl and swasm, and ran the table and
the export side in a copy. It found that only a `let` has to publish, the cases of
the dict, the set, the file of the user and the `assert`, and that a time of CPU
is too noisy for the limit of the cost.

In a program, a function without captures that is used as a value has one
closure, and `==` and the hash take closures by reference, so `add == add` is
`True`. In a session, such as `sgleam repl`, each input is a program with closures of its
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
| `dict.get(d, inc)`, after `let d = dict.from_list([#(inc, 1)])` | Ok(1) | Error(Nil) | Ok(1) |
| `set.contains(s, inc)`, after `let s = set.from_list([inc])` | True | False | True |
| `assert f == inc`, after `let f = inc` | passes | fails | passes |
| `u == inc` and `is_inc(u)`, with `inc` and `is_inc` of the file given to `sgleam repl` | True | False | True |
| `al == n.negate`, after `let al = n.negate`, with `import gleam/int as n` | True | False | True |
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
have. A program that computes a `let` publishes its closures under their names,
and the later programs import them.

1. **The name.** Each one has a module, always written, and the qualified name of
   the type that the function is used with, as a generic function has one closure
   for each type.
   - A function of a module, or a constructor: its module and its name.
   - An `fn` without captures, or a local function without them: the module, the
     name and the type of the module function that it is in, and its location. A
     generic function has one code for each type, and its variables may not be in
     the type of the `fn`: with `fn g(_: a) { fn() { .. } }`, `g(1)` and `g("s")`
     are two functions of one type. `FunctionContext` gets this name, as the
     counter of `SpecializationId` differs between programs.
   - An external: the builtin, or the module and the function of the host, that it
     resolves to, as two externals of one builtin have one closure.

   A definition of the REPL is in a module of its own, and the number of an input
   is spent before it runs, so a function defined again has another name. The names
   go to the module `repl` with a prefix of their own.
2. **One closure for each name.** An `fn` in a function specialized by the code of
   its arguments has a code for each specialization, but it has no captures, so
   all of them do the same. `closures.globals` finds the closure of a visible
   function by its name and not by its code. This also changes a program without a
   session: with `fn p(f) { let _ = f(1) fn(x) { x } }`, `p(inc) == p(dec)` is
   `False` today, and becomes `True`, as it is without the specialization, which
   the header of `specialization.rs` promises.
3. **What has no name.** The closures that the compiler makes for itself
   (`dynamic.rs`, `host.rs` and `start.rs`), and the functions of the runtime. The
   visible ones come from `expressions.rs`, `constants.rs` and
   `local_functions.rs`. When both use one function, the closure gets its name when
   the visible use asks for it.
4. **The import and the export.** If an earlier program published the name, the
   global is an import, one for each name, immutable and not null. If not, the
   program defines it as today, and exports it when it computes a value of the
   session (`Session::computes`) or reaches `global_set`, as nothing else of a
   program reaches a later one. The code of an imported function is still
   generated, as the direct calls and the specialization use it, and what nothing
   calls goes away in `gc::run`. Only the adapter is not made; `insert_returned`,
   which `function_closure_adapter` calls, has to stay.
5. **The state of `gleam/wasm/global`.** An imported closure runs in the program
   that made it, and each program has its own `_global`. A call through the
   closure would then see another state than a direct call. The first program
   exports `_global` and the others import it, as the stack pointer. So
   `global.set` of an input is seen by the next ones, which it is not today.
6. **What `module` returns.** The names that a program exports are known only after
   the generation, so `module` returns them with the bytes. `Place::Later`
   receives the ones that the earlier programs published.
7. **sgleam.** `Generator` keeps the published names, as it keeps `computed`, and
   adds the ones of a program after it ends well. srepl can also have the names of
   a program that returned and was interrupted. The next program publishes them
   again, which srepl allows.
8. **The shared functions** run in the first program, which publishes no closure.
   So a shared function can not hand a function value to another program, nor keep
   one. None of sgleam does, and the header of `webassembly/session.rs` says it.

A function that a program stores with `global.set` before it fails is not
published, so it stays different from the one of a later input. Only a library
written for this target can do it.

## What it costs

Nothing for an input that is not a `let`, except an import for each function that
an earlier `let` published and that it uses as a value. A `let` gets an export for
each function that it uses as a value, and it already stays loaded with its lines,
as it exports its value.

A copy that only exported, in a release build, gave 20 to 100 bytes more in a
usual input and 604 in one with an image. In sessions of 20 and 320 inputs, the
memory changed less than its noise. The CPU of `i + 1`, which exports nothing,
went from 4.2 to 3.5 ms between two builds, so the time says nothing about a cost
of 10%. The import and the page were not measured.

The measurement is of four sessions: no function as a value, the same function in
each input, a new `fn` in each expression, and a new `fn` in each `let`. It has the
bytes of a program, the instructions and the resident memory, with the two builds
taking turns. The script goes to `engine/benches/` of sgleam. If one of the three
grows more than 10%, the work stops and the numbers go to the user.

## Options

- **An import from the first program that used the function** (chosen). It is the
  mechanism of `Once`, it costs nothing in a program without a session, and `==`
  is still one instruction.
- **Every program publishes.** In a session of 29 lines, 12 of the 20 later
  programs would, as sgleam writes an `fn` to read each `let` and two in each
  `check`. They would stay loaded, for closures that no later input can reach.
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

1. Tests of the compiler with two programs, seen failing: the table above, a
   closure in a constant, names that must differ (two types, two locations, `g(1)`
   and `g("s")`, a function defined again), two externals of one builtin, and
   `global.set` followed by `global.get` through a closure. One program:
   `p(inc) == p(dec)`.
2. The name of a closure, and one closure for each name.
3. The state of `gleam/wasm/global` in the first program.
4. What `module` returns, the export and the import.
5. sgleam: the published names, the tests of the table in
   `engine/tests/webassembly_repl.rs`, a program that fails after it used a
   function, and one session in `cli/tests/cli.rs`, which `make test-wasm-cli` also
   runs on the engine of the page.
6. The measurements.
7. The item "A function is not equal to itself in two programs of a session" of
   `PENDING.md`, and the headers of `webassembly/session.rs`,
   `webassembly/closures.rs` and `webassembly/global.rs`.

The compiler is pushed before sgleam, whose `Cargo.lock` names its commit. srepl
and swasm do not change.

## Decisions for the user

- The state of `gleam/wasm/global` goes from an input to the next (item 5).
- `p(inc) == p(dec)` changes also in a program without a session (item 2).
