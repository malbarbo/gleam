<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# One closure for each function in a session

Status: done, on 2026-12-31, last commit 1b35d0f89, and de23f45c0 in sgleam

The user approved it on 2026-12-31.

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

The user then chose, on the same day, that each evaluation of an `fn` makes a new
function, as on JavaScript, and that the state of `gleam/wasm/global` is one for
the session. The design changed for it after the review: an `fn` no longer has a
name, and a value of a session is computed once for each type. A prototype of these
two, without the import and the export, ran in a copy.

In a program, a function of a module that is used as a value has one closure, and
`==` and the hash take closures by reference, so `add == add` is `True`. In a
session, such as `sgleam repl`, each input is a program with closures of its own,
so a function that an earlier input kept is not equal to itself:

```gleam
let f = add
f == add // False
```

An `fn` is the other way around: one without captures has a single closure too, so
two evaluations of it are equal, which they are not on JavaScript nor on Erlang.

This plan gives one rule to both. A function with a name, of a module or a
constructor, is one in the whole session. Each evaluation of an `fn` makes a new
function. It changes this compiler and the REPL of sgleam
(`engine/src/webassembly/repl.rs` there).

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
| `q == p()`, after `let q = p()`, where `p` returns an `fn` without captures | False | False | False |
| `old == add`, after `add` was defined again | False | False | False |
| `g == h`, after `let h = g` | True | True | True |

In one program, run on 2026-12-31 with gleam 1.19.2 for JavaScript and Erlang:

| Comparison | JavaScript | Erlang | today | with this plan |
|---|---|---|---|---|
| `inc == inc` | True | True | True | True |
| `f == f`, after `let f = p(inc)` | True | True | True | True |
| `p(inc) == p(inc)`, where `p` returns an `fn` without captures | False | False | True | False |
| `p(inc) == p(dec)`, with the same `p` | False | False | False | False |
| `q(inc) == q(inc)`, where `q` returns an `fn` with captures | False | False | False | False |
| two equal `fn`s in two places | False | False | False | False |
| `W == W`, a constructor | False | False | True | True |

`p(inc) == p(inc)` and `p(inc) == p(dec)` differ today only because `p` is
specialized by the code of its argument, which should not show. A constructor has a
name, as a function of a module, so it stays equal to itself.

The mock of `sgleam/random` compares its items with `==`, so one made in an
input refuses a right call of another input when the items have functions.

## Design

A closure that programs share has a **name** that is the same in every program
of the session, and that two functions never share. A program that computes a
`let` publishes its closures under their names, and the later programs import
them.

1. **The name.** The module, always written, the function or the constructor, and
   the qualified name of the type that it is used with, as a generic function has
   one closure for each type. For an external, the builtin, or the module and the
   function of the host, that it resolves to, as two externals of one builtin have
   one closure. A definition of the REPL is in a module of its own, and the number
   of an input is spent before it runs, so a function defined again has another
   name. The names go to the module `repl` with a prefix of their own.
2. **An `fn` has no name.** Each evaluation makes a closure with `struct.new`, also
   without captures. A local function that is used as a value has the closure that
   its definition makes, as one with captures has today, so `f == f` is `True`. The
   code of the `fn` is still known, so the specialization and the direct calls do
   not change.
3. **A value is computed once for each type.** `let k = fn(x) { x }` has an open
   type, and today only the value with the type left open is kept: each read at
   another type computes it again. With item 2, `k` at `Int` would not be equal to
   itself. So `function_computed_once` keeps the value of each type, under the name
   of `Once` with the type, and a program that computes one publishes it.
4. **What else has no name.** The closures that the compiler makes for itself
   (`dynamic.rs`, `host.rs` and `start.rs`), and the functions of the runtime. The
   visible ones come from `expressions.rs`, `constants.rs` and
   `local_functions.rs`. When both use one function, the closure gets its name when
   the visible use asks for it.
5. **The import and the export.** If an earlier program published the name, the
   global is an import, one for each name, immutable and not null. If not, the
   program defines it as today, and exports it when it computes a value of the
   session, of any type, or reaches `global_set`, as nothing else of a
   program reaches a later one. The code of an imported function is still
   generated, as the direct calls and the specialization use it, and what nothing
   calls goes away in `gc::run`. Only the adapter is not made; `insert_returned`,
   which `function_closure_adapter` calls, has to stay.
6. **The state of `gleam/wasm/global`.** An imported closure runs in the program
   that made it, and each program has its own `_global`. A call through the
   closure would then see another state than a direct call. The first program
   exports `_global` and the others import it, as the stack pointer. So
   `global.set` of an input is seen by the next ones, which it is not today.
7. **What `module` returns.** The names that a program exports are known only after
   the generation, so `module` returns them with the bytes. `Place::Later`
   receives the ones that the earlier programs published.
8. **sgleam.** `Generator` keeps the published names, as it keeps `computed`, and
   adds the ones of a program after it ends well. srepl can also have the names of
   a program that returned and was interrupted. The next program publishes them
   again, which srepl allows.
9. **The shared functions** run in the first program, which publishes no closure.
   So a shared function can not hand a function value to another program, nor keep
   one. None of sgleam does, and the header of `webassembly/session.rs` says it.

A function that a program stores with `global.set` before it fails is not
published, so it stays different from the one of a later input. Only a library
written for this target can do it.

## What it costs

A `let` gets an export for each named function that it uses as a value, and the
later inputs an import for each of those that they use. A `let` already stays
loaded with its lines, as it exports its value. An input that is the first to read
an open value at a type exports it, so it stays loaded too, which it does not
today.

An `fn` without captures that is used as a value allocates. The least CPU time of
5 runs of sgleam, in a release build without LTO on a loaded machine, with the
start of the program, before and with the prototype: 5,000,000 evaluations of an
`fn` that is kept, 0.40 and 0.48 s, about 17 ns each; `list.map`, `list.filter`
and `list.fold` of 20 numbers, 30,000 times, 0.22 and 0.22 s; `list.sort` of 50
numbers, 5,000 times, 0.20 and 0.17 s, which is noise.

A copy that only exported the closures, in a release build, gave 20 to 100 bytes
more in a usual input and 604 in one with an image. In sessions of 20 and 320 inputs, the
memory changed less than its noise. The CPU of `i + 1`, which exports nothing,
went from 4.2 to 3.5 ms between two builds, so the time says nothing about a cost
of 10%. The import and the page were not measured.

The measurement is of four sessions: no function as a value, the same function in
each input, a new `fn` in each expression, and a new `fn` in each `let`. It has the
bytes of a program, the instructions and the resident memory, with the two builds
taking turns. The script goes to `engine/benches/` of sgleam. If one of the three
grows more than 10%, the work stops and the numbers go to the user.

## Options

- **One closure for each place of an `fn`.** The reviewed draft gave it a name,
  with its place, its type, and the function that it is in and its type. `==` would
  differ from JavaScript and Erlang, and a mistake in the name would call the wrong
  code.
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
  the program would have to carry the identity in each closure to fail.

## Steps

1. Tests of the compiler, seen failing. Two programs: the table of the session, a
   closure in a constant, names that must differ (two types, a function defined
   again), two externals of one builtin, `global.set` followed by `global.get`
   through a closure, and an open value read at one type by two programs. One
   program: the second table.
2. A new closure for each evaluation of an `fn`. Two tests change with the rule:
   `function_values_are_shared_singletons`, and `value_with_an_open_type` in step 3,
   which counts 3 computations and not 5. The other 863 pass with the prototype.
3. The value of a session for each type.
4. The name of a closure, and the state of `gleam/wasm/global` in the first program.
5. What `module` returns, the export and the import.
6. sgleam: the published names, the tests of the table in
   `engine/tests/webassembly_repl.rs`, a program that fails after it used a
   function, and one session in `cli/tests/cli.rs`, which `make test-wasm-cli` also
   runs on the engine of the page.
7. The measurements.
8. The item "A function is not equal to itself in two programs of a session" of
   `PENDING.md`, and the headers of `webassembly/session.rs`,
   `webassembly/closures.rs` and `webassembly/global.rs`.

The compiler is pushed before sgleam, whose `Cargo.lock` names its commit. srepl
and swasm do not change.

## What landed

The design, with these differences:

- The name of an external is the module and the function of its declaration, and
  whether it is of the runtime, and not the function that it resolves to. The name
  of the resolved one is missing for a function of the environment, and
  `string.inspect` with a hook shares it with `int.to_string`.
- `module` returns `Generated`, with the bytes, the names of the exports, and
  `leaves_values`: whether a later program can call the code of this one. sgleam
  keeps the lines of these programs for a stack overflow. `Place::Later` receives the
  names, which replace the list of the computed functions too.
- A program that sets the global also exports it as `state_setter`. A later program
  that reads a value of the session can then call the function that sets it, so it
  publishes its closures.
- The first program publishes its closures too, so a shared function can return one.
- The value at one type can be null in a program that published it, as a program can
  end without the read. So each program that reads it can also compute it.

The benchmark `session` of sgleam, with 160 inputs of each kind, the least of 6 runs
on a fixed core, in millions of instructions, before and after:

| Inputs | Before | After | Bytes before | Bytes after |
|---|---|---|---|---|
| no function | 4327 | 4331 | 9497 | 9497 |
| two functions of a module | 4659 | 4600 | 10560 | 10560 |
| an `fn` in an expression | 4762 | 4794 | 11065 | 11023 |
| an `fn` in a `let` | 5636 | 5590 | 13536 | 13490 |
| two functions of a module in a `let` | 5562 | 4966 | 13161 | 8231 |

The resident memory, about 100 MB, changed less than 3%. The measurement was made
before the corrections of the review, and not on the page. The code review found
three bugs, each with a test now: the two of the names of the externals, and the one of
the closure that sets the global.

Left out, in `PENDING.md`: a program that reads a value with an open type stays
loaded also when no function can be in it.
