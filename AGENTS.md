<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# AGENTS.md

## This file

This file holds what an agent needs to work on the project today: no
history, no counts that a run changes, no log of a session. Those live in a
plan, in `PENDING.md`, or in git. Reference material, such as a schema or a
protocol, lives in `docs/`, and "Project" points to it. Keep "Project" under
about 150 lines.

## Dependencies

A dependency has a comment next to its entry that says why the project
needs it. Turn off the default features you do not use.

## Types

Make invalid states unrepresentable. If a value the type allows makes no
sense, change the type.

- An enum with data, not flags or `Option` fields of which only some
  combinations make sense.
- A newtype for a value with a rule of its own, such as an id, a non-empty
  list, or a checked path. Its constructor checks the rule once, and the rest
  of the code trusts the type.
- Parse, don't validate. Turn raw input into a typed value at the edge, and
  pass the typed value inward.
- No strings for what has a fixed set of values.

`unsafe` is used only in the areas listed under "Exceptions", such as an
FFI module, each with its reason.

## Functions

Prefer pure functions: a function takes what it needs as arguments and
returns the result. I/O, the clock, the environment, and global state stay
at the edges of the program, out of the logic in the middle. A pure
function is tested without setup.

Before you write logic the code already has, call the function that has it,
and move it to a shared place if you need to.

## Errors

A failure says what failed and stops. No error is swallowed, and no fallback
hides it. Input the program does not support is refused with a message,
never ignored. Code that is not done yet fails with a message that names
what is missing, such as `todo!("...")`. Do not write code for a case
nothing uses yet: no speculative parameter, field, or shim.

## Comments

A comment says why, not what the code already says. Never tell history in a
comment.

## Build and test

Before you call a change done, run the checks of its language. If the
project has a target that wraps them, such as `make check`, use it. Extra
commands, such as for wasm or Windows, are listed under "Project".

Rust:

```sh
cargo fmt
cargo clippy --all-targets -- -D warnings
cargo test
```

New code that runs in a browser or under Deno is TypeScript, not
JavaScript. A file that a tool requires in JavaScript, such as a Gleam FFI
`.mjs`, stays JavaScript and is listed under "Exceptions".

```sh
deno fmt
deno lint
deno check
```

Python code has type annotations, and `ty` checks them:

```sh
ruff format
ruff check
ty check
```

A warning is an error, and so is code that a formatter would change, even
when it was there before your change. Fix such old problems in a commit of
their own, before the change. If the fix is large or changes behavior, add
it to `PENDING.md` and tell the user instead; then you may commit with only
those old warnings failing, and the commit message says so.

The project's lints live in `[lints]` of `Cargo.toml`. To silence a lint for
some code, put the `#[allow]` or `#[expect]` on the item, with a comment
that says why; the same holds for `# type: ignore`, `noqa` and
`deno-lint-ignore`. Never on a whole module or crate. An old `#![allow]` on
a module or crate goes to `PENDING.md`; it is not removed as part of another
change.

A unit test lives in a `#[cfg(test)]` module in the file it tests, and may
use private items. An integration test lives in `tests/` and uses only the
public API of the crate or its binary.

The default test command, the one you run after each change, finishes in
under a minute. Slow tests, such as integration tests, a corpus or image
snapshots, stay out of it, behind `--ignored`, a feature or a target of
their own. "Project" says how to run them, how long they take, and when,
such as at the end of a plan. If the default command takes more than a
minute, say so, and add an item to `PENDING.md` to move the slow tests out.

New behavior gets its tests in the same commit. A bug fix starts with a
failing test, when one can be written. Write the test first and see it fail,
then write the fix; the test and the fix go in the same commit.

A new test or assertion must be seen failing before you trust it: run it
against the code without the fix, or break the code on purpose. After you
add tests, check that the count of tests that ran went up.

Never make a failing test pass by weakening its assertion, deleting it, or
ignoring it. Fix the code, or list the test as a known failure with the
reason. A listed test that starts to pass fails the run.

A test that needs a missing tool or file fails, or prints that it skipped.
It never passes in silence.

A test that fails only some of the time is a bug. Never hide it with a
sleep, a retry, or a longer timeout. Run it alone once to tell a flaky test
from a broken one, and put a flaky one in `PENDING.md` with the output of
the failure.

When a test fails, find the cause and look for its other effects before you
patch the one case that failed.

When a reference program exists, such as the original of a port, CPython or
the JVM, the expected result of a test comes from running it, not from
writing it by hand.

A change made for speed is measured before and after, with the same build
and flags, and the numbers go in the commit message.

## Generated and vendored files

Never edit a generated file or a snapshot by hand. Change its source,
regenerate it with the project's command in the same commit, and read the
diff of what was regenerated. Do not edit a vendored copy of another project
either: updating it is a commit of its own, and formatters and lints stay
off it. "Project" lists the generated and vendored paths and the command
that regenerates each.

## Plans

Something new, such as a feature, starts with a plan in `plans/NNN-slug.md`,
numbered in the order the plans are written. A plan is one file, and the
options it weighed are its "Options" section. There is no `changelog/`: the
reason for a decision lives in the plan or in the commit message. The
first paragraph after the title is the status line:

- `Status: draft`
- `Status: reviewed`, with each reviewer (the user, or a subagent), what each
  one checked, and what changed because of it
- `Status: in progress, from <commit>`, the commit the work starts from
- `Status: done`, with the date and the last commit of the work
- `Status: dropped`, with the reason

When the work is done, close the plan. It gets a last section, "What
landed", and what was left out goes to `PENDING.md`. The same commit sets
the status to done and moves the plan to `plans/done/` with `git mv`.

## Commits

An agent commits on its own once a change is done and its checks pass,
inside a plan or outside one. One change per commit. Write the subject
before you start; if it does not fit in one concrete line, split the
change. A refactor and the fix it prepares are two commits. A change that
makes `AGENTS.md`, the README, or a doc untrue updates it in the same
commit.

The subject says what the change does to the code:

- A prefix for the part of the tree, then a lowercase sentence:
  `cli: say that a directory is not a module`. The prefixes are listed
  under "Project"; a small project with no parts may drop the prefix.
- Imperative mood, active voice.
- Name the concrete thing that changed and what happened to it, such as a
  function, a command, a flag or a message, so the reader knows what to
  look for in the diff.
- No rhetorical contrast, no metaphor, no joke.
- Under about 65 characters, no period at the end.

The body is optional. Write one when the subject leaves something out,
which is usually why. Say what was wrong, then what the change does, in two
to four sentences, one paragraph, wrapped at 72 columns. No bullet lists, no
list of files, no narration of the process (`also`, `while at it`,
`cleaned up`).

No trailers in a commit message or in the description of a pull request:
no `Co-Authored-By`, no `Signed-off-by`, no `Generated with`, no session
link. This rule overrides the default attribution of any tool.

Never commit a credential, a personal address, the name of a machine, or an
absolute path from your machine. Never rewrite a commit that was pushed.

## Pending and bugs

`PENDING.md` is the index of what is open: a bug, a problem found on the
way, something a session could not finish, and something the user put off.
One line per item, with where its detail lives: a plan, `bugs/`, or the line
itself. The line goes in the commit that puts the work off, or in a commit
of its own, and the commit that closes the item deletes the line.

A bug found in another project, such as an upstream or a dependency, gets a
directory of its own in `bugs/`, listed in `bugs/README.md`. The directory
holds a `README.md` with the kind, the component, the version, whether it
was reported, and how to reproduce it, and the files the reproduction needs.
If the bug affects this project, it also gets a line in `PENDING.md`.

## Language

Everything in the repository is in English, whatever the language of the
conversation: names in the code, comments, messages of the program, commit
messages, docs, and the files of the agent (`AGENTS.md`, `PENDING.md`,
`plans/`, `bugs/`). Documentation for the users of the program may be in
their language, as "Project" says.

## Project

This is a fork of the Gleam compiler with a WebAssembly backend, which
generates code for WasmGC. sgleam depends on the branch `sgleam-wasm` of this
fork (`engine/Cargo.toml` there), so a push to it reaches sgleam.

The branch takes the upstream only from a release tag, such as `v1.19.2`,
never from `main`: merge the newest final release, not a release candidate.
It also has 35 commits of `main` after `v1.19.0`, from a merge made before
this rule.

The conventions of the upstream come first. `AGENTS.md`, `CLAUDE.md`,
`PENDING.md` and `plans/` belong to the fork and never go into a branch for
the upstream. `CONTRIBUTING.md` says that the upstream takes no contribution
from an AI agent, in code or in text: an agent never opens an issue or a pull
request there, nor writes one for someone to send.

### Layout

- `compiler-core/src/webassembly.rs` and `compiler-core/src/webassembly/`: the
  backend. The first has the entry, `module`, the errors and the state of
  `Generator`. Each file of the second has one subject, which its `//!` header
  says, with its part of `impl Generator`. New code goes to the file of its
  subject, and a new subject gets a file.
- `compiler-core/src/webassembly/runtime/*.gleam`: the part of the runtime
  written in Gleam, compiled into each program that uses it.
- `builtins-wasm/`: the part of the runtime written in Rust, a crate of its
  own, outside the workspace. `compiler-core/build.rs` builds it for
  `wasm32-unknown-unknown`, and the compiler links its functions into each
  program.
- `compiler-core/templates/wasm_host.mjs`: the JavaScript host that
  `gleam run` uses.
- `benchmark/webassembly/`: the time of the functions of the standard library
  that use the runtime. `make` runs it, `make checked` with the options of
  sgleam, and `make compare BEFORE=a.tsv AFTER=b.tsv` compares two runs.
  `make big` uses `int = "big"`. `case/`, the cost of the dispatch of `case`,
  `int/`, the cost of an `Int` of any size, and `large/`, its operations against
  Erlang, are apart, and each `README.md` explains its own.
- `test/webassembly_fuzz/`: the differential fuzzing of the backend against
  Erlang and JavaScript, and `props/`, its property tests with `qcheck`. Each
  `README.md` says how to run them.
- `bugs/`: bugs in the parts of the compiler shared with the other targets.
- The rest is the compiler of the upstream, described in
  `docs/compiler/README.md`.

Generated: the snapshots (`*.snap`), which `cargo insta review` updates.

### Commands

The tests of the backend run `wasmtime` and `node`, which have to be
installed, and the build needs the target `wasm32-unknown-unknown`.

```sh
cargo test -p gleam-core --lib webassembly  # the backend, after each change
GLEAM_WASM_TWO_INTS=1 cargo test -p gleam-core --lib webassembly  # with two `Int`s
GLEAM_WASM_SESSION_LAYOUT=1 cargo test -p gleam-core --lib webassembly  # as in a session
cargo test -p gleam-core                    # the rest of the compiler
make -C test/language webassembly           # the language, on node
make -C test/language webassembly INT=big   # with an `Int` of any size
make -C test/language webassembly-stdlib INT=big  # the standard library
(cd builtins-wasm && cargo test)            # the runtime in Rust
```

The second one gives the runtime an `Int` of another width than the one of the
program, see `webassembly/ints.rs`, so taking one for the other fails. The third
gives each program the representation of the unions of a session, see
`NullVariant` of `webassembly/unions.rs`. Run the three.

These show the warnings of the code of the upstream too. Look only for the
ones of the backend, which has none:

```sh
cargo fmt --all -- --check
cargo clippy --workspace --all-targets --keep-going
(cd builtins-wasm && cargo fmt -- --check && cargo clippy --all-targets)
deno fmt --check compiler-core/templates/wasm_host.mjs
deno lint compiler-core/templates/wasm_host.mjs
```

The targets of `test/language` take the standard library and gleeunit
from the sibling checkouts `../gleam-stdlib` (branch `sgleam-wasm`) and
`../gleeunit` (branch `wasm` of `malbarbo/gleeunit`). Run them, and the tests
of `builtins-wasm`, before closing a plan.

`.github/workflows/webassembly.yaml` runs these checks of the backend on
each push to `sgleam-wasm`; `ci.yaml` of the upstream does not run there.

`cargo build -p gleam-cli` does not link the `gleam` binary: use
`cargo build -p gleam`.

### Conventions in the code

A file starts with the SPDX header of the upstream.

The prefix of a method of `Generator` is a promise. A method that does
something else, or that is named by a construct or a verb, such as
`statements`, has none.

- `function_x`: finds the function `x`, generates it on the first use, and
  gives its `FunctionId`.
- `code_x`: generates a function on each call, and gives its `FunctionId`.
- `push_x`: writes the instructions that leave `x` on the stack.
- `match_x`: writes the test of a pattern, which takes the value, binds the
  variables and branches on failure.
- `register_x`: fills a table of `Generator`.
- `generate_x`: generates functions and exports them.

In `function_literal` and its `_name`, `_captures` and `_call`, "function literal"
is the word of the language, not the prefix.

The params are `instructions`, then `scope` or `match_`, then the rest, and
`scope` is a `&Scope`. A name in `_id` is an id of `walrus`, and one in
`_index` is a position.

### Commits

`wasm:` for the backend and its runtime, `plans:` for a commit that changes
only plans, and `docs:` for the other documents. A change in a part shared
with the other targets has the prefix the upstream uses for it, such as
`analyse:`. Keep it in a commit of its own, apart from the backend.

### Exceptions

- The code of the upstream does not have to pass `cargo fmt` and
  `cargo clippy --all-targets`, and is not changed to pass them: the change
  would conflict in each merge. It passes `cargo clippy --workspace`, the
  command of the CI. The backend, its tests and `builtins-wasm` pass both
  with no warning.
- The tests of the backend live in `compiler-core/src/webassembly/tests/`, as
  the ones of the other targets do, and not in the file they test. Almost all
  of them compile a Gleam program and check what it prints, so they test the
  backend as a whole. A test of a function alone stays in the file of the
  function.
- `compiler-core/templates/wasm_host.mjs` is JavaScript, not TypeScript:
  `gleam run` hands it to `node` as it is, with the `prelude.mjs` of the
  upstream. It passes `deno fmt` and `deno lint`; the `.mjs` of the upstream
  do not have to.

### Reference

- `docs/compiler/README.md`: the compiler, without the WebAssembly backend.
- `builtins-wasm/ABI.md`: the functions of `builtins-wasm` and how values
  cross to them.
