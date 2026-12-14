<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Findings of the review of 2026-10-29 that are still open

This is not a plan: it is the input for the plans of the five fronts of the
review, which are done. 228 of the 262 findings still held, in whole or in
part, on ea1bf3578, and the ones below are what the plans left.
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
