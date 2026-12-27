<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# `echo` and `string.inspect` print an escaped label on JavaScript

**Kind:** wrong output -- a record prints with a label the program does not
have.
**Component:** the JavaScript target. Its code generation stores the labels
`then`, `constructor`, `prototype` and `__proto__` as the properties
`then$`, `constructor$`, `prototype$` and `__proto__$`
(`maybe_escape_property`, `compiler-core/src/javascript.rs`), and the
printers of a custom type write the name of each property as it is:
`#customType` of `compiler-core/templates/echo.mjs` for `echo`, and of
`src/gleam_stdlib.mjs` in gleam-stdlib for `string.inspect`.
**Version:** `v1.19.2`, and `main` of gleam and gleam-stdlib on 2026-12-27.
**Reported:** not reported.

## Reproduce

```sh
gleam run --target javascript
# src/escaped_label.gleam:9
# Record(constructor$: 1, then$: 2, prototype$: 3, class: 4)
```

The expected output is `Record(constructor: 1, then: 2, prototype: 3,
class: 4)`, the labels the program wrote. Erlang keeps no labels and prints
`Record(1, 2, 3, 4)`. No Gleam label has a `$`, so a printer can drop a `$`
at the end of a property name.

## Where it was met

sgleam prints the values of its students with these printers, and
`sgleam wasm` printed the labels right. The fork drops the `$` in both
printers.
