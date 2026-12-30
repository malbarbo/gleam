<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# `binary_to_integer` takes two signs before many digits

**Kind:** wrong output -- a text that is not a number is read as one, with a
wrong value.
**Component:** `erlang:binary_to_integer/1` of Erlang/OTP, which `int.parse` of
gleam-stdlib calls on the Erlang target.
**Version:** OTP 27, erts 15.2.7. Other versions were not tested.
**Reported:** not reported.

## Reproduce

```sh
erl -noshell -eval 'io:format("~p~n", [binary_to_integer(<<"--123456789012345678901234567890">>)]), halt().'
# 123456789012254321098765432110
```

The expected result is `badarg`, which `<<"--1">>` gives, and which
`list_to_integer` gives for the same text. `--1234567890123456789`, of 19 digits,
is wrong too, and so is `+-` before the digits. A sign in the middle of the text
is `badarg`. The second sign seems to be read as a part of the first group of
digits, which is then negative: this is inferred from the values, not from the
source.

## Where it was met

A test of `int.parse` for `int = "big"`, run on Erlang to compare. The backend
returns `Error(Nil)`, as it should, so the test of the two signs in gleam-stdlib,
`parse_two_signs_any_size_test`, runs only on WebAssembly.
