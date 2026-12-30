<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The text of large numbers in the runtime

Status: draft

With `int = "big"`, `int.to_string` of a large number divides all its digits by
10^9 once for each 9 decimal digits, and `int.parse`, `int.base_parse` and
`int.to_base_string` are written in `gleam-stdlib` with the operations of `Int`,
which make a new number for each group of digits. This plan makes `to_string`
do two divisions in each pass, and moves the other three to
`runtime/integer.gleam`, where they change one array of digits in place, as
spython does (`large_of_str` in `int.py`, `text` in `big.py`).

It goes against step 8 of `011-an-int-of-any-size.md`, which put the parse and
the text in a base in the library.

## What was measured

A prototype, on 2026-12-30, at a5f50cbca, with node 24.24.0 and the runner of
`benchmark/webassembly/large/`. The machine was loaded, and the two versions
took turns; each number is the least of two runs, in nanoseconds. The two gave
the same digits. The prototype ran only with `int = "big"`.

| Operation | Bits | today | prototype | today / prototype |
| --- | --- | --- | --- | --- |
| `to_string` | 100 | 167 | 145 | 1.2 |
| `to_string` | 1000 | 3203 | 1761 | 1.8 |
| `to_string` | 10000 | 216451 | 76081 | 2.8 |
| `parse` | 20 | 67 | 15 | 4.4 |
| `parse` | 100 | 495 | 66 | 7.5 |
| `parse` | 1000 | 3801 | 728 | 5.2 |
| `parse` | 10000 | 66409 | 24009 | 2.8 |
| `base_parse`, 16 | 10000 | 67547 | 4949 | 13.6 |
| `to_base_string`, 7 | 1000 | 8979 | 2495 | 3.6 |
| `to_base_string`, 7 | 10000 | 366331 | 134858 | 2.7 |
| `to_base_string`, 16 | 1000 | 7567 | 520 | 14.6 |
| `to_base_string`, 16 | 10000 | 324081 | 4961 | 65 |

`to_string` of 20 and 50 bits does not change.

The size of a module with `int = "big"`, in bytes:

| Program | today | prototype |
| --- | --- | --- |
| prints `int.to_string(12)` | 4810 | 4997 |
| `int.parse("12")` | 19646 | 7352 |
| prints `int.to_base16(12)` | 23357 | 6848 |

Two results of the prototype decide the shape of `to_string`:

- The divisor has to be a literal in the loop. With `const chunk`, or with a
  param, 10000 bits take 141 us in place of 76. The likely reason is that the
  engine turns a division by a literal into a product.
- `to_string` by the function of any base, which writes bytes, took the same
  time, but the first program grew to 6976 bytes. Almost every program prints an
  `Int`, so `to_string` keeps its list of texts of 9 digits.

## Options

**What the library calls.** With `i32` and `i64`, `runtime/integer.gleam` does
not give a valid module, since there is no `Integer` apart from the `Int`. So a
builtin of that module cannot be declared by the library as it is.

1. *One builtin for every width.* `int_parse` and `int_to_base_string` have an
   implementation for `big` and another for `i32` and `i64`, chosen by the
   compiler, as `int_to_string` is. `number.gleam` of the library keeps only the
   two declarations, and no longer finds the width by shifts, which closes that
   item of `PENDING.md`. A program carries only the code of its width.
2. *A builtin only for `big`.* The library keeps the code of 32 and 64 bits, and
   tests the width at run time, so a program with `big` carries both. With `i32`
   and `i64` the builtin would be a function that never runs.
3. *Only `to_string`.* It needs no change in the library, and leaves `parse` as
   it is.

Chosen: 1.

**The bases that are a power of 2.** A loop that puts the bits in place is
linear, and without it hexadecimal takes the time of base 7. It is one more loop
in each direction. Chosen: to have it, as spython has for the parse.

## The functions

In `runtime/integer.gleam`:

- `integer_to_string` divides twice in each pass, the second time the quotient
  of the first, with the literal 1_000_000_000.
- `integer_parse(string: String, base: Int) -> Result(Integer, Nil)`. Up to 12
  characters fit in 64 bits in any base, and take one loop. For more, it skips
  the zeros, makes one array for the digits, and multiplies it by the power of a
  group and adds the group, in place and two groups in each pass. A group has
  the largest power of the base up to 2^32.
- `integer_to_base_string(value: Integer, base: Int) -> String` divides a copy
  of the digits twice in each pass, and writes the characters from the end of an
  array of bytes.

A number of more than 4194240 bits is an `Error(Nil)`, as today. One with so
many digits that it cannot fit is refused before the work; the others are tested
at the end, by the size of the digits.

For `i32` and `i64`, a new module of the runtime has the code that is in
`number.gleam` today. The limit is the one of the `Int` of the program, which in
the tests with `GLEAM_WASM_TWO_INTS` is not the one of the machine `Int`.

The caller in the library checks that the base is from 2 to 36, as today. The
builtins require it, and `ABI.md` says so.

## Out of scope

- Karatsuba, and an algorithm below quadratic time for the text.
- `int_to_string` with `i32` and `i64`, which is in Rust.

## Steps

1. `integer_to_string` with two divisions in each pass.
2. `int_parse` and `int_to_base_string` with `big`, in `runtime/integer.gleam`,
   and with `i32` and `i64`; the table of `externals.rs`, `ABI.md` and the tests
   of the backend.
3. In `gleam-stdlib`, `number.gleam` becomes the declarations, and
   `text.digit_value` goes if nothing else uses it. This commit needs a compiler
   with step 2, so the branch of the compiler is pushed first.
4. `benchmark/webassembly/large/` gains `base_parse` and `to_base_string` in the
   bases 7 and 16. The table above is measured again with the final code, with
   the time and the size of `parse` with `i64`. The two items leave
   `PENDING.md`.

`/code-review medium` and `/simplify` run at the end, as a single wave.

## Tests

The expected results come from Erlang (`integer_to_binary/2` and
`binary_to_integer/2`). In the bases 2, 7, 10, 16, 32 and 36, with both signs:

- 0, and the powers of the base and of 2^32, each more and less 1, so that groups
  of zeros and a second group equal to 0 are covered;
- numbers whose count of digits is one group, two groups, and one more or less;
- a power of a group above 2^31, so that the first rest of two divisions has its
  high bit;
- a wrong character in the first group, in the middle and in the last one;
- the largest number, and the first one that is too large, in base 2 and 16, and
  zeros before a small number;
- the limits of 32 and 64 bits with `i32` and `i64`, in the two modes of the
  tests.

Each result of `int_parse` is compared with `==` to the number made by
arithmetic, so a number in the wrong form is found. The tests of `int` of
`gleam-stdlib` run with `i64` and `big`.

## Risks

- A program with `i32` or `i64` that parses changes its module, which plan 011
  avoided. The algorithm stays the same.
- The time was measured only on node. Step 4 measures wasmtime too.
