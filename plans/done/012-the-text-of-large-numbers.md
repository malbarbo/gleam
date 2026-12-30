<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The text of large numbers in the runtime

Status: done, on 2026-12-30, from 8eafb4e43 to 58fe291b9

The user approved it on 2026-12-30.

Two subagents reviewed it on 2026-12-30, at 887bf811c. One read the design
against the compiler, and tried the two builtins with the three widths in a
copy, where the tests of the backend pass in the two modes. It found the type of
the result, how the limit is found and how the compiler chooses the function,
that `number.gleam` of the library can go, the order of the pushes, and that a
Stop waits for the runtime.

The other compared the prototype with today's code and with Erlang in every base
from 2 to 36, and found no wrong result. It added the stop of the parse at the
limit, the sizes of the arrays, and the tests in bases 3 and 8, of `to_string`
and of invalid text.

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
   compiler, as `int_to_string` is. `gleam/int` declares the two, as it does
   with the other builtins, and `number.gleam` of the library goes, with its
   test of the width by shifts, which closes that item of `PENDING.md`. A
   program carries only the code of its width.
2. *A builtin only for `big`.* The library keeps the code of 32 and 64 bits, and
   tests the width at run time, so a program with `big` carries both. With `i32`
   and `i64` the builtin would be a function that never runs.
3. *Only `to_string`.* It needs no change in the library, and leaves `parse` as
   it is.
4. *`i32` and `i64` in Rust*, as `int_to_string` is, and `big` in Gleam. The
   glue of a result cuts an `i64` to an `Int` of 32 bits, so Rust would need the
   width too, and a program that parses would carry the arena and the copy of
   the string to the linear memory. The code in Gleam exists.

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
many digits that it cannot fit is refused before the work, by the logarithm of
the base without its fraction. That lets longer texts pass, up to 1.6 times the
limit in bits in base 3, so the loop of groups also stops when the number passes
131070 digits of 32 bits. A base that is a power of 2 is tested at the end.
Without the stop, the longest text in base 3 takes 8.0 s on node, and with it
3.2 s, the time of the largest number. In base 10 the longest takes 3.4 s, and
today 25 s. A wrong character is found only when its group is read, as today.

The sizes and the limits of 64 bits, for every base:

- A group is less than its power, and the power is at most 2^32. So a digit
  times the power plus a group or a carry, and a rest times 2^32 plus a digit,
  are less than 2^64, and the two rests fit in one `Int`. They may pass 2^63, so
  each shift, division and split of them has no sign.
- The array of a parse has the count of characters times the bits of `base - 1`,
  divided by 32 and rounded down, plus one: the loop of a power of 2 writes the
  last digit even when no bit is left for it. The array of bytes of a text has
  32 times the digits, divided by the logarithm of the base without its
  fraction, plus one for the rest and one for the sign.

For `i32` and `i64`, a new module, `runtime/number.gleam`, has the code that is
in `number.gleam` of the library today, without the part for any size:

- `int_parse(string: String, base: Int) -> Result(Integer, Nil)`. The result has
  to be an `Integer`: an adapter converts an `Int` that is a param or the
  result, and not one inside a `Result`, so with `Result(Int, Nil)` the
  declaration of the library is refused when there are two `Int`s.
- `int_to_base_string(value: Int, base: Int) -> String`.

The limit of `int_parse` is the one of the `Int` of the program, which in the
tests with `GLEAM_WASM_TWO_INTS` is not the one of the machine `Int`. The
smallest `Int` is `1 << 63`, or `1 << 31` when that gives 0, each one taken
through `int_to_integer` and `integer_to_int`, which keep the bits of the `Int`
of the program. No new builtin gives the width. The test of a short text, whose
number needs no check, goes through the two as well.

The value of a digit and the character of one, which the two modules need, are
in `runtime/number.gleam`, which `runtime/integer.gleam` imports.

**The choice.** The table of `externals.rs` has `int_parse` and
`int_to_base_string` as functions of the runtime, which are the ones of
`runtime/number.gleam`: the name finds the function, and its type checks the
declaration for every width. With `big`, `function_integer_builtin` gives
`integer_parse` and `integer_to_base_string` in their place, by
`function_runtime_declared`, whose adapter converts the base. These two are not
in the table, so the library cannot declare them. The paragraph of `ABI.md`
about the functions that take and give the whole number names the two builtins.

The caller in the library checks that the base is from 2 to 36, as today. The
builtins require it, and `ABI.md` says so.

## Out of scope

- Karatsuba, and an algorithm below quadratic time for the text.
- `int_to_string` with `i32` and `i64`, which is in Rust.

## Steps

1. `integer_to_string` with two divisions in each pass.
2. `int_parse`, and then `int_to_base_string`, a commit each, with the code of
   all the widths, the table of `externals.rs`, `ABI.md` and the tests of the
   backend. A commit with only a part of the widths would give wrong numbers in
   the others.
3. In `gleam-stdlib`, `do_base_parse` and `do_to_base_string` of `gleam/int`
   declare the builtins, `parse` calls the first one with the base 10, and
   `number.gleam` goes. `text.digit_value` stays, as `base16.gleam` uses it.
4. `benchmark/webassembly/large/` gains `base_parse` and `to_base_string` in the
   bases 7 and 16. The table above is measured again with the final code, with
   the time and the size of `parse` with `i64`. The two items leave
   `PENDING.md`.

The library of today works with the new compiler, and the new library does not
work with the compiler of today. So, when the user asks for the push, the branch
of the compiler goes first, and its CI runs with the old library. A push to
`gleam-stdlib` does not start that CI, so it is started by hand
(`workflow_dispatch`) after the second push. sgleam is not affected: its
`Cargo.lock` and `engine/build.rs` fix a commit of each repository. When it
updates, the compiler goes before the library, or with it.

`/code-review medium` and `/simplify` run at the end, as a single wave.

## Tests

The expected results come from Erlang (`integer_to_binary/2` and
`binary_to_integer/2`), except for two signs before many digits, which
Erlang/OTP 27 takes and the backend refuses. In the bases 2, 3, 7, 8, 10, 16, 32
and 36, with both signs, and in base 10 with `int_to_string` too, which has a
loop of its own:

- 0, and the powers of the base and of 2^32, each more and less 1, so that
  groups of zeros and a second group equal to 0 are covered;
- numbers whose count of digits is one group, two groups, and one more or less;
- a power of a group above 2^31, so that the rests of the two divisions and the
  products of the parse have their high bit. Of these bases only 3 and 36 have
  one, and only 1% of the rests in base 36 pass 2^31, against 38% in base 3;
- numbers of 200 digits, so that an array that is too small is found in spite of
  the rounding;
- the same in the bases 8 and 32, whose characters cross the digits of 32 bits;
- lowercase letters, only a sign, an empty text, only zeros, more than 12 of
  them, with and without a sign, and the characters next to the digits and
  letters: `/`, `:`, `@`, `[`, `` ` `` and `{`;
- a wrong character in the first group, in the middle and in the last one;
- the largest number, and the first one that is too large, in base 2 and 16, and
  zeros before a small number;
- in base 10, 1300000 digits, which pass the first test of the limit and are
  refused in the loop of groups. It takes about 3 s, so it goes with the tests
  of `gleam-stdlib`;
- the limits of 32 and 64 bits with `i32` and `i64`, in the two modes of the
  tests.

Each result of `int_parse` is compared with `==` to the number made by
arithmetic, so a number in the wrong form is found. The tests of `int` of
`gleam-stdlib` run with `i64` and `big`.

## Risks

- A program with `i32` or `i64` that parses changes its module, which plan 011
  avoided. The algorithm stays the same.
- The time was measured only on node. Step 4 measures wasmtime too.
- `check_interrupt` counts the functions of the library and not the ones of the
  runtime, so with `big` a Stop waits for the end of a parse or of a text in a
  base, as it does for `to_string` today. With 4194000 bits, on node and on a
  loaded machine, the prototype took 24 s for the text in base 7, 13 s for
  `to_string` and 4 s for the parse. With `i32` and `i64` the time is linear in
  the text.

## What landed

The steps as planned, with `int_to_base_string` before `int_parse`, since the
tests of the parse use its texts. In `gleam-stdlib`, the commits 536efe1 and
f4bfe9b of the branch `sgleam-wasm`. The parse makes no array for any number
that surely fits in 63 bits, such as one of 15 decimal digits.

The time in nanoseconds with `int = "big"` on node 24.24.0, the least of 3 runs,
on a loaded machine. "Before" of `to_string` is of 1 run.

| Operation | Bits | before | after | before / after |
| --- | --- | --- | --- | --- |
| `to_string` | 1000 | 3391 | 1875 | 1.8 |
| `to_string` | 10000 | 224230 | 81104 | 2.8 |
| `parse` | 20 | 71 | 24 | 3.0 |
| `parse` | 100 | 510 | 88 | 5.8 |
| `parse` | 1000 | 3912 | 945 | 4.1 |
| `parse` | 10000 | 76452 | 25949 | 2.9 |
| `base_parse`, 16 | 10000 | 80992 | 3974 | 20 |
| `to_base_string`, 7 | 10000 | 417917 | 142777 | 2.9 |
| `to_base_string`, 16 | 10000 | 369334 | 4877 | 76 |

On wasmtime, before the simplification of the last review, 10000 bits took 110
us in place of 269 in `to_string`, 75 in place of 198 in `parse`, 166 in place of
1029 in base 7 and 18 in place of 866 in base 16.

With `i64` on node, `int.parse("12")` takes 8.2 ns in place of 11.9, and
`int.to_base16(255)` 12.2 in place of 32.4.

The size of the modules, in bytes, before and after:

| Program | `i32` | `i64` | `big` |
| --- | --- | --- | --- |
| prints `int.to_string(12)` | 2409, 2409 | 2413, 2413 | 4810, 5009 |
| `int.parse("12")` | 6444, 4658 | 6499, 4698 | 19646, 7832 |
| prints `int.to_base16(12)` | 11184, 3155 | 11264, 3161 | 23357, 6241 |

Checked at the end: the 848 tests of the backend, in the two modes; the 497 of
`test/language` and the 1593 of `gleam-stdlib` on WebAssembly, with `i64` and
`big`; the 1604 on Erlang and the 1592 on JavaScript. The tests of
`gleam-stdlib` do not compile with `i32`, as before, for a literal of 64 bits.
The code review found nothing. What is left, the Stop that waits for the
runtime, is in `PENDING.md`.
