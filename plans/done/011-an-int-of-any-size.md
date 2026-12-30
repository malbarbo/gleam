<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# An `Int` of any size

Status: done, on 2026-12-30, from fe68df83e to 48ff7442f

Two subagents reviewed it on 2026-12-30, at 3c8f80926. One read the
representation and the steps against the compiler, and tried a machine `Int` of
another type in a copy. It found that the prelude `Int` cannot be registered as
`BitArray` is, that a missed place may give a wrong result and not only an
invalid module, that the bytes of the modules do not prove the boundary, the
builtins that lacked an adapter, and that `Dynamic` has to come in the first
wave.

The other ran the semantics on Erlang and on the backend of today, and the
prototype again. It found that the first measures came from a loaded machine and
favoured the new `Int`, that nothing had measured a number of 32 to 64 bits,
that a shift amount cannot saturate, that the size of a segment wraps, and that
a limit of 2^31 bits is too large for the time it allows. The author repeated
the measures, which agree with the ones of the reviewer.

The user approved it on 2026-12-30, with the limit of 4194240 bits, the
`(ref eq)` exported as it is, and Karatsuba left for later.

An `Int` of the WebAssembly target has 32 or 64 bits. A result outside them
wraps, or fails with `int_overflow = "fail"`, and a larger literal is a compile
error. On Erlang an `Int` has any size. This plan adds a third value to the
option `int`:

```toml
[webassembly]
int = "big"   # besides "i32", the default, and "i64"
```

The strategy is the one of spython, whose plan 022 ("a fast int of any size")
was written to be used here too: a small number in an `i31ref`, one of 64 bits
in an object, and a larger one in digits of 32 bits.

## What was measured

On 2026-12-30, at 3c8f80926, with wasmtime 48.0.0 and node 24.24.0. "Today" is
the module that the compiler writes with `int = "i64"` and `int_overflow =
"fail"`, the options of sgleam. The other two are the same functions written by
hand in WAT with an `Int` as `(ref eq)`, whose fast path is a function that is
called, or also has the comparison of `fib` with a literal in line. The numbers
are millions of cycles in the user mode, on one core, the least of 5 runs that
take turns, less the ones of the process with `fib(1)`.

| Program | Engine | today | big, called | big, in line | called / today |
| --- | --- | --- | --- | --- | --- |
| `fib(37)` | node | 423 | 950 | 908 | 2.2 |
| `s = (s + i * 3) % 1000003`, 5 * 10^7 calls | node | 689 | 987 | 983 | 1.4 |
| the same from `i = 2^40`, 10^7 calls | node | 158 | 403 | 403 | 2.5 |
| 30000 times, make and add a list of 1000 | node | 786 | 1110 | 1091 | 1.4 |
| `fib(37)` | wasmtime | 860 | 1105 | 922 | 1.3 |
| the loop | wasmtime | 947 | 1256 | 1266 | 1.3 |
| the loop from 2^40 | wasmtime | 219 | 897 | 896 | 4.1 |
| the lists | wasmtime | 1214 | 1246 | 1244 | 1.0 |

So a program with small numbers takes from 1.0 to 2.2 times the cycles, and one
with numbers of 32 to 64 bits, which become objects, from 2.5 to 4.1. The fast
path is a function because it is smaller and in line gains little; a comparison
with a literal in line is tried again in step 4.

The prototype differs from the plan: its `%` takes the constant divisor as an
`i32`, and it has none of the code that clears dead references, which
`liveness.rs` writes for a `(ref eq)` and not for an `i64`. WAMR was not
measured.

Step 4 measured the code that the compiler generates, on a loaded machine, with
the same programs and variants that take turns. The numbers are how many times
the cycles of `i64` each one takes. The first version, whose arithmetic of 64
bits was in Gleam, took 10 times on node and 17 on wasmtime for the loop from
2^40. The code of 64 bits is now generated too, and the comparison with a small
literal is in line, which took `fib` from 2.4 to 1.6 on node and from 1.3 to 1.1
on wasmtime, for 32 bytes in this program.

| Program | node: prototype, called | node: generated | wasmtime: prototype, called | wasmtime: generated |
| --- | --- | --- | --- | --- |
| `fib(37)` | 2.36 | 1.56 | 1.28 | 1.11 |
| the loop | 1.45 | 1.42 | 1.32 | 1.36 |
| the loop from 2^40 | 2.15 | 2.96 | 4.16 | 4.87 |
| the lists | 1.36 | 1.44 | 1.04 | 1.20 |

The module of these programs has 12.9 KB, and 3.5 KB with `i64`.

The size of a module of Rust with `num-bigint` 0.4, without `std`, optimized for
speed, with functions that take the digits in linear memory: 16.4 KB with no
operation, 19.2 with the sum, 52.0 with the product, 65.0 with the division,
71.2 with the text and 74.0 with the four. The program of the first table,
without its functions of text, has 3.4 KB.

### What the review of the first wave left

Measured in step 10, on a loaded machine, the least of 12 runs in the first item
and of 60 samples, on node, in the others.

- `medium_to_i64` with one `br_on_cast` takes 989 million cycles in place of
  1081 in the loop from 2^40 on wasmtime, and the same as before in the others
  and on node. It landed.
- The digits that `integer_multiply` copies when the last one is 0 take 5 ns of
  29 with 128 bits, 5% with 1024 and 1% with 10240. Only the product tells that
  the digit is 0, so it stays.
- `%` by one digit without the quotient takes from 2 to 10% less. `/` without
  the rest takes from 0 to 8% less, or from 12 to 25% when the quotient has two
  digits. Each needs a second copy of a part of the division, so they stay.

### The operations against Erlang

How many times the time of Erlang 27 each operation of
`benchmark/webassembly/large/` takes on node, by the bits of the number:

| Operation | 100 | 1000 | 10000 |
| --- | --- | --- | --- |
| add | 1.39 | 2.12 | 2.11 |
| subtract | 1.50 | 1.84 | 1.12 |
| multiply | 2.53 | 3.70 | 7.24 |
| multiply by a small one | 1.55 | 2.79 | 1.36 |
| divide the product | 1.45 | 1.51 | 1.22 |
| divide by one of half the size | 1.99 | 3.23 | 1.28 |
| divide by a small one | 1.49 | 2.10 | 1.68 |
| remainder of a small one | 1.09 | 1.87 | 1.60 |
| compare | 1.00 | 2.95 | 5.63 |
| `bitwise_and` | 1.71 | 5.19 | 2.58 |
| bitwise_and of a small one | 0.67 | 0.67 | 0.67 |
| `bitwise_shift_left` | 1.15 | 2.51 | 1.39 |
| `bitwise_shift_right` | 1.35 | 2.84 | 1.85 |
| `to_string` | 1.33 | 2.55 | 3.19 |
| `parse` | 7.04 | 6.09 | 5.58 |
| `to_float` | 1.48 | 0.73 | - |

"Small" is a number of 20 bits, or 8 in `bitwise_and`, and "the product" is the
one of two numbers of the size. Multiplying two numbers of 10000 bits takes
57 us, and reading and writing one 73 and 231 us.

In the standard library (`make big` in `benchmark/webassembly/`), 113 of the 158
functions take less than 1.5 times the time of `i64`. The ones above 3 are
`bitwise_not` and `bitwise_and`, which were one instruction, `byte_size` of a bit
array and `is_empty` of a tree, which were less than half a nanosecond,
`int.parse` and `base_parse`, `base16_decode`, and `slice` of an ASCII string.

## Options

**Who does the arithmetic of the large numbers.**

1. *The runtime in Gleam*, as spython does it in its prelude, in Python. A
   program carries only the functions that it reaches: in spython a program that
   prints an `int` grew from 29230 to 32900 bytes, before Karatsuba. We write
   and test the algorithms, which plan 022 of spython describes and measured.
2. *`num-bigint` in `builtins-wasm`.* Much less code, and tested by others. But
   a `*` of two `Int`s, which almost every program has, would bring about 36 KB,
   and compiling the module is already where the time of a program of a student
   goes (`PENDING.md`). It is also a new dependency, and each operation copies
   the digits to the linear memory and back.
3. *Our own algorithms in `builtins-wasm`.* No dependency and faster loops, but
   the same work as 1 and the copy of 2. Its size was not measured.
4. *The `BigInt` of JavaScript.* wasmtime and WAMR have none.

Chosen: 1.

**What the `Int` of the runtime is.** The runtime uses `Int` for indexes, sizes
and hashes.

1. *Any size too.* One type, but the dict and the bit arrays pay for the tests,
   a hash of 32 bits does not fit in an `i31ref` and would allocate, and the
   arithmetic of the large numbers would be written on itself.
2. *64 bits*, apart from the `Int` of the program.

Chosen: 2.

**The representation in locals and fields.** An `i64` with a nullable reference
to digits needs two locals, two fields and two results for each `Int`, and
touches every type. One `(ref eq)` does not. Chosen: `(ref eq)`.

## The representation

An `Int` of the program is a `(ref eq)` with one form for each value:

- an `i31ref`, when it fits in 31 bits;
- otherwise a `Big`, a type of a new module of the runtime,
  `runtime/integer.gleam`:

```gleam
pub type Big {
  /// Fits in 64 bits, and not in 31.
  Medium(Int)
  /// Does not fit in 64 bits. The least digit first, and the last is not 0.
  Large(negative: Bool, digits: Digits)
}
```

`Digits` is a new external type of the runtime, an `(array (mut i32))`, with
builtins to make, measure, read, write and copy it. A digit is read as an `Int`
of the runtime from 0 to 2^32 - 1. As in `Words`, the runtime changes only an
array that it has just made.

`Integer`, another external type of the runtime, is the `(ref eq)`. Builtins of
one or two instructions go between it, a small `Int` and a `Big`; these are the
only places that know of the `i31ref`.

### The two `Int`s

With `int = "big"`, `base.int` is `WasmInt::I64`, the machine `Int`, so the
helpers of the backend that work on it stay.

- The prelude `Int` is always the `Int` of the program. `val_type` and
  `value_kind`, which test `is_int()` before the table of the types, give it the
  `(ref eq)` and the functions of `integer.gleam`. It is not a
  `CustomType::Runtime`, as `BitArray` is, or a `List(Int)` in a `Dict` would
  lose its text of a charlist.
- In the runtime, one substitution makes `Int` the machine `Int`, an external
  type of 64 bits, and `Integer` the prelude `Int`. The definitions are
  rewritten once, in `register_runtime_types`, and the code in `code_instance`,
  by the module of the function. A type put in place of a variable is not
  rewritten, so in `Dict(Int, a)` the key is the `Int` of the program and the
  stored hash a machine one. With `i32` and `i64` both are the prelude `Int`.
- A literal, an operator, a pattern and a guard have no type to rewrite. The
  backend asks for it by one method of `Generator`, which looks at the module of
  the context. `create_constant` is told the module, since the constants run in
  the context of the main one.
- The compiler names `type_::int()` in about 25 places. Each becomes the machine
  type or the one of the program, as the line that the function of `assert`
  receives.
- `is_ref_non_null` is true for the `Int` of the program, for `const b = a`.

**The adapters.** A builtin that the program calls, of the runtime, of the
compiler or of Rust, gets one when it has an `Int` as a param or as the result,
apart from the function that the runtime uses. The caches by builtin and by
`{name}@glue` have to tell them apart. A param outside 64 bits becomes the
nearest limit, which for an index is out of range as the number itself is.
`int_to_i32`, `int_to_i64` and the amount of the `i32_shift_*` and `i64_shift_*`
take the low bits, as their contract says. An `Int` inside a function type, in
`dynamic_view` and `failure_view`, has no adapter: the runtime says `Integer`.

**What no validation finds.** Most missed places give an invalid module, as an
`i64` is not a `(ref eq)`. These do not, and each one has a test:

- the import of a function of the environment, which would take a `(ref eq)`;
- the hash of a `DUtfCodepoint`, equal to a `DInt`: it becomes an `Integer`;
- the charlist of `List(Int)`, and `casts_to_other` of `dynamic.rs`;
- each use of `WasmInt::fits`, `bits`, `int_bits` and `int_max`, in
  `bit_array_patterns.rs`, `literals.rs` and `overflow.rs`;
- `int_const` of a large literal, which has to panic and not lose bits;
- a literal `Big` that is not recorded as constructed, whose `==` would trap.

### The operations

`+`, `-` and `*` call a function generated on its first use, which tests that
both operands are `i31ref`, computes, and tests the range. Otherwise it calls
`integer_add` and the others of `integer.gleam`, which try 64 bits and then the
digits. `/` and `%` have a fast path too, which tests the range, for -2^30 by
-1; by 0 they give 0. The comparisons test the `i31ref`; `==` begins by
`ref.eq`. A literal of 31 bits is `ref.i31`, and a larger one a global with a
constant expression, one for each value.

The algorithms are the ones of plan 022 of spython: the product of school on
digits of 32 bits, algorithm D of Knuth, and the text by 10^9. The division
truncates here, where Python takes the floor. A loop is a tail call, which took
1.25 to 1.6 times a loop of WASM in a prototype. They need new builtins for the
runtime: the division, the rest and `<` without a sign, and `clz`, of 64 bits.

### Semantics

Erlang is the reference.

- A result of more than 4194240 bits fails with "Int overflow.", the limit of
  Erlang 27, where `1 bsl 4194240` is a `system_limit`. It holds with
  `int_overflow = "wrap"` too, as there is nothing to wrap to, and the option
  changes nothing else. The sizes of the operands are tested before the work.
  The function of `integer.gleam` gives a null, and the generated caller, which
  has the location, fails. A larger limit would let a program start a product of
  days, which `check_interrupt` does not stop inside the runtime.
- A public function or constant exports the `(ref eq)` as it is. A host can give
  back a value that it received, and JavaScript also reads and makes the ones of
  31 bits. sgleam runs `_start` and `run`, which have no `Int`.
- `bitwise_*` see the infinite two's complement of a negative number. A negative
  shift goes the other way, as today. `0 << n` is 0, and `n >> m` is 0 or -1,
  for any large amount.
- `float.round` and `float.truncate` are exact. NaN is 0, as today, and an
  infinity, which `1.0e308 *. 10.0` gives here, fails with "Int overflow.".
- `int.to_float` rounds to the nearest once, a tie to the even, also to an
  `f32`. Past the range it is an infinity, as a product of floats is here, where
  Erlang fails.
- An `Int` crosses to a function of the environment as an `i64`, and fails with
  "Int overflow." when it does not fit.
- An `Int` crosses to a JavaScript host as a number, the nearest one, as an
  `i64` does today. An integer number of the host becomes the exact `Int`.
- A segment of a bit array takes and gives an `Int` of any size, as on Erlang.
  Its size, with the unit, is computed with the `Int` of the program: one that
  is too large fails in an expression, and does not match in a pattern.
- `string.inspect`, `echo` and the failures show all the digits.

## Out of scope

- sgleam, which would change its option from `i64` in a plan of its own, after
  measuring WAMR.
- Karatsuba, a square of its own and other algorithms below quadratic time. The
  benchmark of step 9 says if they are worth a plan. In spython, Karatsuba took
  a product of 10 thousand bits from 72 to 41 us.
- `BigInt` of a JavaScript host.
- Keeping an `Int` in an `i64` local where an analysis shows that it fits.

## Steps

Each step is a commit or a few, and passes the checks of `AGENTS.md`. In step 2
the modules written with `i32` and `i64` are the same as before, without the
name section (`wasm-tools strip -a`), in the programs of `benchmark/webassembly`
and `test/language`. A later step that changes a `.gleam` of the runtime says in
its commit which functions changed.

Wave 1, the numbers:

1. The prototype of the first table and its runner go to
   `benchmark/webassembly/int/`, so the measure can be repeated.
2. The machine `Int` in the runtime and in the compiler, with no change in the
   output. The same bytes do not prove the boundary, so a mode of the tests
   makes it a distinct type of another width, and the tests of the backend run
   with it.
3. `int = "big"`, `Integer`, `Digits`, the literals, the patterns, the order,
   the hooks, the text, the adapters, `Dynamic`, which each `let assert` makes,
   and `+`, `-`, `*`, `/`, `%` and the negation. What has no code yet is a
   compile error that names it (`UnsupportedFeature`): the environment, the
   JavaScript host, the sessions, the bit array segments, and the functions of
   `assert` and `echo`.
4. The first table again, with generated code. If it is much worse than the
   prototype, the work stops and the user decides.

Wave 2, the rest of the language:

5. The bitwise operations, the shifts, and the conversions with `Float`.
   `int_popcount` stays an error: a negative number has no count, and only the
   runtime uses it.
6. The environment, the JavaScript host, the functions of `assert` and `echo`,
   and the sessions.
7. The segments of bit arrays, in expressions, patterns and constants.

Wave 3, the library and the proof:

8. In `gleam-stdlib`: `parse` of `wasm/internal/number.gleam` takes the smallest
   `Int` from `1 << 63`, which with "big" is a positive number, so every text
   would be an `Error`. `parse` and `to_base_string` go by groups of digits that
   fit in 64 bits. `memory.store_i64` gives an `Error` for a number that does
   not fit, in place of its low bits. The docs of `gleam/wasm` and
   `gleam/wasm/memory`, and `parse_limits_test` and `base_limits_test`, name a
   width.
9. A variant with "big" of `test/language`, of the tests of `gleam-stdlib`, and
   of the fuzzing and its `props`, whose `gleam.toml` fix `i64`; and the
   benchmark, against `i64`, and against Erlang for numbers of 100, 1000 and
   10000 bits.
10. `ABI.md`, the documentation of the option, and the close of the plan.
    Before the close, measure what the review of the first wave left: the digits
    that `integer_multiply` copies when the last one is 0, the quotient that `%`
    makes and drops and the rest that `/` does, and one `br_on_cast_fail` in place
    of the `ref.test` and the `ref.cast` of `medium_to_i64`.

`/code-review medium` and `/simplify` run at the end of each wave.

## Tests

Each operation is compared with Erlang, which gives the expected results. The
operands are 0, 1, 2^30, 2^31, 2^32, 2^62, 2^63, 2^64 and 2^96, each more and
less 1, with both signs, and numbers with digits of 0, 1, 2^31 and 2^32 - 1.
Random digits almost never reach the step of algorithm D that adds back, so a
case is chosen that does, and the test is seen failing without the step. A test
checks that each result has the one form of its value, since `==` relies on it.

## Risks

- **The boundary of the two `Int`s** (step 2) touches about 20 files. It lands
  first and alone.
- **The time.** Recursion on small numbers is 2.2 times on node, and a number of
  32 to 64 bits, as a hash, a random generator or a time in microseconds, is 4.1
  times on wasmtime.
- **WAMR** may be slower on `i31ref` than the two engines measured. It decides
  if sgleam changes, not this plan.

## What landed

`[webassembly] int = "big"`, beside `"i32"`, the default, and `"i64"`, whose
modules are the same as before in the programs of `test/language`. In
`gleam-stdlib`, the commits 560d391 to b9c9574 of the branch `sgleam-wasm`.

The programs of the first table, at the end, in how many times the cycles of
`i64`. The load of the machine was about 5, and not 0:

| Program | node | wasmtime |
| --- | --- | --- |
| `fib(37)` | 1.54 | 1.11 |
| the loop | 1.49 | 1.41 |
| the loop from 2^40 | 3.41 | 4.53 |
| the lists | 1.33 | 1.20 |

Checked at the end: the 841 tests of the backend, in the two modes; the 497 of
`test/language` with `i64` and `big`; the 1592 of `gleam-stdlib` on WebAssembly
with both, and the 1604 on Erlang; the 42 properties on the three targets and
with `big`. The fuzzing ran 12000 cases of `arith.py`, with numbers of 400 bits,
and 12000 of `bits.py`, with 200. Four programs of the first differed from
Erlang: two by 1 ulp of `float.power`, one that Erlang ends at an infinity, and
one where `float/1` of OTP 27 is not the nearest, which is in `bugs/`.

The reviews of the waves found a segment size too large that trapped without a
message, and an `int.parse` of more than 4194240 bits that ended the program in
place of returning an error. Both are fixed.

Left out, in `PENDING.md`: the text of a number in the runtime, the width of
`Int` as a builtin, and a product below quadratic time. sgleam and WAMR are a
plan of their own.
