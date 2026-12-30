<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# An `Int` of any size

Status: draft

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
the module that the compiler writes with `int = "i64"` and
`int_overflow = "fail"`, the options of sgleam. The other two are the same
functions written by hand in WAT with an `Int` as `(ref eq)`, whose fast path
is a function that is called, or also has the comparisons with a literal in
line. The time is the least of 5 runs on node, and of 3 runs of the whole
process, with the compile of the module, on wasmtime.

| Program | Engine | today | big, called | big, in line |
| --- | --- | --- | --- | --- |
| `fib(37)` | node | 144 ms | 190 ms | 293 ms |
| `s = (s + i * 3) % 1000003`, 5 * 10^7 calls | node | 202 ms | 198 ms | 224 ms |
| 30000 times, make and add a list of 1000 | node | 153 ms | 278 ms | 266 ms |
| `fib(37)` | wasmtime | 367 ms | 324 ms | 360 ms |
| the loop | wasmtime | 204 ms | 316 ms | 375 ms |
| the lists | wasmtime | 284 ms | 256 ms | 329 ms |

So small numbers cost from 0.9 to 1.8 times what they cost in sgleam today, and
the fast path is a function. WAMR was not measured.

The size of a module of Rust with `num-bigint` 0.4, without `std`, optimized for
speed, with functions that take the digits in linear memory: 16.4 KB with no
operation, 19.2 with the sum, 52.0 with the product, 65.0 with the division,
71.2 with the text and 74.0 with the four. The program of the first table,
without its functions of text, has 3.4 KB.

## Options

**Who does the arithmetic of the large numbers.**

1. *The runtime in Gleam*, as spython does it in its prelude, in Python. A
   program carries only the functions that it reaches: in spython a program that
   adds two `int`s grew by about 3.7 KB. We write and test the algorithms, which
   plan 022 of spython describes and measured.
2. *`num-bigint` in `builtins-wasm`.* Much less code, and tested by others. But
   a `*` of two `Int`s, which almost every program has, would bring about 36 KB,
   and compiling the module is already where the time of a program of a student
   goes (`PENDING.md`). It is also a new dependency, and each operation copies
   the digits to the linear memory and back.
3. *The `BigInt` of JavaScript.* wasmtime and WAMR have none.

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
only places that know of the `i31ref`. The prelude `Int` is represented by
`Integer` as `BitArray` is by `Bits`, in `register_runtime_types`, and a new
`RuntimeType` gives it the hooks of equality, hash and inspect. With `i32` and
`i64` nothing is registered.

### The two `Int`s

With `int = "big"`, `base.int` is `WasmInt::I64`, the machine `Int`, so the
helpers of the backend that work on it stay. What has to be told apart is the
type:

- The types in the code of the runtime go through `Monomorphizer`, also for a
  function that is not generic. For a module of the runtime, it changes the
  prelude `Int` into the machine `Int`, an external type of 64 bits. The types
  that it puts in place of a variable stay, so in `Dict(Int, a)` the key is the
  `Int` of the program and the stored hash a machine one.
- The compiler names `type_::int()` in about 25 places. Each becomes the
  machine type or the one of the program, such as the line that the function of
  `assert` receives.
- A public function of the runtime that the standard library declares gets an
  adapter when it has an `Int` as a param or as the result. A param outside 64
  bits becomes the nearest limit, which for an index or a size is out of range
  as the number itself is. `int_to_i32` and `int_to_i64` take the low bits
  instead, as their contract says.
- An `Int` inside another type, as the `fn(Int) -> v` of `dynamic_view`, has no
  adapter: the runtime says `Integer` there. An external that does not match is
  refused by `validate_runtime_external`.

A place that is missed gives a module that does not validate, as an `i64` is not
a `(ref eq)`, and not a wrong result.

### The operations

`+`, `-` and `*` call a function generated on its first use, which tests that
both operands are `i31ref`, computes, and tests the range. Otherwise it calls
`integer_add` and the others of `integer.gleam`, which try 64 bits and then the
digits. `/` and `%` have a fast path too, and by 0 they give 0. The comparisons
test the `i31ref`; `==` begins by `ref.eq`. A literal of 31 bits is `ref.i31`,
and a larger one a global with a constant expression, one for each value.

The algorithms are the ones of plan 022 of spython: the product of school on
digits of 32 bits, algorithm D of Knuth, and the text by 10^9. They need new
builtins for the runtime: the division, the rest and `<` without a sign, and
`clz`, of 64 bits.

### Semantics

Erlang is the reference.

- `bitwise_*` see the infinite two's complement of a negative number. A negative
  shift goes the other way, as today.
- `float.round` and `float.truncate` are exact. NaN is 0, as today, and an
  infinity, which `1.0e308 *. 10.0` gives here, fails with "Int overflow.".
- `int.to_float` rounds to the nearest, a tie to the even. Past the range it is
  an infinity, as a product of floats is here, where Erlang fails.
- A result of more than 2^31 bits, such as `1 << 2^40`, fails with "Int
  overflow.", also with `int_overflow = "wrap"`, as there is nothing to wrap to.
  `int_overflow` changes nothing else, since no other operation overflows.
- An `Int` crosses to a function of the environment as an `i64`, and fails with
  "Int overflow." when it does not fit.
- An `Int` crosses to a JavaScript host as a number, the nearest one, as an
  `i64` does today. An integer number of the host becomes the exact `Int`.
- A segment of a bit array takes and gives an `Int` of any size, as on Erlang.
- `string.inspect`, `echo` and the failures show all the digits.

## Out of scope

- sgleam, which would change its option from `i64` in a plan of its own, after
  measuring WAMR.
- Karatsuba, a square of its own and other algorithms below quadratic time. The
  benchmark of step 8 says if they are worth a plan.
- `BigInt` of a JavaScript host.
- Keeping an `Int` in an `i64` local where an analysis shows that it fits.

## Steps

Each step is a commit or a few, and passes the checks of `AGENTS.md`. The modules
written with `i32` and `i64` are the same bytes before and after each one: a
script compiles the programs of `benchmark/webassembly` and `test/language` with
both and compares them.

Wave 1, the numbers:

1. The prototype of the first table and its runner go to
   `benchmark/webassembly/int/`, so the measure can be repeated.
2. The machine `Int` as a type of its own in the runtime and in the compiler,
   with no change in the output.
3. `int = "big"`, `Integer`, `Digits`, the literals, the patterns, the order, the
   hooks, the text, the adapters, and `+`, `-`, `*`, `/`, `%` and the negation.
   What has no code yet is a compile error that names it (`UnsupportedFeature`).

Wave 2, the rest of the language:

4. The bitwise operations, the shifts, and the conversions with `Float`.
5. `Dynamic`, the environment, the JavaScript host, the hooks of `assert` and
   `echo`, and the sessions.
6. The segments of bit arrays, in expressions, patterns and constants.

Wave 3, the library and the proof:

7. In `gleam-stdlib`: `parse` of `wasm/internal/number.gleam` takes the smallest
   `Int` from `1 << 63`, which with "big" is a positive number, so every text
   would be an `Error`. It needs a path without a limit. The other functions of
   `gleam/int` are read for the same assumption.
8. `make -C test/language webassembly` and the tests of `gleam-stdlib` with
   "big", a variant of the fuzzing without a width, and the benchmark, against
   `i64` and against Erlang for numbers of 100, 1000 and 10000 bits.
9. `ABI.md`, the documentation of the option, and the close of the plan.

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
  first, and alone, because the bytes of today can prove it right.
- **WAMR** may be slower on `i31ref` than the two engines measured. It decides
  if sgleam changes, not this plan.
- **Lists of small numbers** are the worst line of the table, 1.8 times on node.
