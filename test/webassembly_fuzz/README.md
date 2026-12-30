<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Differential fuzzing of the WebAssembly target

Each generator writes a Gleam program with N cases (`cK() -> String`), whose
`main` prints `K result`. `run.sh` runs the program on Erlang, JavaScript and
WebAssembly, and compares the outputs with the one of Erlang.

    ./run.sh GENERATOR SEED N            # e.g. ./run.sh bits 1 300
    VARIANT=js ./run.sh strings 1 500    # proj/gleam-js.toml: string = "js_string"
    VARIANT=i32 BITS=32 ./run.sh arith 1 300  # int = "i32", and Ints of 32 bits
    VARIANT=big BITS=400 ./run.sh arith 1 300  # int = "big", and Ints of 400 bits
    VARIANT=big BITS=200 ./run.sh bits 1 300   # segments of up to 200 bits

- The generators: `bits.py`, `arith.py`, `strings.py`, `cases.py` and
  `math.py`.
- The outputs go to `out/GENERATOR-SEED.{erlang,javascript,webassembly}`,
  normalized by `norm.py` into `.n`, with the differences in
  `.javascript.diff` and `.webassembly.diff`. The program is in
  `proj-GENERATOR-SEED/`.
- `show.py GENERATOR SEEDS...` shows the cases in which WebAssembly differs
  from Erlang, with the result of JavaScript and the code of the case.
- `classify.py FILE` splits the output of `show.py` into the cases in which
  WebAssembly gives the result of JavaScript and the others.
- `GLEAM` chooses the compiler, by default `target/release/gleam` of this
  repository.
- The standard library is the sibling checkout `../gleam-stdlib` of this
  repository (see `proj/gleam.toml`).

For many seeds: `seq 1 100 | xargs -P 6 -I{} ./run.sh bits {} 300`.

The targets differ by design, and these are not bugs: the format of
`inspect`, the division by -0.0, the integers past 2^53 on JavaScript, the
graphemes (`trim`, and `split_once` with "" is an error on Erlang), and
`float.power` with a fractional exponent (1 ulp, from the libm of fdlibm).
A `Float` that is an infinity is an error on Erlang, which ends the program, and
`int.to_float` of a number of more than 64 bits may be 1 ulp away on Erlang, see
`bugs/otp-float-of-a-large-integer-is-not-the-nearest`. With `VARIANT=big`, the
differences of JavaScript mean nothing.

`props/` has property tests, with `qcheck`, that run on the three targets.
