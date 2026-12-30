<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# Properties with qcheck on the three targets

Properties of the standard library and of the language (Int, Float, String,
BitArray, list, dict, set) that hold on Erlang, JavaScript and WebAssembly.

    ./deps.sh                # once: clones and patches the libraries
    ./run.sh                 # the three targets, with the local compiler
    ./run.sh webassembly     # one target
    INT=big ./run.sh webassembly  # with an Int of any size
    TAIL=400 ./run.sh erlang # more output, to see the counterexample

`deps.sh` clones `qcheck`, `prng`, `exception` and `gleam_regexp` into
`deps/`, at the commits they were tested with, and applies the patches of
`patches/`, which give them the externals of the WebAssembly target. The
standard library and gleeunit are the sibling checkouts `../gleam-stdlib` and
`../gleeunit` of this repository. `GLEAM` chooses the compiler, by default
`target/release/gleam` of this repository.

The seed changes on each run: run it a few times. For WebAssembly with the
strings of JavaScript, add `string = "js_string"` to `[webassembly]` in
`gleam.toml`.

- `test/props/gen.gleam`: the generators. The prng of qcheck only draws from
  ranges of up to 32 bits (with more, it loops), so the integers of 64 bits
  are built from pieces of 16. On JavaScript the integers stay within 2^53
  (2^31 in the bitwise operations).
- The properties avoid the differences between the targets that are by
  design: `-0.0 == 0.0` is false on Erlang, a Float that overflows is
  `badarith` on Erlang, and `min_int / -1`.
- A known bug of OTP 27: `string:find("a🇧🇷🇧🇷", "a🇧🇷") == nomatch`.
