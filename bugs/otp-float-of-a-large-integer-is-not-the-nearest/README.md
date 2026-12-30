<!--
  SPDX-License-Identifier: Apache-2.0
  SPDX-FileCopyrightText: 2026 The Gleam contributors
-->

# The float of a large integer is not the nearest one

**Kind:** wrong output -- the result is 1 ulp away from the nearest float.
**Component:** `erlang:float/1` of Erlang/OTP, and the conversion of an integer in
an arithmetic operation, which `int.to_float` of gleam-stdlib uses on the Erlang
target.
**Version:** OTP 27, erts 15.2.7. Other versions were not tested.
**Reported:** not reported.

## Reproduce

```sh
erl -noshell -eval 'io:format("~p~n", [float(30064402591770817853)]), halt().'
# 3.006440259177082e19
```

The two floats around the number are 30064402591770816512, at a distance of 1341,
and 30064402591770820608, at a distance of 2755. The expected result is the first,
`3.0064402591770817e19`, which `float(30064402591770817853)` of Python gives.

## Where it was met

The case 94 of `VARIANT=big BITS=400 ./run.sh arith 26 200` in
`test/webassembly_fuzz`, the only one of 12000 that differs because of it. The
backend gives the nearest float.
