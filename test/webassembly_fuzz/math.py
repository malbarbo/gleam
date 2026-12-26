#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""math.py SEED N: pow, log, exp and sqrt of random values."""

import random
import sys

seed, n = int(sys.argv[1]), int(sys.argv[2])
r = random.Random(seed)


def flit(v: float) -> str:
    t = repr(v).replace("e+", "e")
    if "e" in t and "." not in t.split("e")[0]:
        m, e = t.split("e")
        t = f"{m}.0e{e}"
    return t


print("import gleam/float\nimport gleam/io\n\nfn id(x: a) -> a {\n  x\n}\n")
print(
    'fn s(x: Result(Float, Nil)) -> String {\n  case x {\n    Ok(x) -> float.to_string(x)\n    Error(_) -> "error"\n  }\n}\n'
)
print("pub fn main() {")
for k in range(n):
    x = r.uniform(0, 100) if r.random() < 0.5 else 10 ** r.uniform(-10, 10)
    y = round(r.uniform(-5, 5), r.choice([0, 1, 2, 6]))
    f = r.choice(["pow", "log", "exp", "sqrt"])
    if f == "pow":
        e = f"s(float.power(id({flit(x)}), {flit(float(y))}))"
    elif f == "log":
        e = f"s(float.logarithm(id({flit(x)})))"
    elif f == "exp":
        e = f"float.to_string(float.exponential(id({flit(r.uniform(-50, 50))})))"
    else:
        e = f"s(float.square_root(id({flit(x)})))"
    print(f'  io.println("{k} {f} " <> {e})')
print("}")
