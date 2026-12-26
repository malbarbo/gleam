#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""show.py GEN SEED...: the cases in which wasm differs from Erlang, with the
result of JavaScript and the source of the case."""

import os
import re
import sys

d = os.path.dirname(os.path.abspath(__file__))
gen = sys.argv[1]


def load(prefix: str, target: str) -> dict[str, str]:
    try:
        with open(f"{prefix}.{target}.n") as file:
            return dict(line.rstrip("\n").split(" ", 1) for line in file if " " in line)
    except FileNotFoundError:
        return {}


for seed in sys.argv[2:]:
    o = f"{d}/out/{gen}-{seed}"
    e, j, w = load(o, "erlang"), load(o, "javascript"), load(o, "webassembly")
    with open(f"{d}/proj-{gen}-{seed}/src/fuzz.gleam") as file:
        src = file.read()
    for k in e:
        if k in w and e[k] != w[k]:
            m = re.search(rf"fn c{k}\(\) -> String {{\n(.*?)\n}}\n", src, re.DOTALL)
            body = m.group(1) if m else "(the source of the case was not found)"
            print(
                f"== {seed}/{k}\n  erl  {e[k]}\n  js   {j.get(k)}\n  wasm {w[k]}\n{body}"
            )
