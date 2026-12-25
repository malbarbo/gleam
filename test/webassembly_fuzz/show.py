#!/usr/bin/env python3
"""show.py GEN SEED...: the cases in which wasm differs from Erlang, with the
result of JavaScript and the source of the case."""
import re, sys, os
d = os.path.dirname(os.path.abspath(__file__))
gen = sys.argv[1]
for seed in sys.argv[2:]:
    o = f"{d}/out/{gen}-{seed}"
    def load(t):
        try:
            return dict(l.rstrip("\n").split(" ", 1) for l in open(f"{o}.{t}.n") if " " in l)
        except FileNotFoundError:
            return {}
    e, j, w = load("erlang"), load("javascript"), load("webassembly")
    src = open(f"{d}/proj-{gen}-{seed}/src/fuzz.gleam").read()
    for k in e:
        if k in w and e[k] != w[k]:
            m = re.search(rf"fn c{k}\(\) -> String {{\n(.*?)\n}}\n", src, re.S)
            print(f"== {seed}/{k}\n  erl  {e[k]}\n  js   {j.get(k)}\n  wasm {w[k]}\n{m.group(1)}")
