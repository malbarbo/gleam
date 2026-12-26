#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Generates cases of `case` with nested patterns and guards, equality and
inspect.

Usage: cases.py SEED N > fuzz.gleam
The patterns are derived from the value (so that they match often) and
sometimes changed or replaced by random patterns of the type."""

import random
import sys
from typing import Any

seed, n = int(sys.argv[1]), int(sys.argv[2])
r = random.Random(seed)

INT, FLOAT, STRING, BOOL, NIL, T, R = (
    ("Int",),
    ("Float",),
    ("String",),
    ("Bool",),
    ("Nil",),
    ("T",),
    ("R",),
)
# A type is a tuple of its name and the types of its parameters, like
# ("List", ("Int",)).
Type = tuple[Any, ...]
# Values are Python trees: ("Int", 3), ("List", [..]), ("Ctor", name, [args])...
Value = tuple[Any, ...]

STRS = ["", "a", "ab", "abc", "é", "日本", "a\\nb", "😀x", "b"]


def rand_type(depth: int) -> Type:
    if depth <= 0:
        return r.choice([INT, FLOAT, STRING, BOOL, T, INT])
    c = r.random()
    if c < 0.35:
        return r.choice([INT, FLOAT, STRING, BOOL, NIL, T, R, INT, STRING])
    if c < 0.55:
        return ("List", rand_type(depth - 1))
    if c < 0.75:
        return ("Tuple",) + tuple(rand_type(depth - 1) for _ in range(r.randint(1, 3)))
    if c < 0.88:
        return ("Result", rand_type(depth - 1), rand_type(depth - 1))
    return ("Option", rand_type(depth - 1))


def gtype(t: Type) -> str:
    k = t[0]
    if k == "List":
        return f"List({gtype(t[1])})"
    if k == "Tuple":
        return f"#({', '.join(gtype(x) for x in t[1:])})"
    if k == "Result":
        return f"Result({gtype(t[1])}, {gtype(t[2])})"
    if k == "Option":
        return f"Option({gtype(t[1])})"
    return k


def rand_value(t: Type, depth: int = 3) -> Value:
    k = t[0]
    if k == "Int":
        return ("Int", r.choice([0, 1, -1, 2, 3, 7, 42, -5, 1000]))
    if k == "Float":
        return ("Float", r.choice(["0.0", "1.5", "-2.0", "3.25", "1.0e10", "0.1"]))
    if k == "String":
        return ("String", r.choice(STRS))
    if k == "Bool":
        return ("Ctor", r.choice(["True", "False"]), [])
    if k == "Nil":
        return ("Ctor", "Nil", [])
    if k == "List":
        return (
            "List",
            [
                rand_value(t[1], depth - 1)
                for _ in range(r.randint(0, 3 if depth > 0 else 1))
            ],
        )
    if k == "Tuple":
        return ("Tuple", [rand_value(x, depth - 1) for x in t[1:]])
    if k == "Result":
        if r.random() < 0.5:
            return ("Ctor", "Ok", [rand_value(t[1], depth - 1)])
        return ("Ctor", "Error", [rand_value(t[2], depth - 1)])
    if k == "Option":
        if r.random() < 0.3:
            return ("Ctor", "None", [])
        return ("Ctor", "Some", [rand_value(t[1], depth - 1)])
    if k == "R":
        c = rand_value(("Option", INT), depth - 1)
        return ("Ctor", "R", [rand_value(INT), rand_value(STRING), c])
    # T
    c = r.random() if depth > 0 else r.random() * 0.5
    if c < 0.2:
        return ("Ctor", "A", [])
    if c < 0.45:
        return ("Ctor", "B", [rand_value(INT)])
    if c < 0.7:
        return ("Ctor", "C", [rand_value(STRING), rand_value(T, depth - 1)])
    return (
        "Ctor",
        "D",
        [
            rand_value(FLOAT),
            ("List", [rand_value(T, depth - 2) for _ in range(r.randint(0, 2))]),
        ],
    )


def expr(v: Value) -> str:
    k = v[0]
    if k == "Int":
        return str(v[1])
    if k == "Float":
        return v[1]
    if k == "String":
        return f'"{v[1]}"'
    if k == "List":
        return f"[{', '.join(expr(x) for x in v[1])}]"
    if k == "Tuple":
        return f"#({', '.join(expr(x) for x in v[1])})"
    name, args = v[1], v[2]
    return f"{name}({', '.join(expr(a) for a in args)})" if args else name


def ctor_types(t: Type, name: str) -> list[Type]:
    k = t[0]
    if k == "Result":
        return [t[1]] if name == "Ok" else [t[2]]
    if k == "Option":
        return [t[1]] if name == "Some" else []
    if k == "R":
        return [INT, STRING, ("Option", INT)]
    if k == "T":
        return {"A": [], "B": [INT], "C": [STRING, T], "D": [FLOAT, ("List", T)]}[name]
    return []


class Pat:
    def __init__(self) -> None:
        self.vars: list[tuple[str, Type]] = []

    def var(self, t: Type) -> str:
        name = f"v{len(self.vars)}"
        self.vars.append((name, t))
        return name


def other_ctor(t: Type, name: str) -> str:
    k = t[0]
    choices = {
        "Result": ["Ok", "Error"],
        "Option": ["Some", "None"],
        "T": ["A", "B", "C", "D"],
        "Bool": ["True", "False"],
    }.get(k, [name])
    return r.choice(choices)


def pattern(
    t: Type, v: Value | None, p: Pat, depth: int = 0, binds: bool = True
) -> str:
    """A pattern for the type `t`, derived from the value `v` (or None)."""
    c = r.random()
    if c < 0.12 + 0.1 * depth or (v is None and c < 0.4):
        if binds and r.random() < 0.6:
            return p.var(t)
        return "_"
    k = t[0]
    if v is None or r.random() < 0.08:
        v = rand_value(t, 2)
    if k == "Int":
        x = v[1] if r.random() < 0.8 else v[1] + 1
        return str(x)
    if k == "Float":
        return v[1] if r.random() < 0.8 else "9.5"
    if k == "String":
        s = v[1]
        if r.random() < 0.4 and binds:
            cut = r.randint(0, len(s.replace("\\n", "\n")))
            prefix = s.replace("\\n", "\n")[:cut].replace("\n", "\\n")
            rest = p.var(STRING) if r.random() < 0.7 else "_"
            return f'"{prefix}" <> {rest}'
        return f'"{s}"' if r.random() < 0.8 else '"zz"'
    if k == "Nil":
        return "Nil"
    if k == "List":
        items = v[1]
        c = r.random()
        if c < 0.4:
            return (
                f"[{', '.join(pattern(t[1], x, p, depth + 1, binds) for x in items)}]"
            )
        if c < 0.8 and binds:
            m = r.randint(0, len(items))
            head = [pattern(t[1], x, p, depth + 1, binds) for x in items[:m]]
            tail = p.var(t) if r.random() < 0.6 else "_"
            return f"[{', '.join(head + ['..' + tail])}]"
        m = r.randint(0, len(items))
        head = [pattern(t[1], x, p, depth + 1, binds) for x in items[:m]]
        return f"[{', '.join(head + ['..'])}]" if head else "[..]"
    if k == "Tuple":
        return f"#({', '.join(pattern(x, y, p, depth + 1, binds) for x, y in zip(t[1:], v[1]))})"
    name, args = v[1], v[2]
    if r.random() < 0.15:
        name = other_ctor(t, name)
        args = [None] * len(ctor_types(t, name))
    tys = ctor_types(t, name)
    if not tys:
        return name

    def sub(i: int) -> str:
        return pattern(tys[i], args[i], p, depth + 1, binds)

    if name == "D" and r.random() < 0.5:
        # labelled fields, sometimes with `..`
        order = [0, 1]
        r.shuffle(order)
        if r.random() < 0.4:
            order = order[:1]
        fields = [f"{'xy'[i]}: {sub(i)}" for i in order] + (
            [".."] if len(order) == 1 else []
        )
        return f"D({', '.join(fields)})"
    if name == "R" and r.random() < 0.5:
        return "R(..)" if r.random() < 0.3 else f"R(b: {sub(1)}, ..)"
    return f"{name}({', '.join(sub(i) for i in range(len(tys)))})"


def guard(p: Pat) -> str:
    """A guard on the bound variables (or nothing)."""
    usable = [
        (n, t)
        for n, t in p.vars
        if t[0] in ("Int", "Float", "String", "Bool", "Tuple", "R")
    ]
    if not usable or r.random() < 0.5:
        return ""
    parts = []
    for _ in range(r.randint(1, 2)):
        name, t = r.choice(usable)
        k = t[0]
        if k == "Int":
            parts.append(
                f"{name} {r.choice(['>', '<', '>=', '==', '!='])} {r.choice([0, 1, 3, -1, 42])}"
            )
        elif k == "Float":
            parts.append(
                f"{name} {r.choice(['>.', '<.', '=='])} {r.choice(['0.0', '1.5', '-2.0'])}"
            )
        elif k == "String":
            parts.append(f'{name} {r.choice(["==", "!="])} "{r.choice(STRS)}"')
        elif k == "Bool":
            parts.append(name if r.random() < 0.5 else f"!{name}")
        elif k == "R":
            parts.append(f"{name}.a > {r.choice([0, 3])}")
        else:
            i = r.randrange(len(t) - 1)
            sub = t[i + 1]
            if sub[0] == "Int":
                parts.append(f"{name}.{i} > {r.choice([0, 3])}")
            else:
                parts.append(f"{name}.{i} == {name}.{i}")
    return " if " + f" {r.choice(['&&', '||'])} ".join(parts)


def case_case(k: int) -> str:
    nsub = r.choice([1, 1, 1, 2])
    types = [rand_type(2) for _ in range(nsub)]
    values = [rand_value(t) for t in types]
    lets = [
        f"  let x{i}: {gtype(t)} = id({expr(v)})"
        for i, (t, v) in enumerate(zip(types, values))
    ]
    clauses = []
    for c in range(r.randint(1, 4)):
        p = Pat()
        if r.random() < 0.15:
            # alternatives without variables
            alts = []
            for _ in range(2):
                q = Pat()
                alts.append(
                    ", ".join(
                        pattern(t, v if r.random() < 0.6 else None, q, binds=False)
                        for t, v in zip(types, values)
                    )
                )
            pats = " | ".join(alts)
        else:
            subs = []
            for t, v in zip(types, values):
                sp = pattern(t, v if r.random() < 0.8 else None, p)
                if r.random() < 0.1 and sp not in ("_",) and not sp.startswith("v"):
                    sp = f"{sp} as {p.var(t)}"
                subs.append(sp)
            pats = ", ".join(subs)
        g = guard(p)
        shown = [f"string.inspect({n})" for n, _ in p.vars]
        body = f'"{c}" <> ' + (' <> " " <> '.join(shown) if shown else '""')
        clauses.append(f"    {pats}{g} -> {body}")
    clauses.append(f'    {", ".join("_" for _ in types)} -> "none"')
    subj = ", ".join(f"x{i}" for i in range(nsub))
    return (
        f"fn c{k}() -> String {{\n"
        + "\n".join(lets)
        + f"\n  case {subj} {{\n"
        + "\n".join(clauses)
        + "\n  }\n}\n"
    )


def mutate(v: Value) -> Value:
    k = v[0]
    if k == "Int":
        return ("Int", v[1] + r.choice([1, -1]))
    if k == "Float":
        return ("Float", "2.5" if v[1] != "2.5" else "0.5")
    if k == "String":
        return ("String", v[1] + "x")
    if k in ("List", "Tuple"):
        if v[1] and r.random() < 0.8:
            items = list(v[1])
            i = r.randrange(len(items))
            items[i] = mutate(items[i])
            return (k, items)
        return v
    if v[2] and r.random() < 0.7:
        args = list(v[2])
        i = r.randrange(len(args))
        args[i] = mutate(args[i])
        return ("Ctor", v[1], args)
    return v


def eq_case(k: int) -> str:
    t = rand_type(3)
    v = rand_value(t)
    w = v if r.random() < 0.5 else mutate(v)
    c = r.random()
    lets = [
        f"  let a: {gtype(t)} = id({expr(v)})",
        f"  let b: {gtype(t)} = id({expr(w)})",
    ]
    if c < 0.5:
        e = "bool.to_string(a == b) <> bool.to_string(a != b)"
    elif c < 0.8:
        e = "string.inspect(a)"
    else:
        e = "string.inspect(#(a, b, [a, b]))"
    return f"fn c{k}() -> String {{\n" + "\n".join(lets) + f"\n  {e}\n}}\n"


PRELUDE = """import gleam/bool
import gleam/io
import gleam/option.{type Option, None, Some}
import gleam/string

pub type T {
  A
  B(Int)
  C(String, T)
  D(x: Float, y: List(T))
}

pub type R {
  R(a: Int, b: String, c: Option(Int))
}

fn id(x: a) -> a {
  x
}
"""

print(PRELUDE)
print("\n".join(case_case(k) if r.random() < 0.7 else eq_case(k) for k in range(n)))
print("pub fn main() {")
for k in range(n):
    print(f'  io.println("{k} " <> c{k}())')
print("}")
