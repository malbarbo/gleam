#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Generates cases of the arithmetic of Int and Float to compare the targets.

Usage: arith.py SEED N > fuzz.gleam
Each expression is evaluated here with the semantics of Gleam only to drop
the ones that leave 64 bits (Int) or give inf or nan (Float), on which the
targets differ by design. Erlang is the oracle."""

import math
import os
import random
import sys

seed, n = int(sys.argv[1]), int(sys.argv[2])
r = random.Random(seed)
BITS = int(os.environ.get("BITS", "64"))
I64 = 2 ** (BITS - 1)


class Out(Exception):
    pass


def chk[N: (int, float)](v: N) -> N:
    if isinstance(v, float):
        if math.isinf(v) or math.isnan(v):
            raise Out
    elif not -I64 <= v < I64:
        raise Out
    return v


def tdiv(a: int, b: int) -> int:
    if b == 0:
        return 0
    q = abs(a) // abs(b)
    return q if (a >= 0) == (b >= 0) else -q


def trem(a: int, b: int) -> int:
    if b == 0:
        return 0
    return a - b * tdiv(a, b)


def wide_int() -> int:
    """An integer of up to a quarter of the bits, so that a product fits: with
    random digits, or around a limit of the ones of 32 bits."""
    bits = r.randint(1, BITS // 4)
    if r.random() < 0.5:
        v = r.getrandbits(bits)
    else:
        v = 2 ** (bits // 32 * 32 + r.choice([-2, -1, 0, 30, 31])) if bits > 32 else 1
        v += r.randint(-1, 1)
    return -v if r.random() < 0.5 else v


def int_leaf(vs: list[tuple[str, str]]) -> tuple[str, int]:
    c = r.random()
    if c < 0.3:
        v = r.choice(
            [
                0,
                1,
                -1,
                2,
                -2,
                3,
                7,
                -7,
                10,
                255,
                256,
                2**31 - 1,
                -(2**31),
                2**32,
                2**53,
                2**53 + 1,
                2**62,
                -(2**62),
                2**63 - 1,
                -(2**63),
            ]
        )
    elif c < 0.7:
        v = r.randint(-100, 100)
    else:
        v = r.randint(-(2**40), 2**40)
    if BITS > 64 and r.random() < 0.5:
        v = wide_int()
    if not -I64 <= v < I64:
        v = r.randint(-100, 100)
    if r.random() < 0.6:
        name = f"i{len(vs)}"
        vs.append((name, str(v)))
        return name, v
    return (str(v), v) if v >= 0 or r.random() < 0.5 else (f"{{ {v} }}", v)


def flit(v: float) -> str:
    text = repr(v).replace("e+", "e")
    if "e" in text and "." not in text.split("e")[0]:
        m, e = text.split("e")
        text = f"{m}.0e{e}"
    return text


def float_leaf(vs: list[tuple[str, str]]) -> tuple[str, float]:
    c = r.random()
    if c < 0.4:
        v = r.choice(
            [
                0.0,
                -0.0,
                1.0,
                -1.0,
                0.5,
                -0.5,
                1.5,
                2.5,
                -2.5,
                0.1,
                0.2,
                1e-10,
                1e10,
                1e15,
                1e16,
                1e21,
                1e22,
                1.7976931348623157e308,
                5e-324,
                2.2250738585072014e-308,
                123.456,
                3.0e-5,
                4.35,
            ]
        )
    elif c < 0.7:
        v = round(r.uniform(-1000, 1000), r.randint(0, 6))
    else:
        v = r.uniform(-1, 1) * 10 ** r.randint(-20, 20)
    text = flit(v)
    if "inf" in text or "nan" in text:
        text, v = "1.0", 1.0
    if r.random() < 0.6:
        name = f"f{len(vs)}"
        vs.append((name, text))
        return name, v
    return (text, v) if not text.startswith("-") else (f"{{ {text} }}", v)


def int_expr(vs: list[tuple[str, str]], depth: int) -> tuple[str, int]:
    if depth <= 0 or r.random() < 0.25:
        return int_leaf(vs)
    c = r.random()
    if c < 0.45:
        op = r.choice(["+", "-", "*", "/", "%", "+", "-", "*"])
        a, av = int_expr(vs, depth - 1)
        b, bv = int_expr(vs, depth - 1)
        if r.random() < 0.3:
            b, bv = (
                int_leaf(vs)
                if r.random() < 0.5
                else (str(r.choice([0, 1, -1, 2, 3])), None)
            )
            if bv is None:
                bv = int(b)
        v = {
            "+": av + bv,
            "-": av - bv,
            "*": av * bv,
            "/": tdiv(av, bv),
            "%": trem(av, bv),
        }[op]
        return f"{{ {a} {op} {b} }}", chk(v)
    if c < 0.5:
        a, av = int_expr(vs, depth - 1)
        return f"-{a}" if not a.startswith("-") else f"{{ 0 - {a} }}", chk(-av)
    if c < 0.65:
        f = r.choice(
            [
                "bitwise_and",
                "bitwise_or",
                "bitwise_exclusive_or",
                "shift_left",
                "shift_right",
                "bitwise_not",
            ]
        )
        a, av = int_expr(vs, depth - 1)
        if f == "bitwise_not":
            return f"int.bitwise_not({a})", chk(~av)
        if f.startswith("shift"):
            k = r.randint(0, BITS - 1) if r.random() < 0.8 else r.randint(-3, 100)
            left = (f == "shift_left") == (k >= 0)
            v = av << abs(k) if left else av >> abs(k)
            return f"int.bitwise_{f}({a}, {k})", chk(v)
        b, bv = int_expr(vs, depth - 1)
        v = {
            "bitwise_and": av & bv,
            "bitwise_or": av | bv,
            "bitwise_exclusive_or": av ^ bv,
        }[f]
        return f"int.{f}({a}, {b})", chk(v)
    if c < 0.75:
        f = r.choice(["modulo", "floor_divide", "remainder", "divide"])
        a, av = int_expr(vs, depth - 1)
        b, bv = (
            int_expr(vs, depth - 1)
            if r.random() < 0.7
            else (str(r.choice([0, 1, -1, 3, -3])), None)
        )
        if bv is None:
            bv = int(b)
        if bv == 0:
            v = -7
        elif f == "modulo":
            v = av - bv * (av // bv)
        elif f == "floor_divide":
            v = av // bv
        elif f == "remainder":
            v = trem(av, bv)
        else:
            v = tdiv(av, bv)
        return f"ok({f}({a}, {b}))".replace(f"{f}(", f"int.{f}(", 1), chk(v)
    if c < 0.85:
        f = r.choice(["absolute_value", "min", "max", "clamp", "is_even"])
        a, av = int_expr(vs, depth - 1)
        if f == "absolute_value":
            return f"int.absolute_value({a})", chk(abs(av))
        if f == "is_even":
            return f"b(int.is_even({a}))", int(av % 2 == 0)
        b, bv = int_expr(vs, depth - 1)
        if f == "clamp":
            lo, hi = sorted([bv, min(av + 1, I64 - 1)])
            return f"int.clamp({a}, {lo}, {hi})", chk(min(max(av, lo), hi))
        return f"int.{f}({a}, {b})", chk(min(av, bv) if f == "min" else max(av, bv))
    if c < 0.93:
        f = r.choice(["truncate", "round", "floor", "ceiling"])
        a, av = float_expr(vs, depth - 1)
        if abs(av) >= I64 // 2:
            raise Out
        if f == "truncate":
            return f"float.truncate({a})", int(av)
        if f == "round":
            v = math.floor(abs(av) + 0.5) * (1 if av >= 0 else -1)
            return f"float.round({a})", v
        if f == "floor":
            return f"float.truncate(float.floor({a}))", math.floor(av)
        return f"float.truncate(float.ceiling({a}))", math.ceil(av)
    op = r.choice(["<", ">", "<=", ">=", "==", "!="])
    if r.random() < 0.5:
        a, av = int_expr(vs, depth - 1)
        b, bv = int_expr(vs, depth - 1)
    else:
        a, av = float_expr(vs, depth - 1)
        b, bv = float_expr(vs, depth - 1)
        op = op if op in ("==", "!=") else op + "."
    v = {
        "<": av < bv,
        ">": av > bv,
        "<=": av <= bv,
        ">=": av >= bv,
        "==": av == bv,
        "!=": av != bv,
    }[op.rstrip(".")]
    return f"b({a} {op} {b})", int(v)


def float_expr(vs: list[tuple[str, str]], depth: int) -> tuple[str, float]:
    if depth <= 0 or r.random() < 0.25:
        return float_leaf(vs)
    c = r.random()
    if c < 0.5:
        op = r.choice(["+.", "-.", "*.", "/."])
        a, av = float_expr(vs, depth - 1)
        b, bv = float_expr(vs, depth - 1)
        if op == "/.":
            v = 0.0 if bv == 0 else av / bv
        else:
            v = {"+.": av + bv, "-.": av - bv, "*.": av * bv}[op]
        return f"{{ {a} {op} {b} }}", chk(v)
    if c < 0.6:
        a, av = float_expr(vs, depth - 1)
        return f"float.negate({a})", -av
    if c < 0.7:
        a, av = int_expr(vs, depth - 1)
        return f"int.to_float({a})", float(av)
    if c < 0.85:
        f = r.choice(
            [
                "floor",
                "ceiling",
                "absolute_value",
                "min",
                "max",
                "square_root",
                "power",
                "to_precision",
            ]
        )
        a, av = float_expr(vs, depth - 1)
        if f in ("floor", "ceiling"):
            return f"float.{f}({a})", float(
                math.floor(av) if f == "floor" else math.ceil(av)
            )
        if f == "absolute_value":
            return f"float.absolute_value({a})", abs(av)
        if f == "square_root":
            return f"okf(float.square_root({a}))", math.sqrt(av) if av >= 0 else -7.0
        if f == "to_precision":
            k = r.randint(-3, 6)
            if abs(av) > 1e15:
                raise Out
            return f"float.to_precision({a}, {k})", av
        b, bv = float_expr(vs, depth - 1)
        if f == "power":
            b, bv = r.choice(
                [
                    ("2.0", 2.0),
                    ("0.5", 0.5),
                    ("-1.0", -1.0),
                    ("3.0", 3.0),
                    ("0.0", 0.0),
                    ("1.5", 1.5),
                ]
            )
            try:
                v = math.pow(av, bv)
            except (ValueError, OverflowError, ZeroDivisionError):
                v = -7.0
            if av < 0 and bv != int(bv):
                v = -7.0
            if av == 0 and bv < 0:
                v = -7.0
            return f"okf(float.power({a}, {b}))", chk(v)
        return f"float.{f}({a}, {b})", min(av, bv) if f == "min" else max(av, bv)
    a, av = float_expr(vs, depth - 1)
    b, bv = float_expr(vs, depth - 1)
    return f"float.clamp({a}, {flit(min(av, bv))}, {flit(max(av, bv))})", av


def case(k: int) -> str:
    for _ in range(100):
        vs: list[tuple[str, str]] = []
        try:
            if r.random() < 0.5:
                e, _ = int_expr(vs, r.randint(1, 4))
                show = f"int.to_string({e})"
            else:
                e, _ = float_expr(vs, r.randint(1, 4))
                show = f"float.to_string({e})"
            if "e" in repr(_) and "clamp" in e:
                raise Out
            break
        except (Out, OverflowError, ValueError):
            continue
    else:
        vs, show = [], '"skip"'
    body = [f"  let {name} = id({value})" for name, value in vs]
    body.append(f"  {show}")
    return f"fn c{k}() -> String {{\n" + "\n".join(body) + "\n}\n"


print("import gleam/float\nimport gleam/int\nimport gleam/io\n")
print("fn id(x: a) -> a {\n  x\n}\n")
print(
    "fn ok(x: Result(Int, Nil)) -> Int {\n  case x {\n    Ok(x) -> x\n    Error(_) -> -7\n  }\n}\n"
)
print(
    "fn okf(x: Result(Float, Nil)) -> Float {\n  case x {\n    Ok(x) -> x\n    Error(_) -> -7.0\n  }\n}\n"
)
print("fn b(x: Bool) -> Int {\n  case x {\n    True -> 1\n    False -> 0\n  }\n}\n")
cases = [case(k) for k in range(n)]
print("\n".join(cases))
print("pub fn main() {")
for k in range(n):
    print(f'  io.println("{k} " <> c{k}())')
print("}")
