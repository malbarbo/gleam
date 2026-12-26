#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Generates cases of strings and Unicode to compare the targets.

Usage: strings.py SEED N > fuzz.gleam
Strings are shown as lists of code points (`show`), so that line breaks and
invisible characters do not get in the way of the comparison by lines."""

import random
import sys

seed, n = int(sys.argv[1]), int(sys.argv[2])
r = random.Random(seed)

PIECES = [
    "a",
    "b",
    "Z",
    "0",
    " ",
    "  ",
    "\t",
    "\n",
    "\r\n",
    "é",
    "é",
    "ß",
    "İ",
    "ﬁ",
    "Σ",
    "ς",
    " ",
    "﻿",
    "日本",
    "😀",
    "🇧🇷",
    "👨‍👩‍👧",
    "\u0000",
    "‍",
    "ab",
    "aba",
    "\U0001f44d\U0001f3fd",
    "ǅ",
    " ",
    "ẍ",
    "Ⅻ",
    "́",
    "ñ",
    "Å",
    "가",
]


def gleam_string(s: str) -> str:
    out = []
    for ch in s:
        c = ord(ch)
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif (
            c < 0x20 or c in (0x7F, 0x2028, 0xFEFF, 0x200D, 0xA0) or 0x300 <= c < 0x370
        ):
            out.append(f"\\u{{{c:X}}}")
        else:
            out.append(ch)
    return '"' + "".join(out) + '"'


def rand_text() -> str:
    return "".join(r.choice(PIECES) for _ in range(r.randint(0, 5)))


class Vars:
    def __init__(self) -> None:
        self.lets: list[tuple[str, str]] = []

    def text(self) -> str:
        t = gleam_string(rand_text())
        if r.random() < 0.7:
            name = f"s{len(self.lets)}"
            self.lets.append((name, t))
            return name
        return t

    def int(self, lo: int = -3, hi: int = 8) -> str:
        v = r.randint(lo, hi)
        if r.random() < 0.5:
            name = f"i{len(self.lets)}"
            self.lets.append((name, str(v)))
            return name
        return str(v) if v >= 0 else f"{{ {v} }}"


def str_expr(vs: Vars, depth: int) -> str:
    """A String expression."""
    if depth <= 0 or r.random() < 0.2:
        return vs.text()

    def a() -> str:
        return str_expr(vs, depth - 1)

    c = r.randrange(22)
    return [
        lambda: f"{a()} <> {a()}",
        lambda: f"string.reverse({a()})",
        lambda: f"string.slice({a()}, {vs.int()}, {vs.int(0, 6)})",
        lambda: f"string.drop_start({a()}, {vs.int()})",
        lambda: f"string.drop_end({a()}, {vs.int()})",
        lambda: f"string.pad_start({a()}, {vs.int(0, 8)}, {vs.text()})",
        lambda: f"string.pad_end({a()}, {vs.int(0, 8)}, {vs.text()})",
        lambda: f"string.replace({a()}, {vs.text()}, {vs.text()})",
        lambda: f"string.uppercase({a()})",
        lambda: f"string.lowercase({a()})",
        lambda: f"string.trim({a()})",
        lambda: f"string.trim_start({a()})",
        lambda: f"string.trim_end({a()})",
        lambda: f"string.capitalise({a()})",
        lambda: f"string.crop({a()}, {vs.text()})",
        lambda: f"string.repeat({a()}, {vs.int(0, 3)})",
        lambda: f'string.join(string.split({a()}, {vs.text()}), "|")',
        lambda: f'string.join(string.to_graphemes({a()}), "|")',
        lambda: f"o(string.first({a()}))",
        lambda: f"o(string.last({a()}))",
        lambda: f"pair(string.split_once({a()}, {vs.text()}))",
        lambda: f"cps(string.to_utf_codepoints({a()}))",
    ][c]()


def any_expr(vs: Vars, depth: int) -> str:
    """(expression, how to show it)."""
    c = r.randrange(14)

    def s() -> str:
        return str_expr(vs, depth)

    if c < 5:
        return f"show({s()})"
    return [
        lambda: f"int.to_string(string.length({s()}))",
        lambda: f"int.to_string(string.byte_size({s()}))",
        lambda: f"b(string.contains({s()}, {vs.text()}))",
        lambda: f"b(string.starts_with({s()}, {vs.text()}))",
        lambda: f"b(string.ends_with({s()}, {vs.text()}))",
        lambda: f"b({s()} == {s()})",
        lambda: f"ord(string.compare({s()}, {s()}))",
        lambda: f"bits(bit_array.from_string({s()}))",
        lambda: f"prefix({s()})",
    ][c - 5]()


def bit_case(vs: Vars) -> str:
    """bit_array.to_string of bytes that may be invalid."""
    data = [
        str(
            r.choice(
                [
                    0x41,
                    0xC3,
                    0xA9,
                    0xE2,
                    0x82,
                    0xAC,
                    0xF0,
                    0x9F,
                    0x98,
                    0x80,
                    0xFF,
                    0xC0,
                    0xED,
                    0xA0,
                    0x80,
                    0xEF,
                    0xBB,
                    0xBF,
                    0,
                ]
            )
        )
        for _ in range(r.randint(0, 6))
    ]
    return f"rs(bit_array.to_string(<<{', '.join(data)}>>))"


def case(k: int) -> str:
    vs = Vars()
    if r.random() < 0.1:
        e = bit_case(vs)
    else:
        e = any_expr(vs, r.randint(0, 3))
    body = [f"  let {name} = id({value})" for name, value in vs.lets]
    body.append(f"  {e}")
    return f"fn c{k}() -> String {{\n" + "\n".join(body) + "\n}\n"


PRELUDE = """import gleam/bit_array
import gleam/int
import gleam/io
import gleam/list
import gleam/order
import gleam/string

fn id(x: a) -> a {
  x
}

fn show(s: String) -> String {
  "[" <> cps(string.to_utf_codepoints(s)) <> "]"
}

fn cps(cs: List(UtfCodepoint)) -> String {
  cs
  |> list.map(fn(c) { int.to_string(string.utf_codepoint_to_int(c)) })
  |> string.join(",")
}

fn o(x: Result(String, Nil)) -> String {
  case x {
    Ok(s) -> "Ok" <> show(s)
    Error(_) -> "Error"
  }
}

fn rs(x: Result(String, Nil)) -> String {
  o(x)
}

fn pair(x: Result(#(String, String), Nil)) -> String {
  case x {
    Ok(#(a, b)) -> "Ok" <> show(a) <> show(b)
    Error(_) -> "Error"
  }
}

fn b(x: Bool) -> String {
  case x {
    True -> "True"
    False -> "False"
  }
}

fn ord(x: order.Order) -> String {
  case x {
    order.Lt -> "Lt"
    order.Eq -> "Eq"
    order.Gt -> "Gt"
  }
}

fn bits(x: BitArray) -> String {
  bit_array.inspect(x)
}

fn prefix(s: String) -> String {
  case s {
    "a" <> rest -> "a+" <> show(rest)
    "é" <> rest -> "é+" <> show(rest)
    "\\r\\n" <> rest -> "crlf+" <> show(rest)
    "😀" <> rest -> "smile+" <> show(rest)
    "" -> "empty"
    _ -> "other"
  }
}
"""

print(PRELUDE)
print("\n".join(case(k) for k in range(n)))
print("pub fn main() {")
for k in range(n):
    print(f'  io.println("{k} " <> c{k}())')
print("}")
