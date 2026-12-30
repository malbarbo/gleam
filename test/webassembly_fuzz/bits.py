#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Generates cases of bit arrays (construction and patterns) to compare the
targets.

Usage: bits.py SEED N > fuzz.gleam
Each case is a function `cK() -> String`; main prints "K <result>". Values go
through `id` so that they do not become literals. In the patterns, the data
is built from the pattern itself (so that it matches most of the time) and
sometimes spoiled."""

import os
import random
import struct
import sys

seed, n = int(sys.argv[1]), int(sys.argv[2])
r = random.Random(seed)
# With more than 64, the integers and their segments may have up to this many
# bits, for `int = "big"`.
BITS = int(os.environ.get("BITS", "64"))
ANY_SIZE = BITS > 64
WIDE = [65, 71, 72, 95, 96, 97, 100, 128, 129, 160, 200]
WIDE_SIZES = [size for size in WIDE if size <= BITS]


def lit(v: int) -> str:
    return str(v)


def int_value(bits: int) -> int:
    choice = r.random()
    lim = bits + r.choice([0, 0, 40]) if ANY_SIZE else min(bits, 62)
    if choice < 0.3:
        return r.choice([0, 1, -1, 2**lim - 1, -(2 ** (lim - 1)), 2**lim, -(2**lim)])
    if choice < 0.5:
        return r.randint(-300, 300)
    return r.randint(-(2**lim), 2**lim)


def utf_len(text: str, enc: str) -> int:
    if enc.startswith("utf8"):
        return 8 * len(text.encode("utf-8"))
    if enc.startswith("utf16"):
        return 8 * len(text.encode("utf-16-be"))
    return 32 * len(text)


class Vars:
    def __init__(self) -> None:
        self.lets: list[tuple[str, str]] = []

    def new(self, prefix: str, value: str) -> str:
        name = f"{prefix}{len(self.lets)}"
        self.lets.append((name, value))
        return name


def construct_segment(vs: Vars, depth: int = 0) -> tuple[str, int]:
    """Returns (segment, size in bits)."""
    kind = r.random()
    if kind < 0.55:
        size = r.choice(
            [1, 2, 3, 5, 7, 8, 8, 9, 12, 15, 16, 16, 24, 31, 32, 33, 48, 63, 64, 70]
            + WIDE_SIZES
        )
        unit = None
        if r.random() < 0.15:
            unit = r.choice([1, 2, 3, 8])
            size = max(1, size // unit)
        v = int_value(min(BITS, size * (unit or 1)))
        opts = [f"size({vs.new('s', str(size)) if r.random() < 0.5 else size})"]
        if unit:
            opts.append(f"unit({unit})")
        if r.random() < 0.4:
            opts.append(r.choice(["big", "little"]))
        value = vs.new("v", lit(v)) if r.random() < 0.5 else lit(v)
        if r.random() < 0.1:
            # an expression as the value
            value = f"{{ {value} + {r.randint(-3, 3)} }}"
        return f"{value}:{'-'.join(opts)}", size * (unit or 1)
    if kind < 0.65:
        size = r.choice([16, 32, 64])
        v = r.choice(
            [
                "0.0",
                "-0.0",
                "1.5",
                "-2.25",
                "3.0e10",
                "1.0e-5",
                "65504.0",
                "123.456",
                "1.0e300",
            ]
        )
        if size == 16 and v in ("3.0e10", "123.456", "1.0e-5", "1.0e300"):
            v = "0.5"
        if size == 32 and v == "1.0e300":
            v = "2.0"
        name = vs.new("f", v)
        end = r.choice(["", "-little", "-big"])
        form = (
            r.choice([f"float-size({size})", f"size({size})-float"])
            if size != 64
            else r.choice(["float", "float-size(64)"])
        )
        return f"{name}:{form}{end}", size
    if kind < 0.75:
        text = r.choice(["A", "é", "€", "😀", "\u007f", "ࠀ", "￿", "\U00010000"])
        enc = r.choice(["utf8", "utf16", "utf32", "utf16-little", "utf32-little"])
        if r.random() < 0.3:
            # a code point in a variable (UtfCodepoint)
            name = vs.new("u", f"cp({ord(text)})")
            return (
                f"{name}:{enc.replace('-', '_codepoint-', 1) if '-' in enc else enc + '_codepoint'}",
                utf_len(text, enc),
            )
        return f'"{text}":{enc}', utf_len(text, enc)
    if kind < 0.88 and depth < 2:
        # another bit array, aligned or not
        parts = [construct_segment(vs, depth + 1) for _ in range(r.randint(0, 2))]
        length = sum(p[1] for p in parts)
        name = vs.new("b", f"<<{', '.join(p[0] for p in parts)}>>")
        c = r.random()
        if c < 0.5:
            return f"{name}:bits", length
        k = r.randint(0, length)
        return f"{name}:bits-size({k})", k
    text = r.choice(["", "ab", "é", "日本", "a😀"])
    name = vs.new("t", f'"{text}"')
    enc = r.choice(["utf8", "utf8", "utf16", "utf32"])
    return f"{name}:{enc}", utf_len(text, enc)


def construct_case(k: int) -> str:
    vs = Vars()
    segs = [construct_segment(vs)[0] for _ in range(r.randint(1, 4))]
    body = [f"  let {name} = id({value})" for name, value in vs.lets]
    body.append(f"  bit_array.inspect(<<{', '.join(segs)}>>)")
    return f"fn c{k}() -> String {{\n" + "\n".join(body) + "\n}\n"


def random_bits(nbits: int) -> list[str]:
    """Pieces of a construction with `nbits` random bits."""
    chunks = []
    while nbits > 0:
        k = min(nbits, r.choice([8, 16, 32]))
        v = r.choice([0, 2**k - 1, 2 ** (k - 1), r.randint(0, 2**k - 1)])
        chunks.append(f"{v}:size({k})")
        nbits -= k
    return chunks


def float_bits(size: int, little: bool) -> list[str]:
    if r.random() < 0.5:
        return random_bits(size)
    v = r.choice(
        [0.0, -0.0, 1.5, -2.25, 1e-3, 1e10, float("inf"), float("nan"), 65504.0, 5e-324]
    )
    fmt = ("<" if little else ">") + {16: "e", 32: "f", 64: "d"}[size]
    try:
        data = struct.pack(fmt, v)
    except OverflowError:
        data = struct.pack(fmt, float("inf"))
    return [str(b) for b in data]


def pattern_case(k: int) -> str:
    pat: list[str] = []
    data: list[str] = []
    shown: list[str] = []
    # (name, value) of a small unsigned integer already read
    prev_small: tuple[str, int] | None = None
    nvar = 0

    def var() -> str:
        nonlocal nvar
        nvar += 1
        return f"x{nvar}"

    outer_n = r.randint(0, 20)
    for _ in range(r.randint(1, 4)):
        kind = r.random()
        if kind < 0.55:
            size = r.choice(
                [1, 2, 3, 4, 5, 7, 8, 8, 9, 12, 16, 16, 24, 31, 32, 33, 40, 48, 63, 64]
                + WIDE_SIZES
            )
            unit = 1
            if r.random() < 0.1:
                unit = r.choice([2, 4, 8])
                size = max(1, size // unit)
            bits = size * unit
            signed = r.random() < 0.4
            if not signed and bits == 64 and not ANY_SIZE:
                signed = True
            opts = [f"size({size})"] + ([f"unit({unit})"] if unit > 1 else [])
            if signed:
                opts.append("signed")
            elif r.random() < 0.2:
                opts.append("unsigned")
            end = None
            if r.random() < 0.4:
                end = r.choice(["big", "little"])
                opts.append(end)
            if r.random() < 0.15:
                # a literal in the pattern: the data has the same value
                v = r.randint(0, min(2**bits - 1, 2**BITS if ANY_SIZE else 300))
                if signed and v >= 2 ** (bits - 1):
                    v = 2 ** (bits - 1) - 1
                if signed and r.random() < 0.5:
                    v = -v
                pat.append(f"{v}:{'-'.join(opts)}")
                data.append(
                    f"{v}:{'-'.join(o for o in opts if o not in ('signed', 'unsigned'))}"
                )
                prev_small = None
                continue
            x = var()
            pat.append(f"{x}:{'-'.join(opts)}")
            shown.append(f"int.to_string({x})")
            if bits <= 5 and not signed and end is None and unit == 1:
                v = r.randint(0, 2**bits - 1)
                data.append(f"{v}:size({bits})")
                prev_small = (x, v)
            else:
                data += random_bits(bits)
                prev_small = None
            continue
        prev = prev_small
        prev_small = None
        if kind < 0.65:
            size = r.choice([16, 32, 64])
            x = var()
            little = r.random() < 0.5
            pat.append(f"{x}:float-size({size}){'-little' if little else ''}")
            shown.append(f"float.to_string({x})")
            data += float_bits(size, little)
        elif kind < 0.75:
            size = r.randint(1, 3)
            x = var()
            pat.append(f"{x}:bytes-size({size})")
            shown.append(f"bit_array.inspect({x})")
            data += random_bits(8 * size)
        elif kind < 0.85:
            size = r.randint(1, 12)
            x = var()
            pat.append(f"{x}:bits-size({size})")
            shown.append(f"bit_array.inspect({x})")
            data += random_bits(size)
        elif kind < 0.93:
            x = var()
            if prev and r.random() < 0.7:
                name, size = prev
            else:
                name, size = "n", outer_n
            opt = r.choice(["", "-signed", "-little", "-unit(2)"])
            if opt == "-unit(2)":
                size *= 2
            pat.append(f"{x}:size({name}){opt}")
            shown.append(f"int.to_string({x})")
            data += random_bits(size)
        else:
            text = r.choice(["A", "é", "€", "😀"])
            enc = r.choice(["utf8", "utf16", "utf32", "utf16-little", "utf32-little"])
            pat.append(f'"{text}":{enc}')
            data.append(f'"{text}":{enc}')
    tail = r.choice(["", "", ", rest:bits", ", rest:bytes", ", _:bits", ", _:bytes"])
    if "rest" in tail:
        shown.append("bit_array.inspect(rest)")
    if tail:
        data += random_bits(r.choice([0, 0, 8, 16, 3, 13]))
    if r.random() < 0.2:
        # spoils the data: removes or adds pieces
        if data and r.random() < 0.5:
            data.pop(r.randrange(len(data)))
        else:
            data.insert(
                r.randint(0, len(data)), f"{r.randint(0, 255)}:size({r.randint(1, 8)})"
            )
    result = ' <> " " <> '.join(shown) if shown else '""'
    guard = ""
    if shown and shown[0].startswith("int.") and r.random() < 0.2:
        x = shown[0][len("int.to_string(") : -1]
        guard = f" if {x} > {r.randint(0, 5)}"
    body = [
        f"  let data = id(<<{', '.join(data)}>>)",
        f"  let n = id({outer_n})",
        "  case data {",
        f'    <<{", ".join(pat)}{tail}>>{guard} -> "match " <> {result}',
        '    _ -> "no"',
        "  }",
    ]
    return f"fn c{k}() -> String {{\n" + "\n".join(body) + "\n}\n"


print(
    "import gleam/bit_array\nimport gleam/float\nimport gleam/int\nimport gleam/io\nimport gleam/string\n"
)
print("fn id(x: a) -> a {\n  x\n}\n")
print(
    "fn cp(x: Int) -> UtfCodepoint {\n  let assert Ok(c) = string.utf_codepoint(x)\n  c\n}\n"
)
cases = []
for k in range(n):
    cases.append(construct_case(k) if r.random() < 0.4 else pattern_case(k))
print("\n".join(cases))
print("pub fn main() {")
for k in range(n):
    print(f'  io.println("{k} " <> c{k}())')
print("}")
