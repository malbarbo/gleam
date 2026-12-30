#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""Prints the user cycles of each program of src/int_bench.gleam, in the code
that the compiler generates with each `int` and in the prototype."""

import os
import re
import shutil
import subprocess
from pathlib import Path

from prototype import module

HERE = Path(__file__).resolve().parent
GLEAM = os.environ.get("GLEAM", str(HERE / "../../../target/release/gleam"))
ROUNDS = 5
PROGRAMS = ["small", "loops", "medium", "lists"]
WASMTIME = "wasmtime run -W gc=y,function-references=y,tail-call=y,exceptions=y"
ENGINES = {
    "node": lambda path, name: ["node", "--stack-size=4000", "run.ts", path, name],
    "wasmtime": lambda path, name: [*WASMTIME.split(), "--invoke", name, path],
}


def build() -> list[str]:
    """Writes the modules, and gives their names."""
    for name, inline in [("big_call", False), ("big_inline", True)]:
        wat = HERE / f"{name}.wat"
        wat.write_text(module(inline))
        output = ["-o", str(HERE / f"{name}.wasm")]
        subprocess.run(["wasm-tools", "parse", str(wat), *output], check=True)
    config = (HERE / "gleam.toml").read_text()
    for name, int_type in [("i64", "i64"), ("big", "big")]:
        project = HERE / "build" / name
        shutil.copytree(HERE / "src", project / "src", dirs_exist_ok=True)
        changed = config.replace('int = "i64"', f'int = "{int_type}"')
        (project / "gleam.toml").write_text(changed)
        subprocess.run([GLEAM, "build", "--no-print-progress"], cwd=project, check=True)
        built = project / "build/dev/webassembly/int_bench/int_bench.wasm"
        (HERE / f"{name}.wasm").write_bytes(built.read_bytes())
    return ["i64", "big", "big_call", "big_inline"]


def cycles(command: list[str]) -> int:
    """The user cycles of a command, which has to print 1, the True of Gleam."""
    perf = ["taskset", "-c", "2", "perf", "stat", "-x,", "-e", "cycles:u"]
    result = subprocess.run(
        [*perf, *command], cwd=HERE, capture_output=True, text=True, check=True
    )
    if result.stdout.strip() != "1":
        raise SystemExit(f"{command} printed {result.stdout!r}")
    counts = re.findall(r"^(\d+),.*cycles", result.stderr, re.MULTILINE)
    if not counts:
        raise SystemExit(f"perf counted no cycles:\n{result.stderr}")
    return sum(map(int, counts))


def main() -> None:
    variants = build()
    runs = [
        (engine, program, variant)
        for program in ["start", *PROGRAMS]
        for variant in variants
        for engine in ENGINES
    ]
    # The rounds take turns, so a moment of load does not fall on one variant.
    least: dict[tuple[str, str, str], int] = {}
    for _ in range(ROUNDS):
        for run in runs:
            engine, program, variant = run
            count = cycles(ENGINES[engine](f"{variant}.wasm", program))
            least[run] = min(least.get(run, count), count)

    print("engine", "program", *variants, "(millions of cycles, times i64)")
    for engine in ENGINES:
        for program in PROGRAMS:
            counts = [
                least[engine, program, variant] - least[engine, "start", variant]
                for variant in variants
            ]
            cells = [f"{count / 1e6:.0f} {count / counts[0]:.2f}" for count in counts]
            print(engine, program, *cells, sep="\t")


if __name__ == "__main__":
    main()
