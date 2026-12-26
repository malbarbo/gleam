#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# run.sh [wasmtime|node]: builds each variant of src/shapes.gleam, sort_flat
# and sort_nested, and prints its output and the count of its user
# instructions, by `perf stat` on one core.
set -euo pipefail
cd "$(dirname "$0")"
runtime=${1:-wasmtime}
GLEAM=${GLEAM:-$(cd ../../.. && pwd)/target/release/gleam}
F="-W function-references=y -W gc=y -W exceptions=y"
# On node a call costs less and the start more, so it runs more of them.
case $runtime in
  wasmtime) rounds=2000; sorts=10 ;;
  node) rounds=50000; sorts=10 ;;
  *) echo "unknown runtime: $runtime" >&2; exit 1 ;;
esac

count() {
  if [ "$runtime" = wasmtime ]; then
    "$GLEAM" build --no-print-progress >/dev/null
    wasmtime compile $F build/dev/webassembly/case_bench/case_bench.wasm -o case_bench.cwasm
    cmd=(wasmtime run --allow-precompiled $F case_bench.cwasm)
  else
    cmd=("$GLEAM" run --no-print-progress)
  fi
  out=$("${cmd[@]}")
  ins=$(taskset -c 0 perf stat -x, -e instructions:u -r 3 "${cmd[@]}" 2>&1 >/dev/null | grep cpu_core | cut -d, -f1)
  echo "$1 $out $ins"
}

# shape, the function that makes its inputs, and its number of subjects.
for s in "pair inputs_t 2" "union inputs_u 2" "deep input_deep 1" \
  "list input_list 1" "bits input_bits 1" "prefix input_prefix 1" \
  "null2 inputs_t 2" "null1 input_list 1"; do
  read -r name input arity <<<"$s"
  variants="flat nested"
  case $name in null*) variants=flat ;; esac
  for v in $variants; do
    if [ "$arity" = 2 ]; then
      call="let #(x, y) = p
      acc + shapes.${name}_$v(x, y)"
    else
      call="acc + shapes.${name}_$v(p)"
    fi
    cat >src/case_bench.gleam <<G
import gleam/int
import gleam/io
import gleam/list
import shapes

pub fn main() {
  let inputs =
    list.repeat(0, 1000)
    |> list.index_map(fn(_, i) { shapes.$input(i * 7 + i / 3) })
  io.println(int.to_string(go(inputs, $rounds, 0)))
}

fn go(inputs, n, acc) {
  case n {
    0 -> acc
    _ -> go(inputs, n - 1, list.fold(inputs, acc, fn(acc, p) {
      $call
    }))
  }
}
G
    count "$name $v"
  done
done

for v in flat nested; do
  cat >src/case_bench.gleam <<G
import gleam/int
import gleam/io
import gleam/list
import sort_$v

pub fn main() {
  let xs =
    list.repeat(0, 200_000)
    |> list.index_map(fn(_, i) { { i * 7919 + i / 3 } % 100_003 })
  io.println(int.to_string(go(xs, $sorts, 0)))
}

fn go(xs, n, acc) {
  case n {
    0 -> acc
    _ -> {
      let assert [first, ..] = sort_$v.sort_$v(xs, int.compare)
      go(xs, n - 1, acc + first)
    }
  }
}
G
  count "sort $v"
done
rm src/case_bench.gleam
