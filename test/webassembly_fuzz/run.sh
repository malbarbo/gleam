#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# run.sh GEN SEED N: generates a program, runs it on the three targets and
# compares the outputs (in out/GEN-SEED.*).
gen=$1; seed=$2; n=$3; d=$(dirname "$0"); G=${GLEAM:-$(cd "$d/../.." && pwd)/target/release/gleam}
p=$d/proj-$gen-$seed; rm -rf "$p"; mkdir -p "$p/src" "$d/out"; cp "$d/proj/gleam${VARIANT:+-$VARIANT}.toml" "$p/gleam.toml"
python3 "$d/$gen.py" "$seed" "$n" > "$p/src/fuzz.gleam"
o=$d/out/$gen-$seed
for t in erlang javascript webassembly; do
  (cd "$p" && timeout 300 $G run --no-print-progress --target $t > "$PWD/../out/$gen-$seed.$t" 2> "$PWD/../out/$gen-$seed.$t.err")
done
for t in erlang javascript webassembly; do python3 "$d/norm.py" < "$o.$t" > "$o.$t.n"; done
for t in javascript webassembly; do
  diff "$o.erlang.n" "$o.$t.n" > "$o.$t.diff" && rm "$o.$t.diff"
done
ls "$o".*.diff 2>/dev/null
