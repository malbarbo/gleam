#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# run.sh [TARGET...]: runs the properties on the targets (by default the
# three) with the local compiler.
cd "$(dirname "$0")" || exit 1
G=${GLEAM:-$(cd ../../.. && pwd)/target/release/gleam}
for t in ${@:-erlang javascript webassembly}; do
  echo "== $t"
  timeout 900 $G test --target $t 2>&1 | tail -${TAIL:-25}
done
