#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# run.sh [TARGET...]: runs the properties on the targets (by default the
# three) with the local compiler, in a copy of the project, so that nothing
# is left from another version of it. INT=big gives WebAssembly an Int of any
# size.
cd "$(dirname "$0")" || exit 1
G=${GLEAM:-$(cd ../../.. && pwd)/target/release/gleam}
INT=${INT:-i64}
copy=../proj-props-$INT
rm -rf "$copy"
mkdir "$copy" || exit 1
cp -R src test deps "$copy"
sed "s/^int = .*/int = \"$INT\"/" gleam.toml >"$copy/gleam.toml"
cd "$copy" || exit 1
for t in ${@:-erlang javascript webassembly}; do
  echo "== $t"
  timeout 900 $G test --target $t 2>&1 | tail -${TAIL:-25}
done
