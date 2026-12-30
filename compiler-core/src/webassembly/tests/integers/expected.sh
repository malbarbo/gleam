#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# Writes what each program of this directory prints on Erlang to its .txt.
set -eu
here=$(cd "$(dirname "$0")" && pwd)
gleam=${GLEAM:-$here/../../../../../target/release/gleam}
project=$(mktemp -d)
trap 'rm -r "$project"' EXIT
mkdir "$project/src"
printf 'name = "%s"\nversion = "1.0.0"\n' expected >"$project/gleam.toml"
cp "$here"/*.gleam "$project/src"
cd "$project"
for program in "$here"/*.gleam; do
  name=$(basename "$program" .gleam)
  [ "$name" != numbers ] || continue
  "$gleam" run --target erlang --no-print-progress --module "$name" 2>&1 |
    sed 's/\x1b\[[0-9]*m//g' | grep -v '^src/' >"$here/$name.txt"
done
