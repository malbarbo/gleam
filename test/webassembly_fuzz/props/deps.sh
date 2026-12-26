#!/bin/sh
# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
# deps.sh: clones into deps/ the libraries that the properties use, at the
# commits they were tested with, and applies the patches of patches/, which
# give them the externals of the WebAssembly target.
set -e
cd "$(dirname "$0")"
fetch() {
  name=$1; url=$2; commit=$3
  rm -rf "deps/$name"
  git init -q "deps/$name"
  git -C "deps/$name" fetch -q --depth 1 "$url" "$commit"
  git -C "deps/$name" checkout -q FETCH_HEAD
  git -C "deps/$name" apply "../../patches/$name.patch"
}
fetch qcheck https://github.com/mooreryan/gleam_qcheck cf683fc30234b62ba65e22dc09465c082c5660e0
fetch prng https://github.com/giacomocavalieri/prng b014183953531cb8820bb25c6cfe92004882f3b4
fetch exception https://github.com/lpil/exception 16a540f5afd80070dc7b1b0206932fde78b0b3fc
fetch gleam_regexp https://github.com/gleam-lang/regexp 4764177ecd1a818f4eba496d0a2af97f3c04a6b2
