// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

// Reads f64 bit patterns (hex, one per line) from stdin and prints the
// `float_to_string` of `gleam_stdlib.mjs` for each one. Used by the ignored
// test `num::tests::float_to_string_matches_node`.

import { readFileSync } from "node:fs";

// Copied from `gleam_stdlib.mjs`.
function float_to_string(float) {
  const string = float.toString().replace("+", "");
  if (string.indexOf(".") >= 0) {
    return string;
  } else {
    const index = string.indexOf("e");
    if (index >= 0) {
      return string.slice(0, index) + ".0" + string.slice(index);
    } else if (globalThis.Number.isInteger(float)) {
      return string + ".0";
    } else {
      // For NaN and Infinity we return it as JS representation.
      return "//js(" + string + ")";
    }
  }
}

const bits = new BigUint64Array(1);
const float = new Float64Array(bits.buffer);
const out = [];
for (const line of readFileSync(0, "utf8").split("\n")) {
  if (!line) continue;
  bits[0] = BigInt("0x" + line);
  out.push(float_to_string(float[0]));
}
process.stdout.write(out.join("\n") + "\n");
