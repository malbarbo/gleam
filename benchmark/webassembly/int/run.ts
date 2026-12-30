// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

// node run.ts <module> <export>: calls an export that takes nothing and prints
// its result. The functions that the module imports do nothing.
import { readFileSync } from "node:fs";
import process from "node:process";

const [path, name] = process.argv.slice(2);
const module = new WebAssembly.Module(readFileSync(path));
const imports: Record<string, Record<string, () => number>> = {};
for (const { module: from, name } of WebAssembly.Module.imports(module)) {
  (imports[from] ??= {})[name] = () => 0;
}
const { exports } = new WebAssembly.Instance(module, imports);
console.log((exports[name] as () => number)());
