// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

/** A plain object of `keys` keys: `name`, `age` and others. */
export function object(keys) {
  const object = { name: "text", age: 1 };
  for (let i = 2; i < keys; i++) object[`key${i}`] = i;
  return object;
}
