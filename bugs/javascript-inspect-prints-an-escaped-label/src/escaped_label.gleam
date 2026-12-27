// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

pub type Record {
  Record(constructor: Int, then: Int, prototype: Int, class: Int)
}

pub fn main() {
  echo Record(1, 2, 3, 4)
}
