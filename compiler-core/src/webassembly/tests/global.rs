// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The global `Dynamic`, see `global`.

use super::run_ok;

pub(super) const GLOBAL: &str = r#"
@external(webassembly, "builtins", "Dynamic")
pub type Dynamic

@external(webassembly, "builtins", "global_get")
pub fn global_get() -> Dynamic
@external(webassembly, "builtins", "global_set")
pub fn global_set(value: Dynamic) -> Nil
@external(webassembly, "builtins", "dynamic_cast")
pub fn cast(value: a) -> Dynamic
"#;

#[track_caller]
fn run_global_ok(src: &str) {
    run_ok(&format!("{GLOBAL}{src}"));
}

#[test]
fn global_is_nil_before_a_set() {
    run_global_ok(
        r#"
pub fn main() {
  assert global_get() == cast(Nil)
}
"#,
    );
}

/// A value that one function sets is the value that another one gets.
#[test]
fn global_keeps_the_value_between_calls() {
    run_global_ok(
        r#"
fn count(from: Int) -> Nil {
  assert global_get() == cast(from)
  global_set(cast(from + 1))
}

pub fn main() {
  global_set(cast(0))
  count(0)
  count(1)
  count(2)
  assert global_get() == cast(3)
}
"#,
    );
}
