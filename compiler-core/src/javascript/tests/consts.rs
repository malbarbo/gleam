// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2024 The Gleam contributors

use crate::assert_js;

#[test]
fn custom_type_constructor_imported_and_aliased() {
    assert_js!(
        ("package", "other_module", "pub type T { A }"),
        r#"import other_module.{A as B}

pub const local = B
"#,
    );
}

#[test]
fn imported_aliased_ok() {
    assert_js!(
        r#"import gleam.{Ok as Y}

pub type X {
  Ok
}

pub const y = Y
"#,
    );
}

#[test]
fn imported_ok() {
    assert_js!(
        r#"import gleam

pub type X {
  Ok
}

pub const y = gleam.Ok
"#,
    );
}

#[test]
fn constant_constructor_gets_pure_annotation() {
    assert_js!(
        r#"
pub type X {
  X(Int, List(String))
}

pub const x = X(1, ["1"])
pub const y = X(1, [])
        "#
    );
}

#[test]
fn constant_list_with_constructors_gets_pure_annotation() {
    assert_js!(
        r#"
pub type X {
  X(Int, List(String))
}

pub const x = [X(1, ["1"])]
pub const y = [X(1, ["1"])]
        "#
    );
}

#[test]
fn constant_tuple_with_constructors_gets_pure_annotation() {
    assert_js!(
        r#"
pub type X {
  X(Int, List(String))
}

pub const x = #(X(1, ["1"]))
pub const y = #(X(1, ["1"]))
        "#
    );
}

#[test]
fn literal_int_does_not_get_constant_annotation() {
    assert_js!("pub const a = 1");
}

#[test]
fn literal_float_does_not_get_constant_annotation() {
    assert_js!("pub const a = 1.1");
}

#[test]
fn literal_string_does_not_get_constant_annotation() {
    assert_js!("pub const a = \"1\"");
}

#[test]
fn literal_bool_does_not_get_constant_annotation() {
    assert_js!(
        "
        pub const a = True
        pub const b = False
    "
    );
}

#[test]
fn literal_list_does_not_get_constant_annotation() {
    assert_js!("pub const a = [1, 2, 3]");
}

#[test]
fn literal_tuple_does_not_get_constant_annotation() {
    assert_js!("pub const a = #(1, 2, 3)");
}

#[test]
fn literal_nil_does_not_get_constant_annotation() {
    assert_js!("pub const a = Nil");
}

// https://github.com/lpil/decode/pull/6
#[test]
fn constructor_function_in_constant() {
    assert_js!("pub const a = Ok");
}

#[test]
fn constants_get_their_own_jsdoc_comment() {
    assert_js!(
        "
/// 11 is clearly the best number!
pub const jaks_favourite_number = 11
"
    );
}

#[test]
fn list_prepend() {
    assert_js!(
        "
const wibble = [2, 3, 4]
pub const wobble = [0, 1, ..wibble]
"
    );
}

#[test]
fn list_prepend_from_other_module() {
    assert_js!(
        ("mod", "pub const wibble = [2, 3, 4]"),
        "
import mod

pub const wobble = [0, 1, ..mod.wibble]
"
    );
}

#[test]
fn list_prepend_literal() {
    assert_js!(
        "
pub const wibble = [0, 1, ..[2, 3, 4]]
"
    );
}

#[test]
fn constant_with_inferred_variant_in_guard() {
    assert_js!(
        r#"
pub type Wibble {
  Wibble(n: Int, name: String)
  Wobble(n: Int)
}

const wibble = Wibble(1, "x")

const wobble = wibble

pub fn main() {
  case wobble {
    Wibble(..) if wobble.name == "x" -> wobble.name
    _ -> "wobble"
  }
}
"#
    );
}

/// The guard names the constant, as its value may use constructors that its
/// module does not export.
#[test]
fn imported_constant_with_private_value_in_guard() {
    assert_js!(
        (
            "other",
            r#"
pub opaque type Secret {
  Secret(Int)
}

pub type Wibble {
  Wibble(n: Secret, name: String)
  Wobble(n: Secret)
}

pub const wibble = Wibble(Secret(1), "x")
"#
        ),
        r#"
import other.{wibble}

pub fn main() {
  case wibble {
    other.Wibble(..) if wibble.name == "x" -> wibble.name
    _ -> "wobble"
  }
}
"#
    );
}
