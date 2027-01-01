// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use ecow::EcoString;

#[test]
fn unknown_external_type() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "F128")
type MyFloat
"#,
    );
}

#[test]
fn unknown_external_module() {
    assert_wasm_error!(
        r#"
@external(webassembly, "other", "I32")
type Foo
"#,
    );
}

#[test]
fn unknown_builtin_function() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "_unknown_func")
fn unknown(a: Int) -> Int

pub fn main() {
    unknown(1)
}
"#,
    );
}

/// The former builtins that the standard library does not use are not
/// builtins: the parses of numbers, with another grammar than `int.parse` and
/// `float_parse`, `_string_num_bytes`, the same as `string_byte_size`,
/// `_string_get_byte` and `_int_to_utf_codepoint`.
#[test]
fn former_builtins() {
    for (name, signature, call) in [
        ("_parse_int", "a: String) -> Result(Int, Nil)", "\"1\""),
        ("_parse_float", "a: String) -> Result(Float, Nil)", "\"1\""),
        ("_string_num_bytes", "a: String) -> Int", "\"1\""),
        (
            "_string_get_byte",
            "a: String, i: Int) -> Result(Int, Nil)",
            "\"1\", 0",
        ),
        (
            "_int_to_utf_codepoint",
            "a: Int) -> Result(UtfCodepoint, Nil)",
            "1",
        ),
    ] {
        let error = super::compile_wasm_error(&format!(
            r#"
@external(webassembly, "builtins", "{name}")
fn former({signature}

pub fn main() {{
    former({call})
}}
"#
        ));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::UnknownBuiltinFunction { name: ref n, .. } if n == name
            ),
            "{name}: {error:?}"
        );
    }
}

/// The names that the name of an unknown builtin function is compared with to
/// suggest one: the builtins of every kind, as externals name them.
#[test]
fn names_of_the_builtin_functions() {
    let names = crate::webassembly::builtin_function_names();
    for name in [
        "string_join",
        "int_to_i32",
        "inspect",
        "hash",
        "dynamic_cast",
        "array_get",
    ] {
        assert!(names.iter().any(|n| n == name), "{name} in {names:?}");
    }
}

#[test]
fn unknown_glued_builtin_function() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "unknown_func")
fn unknown(a: String) -> String

pub fn main() {
    unknown("a")
}
"#,
    );
}

#[test]
fn wrong_inspect_signature() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "inspect")
fn inspect(a: Int, b: Int) -> String

pub fn main() {
    inspect(1, 2)
}
"#,
    );
}

#[test]
fn wrong_external_function_type() {
    assert_wasm_error!(
        r#"
type I32 {}

@external(webassembly, "builtins", "arena_alloc")
fn alloc(size: Int) -> I32
"#,
    );
}

#[test]
fn wrong_builtin_function_type() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "string_join")
fn join(strings: List(String), separator: Int) -> String
"#,
    );
}

#[test]
fn wrong_builtin_function_external_type() {
    assert_wasm_error!(
        r#"
type I64 {}

@external(webassembly, "builtins", "int_to_i32")
fn to_i32(value: Int) -> I64
"#,
    );
}

#[test]
fn external_type_without_representation() {
    assert_wasm_error!(
        r#"
pub type Foo

pub fn same(x: Foo, y: Foo) -> Bool {
    x == y
}

pub fn main() {
    echo same
}
"#,
    );
}

/// The text of the value is not generated after the error.
#[test]
fn echo_of_external_type_without_representation() {
    assert_wasm_error!(
        r#"
        pub type Foo

        pub fn main() {
            let x: Foo = todo
            echo x
            Nil
        }
        "#
    );
}

/// A value of a type without representation of another module is reported,
/// also when its equality is generated.
#[test]
fn external_type_without_representation_of_other_module() {
    let error = super::compile_wasm_error_with(
        r#"
import other.{type Foo, foo}

pub fn main() {
  foo() == foo()
}
"#,
        vec![(
            super::TEST_PACKAGE,
            "other",
            r#"
pub type Foo

pub fn foo() -> Foo {
  panic
}
"#,
        )],
    );
    insta::assert_debug_snapshot!(error);
}

/// `AnyRef` is only for the runtime.
#[test]
fn external_type_anyref() {
    assert_wasm_error!(
        r#"
pub type AnyRef

pub fn same(x: AnyRef, y: AnyRef) -> Bool {
    x == y
}

pub fn main() {
    echo same
}
"#,
    );
}

/// The generic builtins take one value of any type, and return their type.
#[test]
fn wrong_signatures_of_generic_builtins() {
    for (name, signature) in [
        ("hash", "(a: Int) -> Int"),
        ("hash", "(a: a, b: b) -> Int"),
        ("hash", "(a: a) -> String"),
        ("dynamic_cast", "(a: Int) -> Dynamic"),
        ("dynamic_cast", "(a: a, b: b) -> Dynamic"),
        ("dynamic_cast", "(a: a) -> Int"),
        ("dynamic_unsafe_cast", "(a: a) -> b"),
        ("dynamic_unsafe_cast", "(a: Dynamic) -> Int"),
        ("dynamic_unsafe_cast", "(a: Dynamic, b: b) -> c"),
        ("inspect", "(a: Int) -> String"),
        ("inspect", "(a: a) -> Int"),
    ] {
        let error = super::compile_wasm_error(&format!(
            r#"
@external(webassembly, "builtins", "Dynamic")
pub type Dynamic

@external(webassembly, "builtins", "{name}")
fn f{signature}
"#
        ));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::WrongBuiltinFunctionSignature { name: ref got, .. }
                    if got == name
            ),
            "{name}{signature}: {error:?}"
        );
    }
}

/// `dynamic_unsafe_cast` gives only the types with a variant of `Dynamic`
/// that the decoders read.
#[test]
fn dynamic_unsafe_cast_to_another_type() {
    assert_wasm_error!(
        r#"
@external(webassembly, "builtins", "Dynamic")
pub type Dynamic

@external(webassembly, "builtins", "dynamic_cast")
fn cast(a: a) -> Dynamic

@external(webassembly, "builtins", "dynamic_unsafe_cast")
fn unsafe_cast(data: Dynamic) -> a

pub fn main() {
  let list: List(Int) = unsafe_cast(cast([1]))
  list
}
"#,
    );
}

/// An invalid external type of another module is left out, and fails only
/// where it is used.
#[test]
fn invalid_external_type_of_another_module() {
    let output = super::run_wasm(
        r#"
import other

pub fn main() {
  assert other.one() == 1
}
"#,
        vec![(
            super::TEST_PACKAGE,
            "other",
            r#"
@external(webassembly, "builtins", "F128")
pub type MyFloat

pub fn one() -> Int {
  1
}
"#,
        )],
    );
    assert!(output.status.success(), "{}", output.stderr);
}

#[test]
fn wrong_external_function_arity() {
    assert_wasm_error!(
        r#"
type I32 {}

@external(webassembly, "builtins", "arena_release")
fn release() -> Nil
"#,
    );
}

#[test]
fn int_literal_overflow_i32() {
    assert_wasm_error!(
        r#"
pub fn main() {
    2147483648
}
"#,
    );
}

#[test]
fn int_literal_underflow_i32() {
    assert_wasm_error!(
        r#"
pub fn main() {
    -2147483649
}
"#,
    );
}

#[test]
fn int_literal_overflow_in_guard() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    case 1 {
        x if x < 0x10000000000000000 -> x
        x -> x
    }
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_overflow_in_pattern() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    case 1 {
        9223372036854775808 -> 1
        x -> x
    }
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_overflow_in_constant() {
    assert_wasm_validate_error!(
        r#"
const big = 9223372036854775808

pub fn main() {
    big
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

/// A literal in a segment that is not a literal is an Int.
#[test]
fn int_literal_overflow_in_bit_array_segment() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    let x = 1
    <<{ x + 9223372036854775808 }:64>>
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_overflow_in_bit_array_segment_size() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    let x = 1
    <<x:size(9223372036854775808)>>
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_overflow_in_bit_array_pattern() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    case <<1>> {
        <<n, 9223372036854775808:size(n)>> -> n
        _ -> 0
    }
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_overflow_in_bit_array_pattern_size() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    let n = 1
    case <<1>> {
        <<x:size(n * 9223372036854775808)>> -> x
        _ -> 0
    }
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

/// The runtime writes a segment too long to be a literal.
#[test]
fn int_literal_overflow_in_constant_bit_array_segment() {
    assert_wasm_validate_error!(
        r#"
pub const big = <<9223372036854775808:size(100_000)>>
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

/// A literal of an imported module is reported in that module.
#[test]
fn int_literal_overflow_in_imported_module() {
    let error = super::compile_wasm_error_with(
        r#"
import other

pub fn main() {
  other.size(1)
}
"#,
        vec![(
            super::TEST_PACKAGE,
            "other",
            r#"
pub fn size(x: Int) -> Int {
  case x {
    x if x < 0x100000000 -> 4
    _ -> 8
  }
}
"#,
        )],
    );
    assert_eq!(error.module().map(EcoString::as_str), Some("other"));
    insta::assert_debug_snapshot!(error);
}

#[test]
fn int_literal_overflow_i64() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    9223372036854775808
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn int_literal_underflow_i64() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    -9223372036854775809
}
"#,
        crate::config::WasmInt::I64,
        crate::config::WasmFloat::F64,
    );
}

#[test]
fn float_literal_overflow_f32() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    3.5e38
}
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn float_literal_overflow_f32_in_pattern() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    case 1.0 {
        3.5e38 -> 1.0
        x -> x
    }
}
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn float_literal_overflow_f32_in_guard() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    case 1.0 {
        x if x >. 3.5e38 -> x
        x -> x
    }
}
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn float_literal_overflow_f32_in_constant() {
    assert_wasm_validate_error!(
        r#"
const big = 3.5e38

pub fn main() {
    big
}
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn float_literal_overflow_f32_in_bit_array_segment() {
    assert_wasm_validate_error!(
        r#"
pub fn main() {
    <<3.5e38:float>>
}
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn float_literal_overflow_f32_in_constant_bit_array() {
    assert_wasm_validate_error!(
        r#"
pub const big = <<<<3.5e38:float>>:bits>>
"#,
        crate::config::WasmInt::I32,
        crate::config::WasmFloat::F32,
    );
}

#[test]
fn type_too_large_compared_before_constructed() {
    // The functions of `==` wait for the constructor, which is reached after
    // the error.
    assert_wasm_error!(
        r#"
pub type B(a) {
  B(a)
}

pub fn main() {
  let x = panic
  case x == x {
    True -> x
    False -> B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(B(1)))))))))))))))))))))
  }
  Nil
}
"#,
    );
}

#[test]
fn type_too_large_polymorphic_recursion() {
    assert_wasm_error!(
        r#"
pub type N(a) {
  Flat(a)
  Nest(N(#(a, a)))
}

pub fn build(n: Int, x: a) -> N(a) {
  case n {
    0 -> Flat(x)
    _ -> Nest(helper(n, x))
  }
}

fn helper(n: Int, x: b) -> N(#(b, b)) {
  build(n - 1, #(x, x))
}

pub fn main() {
  build(3, 1)
}
"#,
    );
}

#[test]
fn type_too_large_polymorphic_recursion_by_one_level() {
    assert_wasm_error!(
        r#"
pub type N(a) {
  Flat(a)
  Nest(N(List(a)))
}

pub fn build(n: Int, x: a) -> N(a) {
  case n {
    0 -> Flat(x)
    _ -> Nest(helper(n, x))
  }
}

fn helper(n: Int, x: b) -> N(List(b)) {
  build(n - 1, [x])
}

pub fn main() {
  build(3, 1)
}
"#,
    );
}

#[test]
fn type_too_large_function_field() {
    assert_wasm_error!(
        r#"
pub type F(a) {
  F(a, fn() -> F(#(a, a)))
}

pub fn main() {
  F(1, fn() { panic })
}
"#,
    );
}

#[test]
fn type_too_large_function_field_by_one_level() {
    assert_wasm_error!(
        r#"
pub type F(a) {
  F(a, fn() -> F(List(a)))
}

pub fn main() {
  F(1, fn() { panic })
}
"#,
    );
}

// Module imports are not yet supported but the test infrastructure
// doesn't support multi-module compilation, so we can't test this
// error here yet.

/// Outside the standard library, a program can't declare the builtins.
#[test]
fn external_function_outside_the_stdlib() {
    let error = super::compile_wasm_error_in(
        "thepackage",
        r#"
@external(webassembly, "builtins", "int_bitwise_and")
fn and(a: Int, b: Int) -> Int

pub fn main() { and(1, 2) }
"#,
    );
    assert!(
        matches!(
            error,
            crate::webassembly::Error::ExternalOutsideStdlib { .. }
        ),
        "{error:?}"
    );
}

/// The compiler checks the declarations of the main module only, so a wrong one of
/// another module fails where it is used.
#[test]
fn wrong_external_function_of_another_module_outside_the_stdlib() {
    for declaration in [
        r#"@external(webassembly, "builtins", "nope") pub fn f() -> Int"#,
        r#"@external(webassembly, "builtins", "int_to_string") pub fn f() -> Int"#,
        r#"@external(webassembly, "builtins", "io_print") pub fn f() -> Int"#,
    ] {
        let error = super::compile_wasm_error_with(
            "import wibble\n\npub fn main() { wibble.f() }",
            vec![("thepackage", "wibble", declaration)],
        );
        assert!(
            matches!(
                error,
                crate::webassembly::Error::ExternalOutsideStdlib { ref module, .. }
                    if module == "wibble"
            ),
            "{declaration}: {error:?}"
        );
    }
}

/// A declaration that the program does not use is not an error.
#[test]
fn unused_external_function_of_another_module_outside_the_stdlib() {
    let output = super::run_wasm(
        "import wibble\n\npub fn main() { assert wibble.one() == 1 }",
        vec![(
            "thepackage",
            "wibble",
            r#"@external(webassembly, "builtins", "nope") pub fn f() -> Int
pub fn one() { 1 }"#,
        )],
    );
    assert!(output.status.success(), "{}", output.stderr);
}

#[test]
fn external_type_outside_the_stdlib() {
    let error = super::compile_wasm_error_in(
        "thepackage",
        r#"
@external(webassembly, "builtins", "Dict")
pub type Dict(k, v)

pub fn main() { Nil }
"#,
    );
    assert!(
        matches!(
            error,
            crate::webassembly::Error::ExternalOutsideStdlib { .. }
        ),
        "{error:?}"
    );
}

/// Outside the standard library, an external type of a module other than
/// the builtins is reported as such, not as a use of the builtins.
#[test]
fn external_type_of_other_module_outside_the_stdlib() {
    let error = super::compile_wasm_error_in(
        "thepackage",
        r#"
@external(webassembly, "./signal.mjs", "AbortSignal")
pub type AbortSignal

pub fn main() { Nil }
"#,
    );
    assert!(
        matches!(
            error,
            crate::webassembly::Error::UnknownExternalModule { .. }
        ),
        "{error:?}"
    );
}

/// The linear memory is exported as `memory`, so no public function or
/// constant of the main module can be exported with that name.
#[test]
fn public_definition_named_memory() {
    for src in ["pub fn memory() -> Int { 1 }", "pub const memory = 1"] {
        let error = super::compile_wasm_error(&format!("{src}\n\npub fn main() {{ Nil }}"));
        assert!(
            matches!(
                error,
                crate::webassembly::Error::ReservedExportName { ref name, .. } if name == "memory"
            ),
            "{src}: {error:?}"
        );
    }
}
