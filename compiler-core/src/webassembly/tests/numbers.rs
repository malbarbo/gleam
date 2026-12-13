// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::{TEST_PACKAGE, run_ok, run_wasm};
use std::fmt::Write;

#[test]
fn int_const() {
    run_ok(
        r#"
const myint = 10

pub fn main() {
    let assert 10 = myint
}
"#,
    );
}

#[test]
fn int_sum() {
    run_ok(
        r#"
pub fn main() {
    let assert 10 = 3 + 6 + 1
}
"#,
    );
}

#[test]
fn int_sub() {
    run_ok(
        r#"
pub fn main() {
    let assert 8 = 4 - 6 - -10
}
"#,
    );
}

#[test]
fn int_mul() {
    run_ok(
        r#"
pub fn main() {
    let assert 120 = 3 * 4 * 10
}
"#,
    );
}

#[test]
fn int_rem() {
    run_ok(
        r#"
pub fn main() {
    let assert 1 = 10 % 3
    let assert 1 = 10 % -3
    let assert -1 = -10 % 3
    let assert -1 = -10 % -3
}
"#,
    );
}

#[test]
fn int_div() {
    run_ok(
        r#"
pub fn main() {
    let assert 0 = 10 / 0
    let assert 5 = 10 / 2
    let assert 2 = 10 / 4
    let assert -2 = 10 / -4
    let assert -2 = -10 / 4
    let assert 2 = -10 / -4
}
"#,
    );
}

/// The smallest Int divided by a literal -1 wraps, as when the divisor is
/// a variable, instead of trapping like the wasm instruction.
#[test]
fn int_div_by_minus_one() {
    let src = |min: &str| {
        format!(
            r#"
fn id(x: a) -> a {{
  x
}}

pub fn main() {{
  let min = id({min})
  let minus_one = id(-1)
  assert min / -1 == min
  assert min / -1 == min / minus_one
  assert min % -1 == 0
  assert id(7) / -1 == -7
}}
"#
        )
    };
    run_ok(&src("-2147483648"));
    super::run_ok_i64(&src("-9223372036854775808"));
}

/// A division by a literal that is not 0, nor -1 for `/`, is the wasm
/// instruction, without the checks of the division by a variable.
#[test]
fn division_by_safe_literals_has_no_checks() {
    let wasm = super::compile_wasm(
        r#"
pub fn div(a: Int) -> Int {
  a / 3
}

pub fn rem(a: Int) -> Int {
  a % -1
}

pub fn fdiv(a: Float) -> Float {
  a /. 2.0
}

pub fn checked(a: Int, b: Int) -> Int {
  a / b
}
"#,
        vec![],
    );
    let mut ifs: std::collections::HashMap<String, usize> = std::collections::HashMap::new();
    super::for_each_operator(&wasm, |function, op| {
        if matches!(op, wasmparser::Operator::If { .. }) {
            *ifs.entry(function.to_string()).or_default() += 1;
        }
    });
    assert_eq!(ifs.get("div"), None);
    assert_eq!(ifs.get("rem"), None);
    assert_eq!(ifs.get("fdiv"), None);
    assert!(ifs.contains_key("checked"), "{ifs:?}");
}

/// As `division_by_safe_literals_has_no_checks`, in a guard. A constant of the
/// module is not a literal.
#[test]
fn division_by_safe_literals_in_guard_has_no_checks() {
    let wasm = super::compile_wasm(
        r#"
const two = 2

pub fn div(a: Int) -> Int {
  case a {
    _ if a / 3 == 1 -> 1
    _ -> 0
  }
}

pub fn rem(a: Int) -> Int {
  case a {
    _ if a % 2 == 0 -> 1
    _ -> 0
  }
}

pub fn fdiv(a: Float) -> Int {
  case a {
    _ if a /. 2.5 == 1.0 -> 1
    _ -> 0
  }
}

pub fn checked(a: Int) -> Int {
  case a {
    _ if a % two == 0 -> 1
    _ -> 0
  }
}
"#,
        vec![],
    );
    let mut ifs: Vec<String> = vec![];
    super::for_each_operator(&wasm, |function, op| {
        if matches!(op, wasmparser::Operator::If { .. }) {
            ifs.push(function.to_string());
        }
    });
    assert!(ifs.iter().any(|name| name.contains("checked")), "{ifs:?}");
    for name in ["div", "rem", "fdiv"] {
        assert!(
            !ifs.iter().any(|function| function.contains(name)),
            "{name} checks its divisor: {ifs:?}"
        );
    }
}

/// A division in a guard gives the result of the one in an expression.
#[test]
fn division_in_guard_and_in_expression() {
    let mut src = String::from(
        "const two = 2\nconst zero = 0\nconst minus_one = -1\nconst fzero = 0.0\n\
         fn id(x: a) -> a { x }\n",
    );
    let mut main = String::new();
    let mut check = |type_: &str, value: &str, operator: &str, divisor: &str| {
        let n = src.len();
        let _ = write!(
            src,
            "fn check{n}(a: {type_}) {{
  let result = a {operator} {divisor}
  case a {{
    _ if a {operator} {divisor} == result -> Nil
    _ -> panic as \"{value} {operator} {divisor}\"
  }}
}}
"
        );
        let _ = writeln!(main, "  check{n}(id({value}))");
    };
    for divisor in ["2", "-2", "0", "-1", "two", "zero", "minus_one"] {
        for operator in ["/", "%"] {
            for value in ["7", "-7", "0", "-2147483648"] {
                check("Int", value, operator, divisor);
            }
        }
    }
    for divisor in ["2.5", "0.0", "-0.0", "fzero"] {
        for value in ["7.5", "-7.5", "0.0"] {
            check("Float", value, "/.", divisor);
        }
    }
    let src = format!("{src}pub fn main() {{\n{main}}}\n");
    run_ok(&src);
    super::run_ok_i64(&src.replace("-2147483648", "-9223372036854775808"));
}

#[test]
fn int_negation() {
    run_ok(
        r#"
pub fn main() {
    let assert -10 = -{ 10 }
    let assert 10 = -{ -10 }
}
"#,
    );
}

#[test]
fn int_comparison() {
    run_ok(
        r#"
pub fn main() {
    let assert True = 5 == 4 + 1
    let assert False = 5 == 3 + 1
    let assert True = 5 != 3 + 1
    let assert False = 5 != 4 + 1
    let assert True = 5 < 5 + 1
    let assert False = 5 < 4 + 1
    let assert True = 5 <= 4 + 1
    let assert False = 6 <= 4 + 1
    let assert True = 6 > 4 + 1
    let assert False = 5 > 4 + 1
    let assert True = 5 >= 4 + 1
    let assert False = 5 >= 5 + 1
}
"#,
    );
}

#[test]
fn float_const() {
    run_ok(
        r#"
const myfloat = 2.0

pub fn main() {
    let assert 2.0 = myfloat
}
"#,
    );
}

#[test]
fn float_sum() {
    run_ok(
        r#"
pub fn main() {
    let assert 10.0 = 3.0 +. 6.0 +. 1.0
}
"#,
    );
}

#[test]
fn float_sub() {
    run_ok(
        r#"
pub fn main() {
    let assert 8.0 = 4.0 -. 6.0 -. -10.0
}
"#,
    );
}

#[test]
fn float_mul() {
    run_ok(
        r#"
pub fn main() {
    let assert 120.0 = 3.0 *. 4.0 *. 10.0
}
"#,
    );
}

#[test]
fn float_div() {
    run_ok(
        r#"
pub fn main() {
    let assert 0.0 = 10.0 /. 0.0
    let assert 5.0 = 10.0 /. 2.0
    let assert 2.5 = 10.0 /. 4.0
    let assert -2.5 = 10.0 /. -4.0
    let assert -2.5 = -10.0 /. 4.0
    let assert 2.5 = -10.0 /. -4.0
}
"#,
    );
}

#[test]
fn float_comparison() {
    run_ok(
        r#"
pub fn main() {
    let assert True = 5.0 == 4.0 +. 1.0
    let assert False = 5.0 == 3.0 +. 1.0
    let assert True = 5.0 != 3.0 +. 1.0
    let assert False = 5.0 != 4.0 +. 1.0
    let assert True = 5.0 <. 5.0 +. 1.0
    let assert False = 5.0 <. 4.0 +. 1.0
    let assert True = 5.0 <=. 4.0 +. 1.0
    let assert False = 6.0 <=. 4.0 +. 1.0
    let assert True = 6.0 >. 4.0 +. 1.0
    let assert False = 5.0 >. 4.0 +. 1.0
    let assert True = 5.0 >=. 4.0 +. 1.0
    let assert False = 5.0 >=. 5.0 +. 1.0
}
"#,
    );
}

#[test]
fn even_odd() {
    run_ok(
        r#"
pub fn par(a: Int) -> Bool {
  case a {
    _ if a < 0 -> impar(a + 1)
    _ if a == 0 -> True
    _ -> impar(a - 1)
  }
}

pub fn impar(a: Int) -> Bool {
  case a {
    _ if a < 0 -> par(a + 1)
    _ if a == 0 -> False
    _ -> par(a - 1)
  }
}

pub fn main() {
  assert par(-3) == False
  assert par(-2) == True
  assert par(-1) == False
  assert par(0) == True
  assert par(1) == False
  assert par(2) == True
  assert par(3) == False
  assert impar(-3) == True
  assert impar(-2) == False
  assert impar(-1) == True
  assert impar(0) == False
  assert impar(1) == True
  assert impar(2) == False
  assert impar(3) == True
}
"#,
    );
}

#[test]
fn max_two() {
    run_ok(
        r#"
fn maximo(a, b) {
  case a > b {
    True -> a
    False -> b
  }
}

pub fn main() {
  assert maximo(1, 2) == 2
  assert maximo(3, 1) == 3
  assert maximo(5, 5) == 5
}
"#,
    );
}

#[test]
fn max_three() {
    run_ok(
        r#"
pub fn maximo3(a: Int, b: Int, c: Int) -> Int {
  case a >= b {
    True ->
      case a >= c {
        True -> a
        False -> c
      }
    False ->
      case b >= c {
        True -> b
        False -> c
      }
  }
}

pub fn main() {
  assert maximo3(8, 5, 2) == 8
  assert maximo3(4, 6, 1) == 6
  assert maximo3(6, 6, 7) == 7
}
"#,
    );
}

#[test]
fn three_digits() {
    run_ok(
        r#"
pub fn tres_digitos(n: Int) -> Bool {
  100 <= n && n <= 999
}

pub fn main() {
  assert tres_digitos(99) == False
  assert tres_digitos(100) == True
  assert tres_digitos(999) == True
  assert tres_digitos(1000) == False
}
"#,
    );
}

#[test]
fn prime() {
    run_ok(
        r#"
pub fn primo(n: Int) -> Bool {
  num_divisors(n, n) == 2
}

fn num_divisors(n: Int, a: Int) -> Int {
  case a {
    _ if a <= 0 -> 0
    _ if n % a == 0 -> 1 + num_divisors(n, a - 1)
    _ -> num_divisors(n, a - 1)
  }
}

pub fn main() {
  assert primo(1) == False
  assert primo(2) == True
  assert primo(3) == True
  assert primo(4) == False
  assert primo(5) == True
  assert primo(6) == False
  assert primo(7) == True
  assert primo(8) == False
}
"#,
    );
}

#[test]
fn perfect_number() {
    run_ok(
        r#"
pub fn perfeito(n: Int) -> Bool {
  n > 0 && n == soma_divisores(n, n - 1)
}

pub fn soma_divisores(n: Int, d: Int) -> Int {
  case d <= 0 {
    True -> 0
    False ->
      case n % d == 0 {
        True -> d + soma_divisores(n, d - 1)
        False -> soma_divisores(n, d - 1)
      }
  }
}

pub fn main() {
  assert perfeito(1) == False
  assert perfeito(6) == True
  assert perfeito(28) == True
  assert perfeito(29) == False
}
"#,
    );
}

#[test]
fn exponentiation() {
    run_ok(
        r#"
pub fn exponencial(a: Float, n: Int) -> Result(Float, Nil) {
  case a == 0.0 && n == 0 || n < 0 {
    True -> Error(Nil)
    False -> Ok(exponencial_(a, n))
  }
}

pub fn exponencial_(a: Float, n: Int) -> Float {
  case n {
    0 -> 1.0
    _ -> a *. exponencial_(a, n - 1)
  }
}

pub fn main() {
  assert exponencial(0.0, -2) == Error(Nil)
  assert exponencial(0.0, 0) == Error(Nil)
  assert exponencial(0.0, 2) == Ok(0.0)
  assert exponencial(3.0, -2) == Error(Nil)
  assert exponencial(3.0, 0) == Ok(1.0)
  assert exponencial(3.0, 2) == Ok(9.0)
}
"#,
    );
}

#[test]
fn list_sum() {
    run_ok(
        r#"
pub fn soma(lst: List(Int)) -> Int {
  case lst {
    [] -> 0
    [primeiro, ..resto] -> primeiro + soma(resto)
  }
}

pub fn soma2(lst: List(Int)) -> Int {
  soma_loop(lst, 0)
}

pub fn soma_loop(lst: List(Int), acc: Int) -> Int {
  case lst {
    [] -> acc
    [primeiro, ..resto] -> soma_loop(resto, acc + primeiro)
  }
}

pub fn main() {
  assert soma([]) == 0
  assert soma([4]) == 4
  assert soma([7, 1]) == 8
  assert soma2([]) == 0
  assert soma2([4]) == 4
  assert soma2([7, 1]) == 8
}
"#,
    );
}

#[test]
fn max_list() {
    run_ok(
        r#"
pub fn maximo(lst: List(Int)) -> Result(Int, Nil) {
  case lst {
    [] -> Error(Nil)
    [primeiro, ..resto] ->
      case maximo(resto) {
        Error(Nil) -> Ok(primeiro)
        Ok(maximo_resto) -> Ok(max(primeiro, maximo_resto))
      }
  }
}

fn max(a, b) {
  case a > b {
    True -> a
    False -> b
  }
}

pub fn main() {
  assert maximo([]) == Error(Nil)
  assert maximo([2]) == Ok(2)
  assert maximo([2, 1]) == Ok(2)
  assert maximo([2, 1, 5]) == Ok(5)
}
"#,
    );
}

#[test]
fn palindrome() {
    run_ok(
        r#"
pub fn palindromo(lst: List(Int)) -> Bool {
  lst == reverse(lst, [])
}

pub fn reverse(lst: List(a), r: List(a)) -> List(a) {
  case lst {
    [] -> r
    [first, ..rest] -> reverse(rest, [first, ..r])
  }
}

pub fn main() {
  assert palindromo([]) == True
  assert palindromo([2]) == True
  assert palindromo([1, 2]) == False
  assert palindromo([3, 3]) == True
  assert palindromo([3, 7, 3]) == True
  assert palindromo([3, 7, 3, 3]) == False
}
"#,
    );
}

#[test]
fn prefix() {
    run_ok(
        r#"
pub fn prefixo(lsta: List(a), lstb: List(a)) -> Bool {
  case lsta, lstb {
    [], _ -> True
    _, [] -> False
    [a, ..restoa], [b, ..restob] -> a == b && prefixo(restoa, restob)
  }
}

pub fn main() {
  assert prefixo([], []) == True
  assert prefixo([], [3, 4]) == True
  assert prefixo([3, 4], []) == False
  assert prefixo([3, 4], [3, 4]) == True
  assert prefixo([3, 4], [3, 4, 6, 8]) == True
  assert prefixo([3, 4], [3, 5]) == False
  assert prefixo([3, 4, 5], [3, 4]) == False
}
"#,
    );
}

#[test]
fn external_type_i64() {
    run_ok(
        r#"
type I64 {}

@external(webassembly, "builtins", "int_to_i64")
fn to_i64(value: Int) -> I64

@external(webassembly, "builtins", "i64_to_int")
fn from_i64(value: I64) -> Int

pub fn main() {
  assert from_i64(to_i64(42)) == 42
  assert from_i64(to_i64(-1)) == -1
  0
}
"#,
    );
}

/// An external type of another module is bound to the wasm type of its name.
#[test]
fn external_type_i64_of_other_module() {
    let result = run_wasm(
        r#"
import other.{type I64, from_i64, to_i64}

fn id(value: I64) -> I64 {
  value
}

pub fn main() {
  let value = id(to_i64(42))
  assert from_i64(value) == 42
  assert value == to_i64(42)
  0
}
"#,
        vec![(
            TEST_PACKAGE,
            "other",
            r#"
pub type I64

@external(webassembly, "builtins", "int_to_i64")
pub fn to_i64(value: Int) -> I64

@external(webassembly, "builtins", "i64_to_int")
pub fn from_i64(value: I64) -> Int
"#,
        )],
    );
    assert!(
        result.status.success(),
        "WASM execution failed:\n{}",
        result.stderr
    );
}

#[test]
fn external_type_f32() {
    run_ok(
        r#"
type F32 {}

@external(webassembly, "builtins", "float_to_f32")
fn to_f32(value: Float) -> F32

@external(webassembly, "builtins", "f32_to_float")
fn from_f32(value: F32) -> Float

pub fn main() {
  let x = from_f32(to_f32(3.14))
  // F32 loses precision, so check approximately
  assert x >. 3.13
  assert x <. 3.15
  0
}
"#,
    );
}

#[test]
fn external_type_f64() {
    run_ok(
        r#"
type F64 {}

@external(webassembly, "builtins", "float_to_f64")
fn to_f64(value: Float) -> F64

@external(webassembly, "builtins", "f64_to_float")
fn from_f64(value: F64) -> Float

pub fn main() {
  assert from_f64(to_f64(3.14)) == 3.14
  0
}
"#,
    );
}

#[test]
fn division_of_module_constants() {
    run_ok(
        r#"
const forty = 40

const four = 4.0

fn id(x: a) -> a { x }

pub fn main() {
  let assert 4 = id(forty / 10)
  let assert 0 = id(forty % 10)
  let assert 10 = id(400 / forty)
  let assert 2.0 = id(8.0 /. four)
}
"#,
    );
}
