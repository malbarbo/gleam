// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/float
import gleam/int
import gleam/order
import props/gen
import qcheck

pub fn to_string_parse_test() {
  use x <- qcheck.given(gen.float())
  assert float.parse(float.to_string(x)) == Ok(x)
}

/// Without -0.0, which only Erlang tells from 0.0 with `==`.
fn float() -> qcheck.Generator(Float) {
  qcheck.map(gen.float(), fn(x) { x +. 0.0 })
}

pub fn identities_test() {
  use x <- qcheck.given(float())
  assert x +. 0.0 == x
  assert x *. 1.0 == x
  assert x /. 1.0 == x
  assert x -. x == 0.0
  assert float.negate(float.negate(x)) == x
  assert float.absolute_value(x) >=. 0.0
  // absolute_value(-0.0) is -0.0, which only Erlang tells from 0.0.
  assert float.absolute_value(float.negate(x)) +. 0.0
    == float.absolute_value(x) +. 0.0
  assert x /. 0.0 == 0.0
}

pub fn compare_test() {
  use #(a, b) <- qcheck.given(qcheck.tuple2(float(), float()))
  assert { a <. b } == !{ a >=. b }
  assert { a == b } == { float.compare(a, b) == order.Eq }
  assert { a <. b } == { float.compare(a, b) == order.Lt }
  assert float.min(a, b) <=. float.max(a, b)
  assert float.clamp(a, float.min(a, b), float.max(a, b)) == a
  // Sums and products that overflow are an error on Erlang.
  case
    float.absolute_value(a) <. 1.0e150 && float.absolute_value(b) <. 1.0e150
  {
    True -> {
      assert a +. b == b +. a
      assert a *. b == b *. a
    }
    False -> Nil
  }
}

/// floor, ceiling, truncate and round of values that fit in an Int.
pub fn rounding_test() {
  use x <- qcheck.given(gen.float())
  case float.absolute_value(x) <. 4_503_599_627_370_496.0 {
    False -> Nil
    True -> {
      let floor = float.floor(x)
      let ceiling = float.ceiling(x)
      assert floor <=. x && x <=. ceiling
      assert ceiling -. floor == 0.0 || ceiling -. floor == 1.0
      let truncated = case x <. 0.0 {
        True -> ceiling
        False -> floor
      }
      // On Erlang, -0.0 is not 0.0.
      assert int.to_float(float.truncate(x)) == truncated +. 0.0
      let round = int.to_float(float.round(x))
      assert float.absolute_value(round -. x) <=. 0.5
      // A half is rounded away from zero.
      assert x -. floor != 0.5 || round == floor +. 1.0 || x <. 0.0
      assert ceiling -. x != 0.5 || round == ceiling -. 1.0 || x >=. 0.0
    }
  }
}

/// The square root is the inverse of the square, within one ulp.
pub fn square_root_test() {
  use x <- qcheck.given(qcheck.bounded_float(0.0, 1.0e150))
  let assert Ok(root) = float.square_root(x *. x)
  assert float.loosely_equals(root, x, x *. 1.0e-15)
  assert float.square_root(-1.0 -. x) == Error(Nil)
}

pub fn power_test() {
  use #(x, n) <- qcheck.given(qcheck.tuple2(
    qcheck.bounded_float(-100.0, 100.0),
    qcheck.bounded_int(0, 8),
  ))
  let assert Ok(p) = float.power(x, int.to_float(n))
  assert float.loosely_equals(
    p,
    repeat_multiply(x, n),
    float.absolute_value(p) *. 1.0e-14,
  )
}

fn repeat_multiply(x: Float, n: Int) -> Float {
  case n {
    0 -> 1.0
    _ -> x *. repeat_multiply(x, n - 1)
  }
}

/// Floats cross bit arrays of 64 bits unchanged, and the ones of 32 bits are
/// stable after the first rounding.
pub fn bit_array_test() {
  use x <- qcheck.given(gen.float())
  let assert <<y:float>> = <<x:float>>
  assert y == x
  let assert <<y:float-little>> = <<x:float-little>>
  assert y == x
  let assert <<_:3, y:float-64, _:5>> = <<0:3, x:float, 0:5>>
  assert y == x
  case float.absolute_value(x) <. 3.0e38 {
    False -> Nil
    True -> {
      let assert <<y:float-32>> = <<x:float-32>>
      let assert <<z:float-32>> = <<y:float-32>>
      assert y == z
      assert float.absolute_value(y -. x) <=. float.absolute_value(x) *. 1.0e-7
        || float.absolute_value(x) <. 1.0e-37
    }
  }
}
