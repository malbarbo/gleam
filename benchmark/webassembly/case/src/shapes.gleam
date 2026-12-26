//// Each shape of case has a flat variant, as code is written, and a nested
//// one, as a decision tree would test it. The null variants give the cost of
//// the loop that calls them.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import gleam/option.{type Option, None, Some}

pub type T {
  A
  B
  C
  D
}

pub type U {
  W(Int)
  X(Int, Int)
  Y(String)
  Z
}

fn t(i: Int) -> T {
  case i % 4 {
    0 -> A
    1 -> B
    2 -> C
    _ -> D
  }
}

fn u(i: Int) -> U {
  case i % 4 {
    0 -> W(i)
    1 -> X(i, 1)
    2 -> Y("y")
    _ -> Z
  }
}

// Two subjects of an enum, a table of 4 x 4.
pub fn pair_flat(a: T, b: T) -> Int {
  case a, b {
    A, A -> 1
    A, B -> 2
    A, C -> 3
    A, D -> 4
    B, A -> 5
    B, B -> 6
    B, C -> 7
    B, D -> 8
    C, A -> 9
    C, B -> 10
    C, C -> 11
    C, D -> 12
    D, A -> 13
    D, B -> 14
    D, C -> 15
    D, D -> 16
  }
}

pub fn pair_nested(a: T, b: T) -> Int {
  case a {
    A ->
      case b {
        A -> 1
        B -> 2
        C -> 3
        D -> 4
      }
    B ->
      case b {
        A -> 5
        B -> 6
        C -> 7
        D -> 8
      }
    C ->
      case b {
        A -> 9
        B -> 10
        C -> 11
        D -> 12
      }
    D ->
      case b {
        A -> 13
        B -> 14
        C -> 15
        D -> 16
      }
  }
}

// Two subjects of a union with fields.
pub fn union_flat(a: U, b: U) -> Int {
  case a, b {
    W(x), W(y) -> x + y
    W(x), X(y, _) -> x - y
    W(x), _ -> x
    X(x, y), W(z) -> x + y + z
    X(x, _), X(y, _) -> x * y
    X(x, _), _ -> x
    Y(_), Y(_) -> 3
    Y(_), _ -> 4
    Z, Z -> 5
    Z, _ -> 6
  }
}

pub fn union_nested(a: U, b: U) -> Int {
  case a {
    W(x) ->
      case b {
        W(y) -> x + y
        X(y, _) -> x - y
        _ -> x
      }
    X(x, y) ->
      case b {
        W(z) -> x + y + z
        X(z, _) -> x * z
        _ -> x
      }
    Y(_) ->
      case b {
        Y(_) -> 3
        _ -> 4
      }
    Z ->
      case b {
        Z -> 5
        _ -> 6
      }
  }
}

// Nested constructors.
pub fn deep_flat(r: Result(Option(Int), Int)) -> Int {
  case r {
    Ok(Some(0)) -> 1
    Ok(Some(1)) -> 2
    Ok(Some(n)) -> n
    Ok(None) -> 3
    Error(0) -> 4
    Error(e) -> e
  }
}

pub fn deep_nested(r: Result(Option(Int), Int)) -> Int {
  case r {
    Ok(o) ->
      case o {
        Some(n) ->
          case n {
            0 -> 1
            1 -> 2
            _ -> n
          }
        None -> 3
      }
    Error(e) ->
      case e {
        0 -> 4
        _ -> e
      }
  }
}

// List shapes.
pub fn list_flat(l: List(Int)) -> Int {
  case l {
    [] -> 0
    [x] -> x
    [x, y] -> x + y
    [x, y, z] -> x + y + z
    [x, y, z, ..] -> x * y * z
  }
}

pub fn list_nested(l: List(Int)) -> Int {
  case l {
    [] -> 0
    [x, ..r1] ->
      case r1 {
        [] -> x
        [y, ..r2] ->
          case r2 {
            [] -> x + y
            [z, ..r3] ->
              case r3 {
                [] -> x + y + z
                _ -> x * y * z
              }
          }
      }
  }
}

// Bit arrays, a tag byte then a payload.
pub fn bits_flat(b: BitArray) -> Int {
  case b {
    <<0, x>> -> x
    <<1, x:16>> -> x
    <<2, x:32>> -> x
    <<3, x, y>> -> x + y
    <<4, _:bits>> -> 4
    _ -> 0
  }
}

pub fn bits_nested(b: BitArray) -> Int {
  case b {
    <<tag, _:bits>> ->
      case tag {
        0 ->
          case b {
            <<_, x>> -> x
            _ -> 0
          }
        1 ->
          case b {
            <<_, x:16>> -> x
            _ -> 0
          }
        2 ->
          case b {
            <<_, x:32>> -> x
            _ -> 0
          }
        3 ->
          case b {
            <<_, x, y>> -> x + y
            _ -> 0
          }
        4 -> 4
        _ -> 0
      }
    _ -> 0
  }
}

// String prefixes that share a start, as in a lexer.
pub fn prefix_flat(s: String) -> Int {
  case s {
    "let " <> _ -> 1
    "letrec " <> _ -> 2
    "if " <> _ -> 3
    "import " <> _ -> 4
    "in " <> _ -> 5
    _ -> 0
  }
}

pub fn prefix_nested(s: String) -> Int {
  case s {
    "l" <> _ ->
      case s {
        "let " <> _ -> 1
        "letrec " <> _ -> 2
        _ -> 0
      }
    "i" <> _ ->
      case s {
        "if " <> _ -> 3
        "import " <> _ -> 4
        "in " <> _ -> 5
        _ -> 0
      }
    _ -> 0
  }
}

pub fn null2_flat(_a, _b) -> Int {
  0
}

pub fn null1_flat(_a) -> Int {
  0
}

pub fn inputs_t(i: Int) -> #(T, T) {
  #(t(i), t(i / 4))
}

pub fn inputs_u(i: Int) -> #(U, U) {
  #(u(i), u(i / 4))
}

pub fn input_deep(i: Int) -> Result(Option(Int), Int) {
  case i % 6 {
    0 -> Ok(Some(0))
    1 -> Ok(Some(1))
    2 -> Ok(Some(i))
    3 -> Ok(None)
    4 -> Error(0)
    _ -> Error(i)
  }
}

pub fn input_list(i: Int) -> List(Int) {
  case i % 5 {
    0 -> []
    1 -> [1]
    2 -> [1, 2]
    3 -> [1, 2, 3]
    _ -> [1, 2, 3, 4]
  }
}

pub fn input_bits(i: Int) -> BitArray {
  case i % 6 {
    0 -> <<0, 7>>
    1 -> <<1, 7:16>>
    2 -> <<2, 7:32>>
    3 -> <<3, 7, 8>>
    4 -> <<4, 1, 2, 3>>
    _ -> <<9>>
  }
}

pub fn input_prefix(i: Int) -> String {
  case i % 6 {
    0 -> "let x"
    1 -> "letrec f"
    2 -> "if c"
    3 -> "import m"
    4 -> "in y"
    _ -> "other"
  }
}
