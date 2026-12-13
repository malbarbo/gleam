//// The failure of a program: a `panic`, a `todo`, a `let assert`, an
//// `assert`, or an overflow. The compiler makes its values where the program
//// fails, see `panic.rs`, and `failure_catch` gives them to the standard
//// library, which opens them with `failure_view` and `asserted_view`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/array.{type Array, array_to_list}
import builtins/dynamic.{
  type Dynamic, dynamic_array, dynamic_int, dynamic_nil, dynamic_string,
}

/// A failure, at the expression that raised it: the path of its file, its
/// module, the function at the top level of the module that has it, and its
/// line. `message` is the one that the program gave.
pub type Failure {
  Failure(
    cause: Cause,
    file: String,
    module: String,
    function: String,
    line: Int,
    message: Result(String, Nil),
  )
}

/// What failed, with the values that explain it. The positions are offsets
/// in bytes in the source, which the error of a JavaScript host has.
pub type Cause {
  Panic
  Todo
  LetAssert(
    value: Dynamic,
    start: Int,
    end: Int,
    pattern_start: Int,
    pattern_end: Int,
  )
  Assert(assertion: Assertion, start: Int, end: Int, expression_start: Int)
  IntOverflow
  StackOverflow
}

/// The expression of an `assert`.
pub type Assertion {
  BinaryOperator(operator: String, left: Asserted, right: Asserted)
  FunctionCall(arguments: Array(Asserted))
  Expression(expression: Asserted)
}

/// An operand of the expression of an `assert`. The right side of a `&&` or
/// of a `||` may have not been evaluated.
pub type Asserted {
  Evaluated(start: Int, end: Int, value: Dynamic, is_literal: Bool)
  Unevaluated(start: Int, end: Int)
}

/// A `Cause` without its values, all that a program that only prints its
/// failures needs.
pub type Kind {
  KindPanic
  KindTodo
  KindLetAssert
  KindAssert
  KindIntOverflow
  KindStackOverflow
}

/// Opens `failure`: calls the function of its cause, and `with` with the
/// result and the other fields. The standard library passes the constructors
/// of its types, which the runtime cannot name.
pub fn failure_view(
  failure: Failure,
  panicked: c,
  todo_: c,
  let_assert: fn(Dynamic) -> c,
  binary_operator: fn(String, Asserted, Asserted) -> c,
  function_call: fn(List(Asserted)) -> c,
  expression: fn(Asserted) -> c,
  int_overflow: c,
  stack_overflow: c,
  with: fn(c, String, String, String, Int, Result(String, Nil)) -> v,
) -> v {
  let Failure(cause:, file:, module:, function:, line:, message:) = failure
  let cause = case cause {
    Panic -> panicked
    Todo -> todo_
    LetAssert(value:, ..) -> let_assert(value)
    Assert(assertion: BinaryOperator(operator:, left:, right:), ..) ->
      binary_operator(operator, left, right)
    Assert(assertion: FunctionCall(arguments:), ..) ->
      function_call(array_to_list(arguments))
    Assert(assertion: Expression(expression: asserted), ..) ->
      expression(asserted)
    IntOverflow -> int_overflow
    StackOverflow -> stack_overflow
  }
  with(cause, file, module, function, line, message)
}

/// Opens `asserted`: `evaluated` takes the value and whether the expression
/// is a literal.
pub fn asserted_view(
  asserted: Asserted,
  evaluated: fn(Dynamic, Bool) -> v,
  unevaluated: v,
) -> v {
  case asserted {
    Evaluated(value:, is_literal:, ..) -> evaluated(value, is_literal)
    Unevaluated(..) -> unevaluated
  }
}

/// The text that a program prints for `failure` when nothing catches it.
pub fn failure_to_string(failure: Failure) -> String {
  failure_text(
    cause_kind(failure.cause),
    failure.file,
    failure.line,
    failure.message,
  )
}

/// The text that a program prints for a failure of kind `kind`.
pub fn failure_text(
  kind: Kind,
  file: String,
  line: Int,
  message: Result(String, Nil),
) -> String {
  kind_name(kind)
  <> " at "
  <> file
  <> ":"
  <> line_to_string(line)
  <> "\n  "
  <> message_or_default(message, kind)
  <> "\n"
}

/// `failure` as the host function `panic` takes it, to make the `Error` of
/// the JavaScript target: the tuple `#(kind, file, module, function, line,
/// message, details)`. The details are
///
/// - of a `let assert`, `#(value, start, end, pattern_start, pattern_end)`;
/// - of an `assert`, `#(start, end, expression_start, kind, ...)`, where the
///   kind `"binary_operator"` is followed by the operator and the left and
///   right expressions, `"function_call"` by a tuple of the arguments and
///   `"expression"` by the expression, each expression a tuple
///   `#(kind, value, start, end)`;
/// - of the others, `Nil`.
pub fn failure_to_dynamic(failure: Failure) -> Dynamic {
  let Failure(cause:, file:, module:, function:, line:, message:) = failure
  let kind = cause_kind(cause)
  dynamic_array([
    dynamic_string(kind_name(kind)),
    dynamic_string(file),
    dynamic_string(module),
    dynamic_string(function),
    dynamic_int(line),
    dynamic_string(message_or_default(message, kind)),
    cause_details(cause),
  ])
}

fn cause_details(cause: Cause) -> Dynamic {
  case cause {
    LetAssert(value:, start:, end:, pattern_start:, pattern_end:) ->
      dynamic_array([
        value,
        dynamic_int(start),
        dynamic_int(end),
        dynamic_int(pattern_start),
        dynamic_int(pattern_end),
      ])
    Assert(assertion:, start:, end:, expression_start:) ->
      dynamic_array([
        dynamic_int(start),
        dynamic_int(end),
        dynamic_int(expression_start),
        ..assertion_details(assertion)
      ])
    Panic | Todo | IntOverflow | StackOverflow -> dynamic_nil()
  }
}

fn assertion_details(assertion: Assertion) -> List(Dynamic) {
  case assertion {
    BinaryOperator(operator:, left:, right:) -> [
      dynamic_string("binary_operator"),
      dynamic_string(operator),
      asserted_details(left),
      asserted_details(right),
    ]
    FunctionCall(arguments:) -> [
      dynamic_string("function_call"),
      dynamic_array(all_details(array_to_list(arguments))),
    ]
    Expression(expression:) -> [
      dynamic_string("expression"),
      asserted_details(expression),
    ]
  }
}

fn all_details(asserted: List(Asserted)) -> List(Dynamic) {
  case asserted {
    [] -> []
    [first, ..rest] -> [asserted_details(first), ..all_details(rest)]
  }
}

fn asserted_details(asserted: Asserted) -> Dynamic {
  let #(kind, value) = case asserted {
    Evaluated(value:, is_literal: True, ..) -> #("literal", value)
    Evaluated(value:, is_literal: False, ..) -> #("expression", value)
    Unevaluated(..) -> #("unevaluated", dynamic_nil())
  }
  dynamic_array([
    dynamic_string(kind),
    value,
    dynamic_int(asserted.start),
    dynamic_int(asserted.end),
  ])
}

fn cause_kind(cause: Cause) -> Kind {
  case cause {
    Panic -> KindPanic
    Todo -> KindTodo
    LetAssert(..) -> KindLetAssert
    Assert(..) -> KindAssert
    IntOverflow -> KindIntOverflow
    StackOverflow -> KindStackOverflow
  }
}

/// The `gleam_error` of the JavaScript target.
fn kind_name(kind: Kind) -> String {
  case kind {
    KindPanic -> "panic"
    KindTodo -> "todo"
    KindLetAssert -> "let_assert"
    KindAssert -> "assert"
    KindIntOverflow -> "int_overflow"
    KindStackOverflow -> "stack_overflow"
  }
}

fn message_or_default(message: Result(String, Nil), kind: Kind) -> String {
  case message {
    Ok(message) -> message
    Error(Nil) -> default_message(kind)
  }
}

/// The message of the JavaScript target for a failure without one.
fn default_message(kind: Kind) -> String {
  case kind {
    KindPanic -> "`panic` expression evaluated."
    KindTodo ->
      "`todo` expression evaluated. This code has not yet been implemented."
    KindLetAssert -> "Pattern match failed, no pattern matched the value."
    KindAssert -> "Assertion failed."
    KindIntOverflow -> "Int overflow."
    KindStackOverflow -> "Stack overflow."
  }
}

/// The text of a line. `int_to_string` would bring its tables to every program
/// that can fail.
fn line_to_string(line: Int) -> String {
  let digit = string_slice("0123456789", line % 10, 1)
  case line < 10 {
    True -> digit
    False -> line_to_string(line / 10) <> digit
  }
}

@external(erlang, "binary", "part")
@external(webassembly, "builtins", "_string_codeunit_slice")
fn string_slice(string: String, index: Int, length: Int) -> String
