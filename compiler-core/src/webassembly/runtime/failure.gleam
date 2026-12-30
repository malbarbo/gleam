//// The failure of a program: a `panic`, a `todo`, a `let assert`, an
//// `assert`, or an overflow. The compiler makes its values where the program
//// fails, see `panic.rs`, and `failure_catch` gives them to the standard
//// library, which opens them with `failure_view` and `asserted_view`.

// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

import builtins/array.{type Array, array_to_list}
import builtins/base.{type Integer, int_to_integer}
import builtins/dynamic.{
  type Dynamic, dynamic_array, dynamic_int, dynamic_nil, dynamic_string, map,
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

/// What a program prints of a `Cause`: its name, the `gleam_error` of the
/// JavaScript target, and the message of that target for a failure without
/// one. A function for each cause gives it, so that a program has only the
/// texts of the failures that it can have.
pub type Kind {
  Kind(name: String, default_message: String)
}

pub fn kind_panic() -> Kind {
  Kind("panic", "`panic` expression evaluated.")
}

pub fn kind_todo() -> Kind {
  Kind(
    "todo",
    "`todo` expression evaluated. This code has not yet been implemented.",
  )
}

pub fn kind_let_assert() -> Kind {
  Kind("let_assert", "Pattern match failed, no pattern matched the value.")
}

pub fn kind_assert() -> Kind {
  Kind("assert", "Assertion failed.")
}

pub fn kind_int_overflow() -> Kind {
  Kind("int_overflow", "Int overflow.")
}

pub fn kind_stack_overflow() -> Kind {
  Kind("stack_overflow", "Stack overflow.")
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
  with: fn(c, String, String, String, Integer, Result(String, Nil)) -> v,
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
  with(cause, file, module, function, int_to_integer(line), message)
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
  kind.name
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
    dynamic_string(kind.name),
    dynamic_string(file),
    dynamic_string(module),
    dynamic_string(function),
    dynamic_machine_int(line),
    dynamic_string(message_or_default(message, kind)),
    cause_details(cause),
  ])
}

fn dynamic_machine_int(value: Int) -> Dynamic {
  dynamic_int(int_to_integer(value))
}

fn cause_details(cause: Cause) -> Dynamic {
  case cause {
    LetAssert(value:, start:, end:, pattern_start:, pattern_end:) ->
      dynamic_array([
        value,
        dynamic_machine_int(start),
        dynamic_machine_int(end),
        dynamic_machine_int(pattern_start),
        dynamic_machine_int(pattern_end),
      ])
    Assert(assertion:, start:, end:, expression_start:) ->
      dynamic_array([
        dynamic_machine_int(start),
        dynamic_machine_int(end),
        dynamic_machine_int(expression_start),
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
      dynamic_array(map(array_to_list(arguments), asserted_details, [])),
    ]
    Expression(expression:) -> [
      dynamic_string("expression"),
      asserted_details(expression),
    ]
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
    dynamic_machine_int(asserted.start),
    dynamic_machine_int(asserted.end),
  ])
}

fn cause_kind(cause: Cause) -> Kind {
  case cause {
    Panic -> kind_panic()
    Todo -> kind_todo()
    LetAssert(..) -> kind_let_assert()
    Assert(..) -> kind_assert()
    IntOverflow -> kind_int_overflow()
    StackOverflow -> kind_stack_overflow()
  }
}

fn message_or_default(message: Result(String, Nil), kind: Kind) -> String {
  case message {
    Ok(message) -> message
    Error(Nil) -> kind.default_message
  }
}

/// The text of a line. `int_to_string` would bring the arena of the Rust code
/// to every program that can fail.
fn line_to_string(line: Int) -> String {
  let digit = string_slice("0123456789", line % 10, 1)
  case line < 10 {
    True -> digit
    False -> line_to_string(line / 10) <> digit
  }
}

@external(erlang, "binary", "part")
@external(webassembly, "builtins", "string_codeunit_slice")
fn string_slice(string: String, index: Int, length: Int) -> String
