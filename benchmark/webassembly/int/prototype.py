# SPDX-License-Identifier: Apache-2.0
# SPDX-FileCopyrightText: 2026 The Gleam contributors
"""The programs of src/int_bench.gleam in WAT, with an Int as a (ref eq): an
i31ref, or a struct with an i64. An Int has at most 64 bits here."""

OPERANDS = "(param $a (ref eq)) (param $b (ref eq))"
A = "(local.get $a)"
B = "(local.get $b)"


def is_small(value: str) -> str:
    return f"(ref.test (ref i31) {value})"


def small(value: str) -> str:
    return f"(i31.get_s (ref.cast (ref i31) {value}))"


BOTH_SMALL = f"(i32.and {is_small(A)} {is_small(B)})"


def literal(value: int) -> str:
    """A literal of 31 bits, or a larger one, which the caller makes once."""
    if -(2**30) <= value < 2**30:
        return f"(ref.i31 (i32.const {value}))"
    return f"(struct.new $Medium (i64.const {value}))"


def add_or_sub(op: str) -> str:
    return f"""
(func $slow_{op} {OPERANDS} (result (ref eq))
  (call $norm (i64.{op} (call $val {A}) (call $val {B}))))
(func $int_{op} {OPERANDS} (result (ref eq)) (local $r i32)
  (if {BOTH_SMALL} (then
    (local.set $r (i32.{op} {small(A)} {small(B)}))
    (if (i32.eq (local.get $r)
          (i32.shr_s (i32.shl (local.get $r) (i32.const 1)) (i32.const 1)))
      (then (return (ref.i31 (local.get $r)))))))
  (return_call $slow_{op} {A} {B}))"""


MUL = f"""
(func $slow_mul {OPERANDS} (result (ref eq))
  (call $norm (i64.mul (call $val {A}) (call $val {B}))))
(func $int_mul {OPERANDS} (result (ref eq)) (local $p i64) (local $r i32)
  (if {BOTH_SMALL} (then
    (local.set $p (i64.mul
      (i64.extend_i32_s {small(A)}) (i64.extend_i32_s {small(B)})))
    (local.set $r (i32.wrap_i64 (local.get $p)))
    (if (i64.eq (local.get $p) (i64.extend_i32_s
          (i32.shr_s (i32.shl (local.get $r) (i32.const 1)) (i32.const 1))))
      (then (return (ref.i31 (local.get $r)))))))
  (return_call $slow_mul {A} {B}))"""

OPERATIONS = f"""
(func $val (param $a (ref eq)) (result i64)
  (if {is_small(A)} (then (return (i64.extend_i32_s {small(A)}))))
  (struct.get $Medium 0 (ref.cast (ref $Medium) {A})))
(func $norm (param $v i64) (result (ref eq))
  (if (i64.eq (local.get $v)
        (i64.shr_s (i64.shl (local.get $v) (i64.const 33)) (i64.const 33)))
    (then (return (ref.i31 (i32.wrap_i64 (local.get $v))))))
  (struct.new $Medium (local.get $v)))
{add_or_sub("add")}
{add_or_sub("sub")}
{MUL}
(func $int_rem (param $a (ref eq)) (param $d i32) (result (ref eq))
  (if {is_small(A)}
    (then (return (ref.i31 (i32.rem_s {small(A)} (local.get $d))))))
  (return_call $norm
    (i64.rem_s (call $val {A}) (i64.extend_i32_s (local.get $d)))))
(func $int_eq {OPERANDS} (result i32)
  (if (ref.eq {A} {B}) (then (return (i32.const 1))))
  (if (i32.or {is_small(A)} {is_small(B)}) (then (return (i32.const 0))))
  (i64.eq (call $val {A}) (call $val {B})))
(func $int_lt {OPERANDS} (result i32)
  (if {BOTH_SMALL} (then (return (i32.lt_s {small(A)} {small(B)}))))
  (i64.lt_s (call $val {A}) (call $val {B})))"""


def exported(name: str, call: str, result: int) -> str:
    return f"""
(func (export "{name}") (result i32)
  (call $int_eq {call} {literal(result)}))"""


def module(inline: bool) -> str:
    """The module. With `inline`, the comparison of `fib` with a literal has its
    fast path in line, in place of a call."""
    n, two = "(local.get $n)", literal(2)
    less = f"(call $int_lt {n} {two})"
    if inline:
        less = f"""(if (result i32) {is_small(n)}
      (then (i32.lt_s {small(n)} (i32.const 2))) (else {less}))"""
    zero, one, start = literal(0), literal(1), 2**40
    return f"""(module
(type $Medium (sub final (struct (field i64))))
(type $List (sub final (struct (field (ref eq)) (field (ref null $List)))))
{OPERATIONS}
(func $fib (param $n (ref eq)) (result (ref eq))
  (if (result (ref eq)) {less} (then {n}) (else (call $int_add
    (call $fib (call $int_sub {n} {one}))
    (call $fib (call $int_sub {n} {two}))))))
(func $loop (param $i (ref eq)) (param $n (ref eq)) (param $s (ref eq))
    (result (ref eq))
  (if (call $int_eq (local.get $i) {n}) (then (return (local.get $s))))
  (return_call $loop (call $int_add (local.get $i) {one}) {n}
    (call $int_rem
      (call $int_add (local.get $s) (call $int_mul (local.get $i) {literal(3)}))
      (i32.const 1000003))))
(func $build (param $n (ref eq)) (param $list (ref null $List))
    (result (ref null $List))
  (if (ref.eq {n} {zero}) (then (return (local.get $list))))
  (return_call $build (call $int_sub {n} {one})
    (struct.new $List {n} (local.get $list))))
(func $sum (param $list (ref null $List)) (param $total (ref eq))
    (result (ref eq))
  (if (ref.is_null (local.get $list)) (then (return (local.get $total))))
  (return_call $sum (struct.get $List 1 (local.get $list))
    (call $int_rem
      (call $int_add (local.get $total) (struct.get $List 0 (local.get $list)))
      (i32.const 1000003))))
(func $sums (param $k (ref eq)) (param $total (ref eq)) (result (ref eq))
  (if (ref.eq (local.get $k) {zero}) (then (return (local.get $total))))
  (return_call $sums (call $int_sub (local.get $k) {one})
    (call $int_add (local.get $total)
      (call $sum (call $build {literal(1000)} (ref.null $List)) {zero}))))
{exported("start", f"(call $fib {one})", 1)}
{exported("small", f"(call $fib {literal(37)})", 24157817)}
{exported("loops", f"(call $loop {zero} {literal(5 * 10**7)} {zero})", 33975)}
{exported("medium", f"(call $loop {literal(start)} {literal(start + 10**7)} {zero})", 368805)}
{exported("lists", f"(call $sums {literal(30000)} {zero})", 15015000000)}
)
"""
