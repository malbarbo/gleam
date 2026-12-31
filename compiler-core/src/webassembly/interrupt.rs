// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `check_interrupt = true`: the program asks the host, from time to time, if
//! it has to stop, for a host that cannot stop the code by itself, as a browser.
//! Each function counts when it starts, which is enough, as a function has no
//! loop and a tail call starts the function again. The functions of the runtime
//! and the ones that the compiler writes do not count, but for the operations of
//! large numbers, where one call can take seconds: they count the digits that they
//! go through, see `interrupt_count` in
//! `runtime/integer.gleam`.
//!
//! The program stops with a trap, which `failure.catch` does not catch.

use super::*;

/// The module and the name of the import that says if the program has to stop,
/// with type `fn() -> i32`. It does when the result is not 0.
const CHECK_INTERRUPT: (&str, &str) = ("env", "check_interrupt");

/// How many functions start between two calls of the host. The call takes tens
/// of nanoseconds, and a function that starts takes about one.
const CALLS_PER_CHECK: i32 = 1000;

/// What the functions of the program use to ask for a Stop.
#[derive(Clone, Copy)]
pub(super) struct InterruptCheck {
    /// How many functions can start before the next call of the host. It is
    /// above 0 out of the code that counts.
    left: GlobalId,
    /// Asks the host, and traps if the program has to stop.
    check: FunctionId,
}

impl Generator<'_> {
    /// Counts the start of a function of the module that is being compiled.
    pub(super) fn count_for_interrupt(&mut self, instructions: &mut Instructions<'_, '_>) {
        if !self.config.check_interrupt || self.in_runtime() {
            return;
        }
        let InterruptCheck { left, check } = self.interrupt_check();
        let _ = instructions
            .global_get(left)
            .i32_const(1)
            .i32_sub()
            .global_set(left)
            .global_get(left)
            .i32_eqz()
            .if_(|then_| {
                let _ = then_.call(check);
            });
    }

    /// `(Int) -> Nil`: counts as many functions as the argument, which is not
    /// negative and fits in 31 bits. It does nothing without `check_interrupt`.
    pub(super) fn code_interrupt_count(&mut self) -> FunctionId {
        let count = self.wasm_local(self.base.int.val_type());
        let mut function = Function::new(self, "_interrupt_count", &[count], &[ValType::I32]);
        if !self.config.check_interrupt {
            let _ = function.extend_instructions(self).nil_const();
            return function.finish(self);
        }
        let InterruptCheck { left, check } = self.interrupt_check();
        let _ = function
            .extend_instructions(self)
            .global_get(left)
            .local_get(count)
            .int_to_i32()
            .i32_sub()
            .global_set(left)
            .i32_const(0)
            .global_get(left)
            .i32_ge_s()
            .if_(|then_| {
                let _ = then_.call(check);
            })
            .nil_const();
        function.finish(self)
    }

    fn interrupt_check(&mut self) -> InterruptCheck {
        if let Some(interrupt_check) = self.interrupt_check {
            return interrupt_check;
        }
        let calls = ConstExpr::Value(Value::I32(CALLS_PER_CHECK));
        let left = self.add_global("_calls_before_check", ValType::I32, calls, true);
        let (module, name) = CHECK_INTERRUPT;
        let host = self.function_import(module, name, &[], &[ValType::I32]);
        let mut function = Function::new(self, "_check_interrupt", &[], &[]);
        let _ = function
            .extend_instructions(self)
            .i32_const(CALLS_PER_CHECK)
            .global_set(left)
            .call(host)
            .if_(|then_| {
                let _ = then_.unreachable();
            });
        let interrupt_check = InterruptCheck {
            left,
            check: function.finish(self),
        };
        self.interrupt_check = Some(interrupt_check);
        interrupt_check
    }
}
