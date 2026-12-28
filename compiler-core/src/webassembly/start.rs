// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! What runs when the program starts: the start function of the module, which
//! creates the strings and the constants, and `_start`, which calls `main`.

use super::*;

/// What `_start` calls.
#[derive(Clone, Copy)]
pub(super) enum Entry {
    Main(FunctionId),
    /// The function of `start`, used with the type of `main`, with the closure
    /// of `main`.
    Start {
        start: FunctionId,
        main: GlobalId,
    },
}

impl<'a> Generator<'a> {
    /// Exports `_start`, the entry point of a WASI command, which calls
    /// `main`, or the function of `start` with `main`. `main` is not called
    /// by the start function, so the hosts that call `_start` or `main` after
    /// instantiating the module do not run it twice. A failure that nothing
    /// catches is printed by `_panic_exit`, see `panic`.
    ///
    /// In a session the function is `run`, and it always catches a failure, as
    /// a closure of an earlier program can fail in a program that cannot. It
    /// starts with the arena and the stack of Rust empty, see `session`.
    pub(super) fn generate_command_start(&mut self) {
        let Some(entry) = self.entry else {
            assert!(self.session.is_none(), "a program of a session has a main");
            return;
        };
        let (name, uncaught) = match self.session {
            None => ("_start", self.failures.uncaught()),
            Some(_) => (
                "run",
                Some((self.failure_tag(), self.function_panic_exit())),
            ),
        };
        let uncaught = uncaught.map(|(tag, panic_exit)| {
            let failure = self.val_type(&failure_type());
            (panic_exit, tag, InstrSeqType::Simple(Some(failure)))
        });
        let call_main = |instructions: &mut Instructions<'_, '_>| {
            let _ = match entry {
                Entry::Start { start, main } => instructions.global_get(main).call(start).drop(),
                Entry::Main(main) => instructions.call(main).drop(),
            };
        };
        let empty_memory = self.session.map(|_| {
            (
                self.function_rust(ARENA_RELEASE),
                self.linker.reset_stack_pointer(&mut self.wasm_module),
            )
        });
        let mut function = Function::new(self, name, &[], &[]);
        let mut instructions = function.extend_instructions(self);
        if let Some((arena_release, reset_stack_pointer)) = empty_memory {
            let _ = instructions
                .i32_const(0)
                .call(arena_release)
                .call(reset_stack_pointer);
        }
        match uncaught {
            Some((panic_exit, tag, failure)) => {
                let _ = instructions
                    .block_(failure, |caught| {
                        let label = caught.id();
                        let catches = vec![walrus::ir::TryTableCatch::Catch { tag, label }];
                        let _ = caught
                            .try_table(None, catches, |body| {
                                call_main(body);
                            })
                            .return_();
                    })
                    .call(panic_exit);
            }
            None => {
                call_main(&mut instructions);
            }
        }
        let start = function.finish(self);
        let _ = self.wasm_module.exports.add(name, start);
    }

    /// The start function: configures the rust builtins, creates the strings
    /// and calls `constants`.
    pub(super) fn code_start(&mut self, constants: FunctionId) -> FunctionId {
        let mut function = Function::new(self, "$start", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        // the configuration of the rust builtins
        let float_bits = match self.base.float {
            WasmFloat::F32 => 32,
            WasmFloat::F64 => 64,
        };
        let _ = instructions
            .i32_const(float_bits)
            .call(self.function_rust(CONFIG));
        self.set_string_globals(&mut instructions);
        self.set_bit_array_globals(&mut instructions);
        let _ = instructions.call(constants);
        function.finish(self)
    }

    /// What `_start` calls, for the function `main` with type `type_`: the
    /// function of `start` when the config has one.
    pub(super) fn entry(&mut self, main: FunctionId, type_: &Arc<Type>) -> Entry {
        let Some(start) = &self.program.hooks.start else {
            return Entry::Main(main);
        };
        let (_, result) = type_.fn_types().expect("the type of main");
        let start_type =
            Monomorphizer::with_variables_bound(&start.type_, &result).type_(&start.type_);
        Entry::Start {
            start: self.function_named(&start.module, &start.name, &start_type),
            main: self.closure_of(main, type_),
        }
    }
}
