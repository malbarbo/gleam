// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! What runs when the program starts: the start function of the module, which
//! creates the strings and the constants, and `_start`, which calls `main`.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn function_start(&mut self, constants: FunctionId) -> FunctionId {
        self.code_command_start();
        self.code_start(constants)
    }

    /// Exports `_start`, the entry point of a WASI command, which calls
    /// `main`, or the function of `start` with `main`. `main` is not called
    /// by the start function, so the hosts that call `_start` or `main` after
    /// instantiating the module do not run it twice. A failure that nothing
    /// catches is printed by `_panic_exit`, see `panic`.
    fn code_command_start(&mut self) {
        let Some(main) = self.main else {
            return;
        };
        let uncaught = match (self.panic_exit, self.failure_tag) {
            (Some(panic_exit), Some(tag)) => {
                let failure = self.val_type(&self.failure_type());
                Some((panic_exit, tag, InstrSeqType::Simple(Some(failure))))
            }
            _ => None,
        };
        let main_start = self.main_start;
        let call_main = |instructions: &mut Instructions<'_, '_>| {
            let _ = match main_start {
                Some((start, main)) => instructions.global_get(main).call(start).drop(),
                None => instructions.call(main).drop(),
            };
        };
        let mut function = Function::new(self, "_start", &[], &[]);
        let mut instructions = function.extend_instructions(self);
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
        let _ = instructions.end();
        let start = function.finish(self);
        let _ = self.wasm_module.exports.add("_start", start);
    }

    /// The start function: configures the rust builtins, creates the strings
    /// and calls `constants`.
    fn code_start(&mut self, constants: FunctionId) -> FunctionId {
        let mut function = Function::new(self, "$start", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        // the configuration of the rust builtins
        let float_bits = match self.repr.float {
            WasmFloat::F32 => 32,
            WasmFloat::F64 => 64,
        };
        let _ = instructions
            .i32_const(float_bits)
            .call(self.rust_function(CONFIG));
        self.code_string_literals(&mut instructions);
        self.code_bit_arrays(&mut instructions);
        let _ = instructions.call(constants).end();
        function.finish(self)
    }

    /// The function of `start`, used with `main`, whose type is `type_`, and
    /// the closure of `main`, when the config has `start`.
    pub(super) fn main_start(
        &mut self,
        main: FunctionId,
        type_: &Arc<Type>,
    ) -> Option<(FunctionId, GlobalId)> {
        let start = self.program.hooks.start.as_ref()?;
        let (_, result) = type_.fn_types().expect("the type of main");
        let start_type =
            Monomorphizer::with_variables_bound(&start.type_, &result).type_(&start.type_);
        let function = self
            .function_imported(&start.module, &start.name, &start_type)
            .func_id();
        Some((function, self.closure_of(main, type_)))
    }
}
