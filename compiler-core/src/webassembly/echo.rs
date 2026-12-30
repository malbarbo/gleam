// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `echo`, which prints the place, the message and the text of a value, or calls
//! the function of `echo = { module, function }`. An `echo` in a module that
//! the module of the function of `assert`, `echo` or `inspect` imports,
//! directly or not, or in one of these modules, prints, see `hook_imports`.

use super::*;

/// The parts of an `echo`.
#[derive(Clone, Copy)]
pub(super) struct Echo<'a> {
    pub(super) location: SrcSpan,
    pub(super) type_: &'a Arc<Type>,
    /// The expression with the value. In `|> echo`, there is none, and the
    /// value is the one of the previous step.
    pub(super) expression: Option<&'a TypedExpr>,
    pub(super) message: Option<&'a TypedExpr>,
}

impl Generator<'_> {
    pub(super) fn expression_echo(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        echo: Echo<'_>,
    ) {
        if let Some(hook) = &self.program.hooks.echo
            && !self
                .program
                .hooks
                .hook_imports
                .contains(&self.context.module)
        {
            return self.expression_echo_hook(instructions, scope, echo, hook);
        }
        let print = self.function_rust(PRINT);
        let arena_mark = self.function_rust(ARENA_MARK);
        let string_to_memory = self.function_compiler_builtin(CompilerBuiltin::StringToMemory);
        let (module, line) = self.source_location(echo.location.start);
        let file = self.program.source_file(&module);
        let suffix = if echo.message.is_some() { ' ' } else { '\n' };
        // Grey, like in the other targets
        let string_global =
            self.string_global(&format!("\u{1b}[90m{file}:{line}\u{1b}[39m{suffix}").into());

        // The start and the end of what is written to the memory.
        let start = self.wasm_local(ValType::I32);
        let dest = self.wasm_local(ValType::I32);
        let expr = self.echo_value(instructions, scope, echo);
        // The message is computed before writing to the memory, which it
        // can use, like `inspect` does.
        let message = echo.message.map(|message| {
            let local = self.wasm_local(self.base.string.val_type());
            let _ = instructions
                .expression(self, scope, message)
                .local_set(local);
            local
        });
        let _ = instructions
            // write the module name and line number
            .global_as_non_null(string_global)
            .call(arena_mark)
            .local_tee(start)
            .local_tee(dest)
            .call(string_to_memory)
            // update end
            .advance(dest);

        if let Some(message) = message {
            let _ = instructions
                .local_get(message)
                .local_get(dest)
                .call(string_to_memory)
                .advance(dest)
                .write_byte(dest, b'\n');
        }

        let _ = instructions
            .local_get(expr)
            .local_get(dest)
            .call(self.function_repr(echo.type_))
            .advance(dest)
            .write_byte(dest, b'\n')
            // call print
            .i32_const(STDERR)
            .local_get(start)
            .local_get(dest)
            .local_get(start)
            .i32_sub()
            .call(print)
            .drop()
            // recover expression value
            .local_get(expr);
    }

    /// `echo` with `echo = { module, function }`, the call of the function
    /// with the file, the line, the message and the value as `Dynamic`. The
    /// value of the `echo` is the value of its expression.
    fn expression_echo_hook(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        echo: Echo<'_>,
        hook: &HookFunction,
    ) {
        let (module, line) = self.source_location(echo.location.start);
        let file = self.string_global(&self.program.source_file(&module));
        let expr = self.echo_value(instructions, scope, echo);
        let _ = instructions
            .global_as_non_null(file)
            .with_int(self.base.program_int)
            .int_const(&BigInt::from(line));
        let (params, _) = hook.type_.fn_types().expect("echo function type");
        let option = params
            .get(2)
            .cloned()
            .expect("the message of the echo function");
        match echo.message {
            Some(message) => {
                let some = self.function_constructor_named("Some", &option);
                let _ = instructions.expression(self, scope, message).call(some);
            }
            None => {
                let none = self.function_constructor_named("None", &option);
                let _ = instructions.call(none);
            }
        }
        let cast = self.function_dynamic_cast(echo.type_);
        let function = self.function_named(&hook.module, &hook.name, &hook.type_);
        let _ = instructions
            .local_get(expr)
            .call(cast)
            .call(function)
            .drop()
            .local_get(expr);
    }

    /// A new local with the value of `echo`.
    fn echo_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        echo: Echo<'_>,
    ) -> LocalId {
        let value = self.named_local(echo.type_, "echo", echo.location);
        let _ = match echo.expression {
            Some(expression) => instructions.expression(self, scope, expression),
            None => instructions.local_get(scope.local(PIPE_VARIABLE)),
        };
        let _ = instructions.local_set(value);
        value
    }
}
