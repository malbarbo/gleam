// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `echo`, which prints the place, the message and the text of a value, or calls
//! the function of `echo = { module, function }`.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn expression_echo(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        echo: &TypedExpr,
        expression: &Option<Box<TypedExpr>>,
        message: &Option<Box<TypedExpr>>,
    ) {
        // An `echo` in the module of the function would call it again
        // without end.
        if let Some(hook) = &self.program.hooks.echo
            && hook.module != self.current_module_name
        {
            return self.expression_echo_hook(
                locals,
                scope,
                instructions,
                echo,
                expression,
                message,
                hook,
            );
        }
        let print = self.rust_function(PRINT);
        let arena_mark = self.rust_function(ARENA_MARK);
        let string_to_memory =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringToMemory);
        let (module, line) = self.source_location(echo.location().start);
        let file = self.program.source_file(&module);
        let suffix = if message.is_some() { ' ' } else { '\n' };
        // Grey, like in the other targets
        let string_index =
            self.string_index(&format!("\u{1b}[90m{file}:{line}\u{1b}[39m{suffix}").into());

        let (dest, expr) = locals.for_echo(echo);

        let expr = match expr {
            Ok(expr) => expr,
            Err(name) => self.var_id(scope, name, &echo.type_()).local_id(),
        };

        if let Some(expression) = expression {
            let _ = instructions.expression(self, locals, scope.clone(), expression);
        } else {
            // `|> echo` prints the value of the previous step
            let previous = scope
                .find_local(&PIPE_VARIABLE.into())
                .expect("echo with no previous step in a pipe");
            let _ = instructions.local_get(previous);
        }
        let _ = instructions.local_set(expr);
        // The message is computed before writing to the memory, which it
        // can use, like `inspect` does.
        let message = message.as_ref().map(|message| {
            let local = self.wasm_local(self.repr.string.val_type());
            let _ = instructions
                .expression(self, locals, scope.clone(), message)
                .local_set(local);
            local
        });
        let _ = instructions
            // write the module name and line number
            .global_as_non_null(string_index)
            .call(arena_mark)
            .local_tee(dest)
            .call(string_to_memory)
            // update end
            .local_get(dest)
            .i32_add()
            .local_set(dest);

        if let Some(message) = message {
            let _ = instructions
                .local_get(message)
                .local_get(dest)
                .call(string_to_memory)
                // update end
                .local_get(dest)
                .i32_add()
                .local_tee(dest)
                // add new line
                .byte_store(b'\n')
                .i32_inc(dest);
        }

        let _ = instructions
            .local_get(expr)
            .local_get(dest)
            .call(self.function_repr(&echo.type_()))
            // update end
            .local_get(dest)
            .i32_add()
            .local_tee(dest)
            // add new line
            .byte_store(b'\n')
            .i32_inc(dest)
            // call print
            .i32_const(STDERR)
            .call(arena_mark)
            .local_get(dest)
            .call(arena_mark)
            .i32_sub()
            .call(print)
            .drop()
            // recover expression value
            .local_get(expr);
    }

    /// `echo` with `echo = { module, function }`, the call of the function
    /// with the file, the line, the message and the value as `Dynamic`. The
    /// value of the `echo` is the value of its expression.
    #[allow(clippy::too_many_arguments)]
    fn expression_echo_hook(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        echo: &TypedExpr,
        expression: &Option<Box<TypedExpr>>,
        message: &Option<Box<TypedExpr>>,
        hook: &HookFunction,
    ) {
        let (module, line) = self.source_location(echo.location().start);
        let file = self.string_index(&self.program.source_file(&module));
        let type_ = echo.type_();
        let expr = match locals.for_echo(echo).1 {
            Ok(expr) => expr,
            Err(name) => self.var_id(scope, name, &type_).local_id(),
        };
        if let Some(expression) = expression {
            let _ = instructions.expression(self, locals, scope.clone(), expression);
        } else {
            let previous = scope
                .find_local(&PIPE_VARIABLE.into())
                .expect("echo with no previous step in a pipe");
            let _ = instructions.local_get(previous);
        }
        let _ = instructions
            .local_set(expr)
            .global_as_non_null(file)
            .int_const(&BigInt::from(line));
        let (params, _) = hook.type_.fn_types().expect("echo function type");
        let option = params
            .get(2)
            .cloned()
            .expect("the message of the echo function");
        match message {
            Some(message) => {
                let some = self.variant_constructor(
                    vec![type_::string()],
                    option,
                    self.variant_expect(OPTION_MODULE.into(), "Some".into()),
                );
                let _ = instructions
                    .expression(self, locals, scope.clone(), message)
                    .call(some);
            }
            None => {
                let none = self.variant_constructor(
                    vec![],
                    option,
                    self.variant_expect(OPTION_MODULE.into(), "None".into()),
                );
                let _ = instructions.call(none);
            }
        }
        let cast = self.function_dynamic_cast(&type_);
        let function = self
            .function_imported(&hook.module, &hook.name, &hook.type_)
            .func_id();
        let _ = instructions
            .local_get(expr)
            .call(cast)
            .call(function)
            .drop()
            .local_get(expr);
    }
}
