// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The names in scope in a function, and its wasm locals with names.

use super::*;

/// The local variables in scope. A clone shares the variables, and the ones
/// added to it are not in the original.
#[derive(Clone, Default)]
pub(super) struct Scope(Option<Rc<Variable>>);

struct Variable {
    name: EcoString,
    local: LocalId,
    outer: Scope,
}

impl Scope {
    /// The scope extended with the params.
    pub(super) fn with_params(mut self, args: &[TypedArg], param_ids: &[LocalId]) -> Scope {
        for (arg, &local) in args.iter().zip(param_ids) {
            if let Some(name) = arg.get_variable_name() {
                self = self.insert_local(name.clone(), local);
            }
        }
        self
    }

    pub(super) fn insert_local(&self, name: EcoString, local: LocalId) -> Scope {
        Scope(Some(Rc::new(Variable {
            name,
            local,
            outer: self.clone(),
        })))
    }

    pub(super) fn find_local(&self, name: &str) -> Option<LocalId> {
        let mut scope = self;
        while let Some(variable) = &scope.0 {
            if variable.name == name {
                return Some(variable.local);
            }
            scope = &variable.outer;
        }
        None
    }

    pub(super) fn local(&self, name: &str) -> LocalId {
        self.find_local(name)
            .unwrap_or_else(|| panic!("the variable {name} should be in scope"))
    }

    pub(super) fn locals(&self, names: impl IntoIterator<Item = EcoString>) -> Vec<LocalId> {
        names.into_iter().map(|name| self.local(&name)).collect()
    }
}

impl Generator<'_> {
    /// A new local for each of the params `arguments`, with its name.
    pub(super) fn params_locals(&mut self, arguments: &[TypedArg]) -> Vec<LocalId> {
        arguments
            .iter()
            .map(|arg| {
                let val_type = self.val_type(&arg.type_);
                let local = self.wasm_local(val_type);
                self.wasm_module.locals.get_mut(local).name =
                    arg.get_variable_name().map(|name| name.to_string());
                local
            })
            .collect()
    }

    /// A new local for a value of `type_`, with a name for debuggers: `prefix`
    /// and the line and the column of `location`. The locals of a function
    /// with the same prefix and location are told apart by primes.
    pub(super) fn named_local(
        &mut self,
        type_: &Arc<Type>,
        prefix: &str,
        location: SrcSpan,
    ) -> LocalId {
        let val_type = self.val_type(type_);
        let local = self.wasm_local(val_type);
        let lines = self.program.lines(&self.context.module);
        let lc = lines.line_and_utf8_column_number(location.start);
        let name = ecow::eco_format!("{prefix}@{}:{}", lc.line, lc.column);
        let count = self.context.local_names.entry(name.clone()).or_insert(0);
        let primes = "'".repeat(*count);
        *count += 1;
        self.wasm_module.locals.get_mut(local).name = Some(format!("{name}{primes}"));
        local
    }
}
