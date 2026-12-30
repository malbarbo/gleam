// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the environment, declared as
//! `@external(webassembly, "env", "name")` with a module of a plain name,
//! which whoever instantiates the program provides, like WASI. They receive
//! and return wasm values: an `Int`, a `Float`, a `Bool` as an `i32`, and the
//! values of `I32`, `I64`, `F32` and `F64` as they are. An `Int` of any size is
//! an `i64`, and a param that does not fit in one fails. A `String` param is
//! the address and the size of a copy of its UTF-8 bytes in the arena, which
//! the function only borrows during the call. A `Nil` result is no result.
//! The analyser rejects any other type, see `is_environment_param`.

use super::*;

impl<'a> Generator<'a> {
    /// The function `name` of the module `module` of the environment,
    /// declared by `function`. It is imported once for each type that an
    /// external gives it, with the wasm types of the Gleam types of
    /// `function`, which `declared_in` declares, and called through a function
    /// that converts the values that do not cross as they are.
    pub(super) fn function_environment(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        function: &TypedFunction,
        declared_in: &EcoString,
    ) -> FunctionId {
        let (params, return_) = function_type(function)
            .fn_types()
            .expect("an external function");
        // A function of a Gleam module is `module.name`, see
        // `Generator::base_name`. Two externals may give the function
        // different types.
        let type_ = qualified_function_type_name(&params, &return_);
        let converts_int =
            self.crosses_as_i64(&return_) || params.iter().any(|param| self.crosses_as_i64(param));
        // An `Int` that does not fit fails at the declaration.
        let declaration = if converts_int {
            ecow::eco_format!("@{declared_in}")
        } else {
            EcoString::new()
        };
        let global_name = ecow::eco_format!("{module}#{name}:{type_}{declaration}");
        self.function_once(&global_name, |s| {
            s.imports_environment = true;
            let signature = s.environment_signature(&params, &return_);
            let import = s.function_import(module, name, &signature.params, &signature.results);
            if converts_int
                || return_.is_bool()
                || return_.is_nil()
                || params.iter().any(|p| p.is_string())
            {
                let declaration = Declaration {
                    function,
                    module: declared_in,
                };
                s.code_environment_call(&global_name, import, &params, &return_, declaration)
            } else {
                import
            }
        })
    }

    /// The wasm types of the params and of the results of a function of the
    /// environment with the Gleam types `params` and `return_`.
    pub(super) fn environment_signature(
        &mut self,
        params: &[Arc<Type>],
        return_: &Arc<Type>,
    ) -> Signature {
        let params = params
            .iter()
            .flat_map(|param| {
                if param.is_string() {
                    vec![ValType::I32, ValType::I32]
                } else {
                    vec![self.environment_val_type(param)]
                }
            })
            .collect();
        let results = if return_.is_nil() {
            vec![]
        } else {
            vec![self.environment_val_type(return_)]
        };
        Signature { params, results }
    }

    /// Whether a value of `type_` is an `Int` that does not cross as it is.
    fn crosses_as_i64(&self, type_: &Type) -> bool {
        type_.is_int() && self.base.program_int == ProgramInt::Big
    }

    /// The wasm type of a value of `type_` in the environment.
    fn environment_val_type(&mut self, type_: &Arc<Type>) -> ValType {
        if self.crosses_as_i64(type_) {
            ValType::I64
        } else {
            self.val_type(type_)
        }
    }

    /// Calls `import` with the arguments, a `String` copied to the arena,
    /// which is released after the call, and an `Int` of any size as an `i64`.
    /// It makes the result a `Bool`, `Nil` or an `Int` of any size: a `Bool` is
    /// any `i32`, where 0 is `False`, and `Nil` is no result.
    fn code_environment_call(
        &mut self,
        name: &EcoString,
        import: FunctionId,
        param_types: &[Arc<Type>],
        return_: &Arc<Type>,
        declaration: Declaration<'_>,
    ) -> FunctionId {
        let return_type = self.val_type(return_);
        let params = self.val_types(param_types.iter().cloned());
        let params = self.wasm_locals(&params);
        let copies = param_types.iter().any(|type_| type_.is_string());
        let lower_string = copies.then(|| self.function_lower_string());
        let result = (!return_.is_nil()).then(|| self.environment_val_type(return_));
        let mut function = Function::new(self, name, &params, &[return_type]);
        let mut instructions = function.extend_instructions(self);
        let mut arguments = params;
        for (argument, type_) in arguments.iter_mut().zip(param_types) {
            if self.crosses_as_i64(type_) {
                *argument = self.checked_i64(&mut instructions, *argument, declaration);
            }
        }
        self.push_in_arena(&mut instructions, copies, result, |instructions| {
            for (param, type_) in arguments.iter().zip(param_types) {
                let _ = instructions.local_get(*param);
                if type_.is_string() {
                    let _ = instructions.call(lower_string.expect("the copy of a string"));
                }
            }
            let _ = instructions.call(import);
        });
        if return_.is_nil() {
            let _ = instructions.nil_const();
        } else if return_.is_bool() {
            let _ = instructions.i32_const(0).i32_ne();
        } else if self.crosses_as_i64(return_) {
            let from_machine = self.function_integer_from_machine();
            let _ = instructions.call(from_machine);
        }
        function.finish(self)
    }
}

/// Returns `true` if a function imported from the environment can take a
/// value of `type_`, `false` otherwise. A `String` crosses as the address
/// and the size of a copy of its bytes, and the others as wasm values. A
/// type named as a wasm number also has to be without constructors, which
/// the caller checks.
pub fn is_environment_param(type_: &Type) -> bool {
    is_environment_value(type_) || type_.is_string()
}

/// Returns `true` if a function imported from the environment can return a
/// value of `type_`, `false` otherwise. `Nil` is no result.
pub fn is_environment_result(type_: &Type) -> bool {
    is_environment_value(type_) || type_.is_nil()
}

/// Returns `true` if a value of `type_` crosses to the environment and back
/// as a wasm value, `false` otherwise.
fn is_environment_value(type_: &Type) -> bool {
    type_.is_int() || type_.is_float() || type_.is_bool() || is_wasm_number(type_)
}

/// Returns `true` if `type_` is `I32`, `I64`, `F32` or `F64`, the types
/// without constructors whose values are wasm numbers, `false` otherwise.
/// It looks only at the name of the type.
pub fn is_wasm_number(type_: &Type) -> bool {
    type_
        .named_type_information()
        .is_some_and(|(_, name, arguments)| {
            arguments.is_empty() && name.parse::<WasmNumber>().is_ok()
        })
}

/// Returns `true` if `module` is a plain name, like `env` or
/// `wasi_snapshot_preview1`, `false` otherwise.
pub(super) fn is_environment_module(module: &str) -> bool {
    let mut chars = module.chars();
    chars
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
        && chars.all(|c| c.is_ascii_alphanumeric() || c == '_')
}
