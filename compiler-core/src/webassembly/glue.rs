// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Glue for `@external(webassembly, "builtins", name)` when `name` is an
//! `Implementation::Rust`: the Rust functions of `builtins-wasm` work on
//! linear memory, so each call copies the Gleam arguments into the Rust arena
//! and the result back into GC values. The glue is generated from the Gleam
//! type of the external function, following `builtins-wasm/ABI.md`. An
//! external type of a wasm number crosses as it is.

use super::*;

pub(super) const CABI_REALLOC: &str = "cabi_realloc";
pub(super) const ARENA_MARK: &str = "arena_mark";
pub(super) const ARENA_RELEASE: &str = "arena_release";
pub(super) const CONFIG: &str = "_config";

/// How a param crosses to a Rust function.
#[derive(Debug, Clone, Copy)]
enum ParamAbi {
    Int,
    Float,
    String,
    /// An external type of a wasm number, of this wasm type.
    Number(ValType),
}

/// How `type_`, which is not an external type, crosses as a param, `None`
/// when it can't be one.
fn param_abi(type_: &Arc<Type>) -> Option<ParamAbi> {
    if type_.is_int() {
        Some(ParamAbi::Int)
    } else if type_.is_float() {
        Some(ParamAbi::Float)
    } else if type_.is_string() {
        Some(ParamAbi::String)
    } else {
        None
    }
}

/// How the result of a Rust function crosses back.
#[derive(Debug, Clone)]
enum Abi {
    Int,
    Float,
    Nil,
    String,
    Result(Arc<Type>, Arc<Type>),
    /// An external type of a wasm number, of this wasm type, which is not in
    /// a `Result`.
    Number(ValType),
}

/// How `type_`, which is not an external type, crosses back.
fn abi(type_: &Arc<Type>) -> Option<Abi> {
    if type_.is_int() {
        Some(Abi::Int)
    } else if type_.is_float() {
        Some(Abi::Float)
    } else if type_.is_nil() {
        Some(Abi::Nil)
    } else if type_.is_string() {
        Some(Abi::String)
    } else if let Some((ok, error)) = type_.result_types() {
        (abi(&ok).is_some() && abi(&error).is_some()).then_some(Abi::Result(ok, error))
    } else {
        None
    }
}

/// Size in linear memory; every value is 8-aligned and sized in multiples
/// of 8.
fn size(abi_: &Abi) -> u32 {
    match abi_ {
        Abi::Int | Abi::Float | Abi::String => 8,
        Abi::Nil => 0,
        Abi::Result(ok, error) => 8 + size(&abi_expect(ok)).max(size(&abi_expect(error))),
        Abi::Number(_) => panic!("a wasm number to cross only by itself"),
    }
}

fn abi_expect(type_: &Arc<Type>) -> Abi {
    abi(type_).expect("type to be supported by the rust ABI")
}

impl Instructions<'_, '_> {
    /// `[] -> [address]`: new memory from `cabi_realloc`, aligned to `align`
    /// bytes, with the size that `size` pushes.
    pub(super) fn cabi_alloc(
        &mut self,
        cabi_realloc: FunctionId,
        align: i32,
        size: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        // There is no old memory.
        let _ = self.i32_const(0).i32_const(0).i32_const(align);
        size(self);
        self.call(cabi_realloc)
    }
}

impl<'a> Generator<'a> {
    /// How `type_` crosses as a param, `None` when it can't be one.
    fn rust_param_abi(&self, type_: &Arc<Type>) -> Option<ParamAbi> {
        match self.number_val_type(type_) {
            Some(val_type) => Some(ParamAbi::Number(val_type)),
            None => param_abi(type_),
        }
    }

    /// How the result of type `type_` crosses back, `None` when it can't.
    fn rust_abi(&self, type_: &Arc<Type>) -> Option<Abi> {
        match self.number_val_type(type_) {
            Some(val_type) => Some(Abi::Number(val_type)),
            None => abi(type_),
        }
    }

    /// The signature the Rust function must have for a Gleam function type.
    pub(super) fn rust_signature(
        &self,
        params: &[Arc<Type>],
        return_: &Arc<Type>,
    ) -> Option<Signature> {
        let mut wasm_params = vec![];
        for param in params {
            match self.rust_param_abi(param)? {
                ParamAbi::Int => wasm_params.push(ValType::I64),
                ParamAbi::Float => wasm_params.push(ValType::F64),
                ParamAbi::String => wasm_params.extend([ValType::I32, ValType::I32]),
                ParamAbi::Number(val_type) => wasm_params.push(val_type),
            }
        }
        let results = match self.rust_abi(return_)? {
            Abi::Int => vec![ValType::I64],
            Abi::Float => vec![ValType::F64],
            Abi::Number(val_type) => vec![val_type],
            Abi::Nil => vec![],
            Abi::String | Abi::Result(_, _) => {
                wasm_params.push(ValType::I32);
                vec![]
            }
        };
        Some(Signature {
            params: wasm_params,
            results,
        })
    }

    pub(super) fn function_rust(&self, name: &str) -> FunctionId {
        self.linker.function(name)
    }

    /// The glue of the Rust function `name` with the Gleam type `fn_type`,
    /// created on first use, or the function itself when its values cross as
    /// they are.
    pub(super) fn function_rust_glue(
        &mut self,
        name: &EcoString,
        fn_type: &Arc<Type>,
    ) -> FunctionId {
        let (params, return_) = fn_type.fn_types().expect("glued builtin to be a function");
        let signature = self
            .rust_signature(&params, &return_)
            .expect("a validated Rust builtin");
        // A string, a result or `Nil` gives other wasm types.
        let crosses_as_is = self.val_types(params.iter().cloned()) == signature.params
            && vec![self.val_type(&return_)] == signature.results;
        if crosses_as_is {
            return self.function_rust(name);
        }
        // The runtime has its own glue, with the machine `Int`.
        let glue_name: EcoString = format!("{name}@glue").into();
        let glue_name = if self.has_two_ints() {
            mangle(&glue_name, fn_type)
        } else {
            glue_name
        };
        self.function_once(&glue_name, |s| s.code_rust_glue(name, &params, &return_))
    }

    fn code_rust_glue(
        &mut self,
        name: &EcoString,
        params: &[Arc<Type>],
        return_: &Arc<Type>,
    ) -> FunctionId {
        let to_machine = self.conversion_to(self.base.program_int, MachineInt::I64);
        let from_machine = self.conversion_from(MachineInt::I64, self.base.program_int);
        let target = self.function_rust(name);
        let cabi_realloc = self.function_rust(CABI_REALLOC);
        let lower_string = self.function_lower_string();
        let return_abi = self.rust_abi(return_).expect("a validated Rust builtin");
        let return_vt = self.val_type(return_);

        let param_vts = self.val_types(params.iter().cloned());
        let param_locals = self.wasm_locals(&param_vts);
        let ret = self.wasm_local(ValType::I32);
        let lift = self.lift_function(&return_abi);

        let param_abis: Vec<ParamAbi> = params
            .iter()
            .map(|type_| {
                self.rust_param_abi(type_)
                    .expect("a param supported by the rust ABI")
            })
            .collect();
        // Only a string or a result crosses through the arena.
        let uses_arena = matches!(return_abi, Abi::String | Abi::Result(..))
            || param_abis.iter().any(|abi| matches!(abi, ParamAbi::String));

        let mut function =
            Function::new(self, &format!("{name}@glue"), &param_locals, &[return_vt]);
        let mut instructions = function.extend_instructions(self);
        self.push_in_arena(
            &mut instructions,
            uses_arena,
            Some(return_vt),
            |instructions| {
                for (abi, local) in param_abis.iter().zip(&param_locals) {
                    let _ = instructions.local_get(*local);
                    let _ = match abi {
                        ParamAbi::Int => {
                            let _ = instructions.convert_int(to_machine);
                            &mut *instructions
                        }
                        ParamAbi::Float => instructions.float_to_f64(),
                        ParamAbi::String => instructions.call(lower_string),
                        ParamAbi::Number(_) => instructions,
                    };
                }
                let _ = match &return_abi {
                    Abi::Int => {
                        let _ = instructions.call(target);
                        let _ = instructions.convert_int(from_machine);
                        instructions
                    }
                    Abi::Float => instructions.call(target).f64_to_float(),
                    Abi::Number(_) => instructions.call(target),
                    Abi::Nil => instructions.call(target).nil_const(),
                    Abi::String | Abi::Result(_, _) => instructions
                        // the return area
                        .cabi_alloc(cabi_realloc, 8, |instructions| {
                            let _ = instructions.i32_const(size(&return_abi) as i32);
                        })
                        .local_tee(ret)
                        .call(target)
                        .local_get(ret)
                        .call(lift.expect("lift function")),
                };
            },
        );
        function.finish(self)
    }

    /// Writes `call`, which leaves a value of `result` on the stack, or
    /// nothing, between a mark of the arena and its release when
    /// `uses_arena`: what `call` copies to the arena, such as a string
    /// lowered for a function of Rust, lives only during the call.
    pub(super) fn push_in_arena(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        uses_arena: bool,
        result: Option<ValType>,
        call: impl FnOnce(&mut Instructions<'_, '_>),
    ) {
        if !uses_arena {
            call(instructions);
            return;
        }
        let mark = self.wasm_local(ValType::I32);
        let _ = instructions
            .call(self.function_rust(ARENA_MARK))
            .local_set(mark);
        call(instructions);
        let result = result.map(|val_type| self.wasm_local(val_type));
        if let Some(result) = result {
            let _ = instructions.local_set(result);
        }
        let _ = instructions
            .local_get(mark)
            .call(self.function_rust(ARENA_RELEASE));
        if let Some(result) = result {
            let _ = instructions.local_get(result);
        }
    }

    /// A function `(addr: i32) -> T` that reads a value laid out at `addr`,
    /// for the types returned through memory.
    fn lift_function(&mut self, abi_: &Abi) -> Option<FunctionId> {
        match abi_ {
            Abi::Int | Abi::Float | Abi::Nil | Abi::Number(_) => None,
            Abi::String => Some(self.function_lift_string_at()),
            Abi::Result(ok, error) => Some(self.function_lift_result_at(ok, error)),
        }
    }

    /// `_lower_string(s) -> (ptr, len)`: copies the bytes of `s` to the
    /// arena.
    pub(super) fn function_lower_string(&mut self) -> FunctionId {
        self.function_once(&"_lower_string".into(), |s| s.code_lower_string())
    }

    /// `_lower_string(s) -> (ptr, len)`: copies the `len` UTF-8 bytes of `s`
    /// to the arena, converting a JavaScript string only once.
    fn code_lower_string(&mut self) -> FunctionId {
        let string_vt = self.base.string.val_type();
        let bytes_vt = self.base.bytes.val_type();
        let cabi_realloc = self.function_rust(CABI_REALLOC);
        // params
        let s = self.wasm_local(string_vt); // String
        // locals
        let bytes = self.wasm_local(bytes_vt);
        let off = self.wasm_local(ValType::I32);
        let len = self.wasm_local(ValType::I32);
        let ptr = self.wasm_local(ValType::I32);
        let i = self.wasm_local(ValType::I32);
        let mut function =
            Function::new(self, "_lower_string", &[s], &[ValType::I32, ValType::I32]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            .string_utf8_view(s, bytes, off, len)
            .cabi_alloc(cabi_realloc, 1, |instructions| {
                let _ = instructions.local_get(len);
            })
            .local_set(ptr)
            .copy_bytes_to_memory(bytes, off, len, ptr, i)
            .local_get(ptr)
            .local_get(len);
        function.finish(self)
    }

    /// `_lift_string(addr) -> String`: the string of the `(ptr, len)` pair at
    /// `addr`.
    fn function_lift_string_at(&mut self) -> FunctionId {
        self.function_once(&"_lift_string".into(), |s| s.code_lift_string_at())
    }

    fn code_lift_string_at(&mut self) -> FunctionId {
        let string_vt = self.base.string.val_type();
        let memory_to_string = self.function_compiler_builtin(CompilerBuiltin::MemoryToString);
        // params
        let addr = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, "_lift_string", &[addr], &[string_vt]);
        let _ = function
            .extend_instructions(self)
            .local_get(addr)
            .i32_load(mem_arg(0))
            .local_get(addr)
            .i32_load(mem_arg(4))
            .call(memory_to_string);
        function.finish(self)
    }

    /// `_lift(T)(addr) -> T` for a `Result`.
    fn function_lift_result_at(&mut self, ok: &Arc<Type>, error: &Arc<Type>) -> FunctionId {
        let result_type = type_::result(ok.clone(), error.clone());
        let name: EcoString = format!("_lift({})", self.type_pretty_name(&result_type)).into();
        self.function_once(&name, |s| {
            s.code_lift_result_at(&name, &result_type, ok, error)
        })
    }

    fn code_lift_result_at(
        &mut self,
        name: &str,
        result_type: &Arc<Type>,
        ok: &Arc<Type>,
        error: &Arc<Type>,
    ) -> FunctionId {
        let result_vt = self.val_type(result_type);
        let ok_fn = self.function_constructor_named("Ok", result_type);
        let error_fn = self.function_constructor_named("Error", result_type);
        let lift_ok = self.lift_item(ok);
        let lift_error = self.lift_item(error);
        // params
        let addr = self.wasm_local(ValType::I32);
        // locals
        let payload = self.wasm_local(ValType::I32);
        let mut function = Function::new(self, name, &[addr], &[result_vt]);
        #[rustfmt::skip]
        let _ = function
            .extend_instructions(self)
            .local_get(addr)
            .i32_const(8)
            .i32_add()
            .local_set(payload)
            .local_get(addr)
            .i32_load(mem_arg(0))
            .i32_eqz()
            .if_else(
                result_vt,
                |then_s| {
                    lift_ok(then_s, payload);
                    let _ = then_s.call(ok_fn);
                },
                |else_s| {
                    lift_error(else_s, payload);
                    let _ = else_s.call(error_fn);
                },
            );
        function.finish(self)
    }

    /// Code that pushes the value of type `type_` laid out at the address in
    /// a local.
    fn lift_item(
        &mut self,
        type_: &Arc<Type>,
    ) -> impl Fn(&mut Instructions<'_, '_>, LocalId) + use<> {
        let abi_ = abi_expect(type_);
        let lift = self.lift_function(&abi_);
        let from_machine = self.conversion_from(MachineInt::I64, self.base.program_int);
        move |s: &mut Instructions<'_, '_>, addr: LocalId| {
            let _ = match &abi_ {
                Abi::Int => {
                    let _ = s.local_get(addr).i64_load(mem_arg(0));
                    let _ = s.convert_int(from_machine);
                    s
                }
                Abi::Float => s.local_get(addr).f64_load(mem_arg(0)).f64_to_float(),
                Abi::Nil => s.nil_const(),
                Abi::String | Abi::Result(_, _) => {
                    s.local_get(addr).call(lift.expect("lift function"))
                }
                Abi::Number(_) => panic!("a wasm number to cross only by itself"),
            };
        }
    }
}
