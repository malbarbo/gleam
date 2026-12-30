// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The two `Int`s: the one of the program, which the configuration chooses,
//! and the machine one, a wasm number, of the runtime and of the code of the
//! compiler. They can be the same.
//!
//! The `Int` of the prelude is always the one of the program. In the modules
//! of the runtime `Int` is the machine one, and `Integer`, a type of
//! `builtins/base`, is the one of the program: `RuntimeInts` replaces both in
//! the types of the runtime, once in each definition of a type and in the code
//! of each function that is generated. A type that a use puts in place of a
//! type variable is not replaced, so the keys of a `Dict(Int, a)` of the
//! program are its `Int`s, and their hashes, machine ones.
//!
//! A builtin that a program calls with an `Int`, or that gives it one, is
//! called through an adapter, which converts them.

use itertools::Either;

use super::*;

/// The module and the name of the machine `Int`, when it is not the one of
/// the program. No module of a program has this name, as `@` is not valid in
/// one.
const MACHINE_MODULE: &str = "gleam@webassembly";
const MACHINE_NAME: &str = "Int";

/// The type of the runtime that is the `Int` of the program.
const INTEGER: (&str, &str) = (runtime::BASE_MODULE, "Integer");

/// The replacement of the types of `Int` in the code of the runtime.
#[derive(Clone)]
pub(super) struct RuntimeInts {
    machine: Arc<Type>,
}

impl RuntimeInts {
    /// The type that `type_`, written in the runtime, is, when it is one of the
    /// `Int`s.
    pub(super) fn replaced(&self, type_: &Type) -> Option<Arc<Type>> {
        let Type::Named { module, name, .. } = type_ else {
            return None;
        };
        if module == PRELUDE_MODULE_NAME && name == "Int" {
            Some(self.machine.clone())
        } else if (module.as_str(), name.as_str()) == INTEGER {
            Some(type_::int())
        } else {
            None
        }
    }

    /// `type_`, written in the runtime, with its `Int`s replaced at any depth.
    /// Its type variables are left open.
    pub(super) fn type_(&self, type_: &Arc<Type>) -> Arc<Type> {
        if let Some(replaced) = self.replaced(type_) {
            return replaced;
        }
        let types = |types: &[Arc<Type>]| types.iter().map(|type_| self.type_(type_)).collect();
        Arc::new(match type_.as_ref() {
            Type::Var { type_: var } => {
                return match &*var.borrow() {
                    TypeVar::Link { type_ } => self.type_(type_),
                    TypeVar::Unbound { .. } | TypeVar::Generic { .. } => type_.clone(),
                };
            }
            Type::Tuple { elements } => Type::Tuple {
                elements: types(elements),
            },
            Type::Fn { arguments, return_ } => Type::Fn {
                arguments: types(arguments),
                return_: self.type_(return_),
            },
            Type::Named {
                publicity,
                package,
                module,
                name,
                arguments,
                inferred_variant,
            } => Type::Named {
                publicity: *publicity,
                package: package.clone(),
                module: module.clone(),
                name: name.clone(),
                arguments: types(arguments),
                inferred_variant: *inferred_variant,
            },
        })
    }

    /// `custom_type`, a definition of the runtime, with its `Int`s replaced.
    pub(super) fn custom_type(&self, custom_type: &TypedCustomType) -> TypedCustomType {
        let mut custom_type = custom_type.clone();
        for constructor in &mut custom_type.constructors {
            for argument in &mut constructor.arguments {
                argument.type_ = self.type_(&argument.type_);
            }
        }
        custom_type
    }
}

/// Whether `type_` is the `Integer` of the runtime.
pub(super) fn is_integer(type_: &Arc<Type>) -> bool {
    type_
        .named_type_name()
        .is_some_and(|(module, name)| (module.as_str(), name.as_str()) == INTEGER)
}

/// The type of `function` of the runtime as a program declares it, where a
/// param or a result that is an `Int` is converted by the adapter, and one
/// inside another type has to be the one of the program.
pub(super) fn declared_type(ints: &RuntimeInts, function: &TypedFunction) -> Arc<Type> {
    let declared = |type_: &Arc<Type>| {
        if type_.is_int() {
            type_.clone()
        } else {
            ints.type_(type_)
        }
    };
    type_::fn_(
        function_params_types(function)
            .iter()
            .map(declared)
            .collect(),
        declared(&function.return_type),
    )
}

/// How a value of a param or of the result of a builtin crosses an adapter.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Crossing {
    /// As it is.
    Same,
    /// It is an `Int` of the program on one side and a machine one on the
    /// other.
    Int,
    /// The same, where the param takes the low bits of an `Int` of any size.
    LowBits,
}

impl Generator<'_> {
    /// Whether the machine `Int` is not the one of the program.
    pub(super) fn has_two_ints(&self) -> bool {
        ProgramInt::Machine(self.base.int) != self.base.program_int
    }

    /// The type of the machine `Int`.
    pub(super) fn machine_int(&self) -> Arc<Type> {
        if self.has_two_ints() {
            type_::named("", MACHINE_MODULE, MACHINE_NAME, Publicity::Public, vec![])
        } else {
            type_::int()
        }
    }

    /// Registers the machine `Int`, when it is a type of its own.
    pub(super) fn register_machine_int(&mut self) {
        if self.has_two_ints() {
            let number = WasmExternal::Number(self.base.int.number());
            self.types.insert(
                MACHINE_MODULE.into(),
                MACHINE_NAME.into(),
                CustomType::External(number),
            );
        }
    }

    pub(super) fn runtime_ints(&self) -> RuntimeInts {
        RuntimeInts {
            machine: self.machine_int(),
        }
    }

    /// The replacement of the `Int`s in the code of `module`, when it is of the
    /// runtime.
    pub(super) fn module_ints(&self, module: &EcoString) -> Option<RuntimeInts> {
        self.program.is_runtime(module).then(|| self.runtime_ints())
    }

    /// The `Int` of the code that is being generated. A literal, an operator
    /// and a pattern of `Int` have no type to replace, so they ask for it.
    pub(super) fn context_int(&self) -> ProgramInt {
        self.module_int(&self.context.module)
    }

    /// The `Int` of the code of `module`.
    pub(super) fn module_int(&self, module: &EcoString) -> ProgramInt {
        if self.program.is_runtime(module) {
            ProgramInt::Machine(self.base.int)
        } else {
            self.base.program_int
        }
    }

    /// The type of `context_int`.
    fn context_int_type(&self) -> Arc<Type> {
        if self.in_runtime() {
            self.machine_int()
        } else {
            type_::int()
        }
    }

    /// The type of the values that `pattern` matches, in the code that is being
    /// generated.
    pub(super) fn pattern_type(&self, pattern: &TypedPattern) -> Arc<Type> {
        match pattern {
            Pattern::Int { .. } | Pattern::BitArraySize(_) => self.context_int_type(),
            Pattern::Assign { pattern, .. } => self.pattern_type(pattern),
            Pattern::Tuple { elements, .. } => {
                type_::tuple(elements.iter().map(|e| self.pattern_type(e)).collect())
            }
            Pattern::Float { .. }
            | Pattern::String { .. }
            | Pattern::BitArray { .. }
            | Pattern::StringPrefix { .. }
            | Pattern::Variable { .. }
            | Pattern::List { .. }
            | Pattern::Constructor { .. }
            | Pattern::Discard { .. }
            | Pattern::Invalid { .. } => pattern.type_(),
        }
    }

    /// The type of the value of `constant`, in the code that is being generated.
    pub(super) fn constant_type(&self, constant: &TypedConstant) -> Arc<Type> {
        if let Constant::Int { .. } = constant {
            self.context_int_type()
        } else {
            constant.type_()
        }
    }

    /// The type of the value of `guard`, in the code that is being generated.
    pub(super) fn guard_type(&self, guard: &TypedClauseGuard) -> Arc<Type> {
        match guard {
            ClauseGuard::Constant(constant) => self.constant_type(constant),
            ClauseGuard::Block { value, .. } => self.guard_type(value),
            ClauseGuard::BinaryOperator { .. } => {
                let type_ = guard.type_();
                if type_.is_int() {
                    self.context_int_type()
                } else {
                    type_
                }
            }
            ClauseGuard::Var { .. }
            | ClauseGuard::Not { .. }
            | ClauseGuard::TupleIndex { .. }
            | ClauseGuard::FieldAccess { .. }
            | ClauseGuard::ModuleSelect { .. }
            | ClauseGuard::Invalid { .. } => guard.type_(),
        }
    }

    /// `[int] -> [machine Int]`: the nearest one to an `Int` of any size.
    pub(super) fn int_to_machine(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        int: ProgramInt,
    ) {
        match int {
            ProgramInt::Machine(int) => convert(instructions, int, self.base.int),
            ProgramInt::Big => {
                let saturated = self.function_integer_saturated();
                let _ = instructions.call(saturated);
            }
        }
    }

    /// `[machine Int] -> [int]`: the low bits of a wider one.
    pub(super) fn machine_to_int(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        int: ProgramInt,
    ) {
        match int {
            ProgramInt::Machine(int) => convert(instructions, self.base.int, int),
            ProgramInt::Big => {
                let from_machine = self.function_integer_from_machine();
                let _ = instructions.call(from_machine);
            }
        }
    }

    /// Code of `[Int] -> [i64]` for the `Int` of the program, the nearest one.
    pub(super) fn program_int_to_i64(
        &mut self,
    ) -> impl Fn(&mut Instructions<'_, '_>) + Copy + use<> {
        let conversion = match self.base.program_int {
            ProgramInt::Machine(int) => Either::Left(int),
            ProgramInt::Big => Either::Right(self.function_integer_saturated()),
        };
        move |instructions: &mut Instructions<'_, '_>| match conversion {
            Either::Left(int) => convert(instructions, int, MachineInt::I64),
            Either::Right(function) => {
                let _ = instructions.call(function);
            }
        }
    }

    /// Code of `[i64] -> [Int]` for the `Int` of the program, with the low bits
    /// of a wider one.
    pub(super) fn i64_to_program_int(
        &mut self,
    ) -> impl Fn(&mut Instructions<'_, '_>) + Copy + use<> {
        let conversion = match self.base.program_int {
            ProgramInt::Machine(int) => Either::Left(int),
            ProgramInt::Big => Either::Right(self.function_integer_from_machine()),
        };
        move |instructions: &mut Instructions<'_, '_>| match conversion {
            Either::Left(int) => convert(instructions, MachineInt::I64, int),
            Either::Right(function) => {
                let _ = instructions.call(function);
            }
        }
    }

    /// The function of the runtime `name` of `module`, that a program declares
    /// with type `type_`, whose external types are not represented.
    pub(super) fn function_runtime_declared(
        &mut self,
        module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let function = self.program.function(module, name);
        let (params, return_) = type_.fn_types().expect("an external function");
        let crossings = self.crossings(
            |_| Crossing::Int,
            function_params_types(function).iter().map(|p| p.is_int()),
            function.return_type.is_int(),
        );
        let Some((param_crossings, result)) = crossings else {
            return self.function_runtime_external(module, name, type_);
        };
        let machine = |type_: &Arc<Type>, crossing| match crossing {
            Crossing::Same => type_.clone(),
            Crossing::Int | Crossing::LowBits => self.machine_int(),
        };
        let machine_type = type_::fn_(
            params
                .iter()
                .zip_eq(&param_crossings)
                .map(|(param, crossing)| machine(param, *crossing))
                .collect(),
            machine(&return_, result),
        );
        let base_name = ecow::eco_format!("{name}@adapter");
        let adapter = instance_name(&base_name, function, &self.represent(type_));
        self.function_once(&adapter, |s| {
            let callee = s.function_runtime_external(module, name, &machine_type);
            let params = s.val_types(params);
            let return_ = s.val_type(&return_);
            s.code_adapter(&adapter, callee, &params, return_, &param_crossings, result)
        })
    }

    /// The function of `builtin`, which is not an operation of `Int`, that a
    /// program declares.
    pub(super) fn function_builtin_declared(&mut self, builtin: CompilerBuiltin) -> FunctionId {
        let (params, return_) = builtin.type_();
        let crossing = |param| {
            if builtin.takes_low_bits(param) {
                Crossing::LowBits
            } else {
                Crossing::Int
            }
        };
        let is_int = params.iter().map(BuiltinType::is_int);
        let crossings = self.crossings(crossing, is_int, return_.is_int());
        let Some((param_crossings, result)) = crossings else {
            return self.function_compiler_builtin(builtin);
        };
        let adapter = ecow::eco_format!("{}@adapter", builtin.name());
        self.function_once(&adapter, |s| {
            let callee = s.function_compiler_builtin(builtin);
            let program_int = s.base.program_int;
            let params = params
                .iter()
                .map(|param| s.builtin_val_type(param, program_int))
                .collect_vec();
            let return_ = s.builtin_val_type(&return_, program_int);
            s.code_adapter(&adapter, callee, &params, return_, &param_crossings, result)
        })
    }

    /// How the params and the result of a builtin cross, given which ones are
    /// a machine `Int`, and how the param at an index that is one crosses. None
    /// when all of them cross as they are.
    fn crossings(
        &self,
        crossing: impl Fn(usize) -> Crossing,
        params: impl Iterator<Item = bool>,
        result: bool,
    ) -> Option<(Vec<Crossing>, Crossing)> {
        if !self.has_two_ints() {
            return None;
        }
        let params = params
            .enumerate()
            .map(|(index, is_int)| {
                if is_int {
                    crossing(index)
                } else {
                    Crossing::Same
                }
            })
            .collect_vec();
        let result = if result {
            Crossing::Int
        } else {
            Crossing::Same
        };
        let converts = |crossing: &Crossing| *crossing != Crossing::Same;
        (converts(&result) || params.iter().any(converts)).then_some((params, result))
    }

    /// The adapter `name`, with the params `params` and the result `return_`,
    /// that calls `callee`, whose `Int`s are machine ones.
    fn code_adapter(
        &mut self,
        name: &str,
        callee: FunctionId,
        params: &[ValType],
        return_: ValType,
        param_crossings: &[Crossing],
        result: Crossing,
    ) -> FunctionId {
        let int = self.base.program_int;
        let params = self.wasm_locals(params);
        let mut function = Function::new(self, name, &params, &[return_]);
        let mut instructions = function.extend_instructions(self);
        for (param, crossing) in params.iter().zip_eq(param_crossings) {
            let _ = instructions.local_get(*param);
            match (crossing, int) {
                (Crossing::Same, _) => {}
                (Crossing::LowBits, ProgramInt::Big) => {
                    let low_bits = self.function_integer_low_bits();
                    let _ = instructions.call(low_bits);
                }
                (Crossing::Int | Crossing::LowBits, _) => {
                    self.int_to_machine(&mut instructions, int);
                }
            }
        }
        let _ = instructions.call(callee);
        if result == Crossing::Int {
            self.machine_to_int(&mut instructions, int);
        }
        function.finish(self)
    }
}

fn convert(instructions: &mut Instructions<'_, '_>, from: MachineInt, to: MachineInt) {
    let mut from = instructions.with_int(from);
    let _ = match to {
        MachineInt::I32 => from.int_to_i32(),
        MachineInt::I64 => from.int_to_i64(),
    };
}
