// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The constants of the modules: the ones that wasm can create are the initial
//! values of their globals, and the start function creates the others.

use super::*;

pub(super) enum WasmConst {
    /// The value of another global: the one of a string or of a bit array,
    /// which the start function creates, or the one of another constant.
    Global { dest: GlobalId, src: GlobalId },
    Constant {
        global_id: GlobalId,
        /// The module of the constant.
        module: EcoString,
        value: Box<TypedConstant>,
    },
}

impl<'a> Generator<'a> {
    pub(super) fn register_constants(&mut self) {
        for module_constant in &self.program.module.definitions.constants {
            // A generic constant is specialized by each use, see
            // `push_constant_as`.
            if is_generic_type(&module_constant.type_) {
                continue;
            }
            // A constant that names a function of another target, see
            // `generate_functions`.
            if !module_constant
                .implementations
                .supports(Target::WebAssembly)
            {
                continue;
            }
            let module = self.program.module.name.clone();
            let _ = self.module_constant(&module, module_constant);
        }
    }

    /// Whether a constant with the value `literal` has a global. The value of
    /// a generic one is made in each use, specialized to its type.
    fn has_global(literal: &TypedConstant) -> bool {
        !is_generic_type(&literal.type_())
    }

    /// The global of the constant `name` of the module `module`, which is not
    /// generic, see `has_global`.
    fn constant_global(&mut self, module: &EcoString, name: &EcoString) -> GlobalId {
        let constant = self
            .program
            .module_named(module)
            .definitions
            .constants
            .iter()
            .find(|constant| constant.name == *name)
            .unwrap_or_else(|| panic!("the constant {name} should be in the module {module}"));
        self.module_constant(module, constant)
    }

    /// The global of the constant `module_constant` of the module `module`,
    /// created on first use. Only the constants of the main module are
    /// exported.
    fn module_constant(
        &mut self,
        module: &EcoString,
        module_constant: &TypedModuleConstant,
    ) -> GlobalId {
        let key = (module.clone(), module_constant.name.clone());
        if let Some(global) = self.constants.get(&key) {
            return *global;
        }
        // The start function sets the globals in the order they are created,
        // so the ones this constant reads come first.
        for (module, name) in constants_used(&module_constant.value) {
            let _ = self.constant_global(&module, &name);
        }
        let global = self.in_function(FunctionContext::outside(module), |s| {
            s.create_constant(module_constant)
        });
        let name = &module_constant.name;
        if *module == self.program.module.name && module_constant.publicity.is_public() {
            self.export_public(name, global);
        }
        let previous = self.constants.insert(key, global);
        assert!(
            previous.is_none(),
            "the constant {module}.{name} has two globals"
        );
        global
    }

    /// Creates the global of the constant `module_constant`, and what the
    /// start function does to give it its value.
    fn create_constant(&mut self, module_constant: &TypedModuleConstant) -> GlobalId {
        if let Constant::Var {
            constructor: Some(constructor),
            ..
        } = &*module_constant.value
            && let ValueConstructorVariant::ModuleConstant { literal, .. } = &constructor.variant
            && !Self::has_global(literal)
        {
            // A constant that names a generic one has the value of its literal,
            // specialized to its type.
            let literal = Monomorphizer::with_bound(&literal.type_(), &module_constant.type_)
                .constant(literal);
            return self.create_constant(&TypedModuleConstant {
                value: Box::new(literal),
                ..module_constant.clone()
            });
        }

        let const_name = &module_constant.name;
        let type_ = &module_constant.type_;
        if type_.fn_types().is_some() {
            return self.closure_constant(module_constant);
        }

        match &*module_constant.value {
            Constant::Int { int_value, .. } => {
                let value = self.int_const_expr(int_value);
                self.add_global(const_name, self.context_int().val_type(), value, false)
            }
            Constant::Float { value, .. } => self.add_global(
                const_name,
                self.base.float.val_type(),
                self.base.float.float_const(value),
                false,
            ),
            Constant::String { value, .. } => {
                let dest = self.add_const_at_start(const_name, self.base.string.val_type());
                let src = self.string_global(value);
                self.consts.push(WasmConst::Global { dest, src });
                dest
            }
            Constant::Tuple { .. } | Constant::List { .. } => {
                self.add_evaluated_const(module_constant)
            }
            Constant::Record {
                type_,
                name,
                record_constructor,
                ..
            } => {
                let name = record_constant_name(name, record_constructor.as_deref());
                self.record_constant(module_constant, type_, name)
            }
            Constant::Var {
                type_, constructor, ..
            } => {
                let Some(ValueConstructorVariant::ModuleConstant {
                    module,
                    name: constant_name,
                    ..
                }) = constructor
                    .as_deref()
                    .map(|constructor| &constructor.variant)
                else {
                    panic!("the constant {const_name} should name a constant")
                };
                let val_type = self.val_type(type_);
                let dest = self.add_const_at_start(const_name, val_type);
                let src = self.constant_global(module, constant_name);
                self.consts.push(WasmConst::Global { dest, src });
                dest
            }
            Constant::BitArray { segments, .. } => {
                let val_type = self.val_type(type_);
                // A literal one is the global of its bits, and any other one
                // is created by the start function.
                match LiteralBits::of_literal(segments, self.base.float) {
                    Some(bits) => {
                        let dest = self.add_const_at_start(const_name, val_type);
                        let src = self.bit_array_global(bits);
                        self.consts.push(WasmConst::Global { dest, src });
                        dest
                    }
                    None => self.add_evaluated_const(module_constant),
                }
            }
            Constant::RecordUpdate { .. } => {
                panic!("record update constants should not reach code generation")
            }
            Constant::BinaryOperator { operator, .. } => {
                if *operator != BinOp::Concatenate {
                    unreachable!("invalid constant binop made it to code generation");
                }
                self.add_evaluated_const(module_constant)
            }
            Constant::Todo { .. } => {
                panic!("todo constants should not reach code generation")
            }
            Constant::Invalid { .. } => {
                panic!("invalid constants should not reach code generation")
            }
        }
    }

    /// The global of the constant `module_constant` whose value is a function: the
    /// one of its closure.
    fn closure_constant(&mut self, module_constant: &TypedModuleConstant) -> GlobalId {
        let type_ = &module_constant.type_;
        let function = self
            .constant_function(&module_constant.value, type_)
            .expect("function constant to name a function");
        self.closure_of(function, type_)
    }

    /// The global of `module_constant`, whose value is the constructor `name`
    /// of `type_`. Wasm creates an enum and a null variant, and the start
    /// function the struct of any other one, as it does in another value.
    fn record_constant(
        &mut self,
        module_constant: &TypedModuleConstant,
        type_: &Arc<Type>,
        name: &EcoString,
    ) -> GlobalId {
        let const_name = &module_constant.name;
        if let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) {
            let value = Self::enum_value_index(&values, name);
            let value = ConstExpr::Value(Value::I32(value as i32));
            return self.add_global(const_name, ValType::I32, value, false);
        }
        let index = self.constructor_index(type_, name);
        let (value, record) = self.constructed_value(type_, index);
        match value {
            ConstructedValue::Null => self.add_global(
                const_name,
                val_type_ref_nullable(record.type_id),
                const_expr_ref_null(record.type_id),
                false,
            ),
            ConstructedValue::Struct { .. } => self.add_evaluated_const(module_constant),
        }
    }

    pub(super) fn push_constant(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        const_: &TypedConstant,
    ) {
        match const_ {
            Constant::Int { int_value, .. } => {
                self.push_int(instructions, int_value);
            }
            Constant::Float { value, .. } => {
                let _ = instructions.float_const(value);
            }
            Constant::String { value, .. } => {
                let global = self.string_global(value);
                let _ = instructions.global_as_non_null(global);
            }
            Constant::List {
                elements,
                type_,
                tail,
                ..
            } => {
                let tail = tail.as_deref();
                self.push_list(
                    instructions,
                    type_,
                    elements,
                    tail,
                    |s, instructions, value| {
                        let _ = instructions.constant(s, scope, value);
                    },
                );
            }
            Constant::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| self.constant_type(e)).collect_vec();
                let record = self.tuple_record(types);
                let _ = instructions
                    .constants(self, scope, record.stored(elements))
                    .struct_new(record.type_id);
            }
            Constant::Record {
                name,
                arguments,
                type_,
                record_constructor,
                ..
            } => {
                let name = record_constant_name(name, record_constructor.as_deref());
                if let Some(function) = self.constant_function(const_, type_) {
                    self.push_closure_of(instructions, function, type_);
                } else if let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) {
                    let value = Self::enum_value_index(&values, name);
                    let _ = instructions.i32_const(value as i32);
                } else {
                    let id = self.function_constructor_named(name, type_);
                    let _ = instructions
                        .constants(
                            self,
                            scope,
                            arguments.iter().flatten().map(|arg| &arg.value),
                        )
                        .call(id);
                }
            }
            Constant::Var {
                name,
                type_,
                constructor,
                ..
            } => {
                if let Some(function) = self.constant_function(const_, type_) {
                    self.push_closure_of(instructions, function, type_);
                    return;
                }
                match constructor
                    .as_deref()
                    .map(|constructor| &constructor.variant)
                {
                    // In a guard, a variable of its clause or of the function.
                    Some(ValueConstructorVariant::LocalVariable { location, .. }) => {
                        self.push_local_variable(instructions, scope, name, *location);
                    }
                    Some(ValueConstructorVariant::ModuleConstant {
                        literal,
                        module,
                        name: constant_name,
                        ..
                    }) => {
                        self.push_module_constant(
                            instructions,
                            constant_name,
                            module,
                            literal,
                            type_,
                        );
                    }
                    Some(
                        ValueConstructorVariant::ModuleFn { .. }
                        | ValueConstructorVariant::Record { .. },
                    )
                    | None => panic!("{name} should be a constant or a local variable"),
                }
            }
            Constant::BitArray { segments, .. } => {
                self.constant_bit_array(instructions, scope, segments);
            }
            Constant::RecordUpdate { .. } => {
                panic!("record update constants should not reach code generation")
            }
            Constant::BinaryOperator {
                operator,
                left,
                right,
                ..
            } => {
                if *operator != BinOp::Concatenate {
                    unreachable!("invalid constant binop made it to code generation");
                }
                let concat = self.function_string_concat();
                let _ = instructions
                    .constant(self, scope, left)
                    .constant(self, scope, right)
                    .call(concat);
            }
            Constant::Todo { .. } => {
                panic!("todo constants should not reach code generation")
            }
            Constant::Invalid { .. } => {
                panic!("invalid constants should not reach code generation")
            }
        }
    }

    /// The function that the constant `constant` names, with type `type_`. A
    /// function constant is an alias of the function, so a generic one is
    /// specialized by each use.
    fn constant_function(
        &mut self,
        constant: &TypedConstant,
        type_: &Arc<Type>,
    ) -> Option<FunctionId> {
        let _ = type_.fn_types()?;
        let target = constant_target(constant)?;
        Some(self.function_static_target(target, type_))
    }

    /// Pushes the value of the constant `name` of the module `module`, whose
    /// value is `literal`, used with type `type_`: the global of the constant
    /// when it has one, and its value otherwise, see `has_global`.
    pub(super) fn push_module_constant(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        name: &EcoString,
        module: &EcoString,
        literal: &TypedConstant,
        type_: &Arc<Type>,
    ) {
        if !Self::has_global(literal) {
            return self.push_constant_as(instructions, literal, type_);
        }
        let global = self.constant_global(module, name);
        let _ = if self.is_ref_non_null(type_) {
            instructions.global_as_non_null(global)
        } else {
            instructions.global_get(global)
        };
    }

    /// Pushes the value of the constant `constant` used with type `type_`. A
    /// generic constant is specialized to the type of each use.
    pub(super) fn push_constant_as(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        constant: &TypedConstant,
        type_: &Arc<Type>,
    ) {
        if is_generic_type(&constant.type_()) {
            let constant = Monomorphizer::with_bound(&constant.type_(), type_).constant(constant);
            self.push_constant(instructions, &Scope::default(), &constant);
        } else {
            self.push_constant(instructions, &Scope::default(), constant);
        }
    }

    /// The global of a constant of type `val_type` whose value is set by the
    /// start function, see `WasmConst`.
    fn add_const_at_start(&mut self, name: &EcoString, val_type: ValType) -> GlobalId {
        let (zero, val_type) = const_expr_zero(val_type);
        self.add_global(name, val_type, zero, true)
    }

    /// The global of `module_constant`, whose value the start function evaluates.
    fn add_evaluated_const(&mut self, module_constant: &TypedModuleConstant) -> GlobalId {
        let val_type = self.val_type(&module_constant.type_);
        let global_id = self.add_const_at_start(&module_constant.name, val_type);
        self.consts.push(WasmConst::Constant {
            global_id,
            module: self.context.module.clone(),
            value: module_constant.value.clone(),
        });
        global_id
    }

    pub(super) fn add_global(
        &mut self,
        name: &str,
        val_type: ValType,
        expr: ConstExpr,
        mutable: bool,
    ) -> GlobalId {
        let global = self
            .wasm_module
            .globals
            .add_local(val_type, mutable, false, expr);
        self.wasm_module.globals.get_mut(global).name = Some(name.to_string());
        global
    }

    /// Creates the constants of the module. It is generated before the start
    /// function, which creates the strings and the literal bit arrays and then
    /// calls it, because the
    /// values it constructs may generate functions that use new strings (see
    /// `function_generated_when_constructed`).
    pub(super) fn code_constants(&mut self) -> FunctionId {
        let mut function = Function::new(self, "$constants", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        // A value with a function in it generates the function, which can be the
        // first one to use another constant. Only the function reads it, as
        // `constants_used` gives the ones that a value reads, so it can come
        // after.
        while !self.consts.is_empty() {
            for const_ in std::mem::take(&mut self.consts) {
                match const_ {
                    WasmConst::Global { dest, src } => {
                        let _ = instructions.global_get(src).global_set(dest);
                    }
                    WasmConst::Constant {
                        global_id,
                        module,
                        value,
                    } => {
                        self.in_function(FunctionContext::outside(&module), |s| {
                            let _ = instructions.constant(s, &Scope::default(), &value);
                        });
                        let _ = instructions.global_set(global_id);
                    }
                }
            }
        }
        function.finish(self)
    }
}

/// The constants with a global that the value of `constant` reads, by module and
/// name, see `has_global`.
fn constants_used(constant: &TypedConstant) -> Vec<(EcoString, EcoString)> {
    let mut used = ConstantsUsed(Vec::new());
    used.visit_typed_constant(constant);
    used.0
}

struct ConstantsUsed(Vec<(EcoString, EcoString)>);

impl<'ast> Visit<'ast> for ConstantsUsed {
    fn visit_typed_constant_var(
        &mut self,
        _location: &'ast SrcSpan,
        _module: &'ast Option<(EcoString, SrcSpan)>,
        _name: &'ast EcoString,
        constructor: &'ast Option<Box<ValueConstructor>>,
        _type_: &'ast Arc<Type>,
    ) {
        if let Some(ValueConstructorVariant::ModuleConstant {
            literal,
            module,
            name,
            ..
        }) = constructor
            .as_deref()
            .map(|constructor| &constructor.variant)
        {
            if Generator::has_global(literal) {
                self.0.push((module.clone(), name.clone()));
            } else {
                // Its value is written in the one of `constant`.
                self.visit_typed_constant(literal);
            }
        }
    }

    // The visitor of the compiler does not enter the segments of a bit array.
    fn visit_typed_constant_bit_array(
        &mut self,
        _location: &'ast SrcSpan,
        segments: &'ast [TypedConstantBitArraySegment],
    ) {
        for segment in segments {
            self.visit_typed_constant(&segment.value);
            if let Some(size) = segment.size() {
                self.visit_typed_constant(size);
            }
        }
    }
}

/// The zero of `val_type`, `null` for a reference, with the type of a global
/// that can hold it.
fn const_expr_zero(val_type: ValType) -> (ConstExpr, ValType) {
    let value = match val_type {
        ValType::I32 => Value::I32(0),
        ValType::I64 => Value::I64(0),
        ValType::F32 => Value::F32(0.0),
        ValType::F64 => Value::F64(0.0),
        ValType::V128 => Value::V128(0),
        ValType::Ref(ref_type) => {
            let ref_type = RefType {
                nullable: true,
                ..ref_type
            };
            return (ConstExpr::RefNull(ref_type), ValType::Ref(ref_type));
        }
    };
    (ConstExpr::Value(value), val_type)
}

pub(super) fn const_expr_ref_null(type_id: TypeId) -> ConstExpr {
    ConstExpr::RefNull(ref_type_nullable(type_id))
}

/// The name of the constructor of the record constant written as `name`.
pub(super) fn record_constant_name<'a>(
    name: &'a EcoString,
    record_constructor: Option<&'a ValueConstructor>,
) -> &'a EcoString {
    record_constructor.map_or(name, |constructor| constructor_name(name, constructor))
}
