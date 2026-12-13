// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The constants of the modules: the ones that wasm can create are the initial
//! values of their globals, and the start function creates the others.

use super::*;

#[derive(Clone)]
pub(super) enum WasmConst {
    /// The value of another global: the one of a string or of a bit array,
    /// which the start function creates, or the one of another constant.
    Global { dest: GlobalId, src: GlobalId },
    Constant {
        global_index: GlobalId,
        value: Box<TypedConstant>,
    },
    Struct {
        global_index: GlobalId,
        type_index: TypeId,
        tag: Option<i32>,
        elements: Vec<TypedConstant>,
    },
}

impl<'a> Generator<'a> {
    pub(super) fn constants(&mut self) {
        for module_constant in &self.program.module.definitions.constants {
            // A generic constant is specialized by each use, see
            // `constant_value`.
            if is_generic_type(&module_constant.type_) {
                continue;
            }
            // A constant that names a function of another target, see
            // `functions`.
            if !module_constant
                .implementations
                .supports(Target::WebAssembly)
            {
                continue;
            }
            let _ = self.module_constant(module_constant);
        }
    }

    /// The global of the constant `name` of the main module.
    fn constant_global(&mut self, name: &EcoString) -> GlobalId {
        let constant = self
            .program
            .module
            .definitions
            .constants
            .iter()
            .find(|constant| constant.name == *name)
            .unwrap_or_else(|| panic!("the constant {name} should be in the main module"));
        self.module_constant(constant)
    }

    /// The global of the constant `module_constant` of the main module,
    /// created on first use.
    fn module_constant(&mut self, module_constant: &TypedModuleConstant) -> GlobalId {
        if let Some(global) = self.constants.get(&module_constant.name) {
            return *global;
        }
        if let Constant::Var {
            constructor: Some(constructor),
            ..
        } = &*module_constant.value
            && let ValueConstructorVariant::ModuleConstant {
                literal, module, ..
            } = &constructor.variant
            && (*module != self.program.module.name || is_generic_type(&literal.type_()))
        {
            // A constant that names a constant of another module, or a generic
            // one, has the value of its literal, specialized to its type.
            let literal = if is_generic_type(&literal.type_()) {
                Monomorphizer::with_bound(&literal.type_(), &module_constant.type_)
                    .constant(literal)
            } else {
                literal.clone()
            };
            return self.module_constant(&TypedModuleConstant {
                value: Box::new(literal),
                ..module_constant.clone()
            });
        }

        let const_name = &module_constant.name;
        let export = module_constant.publicity.is_public();

        let type_ = &module_constant.type_;
        if type_.fn_types().is_some() {
            // A function constant names the global of the closure.
            let function = self
                .constant_function(&module_constant.value, type_)
                .expect("function constant to name a function");
            let global = self.closure_of(function, type_);
            if export {
                let _ = self.wasm_module.exports.add(const_name, global);
            }
            self.register_constant(const_name, global);
            return global;
        }

        match &*module_constant.value {
            Constant::Int { int_value, .. } => self.add_const(
                const_name,
                self.repr.int.val_type(),
                self.repr.int.int_const(int_value),
                export,
                false,
            ),
            Constant::Float { value, .. } => self.add_const(
                const_name,
                self.repr.float.val_type(),
                self.repr.float.float_const(value),
                export,
                false,
            ),
            Constant::String { value, .. } => {
                let id = self.add_const(
                    const_name,
                    self.repr.string.val_type_nullable(),
                    self.repr.string.null_const(),
                    export,
                    true,
                );
                let src = self.string_index(value);
                self.consts.push(WasmConst::Global { dest: id, src });
                id
            }
            Constant::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let field_indices = self.field_indices(&types);
                let type_index = self.tuple_type_index(types);
                let val_type = self.val_type_ref_nullable(type_index);
                let id = self.add_const(
                    const_name,
                    val_type,
                    const_expr_ref_null(type_index),
                    export,
                    true,
                );
                self.consts.push(WasmConst::Struct {
                    global_index: id,
                    type_index,
                    tag: None,
                    elements: elements
                        .iter()
                        .zip(field_indices)
                        .filter(|(_, field)| field.is_some())
                        .map(|(element, _)| element.clone())
                        .collect(),
                });
                id
            }
            Constant::List { type_, .. } => {
                let (custom_type, _) = self.custom_type_expect(type_);
                let CustomType::Union { custom_type, .. } = custom_type else {
                    panic!("list type should be a union")
                };
                let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                let val_type = self.val_type_ref_nullable(supertype_index);
                let id = self.add_const(
                    const_name,
                    val_type,
                    const_expr_ref_null(supertype_index),
                    export,
                    true,
                );
                self.consts.push(WasmConst::Constant {
                    global_index: id,
                    value: Box::new(module_constant.value.as_ref().clone()),
                });
                id
            }
            Constant::Record {
                type_,
                arguments,
                name,
                record_constructor,
                ..
            } => {
                let name = record_constant_name(name, record_constructor);
                let (custom_type, args) = self.custom_type_expect(type_);
                match custom_type {
                    CustomType::Enum { values } => {
                        assert!(arguments.as_ref().is_none_or(Vec::is_empty));
                        let value = Self::enum_value_index(&values, name);
                        self.add_const(
                            const_name,
                            ValType::I32,
                            ConstExpr::Value(Value::I32(value as i32)),
                            export,
                            false,
                        )
                    }
                    CustomType::Struct {
                        custom_type,
                        constructor,
                    } => {
                        let (type_index, types) =
                            self.mono_struct_type_index(type_, &custom_type, &constructor, &args);
                        let field_indices = self.field_indices(&types);
                        let val_type = self.val_type_ref_nullable(type_index);
                        let id = self.add_const(
                            const_name,
                            val_type,
                            const_expr_ref_null(type_index),
                            export,
                            true,
                        );
                        self.consts.push(WasmConst::Struct {
                            global_index: id,
                            type_index,
                            tag: None,
                            elements: arguments
                                .iter()
                                .flatten()
                                .zip(field_indices)
                                .filter(|(_, field)| field.is_some())
                                .map(|(e, _)| e.value.clone())
                                .collect(),
                        });
                        id
                    }
                    CustomType::Union { custom_type, .. } => {
                        let index = type_
                            .custom_type_inferred_variant()
                            .expect("inferred variant index");
                        let constructor = custom_type
                            .constructors
                            .get(index as usize)
                            .expect("constructor at index");
                        let layout = self.union_layout(type_);
                        if layout.null_tag == Some(index as usize) {
                            let supertype_index =
                                self.mono_union_supertype_index(type_, &custom_type);
                            return self.add_const(
                                const_name,
                                self.val_type_ref_nullable(supertype_index),
                                const_expr_ref_null(supertype_index),
                                export,
                                false,
                            );
                        }
                        let (_, type_index, _) =
                            self.mono_union_subtype_index(type_, &custom_type, constructor, &args);
                        let val_type = self.val_type_ref_nullable(type_index);
                        let id = self.add_const(
                            const_name,
                            val_type,
                            const_expr_ref_null(type_index),
                            export,
                            true,
                        );
                        // The elements go in the order of the struct fields,
                        // where the shared fields come first.
                        let elements = arguments
                            .iter()
                            .flatten()
                            .zip(layout.fields(index as usize))
                            .filter_map(|(e, field)| Some((e, (*field)?)))
                            .sorted_by_key(|(_, field)| *field)
                            .map(|(e, _)| e.value.clone())
                            .collect();
                        self.consts.push(WasmConst::Struct {
                            global_index: id,
                            type_index,
                            tag: layout.tagged.then_some(index.into()),
                            elements,
                        });
                        id
                    }
                    CustomType::External { .. }
                    | CustomType::Runtime { .. }
                    | CustomType::Array => {
                        panic!("external types should not reach code generation")
                    }
                }
            }
            Constant::Var { name, type_, .. } => {
                let (expr, val_type) = if type_.is_int() {
                    (self.repr.int.int_const(&0.into()), self.repr.int.val_type())
                } else if type_.is_float() {
                    (self.repr.float.float_const("0"), self.repr.float.val_type())
                } else if let Some((CustomType::External { val_type, .. }, _)) =
                    self.custom_type(type_)
                {
                    const_expr_zero(val_type)
                } else if let Some((CustomType::Enum { .. }, _)) = self.custom_type(type_) {
                    (ConstExpr::Value(Value::I32(0)), ValType::I32)
                } else if type_.is_string() {
                    (
                        self.repr.string.null_const(),
                        self.repr.string.val_type_nullable(),
                    )
                } else {
                    let type_index = self.type_index(type_);
                    (
                        const_expr_ref_null(type_index),
                        self.val_type_ref_nullable(type_index),
                    )
                };
                let id = self.add_const(const_name, val_type, expr, export, true);
                let src = self.constant_global(name);
                self.consts.push(WasmConst::Global { dest: id, src });
                id
            }
            Constant::BitArray { segments, .. } => {
                let type_index = self.type_index(&type_::bit_array());
                let id = self.add_const(
                    const_name,
                    self.val_type_ref_nullable(type_index),
                    const_expr_ref_null(type_index),
                    export,
                    true,
                );
                // A literal one is the global of its bits, and any other one
                // is created by the start function.
                let const_ = match Bits::of_literal(segments, self.repr.float) {
                    Some(bits) => WasmConst::Global {
                        dest: id,
                        src: self.bit_array_global(bits),
                    },
                    None => WasmConst::Constant {
                        global_index: id,
                        value: Box::new(module_constant.value.as_ref().clone()),
                    },
                };
                self.consts.push(const_);
                id
            }
            Constant::RecordUpdate { .. } => {
                panic!("record update constants should not reach code generation")
            }
            Constant::BinaryOperator { operator, .. } => {
                if *operator != BinOp::Concatenate {
                    unreachable!("invalid constant binop made it to code generation");
                }
                let id = self.add_const(
                    const_name,
                    self.repr.string.val_type_nullable(),
                    self.repr.string.null_const(),
                    export,
                    true,
                );
                self.consts.push(WasmConst::Constant {
                    global_index: id,
                    value: Box::new(module_constant.value.as_ref().clone()),
                });
                id
            }
            Constant::Todo { .. } => {
                panic!("todo constants should not reach code generation")
            }
            Constant::Invalid { .. } => {
                panic!("invalid constants should not reach code generation")
            }
        }
    }

    pub(super) fn _constant(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        const_: &TypedConstant,
    ) {
        match const_ {
            Constant::Int { int_value, .. } => {
                let _ = instructions.int_const(int_value);
            }
            Constant::Float { value, .. } => {
                let _ = instructions.float_const(value);
            }
            Constant::String { value, .. } => {
                let index = self.string_index(value);
                let _ = instructions.global_as_non_null(index);
            }
            Constant::List {
                elements,
                type_,
                tail,
                ..
            } => {
                let (custom_type, cons, item_type, _) = self.list_type_cons(type_);
                let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                let cons_variant = self.variant_expect(PRELUDE_MODULE_NAME.into(), cons.name);
                let cons_fn = self.variant_constructor(
                    vec![type_::list(item_type.clone()), item_type],
                    type_.clone(),
                    cons_variant,
                );
                let _ = match tail {
                    Some(tail) => instructions.constant(self, scope, tail),
                    None => instructions.ref_null(HeapType::Concrete(supertype_index)),
                };
                for element in elements.iter().rev() {
                    let _ = instructions.constant(self, scope, element).call(cons_fn);
                }
            }
            Constant::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let field_indices = self.field_indices(&types);
                let type_index = self.tuple_type_index(types);
                let elements = elements
                    .iter()
                    .zip(field_indices)
                    .filter(|(_, field)| field.is_some())
                    .map(|(element, _)| element);
                let _ = instructions
                    .constants(self, scope, elements)
                    .struct_new(type_index);
            }
            Constant::Record {
                name,
                arguments,
                type_,
                record_constructor,
                ..
            } => {
                let name = record_constant_name(name, record_constructor);
                if let Some(function) = self.constant_function(const_, type_) {
                    let closure = self.closure_of(function, type_);
                    let _ = instructions.global_get(closure);
                } else if let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) {
                    let value = Self::enum_value_index(&values, name);
                    let _ = instructions.i32_const(value as i32);
                } else {
                    let (module, _, _) = type_
                        .named_type_information()
                        .expect("named type information");
                    let variant = self.variant_expect(module, name.clone());
                    let id = self.variant_constructor(
                        arguments
                            .iter()
                            .flatten()
                            .map(|arg| arg.value.type_())
                            .collect(),
                        type_.clone(),
                        variant,
                    );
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
                    let closure = self.closure_of(function, type_);
                    let _ = instructions.global_get(closure);
                    return;
                }
                match constructor
                    .as_deref()
                    .map(|constructor| &constructor.variant)
                {
                    // In a guard, a variable of its clause or of the function.
                    Some(ValueConstructorVariant::LocalVariable { location, .. }) => {
                        self.local_variable(scope, instructions, name, *location);
                    }
                    Some(ValueConstructorVariant::ModuleConstant {
                        literal, module, ..
                    }) if *module != self.program.module.name
                        || is_generic_type(&literal.type_()) =>
                    {
                        self.constant_value(instructions, literal, type_);
                    }
                    Some(ValueConstructorVariant::ModuleConstant { .. }) => {
                        let global = self.constant_global(name);
                        let _ = if self.is_ref_non_null(type_) {
                            instructions.global_as_non_null(global)
                        } else {
                            instructions.global_get(global)
                        };
                    }
                    Some(
                        ValueConstructorVariant::ModuleFn { .. }
                        | ValueConstructorVariant::Record { .. },
                    )
                    | None => panic!("{name} should be a constant or a local variable"),
                }
            }
            Constant::BitArray { segments, .. } => {
                self.constant_bit_array(scope, instructions, segments);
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
        Some(self.static_target_id(target, type_))
    }

    /// Pushes the value of the constant `constant` used with type `type_`. A
    /// generic constant is specialized to the type of each use.
    pub(super) fn constant_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        constant: &TypedConstant,
        type_: &Arc<Type>,
    ) {
        if let Some(function) = self.constant_function(constant, type_) {
            let closure = self.closure_of(function, type_);
            let _ = instructions.global_get(closure);
        } else if is_generic_type(&constant.type_()) {
            let constant = Monomorphizer::with_bound(&constant.type_(), type_).constant(constant);
            self._constant(&Scope::default(), instructions, &constant);
        } else {
            self._constant(&Scope::default(), instructions, constant);
        }
    }

    fn add_const(
        &mut self,
        name: &EcoString,
        val_type: ValType,
        expr: ConstExpr,
        export: bool,
        mutable: bool,
    ) -> GlobalId {
        let global = self.add_global(name, val_type, expr, mutable);
        if export {
            let _ = self.wasm_module.exports.add(name, global);
        }
        self.register_constant(name, global);
        global
    }

    fn register_constant(&mut self, name: &EcoString, global: GlobalId) {
        let previous = self.constants.insert(name.clone(), global);
        assert!(previous.is_none(), "the constant {name} has two globals");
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
    /// `get_function_constructor`).
    pub(super) fn function_constants(&mut self) -> FunctionId {
        let mut function = Function::new(self, "$constants", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        for const_ in self.consts.clone() {
            match const_ {
                WasmConst::Global { dest, src } => {
                    let _ = instructions.global_get(src).global_set(dest);
                }
                WasmConst::Constant {
                    global_index,
                    value,
                } => {
                    let _ = instructions
                        .constant(self, &Scope::default(), &value)
                        .global_set(global_index);
                }
                WasmConst::Struct {
                    global_index,
                    type_index,
                    tag,
                    elements,
                } => {
                    if let Some(tag) = tag {
                        let _ = instructions.i32_const(tag);
                    }
                    let _ = instructions
                        .constants(self, &Scope::default(), &elements)
                        .struct_new(type_index)
                        .global_set(global_index);
                }
            }
        }
        let _ = instructions.end();
        function.finish(self)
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

pub(super) fn const_expr_ref_null(type_index: TypeId) -> ConstExpr {
    ConstExpr::RefNull(RefType {
        nullable: true,
        heap_type: HeapType::Concrete(type_index),
    })
}

/// The name of the constructor of the record constant written as `name`.
pub(super) fn record_constant_name<'a>(
    name: &'a EcoString,
    record_constructor: &'a Option<Box<ValueConstructor>>,
) -> &'a EcoString {
    record_constructor
        .as_deref()
        .map_or(name, |constructor| constructor_name(name, constructor))
}
