// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The custom types of the program and of the prelude, how each one is
//! represented, and their constructors.

use super::*;

const OK_GENERIC_ID: u64 = u64::MAX;

const ERROR_GENERIC_ID: u64 = u64::MAX - 1;

const LIST_ITEM_GENERIC_ID: u64 = u64::MAX - 2;

/// The index of the constructor of the lists that are not empty.
pub(super) const CONS_INDEX: usize = 1;

#[derive(Debug, Clone)]
pub(super) enum CustomType {
    External {
        val_type: ValType,
        /// The builtin that writes the text of a value, when it has one.
        to_str: Option<&'static str>,
    },
    Enum {
        values: Vec<EcoString>,
    },
    /// A type with one constructor, which has fields.
    Struct {
        custom_type: Rc<TypedCustomType>,
    },
    Union {
        custom_type: Rc<TypedCustomType>,
    },
    /// An external type represented by the public type `name` of the runtime
    /// module `module`, with the same arguments, see `runtime`.
    Runtime {
        module: EcoString,
        name: EcoString,
    },
    /// The external type `Array(a)`, see `array`.
    Array,
}

/// The constructor at `index` of `custom_type`.
#[derive(Clone, Debug)]
pub(super) struct Variant {
    pub(super) custom_type: CustomType,
    pub(super) index: usize,
}

impl Variant {
    pub(super) fn constructor(&self) -> &TypedRecordConstructor {
        match &self.custom_type {
            CustomType::Struct { custom_type } | CustomType::Union { custom_type } => {
                constructor_at(custom_type, self.index)
            }
            CustomType::External { .. }
            | CustomType::Enum { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array => panic!("a constructor with fields"),
        }
    }
}

/// The custom types, their constructors and which ones are opaque, by module
/// and name.
#[derive(Default)]
pub(super) struct CustomTypes {
    types: HashMap<(EcoString, EcoString), CustomType>,
    variants: HashMap<(EcoString, EcoString), Variant>,
    opaque: HashSet<(EcoString, EcoString)>,
}

impl CustomTypes {
    pub(super) fn get(&self, type_: &Arc<Type>) -> Option<&CustomType> {
        let (module, name, _) = type_.named_type_information()?;
        self.types.get(&(module, name))
    }

    pub(super) fn insert(&mut self, module: EcoString, name: EcoString, type_: CustomType) {
        let _ = self.types.insert((module, name), type_);
    }

    pub(super) fn is_opaque(&self, type_: &Arc<Type>) -> bool {
        type_
            .named_type_information()
            .is_some_and(|(module, name, _)| self.opaque.contains(&(module, name)))
    }
}

impl<'a> Generator<'a> {
    /// The wasm type of `type_` when it is an external type of wasm values.
    pub(super) fn external_val_type(&self, type_: &Arc<Type>) -> Option<ValType> {
        // The values of a type variable bound to nothing are values of the
        // host, see `never_type`.
        if self.javascript_host && is_never_type(type_) {
            return Some(EXTERNREF);
        }
        let CustomType::External { val_type, .. } = self.types.get(type_)? else {
            return None;
        };
        Some(*val_type)
    }

    pub(super) fn is_external_type(&self, type_: &Arc<Type>) -> bool {
        matches!(self.types.get(type_), Some(CustomType::External { .. }))
    }

    /// Registers the external types of every module. Only those of the
    /// module being generated are checked: an invalid external type of
    /// another module is left out, and fails where it is used.
    pub(super) fn types_external(&mut self) -> Result<(), Error> {
        for module in self.program.all_modules() {
            let is_main = module.name == self.program.module.name;
            for custom_type in &module.definitions.custom_types {
                let type_ = if let Some((external_module, name, span)) =
                    &custom_type.external_webassembly
                {
                    assert!(custom_type.constructors.is_empty());
                    match self.external_type(
                        custom_type,
                        &module.type_info.package,
                        external_module,
                        name,
                        *span,
                    ) {
                        Ok(type_) => type_,
                        Err(error) if is_main => return Err(error),
                        Err(_) => continue,
                    }
                } else if custom_type.constructors.is_empty()
                    && let Some(type_) =
                        self.wasm_external_type(&module.type_info.package, &custom_type.name)
                {
                    // Outside the standard library, which cannot use
                    // `@external(webassembly, ...)`, an external type is bound
                    // to the wasm type of its name.
                    type_
                } else if custom_type.constructors.is_empty()
                    && !reaches_builtins(&module.type_info.package)
                {
                    // Any other is a type of values of the host, which only
                    // the functions of the host create, see `host`.
                    CustomType::External {
                        val_type: EXTERNREF,
                        to_str: None,
                    }
                } else {
                    continue;
                };
                self.types
                    .insert(module.name.clone(), custom_type.name.clone(), type_);
            }
        }
        Ok(())
    }

    /// The representation of the external type `custom_type` of `package`,
    /// declared as `@external(webassembly, module, name)`.
    fn external_type(
        &self,
        custom_type: &TypedCustomType,
        package: &EcoString,
        module: &EcoString,
        name: &EcoString,
        location: SrcSpan,
    ) -> Result<CustomType, Error> {
        if module != BUILTINS_MODULE {
            return Err(Error::UnknownExternalModule {
                location,
                module: module.clone(),
            });
        }
        if !reaches_builtins(package) {
            return Err(Error::ExternalOutsideStdlib { location });
        }
        if let Some(type_) = self.wasm_external_type(package, name) {
            return Ok(type_);
        }
        match name.as_str() {
            // Only for the runtime, which reads the positions it knows.
            "Array" if package == RUNTIME_PACKAGE => {
                if custom_type.parameters.len() != 1 {
                    return Err(Error::WrongExternalTypeArity {
                        location,
                        name: name.clone(),
                        expected: 1,
                        got: custom_type.parameters.len(),
                    });
                }
                Ok(CustomType::Array)
            }
            _ => {
                let Some((runtime_module, runtime_type)) = self.program.runtime_type(name) else {
                    return Err(Error::UnknownExternalType {
                        location,
                        name: name.clone(),
                    });
                };
                if runtime_type.parameters.len() != custom_type.parameters.len() {
                    return Err(Error::WrongExternalTypeArity {
                        location,
                        name: name.clone(),
                        expected: runtime_type.parameters.len(),
                        got: custom_type.parameters.len(),
                    });
                }
                Ok(CustomType::Runtime {
                    module: runtime_module,
                    name: name.clone(),
                })
            }
        }
    }

    /// The representation of the external type `name` of `package` whose
    /// values are wasm values.
    fn wasm_external_type(&self, package: &str, name: &str) -> Option<CustomType> {
        // `AnyRef`, `Words`, `Cell` and `JsValue` are only for the runtime,
        // which compares an `AnyRef` by the functions of its type, writes
        // only the bytes it creates, shares a cell by the bit arrays of the
        // same bytes, and converts the values of the host.
        if package != RUNTIME_PACKAGE && matches!(name, "AnyRef" | "Words" | "Cell" | "JsValue") {
            return None;
        }
        let (val_type, to_str) = self.wasm_external(name)?;
        Some(CustomType::External { val_type, to_str })
    }

    /// The wasm type of the external type `name` of the builtins module
    /// whose values are wasm values, and the function that shows them.
    pub(super) fn wasm_external(&self, name: &str) -> Option<(ValType, Option<&'static str>)> {
        match name {
            "I32" => Some((ValType::I32, Some(I32_TO_STR))),
            "I64" => Some((ValType::I64, Some(I64_TO_STR))),
            "F32" => Some((ValType::F32, Some(F32_TO_STR))),
            "F64" => Some((ValType::F64, Some(F64_TO_STR))),
            "AnyRef" => Some((ANYREF, None)),
            "Words" => Some((self.repr.words.val_type(), None)),
            "Cell" => Some((self.val_type_ref(self.repr.cell), None)),
            "JsValue" => Some((EXTERNREF, None)),
            _ => None,
        }
    }

    pub(super) fn types(&mut self) {
        for module in &self.program.modules {
            self.add_module_types(module);
        }
    }

    pub(super) fn add_module_types(&mut self, module: &TypedModule) {
        fn is_external(custom_type: &TypedCustomType) -> bool {
            custom_type.external_webassembly.is_some() || custom_type.constructors.is_empty()
        }

        self.add_custom_types(
            module
                .definitions
                .custom_types
                .iter()
                .filter(|t| !is_external(t))
                .map(|c| (c, module.name.as_str())),
        )
    }

    pub(super) fn types_prelude(&mut self) {
        // Add Nil, Bool and Result. String was registered in `new`.
        self.add_custom_types(
            Self::prelude_custom_types()
                .iter()
                .map(|c| (c, PRELUDE_MODULE_NAME)),
        );
    }

    fn add_custom_types<'b>(
        &mut self,
        types: impl IntoIterator<Item = (&'b TypedCustomType, &'b str)>,
    ) {
        for (custom_type, module_name) in types {
            if custom_type.opaque {
                let _ = self
                    .types
                    .opaque
                    .insert((module_name.into(), custom_type.name.clone()));
            }
            let type_ = if custom_type
                .constructors
                .iter()
                .all(|constructor| constructor.arguments.is_empty())
            {
                // The values are exported for the host, a value is used by
                // its index (see `constructor_value`).
                if custom_type.publicity.is_public() && module_name == self.program.module.name {
                    for (value, constructor) in custom_type.constructors.iter().enumerate() {
                        let global = self.add_global(
                            &constructor.name,
                            ValType::I32,
                            ConstExpr::Value(Value::I32(value as i32)),
                            false,
                        );
                        let _ = self.wasm_module.exports.add(&constructor.name, global);
                    }
                }
                CustomType::Enum {
                    values: custom_type
                        .constructors
                        .iter()
                        .map(|c| c.name.clone())
                        .collect(),
                }
            } else if custom_type.constructors.len() == 1 {
                CustomType::Struct {
                    custom_type: Rc::new(custom_type.clone()),
                }
            } else {
                CustomType::Union {
                    custom_type: Rc::new(custom_type.clone()),
                }
            };

            for (index, constructor) in custom_type.constructors.iter().enumerate() {
                let _ = self.types.variants.insert(
                    (module_name.into(), constructor.name.clone()),
                    Variant {
                        custom_type: type_.clone(),
                        index,
                    },
                );
            }

            self.types
                .insert(module_name.into(), custom_type.name.clone(), type_);
        }
    }

    fn prelude_custom_types() -> Vec<TypedCustomType> {
        fn record_constructor_arg(ast: TypeAst, type_: Arc<Type>) -> TypedRecordConstructorArg {
            TypedRecordConstructorArg {
                label: Option::default(),
                ast,
                location: SrcSpan::default(),
                type_,
                doc: Option::default(),
            }
        }

        fn record_constructor(
            name: &str,
            arguments: Vec<TypedRecordConstructorArg>,
        ) -> TypedRecordConstructor {
            TypedRecordConstructor {
                location: SrcSpan::default(),
                name_location: SrcSpan::default(),
                name: name.into(),
                arguments,
                documentation: Option::default(),
                deprecation: Deprecation::default(),
            }
        }

        fn ast_var(name: &str) -> TypeAst {
            TypeAst::Var(TypeAstVar {
                location: SrcSpan::default(),
                name: name.into(),
            })
        }

        fn custom_type(
            name: &str,
            constructors: Vec<TypedRecordConstructor>,
            parameters: Vec<(SrcSpan, EcoString)>,
            typed_parameters: Vec<Arc<Type>>,
        ) -> TypedCustomType {
            TypedCustomType {
                location: SrcSpan::default(),
                end_position: Default::default(),
                name: name.into(),
                name_location: SrcSpan::default(),
                publicity: Publicity::Public,
                constructors,
                documentation: Option::default(),
                deprecation: Deprecation::default(),
                opaque: Default::default(),
                parameters,
                typed_parameters,
                external_erlang: Option::default(),
                external_javascript: Option::default(),
                external_webassembly: Option::default(),
            }
        }

        let nil = custom_type(
            "Nil",
            vec![record_constructor("Nil", vec![])],
            vec![],
            vec![],
        );

        let bool_ = custom_type(
            "Bool",
            vec![
                record_constructor("False", vec![]),
                record_constructor("True", vec![]),
            ],
            vec![],
            vec![],
        );

        let type_ok = type_::generic_var(OK_GENERIC_ID);
        let type_err = type_::generic_var(ERROR_GENERIC_ID);
        let result = custom_type(
            "Result",
            vec![
                record_constructor(
                    "Ok",
                    vec![record_constructor_arg(ast_var("ok"), type_ok.clone())],
                ),
                record_constructor(
                    "Error",
                    vec![record_constructor_arg(ast_var("err"), type_err.clone())],
                ),
            ],
            vec![
                (SrcSpan::default(), "ok".into()),
                (SrcSpan::default(), "err".into()),
            ],
            vec![type_ok, type_err],
        );

        let type_item = type_::generic_var(LIST_ITEM_GENERIC_ID);
        let list = custom_type(
            "List",
            vec![
                record_constructor("Empty", vec![]),
                record_constructor(
                    "Cons",
                    vec![
                        record_constructor_arg(ast_var("rest"), type_::list(type_item.clone())),
                        record_constructor_arg(ast_var("first"), type_item.clone()),
                    ],
                ),
            ],
            vec![(SrcSpan::default(), "a".into())],
            vec![type_item],
        );

        vec![nil, bool_, result, list]
    }

    pub(super) fn custom_type(&self, type_: &Arc<Type>) -> Option<(CustomType, Vec<Arc<Type>>)> {
        let custom_type = self.types.get(type_)?.clone();
        let (_, _, args) = type_.named_type_information()?;
        Some((custom_type, args))
    }

    /// Whether `type_` is a unit type, a custom type with a single constructor
    /// without arguments, like `Nil`. Its only value is `0` (see `Enum`), so a
    /// field of a unit type is not stored, and reading it pushes `0`.
    pub(super) fn is_unit(&self, type_: &Arc<Type>) -> bool {
        matches!(
            self.types.get(type_),
            Some(CustomType::Enum { values }) if values.len() == 1
        )
    }

    /// The index of the struct field of each value of `types`, the fields of a
    /// tuple or a record. A value of a unit type is not stored.
    pub(super) fn field_indices(&self, types: &[Arc<Type>]) -> Vec<Option<u32>> {
        let mut next = 0;
        types
            .iter()
            .map(|type_| {
                if self.is_unit(type_) {
                    None
                } else {
                    next += 1;
                    Some(next - 1)
                }
            })
            .collect()
    }

    /// The index of the struct field of the value at `index` of `types`, see
    /// `field_indices`.
    pub(super) fn field_index(&self, types: &[Arc<Type>], index: u64) -> Option<u32> {
        self.field_indices(types)
            .get(index as usize)
            .copied()
            .expect("field index")
    }

    /// The module and the location of the definition of the outermost custom
    /// type in `type_`, looking first at `type_` and then at its arguments.
    pub(super) fn custom_type_definition(&self, type_: &Arc<Type>) -> Option<(EcoString, SrcSpan)> {
        if let Some((module, _, _)) = type_.named_type_information()
            && module != PRELUDE_MODULE_NAME
            && let Some((CustomType::Struct { custom_type } | CustomType::Union { custom_type }, _)) =
                self.custom_type(type_)
        {
            return Some((module, custom_type.location));
        }
        type_arguments(type_)
            .iter()
            .find_map(|argument| self.custom_type_definition(argument))
    }

    pub(super) fn custom_type_expect(&self, type_: &Arc<Type>) -> (CustomType, Vec<Arc<Type>>) {
        self.custom_type(type_)
            .unwrap_or_else(|| panic!("custom type to be registered for {type_:?}"))
    }

    /// The struct of the `Cons` of `list_type`. Records that the program
    /// constructs values of it, see `constructed`.
    pub(super) fn list_cons_type(&mut self, list_type: &Arc<Type>) -> TypeId {
        let (custom_type, args) = self.list_custom_type(list_type);
        self.mono_union_subtype_index(list_type, &custom_type, CONS_INDEX, &args)
            .1
    }

    pub(super) fn list_custom_type(
        &self,
        list_type: &Arc<Type>,
    ) -> (Rc<TypedCustomType>, Vec<Arc<Type>>) {
        match self.custom_type_expect(list_type) {
            (CustomType::Union { custom_type }, args) => (custom_type, args),
            _ => panic!("list type to be a union"),
        }
    }

    /// The indices of the fields `rest` and `first` in the struct of the
    /// `Cons` of `list_type`. `first` is not stored when the elements are of a
    /// unit type.
    pub(super) fn list_cons_fields(&self, list_type: &Arc<Type>) -> (u32, Option<u32>) {
        let layout = self.union_layout(list_type);
        let [Some(rest), first] = layout.fields(CONS_INDEX) else {
            panic!("Cons to have two fields")
        };
        (*rest, *first)
    }

    pub(super) fn variant_expect(&self, module: EcoString, name: EcoString) -> Variant {
        self.types
            .variants
            .get(&(module, name))
            .expect("variant to be registered")
            .clone()
    }

    pub(super) fn enum_value_index(values: &[EcoString], name: &EcoString) -> usize {
        values
            .iter()
            .position(|v| v == name)
            .expect("enum value to exist")
    }

    pub(super) fn is_struct(&self, type_: &Arc<Type>) -> bool {
        matches!(
            self.custom_type(type_),
            Some((CustomType::Struct { .. }, _))
        )
    }
}

/// The constructor at `index` of `custom_type`.
pub(super) fn constructor_at(
    custom_type: &TypedCustomType,
    index: usize,
) -> &TypedRecordConstructor {
    custom_type
        .constructors
        .get(index)
        .expect("constructor at index")
}

/// The label of each field of `constructor`, `None` for a field without one.
pub(super) fn labels(constructor: &TypedRecordConstructor) -> Vec<Option<EcoString>> {
    constructor
        .arguments
        .iter()
        .map(|argument| argument.label.as_ref().map(|(_, label)| label.clone()))
        .collect()
}
