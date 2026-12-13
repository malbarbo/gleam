// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The wasm type of each Gleam type, and the types that the module declares:
//! the structs, the arrays and the rec groups of the types that reference each
//! other.

use super::*;

pub(super) const BOOL_VALTYPE: ValType = ValType::I32;

/// The representation of `AnyRef`, a value of any type.
pub(super) const ANYREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Any),
});

pub(super) const EXTERNREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Extern),
});

pub(super) const EXTERN: ValType = ValType::Ref(RefType {
    nullable: false,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Extern),
});

/// The representation of a JavaScript function that calls a wasm function.
pub(super) const FUNCREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Func),
});

#[derive(Hash, PartialEq, Eq)]
pub(super) struct WasmType {
    pub(super) name: Option<EcoString>,
    pub(super) kind: WasmTypeKind,
}

impl WasmType {
    pub(super) fn array(store_type: StorageType) -> WasmType {
        WasmType {
            name: None,
            kind: WasmTypeKind::Array(store_type),
        }
    }

    pub(super) fn struct_(name: EcoString, fields: Vec<(EcoString, ValType)>) -> WasmType {
        WasmType {
            name: Some(name),
            kind: WasmTypeKind::Struct(fields),
        }
    }

    pub(super) fn union(
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
        supertype: Option<TypeId>,
    ) -> WasmType {
        WasmType {
            name: Some(name),
            kind: WasmTypeKind::Union(fields, supertype),
        }
    }

    pub(super) fn dynamic_box(dynamic: ValType) -> WasmType {
        WasmType {
            name: Some("DynamicBox".into()),
            kind: WasmTypeKind::DynamicBox(dynamic),
        }
    }

    fn remap(self, remap: &impl Fn(TypeId) -> TypeId) -> WasmType {
        let val_types = |val_types: Vec<ValType>| {
            val_types
                .iter()
                .map(|val_type| remap_val_type(val_type, remap))
                .collect()
        };
        let fields = |fields: Vec<(EcoString, ValType)>| {
            fields
                .into_iter()
                .map(|(name, val_type)| (name, remap_val_type(&val_type, remap)))
                .collect()
        };
        let kind = match self.kind {
            WasmTypeKind::Array(storage_type) => {
                WasmTypeKind::Array(remap_storage_type(storage_type, remap))
            }
            WasmTypeKind::Closure(params, results) => {
                WasmTypeKind::Closure(val_types(params), val_types(results))
            }
            WasmTypeKind::Struct(fields_) => WasmTypeKind::Struct(fields(fields_)),
            WasmTypeKind::Union(fields_, supertype) => {
                WasmTypeKind::Union(fields(fields_), supertype.map(remap))
            }
            WasmTypeKind::DynamicBox(dynamic) => {
                WasmTypeKind::DynamicBox(remap_val_type(&dynamic, remap))
            }
        };
        WasmType {
            name: self.name,
            kind,
        }
    }
}

#[derive(Hash, PartialEq, Eq)]
pub(super) enum WasmTypeKind {
    Array(StorageType),
    /// The closure struct of functions with these params (without the
    /// closure itself) and results.
    Closure(Vec<ValType>, Vec<ValType>),
    Struct(Vec<(EcoString, ValType)>),
    Union(Vec<(EcoString, ValType)>, Option<TypeId>),
    /// The box of a `Dynamic`, which has this type, see `dynamic_self_box`.
    DynamicBox(ValType),
}

enum CustomTypeId {
    /// Its definition is in progress, at this position of
    /// `WasmTypes::definitions`.
    Defining(usize),
    Defined(TypeId),
}

/// A custom type definition in progress. Definitions that reference each
/// other form a cycle, and the types of a cycle are added to a rec group
/// when the outermost definition of the cycle is finished.
struct CustomTypeDefinition {
    /// The id reserved for the type when its definition references it.
    reserved: Option<TypeId>,
    /// The position of the outermost definition in progress that this
    /// definition, or the definitions inside it, references.
    outermost: usize,
    /// The first id reserved by this definition or the definitions inside it.
    first_reserved: Option<TypeId>,
}

/// The types that the module declares. The ids change when a rec group is
/// made, see `rec_group_from`.
#[derive(Default)]
pub(super) struct WasmTypes {
    ids: IndexMap<WasmType, TypeId>,
    /// The custom types, each with its arguments, by qualified name.
    custom_types: HashMap<EcoString, CustomTypeId>,
    /// The definitions of custom types in progress, from the outermost.
    definitions: Vec<CustomTypeDefinition>,
    /// The closure type of each function type, by its qualified name, see
    /// `closure_type`.
    closures: HashMap<EcoString, TypeId>,
}

impl WasmTypes {
    pub(super) fn get(&self, type_: &WasmType) -> Option<TypeId> {
        self.ids.get(type_).copied()
    }

    pub(super) fn insert(&mut self, type_: WasmType, id: TypeId) {
        let _ = self.ids.insert(type_, id);
    }

    pub(super) fn closure(&self, name: &EcoString) -> Option<TypeId> {
        self.closures.get(name).copied()
    }

    pub(super) fn insert_closure(&mut self, name: EcoString, id: TypeId) {
        let _ = self.closures.insert(name, id);
    }

    /// Changes each id to the one that `remap` gives.
    fn remap(&mut self, remap: &impl Fn(TypeId) -> TypeId) {
        self.ids = std::mem::take(&mut self.ids)
            .into_iter()
            .map(|(type_, id)| (type_.remap(remap), remap(id)))
            .collect();
        for custom_type in self.custom_types.values_mut() {
            if let CustomTypeId::Defined(id) = custom_type {
                *id = remap(*id);
            }
        }
        for id in self.closures.values_mut() {
            *id = remap(*id);
        }
    }
}

impl<'a> Generator<'a> {
    /// The wasm type of `type_`. A type deeper than `TYPE_DEPTH_LIMIT` or
    /// larger than `TYPE_SIZE_LIMIT` is an error: it is the sign of a type
    /// that grows without bound, and generating it would not terminate. The
    /// type is replaced by `anyref`, and no more function bodies are
    /// generated (see `code_function`), so the generation stops and reports the
    /// error.
    pub(super) fn val_type(&mut self, type_: &Arc<Type>) -> ValType {
        let mut size = TYPE_SIZE_LIMIT;
        if is_type_too_large(type_, TYPE_DEPTH_LIMIT, &mut size) {
            self.record_error(|s| Error::TypeTooLarge {
                type_: truncate(&s.type_pretty_name(type_), 60),
                definition: s.custom_type_definition(type_),
            });
            return ANYREF;
        }
        if is_never_type(type_) {
            match self.external_val_type(type_) {
                Some(val_type) => val_type,
                None => {
                    let type_index = self.struct_type_index("Never".into(), vec![]);
                    self.val_type_ref(type_index)
                }
            }
        } else if type_.is_utf_codepoint() {
            ValType::I32
        } else if type_.is_int() {
            self.repr.int.val_type()
        } else if type_.is_float() {
            self.repr.float.val_type()
        } else if type_.is_string() {
            self.repr.string.val_type()
        } else if let Some(types) = type_.tuple_types() {
            let type_index = self.tuple_type_index(types);
            self.composite_val_type(type_index)
        } else if let Some((params, return_)) = type_.fn_types() {
            let closure = self.closure_type(params, return_);
            self.val_type_ref(closure.type_index)
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            self.custom_type_val_type(type_, &custom_type, args)
        } else if let Some((module, name, _)) = type_.named_type_information() {
            // A type without constructors is external, and without
            // `@external(webassembly, ...)` it has no representation here.
            self.record_error(|s| Error::ExternalTypeWithoutRepresentation {
                type_: s.type_pretty_name(type_),
                definition: s.program.type_definition(&module, &name),
            });
            ANYREF
        } else {
            panic!("unexpected type should not reach code generation: {type_:#?}");
        }
    }

    pub(super) fn val_types(&mut self, types: impl IntoIterator<Item = Arc<Type>>) -> Vec<ValType> {
        types
            .into_iter()
            .map(|type_| self.val_type(&type_))
            .collect()
    }

    pub(super) fn val_type_ref(&self, type_index: TypeId) -> ValType {
        ValType::Ref(RefType {
            heap_type: HeapType::Concrete(type_index),
            nullable: false,
        })
    }

    pub(super) fn val_type_ref_nullable(&self, type_index: TypeId) -> ValType {
        ValType::Ref(RefType {
            heap_type: HeapType::Concrete(type_index),
            nullable: true,
        })
    }

    pub(super) fn type_index(&mut self, type_: &Arc<Type>) -> TypeId {
        if let Some(representation) = self.representation(type_) {
            self.type_index(&representation)
        } else if type_.is_string() {
            panic!("a string has no type index")
        } else if let Some(types) = type_.tuple_types() {
            self.tuple_type_index(types)
        } else if let Some((params, return_)) = type_.fn_types() {
            self.closure_type(params, return_).type_index
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            match custom_type {
                CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Enum { .. } => {
                    panic!("external/enum types should not reach code generation")
                }
                CustomType::Array => {
                    let element = args.first().expect("array element type");
                    self.array_type_index(element)
                }
                CustomType::Struct { custom_type } => {
                    let (type_index, _) = self.mono_struct_type_index(type_, &custom_type, &args);
                    type_index
                }
                CustomType::Union { custom_type } => {
                    if let Some(index) = type_.custom_type_inferred_variant() {
                        let (_, type_index, _) = self.mono_union_subtype_index(
                            type_,
                            &custom_type,
                            index as usize,
                            &args,
                        );
                        type_index
                    } else {
                        self.mono_union_supertype_index(type_, &custom_type)
                    }
                }
            }
        } else {
            panic!("unexpected type should not reach code generation: {type_:?}");
        }
    }

    pub(super) fn tuple_type_index(
        &mut self,
        types: impl IntoIterator<Item = Arc<Type>>,
    ) -> TypeId {
        let types = types.into_iter().collect_vec();
        let val_types = self.val_types(types.iter().cloned());
        let name = self
            .type_pretty_name(&type_::tuple(types.clone()))
            .replace("#", "Tuple");
        let fields: Vec<(EcoString, ValType)> = val_types
            .into_iter()
            .zip(self.field_indices(&types))
            .enumerate()
            .filter(|(_, (_, field))| field.is_some())
            .map(|(index, (v, _))| (index.to_string().into(), v))
            .collect();
        self.struct_type_index(name, fields)
    }

    pub(super) fn struct_type_index(
        &mut self,
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
    ) -> TypeId {
        self.struct_type_index_reserved(name, fields, None)
    }

    fn struct_type_index_reserved(
        &mut self,
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
        reserved: Option<TypeId>,
    ) -> TypeId {
        let key = WasmType::struct_(name.clone(), fields.clone());
        if reserved.is_none()
            && let Some(id) = self.wasm_types.get(&key)
        {
            return id;
        }
        let walrus_fields: Vec<FieldType> = fields
            .iter()
            .map(|(_, vt)| FieldType {
                element_type: StorageType::Val(*vt),
                mutable: false,
            })
            .collect();
        let comp = walrus::CompositeType::Struct(walrus::StructType {
            fields: walrus_fields.into_boxed_slice(),
        });
        let id = self.composite_type_add(comp, true, None, reserved);
        self.wasm_module.types.get_mut(id).name = Some(name.to_string());
        self.wasm_types.insert(key, id);
        id
    }

    fn fields(
        &mut self,
        constructor: &TypedRecordConstructor,
        types: &[Arc<Type>],
    ) -> Vec<(EcoString, ValType)> {
        constructor
            .arguments
            .iter()
            .enumerate()
            .map(|(index, c)| {
                if let Some((_, label)) = &c.label {
                    label.clone()
                } else {
                    index.to_string().into()
                }
            })
            .zip(self.val_types(types.iter().cloned()))
            .zip(self.field_indices(types))
            .filter(|(_, field)| field.is_some())
            .map(|(field, _)| field)
            .collect()
    }

    pub(super) fn mono_struct_type_index(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> (TypeId, Vec<Arc<Type>>) {
        let constructor = constructor_at(custom_type, 0);
        let types = Monomorphizer::variant_constructor(custom_type, constructor, args);
        let key = qualified_type_name(type_);
        if let Some(id) = self.custom_type_begin(&key) {
            return (id, types);
        }
        let fields = self.fields(constructor, &types);
        let name = self.type_pretty_name(type_);
        let id = self.custom_type_end(key, |this, reserved| {
            this.struct_type_index_reserved(name, fields, reserved)
        });
        (id, types)
    }

    /// Returns the id of the custom type `key` if it is defined or its
    /// definition is in progress, reserving the id in this case. Otherwise
    /// starts its definition, which is finished by `custom_type_end`.
    pub(super) fn custom_type_begin(&mut self, key: &EcoString) -> Option<TypeId> {
        let position = match self.wasm_types.custom_types.get(key) {
            Some(CustomTypeId::Defined(id)) => return Some(*id),
            Some(CustomTypeId::Defining(position)) => *position,
            None => {
                let position = self.wasm_types.definitions.len();
                let _ = self
                    .wasm_types
                    .custom_types
                    .insert(key.clone(), CustomTypeId::Defining(position));
                self.wasm_types.definitions.push(CustomTypeDefinition {
                    reserved: None,
                    outermost: position,
                    first_reserved: None,
                });
                return None;
            }
        };
        let current = self
            .wasm_types
            .definitions
            .last_mut()
            .expect("definition in progress");
        current.outermost = current.outermost.min(position);
        let definition = self
            .wasm_types
            .definitions
            .get_mut(position)
            .expect("definition in progress");
        if let Some(id) = definition.reserved {
            return Some(id);
        }
        // A placeholder that references itself, so no other type is
        // deduplicated to it.
        let placeholder = |id: &TypeId| {
            let field = FieldType {
                element_type: StorageType::Val(ValType::Ref(RefType {
                    heap_type: HeapType::Concrete(*id),
                    nullable: true,
                })),
                mutable: false,
            };
            let comp = walrus::CompositeType::Struct(walrus::StructType {
                fields: vec![field].into_boxed_slice(),
            });
            (comp, true, None)
        };
        let id = *self
            .wasm_module
            .types
            .add_rec_group(1, |ids| ids.iter().map(placeholder).collect())
            .first()
            .expect("reserved type");
        definition.reserved = Some(id);
        let _ = definition.first_reserved.get_or_insert(id);
        Some(id)
    }

    /// Finishes the definition of the custom type `key`, adding its type with
    /// `add`, which receives the reserved id.
    pub(super) fn custom_type_end(
        &mut self,
        key: EcoString,
        add: impl FnOnce(&mut Self, Option<TypeId>) -> TypeId,
    ) -> TypeId {
        let reserved = self
            .wasm_types
            .definitions
            .last()
            .expect("definition in progress")
            .reserved;
        let id = add(self, reserved);
        let definition = self
            .wasm_types
            .definitions
            .pop()
            .expect("definition in progress");
        let _ = self
            .wasm_types
            .custom_types
            .insert(key, CustomTypeId::Defined(id));
        let position = self.wasm_types.definitions.len();
        if let Some(enclosing) = self.wasm_types.definitions.last_mut()
            && definition.outermost < position
        {
            enclosing.outermost = enclosing.outermost.min(definition.outermost);
            enclosing.first_reserved = enclosing
                .first_reserved
                .into_iter()
                .chain(definition.first_reserved)
                .min_by_key(|id| id.index());
            return id;
        }
        match definition.first_reserved {
            Some(first) => self.rec_group_from(first, id),
            None => id,
        }
    }

    pub(super) fn composite_type_add(
        &mut self,
        comp: walrus::CompositeType,
        is_final: bool,
        supertype: Option<TypeId>,
        reserved: Option<TypeId>,
    ) -> TypeId {
        let Some(id) = reserved else {
            return self
                .wasm_module
                .types
                .add_composite(comp, is_final, supertype);
        };
        let type_ = self.wasm_module.types.get_mut(id);
        *type_.kind_mut() = comp;
        type_.is_final = is_final;
        type_.supertype = supertype;
        id
    }

    /// Moves the types created since `first` to a new rec group, so they can
    /// reference each other. No rec group may contain both these types and
    /// types created before `first`. Returns the new id of `id`.
    pub(super) fn rec_group_from(&mut self, first: TypeId, id: TypeId) -> TypeId {
        let types = &mut self.wasm_module.types;
        // Only the types that reference a type created after them, like the reserved ones, or a
        // type moved before them, are moved, so a type shared by the program, like the supertype
        // of the unions, stays in its own rec group, and so it is the same type as in the other
        // programs.
        let mut old: Vec<TypeId> = vec![];
        for type_ in types
            .iter()
            .skip_while(|type_| type_.id().index() < first.index())
        {
            let referenced = RefCell::new(type_.supertype.into_iter().collect_vec());
            let _ = remap_composite_type(type_.kind(), &|id| {
                referenced.borrow_mut().push(id);
                id
            });
            if referenced
                .into_inner()
                .iter()
                .any(|id| id.index() >= type_.id().index() || old.contains(id))
            {
                old.push(type_.id());
            }
        }
        let definitions: Vec<_> = old
            .iter()
            .map(|id| {
                let type_ = types.get(*id);
                (
                    type_.kind().clone(),
                    type_.is_final,
                    type_.supertype,
                    type_.name.clone(),
                )
            })
            .collect();
        let new = types.add_rec_group(old.len(), |new| {
            let remap: HashMap<TypeId, TypeId> =
                old.iter().copied().zip(new.iter().copied()).collect();
            let remap = |id: TypeId| remap.get(&id).copied().unwrap_or(id);
            definitions
                .iter()
                .map(|(kind, is_final, supertype, _)| {
                    (
                        remap_composite_type(kind, &remap),
                        *is_final,
                        supertype.map(remap),
                    )
                })
                .collect()
        });
        for ((old, new), (.., name)) in old.iter().zip(&new).zip(definitions) {
            types.delete(*old);
            types.get_mut(*new).name = name;
        }
        let remap: HashMap<TypeId, TypeId> = old.into_iter().zip(new).collect();
        let remap = |id: TypeId| remap.get(&id).copied().unwrap_or(id);
        self.wasm_types.remap(&remap);
        remap(id)
    }

    fn composite_val_type(&self, type_index: TypeId) -> ValType {
        self.val_type_ref(type_index)
    }

    fn custom_type_val_type(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &CustomType,
        args: Vec<Arc<Type>>,
    ) -> ValType {
        match custom_type {
            CustomType::External(external) => self.wasm_external_val_type(*external),
            CustomType::Runtime { .. } => {
                let representation = self.representation(type_).expect("runtime type");
                self.val_type(&representation)
            }
            CustomType::Enum { .. } => ValType::I32,
            CustomType::Array => {
                let element = args.first().expect("array element type");
                let type_index = self.array_type_index(element);
                self.val_type_ref(type_index)
            }
            CustomType::Struct { custom_type } => {
                let (struct_index, _) = self.mono_struct_type_index(type_, custom_type, &args);
                self.composite_val_type(struct_index)
            }
            CustomType::Union { custom_type } => {
                let struct_index = self.mono_union_supertype_index(type_, custom_type);
                if self.union_layout(type_).null().is_some() {
                    self.val_type_ref_nullable(struct_index)
                } else {
                    self.composite_val_type(struct_index)
                }
            }
        }
    }

    pub(super) fn is_ref_non_null(&self, type_: &Arc<Type>) -> bool {
        if let Some(representation) = self.representation(type_) {
            return self.is_ref_non_null(&representation);
        }
        type_.is_string()
            || type_.tuple_types().is_some()
            || match self.custom_type(type_) {
                Some((CustomType::Struct { .. } | CustomType::Array, _)) => true,
                Some((CustomType::Union { .. }, _)) => self.union_layout(type_).null().is_none(),
                Some((CustomType::External(_) | CustomType::Enum { .. }, _)) | None => false,
                Some((CustomType::Runtime { .. }, _)) => {
                    panic!("runtime types should be replaced by their representation")
                }
            }
    }
}

fn remap_val_type(val_type: &ValType, remap: &impl Fn(TypeId) -> TypeId) -> ValType {
    match *val_type {
        ValType::Ref(RefType {
            nullable,
            heap_type,
        }) => ValType::Ref(RefType {
            nullable,
            heap_type: match heap_type {
                HeapType::Concrete(id) => HeapType::Concrete(remap(id)),
                HeapType::Exact(id) => HeapType::Exact(remap(id)),
                HeapType::Abstract(_) => heap_type,
                _ => panic!("unexpected heap type {heap_type:?}"),
            },
        }),
        ValType::I32 | ValType::I64 | ValType::F32 | ValType::F64 | ValType::V128 => *val_type,
    }
}

fn remap_storage_type(storage_type: StorageType, remap: &impl Fn(TypeId) -> TypeId) -> StorageType {
    match storage_type {
        StorageType::Val(val_type) => StorageType::Val(remap_val_type(&val_type, remap)),
        StorageType::I8 | StorageType::I16 => storage_type,
    }
}

fn remap_composite_type(
    type_: &walrus::CompositeType,
    remap: &impl Fn(TypeId) -> TypeId,
) -> walrus::CompositeType {
    let val_type = |val_type: &ValType| remap_val_type(val_type, remap);
    let field = |field: &FieldType| FieldType {
        element_type: remap_storage_type(field.element_type, remap),
        mutable: field.mutable,
    };
    match type_ {
        walrus::CompositeType::Function(function) => {
            walrus::CompositeType::Function(walrus::FunctionType::new(
                function.params().iter().map(val_type).collect(),
                function.results().iter().map(val_type).collect(),
            ))
        }
        walrus::CompositeType::Struct(struct_) => {
            walrus::CompositeType::Struct(walrus::StructType {
                fields: struct_.fields.iter().map(field).collect(),
            })
        }
        walrus::CompositeType::Array(array) => walrus::CompositeType::Array(walrus::ArrayType {
            field: field(&array.field),
        }),
    }
}
