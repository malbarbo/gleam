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

/// The values of the host.
pub(super) const EXTERN_HEAP_TYPE: HeapType = HeapType::Abstract(walrus::AbstractHeapType::Extern);

pub(super) const EXTERNREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: EXTERN_HEAP_TYPE,
});

pub(super) const EXTERN: ValType = ValType::Ref(RefType {
    nullable: false,
    heap_type: EXTERN_HEAP_TYPE,
});

/// The representation of a JavaScript function that calls a wasm function.
pub(super) const FUNCREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Func),
});

/// The type `type_index` of the module, as the type of a value.
pub(super) fn val_type_ref(type_index: TypeId) -> ValType {
    ValType::Ref(RefType {
        nullable: false,
        heap_type: HeapType::Concrete(type_index),
    })
}

/// Like `val_type_ref`, for a value that may be null.
pub(super) fn val_type_ref_nullable(type_index: TypeId) -> ValType {
    ValType::Ref(ref_type_nullable(type_index))
}

pub(super) fn ref_type_nullable(type_index: TypeId) -> RefType {
    RefType {
        nullable: true,
        heap_type: HeapType::Concrete(type_index),
    }
}

/// A field that is not changed after its struct is built.
pub(super) fn immutable_field(val_type: ValType) -> FieldType {
    FieldType {
        element_type: StorageType::Val(val_type),
        mutable: false,
    }
}

/// A struct with the immutable fields `val_types`.
pub(super) fn immutable_struct(
    val_types: impl IntoIterator<Item = ValType>,
) -> walrus::CompositeType {
    walrus::CompositeType::Struct(walrus::StructType {
        fields: val_types.into_iter().map(immutable_field).collect(),
    })
}

/// A type that the module declares once, see `declare_type`.
#[derive(Debug, Clone, Hash, PartialEq, Eq)]
pub(super) enum WasmType {
    /// The array of the elements of a Gleam type, or of the bytes of a string
    /// or of a bit array.
    Array(StorageType),
    /// A tuple, or a custom type with one constructor.
    Struct {
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
    },
    /// A union, which its variants extend.
    Union {
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
    },
    Variant {
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
        union: TypeId,
    },
    /// The box of a `Dynamic`, which has this type, see `dynamic_self_box`.
    DynamicBox(ValType),
}

impl WasmType {
    /// The name of the type in the module. The one of an array is not here, as
    /// the arrays of different Gleam types can be the same.
    fn name(&self) -> Option<&str> {
        match self {
            WasmType::Array(_) => None,
            WasmType::Struct { name, .. }
            | WasmType::Union { name, .. }
            | WasmType::Variant { name, .. } => Some(name),
            WasmType::DynamicBox(_) => Some("DynamicBox"),
        }
    }

    fn definition(&self) -> TypeDefinition {
        let struct_ = |fields: &[(EcoString, ValType)]| {
            immutable_struct(fields.iter().map(|(_, val_type)| *val_type))
        };
        let (kind, is_final, supertype) = match self {
            WasmType::Array(element_type) => (
                walrus::CompositeType::Array(walrus::ArrayType {
                    field: FieldType {
                        element_type: *element_type,
                        mutable: true,
                    },
                }),
                true,
                None,
            ),
            WasmType::Struct { fields, .. } => (struct_(fields), true, None),
            WasmType::Union { fields, .. } => (struct_(fields), false, None),
            WasmType::Variant { fields, union, .. } => (struct_(fields), true, Some(*union)),
            WasmType::DynamicBox(dynamic) => (
                walrus::CompositeType::Struct(walrus::StructType {
                    fields: Box::new([FieldType {
                        element_type: StorageType::Val(*dynamic),
                        mutable: true,
                    }]),
                }),
                true,
                None,
            ),
        };
        TypeDefinition {
            kind,
            is_final,
            supertype,
        }
    }

    fn remap(self, remap: &impl Fn(TypeId) -> TypeId) -> WasmType {
        let remap_fields = |fields: Vec<(EcoString, ValType)>| {
            fields
                .into_iter()
                .map(|(name, val_type)| (name, remap_val_type(&val_type, remap)))
                .collect()
        };
        match self {
            WasmType::Array(storage_type) => {
                WasmType::Array(remap_storage_type(storage_type, remap))
            }
            WasmType::Struct { name, fields } => WasmType::Struct {
                name,
                fields: remap_fields(fields),
            },
            WasmType::Union { name, fields } => WasmType::Union {
                name,
                fields: remap_fields(fields),
            },
            WasmType::Variant {
                name,
                fields,
                union,
            } => WasmType::Variant {
                name,
                fields: remap_fields(fields),
                union: remap(union),
            },
            WasmType::DynamicBox(dynamic) => WasmType::DynamicBox(remap_val_type(&dynamic, remap)),
        }
    }
}

struct TypeDefinition {
    kind: walrus::CompositeType,
    is_final: bool,
    supertype: Option<TypeId>,
}

/// The params, without the closure itself, and the results of a closure.
type ClosureSignature = (Vec<ValType>, Vec<ValType>);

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
    closure_signatures: HashMap<ClosureSignature, TypeId>,
}

impl WasmTypes {
    fn get(&self, type_: &WasmType) -> Option<TypeId> {
        self.ids.get(type_).copied()
    }

    pub(super) fn insert(&mut self, type_: WasmType, id: TypeId) {
        let _ = self.ids.insert(type_, id);
    }

    pub(super) fn closure(&self, name: &EcoString) -> Option<TypeId> {
        self.closures.get(name).copied()
    }

    pub(super) fn closure_with_signature(&self, signature: &ClosureSignature) -> Option<TypeId> {
        self.closure_signatures.get(signature).copied()
    }

    /// Adds the closure type `id` of the function type `name`, which can have
    /// the signature of another one.
    pub(super) fn insert_closure(
        &mut self,
        name: EcoString,
        signature: ClosureSignature,
        id: TypeId,
    ) {
        let _ = self.closures.insert(name, id);
        let _ = self.closure_signatures.insert(signature, id);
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
        let remap_all = |val_types: Vec<ValType>| {
            val_types
                .iter()
                .map(|val_type| remap_val_type(val_type, remap))
                .collect()
        };
        self.closure_signatures = std::mem::take(&mut self.closure_signatures)
            .into_iter()
            .map(|((params, results), id)| ((remap_all(params), remap_all(results)), remap(id)))
            .collect();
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
                    let type_index = self.declare_type(WasmType::Struct {
                        name: "Never".into(),
                        fields: vec![],
                    });
                    val_type_ref(type_index)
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
        } else if type_.is_tuple() || type_.fn_types().is_some() {
            val_type_ref(self.type_index(type_))
        } else if let Some((custom_type, _)) = self.custom_type(type_) {
            self.custom_type_val_type(type_, &custom_type)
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
        self.declare_type(WasmType::Struct { name, fields })
    }

    /// The type `type_` of the module, added when it is not there yet.
    pub(super) fn declare_type(&mut self, type_: WasmType) -> TypeId {
        match self.wasm_types.get(&type_) {
            Some(id) => id,
            None => self.add_type(type_, None),
        }
    }

    /// The type of a custom type, whose definition reserved the id `reserved`
    /// when it is in a cycle, see `custom_type_end`. A reserved id is already
    /// in other types, so it is the one of the type even when there is another
    /// type with the same key.
    pub(super) fn declare_custom_type(
        &mut self,
        type_: WasmType,
        reserved: Option<TypeId>,
    ) -> TypeId {
        match reserved {
            Some(_) => self.add_type(type_, reserved),
            None => self.declare_type(type_),
        }
    }

    fn add_type(&mut self, type_: WasmType, reserved: Option<TypeId>) -> TypeId {
        let TypeDefinition {
            kind,
            is_final,
            supertype,
        } = type_.definition();
        let types = &mut self.wasm_module.types;
        let id = match reserved {
            Some(id) => {
                let type_ = types.get_mut(id);
                *type_.kind_mut() = kind;
                type_.is_final = is_final;
                type_.supertype = supertype;
                id
            }
            None => types.add_composite(kind, is_final, supertype),
        };
        if let Some(name) = type_.name() {
            types.get_mut(id).name = Some(name.to_string());
        }
        self.wasm_types.insert(type_, id);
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
            .map(|(position, argument)| field_name(position, argument))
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
            this.declare_custom_type(WasmType::Struct { name, fields }, reserved)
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
        let placeholder =
            |id: &TypeId| (immutable_struct([val_type_ref_nullable(*id)]), true, None);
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

    fn custom_type_val_type(&mut self, type_: &Arc<Type>, custom_type: &CustomType) -> ValType {
        match custom_type {
            CustomType::External(external) => self.wasm_external_val_type(*external),
            CustomType::Runtime { .. } => {
                let representation = self.representation(type_).expect("runtime type");
                self.val_type(&representation)
            }
            CustomType::Enum { .. } => ValType::I32,
            CustomType::Array | CustomType::Struct { .. } => val_type_ref(self.type_index(type_)),
            CustomType::Union { custom_type } => {
                let struct_index = self.mono_union_supertype_index(type_, custom_type);
                if self.union_layout(type_).null().is_some() {
                    val_type_ref_nullable(struct_index)
                } else {
                    val_type_ref(struct_index)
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

/// The name of the field of the argument `argument` of a constructor, at
/// `position`.
pub(super) fn field_name(position: usize, argument: &TypedRecordConstructorArg) -> EcoString {
    match &argument.label {
        Some((_, label)) => label.clone(),
        None => position.to_string().into(),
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
