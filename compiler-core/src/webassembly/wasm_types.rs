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

/// The representation of an `Int` of any size, see `integers`.
pub(super) const EQ: ValType = ValType::Ref(RefType {
    nullable: false,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Eq),
});

/// The one of the result of an operation of it that can be too large, null.
pub(super) const EQREF: ValType = ValType::Ref(RefType {
    nullable: true,
    heap_type: HeapType::Abstract(walrus::AbstractHeapType::Eq),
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

/// The type `type_id` of the module, as the type of a value.
pub(super) fn val_type_ref(type_id: TypeId) -> ValType {
    ValType::Ref(RefType {
        nullable: false,
        heap_type: HeapType::Concrete(type_id),
    })
}

/// Like `val_type_ref`, for a value that may be null.
pub(super) fn val_type_ref_nullable(type_id: TypeId) -> ValType {
    ValType::Ref(ref_type_nullable(type_id))
}

pub(super) fn ref_type_nullable(type_id: TypeId) -> RefType {
    RefType {
        nullable: true,
        heap_type: HeapType::Concrete(type_id),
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
    Struct {
        name: EcoString,
        fields: Vec<(EcoString, ValType)>,
        kind: StructKind,
    },
    /// The box of a `Dynamic`, which has this type, see `dynamic_self_box`.
    DynamicBox(ValType),
}

#[derive(Debug, Clone, Copy, Hash, PartialEq, Eq)]
pub(super) enum StructKind {
    /// A tuple, or a custom type with one constructor.
    Final,
    /// A union, which its variants extend.
    Union,
    /// A variant of the union.
    Variant(TypeId),
}

impl WasmType {
    /// The name of the type in the module. The one of an array is not here, as
    /// the arrays of different Gleam types can be the same.
    fn name(&self) -> Option<&str> {
        match self {
            WasmType::Array(_) => None,
            WasmType::Struct { name, .. } => Some(name),
            WasmType::DynamicBox(_) => Some("DynamicBox"),
        }
    }

    fn definition(&self) -> TypeDefinition {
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
            WasmType::Struct { fields, kind, .. } => {
                let struct_ = immutable_struct(fields.iter().map(|(_, val_type)| *val_type));
                match kind {
                    StructKind::Final => (struct_, true, None),
                    StructKind::Union => (struct_, false, None),
                    StructKind::Variant(union) => (struct_, true, Some(*union)),
                }
            }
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
}

struct TypeDefinition {
    kind: walrus::CompositeType,
    is_final: bool,
    supertype: Option<TypeId>,
}

/// The params, without the closure itself, and the results of a closure.
type ClosureSignature = (Vec<ValType>, Vec<ValType>);

/// A Gleam type whose values have a type that the module declares.
#[derive(Debug, Clone)]
pub(super) enum DeclaredType {
    /// See `closure_type`.
    Function {
        arguments: Vec<Arc<Type>>,
        return_: Arc<Type>,
    },
    Data(DataType),
}

#[derive(Debug, Clone)]
pub(super) enum DataType {
    Tuple(Vec<Arc<Type>>),
    /// The array of the elements of this type.
    Array(Arc<Type>),
    /// A custom type with one constructor.
    Struct {
        type_: Arc<Type>,
        custom_type: Rc<TypedCustomType>,
    },
    Union {
        type_: Arc<Type>,
        custom_type: Rc<TypedCustomType>,
    },
}

impl DeclaredType {
    /// The qualified name of the type, with `represent` applied to the types
    /// in it. The name of an array comes only from its elements, as more than
    /// one external type can be the array.
    fn name(&self, represent: impl Fn(&Arc<Type>) -> Arc<Type>) -> EcoString {
        match self {
            DeclaredType::Function { arguments, return_ } => qualified_function_type_name(
                &arguments.iter().map(&represent).collect_vec(),
                &represent(return_),
            ),
            DeclaredType::Data(DataType::Tuple(elements)) => {
                qualified_type_name(&type_::tuple(elements.iter().map(represent).collect()))
            }
            DeclaredType::Data(DataType::Array(element)) => {
                ecow::eco_format!("Array({})", qualified_type_name(&represent(element)))
            }
            DeclaredType::Data(DataType::Struct { type_, .. } | DataType::Union { type_, .. }) => {
                qualified_type_name(&represent(type_))
            }
        }
    }

    /// The number of types in the rec group of the type.
    fn member_count(&self) -> usize {
        match self {
            // The closure and its code.
            DeclaredType::Function { .. } => 2,
            DeclaredType::Data(_) => 1,
        }
    }
}

/// A type of a graph of types, see `define_types`.
struct TypeNode {
    /// See `Generator::canonical_name`.
    name: EcoString,
    type_: DeclaredType,
}

/// The types that the module declares.
#[derive(Default)]
pub(super) struct WasmTypes {
    ids: IndexMap<WasmType, TypeId>,
    /// The type of each `DeclaredType`, by its canonical name. The one of a
    /// function is its closure.
    declared: HashMap<EcoString, TypeId>,
    /// The canonical name of each `DeclaredType`, by its name.
    canonical_names: HashMap<EcoString, EcoString>,
    /// The closures of the function types that are not recursive.
    closure_signatures: HashMap<ClosureSignature, TypeId>,
}

impl WasmTypes {
    pub(super) fn insert(&mut self, type_: WasmType, id: TypeId) {
        let _ = self.ids.insert(type_, id);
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
                    let type_id = self.declare_type(WasmType::Struct {
                        name: "Never".into(),
                        fields: vec![],
                        kind: StructKind::Final,
                    });
                    val_type_ref(type_id)
                }
            }
        } else if type_.is_utf_codepoint() {
            ValType::I32
        } else if type_.is_int() {
            self.base.program_int.val_type()
        } else if type_.is_float() {
            self.base.float.val_type()
        } else if type_.is_string() {
            self.base.string.val_type()
        } else if let Some(types) = type_.tuple_types() {
            val_type_ref(self.tuple_record(types).type_id)
        } else if let Some((params, return_)) = type_.fn_types() {
            val_type_ref(self.closure_type(params, return_).type_id)
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            self.custom_type_val_type(type_, &custom_type, &args)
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

    pub(super) fn type_id(&mut self, type_: &Arc<Type>) -> TypeId {
        if let Some(representation) = self.representation(type_) {
            self.type_id(&representation)
        } else if type_.is_string() {
            panic!("a string has no type index")
        } else if let Some(types) = type_.tuple_types() {
            self.tuple_record(types).type_id
        } else if let Some((params, return_)) = type_.fn_types() {
            self.closure_type(params, return_).type_id
        } else if let Some((custom_type, args)) = self.custom_type(type_) {
            match custom_type {
                CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Enum { .. } => {
                    panic!("external/enum types should not reach code generation")
                }
                CustomType::Array => {
                    let element = args.first().expect("array element type");
                    self.array_type_id(element)
                }
                CustomType::Struct { custom_type } => self.struct_type_id(type_, &custom_type),
                CustomType::Union { custom_type } => {
                    if let Some(index) = type_.custom_type_inferred_variant() {
                        let index = index as usize;
                        let record = self.variant_record(type_, &custom_type, index, &args);
                        record.type_id
                    } else {
                        self.union_type_id(type_, &custom_type)
                    }
                }
            }
        } else {
            panic!("unexpected type should not reach code generation: {type_:?}");
        }
    }

    /// The type `type_` of the module, added when it is not there yet.
    pub(super) fn declare_type(&mut self, type_: WasmType) -> TypeId {
        match self.wasm_types.ids.get(&type_) {
            Some(id) => *id,
            None => self.add_type(type_),
        }
    }

    fn add_type(&mut self, type_: WasmType) -> TypeId {
        let TypeDefinition {
            kind,
            is_final,
            supertype,
        } = type_.definition();
        let types = &mut self.wasm_module.types;
        let id = types.add_composite(kind, is_final, supertype);
        if let Some(name) = type_.name() {
            types.get_mut(id).name = Some(name.to_string());
        }
        self.wasm_types.insert(type_, id);
        id
    }

    /// The type of `type_`, whose types, with the ones that it references, are
    /// added when they are not there yet.
    pub(super) fn declared_type_id(&mut self, type_: DeclaredType) -> TypeId {
        let name = type_.name(Arc::clone);
        let canonical_name = match self.wasm_types.canonical_names.get(&name) {
            Some(canonical_name) => canonical_name.clone(),
            None => {
                let canonical_name = self.canonical_name(&type_);
                let names = &mut self.wasm_types.canonical_names;
                let _ = names.insert(name, canonical_name.clone());
                canonical_name
            }
        };
        if let Some(id) = self.wasm_types.declared.get(&canonical_name) {
            return *id;
        }
        self.define_types(TypeNode {
            name: canonical_name.clone(),
            type_,
        });
        *self
            .wasm_types
            .declared
            .get(&canonical_name)
            .expect("defined type")
    }

    /// The name of `type_` with the external types represented by the runtime
    /// replaced by their representation, so the types with the same values
    /// have the same name.
    fn canonical_name(&self, type_: &DeclaredType) -> EcoString {
        type_.name(|type_| self.represent(type_))
    }

    /// `type_`, if its values have a type that the module declares for it. A
    /// type that is too large has none, see `val_type`.
    fn declared_type(&self, type_: &Arc<Type>) -> Option<DeclaredType> {
        let mut size = TYPE_SIZE_LIMIT;
        if is_type_too_large(type_, TYPE_DEPTH_LIMIT, &mut size) {
            return None;
        }
        if let Some(representation) = self.representation(type_) {
            return self.declared_type(&representation);
        }
        if let Some(elements) = type_.tuple_types() {
            return Some(DeclaredType::Data(DataType::Tuple(elements)));
        }
        if let Some((arguments, return_)) = type_.fn_types() {
            return Some(DeclaredType::Function { arguments, return_ });
        }
        let (custom_type, arguments) = self.custom_type(type_)?;
        let type_ = type_.clone();
        let data = match custom_type {
            CustomType::Array => {
                DataType::Array(arguments.first().expect("array element type").clone())
            }
            CustomType::Struct { custom_type } => DataType::Struct { type_, custom_type },
            CustomType::Union { custom_type } => DataType::Union { type_, custom_type },
            CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Enum { .. } => {
                return None;
            }
        };
        Some(DeclaredType::Data(data))
    }

    /// The types that the definition of `type_` references. The fields that
    /// are only in some variants of a union are in the structs of the
    /// variants, which no type references.
    fn referenced_types(&self, type_: &DeclaredType) -> Vec<Arc<Type>> {
        match type_ {
            DeclaredType::Function { arguments, return_ } => {
                arguments.iter().chain([return_]).cloned().collect()
            }
            DeclaredType::Data(DataType::Tuple(elements)) => elements.clone(),
            DeclaredType::Data(DataType::Array(element)) => vec![element.clone()],
            DeclaredType::Data(DataType::Struct { type_, custom_type }) => self
                .struct_fields(custom_type, &type_arguments(type_))
                .into_iter()
                .map(|field| field.type_)
                .collect(),
            DeclaredType::Data(DataType::Union { type_, custom_type }) => self
                .union_shared_fields(type_, custom_type)
                .into_iter()
                .map(|(_, type_)| type_)
                .collect(),
        }
    }

    /// Whether the definition of the custom type `type_` references a closure that
    /// takes or gives the same custom type, whatever its arguments. It can then be
    /// in the rec group of the closure, see `define_types`, where two structs with
    /// the same fields are different types.
    pub(super) fn is_in_group_of_function(&self, type_: &Arc<Type>) -> bool {
        let Some(custom_type) = type_.named_type_name() else {
            return false;
        };
        let mut seen = HashSet::new();
        let mut pending = vec![(type_.clone(), false)];
        while let Some((type_, in_function)) = pending.pop() {
            if in_function && type_.named_type_name().as_ref() == Some(&custom_type) {
                return true;
            }
            let Some(type_) = self.declared_type(&type_) else {
                continue;
            };
            if !seen.insert((self.canonical_name(&type_), in_function)) {
                continue;
            }
            let in_function = in_function || matches!(type_, DeclaredType::Function { .. });
            pending.extend(
                self.referenced_types(&type_)
                    .into_iter()
                    .map(|type_| (type_, in_function)),
            );
        }
        false
    }

    /// Defines the type of `root` and the types that it references that are
    /// not defined yet. The types that reference each other, which are the
    /// strongly connected components of the graph of the types, are in a rec
    /// group with only them. So the rec group of a type is the same whatever
    /// the types that the program uses first, and two programs can exchange
    /// values.
    fn define_types(&mut self, root: TypeNode) {
        let mut graph = petgraph::graph::DiGraph::new();
        let mut nodes = HashMap::new();
        let name = root.name.clone();
        let root = graph.add_node(root);
        let _ = nodes.insert(name, root);
        let mut pending = vec![root];
        while let Some(index) = pending.pop() {
            let node: &TypeNode = graph.node_weight(index).expect("type");
            for referenced in self.referenced_types(&node.type_) {
                let Some(type_) = self.declared_type(&referenced) else {
                    continue;
                };
                let name = self.canonical_name(&type_);
                if self.wasm_types.declared.contains_key(&name) {
                    continue;
                }
                let referenced = *nodes.entry(name.clone()).or_insert_with(|| {
                    let referenced = graph.add_node(TypeNode { name, type_ });
                    pending.push(referenced);
                    referenced
                });
                let _ = graph.update_edge(index, referenced, ());
            }
        }
        // Each component comes after the ones that it references.
        for component in petgraph::algo::tarjan_scc(&graph) {
            let is_recursive = component
                .iter()
                .any(|index| component.len() > 1 || graph.contains_edge(*index, *index));
            let types = component
                .iter()
                .map(|index| graph.node_weight(*index).expect("type"));
            if is_recursive {
                let _ =
                    self.define_rec_group(&types.sorted_by_key(|node| &node.name).collect_vec());
            } else {
                types.for_each(|node| self.define_type(node));
            }
        }
    }

    /// Defines the type of `node`, which only references types that are
    /// defined.
    fn define_type(&mut self, node: &TypeNode) {
        let id = match &node.type_ {
            DeclaredType::Function { arguments, return_ } => {
                let signature = self.closure_signature(arguments, return_);
                let Some(id) = self.wasm_types.closure_signatures.get(&signature) else {
                    let id = self.define_rec_group(&[node]);
                    let _ = self.wasm_types.closure_signatures.insert(signature, id);
                    return;
                };
                *id
            }
            DeclaredType::Data(data) => {
                let type_ = self.data_type(data);
                let id = self.declare_type(type_);
                if self.wasm_module.types.get(id).name.is_none() {
                    self.wasm_module.types.get_mut(id).name = self.array_name(data);
                }
                id
            }
        };
        let _ = self.wasm_types.declared.insert(node.name.clone(), id);
    }

    /// Defines the types of `nodes`, which reference each other, in a rec group
    /// with only them, in this order. Each one has its own type, even when it
    /// has the fields of another one. Returns the id of the first.
    fn define_rec_group(&mut self, nodes: &[&TypeNode]) -> TypeId {
        // The definitions are made with placeholders, as making them needs the
        // generator, and the ids of a rec group are known only while it is
        // added.
        let count = nodes.iter().map(|node| node.type_.member_count()).sum();
        let placeholders = self.wasm_module.types.add_rec_group(count, |ids| {
            // It references itself, so no other type is equal to it.
            let placeholder = |id: &TypeId| (immutable_struct([val_type_ref(*id)]), true, None);
            ids.iter().map(placeholder).collect()
        });
        self.insert_declared(nodes, &placeholders);
        let mut definitions = Vec::with_capacity(count);
        let mut names = Vec::with_capacity(count);
        for node in nodes {
            match &node.type_ {
                DeclaredType::Function { arguments, return_ } => {
                    let position = definitions.len();
                    let id = |position: usize| *placeholders.get(position).expect("placeholder");
                    let signature = self.closure_signature(arguments, return_);
                    definitions.extend(closure_definitions(
                        id(position),
                        id(position + 1),
                        signature,
                    ));
                    let name = qualified_function_type_name(arguments, return_).replace(" ", "");
                    names.push(Some(name.to_string()));
                    names.push(Some(format!("{name}::code")));
                }
                DeclaredType::Data(data) => {
                    let type_ = self.data_type(data);
                    definitions.push(type_.definition());
                    names.push(type_.name().map(str::to_string).or(self.array_name(data)));
                }
            }
        }
        let types = &mut self.wasm_module.types;
        let ids = types.add_rec_group(count, |ids| {
            let remap: HashMap<_, _> = placeholders.iter().copied().zip(ids).collect();
            let remap = |id: TypeId| remap.get(&id).map_or(id, |id| **id);
            definitions
                .into_iter()
                .map(|definition| {
                    let kind = remap_composite_type(&definition.kind, &remap);
                    (kind, definition.is_final, definition.supertype.map(remap))
                })
                .collect()
        });
        for placeholder in placeholders {
            types.delete(placeholder);
        }
        for (id, name) in ids.iter().zip(names) {
            types.get_mut(*id).name = name;
        }
        self.insert_declared(nodes, &ids);
        *ids.first().expect("rec group with types")
    }

    /// Records the types of `nodes`, whose members in their rec group are
    /// `members`.
    fn insert_declared(&mut self, nodes: &[&TypeNode], members: &[TypeId]) {
        let mut position = 0;
        for node in nodes {
            let id = *members.get(position).expect("member of the rec group");
            let _ = self.wasm_types.declared.insert(node.name.clone(), id);
            position += node.type_.member_count();
        }
    }

    fn closure_signature(
        &mut self,
        arguments: &[Arc<Type>],
        return_: &Arc<Type>,
    ) -> ClosureSignature {
        let params = self.val_types(arguments.iter().cloned());
        let results = self.val_types([return_.clone()]);
        (params, results)
    }

    fn data_type(&mut self, type_: &DataType) -> WasmType {
        match type_ {
            DataType::Tuple(elements) => self.tuple_type(elements),
            DataType::Array(element) => WasmType::Array(StorageType::Val(self.val_type(element))),
            DataType::Struct { type_, custom_type } => {
                let fields = self.struct_fields(custom_type, &type_arguments(type_));
                let names = field_names(constructor_at(custom_type, 0));
                WasmType::Struct {
                    name: self.type_pretty_name(type_),
                    fields: self.stored_types(&fields, names),
                    kind: StructKind::Final,
                }
            }
            DataType::Union { type_, custom_type } => self.union_type(type_, custom_type),
        }
    }

    /// The name in the module of the type of `type_`, if it is an array. The
    /// other types have theirs in `WasmType`.
    fn array_name(&self, type_: &DataType) -> Option<String> {
        match type_ {
            DataType::Array(element) => {
                Some(format!("Array({})", self.type_pretty_name(element)).replace(" ", ""))
            }
            DataType::Tuple(_) | DataType::Struct { .. } | DataType::Union { .. } => None,
        }
    }

    /// The struct of `type_`, whose only constructor is the one of
    /// `custom_type`.
    pub(super) fn struct_type_id(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
    ) -> TypeId {
        self.declared_type_id(DeclaredType::Data(DataType::Struct {
            type_: type_.clone(),
            custom_type: custom_type.clone(),
        }))
    }

    fn custom_type_val_type(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &CustomType,
        args: &[Arc<Type>],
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
                val_type_ref(self.array_type_id(element))
            }
            CustomType::Struct { custom_type } => {
                val_type_ref(self.struct_type_id(type_, custom_type))
            }
            CustomType::Union { custom_type } => {
                let struct_id = self.union_type_id(type_, custom_type);
                if self.union_layout(type_).null().is_some() {
                    val_type_ref_nullable(struct_id)
                } else {
                    val_type_ref(struct_id)
                }
            }
        }
    }

    pub(super) fn is_ref_non_null(&self, type_: &Arc<Type>) -> bool {
        if let Some(representation) = self.representation(type_) {
            return self.is_ref_non_null(&representation);
        }
        type_.is_string()
            || (type_.is_int() && self.base.program_int == ProgramInt::Big)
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

/// The definitions of the closure type `type_id` and of its code, `code_type_id`,
/// see `closure_type`.
fn closure_definitions(
    type_id: TypeId,
    code_type_id: TypeId,
    (params, results): ClosureSignature,
) -> [TypeDefinition; 2] {
    let params = iter::once(val_type_ref(type_id)).chain(params);
    [
        TypeDefinition {
            kind: immutable_struct([val_type_ref(code_type_id)]),
            is_final: false,
            supertype: None,
        },
        TypeDefinition {
            kind: walrus::CompositeType::Function(walrus::FunctionType::new(
                params.collect(),
                results.into_boxed_slice(),
            )),
            is_final: true,
            supertype: None,
        },
    ]
}

/// The names of the fields of `constructor`.
pub(super) fn field_names(constructor: &TypedRecordConstructor) -> impl Iterator<Item = EcoString> {
    constructor
        .arguments
        .iter()
        .enumerate()
        .map(|(position, argument)| field_name(position, argument))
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
