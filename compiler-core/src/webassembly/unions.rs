// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The custom types with more than one constructor, at least one of them with
//! fields: a supertype with the fields that all the constructors share, and a
//! subtype for each one, see `UnionFieldLayout`.

use super::*;

/// Maps Gleam field positions to wasm struct field indices for an
/// instantiation of a union type. Shared fields come first (after the tag,
/// when there is one), then variant-specific fields. A field of a unit type is
/// not stored, see `Generator::is_unit`.
#[derive(Debug, Clone)]
pub(super) struct UnionFieldLayout {
    pub(super) tag: UnionTag,
    /// The positions of the shared fields that are stored, in the order of
    /// their fields in the structs.
    shared_positions: Vec<usize>,
    field_indices: Vec<Vec<Option<u32>>>,
}

/// How a value tells its variant. The variants are given by the indexes of
/// their constructors.
#[derive(Debug, Clone, Copy)]
pub(super) enum UnionTag {
    /// The structs start with a field with the index of the variant. The
    /// variant `null`, the only one without stored fields, when there is one,
    /// is represented by null.
    Tagged { null: Option<usize> },
    /// The variant `null` is represented by null, and the only other one,
    /// `other`, by a struct without a tag.
    NullOrOther { null: usize, other: usize },
}

impl UnionFieldLayout {
    /// The index of the variant represented by null.
    pub(super) fn null(&self) -> Option<usize> {
        match self.tag {
            UnionTag::Tagged { null } => null,
            UnionTag::NullOrOther { null, .. } => Some(null),
        }
    }

    /// Whether the structs start with the index of the variant.
    pub(super) fn is_tagged(&self) -> bool {
        matches!(self.tag, UnionTag::Tagged { .. })
    }

    /// The layout of `custom_type`, where `units` tells, for each argument of
    /// each constructor, whether it has a unit type.
    fn compute(custom_type: &TypedCustomType, units: &[Vec<bool>]) -> UnionFieldLayout {
        let constructors = &custom_type.constructors;
        // Find shared fields: same position, same label, same type across ALL variants
        let min_fields = constructors
            .iter()
            .map(|c| c.arguments.len())
            .min()
            .unwrap_or(0);
        let first_constructor = constructors.first().expect("union to have constructors");
        let mut shared_positions = vec![];
        for (pos, first_arg) in first_constructor
            .arguments
            .iter()
            .enumerate()
            .take(min_fields)
        {
            let first_label = first_arg.label.as_ref().map(|(_, l)| l);
            let is_shared = constructors.iter().skip(1).all(|c| {
                c.arguments.get(pos).is_some_and(|arg| {
                    let label = arg.label.as_ref().map(|(_, l)| l);
                    label == first_label && arg.type_.same_as(&first_arg.type_)
                })
            });
            let is_unit = units
                .first()
                .and_then(|units| units.get(pos))
                .is_some_and(|unit| *unit);
            if is_shared && !is_unit {
                shared_positions.push(pos);
            }
        }

        let null = units
            .iter()
            .positions(|units| units.iter().all(|unit| *unit))
            .exactly_one()
            .ok();
        let tag = match null {
            Some(null) if constructors.len() == 2 => UnionTag::NullOrOther {
                null,
                other: 1 - null,
            },
            _ => UnionTag::Tagged { null },
        };
        let first_field = u32::from(matches!(tag, UnionTag::Tagged { .. }));

        let field_indices = units
            .iter()
            .map(|units| {
                let mut next_specific = first_field + shared_positions.len() as u32;
                units
                    .iter()
                    .enumerate()
                    .map(|(pos, unit)| {
                        if *unit {
                            None
                        } else if let Some(shared_idx) =
                            shared_positions.iter().position(|&p| p == pos)
                        {
                            Some(first_field + shared_idx as u32)
                        } else {
                            next_specific += 1;
                            Some(next_specific - 1)
                        }
                    })
                    .collect()
            })
            .collect();

        UnionFieldLayout {
            tag,
            shared_positions,
            field_indices,
        }
    }

    /// The tag field, followed by `fields`, the fields of a struct of the
    /// union.
    fn with_tag(&self, fields: Vec<(EcoString, ValType)>) -> Vec<(EcoString, ValType)> {
        if self.is_tagged() {
            iter::once(("tag".into(), ValType::I32))
                .chain(fields)
                .collect()
        } else {
            fields
        }
    }

    pub(super) fn fields(&self, variant: usize) -> &[Option<u32>] {
        self.field_indices
            .get(variant)
            .expect("variant field indices")
    }

    pub(super) fn shared_field(&self, pos: u64) -> Option<u32> {
        self.fields(0)
            .get(pos as usize)
            .copied()
            .expect("shared field index")
    }

    pub(super) fn field(&self, variant: usize, pos: u64) -> Option<u32> {
        self.fields(variant)
            .get(pos as usize)
            .copied()
            .expect("field index")
    }
}

impl<'a> Generator<'a> {
    pub(super) fn union_layout(&self, type_: &Arc<Type>) -> UnionFieldLayout {
        let (_, _, args) = type_
            .named_type_information()
            .expect("named type information");
        match self.types.get(type_).expect("union type") {
            CustomType::Union { custom_type } => {
                let units = custom_type
                    .constructors
                    .iter()
                    .map(|constructor| {
                        Monomorphizer::variant_constructor(custom_type, constructor, &args)
                            .iter()
                            .map(|type_| self.is_unit(type_))
                            .collect()
                    })
                    .collect_vec();
                UnionFieldLayout::compute(custom_type, &units)
            }
            CustomType::External { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. }
            | CustomType::Struct { .. } => {
                panic!("expected union type")
            }
        }
    }

    pub(super) fn mono_union_supertype_index(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
    ) -> TypeId {
        let custom_type_key = qualified_type_name(type_);
        if let Some(id) = self.custom_type_begin(&custom_type_key) {
            return id;
        }
        let layout = self.union_layout(type_);
        let first = custom_type
            .constructors
            .first()
            .expect("union to have constructors");
        let args = type_
            .named_type_information()
            .map(|(_, _, a)| a)
            .unwrap_or_default();
        let types = Monomorphizer::variant_constructor(custom_type, first, &args);

        let mut shared_fields = Vec::with_capacity(layout.shared_positions.len());
        for pos in &layout.shared_positions {
            let arg = first.arguments.get(*pos).expect("shared field");
            let type_ = types.get(*pos).expect("shared field");
            let label = if let Some((_, label)) = &arg.label {
                label.clone()
            } else {
                pos.to_string().into()
            };
            shared_fields.push((label, self.val_type(type_)));
        }

        let shared_fields = layout.with_tag(shared_fields);
        let name = custom_type.name.clone();
        self.custom_type_end(custom_type_key, |this, reserved| {
            let key = WasmType::union(name.clone(), shared_fields.clone(), None);
            if reserved.is_none()
                && let Some(id) = this.wasm_types.get(&key)
            {
                return id;
            }
            let id = this.union_type_add(&name, &shared_fields, None, reserved);
            this.wasm_types.insert(key, id);
            id
        })
    }

    /// The supertype and subtype of the constructor at `index` of the
    /// union `type_`, and the types of its fields. Records that the program
    /// constructs values of the constructor, see `constructed`.
    pub(super) fn mono_union_subtype_index(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        index: usize,
        args: &[Arc<Type>],
    ) -> (TypeId, TypeId, Vec<Arc<Type>>) {
        let result = self.union_subtype_index(type_, custom_type, index, args);
        self.constructed(type_, index);
        result
    }

    /// Like `mono_union_subtype_index`, without recording that the program
    /// constructs values of the constructor, for the functions of a
    /// constructor, which only read its values (see
    /// `get_function_constructor`).
    pub(super) fn union_subtype_index(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        index: usize,
        args: &[Arc<Type>],
    ) -> (TypeId, TypeId, Vec<Arc<Type>>) {
        let layout = self.union_layout(type_);
        let supertype_index = self.mono_union_supertype_index(type_, custom_type);
        let constructor = constructor_at(custom_type, index);
        let types = Monomorphizer::variant_constructor(custom_type, constructor, args);

        let field_indices = layout.fields(index);
        let val_types = self.val_types(types.iter().cloned());
        let mut fields: Vec<(u32, EcoString, ValType)> = constructor
            .arguments
            .iter()
            .zip(val_types.iter())
            .enumerate()
            .filter_map(|(pos, (arg, val_type))| {
                let label = if let Some((_, label)) = &arg.label {
                    label.clone()
                } else {
                    pos.to_string().into()
                };
                let idx = field_indices.get(pos).copied().expect("field index")?;
                Some((idx, label, *val_type))
            })
            .collect();
        fields.sort_by_key(|(idx, _, _)| *idx);
        let fields = layout.with_tag(
            fields
                .into_iter()
                .map(|(_, label, val_type)| (label, val_type))
                .collect(),
        );

        let mut name = self.type_pretty_name(type_);
        name += ".";
        name += constructor.name.clone();

        let key = WasmType::union(name.clone(), fields.clone(), Some(supertype_index));
        let type_index = if let Some(id) = self.wasm_types.get(&key) {
            id
        } else {
            let id = self.union_type_add(&name, &fields, Some(supertype_index), None);
            self.wasm_types.insert(key, id);
            id
        };
        (supertype_index, type_index, types)
    }

    fn union_type_add(
        &mut self,
        name: &EcoString,
        fields: &[(EcoString, ValType)],
        supertype: Option<TypeId>,
        reserved: Option<TypeId>,
    ) -> TypeId {
        let walrus_fields: Vec<FieldType> = fields
            .iter()
            .map(|(_, vt)| FieldType {
                element_type: StorageType::Val(*vt),
                mutable: false,
            })
            .collect();
        // Supertypes are not final (open for subtyping). Subtypes are final.
        let is_final = supertype.is_some();
        let comp = walrus::CompositeType::Struct(walrus::StructType {
            fields: walrus_fields.into_boxed_slice(),
        });
        let id = self.composite_type_add(comp, is_final, supertype, reserved);
        self.wasm_module.types.get_mut(id).name = Some(name.to_string());
        id
    }

    /// Replaces the value of the union type `type_` on the stack by its field
    /// `index`, from its variant, when `type_` infers it, or else from the
    /// supertype, which has the fields shared by all the variants.
    pub(super) fn union_field_get(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
        index: u64,
    ) {
        let layout = self.union_layout(type_);
        if let Some(variant) = type_.custom_type_inferred_variant() {
            let variant = variant as usize;
            let (_, type_index, _) =
                self.mono_union_subtype_index(type_, custom_type, variant, args);
            let field_index = layout.field(variant, index);
            let _ = instructions.variant_field_get(type_index, field_index);
        } else {
            let supertype_index = self.mono_union_supertype_index(type_, custom_type);
            let field_index = layout.shared_field(index);
            let _ = instructions.field_get(supertype_index, field_index);
        }
    }
}
