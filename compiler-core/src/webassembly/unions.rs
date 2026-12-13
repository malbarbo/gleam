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

/// The functions that an operation, such as the equality, has for each variant
/// of a union, except for the one represented by null.
pub(super) enum UnionFunctions {
    /// The values that are not null are of one variant.
    Only(VariantFunction),
    /// The structs start with the tag of the variant, its index, which is also
    /// in `union`, the struct of the union.
    Tagged {
        union: TypeId,
        variants: Vec<(usize, VariantFunction)>,
    },
}

#[derive(Clone, Copy)]
pub(super) struct VariantFunction {
    /// The struct of the variant.
    type_index: TypeId,
    function: FunctionId,
}

impl Instructions<'_, '_> {
    /// Stores the tag of the union value `value` in the local `tag`, when the
    /// union has tags. The value is not null.
    pub(super) fn union_tag(
        &mut self,
        functions: &UnionFunctions,
        value: LocalId,
        tag: LocalId,
    ) -> &mut Self {
        match functions {
            UnionFunctions::Only(_) => self,
            UnionFunctions::Tagged { union, .. } => self
                .local_get(value)
                .ref_as_non_null()
                .struct_get(*union, 0)
                .local_set(tag),
        }
    }

    /// Returns the result of the function of the variant whose tag is in the
    /// local `tag`, with the arguments that `arguments` pushes. It receives the
    /// struct of the variant, to which the value has to be cast.
    pub(super) fn union_tail_call(
        &mut self,
        functions: UnionFunctions,
        tag: LocalId,
        arguments: impl Fn(&mut Instructions<'_, '_>, TypeId),
    ) -> &mut Self {
        let call = |instructions: &mut Instructions<'_, '_>, variant: VariantFunction| {
            arguments(instructions, variant.type_index);
            let _ = instructions.return_call(variant.function);
        };
        match functions {
            UnionFunctions::Only(variant) => {
                call(self, variant);
                self
            }
            UnionFunctions::Tagged { variants, .. } => {
                for (index, variant) in variants {
                    let _ = self
                        .local_get(tag)
                        .i32_const(index as i32)
                        .i32_eq()
                        .if_(|then| call(then, variant));
                }
                self.unreachable()
            }
        }
    }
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
            CustomType::External(_)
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
            shared_fields.push((field_name(*pos, arg), self.val_type(type_)));
        }

        let shared_fields = layout.with_tag(shared_fields);
        let name = custom_type.name.clone();
        self.custom_type_end(custom_type_key, |this, reserved| {
            let union = WasmType::Union {
                name,
                fields: shared_fields,
            };
            this.declare_custom_type(union, reserved)
        })
    }

    /// The struct of the constructor `constructor`, at `index` of the union
    /// `type_`, with the fields `types` where `layout` says.
    pub(super) fn union_subtype_index(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        constructor: &TypedRecordConstructor,
        types: &[Arc<Type>],
        layout: &UnionFieldLayout,
        index: usize,
    ) -> TypeId {
        let union = self.mono_union_supertype_index(type_, custom_type);
        let val_types = self.val_types(types.iter().cloned());
        let fields = constructor
            .arguments
            .iter()
            .enumerate()
            .map(|(position, argument)| field_name(position, argument))
            .zip(val_types)
            .zip(layout.fields(index))
            .filter_map(|(field, index)| Some(((*index)?, field)))
            .sorted_by_key(|(index, _)| *index)
            .map(|(_, field)| field)
            .collect();
        let fields = layout.with_tag(fields);
        let name = ecow::eco_format!("{}.{}", self.type_pretty_name(type_), constructor.name);
        self.declare_type(WasmType::Variant {
            name,
            fields,
            union,
        })
    }

    /// The functions of the variants of the union `type_`, which `function`
    /// gives for the index, the constructor and the record of each one.
    pub(super) fn union_functions(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
        mut function: impl FnMut(&mut Self, usize, &TypedRecordConstructor, Record) -> FunctionId,
    ) -> UnionFunctions {
        let union = self.mono_union_supertype_index(type_, custom_type);
        let mut variant = |this: &mut Self, index| {
            let record = this.variant_record(type_, custom_type, index, args);
            VariantFunction {
                type_index: record.type_index,
                function: function(this, index, constructor_at(custom_type, index), record),
            }
        };
        match self.union_layout(type_).tag {
            UnionTag::NullOrOther { other, .. } => UnionFunctions::Only(variant(self, other)),
            UnionTag::Tagged { null } => UnionFunctions::Tagged {
                union,
                variants: (0..custom_type.constructors.len())
                    .filter(|index| Some(*index) != null)
                    .map(|index| (index, variant(self, index)))
                    .collect(),
            },
        }
    }

    /// Replaces the record of type `type_` on the stack by its field `index`. The
    /// field of a union is read from its variant, when `type_` infers it, or
    /// else from the struct of the union, which has the fields shared by all the
    /// variants.
    pub(super) fn record_field_get(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        index: u64,
    ) {
        let (custom_type, args) = self.custom_type_expect(type_);
        let _ = match custom_type {
            CustomType::Struct { custom_type } => {
                let record = self.struct_record(type_, &custom_type, &args);
                instructions.field_get(record.type_index, record.field(index as usize).index)
            }
            CustomType::Union { custom_type } => {
                if let Some(variant) = type_.custom_type_inferred_variant() {
                    let variant = variant as usize;
                    let record = self.variant_record(type_, &custom_type, variant, &args);
                    self.constructed(type_, variant);
                    let field = record.field(index as usize).index;
                    instructions.variant_field_get(record.type_index, field)
                } else {
                    let union = self.mono_union_supertype_index(type_, &custom_type);
                    instructions.field_get(union, self.union_layout(type_).shared_field(index))
                }
            }
            CustomType::External(_)
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. } => panic!("a type without fields: {type_:?}"),
        };
    }
}
