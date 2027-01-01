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

/// Which variant of a union is represented by null, when it is the only one of
/// its kind.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NullVariant {
    /// The one without stored fields, such as `Error(Nil)` of `Result(Int, Nil)`.
    NoStoredFields,
    /// The one declared without fields, such as `None`. It does not depend on
    /// the type arguments, so in a session a value whose type is not known yet
    /// has the representation of the type that it gets later.
    NoFields,
}

/// The functions that an operation, such as the equality, has for each variant
/// of a union, except for the one represented by null.
pub(super) enum UnionFunctions {
    /// The values that are not null are of one variant.
    Only(VariantFunction),
    /// The structs start with the tag of the variant, its index, which is also
    /// in `union`, the struct of the union. `tag` is a local for it.
    Tagged {
        union: TypeId,
        tag: LocalId,
        variants: Vec<(usize, VariantFunction)>,
    },
}

#[derive(Clone, Copy)]
pub(super) struct VariantFunction {
    /// The struct of the variant.
    type_id: TypeId,
    function: FunctionId,
}

impl Instructions<'_, '_> {
    /// Replaces the value on the stack, of the struct `union` of a union with
    /// tags, by its tag, which `UnionFieldLayout::with_tag` puts first.
    pub(super) fn union_tag_get(&mut self, union: TypeId) -> &mut Self {
        self.struct_get(union, 0)
    }

    /// Stores the tag of the union value `value`, which is not null, in the local
    /// of `functions`, if they have one.
    pub(super) fn union_tag(&mut self, functions: &UnionFunctions, value: LocalId) -> &mut Self {
        match functions {
            UnionFunctions::Only(_) => self,
            UnionFunctions::Tagged { union, tag, .. } => self
                .local_get(value)
                .ref_as_non_null()
                .union_tag_get(*union)
                .local_set(*tag),
        }
    }

    /// Returns the result of the function of the variant whose tag is in the
    /// local of `functions`, called with `values`, the union values cast to the
    /// variant, and with the other arguments, `rest`.
    pub(super) fn union_tail_call(
        &mut self,
        functions: UnionFunctions,
        values: &[LocalId],
        rest: &[LocalId],
    ) -> &mut Self {
        let call = |instructions: &mut Instructions<'_, '_>, variant: VariantFunction| {
            for value in values {
                let _ = instructions
                    .local_get(*value)
                    .ref_cast_non_null(HeapType::Concrete(variant.type_id));
            }
            for argument in rest {
                let _ = instructions.local_get(*argument);
            }
            let _ = instructions.return_call(variant.function);
        };
        match functions {
            UnionFunctions::Only(variant) => {
                call(self, variant);
                self
            }
            UnionFunctions::Tagged { tag, variants, .. } => {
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
    fn compute(
        custom_type: &TypedCustomType,
        units: &[Vec<bool>],
        null_variant: NullVariant,
    ) -> UnionFieldLayout {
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
            .positions(|units| match null_variant {
                NullVariant::NoStoredFields => units.iter().all(|unit| *unit),
                NullVariant::NoFields => units.is_empty(),
            })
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
    fn null_variant(&self) -> NullVariant {
        #[cfg(test)]
        if tests::has_session_layout() {
            return NullVariant::NoFields;
        }
        if self.session.is_some() {
            NullVariant::NoFields
        } else {
            NullVariant::NoStoredFields
        }
    }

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
                UnionFieldLayout::compute(custom_type, &units, self.null_variant())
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

    pub(super) fn union_type_id(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
    ) -> TypeId {
        self.declared_type_id(DeclaredType::Data(DataType::Union {
            type_: type_.clone(),
            custom_type: custom_type.clone(),
        }))
    }

    /// The struct that the variants of the union `type_` extend.
    pub(super) fn union_type(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
    ) -> WasmType {
        let fields = self
            .union_shared_fields(type_, custom_type)
            .into_iter()
            .map(|(name, type_)| (name, self.val_type(&type_)))
            .collect();
        WasmType::Struct {
            name: custom_type.name.clone(),
            fields: self.union_layout(type_).with_tag(fields),
            kind: StructKind::Union,
        }
    }

    /// The fields that all the variants of the union `type_` share, which are
    /// the ones in the struct that they extend.
    pub(super) fn union_shared_fields(
        &self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
    ) -> Vec<(EcoString, Arc<Type>)> {
        let first = constructor_at(custom_type, 0);
        let types = Monomorphizer::variant_constructor(custom_type, first, &type_arguments(type_));
        self.union_layout(type_)
            .shared_positions
            .iter()
            .map(|position| {
                let argument = first.arguments.get(*position).expect("shared field");
                let type_ = types.get(*position).expect("shared field");
                (field_name(*position, argument), type_.clone())
            })
            .collect()
    }

    /// The struct of the constructor `constructor` of the union `type_`, with
    /// `fields`.
    pub(super) fn variant_type_id(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
        constructor: &TypedRecordConstructor,
        fields: &[RecordField],
        layout: &UnionFieldLayout,
    ) -> TypeId {
        let union = self.union_type_id(type_, custom_type);
        let fields = layout.with_tag(self.stored_types(fields, field_names(constructor)));
        let name = ecow::eco_format!("{}.{}", self.type_pretty_name(type_), constructor.name);
        self.declare_type(WasmType::Struct {
            name,
            fields,
            kind: StructKind::Variant(union),
        })
    }

    /// The functions of the variants of the union `type_`, which `function`
    /// gives for the index, the constructor and the record of each one.
    pub(super) fn union_functions(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
        args: &[Arc<Type>],
        mut function: impl FnMut(&mut Self, usize, &TypedRecordConstructor, Record) -> FunctionId,
    ) -> UnionFunctions {
        let union = self.union_type_id(type_, custom_type);
        let mut variant = |this: &mut Self, index| {
            let record = this.variant_record(type_, custom_type, index, args);
            VariantFunction {
                type_id: record.type_id,
                function: function(this, index, constructor_at(custom_type, index), record),
            }
        };
        match self.union_layout(type_).tag {
            UnionTag::NullOrOther { other, .. } => UnionFunctions::Only(variant(self, other)),
            UnionTag::Tagged { null } => UnionFunctions::Tagged {
                union,
                tag: self.wasm_local(ValType::I32),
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
                instructions.field_get(record.type_id, record.field(index as usize).index)
            }
            CustomType::Union { custom_type } => {
                if let Some(variant) = type_.custom_type_inferred_variant() {
                    let variant = variant as usize;
                    let record = self.variant_record(type_, &custom_type, variant, &args);
                    let field = record.field(index as usize).index;
                    instructions.variant_field_get(record.type_id, field)
                } else {
                    let union = self.union_type_id(type_, &custom_type);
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
