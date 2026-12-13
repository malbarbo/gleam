// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Where the fields of a tuple, of a record and of a variant of a union are: the
//! struct of the value, and the type and the place of each field in it.

use super::*;

/// The struct of a tuple, of a record or of a variant.
#[derive(Debug, Clone)]
pub(super) struct Record {
    pub(super) type_index: TypeId,
    /// In the order of the definition.
    pub(super) fields: Vec<RecordField>,
}

#[derive(Debug, Clone)]
pub(super) struct RecordField {
    pub(super) type_: Arc<Type>,
    /// The index in the struct, `None` for a field of a unit type, which is
    /// not stored, see `Generator::is_unit`.
    pub(super) index: Option<u32>,
}

impl Record {
    fn new(type_index: TypeId, types: Vec<Arc<Type>>, indices: Vec<Option<u32>>) -> Self {
        Record {
            type_index,
            fields: types
                .into_iter()
                .zip_eq(indices)
                .map(|(type_, index)| RecordField { type_, index })
                .collect(),
        }
    }

    pub(super) fn field(&self, position: usize) -> &RecordField {
        self.fields.get(position).expect("field of the record")
    }

    pub(super) fn types(&self) -> impl Iterator<Item = &Arc<Type>> {
        self.fields.iter().map(|field| &field.type_)
    }

    /// The items of `values`, one for each field, that are stored, in the
    /// order of the struct. In a variant, the fields shared by all the variants
    /// come first.
    pub(super) fn stored<T>(&self, values: impl IntoIterator<Item = T>) -> impl Iterator<Item = T> {
        self.fields
            .iter()
            .zip(values)
            .filter_map(|(field, value)| Some((field.index?, value)))
            .sorted_by_key(|(index, _)| *index)
            .map(|(_, value)| value)
    }
}

impl Generator<'_> {
    pub(super) fn tuple_record(&mut self, types: Vec<Arc<Type>>) -> Record {
        let val_types = self.val_types(types.iter().cloned());
        let name = self
            .type_pretty_name(&type_::tuple(types.clone()))
            .replace("#", "Tuple");
        let indices = self.field_indices(&types);
        let fields = val_types
            .into_iter()
            .zip(&indices)
            .enumerate()
            .filter(|(_, (_, index))| index.is_some())
            .map(|(position, (val_type, _))| (position.to_string().into(), val_type))
            .collect();
        let type_index = self.declare_type(WasmType::Struct { name, fields });
        Record::new(type_index, types, indices)
    }

    /// The record of `type_`, whose only constructor is the one of
    /// `custom_type`.
    pub(super) fn struct_record(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> Record {
        let constructor = constructor_at(custom_type, 0);
        let types = Monomorphizer::variant_constructor(custom_type, constructor, args);
        let indices = self.field_indices(&types);
        let type_index = self.struct_type_index(type_, constructor, &types, &indices);
        Record::new(type_index, types, indices)
    }

    /// The record of the constructor at `index` of the union `type_`. The
    /// variant represented by null has the struct of the union, as none of its
    /// fields is stored. It does not record that the program constructs values
    /// of the constructor, see `constructed`.
    pub(super) fn variant_record(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &TypedCustomType,
        index: usize,
        args: &[Arc<Type>],
    ) -> Record {
        let layout = self.union_layout(type_);
        let constructor = constructor_at(custom_type, index);
        let types = Monomorphizer::variant_constructor(custom_type, constructor, args);
        let type_index = if layout.null() == Some(index) {
            self.mono_union_supertype_index(type_, custom_type)
        } else {
            self.union_subtype_index(type_, custom_type, constructor, &types, &layout, index)
        };
        Record::new(type_index, types, layout.fields(index).to_vec())
    }

    /// The index of the struct field of each value of `types`, the fields of a
    /// tuple or a record. A value of a unit type is not stored.
    fn field_indices(&self, types: &[Arc<Type>]) -> Vec<Option<u32>> {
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
}
