// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Where the fields of a tuple, of a record and of a variant of a union are: the
//! struct of the value, and the type and the place of each field in it.

use super::*;

/// The struct of a tuple, of a record or of a variant.
#[derive(Debug, Clone)]
pub(super) struct Record {
    pub(super) type_id: TypeId,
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

/// The fields `types` at `indices`, in the order of the definition.
fn record_fields(types: Vec<Arc<Type>>, indices: Vec<Option<u32>>) -> Vec<RecordField> {
    types
        .into_iter()
        .zip_eq(indices)
        .map(|(type_, index)| RecordField { type_, index })
        .collect()
}

/// The items of `values`, one for each field of `fields`, that are stored, in
/// the order of the struct. In a variant, the fields shared by all the variants
/// come first.
fn stored<T>(
    fields: &[RecordField],
    values: impl IntoIterator<Item = T>,
) -> impl Iterator<Item = T> {
    fields
        .iter()
        .zip_eq(values)
        .filter_map(|(field, value)| Some((field.index?, value)))
        .sorted_by_key(|(index, _)| *index)
        .map(|(_, value)| value)
}

impl Record {
    pub(super) fn field(&self, position: usize) -> &RecordField {
        self.fields.get(position).expect("field of the record")
    }

    pub(super) fn types(&self) -> impl Iterator<Item = &Arc<Type>> {
        self.fields.iter().map(|field| &field.type_)
    }

    /// See `stored`.
    pub(super) fn stored<T>(&self, values: impl IntoIterator<Item = T>) -> impl Iterator<Item = T> {
        stored(&self.fields, values)
    }
}

impl Generator<'_> {
    pub(super) fn tuple_record(&mut self, types: Vec<Arc<Type>>) -> Record {
        let fields = self.fields_in_order(types.clone());
        let type_id = self.declared_type_id(DeclaredType::Data(DataType::Tuple(types)));
        Record { type_id, fields }
    }

    /// The struct of the tuples of `types`.
    pub(super) fn tuple_type(&mut self, types: &[Arc<Type>]) -> WasmType {
        let name = self
            .type_pretty_name(&type_::tuple(types.to_vec()))
            .replace("#", "Tuple");
        let names = (0..types.len()).map(|position| position.to_string().into());
        let fields = self.fields_in_order(types.to_vec());
        WasmType::Struct {
            name,
            fields: self.stored_types(&fields, names),
            kind: StructKind::Final,
        }
    }

    /// The name, from `names`, and the wasm type of each field of `fields` that
    /// is stored, in the order of the struct.
    pub(super) fn stored_types(
        &mut self,
        fields: &[RecordField],
        names: impl Iterator<Item = EcoString>,
    ) -> Vec<(EcoString, ValType)> {
        let val_types = self.val_types(fields.iter().map(|field| field.type_.clone()));
        stored(fields, names.zip(val_types)).collect()
    }

    /// The record of `type_`, whose only constructor is the one of
    /// `custom_type`.
    pub(super) fn struct_record(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
        args: &[Arc<Type>],
    ) -> Record {
        let type_id = self.struct_type_id(type_, custom_type);
        let fields = self.struct_fields(custom_type, args);
        Record { type_id, fields }
    }

    /// The fields of the only constructor of `custom_type`.
    pub(super) fn struct_fields(
        &self,
        custom_type: &TypedCustomType,
        args: &[Arc<Type>],
    ) -> Vec<RecordField> {
        let constructor = constructor_at(custom_type, 0);
        self.fields_in_order(Monomorphizer::variant_constructor(
            custom_type,
            constructor,
            args,
        ))
    }

    /// The record of the constructor at `index` of the union `type_`. The
    /// variant represented by null has the struct of the union, as none of its
    /// fields is stored. It does not record that the program constructs values
    /// of the constructor, see `record_constructed`.
    pub(super) fn variant_record(
        &mut self,
        type_: &Arc<Type>,
        custom_type: &Rc<TypedCustomType>,
        index: usize,
        args: &[Arc<Type>],
    ) -> Record {
        let layout = self.union_layout(type_);
        let constructor = constructor_at(custom_type, index);
        let types = Monomorphizer::variant_constructor(custom_type, constructor, args);
        let fields = record_fields(types, layout.fields(index).to_vec());
        let type_id = if layout.null() == Some(index) {
            self.union_type_id(type_, custom_type)
        } else {
            self.variant_type_id(type_, custom_type, constructor, &fields, &layout)
        };
        Record { type_id, fields }
    }

    /// The fields `types` of a tuple or a record, which are in its struct in this
    /// order. A value of a unit type is not stored.
    fn fields_in_order(&self, types: Vec<Arc<Type>>) -> Vec<RecordField> {
        let mut next = 0;
        let indices = types
            .iter()
            .map(|type_| {
                if self.is_unit(type_) {
                    None
                } else {
                    next += 1;
                    Some(next - 1)
                }
            })
            .collect();
        record_fields(types, indices)
    }
}
