// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The access to the items of a list, which is a union whose variant `Cons` has
//! an item and the rest of the list, and the loop over them.

use super::*;

/// How to read the lists of a type that are not empty.
#[derive(Clone, Copy)]
pub(super) struct ListCons {
    pub(super) list_vt: ValType,
    type_index: TypeId,
    rest: u32,
    /// Not stored when the items are of a unit type.
    first: Option<u32>,
}

impl Instructions<'_, '_> {
    /// Pushes the first item of the list in the local `list`, which is not
    /// empty.
    pub(super) fn list_first(&mut self, cons: ListCons, list: LocalId) -> &mut Self {
        self.local_get(list)
            .variant_field_get(cons.type_index, cons.first)
    }

    /// Pushes the rest of the list in the local `list`, which is not empty.
    pub(super) fn list_rest(&mut self, cons: ListCons, list: LocalId) -> &mut Self {
        self.local_get(list)
            .variant_field_get(cons.type_index, Some(cons.rest))
    }

    /// Runs `body` with each non empty rest of the list in the local `list`,
    /// itself included. The local ends with the empty list.
    pub(super) fn list_for_each(
        &mut self,
        cons: ListCons,
        list: LocalId,
        body: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.loop_until(
            |done| {
                let _ = done.local_get(list).ref_is_null();
            },
            |loop_s| {
                body(loop_s);
                let _ = loop_s.list_rest(cons, list).local_set(list);
            },
        )
    }
}

impl Generator<'_> {
    /// It reads lists, so it does not record that the program makes them, see
    /// `constructed`.
    pub(super) fn list_cons(&mut self, list_type: &Arc<Type>) -> ListCons {
        let (custom_type, args) = self.definition_expect(list_type);
        let record = self.variant_record(list_type, &custom_type, CONS_INDEX, &args);
        let [rest, first] = record.fields.as_slice() else {
            panic!("Cons to have two fields")
        };
        ListCons {
            list_vt: self.val_type(list_type),
            type_index: record.type_index,
            rest: rest.index.expect("the rest of a list to be stored"),
            first: first.index,
        }
    }
}
