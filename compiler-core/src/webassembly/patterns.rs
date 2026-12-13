// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The patterns of `case` and `let`, and `let assert`. A pattern that does not
//! match its value jumps out of a block.

use super::*;

/// A matched tuple or record, held in the local `value`, whose fields are
/// matched against sub-patterns. `field_indices` maps each element to its
/// field in the struct, see `Generator::field_indices`.
#[derive(Clone, Copy)]
pub(super) enum Fields<'a> {
    Struct {
        value: LocalId,
        type_index: TypeId,
        field_indices: &'a [Option<u32>],
    },
    /// A union variant, referenced as its supertype.
    Variant {
        value: LocalId,
        type_index: TypeId,
        field_indices: &'a [Option<u32>],
    },
}

impl<'a> Generator<'a> {
    /// Whether matching `pattern` can fail. A `let` without `assert` can
    /// match one variant of a type with several, when the variant of the
    /// value is inferred, and the checks of the pattern need the failure
    /// target of a `let assert`.
    pub(super) fn pattern_can_fail(&self, pattern: &TypedPattern) -> bool {
        match pattern {
            Pattern::Variable { .. } | Pattern::Discard { .. } => false,
            Pattern::Assign { pattern, .. } => self.pattern_can_fail(pattern),
            Pattern::Tuple { elements, .. } => elements.iter().any(|e| self.pattern_can_fail(e)),
            Pattern::Constructor {
                type_, arguments, ..
            } => {
                let one_variant = match self.custom_type(type_) {
                    Some((CustomType::Struct { .. }, _)) => true,
                    Some((CustomType::Enum { values }, _)) => values.len() == 1,
                    _ => false,
                };
                !one_variant || arguments.iter().any(|a| self.pattern_can_fail(&a.value))
            }
            Pattern::Int { .. }
            | Pattern::Float { .. }
            | Pattern::String { .. }
            | Pattern::BitArraySize(_)
            | Pattern::List { .. }
            | Pattern::BitArray { .. }
            | Pattern::StringPrefix { .. }
            | Pattern::Invalid { .. } => true,
        }
    }

    /// Generates a case-like structure for `let assert` assignments.
    /// Remaining statements are processed inside the success block so
    /// that pattern locals are proven initialized when used.
    ///
    /// ```wat
    /// block skip (result T):
    ///   block fail:
    ///     local.get right
    ///     pattern(fail_target=alt_id)     ;; br_if 0 on failure
    ///     <remaining statements>
    ///     br 1                      ;; exit skip with result
    ///   end fail
    ///   error_message + exit        ;; dead path
    ///   unreachable
    /// end skip
    /// ```
    pub(super) fn assignment_assert(
        &mut self,
        locals: &Locals,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        assignment: &TypedAssignment,
        remaining: &[TypedStatement],
        tail: bool,
    ) {
        let right = locals.for_assigment(assignment);
        let _ = instructions
            .expression(self, locals, scope.clone(), &assignment.value)
            .local_set(right);

        let last_type = remaining
            .last()
            .map_or(assignment.value.type_(), |s| s.type_());
        let result_type = self.val_type(&last_type);

        let message = match &assignment.kind {
            AssignmentKind::Assert { message, .. } => message.as_ref(),
            AssignmentKind::Let | AssignmentKind::Generated => None,
        };
        // The message does not see the variables of the pattern.
        let message_scope = scope.clone();
        let mut scope = scope;
        let _ = instructions.block_(result_type, |skip_b| {
            let skip_id = skip_b.id();
            let _ = skip_b.block_(InstrSeqType::Simple(None), |fail_b| {
                let fail_id = fail_b.id();
                let _ = fail_b.local_get(right).pattern(
                    self,
                    locals,
                    &mut scope,
                    &assignment.pattern,
                    fail_id,
                );
                // Pattern matched — remaining statements run here.
                if !remaining.is_empty() {
                    self.statements(fail_b, scope.clone(), locals, remaining, tail);
                } else {
                    let _ = fail_b.local_get(right);
                }
                let _ = fail_b.br(skip_id);
            });
            self.panic(
                skip_b,
                locals,
                message_scope,
                Failure::LetAssert {
                    value: right,
                    type_: assignment.value.type_(),
                    subject: &assignment.value,
                    pattern: assignment.pattern.location(),
                },
                assignment.location.start,
                message,
            );
        });
    }

    /// Checks if the subject (on the stack) matches the pattern. On
    /// failure, branches to `fail_target`. On success, falls through
    /// with pattern locals set.
    ///
    /// ```wat
    /// block alt:
    ///   local.get subject
    ///   pattern(fail_target=alt_id)   ;; br_if 0 on failure
    ///   <body>                  ;; pattern locals are initialized here
    /// end alt
    /// ```
    pub(super) fn _pattern(
        &mut self,
        locals: &Locals,
        mut scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
        fail_target: InstrSeqId,
    ) -> Scope {
        match pattern {
            Pattern::Discard { .. } => {
                let _ = instructions.drop();
            }
            Pattern::Int { int_value, .. } => {
                let _ = instructions
                    .int_const(int_value)
                    .int_ne()
                    .br_if(fail_target);
            }
            Pattern::Float { value, .. } => {
                let _ = instructions
                    .float_const(value)
                    .float_ne()
                    .br_if(fail_target);
            }
            Pattern::String { value, .. } => {
                let index = self.string_index(value);
                let eq = self.function_eq(&type_::string());
                let _ = instructions
                    .global_as_non_null(index)
                    .eq(eq)
                    .bool_not()
                    .br_if(fail_target);
            }
            Pattern::List {
                elements,
                tail,
                type_,
                ..
            } => {
                let (custom_type, cons, _, args) = self.list_type_cons(type_);
                let (_, cons_index, _) =
                    self.mono_union_subtype_index(type_, &custom_type, &cons, &args);
                let (rest_field, first_field) = self.list_cons_fields(type_);
                let right = locals.for_pattern(pattern);
                let _ = instructions.local_set(right);
                // The rest after the last element is needed only to check or bind it.
                let rest = tail.as_ref().is_none_or(|tail| !tail.pattern.is_discard());
                for (i, element) in elements.iter().enumerate() {
                    let _ = instructions
                        .local_get(right)
                        .ref_is_null()
                        .br_if(fail_target);
                    if !element.is_discard() {
                        let _ = instructions
                            .local_get(right)
                            .variant_field_get(cons_index, first_field);
                        scope = self._pattern(locals, scope, instructions, element, fail_target);
                    }
                    if rest || i + 1 < elements.len() {
                        let _ = instructions
                            .local_get(right)
                            .ref_cast_non_null(HeapType::Concrete(cons_index))
                            .struct_get(cons_index, rest_field)
                            .local_set(right);
                    }
                }
                if let Some(tail) = tail {
                    if !tail.pattern.is_discard() {
                        let _ = instructions.local_get(right);
                        scope =
                            self._pattern(locals, scope, instructions, &tail.pattern, fail_target);
                    }
                } else {
                    let _ = instructions
                        .local_get(right)
                        .ref_is_null()
                        .bool_not()
                        .br_if(fail_target);
                }
            }
            Pattern::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let field_indices = self.field_indices(&types);
                let type_index = self.tuple_type_index(types);
                let value = locals.for_pattern(pattern);
                let _ = instructions.local_set(value).patterns(
                    self,
                    locals,
                    &mut scope,
                    Fields::Struct {
                        value,
                        type_index,
                        field_indices: &field_indices,
                    },
                    elements.iter(),
                    fail_target,
                );
            }
            Pattern::Constructor {
                constructor,
                type_,
                arguments,
                ..
            } => {
                // The name as written can be an alias of an imported constructor.
                let name = &constructor.expect_ref("inferred pattern constructor").name;
                let (custom_type, args) = self.custom_type_expect(type_);
                match custom_type {
                    // The value of an enum with one value is that value, so
                    // it matches without a check, as an irrefutable `let`.
                    CustomType::Enum { values } if values.len() == 1 => {
                        let _ = instructions.drop();
                    }
                    CustomType::Enum { values } => {
                        let value = Self::enum_value_index(&values, name);
                        let _ = instructions
                            .i32_const(value as i32)
                            .i32_ne()
                            .br_if(fail_target);
                    }
                    CustomType::Struct {
                        custom_type,
                        constructor,
                    } => {
                        let custom_type = custom_type;
                        let constructor = constructor;
                        let (type_index, types) =
                            self.mono_struct_type_index(type_, &custom_type, &constructor, &args);
                        assert_eq!(constructor.arguments.len(), arguments.len());
                        let field_indices = self.field_indices(&types);
                        let value = locals.for_pattern(pattern);
                        let _ = instructions.local_set(value).patterns(
                            self,
                            locals,
                            &mut scope,
                            Fields::Struct {
                                value,
                                type_index,
                                field_indices: &field_indices,
                            },
                            arguments.iter().map(|arg| &arg.value),
                            fail_target,
                        );
                    }
                    CustomType::Union { custom_type, .. } => {
                        let custom_type = custom_type;
                        let (tag, constructor) = custom_type
                            .constructors
                            .iter()
                            .enumerate()
                            .find(|(_, c)| &c.name == name)
                            .expect("constructor at index");
                        let layout = self.union_layout(type_);
                        let right = locals.for_pattern(pattern);
                        let type_index = if layout.null_tag == Some(tag) {
                            // The variant is null, its fields, of unit types,
                            // are not stored.
                            let _ = instructions
                                .local_tee(right)
                                .ref_is_null()
                                .bool_not()
                                .br_if(fail_target);
                            self.mono_union_supertype_index(type_, &custom_type)
                        } else {
                            let (supertype_index, type_index, _) = self.mono_union_subtype_index(
                                type_,
                                &custom_type,
                                constructor,
                                &args,
                            );
                            let _ = instructions.local_tee(right);
                            if layout.null_tag.is_some() {
                                let _ = instructions.ref_is_null().br_if(fail_target);
                                if layout.tagged {
                                    let _ = instructions.local_get(right);
                                }
                            }
                            if layout.tagged {
                                let _ = instructions
                                    .struct_get(supertype_index, 0)
                                    .i32_const(tag as i32)
                                    .i32_ne()
                                    .br_if(fail_target);
                            }
                            type_index
                        };
                        let fields = Fields::Variant {
                            value: right,
                            type_index,
                            field_indices: layout.fields(tag),
                        };
                        let _ = instructions.patterns(
                            self,
                            locals,
                            &mut scope,
                            fields,
                            arguments.iter().map(|arg| &arg.value),
                            fail_target,
                        );
                    }
                    CustomType::External { .. }
                    | CustomType::Runtime { .. }
                    | CustomType::Array => {
                        panic!("external types should not reach code generation")
                    }
                };
            }
            Pattern::Variable { name, .. } => {
                let right = locals.for_pattern(pattern);
                scope = scope.insert_local(name.clone(), right);
                let _ = instructions.local_set(right);
            }
            Pattern::StringPrefix {
                left_side_string,
                left_side_assignment,
                left_location,
                right_location,
                right_side_assignment,
                ..
            } => {
                let subject = locals.for_pattern(pattern);
                let starts_with =
                    self.get_function_builtin_external(BuiltinFunctionExternal::StringStartsWith);
                let prefix_index = self.string_index(left_side_string);

                let _ = instructions
                    .local_tee(subject)
                    .global_as_non_null(prefix_index)
                    .call(starts_with)
                    .bool_not()
                    .br_if(fail_target);

                if let Some(StringPrefixLeftSideAssignment { name, .. }) = left_side_assignment {
                    let local = locals.for_string_prefix(left_location);
                    scope = scope.insert_local(name.clone(), local);
                    let _ = instructions
                        .global_as_non_null(prefix_index)
                        .local_set(local);
                }

                if let AssignName::Variable(name) = right_side_assignment {
                    let rest_local = locals.for_string_prefix(right_location);
                    scope = scope.insert_local(name.clone(), rest_local);
                    let _ = instructions
                        .string_drop_prefix(subject, &convert_string_escape_chars(left_side_string))
                        .local_set(rest_local);
                }
            }
            Pattern::BitArray { segments, .. } => {
                scope = self.pattern_bit_array(
                    locals,
                    scope,
                    instructions,
                    pattern,
                    segments,
                    fail_target,
                );
            }
            Pattern::BitArraySize(_) => {
                panic!("bit array sizes are matched with their segments")
            }
            Pattern::Assign {
                name,
                pattern: inner,
                ..
            } => {
                let right = locals.for_pattern(pattern);
                scope = scope.insert_local(name.clone(), right);
                let _ = instructions.local_tee(right);
                scope = self._pattern(locals, scope, instructions, inner, fail_target);
            }
            Pattern::Invalid { .. } => {
                panic!("invalid patterns should not reach code generation")
            }
        }
        scope
    }

    pub(super) fn _patterns<'b>(
        &mut self,
        locals: &Locals,
        scope: &mut Scope,
        instructions: &mut Instructions<'_, '_>,
        fields: Fields<'_>,
        elements: impl IntoIterator<Item = &'b Pattern<Arc<Type>>>,
        fail_target: InstrSeqId,
    ) {
        for (index, element) in elements
            .into_iter()
            .enumerate()
            .filter(|(_, element)| !element.is_discard())
        {
            let (Fields::Struct { field_indices, .. } | Fields::Variant { field_indices, .. }) =
                fields;
            let field = field_indices.get(index).copied().expect("field index");
            let _ = match (fields, field) {
                (_, None) => instructions.i32_const(0),
                (
                    Fields::Struct {
                        value, type_index, ..
                    },
                    Some(field),
                ) => instructions.local_get(value).struct_get(type_index, field),
                (
                    Fields::Variant {
                        value, type_index, ..
                    },
                    Some(field),
                ) => instructions
                    .local_get(value)
                    .ref_cast_non_null(HeapType::Concrete(type_index))
                    .struct_get(type_index, field),
            };
            *scope = self._pattern(locals, scope.clone(), instructions, element, fail_target);
        }
    }
}
