// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The patterns of `case` and `let`, and `let assert`. A pattern that does not
//! match its value jumps out of a block.

use super::*;

/// A value being matched with its pattern.
pub(super) struct Match {
    /// The variables in scope, with the ones that the pattern binds.
    pub(super) scope: Scope,
    /// The block to branch out of when the value does not match.
    pub(super) fail_target: InstrSeqId,
}

impl Match {
    pub(super) fn bind(&mut self, name: &EcoString, local: LocalId) {
        self.scope = self.scope.insert_local(name.clone(), local);
    }
}

/// A matched tuple or record, held in the local `value`, whose fields are
/// matched against sub-patterns.
#[derive(Clone, Copy)]
pub(super) struct Fields<'a> {
    value: LocalId,
    record: &'a Record,
    /// The value is a variant, referenced as the struct of its union.
    is_variant: bool,
}

impl<'a> Generator<'a> {
    /// A new local for the value that `pattern` matches.
    pub(super) fn pattern_local(&mut self, pattern: &TypedPattern) -> LocalId {
        self.named_local(&pattern.type_(), "pattern", pattern.location())
    }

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
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        assignment: &TypedAssignment,
        remaining: &[TypedStatement],
        tail: bool,
    ) {
        let right = self.named_local(&assignment.type_(), "assignment", assignment.location);
        let _ = instructions
            .expression(self, scope.clone(), &assignment.value)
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
        let _ = instructions.block_(result_type, |skip_b| {
            let skip_id = skip_b.id();
            let _ = skip_b.block_(InstrSeqType::Simple(None), |fail_b| {
                let mut match_ = Match {
                    scope,
                    fail_target: fail_b.id(),
                };
                let _ = fail_b
                    .local_get(right)
                    .pattern(self, &mut match_, &assignment.pattern);
                // Pattern matched — remaining statements run here.
                if !remaining.is_empty() {
                    self.statements(fail_b, match_.scope, remaining, tail);
                } else {
                    let _ = fail_b.local_get(right);
                }
                let _ = fail_b.br(skip_id);
            });
            self.panic(
                skip_b,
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
        match_: &mut Match,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
    ) {
        match pattern {
            Pattern::Discard { .. } => {
                let _ = instructions.drop();
            }
            Pattern::Int { int_value, .. } => {
                let _ = instructions
                    .int_const(int_value)
                    .int_ne()
                    .br_if(match_.fail_target);
            }
            Pattern::Float { value, .. } => {
                let _ = instructions
                    .float_const(value)
                    .float_ne()
                    .br_if(match_.fail_target);
            }
            Pattern::String { value, .. } => {
                let index = self.string_index(value);
                let eq = self.function_eq(&type_::string());
                let _ = instructions
                    .global_as_non_null(index)
                    .eq(eq)
                    .bool_not()
                    .br_if(match_.fail_target);
            }
            Pattern::List {
                elements,
                tail,
                type_,
                ..
            } => {
                let tail = tail.as_ref().map(|tail| &tail.pattern);
                self.list_pattern(match_, instructions, pattern, type_, elements, tail);
            }
            Pattern::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let record = self.tuple_record(types);
                let value = self.pattern_local(pattern);
                let _ = instructions.local_set(value).patterns(
                    self,
                    match_,
                    Fields {
                        value,
                        record: &record,
                        is_variant: false,
                    },
                    elements.iter(),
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
                self.constructor_pattern(match_, instructions, pattern, name, type_, arguments);
            }
            Pattern::Variable { name, .. } => {
                let right = self.named_local(&pattern.type_(), name, pattern.location());
                match_.bind(name, right);
                let _ = instructions.local_set(right);
            }
            Pattern::StringPrefix {
                left_side_string,
                left_side_assignment,
                right_side_assignment,
                ..
            } => {
                let prefix = left_side_assignment.as_ref().map(|prefix| &prefix.name);
                let rest = match right_side_assignment {
                    AssignName::Variable(name) => Some(name),
                    AssignName::Discard(_) => None,
                };
                self.string_prefix_pattern(
                    match_,
                    instructions,
                    pattern,
                    left_side_string,
                    prefix,
                    rest,
                );
            }
            Pattern::BitArray { segments, .. } => {
                self.pattern_bit_array(match_, instructions, pattern, segments);
            }
            Pattern::BitArraySize(_) => {
                panic!("bit array sizes are matched with their segments")
            }
            Pattern::Assign {
                name,
                pattern: inner,
                ..
            } => {
                let right = self.pattern_local(pattern);
                match_.bind(name, right);
                let _ = instructions.local_tee(right);
                self._pattern(match_, instructions, inner);
            }
            Pattern::Invalid { .. } => {
                panic!("invalid patterns should not reach code generation")
            }
        }
    }

    /// Matches the list on the stack with the list `pattern`.
    fn list_pattern(
        &mut self,
        match_: &mut Match,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
        type_: &Arc<Type>,
        elements: &[TypedPattern],
        tail: Option<&TypedPattern>,
    ) {
        let cons_index = self.list_cons_type(type_);
        let (rest_field, first_field) = self.list_cons_fields(type_);
        let right = self.pattern_local(pattern);
        let _ = instructions.local_set(right);
        // The rest after the last element is needed only to check or bind it.
        let rest = tail.is_none_or(|tail| !tail.is_discard());
        for (i, element) in elements.iter().enumerate() {
            let _ = instructions
                .local_get(right)
                .ref_is_null()
                .br_if(match_.fail_target);
            if !element.is_discard() {
                let _ = instructions
                    .local_get(right)
                    .variant_field_get(cons_index, first_field);
                self._pattern(match_, instructions, element);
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
            if !tail.is_discard() {
                let _ = instructions.local_get(right);
                self._pattern(match_, instructions, tail);
            }
        } else {
            let _ = instructions
                .local_get(right)
                .ref_is_null()
                .bool_not()
                .br_if(match_.fail_target);
        }
    }

    /// Matches the value on the stack with `pattern`, of the constructor `name`
    /// of `type_`.
    fn constructor_pattern(
        &mut self,
        match_: &mut Match,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
        name: &EcoString,
        type_: &Arc<Type>,
        arguments: &[CallArg<TypedPattern>],
    ) {
        let (custom_type, args) = self.custom_type_expect(type_);
        match custom_type {
            // The value of an enum with one value is that value, so it matches
            // without a check, as an irrefutable `let`.
            CustomType::Enum { values } if values.len() == 1 => {
                let _ = instructions.drop();
            }
            CustomType::Enum { values } => {
                let value = Self::enum_value_index(&values, name);
                let _ = instructions
                    .i32_const(value as i32)
                    .i32_ne()
                    .br_if(match_.fail_target);
            }
            CustomType::Struct { custom_type } => {
                let record = self.struct_record(type_, &custom_type, &args);
                assert_eq!(record.fields.len(), arguments.len());
                let value = self.pattern_local(pattern);
                let _ = instructions.local_set(value).patterns(
                    self,
                    match_,
                    Fields {
                        value,
                        record: &record,
                        is_variant: false,
                    },
                    arguments.iter().map(|arg| &arg.value),
                );
            }
            CustomType::Union { custom_type } => {
                let tag = constructor_position(&custom_type, name);
                let layout = self.union_layout(type_);
                let record = self.variant_record(type_, &custom_type, tag, &args);
                let right = self.pattern_local(pattern);
                if layout.null() == Some(tag) {
                    // The variant is null, its fields, of unit types, are not
                    // stored.
                    let _ = instructions
                        .local_tee(right)
                        .ref_is_null()
                        .bool_not()
                        .br_if(match_.fail_target);
                } else {
                    let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                    self.constructed(type_, tag);
                    let _ = instructions.local_tee(right);
                    if layout.null().is_some() {
                        let _ = instructions.ref_is_null().br_if(match_.fail_target);
                        if layout.is_tagged() {
                            let _ = instructions.local_get(right);
                        }
                    }
                    if layout.is_tagged() {
                        let _ = instructions
                            .struct_get(supertype_index, 0)
                            .i32_const(tag as i32)
                            .i32_ne()
                            .br_if(match_.fail_target);
                    }
                }
                let fields = Fields {
                    value: right,
                    record: &record,
                    is_variant: true,
                };
                let _ = instructions.patterns(
                    self,
                    match_,
                    fields,
                    arguments.iter().map(|arg| &arg.value),
                );
            }
            CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("external types should not reach code generation")
            }
        }
    }

    /// Matches the string on the stack with `pattern`, the literal `prefix` and
    /// a rest, and binds them to `prefix_name` and `rest_name`.
    fn string_prefix_pattern(
        &mut self,
        match_: &mut Match,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
        prefix: &EcoString,
        prefix_name: Option<&EcoString>,
        rest_name: Option<&EcoString>,
    ) {
        let subject = self.pattern_local(pattern);
        let starts_with =
            self.get_function_builtin_external(BuiltinFunctionExternal::StringStartsWith);
        let prefix_index = self.string_index(prefix);

        let _ = instructions
            .local_tee(subject)
            .global_as_non_null(prefix_index)
            .call(starts_with)
            .bool_not()
            .br_if(match_.fail_target);

        if let Some(name) = prefix_name {
            let local = self.wasm_local(self.repr.string.val_type());
            match_.bind(name, local);
            let _ = instructions
                .global_as_non_null(prefix_index)
                .local_set(local);
        }

        if let Some(name) = rest_name {
            let rest_local = self.wasm_local(self.repr.string.val_type());
            match_.bind(name, rest_local);
            let _ = instructions
                .string_drop_prefix(subject, &convert_string_escape_chars(prefix))
                .local_set(rest_local);
        }
    }

    pub(super) fn _patterns<'b>(
        &mut self,
        match_: &mut Match,
        instructions: &mut Instructions<'_, '_>,
        fields: Fields<'_>,
        elements: impl IntoIterator<Item = &'b Pattern<Arc<Type>>>,
    ) {
        let Fields {
            value,
            record,
            is_variant,
        } = fields;
        for (index, element) in elements
            .into_iter()
            .enumerate()
            .filter(|(_, element)| !element.is_discard())
        {
            match record.field(index).index {
                None => {
                    let _ = instructions.i32_const(0);
                }
                Some(field) => {
                    let _ = instructions.local_get(value);
                    if is_variant {
                        let _ =
                            instructions.ref_cast_non_null(HeapType::Concrete(record.type_index));
                    }
                    let _ = instructions.struct_get(record.type_index, field);
                }
            }
            self._pattern(match_, instructions, element);
        }
    }
}
