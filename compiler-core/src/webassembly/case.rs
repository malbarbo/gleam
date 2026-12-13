// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `case`: its subjects, its clauses, tried in order, and their guards.

use super::*;

impl<'a> Generator<'a> {
    /// Returns the locals holding the values of the case `subjects`.
    pub(super) fn case_subjects(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        subjects: &[TypedExpr],
    ) -> Vec<LocalId> {
        let mut subjects_locals = vec![];
        for subject in subjects {
            if let Some(name) = subject.var_name()
                && subject.is_local_var()
                && !self.is_local_function(subject)
            {
                // Subject is a local variable — reuse its existing local
                let id = self.var_id(scope, name, &subject.type_());
                subjects_locals.push(id.local_id());
            } else {
                let index = locals.for_subject(subject);
                // evaluate and save subject into a new local
                let _ = instructions
                    .expression(self, locals, scope.clone(), subject)
                    .local_set(index);
                subjects_locals.push(index);
            }
        }
        subjects_locals
    }

    /// Generates the clauses of a case expression in the `case` block. Each
    /// clause alternative is wrapped in a block that `_pattern` branches out
    /// of on failure.
    ///
    /// ```wat
    /// block case (result T):
    ///   block alt:
    ///     pattern(fail_target=alt_id)
    ///     guard check            ;; br_if 0 on failure
    ///     <body>
    ///     br 1                   ;; exit case with result
    ///   end alt
    ///   ... next clause ...
    ///   unreachable
    /// end case
    /// ```
    pub(super) fn case_clauses(
        &mut self,
        locals: &Locals,
        scope: Scope,
        case_b: &mut Instructions<'_, '_>,
        subjects_locals: &[LocalId],
        clauses: &[TypedClause],
        tail: bool,
    ) {
        let case_id = case_b.id();
        for clause in clauses {
            for patterns in iter::once(&clause.pattern).chain(&clause.alternative_patterns) {
                // Each alternative starts from the scope of the case, so it
                // does not see the variables bound by the ones that failed.
                let mut scope = scope.clone();
                // block alt — _pattern branches here on failure
                let _ = case_b.block_(InstrSeqType::Simple(None), |alt_b| {
                    let alt_id = alt_b.id();
                    for (pattern, subject_local) in patterns
                        .iter()
                        .zip(subjects_locals)
                        .filter(|(pattern, _)| !pattern.is_discard())
                    {
                        let _ = alt_b.local_get(*subject_local);
                        scope = self._pattern(locals, scope.clone(), alt_b, pattern, alt_id);
                    }
                    // All patterns matched — check guard if present
                    if let Some(guard) = &clause.guard {
                        let _ = alt_b
                            .clause_guard(self, locals, &scope, guard)
                            .bool_not()
                            .br_if(alt_id);
                    }
                    let _ = alt_b
                        .tail_expression(self, locals, scope.clone(), &clause.then, tail)
                        // exit block case
                        .br(case_id);
                });
            }
        }
        // end block case
        let _ = case_b.unreachable();
    }

    pub(super) fn _clause_guard(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        guard: &TypedClauseGuard,
    ) {
        match guard {
            ClauseGuard::BinaryOperator {
                operator,
                left,
                right,
                ..
            } => match operator {
                BinOp::Or => {
                    let _ = instructions
                        .clause_guard(self, locals, scope, left)
                        .if_else(
                            BOOL_VALTYPE,
                            |then_s| {
                                let _ = then_s.bool_const(true);
                            },
                            |else_s| {
                                let _ = else_s.clause_guard(self, locals, scope, right);
                            },
                        );
                }
                BinOp::And => {
                    let _ = instructions
                        .clause_guard(self, locals, scope, left)
                        .if_else(
                            BOOL_VALTYPE,
                            |then_s| {
                                let _ = then_s.clause_guard(self, locals, scope, right);
                            },
                            |else_s| {
                                let _ = else_s.bool_const(false);
                            },
                        );
                }
                BinOp::AddInt => {
                    let _ = instructions.clause_guards(
                        self,
                        locals,
                        scope,
                        [left.as_ref(), right.as_ref()],
                    );
                    self.guard_int_operation(instructions, IntOperation::Add, guard, |i| {
                        let _ = i.int_add();
                    });
                }
                BinOp::SubInt => {
                    let _ = instructions.clause_guards(
                        self,
                        locals,
                        scope,
                        [left.as_ref(), right.as_ref()],
                    );
                    self.guard_int_operation(instructions, IntOperation::Sub, guard, |i| {
                        let _ = i.int_sub();
                    });
                }
                BinOp::MultInt => {
                    let _ = instructions.clause_guards(
                        self,
                        locals,
                        scope,
                        [left.as_ref(), right.as_ref()],
                    );
                    self.guard_int_operation(instructions, IntOperation::Mul, guard, |i| {
                        let _ = i.int_mul();
                    });
                }
                BinOp::RemainderInt => {
                    let (a, b) = locals.for_guard_div(scope, left, right);
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .int_rem(a, b);
                }
                BinOp::DivInt => {
                    let (a, b) = locals.for_guard_div(scope, left, right);
                    let _ = instructions.clause_guards(
                        self,
                        locals,
                        scope,
                        [left.as_ref(), right.as_ref()],
                    );
                    self.guard_int_operation(instructions, IntOperation::Div, guard, |i| {
                        let _ = i.int_div(a, b);
                    });
                }
                BinOp::GtInt => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .int_gt();
                }
                BinOp::GtEqInt => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .int_ge();
                }
                BinOp::LtInt => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .int_lt();
                }
                BinOp::LtEqInt => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .int_le();
                }
                BinOp::AddFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_add();
                }
                BinOp::SubFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_sub();
                }
                BinOp::MultFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_mul();
                }
                BinOp::DivFloat => {
                    let (a, b) = locals.for_guard_div(scope, left, right);
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_div(a, b);
                }
                BinOp::GtFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_gt();
                }
                BinOp::GtEqFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_ge();
                }
                BinOp::LtFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_lt();
                }
                BinOp::LtEqFloat => {
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .float_le();
                }
                BinOp::Eq => {
                    let eq = self.function_eq(&left.type_());
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .eq(eq);
                }
                BinOp::NotEq => {
                    let eq = self.function_eq(&left.type_());
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .eq(eq)
                        .bool_not();
                }
                BinOp::Concatenate => {
                    let concat = self.function_string_concat();
                    let _ = instructions
                        .clause_guards(self, locals, scope, [left.as_ref(), right.as_ref()])
                        .call(concat);
                }
            },
            ClauseGuard::Not { expression, .. } => {
                let _ = instructions
                    .clause_guard(self, locals, scope, expression)
                    .bool_not();
            }
            ClauseGuard::Constant(constant) => {
                let _ = instructions.constant(self, scope, constant);
            }
            ClauseGuard::Block { value, .. } => {
                let _ = instructions.clause_guard(self, locals, scope, value);
            }
            ClauseGuard::Var {
                name,
                type_,
                definition_location,
                ..
            } => {
                self.expression_var(scope, instructions, name, type_, Some(*definition_location));
            }
            ClauseGuard::TupleIndex { tuple, index, .. } => {
                let types = tuple.type_().tuple_types().expect("tuple type");
                let field = self.field_index(&types, *index);
                let type_index = self.tuple_type_index(types);
                let _ = instructions
                    .clause_guard(self, locals, scope, tuple)
                    .field_get(type_index, field);
            }
            ClauseGuard::FieldAccess {
                index, container, ..
            } => {
                let type_ = container.type_();
                let index = index.expect("FieldAccess index") as u32;
                let (custom_type, args) = self.custom_type_expect(&type_);
                match custom_type {
                    CustomType::External { .. }
                    | CustomType::Runtime { .. }
                    | CustomType::Array
                    | CustomType::Enum { .. } => {
                        panic!("external/enum types should not reach code generation")
                    }
                    CustomType::Struct {
                        custom_type,
                        constructor,
                    } => {
                        let (type_index, types) =
                            self.mono_struct_type_index(&type_, &custom_type, &constructor, &args);
                        let field = self.field_index(&types, index.into());
                        let _ = instructions
                            .clause_guard(self, locals, scope, container)
                            .field_get(type_index, field);
                    }
                    CustomType::Union { custom_type, .. } => {
                        let _ = instructions.clause_guard(self, locals, scope, container);
                        self.union_field_get(
                            instructions,
                            &type_,
                            &custom_type,
                            &args,
                            index.into(),
                        );
                    }
                }
            }
            ClauseGuard::ModuleSelect { literal, type_, .. } => {
                self.constant_value(instructions, literal, type_);
            }
            ClauseGuard::Invalid { .. } => {
                panic!("invalid guards should not reach code generation")
            }
        }
    }
}
