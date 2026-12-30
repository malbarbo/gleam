// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `case`: its subjects, its clauses, tried in order, and their guards.

use super::*;

impl<'a> Generator<'a> {
    /// Returns the locals holding the values of the case `subjects`.
    pub(super) fn case_subjects(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        subjects: &[TypedExpr],
    ) -> Vec<LocalId> {
        let mut subjects_locals = vec![];
        for subject in subjects {
            if let Some(name) = subject.var_name()
                && subject.is_local_var()
                && !self.is_local_function(subject)
            {
                // Subject is a local variable — reuse its existing local
                subjects_locals.push(scope.local(name));
            } else {
                subjects_locals.push(self.expression_local(
                    instructions,
                    scope,
                    subject,
                    "subject",
                    subject.location(),
                ));
            }
        }
        subjects_locals
    }

    /// Generates the clauses of a case expression in the `case` block. The
    /// patterns and the guard of a clause branch out of its block on failure.
    ///
    /// ```wat
    /// block case (result T):
    ///   block alt:
    ///     patterns(fail_target=alt_id)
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
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        subjects_locals: &[LocalId],
        clauses: &[TypedClause],
        tail: bool,
    ) {
        let case_id = instructions.id();
        for clause in clauses {
            let _ = instructions.block_(InstrSeqType::Simple(None), |clause_b| {
                let scope = if clause.alternative_patterns.is_empty() {
                    let patterns = &clause.pattern;
                    let guard = clause.guard.as_ref();
                    self.clause_patterns(clause_b, scope, subjects_locals, patterns, guard)
                } else {
                    self.clause_alternatives(clause_b, scope, subjects_locals, clause)
                };
                let _ = clause_b
                    .tail_expression(self, &scope, &clause.then, tail)
                    // exit block case
                    .br(case_id);
            });
        }
        // end block case
        let _ = instructions.unreachable();
    }

    /// Matches the subjects with `patterns` and checks `guard`, and branches
    /// out of the block of `instructions` on failure. Returns `scope` with the
    /// variables of the patterns.
    fn clause_patterns(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        subjects_locals: &[LocalId],
        patterns: &[TypedPattern],
        guard: Option<&TypedClauseGuard>,
    ) -> Scope {
        let mut match_ = Match {
            scope: scope.clone(),
            fail_target: instructions.id(),
        };
        for (pattern, subject_local) in patterns
            .iter()
            .zip(subjects_locals)
            .filter(|(pattern, _)| !pattern.is_discard())
        {
            let _ = instructions.local_get(*subject_local);
            self.match_pattern(instructions, &mut match_, pattern);
        }
        // All patterns matched — check guard if present
        if let Some(guard) = guard {
            let _ = instructions
                .clause_guard(self, &match_.scope, guard)
                .bool_not()
                .br_if(match_.fail_target);
        }
        match_.scope
    }

    /// Tries the alternative patterns of `clause` in order, and branches out
    /// of its block, the one of `instructions`, when none matches. Returns
    /// `scope` with the variables of the clause, so its body is generated only
    /// once: each alternative leaves the values of its variables on the stack.
    ///
    /// ```wat
    /// block matched (result T1 T2 ...):
    ///   block alt:
    ///     patterns(fail_target=alt_id)
    ///     guard check            ;; br_if 0 on failure
    ///     local.get of each variable
    ///     br 1                   ;; exit matched with the values
    ///   end alt
    ///   ... next alternative ...
    ///   br 1                     ;; exit the block of the clause
    /// end matched
    /// local.set of each variable
    /// ```
    fn clause_alternatives(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        subjects_locals: &[LocalId],
        clause: &TypedClause,
    ) -> Scope {
        let clause_id = instructions.id();
        // Every alternative binds the same names, with the same types.
        let variables = clause
            .pattern
            .iter()
            .flat_map(|pattern| pattern.bound_variables())
            .map(|variable| (variable.name(), variable.type_))
            .collect_vec();
        let val_types = self.val_types(variables.iter().map(|(_, type_)| type_.clone()));
        let results = InstrSeqType::new(&mut self.wasm_module.types, &[], &val_types);
        let _ = instructions.block_(results, |matched_b| {
            let matched_id = matched_b.id();
            for patterns in iter::once(&clause.pattern).chain(&clause.alternative_patterns) {
                let _ = matched_b.block_(InstrSeqType::Simple(None), |alt_b| {
                    let guard = clause.guard.as_ref();
                    let scope =
                        self.clause_patterns(alt_b, scope, subjects_locals, patterns, guard);
                    for (name, _) in &variables {
                        let _ = alt_b.local_get(scope.local(name));
                    }
                    let _ = alt_b.br(matched_id);
                });
            }
            let _ = matched_b.br(clause_id);
        });
        let mut scope = scope.clone();
        for (name, type_) in variables.into_iter().rev() {
            let local = self.named_local(&type_, &name, clause.then.location());
            let _ = instructions.local_set(local);
            scope = scope.insert_local(name, local);
        }
        scope
    }

    pub(super) fn push_clause_guard(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        guard: &TypedClauseGuard,
    ) {
        match guard {
            ClauseGuard::BinaryOperator {
                operator: BinOp::Or,
                left,
                right,
                ..
            } => {
                let _ = instructions.clause_guard(self, scope, left).if_else(
                    BOOL_VALTYPE,
                    |then_s| {
                        let _ = then_s.bool_const(true);
                    },
                    |else_s| {
                        let _ = else_s.clause_guard(self, scope, right);
                    },
                );
            }
            ClauseGuard::BinaryOperator {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                let _ = instructions.clause_guard(self, scope, left).if_else(
                    BOOL_VALTYPE,
                    |then_s| {
                        let _ = then_s.clause_guard(self, scope, right);
                    },
                    |else_s| {
                        let _ = else_s.bool_const(false);
                    },
                );
            }
            ClauseGuard::BinaryOperator {
                location,
                operator,
                left,
                right,
                ..
            } => {
                let operands = [left.as_ref(), right.as_ref()].map(Operand::Guard);
                self.binary_operation(instructions, scope, *operator, *location, operands);
            }
            ClauseGuard::Not { expression, .. } => {
                let _ = instructions
                    .clause_guard(self, scope, expression)
                    .bool_not();
            }
            ClauseGuard::Constant(constant) => {
                let _ = instructions.constant(self, scope, constant);
            }
            ClauseGuard::Block { value, .. } => {
                let _ = instructions.clause_guard(self, scope, value);
            }
            ClauseGuard::Var {
                name,
                definition_location,
                ..
            } => {
                self.push_local_variable(instructions, scope, name, *definition_location);
            }
            ClauseGuard::TupleIndex { tuple, index, .. } => {
                let types = self.guard_type(tuple).tuple_types().expect("tuple type");
                let record = self.tuple_record(types);
                let _ = instructions
                    .clause_guard(self, scope, tuple)
                    .field_get(record.type_id, record.field(*index as usize).index);
            }
            ClauseGuard::FieldAccess {
                index, container, ..
            } => {
                let index = index.expect("FieldAccess index");
                let _ = instructions.clause_guard(self, scope, container);
                self.record_field_get(instructions, &self.guard_type(container), index);
            }
            ClauseGuard::ModuleSelect {
                label,
                module_name,
                literal,
                type_,
                ..
            } => {
                self.push_module_constant(instructions, label, module_name, literal, type_);
            }
            ClauseGuard::Invalid { .. } => {
                panic!("invalid guards should not reach code generation")
            }
        }
    }
}
