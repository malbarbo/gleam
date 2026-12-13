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
                subjects_locals.push(scope.local(name));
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
        locals: &Locals,
        scope: Scope,
        case_b: &mut Instructions<'_, '_>,
        subjects_locals: &[LocalId],
        clauses: &[TypedClause],
        tail: bool,
    ) {
        let case_id = case_b.id();
        for clause in clauses {
            let _ = case_b.block_(InstrSeqType::Simple(None), |clause_b| {
                let scope = if clause.alternative_patterns.is_empty() {
                    let patterns = &clause.pattern;
                    let guard = clause.guard.as_ref();
                    self.clause_patterns(locals, &scope, clause_b, subjects_locals, patterns, guard)
                } else {
                    self.clause_alternatives(locals, &scope, clause_b, subjects_locals, clause)
                };
                let _ = clause_b
                    .tail_expression(self, locals, scope, &clause.then, tail)
                    // exit block case
                    .br(case_id);
            });
        }
        // end block case
        let _ = case_b.unreachable();
    }

    /// Matches the subjects with `patterns` and checks `guard`, and branches
    /// out of the block `block_b` on failure. Returns `scope` with the
    /// variables of the patterns.
    fn clause_patterns(
        &mut self,
        locals: &Locals,
        scope: &Scope,
        block_b: &mut Instructions<'_, '_>,
        subjects_locals: &[LocalId],
        patterns: &[TypedPattern],
        guard: Option<&TypedClauseGuard>,
    ) -> Scope {
        let mut scope = scope.clone();
        let block_id = block_b.id();
        for (pattern, subject_local) in patterns
            .iter()
            .zip(subjects_locals)
            .filter(|(pattern, _)| !pattern.is_discard())
        {
            let _ = block_b.local_get(*subject_local);
            scope = self._pattern(locals, scope, block_b, pattern, block_id);
        }
        // All patterns matched — check guard if present
        if let Some(guard) = guard {
            let _ = block_b
                .clause_guard(self, locals, &scope, guard)
                .bool_not()
                .br_if(block_id);
        }
        scope
    }

    /// Tries the alternative patterns of `clause` in order, and branches out
    /// of its block `clause_b` when none matches. Returns `scope` with the
    /// variables of the clause, so its body is generated only once: each
    /// alternative leaves the values of its variables on the stack.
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
        locals: &Locals,
        scope: &Scope,
        clause_b: &mut Instructions<'_, '_>,
        subjects_locals: &[LocalId],
        clause: &TypedClause,
    ) -> Scope {
        let clause_id = clause_b.id();
        // Every alternative binds the same names, with the same types.
        let variables = clause
            .pattern
            .iter()
            .flat_map(|pattern| pattern.bound_variables())
            .map(|variable| (variable.name(), variable.type_))
            .collect_vec();
        let val_types = self.val_types(variables.iter().map(|(_, type_)| type_.clone()));
        let results = InstrSeqType::new(&mut self.wasm_module.types, &[], &val_types);
        let _ = clause_b.block_(results, |matched_b| {
            let matched_id = matched_b.id();
            for patterns in iter::once(&clause.pattern).chain(&clause.alternative_patterns) {
                let _ = matched_b.block_(InstrSeqType::Simple(None), |alt_b| {
                    let guard = clause.guard.as_ref();
                    let scope = self.clause_patterns(
                        locals,
                        scope,
                        alt_b,
                        subjects_locals,
                        patterns,
                        guard,
                    );
                    for (name, _) in &variables {
                        let local = scope.find_local(name).unwrap_or_else(|| {
                            panic!("variable {name} is not bound by every alternative")
                        });
                        let _ = alt_b.local_get(local);
                    }
                    let _ = alt_b.br(matched_id);
                });
            }
            let _ = matched_b.br(clause_id);
        });
        let mut scope = scope.clone();
        for ((name, _), val_type) in variables.into_iter().zip(val_types).rev() {
            let local = self.wasm_local(val_type);
            self.wasm_module.locals.get_mut(local).name = Some(name.to_string());
            let _ = clause_b.local_set(local);
            scope = scope.insert_local(name, local);
        }
        scope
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
                definition_location,
                ..
            } => {
                self.local_variable(scope, instructions, name, *definition_location);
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
