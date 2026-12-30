// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The code of the statements and the expressions.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn statements(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        statements: &[TypedStatement],
        tail: bool,
    ) {
        let mut scope = scope.clone();
        let line = self.set_call_line(None);
        let mut remaining = statements;
        while let Some((statement, rest)) = remaining.split_first() {
            let _ = self.set_call_line(Some(statement.location().start));
            match statement {
                Statement::Assignment(assignment)
                    if let Some(info) = self.local_function_definition(assignment) =>
                {
                    // The code of a local function is generated where it is
                    // used, the definition binds its captures to hidden names
                    // and creates its closure when it is used as a value, or
                    // when it is the result of the block.
                    let info = info.clone();
                    let captures = self.local_function_captures(&info);
                    for capture in captures.iter() {
                        let local = scope.local(&capture.name);
                        scope = scope.insert_local(info.hidden_name(&capture.name), local);
                    }
                    if info.is_value && !captures.is_empty() {
                        self.push_local_function_value(instructions, &scope, &info);
                        let val_type = self.val_type(&info.type_());
                        let local = self.wasm_local(val_type);
                        let _ = instructions.local_set(local);
                        scope = scope.insert_local(info.closure_name(), local);
                    }
                    if rest.is_empty() {
                        self.push_local_function_value(instructions, &scope, &info);
                    }
                }
                Statement::Assignment(assignment)
                    if matches!(assignment.kind, AssignmentKind::Assert { .. })
                        || self.pattern_can_fail(&assignment.pattern) =>
                {
                    self.assignment_assert(instructions, &scope, assignment, rest, tail);
                    break;
                }
                Statement::Assignment(assignment) => {
                    scope = self.assignment(instructions, &scope, assignment, rest.is_empty());
                }
                Statement::Expression(expression) => {
                    let tail = tail && rest.is_empty();
                    let _ = instructions.tail_expression(self, &scope, expression, tail);
                }
                Statement::Use(use_) => {
                    let tail = tail && rest.is_empty();
                    let _ = instructions.tail_expression(self, &scope, &use_.call, tail);
                }
                Statement::Assert(assert) => self.assert(instructions, &scope, assert),
            }
            if !rest.is_empty() && !matches!(statement, Statement::Assignment(_)) {
                let _ = instructions.drop();
            }
            remaining = rest;
        }
        self.restore_call_line(line);
    }

    pub(super) fn push_expression(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        expression: &TypedExpr,
        tail: bool,
    ) {
        let line = self.set_call_line(Some(expression.location().start));
        self.push_expression_without_line(instructions, scope, expression, tail);
        self.restore_call_line(line);
    }

    fn push_expression_without_line(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        expression: &TypedExpr,
        tail: bool,
    ) {
        match expression {
            TypedExpr::Todo {
                location, message, ..
            } => {
                let message = message.as_deref();
                self.panic(instructions, scope, Failure::Todo, location.start, message);
            }
            TypedExpr::Panic {
                location, message, ..
            } => {
                let message = message.as_deref();
                self.panic(instructions, scope, Failure::Panic, location.start, message);
            }
            TypedExpr::Int { int_value, .. } => {
                let _ = instructions
                    .with_int(self.context_int())
                    .int_const(int_value);
            }
            TypedExpr::Float { value, .. } => {
                let _ = instructions.float_const(value);
            }
            TypedExpr::String { value, .. } => {
                let global = self.string_global(value);
                let _ = instructions.global_as_non_null(global);
            }
            TypedExpr::List {
                type_,
                elements,
                tail,
                ..
            } => {
                let tail = tail.as_deref();
                self.push_list(
                    instructions,
                    type_,
                    elements,
                    tail,
                    |s, instructions, value| {
                        let _ = instructions.expression(s, scope, value);
                    },
                );
            }
            TypedExpr::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let record = self.tuple_record(types);
                for (element, field) in elements.iter().zip(&record.fields) {
                    let _ = instructions.expression(self, scope, element);
                    if field.index.is_none() {
                        let _ = instructions.drop();
                    }
                }
                let _ = instructions.struct_new(record.type_id);
            }
            TypedExpr::TupleIndex { index, tuple, .. } => {
                let types = tuple.type_().tuple_types().expect("tuple type");
                let record = self.tuple_record(types);
                let _ = instructions
                    .expression(self, scope, tuple)
                    .field_get(record.type_id, record.field(*index as usize).index);
            }
            TypedExpr::BinOp {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, scope, left).if_else(
                    BOOL_VALTYPE,
                    |then_s| {
                        let _ = then_s.tail_expression(self, scope, right, tail);
                    },
                    |else_s| {
                        let _ = else_s.bool_const(false);
                    },
                );
            }
            TypedExpr::BinOp {
                operator: BinOp::Or,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, scope, left).if_else(
                    BOOL_VALTYPE,
                    |then_s| {
                        let _ = then_s.bool_const(true);
                    },
                    |else_s| {
                        let _ = else_s.tail_expression(self, scope, right, tail);
                    },
                );
            }
            TypedExpr::BinOp {
                location,
                operator,
                left,
                right,
                ..
            } => {
                let operands = [left.as_ref(), right.as_ref()].map(Operand::Expression);
                self.binary_operation(instructions, scope, *operator, *location, operands);
            }
            TypedExpr::NegateInt {
                location, value, ..
            } => {
                let _ = instructions
                    .with_int(self.context_int())
                    .int_const(&0.into());
                let _ = instructions.expression(self, scope, value);
                self.int_operation(instructions, IntOperation::Sub, location.start);
            }
            TypedExpr::NegateBool { value, .. } => {
                let _ = instructions.expression(self, scope, value).bool_not();
            }
            TypedExpr::Block { statements, .. } => {
                self.statements(instructions, scope, statements, tail);
            }
            TypedExpr::Pipeline {
                first_value,
                assignments,
                finally,
                ..
            } => {
                let others = assignments.iter().map(|(assignment, _)| assignment);
                let assignments = iter::once(first_value).chain(others);
                let scope = self.pipeline_assignments(instructions, scope, assignments);
                let _ = instructions.tail_expression(self, &scope, finally, tail);
            }
            TypedExpr::Var {
                name, constructor, ..
            } => match &constructor.variant {
                ValueConstructorVariant::LocalVariable { location, .. } => {
                    self.push_local_variable(instructions, scope, name, *location);
                }
                ValueConstructorVariant::ModuleConstant {
                    literal,
                    module,
                    name: constant_name,
                    ..
                } => {
                    let type_ = expression.type_();
                    self.push_module_constant(instructions, constant_name, module, literal, &type_);
                }
                ValueConstructorVariant::ModuleFn { module, name, .. } => {
                    self.push_function_value(instructions, module, name, &expression.type_());
                }
                ValueConstructorVariant::Record { name, .. } => {
                    self.push_constructor_value(instructions, name, &expression.type_());
                }
            },
            TypedExpr::Call { fun, arguments, .. } => {
                self.expression_call(instructions, scope, fun, arguments, tail);
            }
            TypedExpr::Fn {
                location,
                type_,
                arguments,
                body,
                ..
            } => {
                let (id, closure, captures) = self.function_literal(&FunctionCode {
                    location: *location,
                    type_,
                    arguments,
                    body,
                });
                if captures.is_empty() {
                    let closure = self.closure_global(id, &closure);
                    let _ = instructions.global_get(closure);
                } else {
                    let locals = scope.captures_locals(&captures);
                    self.push_new_closure(instructions, &closure, id, &captures, locals);
                }
            }
            TypedExpr::Case {
                type_,
                subjects,
                clauses,
                ..
            } => {
                let subjects = self.case_subjects(instructions, scope, subjects);
                let case_type = self.val_type(type_);
                let _ = instructions.block_(case_type, |case_b| {
                    self.case_clauses(case_b, scope, &subjects, clauses, tail);
                });
            }
            TypedExpr::Echo {
                location,
                type_,
                expression,
                message,
            } => {
                let echo = Echo {
                    location: *location,
                    type_,
                    expression: expression.as_deref(),
                    message: message.as_deref(),
                };
                self.expression_echo(instructions, scope, echo);
            }
            TypedExpr::RecordAccess { index, record, .. }
            | TypedExpr::PositionalAccess { index, record, .. } => {
                let _ = instructions.expression(self, scope, record);
                self.record_field_get(instructions, &record.type_(), *index);
            }
            TypedExpr::RecordUpdate {
                updated_record,
                updated_record_assigned_name,
                constructor,
                arguments,
                ..
            } => {
                let scope = match updated_record_assigned_name {
                    Some(name) => self.updated_record(instructions, scope, name, updated_record),
                    None => scope.clone(),
                };
                let id = self.static_callee(constructor).expect("record constructor");
                let _ = instructions
                    .expressions(self, &scope, arguments.iter().map(|arg| &arg.value))
                    .call(id);
            }
            TypedExpr::BitArray { segments, .. } => {
                self.expression_bit_array(instructions, scope, segments);
            }
            TypedExpr::ModuleSelect {
                constructor,
                module_name,
                label,
                ..
            } => match constructor {
                ModuleValueConstructor::Fn { .. } => {
                    self.push_function_value(instructions, module_name, label, &expression.type_());
                }
                ModuleValueConstructor::Record { name, .. } => {
                    self.push_constructor_value(instructions, name, &expression.type_());
                }
                ModuleValueConstructor::Constant { literal, .. } => {
                    self.push_module_constant(
                        instructions,
                        label,
                        module_name,
                        literal,
                        &expression.type_(),
                    );
                }
            },
            TypedExpr::Invalid { .. } => {
                panic!("invalid expressions should not reach code generation")
            }
        };
    }

    /// Evaluates the steps of a pipeline but the last one. Returns `scope` with
    /// their variables.
    fn pipeline_assignments<'b>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        assignments: impl Iterator<Item = &'b TypedPipelineAssignment>,
    ) -> Scope {
        let mut scope = scope.clone();
        for assignment in assignments {
            // The references to a pipe variable are defined at its value
            self.bind(assignment.value.location(), &assignment.value);
            let local = self.expression_local(
                instructions,
                &scope,
                &assignment.value,
                "pipeline_assignment",
                assignment.location,
            );
            scope = scope.insert_local(assignment.name.clone(), local);
        }
        scope
    }

    /// Evaluates the `record` of a record update. Returns `scope` with it in the
    /// variable `name`, from which the fields that do not change are read.
    fn updated_record(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        name: &EcoString,
        record: &TypedExpr,
    ) -> Scope {
        let local = self.expression_local(instructions, scope, record, "record", record.location());
        scope.insert_local(name.clone(), local)
    }

    /// The call of `fun` with `arguments`.
    pub(super) fn expression_call(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        fun: &TypedExpr,
        arguments: &[TypedCallArg],
        tail: bool,
    ) {
        // `return_call*` requires the callee results to match the
        // current function results. They do: both have the same Gleam
        // type, and equal Gleam types map to equal wasm types (module
        // validation fails otherwise). Constructors don't grow the
        // stack, so a tail call gains nothing there.
        let tail = tail && !fun.is_record_constructor_function();
        let target = self.call_target(fun, arguments);
        let (id, tail) = match target {
            CallTarget::Literal(function) => {
                let args = arguments.iter().map(|arg| &arg.value);
                self.function_literal_call(instructions, scope, &function, args, tail);
                return;
            }
            CallTarget::Dynamic => {
                self.closure_call(instructions, scope, fun, arguments, tail);
                return;
            }
            // A callee whose identity is known, see `specialization`
            CallTarget::Known(Known::Code(id)) => {
                // The closure is the first argument
                let _ = instructions.expression(self, scope, fun);
                (id, tail)
            }
            CallTarget::Known(known @ (Known::Function(id) | Known::Constructor(id))) => {
                if !fun.is_var() {
                    // Evaluated for its effects
                    let _ = instructions.expression(self, scope, fun).drop();
                }
                (id, tail && !matches!(known, Known::Constructor(_)))
            }
            CallTarget::Direct(id) => (id, tail),
            CallTarget::Local(ref info, id) => {
                // The captures are the first arguments
                for local in self.local_function_captures_locals(scope, info) {
                    let _ = instructions.local_get(local);
                }
                (id, tail)
            }
        };
        self.direct_call(instructions, scope, id, arguments, tail);
    }

    /// The call of the function `id`, whose arguments before `arguments` are on
    /// the stack.
    fn direct_call(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        id: FunctionId,
        arguments: &[TypedCallArg],
        tail: bool,
    ) {
        let Some((builtin, int)) = self.builtins.compiler_of(id) else {
            let _ = instructions
                .expressions(self, scope, arguments.iter().map(|arg| &arg.value))
                .call_maybe_tail(id, tail);
            return;
        };
        if self.builtin_with_locals(instructions, scope, builtin, int, arguments) {
            return;
        }
        for (index, arg) in arguments.iter().enumerate() {
            let _ = instructions
                .expression(self, scope, &arg.value)
                .with_int(int)
                .builtin_argument(builtin, index);
        }
        if !instructions.with_int(int).builtin_inline(builtin) {
            let _ = instructions.call_maybe_tail(id, tail);
        }
    }

    /// The call of `fun`, a closure: it is the first argument, and its field 0
    /// is the code to call, see `call_closure`.
    fn closure_call(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        fun: &TypedExpr,
        arguments: &[TypedCallArg],
        tail: bool,
    ) {
        let args = arguments.iter().map(|arg| &arg.value);
        if fun.is_var() {
            // Evaluating a variable again has no effects.
            let _ = instructions
                .expression(self, scope, fun)
                .expressions(self, scope, args)
                .expression(self, scope, fun);
        } else {
            let closure = self.named_local(&fun.type_(), "fun", fun.location());
            let _ = instructions
                .expression(self, scope, fun)
                .local_tee(closure)
                .expressions(self, scope, args)
                .local_get(closure);
        }
        let (params, return_) = fun.type_().fn_types().expect("function type");
        let closure = self.closure_type(params, return_);
        let _ = instructions.call_closure(closure, tail);
    }

    /// The value of the local variable `name`, defined at `definition`.
    pub(super) fn push_local_variable(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        name: &EcoString,
        definition: SrcSpan,
    ) {
        if let Some(info) = self.context.local_functions.get(&definition).cloned() {
            assert!(
                info.is_value,
                "local function {name} used as a value is not marked as one"
            );
            self.push_local_function_value(instructions, scope, &info);
        } else {
            let _ = instructions.local_get(scope.local(name));
        }
    }

    /// The closure of the function `name` of the module `module`.
    fn push_function_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) {
        let function = self.function_named(module, name, type_);
        self.push_closure_of(instructions, function, type_);
    }

    /// The value of the constructor `name`, which is a closure when it has
    /// fields.
    fn push_constructor_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        name: &EcoString,
        type_: &Arc<Type>,
    ) {
        if type_.fn_types().is_some() {
            let function = self.function_constructor_named(name, type_);
            self.push_closure_of(instructions, function, type_);
        } else if let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) {
            let _ = instructions.i32_const(Self::enum_value_index(&values, name) as i32);
        } else {
            let function = self.function_constructor_named(name, type_);
            let _ = instructions.call(function);
        }
    }

    fn assignment(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        assignment: &TypedAssignment,
        result: bool,
    ) -> Scope {
        if let Pattern::Variable { location, .. } = &assignment.pattern {
            self.bind(*location, &assignment.value);
        }
        let _ = instructions.expression(self, scope, &assignment.value);
        let mut match_ = Match {
            scope: scope.clone(),
            fail_target: instructions.no_fail_target(),
        };
        // The value of the assignment is the value of its expression
        if !result {
            let _ = instructions.pattern(self, &mut match_, &assignment.pattern);
        } else if let Pattern::Variable { name, .. } = &assignment.pattern {
            let _ = instructions
                .pattern(self, &mut match_, &assignment.pattern)
                .local_get(match_.scope.local(name));
        } else {
            let right = self.named_local(&assignment.type_(), "assignment", assignment.location);
            let _ = instructions
                .local_tee(right)
                .pattern(self, &mut match_, &assignment.pattern)
                .local_get(right);
        }
        match_.scope
    }
}
