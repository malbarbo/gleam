// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The code of the statements and the expressions.

use super::*;

impl<'a> Generator<'a> {
    pub(super) fn statements(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        mut scope: Scope,
        statements: &[TypedStatement],
        tail: bool,
    ) {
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
                        self.local_function_value(&scope, instructions, &info);
                        let val_type = self.val_type(&info.type_());
                        let local = self.wasm_local(val_type);
                        let _ = instructions.local_set(local);
                        scope = scope.insert_local(info.closure_name(), local);
                    }
                    if rest.is_empty() {
                        self.local_function_value(&scope, instructions, &info);
                    }
                }
                Statement::Assignment(assignment)
                    if matches!(assignment.kind, AssignmentKind::Assert { .. })
                        || self.pattern_can_fail(&assignment.pattern) =>
                {
                    self.assignment_assert(scope, instructions, assignment, rest, tail);
                    break;
                }
                Statement::Assignment(assignment) => {
                    scope = self.assignment(scope, instructions, assignment, rest.is_empty());
                }
                Statement::Expression(expression) => {
                    let tail = tail && rest.is_empty();
                    let _ = instructions.tail_expression(self, scope.clone(), expression, tail);
                }
                Statement::Use(use_) => {
                    let tail = tail && rest.is_empty();
                    let _ = instructions.tail_expression(self, scope.clone(), &use_.call, tail);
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

    pub(super) fn _expression(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        expression: &TypedExpr,
        tail: bool,
    ) {
        let line = self.set_call_line(Some(expression.location().start));
        self.expression_code(scope, instructions, expression, tail);
        self.restore_call_line(line);
    }

    fn expression_code(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        expression: &TypedExpr,
        tail: bool,
    ) {
        match expression {
            TypedExpr::Todo { message, .. } | TypedExpr::Panic { message, .. } => {
                self.expression_todo_panic(scope, instructions, expression, message);
            }
            TypedExpr::Int { int_value, .. } => {
                let _ = instructions.int_const(int_value);
            }
            TypedExpr::Float { value, .. } => {
                let _ = instructions.float_const(value);
            }
            TypedExpr::String { value, .. } => {
                let index = self.string_index(value);
                let _ = instructions.global_as_non_null(index);
            }
            TypedExpr::List {
                type_,
                elements,
                tail,
                ..
            } => {
                let (custom_type, _) = self.definition_expect(type_);
                let supertype_index = self.mono_union_supertype_index(type_, &custom_type);
                if let Some(rest) = tail {
                    let _ = instructions.expression(self, scope.clone(), rest);
                } else {
                    let _ = instructions.ref_null(HeapType::Concrete(supertype_index));
                }
                if elements.is_empty() {
                    // `[]` is not a `Cons`, see `constructed`.
                    return;
                }
                let cons_fn = self.cons_constructor(type_);
                for element in elements.iter().rev() {
                    // Stack: [rest]
                    // Cons(rest, first) — constructor takes (rest, first) and adds tag
                    let _ = instructions
                        .expression(self, scope.clone(), element)
                        .call(cons_fn);
                }
            }
            TypedExpr::Tuple { elements, .. } => {
                let types = elements.iter().map(|e| e.type_()).collect_vec();
                let record = self.tuple_record(types);
                for (element, field) in elements.iter().zip(&record.fields) {
                    let _ = instructions.expression(self, scope.clone(), element);
                    if field.index.is_none() {
                        let _ = instructions.drop();
                    }
                }
                let _ = instructions.struct_new(record.type_index);
            }
            TypedExpr::TupleIndex { index, tuple, .. } => {
                let types = tuple.type_().tuple_types().expect("tuple type");
                let record = self.tuple_record(types);
                let _ = instructions
                    .expression(self, scope.clone(), tuple)
                    .field_get(record.type_index, record.field(*index as usize).index);
            }
            TypedExpr::BinOp {
                operator: BinOp::And,
                left,
                right,
                ..
            } => {
                let _ = instructions.expression(self, scope.clone(), left).if_else(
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
                let _ = instructions.expression(self, scope.clone(), left).if_else(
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
                self.binary_operation(&scope, instructions, operator, *location, operands);
            }
            TypedExpr::NegateInt {
                location, value, ..
            } => {
                let _ = instructions
                    .int_const(&0.into())
                    .expression(self, scope, value);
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
                let _ = instructions.tail_expression(self, scope, finally, tail);
            }
            TypedExpr::Var {
                name, constructor, ..
            } => match &constructor.variant {
                ValueConstructorVariant::LocalVariable { location, .. } => {
                    self.local_variable(&scope, instructions, name, *location);
                }
                ValueConstructorVariant::ModuleConstant { literal, .. } => {
                    self.constant_value(instructions, literal, &expression.type_());
                }
                ValueConstructorVariant::ModuleFn { module, name, .. } => {
                    self.function_value(instructions, module, name, &expression.type_());
                }
                ValueConstructorVariant::Record { name, .. } => {
                    self.constructor_value(instructions, name, &expression.type_());
                }
            },
            TypedExpr::Call { fun, arguments, .. } => {
                self.expression_call(scope, instructions, fun, arguments, tail);
            }
            TypedExpr::Fn {
                location,
                type_,
                arguments,
                body,
                ..
            } => {
                let (id, closure, captures) = self.function_literal(FunctionCode {
                    location: *location,
                    type_,
                    arguments,
                    body,
                });
                if captures.is_empty() {
                    let closure = self.closure_global(id, &closure);
                    let _ = instructions.global_get(closure);
                } else {
                    let locals = self.captures_locals(&scope, &captures);
                    self.closure_new(instructions, &closure, id, &captures, locals);
                }
            }
            TypedExpr::Case {
                type_,
                subjects,
                clauses,
                ..
            } => {
                let subjects = self.case_subjects(&scope, instructions, subjects);
                let case_type = self.val_type(type_);
                let _ = instructions.block_(case_type, |case_b| {
                    self.case_clauses(scope, case_b, &subjects, clauses, tail);
                });
            }
            echo @ TypedExpr::Echo {
                expression,
                message,
                ..
            } => {
                self.expression_echo(&scope, instructions, echo, expression, message);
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
                    None => scope,
                };
                let id = self.static_callee(constructor).expect("record constructor");
                let _ = instructions
                    .expressions(self, scope, arguments.iter().map(|arg| &arg.value))
                    .call(id);
            }
            TypedExpr::BitArray { segments, .. } => {
                self.expression_bit_array(scope, instructions, segments);
            }
            TypedExpr::ModuleSelect {
                constructor,
                module_name,
                label,
                ..
            } => match constructor {
                ModuleValueConstructor::Fn { .. } => {
                    self.function_value(instructions, module_name, label, &expression.type_());
                }
                ModuleValueConstructor::Record { name, .. } => {
                    self.constructor_value(instructions, name, &expression.type_());
                }
                ModuleValueConstructor::Constant { literal, .. } => {
                    self.constant_value(instructions, literal, &expression.type_());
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
        mut scope: Scope,
        assignments: impl Iterator<Item = &'b TypedPipelineAssignment>,
    ) -> Scope {
        for assignment in assignments {
            // The references to a pipe variable are defined at its value
            self.bind(assignment.value.location(), &assignment.value);
            let local = self.named_local(
                &assignment.type_(),
                "pipeline_assignment",
                assignment.location,
            );
            let _ = instructions
                .expression(self, scope.clone(), &assignment.value)
                .local_set(local);
            scope = scope.insert_local(assignment.name.clone(), local);
        }
        scope
    }

    /// Evaluates the `record` of a record update. Returns `scope` with it in the
    /// variable `name`, from which the fields that do not change are read.
    fn updated_record(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: Scope,
        name: &EcoString,
        record: &TypedExpr,
    ) -> Scope {
        let local = self.named_local(&record.type_(), "record", record.location());
        let _ = instructions
            .expression(self, scope.clone(), record)
            .local_set(local);
        scope.insert_local(name.clone(), local)
    }

    /// The call of `fun` with `arguments`.
    pub(super) fn expression_call(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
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
                self.function_literal_call(instructions, scope, function, args, tail);
                return;
            }
            CallTarget::Dynamic => {
                self.closure_call(instructions, scope, fun, arguments, tail);
                return;
            }
            // A callee whose identity is known, see `specialization`
            CallTarget::Known(Known::Code(id)) => {
                // The closure is the first argument
                let _ = instructions.expression(self, scope.clone(), fun);
                (id, tail)
            }
            CallTarget::Known(known @ (Known::Function(id) | Known::Constructor(id))) => {
                if !fun.is_var() {
                    // Evaluated for its effects
                    let _ = instructions.expression(self, scope.clone(), fun).drop();
                }
                (id, tail && !matches!(known, Known::Constructor(_)))
            }
            CallTarget::Direct(id) => (id, tail),
            CallTarget::Local(ref info, id) => {
                // The captures are the first arguments
                for local in self.local_function_captures_locals(&scope, info) {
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
        scope: Scope,
        id: FunctionId,
        arguments: &[TypedCallArg],
        tail: bool,
    ) {
        let Some(builtin) = self.builtins.external_of(id) else {
            let _ = instructions
                .expressions(self, scope, arguments.iter().map(|arg| &arg.value))
                .call_maybe_tail(id, tail);
            return;
        };
        if self.builtin_with_locals(instructions, &scope, builtin, arguments) {
            return;
        }
        for (index, arg) in arguments.iter().enumerate() {
            let _ = instructions
                .expression(self, scope.clone(), &arg.value)
                .builtin_argument(builtin, index);
        }
        if !instructions.builtin_inline(builtin) {
            let _ = instructions.call_maybe_tail(id, tail);
        }
    }

    /// The call of `fun`, a closure: it is the first argument, and its field 0
    /// is the code to call.
    fn closure_call(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: Scope,
        fun: &TypedExpr,
        arguments: &[TypedCallArg],
        tail: bool,
    ) {
        let args = arguments.iter().map(|arg| &arg.value);
        if fun.is_var() {
            // Evaluating a variable again has no effects.
            let _ = instructions
                .expression(self, scope.clone(), fun)
                .expressions(self, scope.clone(), args)
                .expression(self, scope, fun);
        } else {
            let closure = self.named_local(&fun.type_(), "fun", fun.location());
            let _ = instructions
                .expression(self, scope.clone(), fun)
                .local_tee(closure)
                .expressions(self, scope, args)
                .local_get(closure);
        }
        let (params, return_) = fun.type_().fn_types().expect("function type");
        let closure = self.closure_type(params, return_);
        let _ = instructions
            .struct_get(closure.type_index, 0)
            .call_ref_maybe_tail(closure.code_type_index, tail);
    }

    fn expression_todo_panic(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        expression: &TypedExpr,
        message: &Option<Box<TypedExpr>>,
    ) {
        let error = if expression.is_panic() {
            Failure::Panic
        } else {
            Failure::Todo
        };
        self.panic(
            instructions,
            scope,
            error,
            expression.location().start,
            message.as_deref(),
        );
    }

    /// The value of the local variable `name`, defined at `definition`.
    pub(super) fn local_variable(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        name: &EcoString,
        definition: SrcSpan,
    ) {
        if let Some(info) = self.context.local_functions.get(&definition).cloned() {
            assert!(
                info.is_value,
                "local function {name} used as a value is not marked as one"
            );
            self.local_function_value(scope, instructions, &info);
        } else {
            let _ = instructions.local_get(scope.local(name));
        }
    }

    /// The closure of the function `name` of the module `module`.
    fn function_value(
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
    fn constructor_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        name: &EcoString,
        type_: &Arc<Type>,
    ) {
        if type_.fn_types().is_some() {
            let function = self.constructor_function(name, type_);
            self.push_closure_of(instructions, function, type_);
        } else if let Some((CustomType::Enum { values }, _)) = self.custom_type(type_) {
            let _ = instructions.i32_const(Self::enum_value_index(&values, name) as i32);
        } else {
            let function = self.constructor_function(name, type_);
            let _ = instructions.call(function);
        }
    }

    fn assignment(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        assignment: &TypedAssignment,
        result: bool,
    ) -> Scope {
        if let Pattern::Variable { location, .. } = &assignment.pattern {
            self.bind(*location, &assignment.value);
        }
        let _ = instructions.expression(self, scope.clone(), &assignment.value);
        let mut match_ = Match {
            scope,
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
