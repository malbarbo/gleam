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
                        scope = scope.insert_local(hidden_name(&info, &capture.name), local);
                    }
                    if info.is_value && !captures.is_empty() {
                        self.local_function_value(&scope, instructions, &info);
                        let val_type = self.val_type(&info.type_());
                        let local = self.wasm_local(val_type);
                        let _ = instructions.local_set(local);
                        scope = scope.insert_local(closure_name(&info), local);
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
                let _ = self.list_cons_type(type_);
                if let Some(rest) = tail {
                    let _ = instructions.expression(self, scope.clone(), rest);
                } else {
                    let _ = instructions.ref_null(HeapType::Concrete(supertype_index));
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
                let field_indices = self.field_indices(&types);
                let type_index = self.tuple_type_index(types);
                for (element, field) in elements.iter().zip(field_indices) {
                    let _ = instructions.expression(self, scope.clone(), element);
                    if field.is_none() {
                        let _ = instructions.drop();
                    }
                }
                let _ = instructions.struct_new(type_index);
            }
            TypedExpr::TupleIndex { index, tuple, .. } => {
                let types = tuple.type_().tuple_types().expect("tuple type");
                let field = self.field_index(&types, *index);
                let type_index = self.tuple_type_index(types);
                let _ = instructions
                    .expression(self, scope.clone(), tuple)
                    .field_get(type_index, field);
            }
            TypedExpr::PositionalAccess { index, record, .. } => {
                // Same as RecordAccess but by position
                let (custom_type, args) = self.custom_type_expect(&record.type_());
                match custom_type {
                    CustomType::Struct { custom_type } => {
                        let (type_index, types) =
                            self.mono_struct_type_index(&record.type_(), &custom_type, &args);
                        let field = self.field_index(&types, *index);
                        let _ = instructions
                            .expression(self, scope, record)
                            .field_get(type_index, field);
                    }
                    CustomType::Union { custom_type } => {
                        let layout = self.union_layout(&record.type_());
                        if let Some(variant) = record.type_().custom_type_inferred_variant() {
                            let variant = variant as usize;
                            let (_, type_index, _) = self.mono_union_subtype_index(
                                &record.type_(),
                                &custom_type,
                                variant,
                                &args,
                            );
                            let field_index = layout.field(variant, *index);
                            let _ = instructions
                                .expression(self, scope, record)
                                .variant_field_get(type_index, field_index);
                        } else {
                            let supertype_index =
                                self.mono_union_supertype_index(&record.type_(), &custom_type);
                            let field_index = layout.shared_field(*index);
                            let _ = instructions
                                .expression(self, scope, record)
                                .field_get(supertype_index, field_index);
                        }
                    }
                    CustomType::External(_)
                    | CustomType::Runtime { .. }
                    | CustomType::Array
                    | CustomType::Enum { .. } => {
                        panic!("external/enum types should not reach code generation")
                    }
                }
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
            } => match self.checked_int_bin_op(operator, right) {
                Some(operation) => {
                    let _ = instructions
                        .expression(self, scope.clone(), left)
                        .expression(self, scope, right);
                    self.checked_int_operation(instructions, operation, location.start);
                }
                None => {
                    self.expression_bin_op(scope, instructions, operator, left, right);
                }
            },
            TypedExpr::NegateInt {
                location, value, ..
            } => {
                let _ = instructions
                    .int_const(&0.into())
                    .expression(self, scope, value);
                if self.checks_int_overflow() {
                    self.checked_int_operation(instructions, IntOperation::Sub, location.start);
                } else {
                    let _ = instructions.int_sub();
                }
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
                let mut scope = scope;
                let others = assignments.iter().map(|(assignment, _)| assignment);
                for assignment in iter::once(first_value).chain(others) {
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
            TypedExpr::RecordAccess { index, record, .. } => {
                let (custom_type, args) = self.custom_type_expect(&record.type_());
                match custom_type {
                    CustomType::Struct { custom_type } => {
                        let (type_index, types) =
                            self.mono_struct_type_index(&record.type_(), &custom_type, &args);
                        let field = self.field_index(&types, *index);
                        let _ = instructions
                            .expression(self, scope, record)
                            .field_get(type_index, field);
                    }
                    CustomType::Union { custom_type } => {
                        let _ = instructions.expression(self, scope, record);
                        self.union_field_get(
                            instructions,
                            &record.type_(),
                            &custom_type,
                            &args,
                            *index,
                        );
                    }
                    CustomType::External(_)
                    | CustomType::Runtime { .. }
                    | CustomType::Array
                    | CustomType::Enum { .. } => {
                        panic!("external/enum types should not reach code generation")
                    }
                }
            }
            TypedExpr::RecordUpdate {
                type_,
                updated_record,
                updated_record_assigned_name,
                constructor,
                arguments,
                ..
            } => {
                let scope = if let Some(name) = updated_record_assigned_name {
                    let local = self.named_local(
                        &updated_record.type_(),
                        "record",
                        updated_record.location(),
                    );
                    let _ = instructions
                        .expression(self, scope.clone(), updated_record)
                        .local_set(local);
                    scope.insert_local(name.clone(), local)
                } else {
                    scope
                };
                let (custom_type, _) = self.custom_type_expect(type_);
                match custom_type {
                    CustomType::Struct { .. } | CustomType::Union { .. } => {
                        let id = self.static_callee(constructor).expect("record constructor");
                        let _ = instructions
                            .expressions(self, scope, arguments.iter().map(|arg| &arg.value))
                            .call(id);
                    }
                    CustomType::External(_)
                    | CustomType::Runtime { .. }
                    | CustomType::Array
                    | CustomType::Enum { .. } => {
                        panic!("external/enum types should not reach code generation")
                    }
                }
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
        let args = arguments.iter().map(|arg| &arg.value);
        let target = self.call_target(fun, arguments);
        let direct = match target {
            CallTarget::Literal(function) => {
                self.function_literal_call(instructions, scope, function, args, tail);
                return;
            }
            // A callee whose identity is known, see `specialization`
            CallTarget::Known(Known::Code(id)) => {
                // The closure is the first argument
                let _ = instructions.expression(self, scope.clone(), fun);
                Some((id, tail))
            }
            CallTarget::Known(known @ (Known::Function(id) | Known::Constructor(id))) => {
                if !fun.is_var() {
                    // Evaluated for its effects
                    let _ = instructions.expression(self, scope.clone(), fun).drop();
                }
                Some((id, tail && !matches!(known, Known::Constructor(_))))
            }
            CallTarget::Direct(id) => Some((id, tail)),
            CallTarget::Local(ref info, id) => {
                // The captures are the first arguments
                for local in self.local_function_captures_locals(&scope, info) {
                    let _ = instructions.local_get(local);
                }
                Some((id, tail))
            }
            CallTarget::Dynamic => None,
        };
        if let Some((id, tail)) = direct {
            let builtin = self.builtins.external_of(id);
            if let Some(
                builtin @ (BuiltinFunctionExternal::IntBitwiseShiftLeft
                | BuiltinFunctionExternal::IntBitwiseShiftRight),
            ) = builtin
                && let [x, n] = arguments
            {
                // A shift is emitted in place, by a constant amount
                // or by any amount.
                let left = builtin == BuiltinFunctionExternal::IntBitwiseShiftLeft;
                let _ = instructions.expression(self, scope.clone(), &x.value);
                if let TypedExpr::Int { int_value, .. } = &n.value {
                    let _ = instructions.int_shift_by(left, int_value);
                } else {
                    let value = self.wasm_local(self.repr.int.val_type());
                    let amount = self.wasm_local(self.repr.int.val_type());
                    let _ = instructions
                        .local_set(value)
                        .expression(self, scope, &n.value)
                        .local_set(amount)
                        .int_shift(left, value, amount);
                }
                return;
            }
            if builtin == Some(BuiltinFunctionExternal::BytesGet)
                && let [words, i] = arguments
            {
                // Emitted in place, with a local for the index.
                let index = self.wasm_local(ValType::I32);
                let _ = instructions
                    .expression(self, scope.clone(), &words.value)
                    .expression(self, scope, &i.value)
                    .int_to_i32()
                    .words_get_byte(index)
                    .i32_to_int();
                return;
            }
            if let Some(builtin) = builtin {
                for (index, arg) in arguments.iter().enumerate() {
                    let _ = instructions
                        .expression(self, scope.clone(), &arg.value)
                        .builtin_argument(builtin, index);
                }
            } else {
                let _ = instructions.expressions(self, scope, args);
            }
            if !builtin.is_some_and(|builtin| instructions.builtin_inline(builtin)) {
                let _ = instructions.call_maybe_tail(id, tail);
            }
        } else {
            // The closure is the first argument, and its field 0 is
            // the code to call.
            if fun.is_var() {
                // Evaluating a variable again has no effects.
                let _ = instructions
                    .expression(self, scope.clone(), fun)
                    .expressions(self, scope.clone(), args)
                    .expression(self, scope, fun);
            } else {
                let index = self.named_local(&fun.type_(), "fun", fun.location());
                let _ = instructions
                    .expression(self, scope.clone(), fun)
                    .local_tee(index)
                    .expressions(self, scope, args)
                    .local_get(index);
            }
            let (params, return_) = fun.type_().fn_types().expect("function type");
            let closure = self.closure_type(params, return_);
            let _ = instructions
                .struct_get(closure.type_index, 0)
                .call_ref_maybe_tail(closure.code_type_index, tail);
        }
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

    /// The locals for the operands of a division that checks its divisor, which
    /// reads them again. An operand that is a local variable is read from its
    /// local, and another one is stored in a new local.
    fn div_operands(
        &mut self,
        scope: &Scope,
        operator: &BinOp,
        left: &TypedExpr,
        right: &TypedExpr,
    ) -> Option<(LocalId, LocalId)> {
        if !matches!(
            operator,
            BinOp::DivInt | BinOp::RemainderInt | BinOp::DivFloat
        ) || divisor_is_safe(operator, right)
        {
            return None;
        }
        let mut operand = |expression: &TypedExpr, prefix| match expression.var_name() {
            Some(name) if expression.is_local_var() => scope.local(name),
            _ => self.named_local(&expression.type_(), prefix, expression.location()),
        };
        Some((operand(left, "div_left"), operand(right, "div_right")))
    }

    fn expression_bin_op(
        &mut self,
        scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        name: &BinOp,
        left: &TypedExpr,
        right: &TypedExpr,
    ) {
        let div_operands = self.div_operands(&scope, name, left, right);
        let _ = instructions
            .expression(self, scope.clone(), left)
            .expression(self, scope.clone(), right);

        let _ = match name {
            BinOp::And | BinOp::Or => {
                unreachable!("short-circuit operators are generated in _expression")
            }
            // Int
            BinOp::AddInt => instructions.int_add(),
            BinOp::SubInt => instructions.int_sub(),
            BinOp::MultInt => instructions.int_mul(),
            BinOp::DivInt => match div_operands {
                Some((left, right)) => instructions.int_div(left, right),
                None => instructions.int_div_s(),
            },
            BinOp::RemainderInt => match div_operands {
                Some((left, right)) => instructions.int_rem(left, right),
                None => instructions.int_rem_s(),
            },
            BinOp::LtInt => instructions.int_lt(),
            BinOp::LtEqInt => instructions.int_le(),
            BinOp::GtInt => instructions.int_gt(),
            BinOp::GtEqInt => instructions.int_ge(),
            // Float
            BinOp::AddFloat => instructions.float_add(),
            BinOp::SubFloat => instructions.float_sub(),
            BinOp::MultFloat => instructions.float_mul(),
            BinOp::DivFloat => match div_operands {
                Some((left, right)) => instructions.float_div(left, right),
                None => instructions.float_div_raw(),
            },
            BinOp::LtFloat => instructions.float_lt(),
            BinOp::LtEqFloat => instructions.float_le(),
            BinOp::GtFloat => instructions.float_gt(),
            BinOp::GtEqFloat => instructions.float_ge(),
            // String
            BinOp::Concatenate => {
                let concat = self.function_string_concat();
                instructions.call(concat)
            }
            // Eq
            BinOp::Eq | BinOp::NotEq => {
                let eq = self.function_eq(&left.type_());
                let _ = instructions.eq(eq);
                if let BinOp::NotEq = name {
                    let _ = instructions.bool_not();
                }
                instructions
            }
        };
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
        mut scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        assignment: &TypedAssignment,
        result: bool,
    ) -> Scope {
        if let Pattern::Variable { location, .. } = &assignment.pattern {
            self.bind(*location, &assignment.value);
        }
        let fail_target = instructions.no_fail_target();
        let _ = instructions.expression(self, scope.clone(), &assignment.value);
        // The value of the assignment is the value of its expression
        if !result {
            let _ = instructions.pattern(self, &mut scope, &assignment.pattern, fail_target);
        } else if let Pattern::Variable { name, .. } = &assignment.pattern {
            let _ = instructions
                .pattern(self, &mut scope, &assignment.pattern, fail_target)
                .local_get(scope.local(name));
        } else {
            let right = self.named_local(&assignment.type_(), "assignment", assignment.location);
            let _ = instructions
                .local_tee(right)
                .pattern(self, &mut scope, &assignment.pattern, fail_target)
                .local_get(right);
        }
        scope
    }
}
