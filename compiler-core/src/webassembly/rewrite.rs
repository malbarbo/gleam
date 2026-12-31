// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The walk of a rewrite of the code of a module before it is generated, such as
//! the one of `asserts`.

use vec1::vec1;

use super::*;
use crate::{
    ast::{BitArrayOption, FunctionLiteralKind, Import, Module, TypedDefinitions},
    type_::expression::Purity,
};

/// A change of the code of a module. A method that does not change its argument
/// gives it to the function of the walk, which goes to what it has inside.
pub(super) trait Rewrite: Sized {
    fn statement(&mut self, statement: &mut TypedStatement) {
        rewrite_statement(self, statement);
    }

    fn expression(&mut self, expression: &mut TypedExpr) {
        rewrite_expression(self, expression);
    }

    /// A guard has only constants, with no `assert` nor call.
    fn guard(&mut self, _guard: &mut TypedClauseGuard) {}
}

/// The place in the source of what a rewrite changes.
pub(super) struct Place<'a> {
    /// The path of the module from the root of its package.
    file: EcoString,
    /// The function at the top level of the module, empty in a constant.
    pub(super) function: EcoString,
    lines: &'a LineNumbers,
}

impl<'a> Place<'a> {
    pub(super) fn new(module: &TypedModule, lines: &'a LineNumbers) -> Self {
        Place {
            file: source_file(module),
            function: EcoString::new(),
            lines,
        }
    }

    /// `function(file, name, line, ..arguments)`, with the place of `location`,
    /// where `function` is defined at `definition` and gives a `return_`.
    pub(super) fn call(
        &self,
        location: SrcSpan,
        function: &WasmFunction,
        definition: SrcSpan,
        arguments: Vec<TypedExpr>,
        return_: Arc<Type>,
    ) -> TypedExpr {
        let string = |value: &EcoString| TypedExpr::String {
            location,
            type_: type_::string(),
            value: value.clone(),
        };
        let line = self.lines.line_number(location.start);
        let line = TypedExpr::Int {
            location,
            type_: type_::int(),
            value: line.to_string().into(),
            int_value: line.into(),
        };
        let values = [string(&self.file), string(&self.function), line]
            .into_iter()
            .chain(arguments)
            .collect_vec();
        let fun = TypedExpr::ModuleSelect {
            location,
            field_start: location.start,
            type_: type_::fn_(values.iter().map(|v| v.type_()).collect(), return_.clone()),
            label: function.function.clone(),
            module_name: function.module.clone(),
            module_alias: function
                .module
                .split('/')
                .next_back()
                .unwrap_or_default()
                .into(),
            constructor: ModuleValueConstructor::Fn {
                location: definition,
                module: function.module.clone(),
                name: function.function.clone(),
                external_erlang: None,
                external_javascript: None,
                field_map: None,
                documentation: None,
                purity: Purity::Impure,
            },
        };
        TypedExpr::Call {
            location,
            type_: return_,
            fun: Box::new(fun),
            arguments: values
                .into_iter()
                .map(|value| CallArg {
                    label: None,
                    location,
                    value,
                    implicit: None,
                })
                .collect(),
            open_parenthesis: None,
        }
    }
}

/// `fn() { statement }`, with the result `return_`. The name of a function
/// comes from `location`, so no other function has it.
pub(super) fn thunk(location: SrcSpan, statement: TypedStatement, return_: Arc<Type>) -> TypedExpr {
    TypedExpr::Fn {
        location,
        type_: type_::fn_(vec![], return_),
        kind: FunctionLiteralKind::Anonymous { head: location },
        arguments: vec![],
        body: vec1![statement],
        return_annotation: None,
        purity: Purity::Impure,
    }
}

/// Changes the expressions of `statement`.
pub(super) fn rewrite_statement(rewrite: &mut impl Rewrite, statement: &mut TypedStatement) {
    match statement {
        Statement::Expression(expression) => rewrite.expression(expression),
        Statement::Assignment(assignment) => {
            rewrite.expression(&mut assignment.value);
            if let AssignmentKind::Assert {
                message: Some(message),
                ..
            } = &mut assignment.kind
            {
                rewrite.expression(message);
            }
        }
        Statement::Use(use_) => rewrite.expression(&mut use_.call),
        Statement::Assert(assert) => {
            rewrite.expression(&mut assert.value);
            if let Some(message) = &mut assert.message {
                rewrite.expression(message);
            }
        }
    }
}

/// Changes the expressions of `expression`.
pub(super) fn rewrite_expression(rewrite: &mut impl Rewrite, expression: &mut TypedExpr) {
    let mut go = |expression: &mut TypedExpr| rewrite.expression(expression);
    match expression {
        TypedExpr::Block {
            statements: body, ..
        }
        | TypedExpr::Fn { body, .. } => body
            .iter_mut()
            .for_each(|statement| rewrite.statement(statement)),
        TypedExpr::Pipeline {
            first_value,
            assignments,
            finally,
            ..
        } => {
            go(&mut first_value.value);
            for (assignment, _) in assignments {
                go(&mut assignment.value);
            }
            go(finally);
        }
        TypedExpr::List { elements, tail, .. } => {
            elements.iter_mut().for_each(&mut go);
            if let Some(tail) = tail {
                go(tail);
            }
        }
        TypedExpr::Call { fun, arguments, .. } => {
            go(fun);
            arguments
                .iter_mut()
                .for_each(|argument| go(&mut argument.value));
        }
        TypedExpr::BinOp { left, right, .. } => {
            go(left);
            go(right);
        }
        TypedExpr::Case {
            subjects, clauses, ..
        } => {
            subjects.iter_mut().for_each(&mut go);
            for clause in clauses {
                rewrite.expression(&mut clause.then);
                if let Some(guard) = &mut clause.guard {
                    rewrite.guard(guard);
                }
            }
        }
        TypedExpr::RecordAccess { record, .. } | TypedExpr::PositionalAccess { record, .. } => {
            go(record)
        }
        TypedExpr::Tuple { elements, .. } => elements.iter_mut().for_each(&mut go),
        TypedExpr::TupleIndex { tuple, .. } => go(tuple),
        TypedExpr::Todo { message, .. } | TypedExpr::Panic { message, .. } => {
            if let Some(message) = message {
                go(message);
            }
        }
        TypedExpr::Echo {
            expression,
            message,
            ..
        } => {
            if let Some(expression) = expression {
                go(expression);
            }
            if let Some(message) = message {
                go(message);
            }
        }
        TypedExpr::BitArray { segments, .. } => {
            for segment in segments {
                go(&mut segment.value);
                for option in &mut segment.options {
                    if let BitArrayOption::Size { value, .. } = option {
                        go(value);
                    }
                }
            }
        }
        TypedExpr::RecordUpdate {
            updated_record,
            constructor,
            arguments,
            ..
        } => {
            go(updated_record);
            go(constructor);
            arguments
                .iter_mut()
                .for_each(|argument| go(&mut argument.value));
        }
        TypedExpr::NegateBool { value, .. } | TypedExpr::NegateInt { value, .. } => go(value),
        TypedExpr::Int { .. }
        | TypedExpr::Float { .. }
        | TypedExpr::String { .. }
        | TypedExpr::Var { .. }
        | TypedExpr::ModuleSelect { .. }
        | TypedExpr::Invalid { .. } => {}
    }
}

/// A copy of `module`, for a rewrite.
pub(super) fn clone_module(module: &TypedModule) -> TypedModule {
    let definitions = &module.definitions;
    Module {
        name: module.name.clone(),
        documentation: module.documentation.clone(),
        type_info: module.type_info.clone(),
        definitions: TypedDefinitions {
            imports: definitions.imports.clone(),
            constants: definitions.constants.clone(),
            custom_types: definitions.custom_types.clone(),
            type_aliases: definitions.type_aliases.clone(),
            functions: definitions.functions.clone(),
        },
        names: module.names.clone(),
        unused_definition_positions: module.unused_definition_positions.clone(),
    }
}

/// Imports `imported` in `module`, as a module calls only the functions of the
/// modules it imports.
pub(super) fn import(module: &mut TypedModule, imported: &EcoString) {
    module.definitions.imports.push(Import {
        documentation: None,
        location: SrcSpan::default(),
        module_location: SrcSpan::default(),
        module: imported.clone(),
        as_name: None,
        unqualified_values: vec![],
        unqualified_types: vec![],
        package: EcoString::new(),
    });
}

/// The path of `module` from the root of its package.
pub(super) fn source_file(module: &TypedModule) -> EcoString {
    ecow::eco_format!(
        "{}/{}.gleam",
        module.type_info.origin.folder_name(),
        module.name
    )
}
