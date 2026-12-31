// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The walk of a rewrite of the code of a module before it is generated, such as
//! the one of `asserts`.

use super::*;
use crate::ast::{BitArrayOption, Import, Module, TypedDefinitions};

/// A change of the code of a module. A method that does not change its argument
/// gives it to the function of the walk, which goes to what it has inside.
pub(super) trait Rewrite: Sized {
    fn statement(&mut self, statement: &mut TypedStatement) {
        rewrite_statement(self, statement);
    }

    fn expression(&mut self, expression: &mut TypedExpr) {
        rewrite_expression(self, expression);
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
            clauses.iter_mut().for_each(|clause| go(&mut clause.then));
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
