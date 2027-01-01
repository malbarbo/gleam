// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The local variables that a function binds and references, and the ones that
//! it captures.

use ecow::EcoString;
use itertools::Itertools;
use std::{
    collections::{HashMap, HashSet},
    sync::Arc,
};

use crate::{
    ast::{
        ArgNames, AssignName, BoundVariable, BoundVariableName, FunctionLiteralKind, Pattern,
        StringPrefixLeftSideAssignment, TypeAst, TypedArg, TypedAssignment, TypedClause, TypedExpr,
        TypedPattern, TypedStatement,
        visit::{
            Visit, visit_typed_assignment, visit_typed_clause, visit_typed_expr_call,
            visit_typed_expr_fn, visit_typed_pattern_assign,
        },
    },
    type_::{Type, TypedCallArg, ValueConstructor, ValueConstructorVariant, error::VariableOrigin},
};
use src_span::SrcSpan;
use vec1::Vec1;

use super::functions::FunctionCode;

/// A local variable that a function uses but does not bind.
#[derive(Debug, Clone)]
pub(super) struct Capture {
    pub name: EcoString,
    pub type_: Arc<Type>,
    /// Where the variable is bound, outside the function.
    pub definition: SrcSpan,
    /// Whether a reference to it is not the function of a call.
    pub is_value: bool,
}

/// The local variables captured by the function `location` with these
/// arguments and body, in visit order.
///
/// A variable is identified by its name and the location where it is bound,
/// so a reference is captured when it is not bound by the function or by a
/// function nested in it. Generated variables (`_pipe`, `_capture`, `_use0`,
/// `_record`) are never captured, as they are bound and used in the same
/// function, and the user can not refer to a name that starts with `_`.
pub(super) fn captures(
    location: SrcSpan,
    arguments: &[TypedArg],
    body: &[TypedStatement],
) -> Vec<Capture> {
    Variables::of(arguments, body).captures(location)
}

/// A reference to a local variable.
pub(super) struct Reference {
    pub name: EcoString,
    pub type_: Arc<Type>,
    /// Where the variable is referenced.
    pub location: SrcSpan,
    /// Where the variable is bound.
    pub definition: SrcSpan,
    /// Whether the reference is not the function of a call, see
    /// `local_variable_definition`.
    pub is_value: bool,
}

/// A function bound to a variable by `let`.
pub(super) struct LetFunction<'a> {
    pub name: &'a EcoString,
    /// Where the variable is bound.
    pub definition: SrcSpan,
    pub code: FunctionCode<'a>,
    /// Whether it is in the body of another function bound by `let`.
    pub nested: bool,
}

/// The local variables that a function body binds and references, and the
/// functions it binds by `let`, collected in a single visit.
#[derive(Default)]
pub(super) struct Variables<'a> {
    /// The variables bound in the body, by definition location and name.
    bindings: HashSet<(SrcSpan, EcoString)>,
    /// The references to local variables, in visit order.
    pub references: Vec<Reference>,
    /// The functions bound by `let`, in source order.
    pub let_functions: Vec<LetFunction<'a>>,
    /// The arguments, and the variables bound by the patterns of `let` and of
    /// `case`, with their types.
    pub bound: Vec<BoundVariable>,
    /// How many functions bound by `let` contain the visit.
    depth: usize,
}

impl<'a> Variables<'a> {
    pub(super) fn of(arguments: &'a [TypedArg], body: &'a [TypedStatement]) -> Self {
        let mut variables = Variables::default();
        for argument in arguments {
            variables.bind_argument(argument);
        }
        for statement in body {
            variables.visit_typed_statement(statement);
        }
        variables
    }

    /// The variables referenced but not bound, see `captures`.
    fn captures(&self, location: SrcSpan) -> Vec<Capture> {
        let mut captured: HashMap<_, usize> = HashMap::new();
        let mut captures: Vec<Capture> = vec![];
        for reference in &self.references {
            let key = (reference.definition, reference.name.clone());
            if is_generated(&reference.name) || self.bindings.contains(&key) {
                continue;
            }
            if let Some(capture) = captured
                .get(&key)
                .and_then(|&index| captures.get_mut(index))
            {
                capture.is_value |= reference.is_value;
                continue;
            }
            let (definition, name) = key;
            if location.start <= definition.start && definition.end <= location.end {
                panic!("binding of variable {name} at {definition:?} not found in the function");
            }
            let _ = captured.insert((definition, name.clone()), captures.len());
            captures.push(Capture {
                name,
                type_: reference.type_.clone(),
                definition,
                is_value: reference.is_value,
            });
        }
        debug_assert!(
            captures.iter().map(|capture| &capture.name).all_unique(),
            "each captured name denotes a single variable"
        );
        captures
    }

    fn bind(&mut self, name: &EcoString, location: SrcSpan) {
        if !is_generated(name) {
            let _ = self.bindings.insert((location, name.clone()));
        }
    }

    fn bind_argument(&mut self, argument: &TypedArg) {
        match &argument.names {
            ArgNames::Named { name, location }
            | ArgNames::NamedLabelled {
                name,
                name_location: location,
                ..
            } => {
                self.bind(name, *location);
                self.bound.push(BoundVariable {
                    name: BoundVariableName::Regular { name: name.clone() },
                    location: *location,
                    type_: argument.type_.clone(),
                });
            }
            ArgNames::Discard { .. } | ArgNames::LabelledDiscard { .. } => {}
        }
    }

    fn reference(
        &mut self,
        name: &EcoString,
        type_: &Arc<Type>,
        location: SrcSpan,
        definition: SrcSpan,
        is_value: bool,
    ) {
        self.references.push(Reference {
            name: name.clone(),
            type_: type_.clone(),
            location,
            definition,
            is_value,
        });
    }
}

/// Whether `name` is of a variable that the compiler makes, as `_pipe`.
pub(super) fn is_generated(name: &str) -> bool {
    name.starts_with('_')
}

/// Where the local variable that `expr` names is bound. A call whose function
/// is a local function named this way is direct, and every other reference to
/// it is a value, see `Generator::local_function_of`.
pub(super) fn local_variable_definition(expr: &TypedExpr) -> Option<SrcSpan> {
    if let TypedExpr::Var {
        constructor:
            ValueConstructor {
                variant: ValueConstructorVariant::LocalVariable { location, .. },
                ..
            },
        ..
    } = expr
    {
        Some(*location)
    } else {
        None
    }
}

impl<'ast> Visit<'ast> for Variables<'ast> {
    fn visit_typed_expr_fn(
        &mut self,
        location: &'ast SrcSpan,
        type_: &'ast Arc<Type>,
        kind: &'ast FunctionLiteralKind,
        arguments: &'ast [TypedArg],
        body: &'ast Vec1<TypedStatement>,
        return_annotation: &'ast Option<TypeAst>,
    ) {
        for argument in arguments {
            self.bind_argument(argument);
        }
        visit_typed_expr_fn(
            self,
            location,
            type_,
            kind,
            arguments,
            body,
            return_annotation,
        );
    }

    fn visit_typed_assignment(&mut self, assignment: &'ast TypedAssignment) {
        self.bound.extend(assignment.pattern.bound_variables());
        let is_function = if let Pattern::Variable {
            location: definition,
            name,
            ..
        } = &assignment.pattern
            && let Some(code) = FunctionCode::of_literal(&assignment.value)
        {
            self.let_functions.push(LetFunction {
                name,
                definition: *definition,
                code,
                nested: self.depth > 0,
            });
            self.depth += 1;
            true
        } else {
            false
        };
        visit_typed_assignment(self, assignment);
        if is_function {
            self.depth -= 1;
        }
    }

    fn visit_typed_clause(&mut self, clause: &'ast TypedClause) {
        self.bound.extend(clause.bound_variables());
        visit_typed_clause(self, clause);
    }

    fn visit_typed_expr_call(
        &mut self,
        location: &'ast SrcSpan,
        type_: &'ast Arc<Type>,
        fun: &'ast TypedExpr,
        arguments: &'ast [TypedCallArg],
        open_parenthesis: &'ast Option<u32>,
    ) {
        if let (Some(definition), TypedExpr::Var { name, .. }) =
            (local_variable_definition(fun), fun)
        {
            self.reference(name, &fun.type_(), fun.location(), definition, false);
            for argument in arguments {
                self.visit_typed_call_arg(argument);
            }
        } else {
            visit_typed_expr_call(self, location, type_, fun, arguments, open_parenthesis);
        }
    }

    fn visit_typed_expr_var(
        &mut self,
        location: &'ast SrcSpan,
        constructor: &'ast ValueConstructor,
        name: &'ast EcoString,
    ) {
        if let ValueConstructorVariant::LocalVariable {
            location: definition,
            ..
        } = &constructor.variant
        {
            self.reference(name, &constructor.type_, *location, *definition, true);
        }
    }

    fn visit_typed_clause_guard_var(
        &mut self,
        location: &'ast SrcSpan,
        name: &'ast EcoString,
        type_: &'ast Arc<Type>,
        definition_location: &'ast SrcSpan,
        _origin: &'ast VariableOrigin,
    ) {
        self.reference(name, type_, *location, *definition_location, true);
    }

    fn visit_typed_bit_array_size_variable(
        &mut self,
        location: &'ast SrcSpan,
        name: &'ast EcoString,
        constructor: &'ast Option<Box<ValueConstructor>>,
        type_: &'ast Arc<Type>,
    ) {
        if let Some(constructor) = constructor
            && let ValueConstructorVariant::LocalVariable {
                location: definition,
                ..
            } = &constructor.variant
        {
            self.reference(name, type_, *location, *definition, true);
        }
    }

    fn visit_typed_pattern_variable(
        &mut self,
        location: &'ast SrcSpan,
        name: &'ast EcoString,
        _type_: &'ast Arc<Type>,
        _origin: &'ast VariableOrigin,
    ) {
        self.bind(name, *location);
    }

    fn visit_typed_pattern_assign(
        &mut self,
        location: &'ast SrcSpan,
        name: &'ast EcoString,
        pattern: &'ast TypedPattern,
    ) {
        self.bind(name, *location);
        visit_typed_pattern_assign(self, location, name, pattern);
    }

    fn visit_typed_pattern_string_prefix(
        &mut self,
        _location: &'ast SrcSpan,
        _left_location: &'ast SrcSpan,
        left_side_assignment: &'ast Option<StringPrefixLeftSideAssignment>,
        right_location: &'ast SrcSpan,
        _left_side_string: &'ast EcoString,
        right_side_assignment: &'ast AssignName,
    ) {
        // The left variable is bound at its name up to the end of the
        // assignment, see the pattern typer
        if let Some(left) = left_side_assignment {
            let location = SrcSpan::new(left.name_start_position, left.location.end);
            self.bind(&left.name, location);
        }
        if let AssignName::Variable(name) = right_side_assignment {
            self.bind(name, *right_location);
        }
    }
}
