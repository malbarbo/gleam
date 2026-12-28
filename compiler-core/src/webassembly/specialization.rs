// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Specialization of the functions with function parameters by the code of
//! their arguments.
//!
//! A function like `list.fold` is generated once for each type, and calling
//! its function parameter is a `call_ref` through the closure. When the code
//! of the argument is known where the function is called, the function is
//! also specialized for that code, and calling the parameter is a direct
//! `call`, which `wasm-opt` can inline:
//!
//! ```gleam
//! list.fold(xs, 0, int.add)               // fold with f = int.add
//! list.fold(xs, 0, fn(acc, x) { acc + k }) // fold with f = the literal code
//! ```
//!
//! The code of any expression is its identity, see `Generator::identity`:
//! each generated function records the identity of the value it returns,
//! so a call is known as well, and a case is known when all its clauses
//! have the same identity. A callee whose identity is known is also called
//! directly:
//!
//! ```gleam
//! list.sort(xs, order.reverse(int.compare)) // sort with the literal code of
//!                                           // reverse with int.compare
//! twice(g)(1)                               // the literal code of twice
//! ```
//!
//! The argument is still the same closure value, so equality, storing and
//! returning it behave as without the specialization. The known arguments
//! are kept by the location of the parameter definition, and not in its type,
//! because unification can make two parameters share a type.

use super::*;
use crate::ast::{
    ArgNames, TypedPipelineAssignment,
    visit::{visit_typed_assignment, visit_typed_expr_call, visit_typed_pipeline_assignment},
};
use captures::local_variable_definition;

/// The most specializations of a function for a type. The next ones use the
/// function specialized only by the type.
const MAX_SPECIALIZATIONS: usize = 32;

/// The identity of a function value: the code that calling it runs, when a
/// single one reaches it. Without one, the value is boxed: calling it is a
/// `call_ref` through the closure.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum Known {
    /// A function, called directly, without the closure.
    Function(FunctionId),
    /// A record constructor, called directly, but not as a tail call.
    Constructor(FunctionId),
    /// The code of a closure, called directly with the closure as its first
    /// argument.
    Code(FunctionId),
}

impl Known {
    fn id(self) -> FunctionId {
        match self {
            Known::Function(id) | Known::Constructor(id) | Known::Code(id) => id,
        }
    }
}

/// How a call is emitted, see `Generator::call_target`.
pub(super) enum CallTarget<'e> {
    /// A function literal called directly.
    Literal(FunctionCode<'e>),
    /// A callee whose identity is known.
    Known(Known),
    /// A function called directly: a specialization or a static callee.
    Direct(FunctionId),
    /// A local function, whose captures are the first arguments.
    Local(Rc<LocalFunction>, FunctionId),
    /// A `call_ref` through the closure.
    Dynamic,
}

/// The number of a generated function. The functions in its code are named
/// after it, as their code depends on the types it is generated for.
#[derive(Debug, Clone, Copy)]
pub(super) struct SpecializationId(u32);

impl SpecializationId {
    /// The one of the code outside a module function.
    pub(super) const OUTSIDE: Self = SpecializationId(0);
}

impl std::fmt::Display for SpecializationId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.0)
    }
}

/// A function used with a type.
#[derive(Clone, PartialEq, Eq, Hash)]
struct TypedFunctionKey {
    base_name: EcoString,
    type_name: EcoString,
}

#[derive(PartialEq, Eq, Hash)]
struct SpecializationKey {
    function: TypedFunctionKey,
    /// The identity of each argument, for the ones that specialize.
    knowns: Vec<Option<Known>>,
}

/// A specialization being generated.
struct Generating {
    base_name: EcoString,
    /// The identities of its parameters.
    knowns: Vec<Known>,
}

#[derive(Default)]
pub(super) struct Specializations {
    /// The number of functions that have a `SpecializationId`.
    allocated: u32,
    /// The specializations being generated, from the outermost.
    generating: Vec<Generating>,
    /// The codes made by the functions: literals and local functions. An
    /// identity that is not one of them is a module function or constructor.
    created: HashSet<FunctionId>,
    /// The name of each specialization, registered before its generation, so
    /// a recursive call finds its placeholder.
    names: HashMap<SpecializationKey, EcoString>,
    /// The number of specializations of each function and type.
    counts: HashMap<TypedFunctionKey, usize>,
    /// Which parameters of each function are specialized, by base name.
    parameters: HashMap<EcoString, Rc<[bool]>>,
    /// The identity of the value that each generated function returns. A
    /// function being generated has none yet.
    returns: HashMap<FunctionId, Known>,
}

impl Specializations {
    pub(super) fn allocate(&mut self) -> SpecializationId {
        self.allocated += 1;
        SpecializationId(self.allocated)
    }

    /// The name, from `base_name`, and the number of the new specialization
    /// `key`, unless its function has too many.
    fn reserve(
        &mut self,
        key: SpecializationKey,
        base_name: impl FnOnce() -> EcoString,
    ) -> Option<(EcoString, SpecializationId)> {
        let count = self.counts.entry(key.function.clone()).or_default();
        if *count >= MAX_SPECIALIZATIONS {
            return None;
        }
        *count += 1;
        let specialization = self.allocate();
        let name = ecow::eco_format!("{}${specialization}", base_name());
        let _ = self.names.insert(key, name.clone());
        Some((name, specialization))
    }

    /// The identity of the value that the function `id` returns, if known.
    pub(super) fn returned(&self, id: FunctionId) -> Option<Known> {
        self.returns.get(&id).copied()
    }

    pub(super) fn insert_returned(&mut self, id: FunctionId, known: Known) {
        let _ = self.returns.insert(id, known);
    }
}

/// A function with a body that a call names.
struct Callee<'a> {
    module: EcoString,
    function: &'a TypedFunction,
    base_name: EcoString,
}

impl<'a> Generator<'a> {
    /// The specialization of the function that `fun` names for the known
    /// function arguments of `arguments`, if any is known.
    fn specialized_callee(
        &mut self,
        fun: &TypedExpr,
        arguments: &[CallArg<TypedExpr>],
    ) -> Option<FunctionId> {
        let callee = self.callee_definition(fun)?;
        let knowns = self.known_arguments(&callee, arguments);
        if knowns.iter().all(Option::is_none) {
            return None;
        }
        let type_ = fun.type_();
        let key = SpecializationKey {
            function: TypedFunctionKey {
                base_name: callee.base_name.clone(),
                type_name: qualified_type_name(&type_),
            },
            knowns,
        };
        if let Some(name) = self.specializations.names.get(&key) {
            let id = self.find_function(name);
            return Some(id.expect("a specialization registered before its generation"));
        }
        let knowns = key.knowns.clone();
        let base_name = || instance_name(&callee.base_name, callee.function, &type_);
        let (name, specialization) = self.specializations.reserve(key, base_name)?;
        let id = self.code_specialization(&callee, &type_, &knowns, &name, specialization);
        Some(id)
    }

    /// The identity of each argument of a call of `callee`, for the ones that
    /// specialize it.
    fn known_arguments(
        &mut self,
        callee: &Callee<'a>,
        arguments: &[CallArg<TypedExpr>],
    ) -> Vec<Option<Known>> {
        let parameters = self.specialized_parameters(callee);
        if !parameters.contains(&true) {
            return vec![];
        }
        // A new code passed to a function being specialized could make a new
        // specialization of it, which makes a new code, and so on. The
        // generation is depth first, so every such chain goes through this
        // stack.
        let recursive = self
            .specializations
            .generating
            .iter()
            .any(|generating| generating.base_name == callee.base_name);
        arguments
            .iter()
            .zip(parameters.iter())
            .map(|(argument, specialized)| {
                if !*specialized {
                    return None;
                }
                let known = self.identity(&argument.value)?;
                (!recursive || self.stable(&callee.base_name, known)).then_some(known)
            })
            .collect()
    }

    /// The function with a body that `fun` names, if any.
    fn callee_definition(&self, fun: &TypedExpr) -> Option<Callee<'a>> {
        match static_target(fun)? {
            StaticTarget::Function { module, name } => self.module_function(module, name),
            StaticTarget::Constructor(_) => None,
        }
    }

    /// The function `name` of the module `module`, if it has a body that this
    /// program can specialize. The one of a shared function is only in the
    /// first program of the session.
    fn module_function(&self, module: &EcoString, name: &EcoString) -> Option<Callee<'a>> {
        let function = self.program.function(module, name);
        if function.external_webassembly.is_some() || self.is_shared(module, name) {
            return None;
        }
        Some(Callee {
            module: module.clone(),
            function,
            base_name: self.base_name(module, name),
        })
    }

    /// Which parameters of `callee` are specialized: the ones declared with a
    /// function type that its body calls or passes to a call, see
    /// `called_or_passed`. A parameter that is only stored gains
    /// nothing from it.
    fn specialized_parameters(&mut self, callee: &Callee<'a>) -> Rc<[bool]> {
        if let Some(parameters) = self.specializations.parameters.get(&callee.base_name) {
            return parameters.clone();
        }
        let function = callee.function;
        let mut used = called_or_passed(&function.body);
        if function.return_type.fn_types().is_some() {
            returned_variables(&function.body, &mut used);
        }
        let parameters: Rc<[bool]> = function
            .arguments
            .iter()
            .map(|argument| {
                argument.type_.fn_types().is_some()
                    && parameter_location(argument).is_some_and(|location| used.contains(&location))
            })
            .collect();
        let _ = self
            .specializations
            .parameters
            .insert(callee.base_name.clone(), parameters.clone());
        parameters
    }

    /// Whether `known` is stable for a specialization of the function
    /// `base_name` requested while it is being generated: a module function
    /// or constructor, or the identity of a parameter of a generation of it.
    /// Any other is new, and could make a new specialization, which makes a
    /// new code, and so on.
    fn stable(&self, base_name: &EcoString, known: Known) -> bool {
        if !self.specializations.created.contains(&known.id()) {
            return true;
        }
        self.specializations.generating.iter().any(|generating| {
            generating.base_name == *base_name && generating.knowns.contains(&known)
        })
    }

    /// The identity of the value of `expr`, if a single one reaches it.
    pub(super) fn identity(&mut self, expr: &TypedExpr) -> Option<Known> {
        let type_ = expr.type_();
        let (params, return_) = type_.fn_types()?;
        match expr {
            TypedExpr::Var { .. } | TypedExpr::ModuleSelect { .. } => {
                if let Some(location) = local_variable_definition(expr) {
                    if let Some(known) = self.context.known_arguments.get(&location) {
                        return Some(*known);
                    }
                    let info = self.context.local_functions.get(&location)?.clone();
                    return Some(self.local_function_identity(&info));
                }
                let id = self.static_callee(expr)?;
                Some(if expr.is_record_constructor_function() {
                    Known::Constructor(id)
                } else {
                    Known::Function(id)
                })
            }
            TypedExpr::Fn {
                location,
                arguments,
                body,
                ..
            } => {
                // The same code that the literal creates its closure with. It
                // is generated now, but the literal is generated next with the
                // same state: its identity is only asked where it is a value.
                let (id, ..) = self.function_literal(&FunctionCode {
                    location: *location,
                    type_: &type_,
                    arguments,
                    body,
                });
                let _ = self.specializations.created.insert(id);
                Some(Known::Code(id))
            }
            TypedExpr::Call { fun, arguments, .. } => {
                let id = match self.call_target(fun, arguments) {
                    CallTarget::Known(known) => known.id(),
                    CallTarget::Direct(id) | CallTarget::Local(_, id) => id,
                    CallTarget::Literal(_) | CallTarget::Dynamic => return None,
                };
                let known = self.specializations.returned(id)?;
                self.has_signature(known, params, return_).then_some(known)
            }
            TypedExpr::Block { statements, .. } => self.statements_identity(statements),
            TypedExpr::Case { clauses, .. } => {
                // A clause that does not return gives no value to join
                let knowns = clauses
                    .iter()
                    .filter(|clause| {
                        !matches!(
                            clause.then,
                            TypedExpr::Panic { .. } | TypedExpr::Todo { .. }
                        )
                    })
                    .map(|clause| self.identity(&clause.then))
                    .collect_vec();
                let first = (*knowns.first()?)?;
                knowns
                    .iter()
                    .all(|known| *known == Some(first))
                    .then_some(first)
            }
            TypedExpr::Pipeline {
                first_value,
                assignments,
                finally,
                ..
            } => {
                self.bind(first_value.value.location(), &first_value.value);
                for (assignment, _) in assignments {
                    self.bind(assignment.value.location(), &assignment.value);
                }
                self.identity(finally)
            }
            TypedExpr::Echo {
                expression: Some(expression),
                ..
            } => self.identity(expression),
            // Boxed
            TypedExpr::Int { .. }
            | TypedExpr::Float { .. }
            | TypedExpr::String { .. }
            | TypedExpr::List { .. }
            | TypedExpr::BinOp { .. }
            | TypedExpr::RecordAccess { .. }
            | TypedExpr::PositionalAccess { .. }
            | TypedExpr::Tuple { .. }
            | TypedExpr::TupleIndex { .. }
            | TypedExpr::Todo { .. }
            | TypedExpr::Panic { .. }
            | TypedExpr::Echo { .. }
            | TypedExpr::BitArray { .. }
            | TypedExpr::RecordUpdate { .. }
            | TypedExpr::NegateBool { .. }
            | TypedExpr::NegateInt { .. }
            | TypedExpr::Invalid { .. } => None,
        }
    }

    /// Whether the code of `known` has the wasm signature that calling a value
    /// of type `fn(params) -> return_` requires.
    fn has_signature(&mut self, known: Known, params: Vec<Arc<Type>>, return_: Arc<Type>) -> bool {
        let closure = match known {
            Known::Code(_) => {
                let closure = self.closure_type(params.clone(), return_.clone());
                Some(val_type_ref(closure.type_id))
            }
            Known::Function(_) | Known::Constructor(_) => None,
        };
        let expected_params = closure
            .into_iter()
            .chain(self.val_types(params))
            .collect_vec();
        let expected_results = self.val_types(iter::once(return_));
        let ty = self
            .wasm_module
            .types
            .get(self.wasm_module.funcs.get(known.id()).ty());
        ty.params() == expected_params && ty.results() == expected_results
    }

    /// The identity of the value of `statements`, binding their variables.
    fn statements_identity(&mut self, statements: &[TypedStatement]) -> Option<Known> {
        let (last, rest) = statements.split_last()?;
        for statement in rest {
            if let Statement::Assignment(assignment) = statement
                && let Pattern::Variable { location, .. } = &assignment.pattern
                && !matches!(assignment.kind, AssignmentKind::Assert { .. })
                && !self.context.local_functions.contains_key(location)
            {
                self.bind(*location, &assignment.value);
            }
        }
        match last {
            Statement::Expression(expr) => self.identity(expr),
            Statement::Assignment(assignment) => {
                if let Some(info) = self.local_function_definition(assignment).cloned() {
                    return Some(self.local_function_identity(&info));
                }
                self.identity(&assignment.value)
            }
            Statement::Use(_) | Statement::Assert(_) => None,
        }
    }

    /// The identity of the local function `info`.
    fn local_function_identity(&mut self, info: &LocalFunction) -> Known {
        let id = self.function_local(info);
        let captures = self.local_function_captures(info);
        let known = if captures.is_empty() {
            Known::Function(id)
        } else {
            Known::Code(self.function_closure_adapter(id, &info.type_(), &captures))
        };
        let _ = self.specializations.created.insert(known.id());
        known
    }

    /// Binds the variable defined at `location` to the identity of `value`.
    /// A variable can be bound more than once, as `identity` binds the
    /// variables of a block before its code is generated, so a boxed value
    /// removes the identity of a previous binding.
    pub(super) fn bind(&mut self, location: SrcSpan, value: &TypedExpr) {
        let known = self.identity(value);
        let known_arguments = &mut self.context.known_arguments;
        let _ = match known {
            Some(known) => known_arguments.insert(location, known),
            None => known_arguments.remove(&location),
        };
    }

    /// How the call of `fun` with `arguments` is emitted.
    pub(super) fn call_target<'e>(
        &mut self,
        fun: &'e TypedExpr,
        arguments: &[CallArg<TypedExpr>],
    ) -> CallTarget<'e> {
        if let Some(code) = FunctionCode::of_literal(fun) {
            return CallTarget::Literal(code);
        }
        if let Some(id) = self.specialized_callee(fun, arguments) {
            return CallTarget::Direct(id);
        }
        if let Some(info) = self.local_function_of(fun).cloned() {
            let id = self.function_local(&info);
            return CallTarget::Local(info, id);
        }
        if let Some(id) = self.static_callee(fun) {
            return CallTarget::Direct(id);
        }
        match self.identity(fun) {
            Some(known) => CallTarget::Known(known),
            None => CallTarget::Dynamic,
        }
    }

    /// Records the identity of the value that the function `id`, whose body
    /// is `body` and whose return type is `return_`, returns. It must be
    /// called before the state of the body is restored.
    pub(super) fn record_return(
        &mut self,
        id: FunctionId,
        return_: &Arc<Type>,
        body: &[TypedStatement],
    ) {
        if return_.fn_types().is_none() {
            return;
        }
        if let Some(known) = self.statements_identity(body) {
            self.specializations.insert_returned(id, known);
        }
    }

    /// The specialization `name` of `callee` used with type `type_` for the
    /// known function arguments `knowns`.
    fn code_specialization(
        &mut self,
        callee: &Callee<'a>,
        type_: &Arc<Type>,
        knowns: &[Option<Known>],
        name: &EcoString,
        specialization: SpecializationId,
    ) -> FunctionId {
        let known_arguments = callee
            .function
            .arguments
            .iter()
            .zip(knowns)
            .filter_map(|(argument, known)| Some((parameter_location(argument)?, (*known)?)))
            .collect();
        self.specializations.generating.push(Generating {
            base_name: callee.base_name.clone(),
            knowns: knowns.iter().flatten().copied().collect(),
        });
        let id = self.code_instance(
            callee.function,
            &callee.module,
            type_,
            name,
            specialization,
            known_arguments,
        );
        let _ = self.specializations.generating.pop();
        id
    }
}

/// Adds to `definitions` the definitions of the local variables that
/// `statements` returns.
fn returned_variables(statements: &[TypedStatement], definitions: &mut HashSet<SrcSpan>) {
    match statements.last() {
        Some(Statement::Expression(expr)) => returned_variable(expr, definitions),
        Some(Statement::Assignment(assignment)) => {
            returned_variable(&assignment.value, definitions);
        }
        Some(Statement::Use(_) | Statement::Assert(_)) | None => {}
    }
}

fn returned_variable(expr: &TypedExpr, definitions: &mut HashSet<SrcSpan>) {
    match expr {
        TypedExpr::Block { statements, .. } => returned_variables(statements, definitions),
        TypedExpr::Case { clauses, .. } => {
            for clause in clauses {
                returned_variable(&clause.then, definitions);
            }
        }
        TypedExpr::Pipeline { finally, .. } => returned_variable(finally, definitions),
        TypedExpr::Echo {
            expression: Some(expression),
            ..
        } => returned_variable(expression, definitions),
        TypedExpr::Var { .. } => definitions.extend(local_variable_definition(expr)),
        TypedExpr::Int { .. }
        | TypedExpr::Float { .. }
        | TypedExpr::String { .. }
        | TypedExpr::Fn { .. }
        | TypedExpr::List { .. }
        | TypedExpr::Call { .. }
        | TypedExpr::BinOp { .. }
        | TypedExpr::RecordAccess { .. }
        | TypedExpr::PositionalAccess { .. }
        | TypedExpr::ModuleSelect { .. }
        | TypedExpr::Tuple { .. }
        | TypedExpr::TupleIndex { .. }
        | TypedExpr::Todo { .. }
        | TypedExpr::Panic { .. }
        | TypedExpr::Echo { .. }
        | TypedExpr::BitArray { .. }
        | TypedExpr::RecordUpdate { .. }
        | TypedExpr::NegateBool { .. }
        | TypedExpr::NegateInt { .. }
        | TypedExpr::Invalid { .. } => {}
    }
}

/// Where the parameter `argument` is defined, which its references name.
fn parameter_location(argument: &TypedArg) -> Option<SrcSpan> {
    match &argument.names {
        ArgNames::Named { location, .. } => Some(*location),
        ArgNames::NamedLabelled { name_location, .. } => Some(*name_location),
        ArgNames::Discard { .. } | ArgNames::LabelledDiscard { .. } => None,
    }
}

/// The definitions of the local variables that `body` calls, passes to a
/// call or binds to another variable. Arguments of a constructor or an
/// external are only stored or given away, so they do not count.
fn called_or_passed(body: &[TypedStatement]) -> HashSet<SrcSpan> {
    let mut visitor = CallUses::default();
    for statement in body {
        visitor.visit_typed_statement(statement);
    }
    visitor.definitions
}

#[derive(Default)]
struct CallUses {
    definitions: HashSet<SrcSpan>,
}

impl<'ast> Visit<'ast> for CallUses {
    fn visit_typed_expr_call(
        &mut self,
        location: &'ast SrcSpan,
        type_: &'ast Arc<Type>,
        fun: &'ast TypedExpr,
        arguments: &'ast [TypedCallArg],
        open_parenthesis: &'ast Option<u32>,
    ) {
        let passed = (!stores_arguments(fun))
            .then_some(arguments)
            .into_iter()
            .flatten();
        let values = iter::once(fun).chain(passed.map(|argument| &argument.value));
        self.definitions
            .extend(values.filter_map(local_variable_definition));
        visit_typed_expr_call(self, location, type_, fun, arguments, open_parenthesis);
    }

    fn visit_typed_assignment(&mut self, assignment: &'ast TypedAssignment) {
        if let Pattern::Variable { .. } = assignment.pattern {
            self.definitions
                .extend(local_variable_definition(&assignment.value));
        }
        visit_typed_assignment(self, assignment);
    }

    fn visit_typed_pipeline_assignment(&mut self, assignment: &'ast TypedPipelineAssignment) {
        self.definitions
            .extend(local_variable_definition(&assignment.value));
        visit_typed_pipeline_assignment(self, assignment);
    }
}

/// Whether the function `fun` only stores its arguments or gives them away,
/// without calling them in Gleam code: a constructor or an external.
fn stores_arguments(fun: &TypedExpr) -> bool {
    fun.is_record_constructor_function()
        || matches!(
            fun,
            TypedExpr::Var {
                constructor: ValueConstructor {
                    variant: ValueConstructorVariant::ModuleFn {
                        external_webassembly: Some(_),
                        ..
                    },
                    ..
                },
                ..
            }
        )
}
