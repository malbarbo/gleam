// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The types of Gleam: their names in the messages and in the generated code,
//! and what the generator asks of them.

use super::*;

/// The largest depth of a type, as `List(List(Int))` has depth 3, and the
/// largest number of types in it, counting the type and each of its
/// arguments, see `val_type`. Types of real programs are much smaller. A type
/// that grows without bound passes the depth when it grows by one level each
/// time, as `List(a)`, and the size first when it doubles, as `#(a, a)`. The
/// depth also bounds the recursion of the generation, which goes one level
/// deeper for each larger type.
pub(super) const TYPE_DEPTH_LIMIT: usize = 20;

pub(super) const TYPE_SIZE_LIMIT: usize = 1000;

/// A type in the keys of the generated functions: its name qualified by its
/// module, as two types can have the same printed name.
#[derive(Hash, PartialEq, Eq, Clone, Debug)]
pub(super) struct TypeKey(EcoString);

impl TypeKey {
    pub(super) fn new(type_: &Arc<Type>) -> Self {
        Self(qualified_type_name(type_))
    }

    /// The key of the variant `constructor` of `type_`.
    pub(super) fn variant(type_: &Arc<Type>, constructor: &str) -> Self {
        Self(ecow::eco_format!(
            "{}.{constructor}",
            qualified_type_name(type_)
        ))
    }
}

impl std::fmt::Display for TypeKey {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(&self.0)
    }
}

impl<'a> Generator<'a> {
    pub(super) fn type_pretty_name(&self, type_: &Arc<Type>) -> EcoString {
        type_pretty_name(&self.program.module.names, type_)
    }
}

/// The type of the only param of `fn_type`, the type `fn(a) -> b` of a builtin
/// for any `a`.
pub(super) fn only_param(fn_type: &Arc<Type>) -> Arc<Type> {
    let (params, _) = fn_type.fn_types().expect("a function type");
    params.into_iter().exactly_one().expect("one param")
}

/// The type of the type variables that are not bound to a type, which has no
/// values. It is not a unit type, so the representation of a type with such a
/// variable is the one of the types where it is bound (see
/// `UnionFieldLayout`): a value of `Result(a, Nil)`, which can only be an
/// `Error(Nil)`, can be used where `a` is bound. With a JavaScript host, its
/// values are the values of the host that a function of the host gives, like
/// `JSON.parse` with `fn(String) -> a`, as on JavaScript (see
/// `external_val_type`).
pub(super) fn never_type() -> Arc<Type> {
    type_::named("", NEVER_MODULE, NEVER_NAME, Publicity::Public, vec![])
}

pub(super) fn is_never_type(type_: &Type) -> bool {
    matches!(type_, Type::Named { module, name, .. } if module == NEVER_MODULE && name == NEVER_NAME)
}

/// The module and the name of `never_type`. No module of a program has this
/// name, as `@` is not valid in one.
const NEVER_MODULE: &str = "gleam@webassembly";
const NEVER_NAME: &str = "Never";

/// Whether `type_` is deeper than `depth` or has more than `size` types. It
/// stops at `size`: a type that grows without bound usually shares its
/// arguments, as `#(a, a)`, and its tree is exponentially large.
pub(super) fn is_type_too_large(type_: &Arc<Type>, depth: usize, size: &mut usize) -> bool {
    if let Type::Var { type_ } = type_.as_ref() {
        return match &*type_.borrow() {
            TypeVar::Link { type_ } => is_type_too_large(type_, depth, size),
            TypeVar::Unbound { .. } | TypeVar::Generic { .. } => false,
        };
    }
    if depth == 0 || *size == 0 {
        return true;
    }
    *size -= 1;
    // Not `type_arguments`, which allocates: this runs for each `val_type`.
    let too_large = |argument: &Arc<Type>| is_type_too_large(argument, depth - 1, size);
    match type_.as_ref() {
        Type::Named { arguments, .. }
        | Type::Tuple {
            elements: arguments,
        } => arguments.iter().any(too_large),
        Type::Fn { arguments, return_ } => {
            arguments.iter().chain(iter::once(return_)).any(too_large)
        }
        Type::Var { .. } => unreachable!("a type variable, handled above"),
    }
}

/// The types in `type_`: the arguments of a named type, the params and the
/// return of a function, and the elements of a tuple.
pub(super) fn type_arguments(type_: &Arc<Type>) -> Vec<Arc<Type>> {
    match type_.as_ref() {
        Type::Named { arguments, .. } => arguments.clone(),
        Type::Fn { arguments, return_ } => arguments
            .iter()
            .chain(iter::once(return_))
            .cloned()
            .collect(),
        Type::Tuple { elements } => elements.clone(),
        Type::Var { type_ } => match &*type_.borrow() {
            TypeVar::Link { type_ } => type_arguments(type_),
            TypeVar::Unbound { .. } | TypeVar::Generic { .. } => vec![],
        },
    }
}

/// The first `length` characters of `text`, followed by `…` if it is longer.
pub(super) fn truncate(text: &str, length: usize) -> EcoString {
    match text.char_indices().nth(length) {
        Some((index, _)) => format!("{}…", &text[..index]).into(),
        None => text.into(),
    }
}

pub(super) fn type_pretty_name(names: &Names, type_: &Arc<Type>) -> EcoString {
    Printer::new(names).print_type(type_)
}

/// Whether `specific` is `general` with its type variables replaced by some
/// types, given the replacements already made in `bound`. Each `never_type` of
/// `general` is a variable of its own.
pub(super) fn is_instance(
    general: &Arc<Type>,
    specific: &Arc<Type>,
    bound: &mut HashMap<u64, Arc<Type>>,
) -> bool {
    if let Type::Var { type_ } = specific.as_ref()
        && let TypeVar::Link { type_ } = &*type_.borrow()
    {
        return is_instance(general, type_, bound);
    }
    if is_never_type(general) {
        return true;
    }
    match general.as_ref() {
        Type::Var { type_ } => match &*type_.borrow() {
            TypeVar::Link { type_ } => is_instance(type_, specific, bound),
            TypeVar::Unbound { id } | TypeVar::Generic { id } => match bound.get(id) {
                Some(type_) => type_.same_as(specific),
                None => {
                    let _ = bound.insert(*id, specific.clone());
                    true
                }
            },
        },
        Type::Named {
            module,
            name,
            arguments,
            ..
        } => match specific.as_ref() {
            Type::Named {
                module: specific_module,
                name: specific_name,
                arguments: specific_arguments,
                ..
            } => {
                module == specific_module
                    && name == specific_name
                    && are_instances(arguments, specific_arguments, bound)
            }
            Type::Fn { .. } | Type::Tuple { .. } | Type::Var { .. } => false,
        },
        Type::Fn { arguments, return_ } => match specific.as_ref() {
            Type::Fn {
                arguments: specific_arguments,
                return_: specific_return,
            } => {
                are_instances(arguments, specific_arguments, bound)
                    && is_instance(return_, specific_return, bound)
            }
            Type::Named { .. } | Type::Tuple { .. } | Type::Var { .. } => false,
        },
        Type::Tuple { elements } => match specific.as_ref() {
            Type::Tuple {
                elements: specific_elements,
            } => are_instances(elements, specific_elements, bound),
            Type::Named { .. } | Type::Fn { .. } | Type::Var { .. } => false,
        },
    }
}

fn are_instances(
    general: &[Arc<Type>],
    specific: &[Arc<Type>],
    bound: &mut HashMap<u64, Arc<Type>>,
) -> bool {
    general.len() == specific.len()
        && general
            .iter()
            .zip(specific)
            .all(|(general, specific)| is_instance(general, specific, bound))
}

/// The name of `type_` with the types qualified by their module, except
/// the prelude ones, so different types have different names.
pub(super) fn qualified_type_name(type_: &Arc<Type>) -> EcoString {
    let mut name = EcoString::new();
    write_qualified_type_name(&mut name, &mut vec![], type_);
    name
}

/// The qualified name of the function type with `arguments` and `return_`,
/// without creating the type.
pub(super) fn qualified_function_type_name(
    arguments: &[Arc<Type>],
    return_: &Arc<Type>,
) -> EcoString {
    let mut name = EcoString::new();
    let mut type_vars = vec![];
    write_qualified_function_type_name(&mut name, &mut type_vars, arguments, return_);
    name
}

fn write_qualified_type_name(name: &mut EcoString, type_vars: &mut Vec<u64>, type_: &Arc<Type>) {
    match &**type_ {
        Type::Named {
            module,
            name: type_name,
            arguments,
            ..
        } => {
            if module != PRELUDE_MODULE_NAME {
                name.push_str(module);
                name.push('.');
            }
            name.push_str(type_name);
            if !arguments.is_empty() {
                write_qualified_type_names(name, type_vars, arguments);
            }
        }
        Type::Fn { arguments, return_ } => {
            write_qualified_function_type_name(name, type_vars, arguments, return_);
        }
        Type::Tuple { elements } => {
            name.push('#');
            write_qualified_type_names(name, type_vars, elements);
        }
        Type::Var { type_ } => match type_.borrow().deref() {
            TypeVar::Link { type_ } => write_qualified_type_name(name, type_vars, type_),
            TypeVar::Unbound { id } | TypeVar::Generic { id } => {
                let index = type_vars
                    .iter()
                    .position(|var| var == id)
                    .unwrap_or_else(|| {
                        type_vars.push(*id);
                        type_vars.len() - 1
                    });
                name.push_str(&format!("t{index}"));
            }
        },
    }
}

fn write_qualified_function_type_name(
    name: &mut EcoString,
    type_vars: &mut Vec<u64>,
    arguments: &[Arc<Type>],
    return_: &Arc<Type>,
) {
    name.push_str("fn");
    write_qualified_type_names(name, type_vars, arguments);
    name.push_str(" -> ");
    write_qualified_type_name(name, type_vars, return_);
}

fn write_qualified_type_names(name: &mut EcoString, type_vars: &mut Vec<u64>, types: &[Arc<Type>]) {
    name.push('(');
    for (index, type_) in types.iter().enumerate() {
        if index > 0 {
            name.push_str(", ");
        }
        write_qualified_type_name(name, type_vars, type_);
    }
    name.push(')');
}

pub(super) fn is_generic_type(type_: &Arc<Type>) -> bool {
    any_variable(type_, &mut |_| true)
}

/// Whether `predicate` is true for the id of a type variable of `type_`. The
/// walk stops at the first one.
pub(super) fn any_variable(type_: &Arc<Type>, predicate: &mut dyn FnMut(u64) -> bool) -> bool {
    match &**type_ {
        Type::Named { arguments, .. } => arguments
            .iter()
            .any(|argument| any_variable(argument, predicate)),
        Type::Fn { arguments, return_ } => {
            arguments
                .iter()
                .any(|argument| any_variable(argument, predicate))
                || any_variable(return_, predicate)
        }
        Type::Var { type_ } => match type_.borrow().deref() {
            TypeVar::Unbound { id } | TypeVar::Generic { id } => predicate(*id),
            TypeVar::Link { type_ } => any_variable(type_, predicate),
        },
        Type::Tuple { elements } => elements
            .iter()
            .any(|element| any_variable(element, predicate)),
    }
}
