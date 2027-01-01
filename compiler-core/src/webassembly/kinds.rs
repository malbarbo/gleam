// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The kind of the values of a type, which the equality, the hash and the repr
//! choose their code from. As the three use the same one, values that are equal
//! have the same hash and the same text.

use super::*;

#[derive(Debug)]
pub(super) enum ValueKind {
    Int,
    Float,
    String,
    UtfCodepoint,
    Function {
        params: usize,
    },
    Tuple(Vec<Arc<Type>>),
    /// An `Array`, with the type of its elements.
    Array(Arc<Type>),
    /// An external type of the numbers of wasm.
    Number(WasmNumber),
    /// The names of the values.
    Enum(Vec<EcoString>),
    Struct {
        custom_type: Rc<TypedCustomType>,
        args: Vec<Arc<Type>>,
    },
    Union {
        custom_type: Rc<TypedCustomType>,
        args: Vec<Arc<Type>>,
    },
    /// A type with functions of the runtime for the three, see `RuntimeType`.
    Runtime(RuntimeType),
    /// The type has no values, see `never_type`, or it has no representation
    /// and `val_type` records the error.
    Never,
}

impl Generator<'_> {
    /// The type that represents `type_`, which names its functions, and its
    /// kind.
    pub(super) fn value_kind(&self, type_: &Arc<Type>) -> (Arc<Type>, ValueKind) {
        let type_ = self.representation(type_).unwrap_or_else(|| type_.clone());
        // The types of the runtime come before the custom types, as `Dynamic`
        // is one, and before `Never`, whose values are the ones of `JsValue`
        // with a JavaScript host.
        let kind = if let Some(runtime_type) = self.hooked_type(&type_) {
            ValueKind::Runtime(runtime_type)
        } else if let Some((params, _)) = type_.fn_types() {
            ValueKind::Function {
                params: params.len(),
            }
        } else if let Some(types) = type_.tuple_types() {
            ValueKind::Tuple(types)
        } else if type_.is_int() {
            ValueKind::Int
        } else if type_.is_float() {
            ValueKind::Float
        } else if type_.is_string() {
            ValueKind::String
        } else if type_.is_utf_codepoint() {
            ValueKind::UtfCodepoint
        } else {
            match self.custom_type(&type_) {
                // A type of values of the host is here only without one.
                None | Some((CustomType::External(WasmExternal::JsValue), _)) => ValueKind::Never,
                Some((CustomType::External(WasmExternal::Number(number)), _)) => {
                    ValueKind::Number(number)
                }
                Some((CustomType::Enum { values }, _)) => ValueKind::Enum(values),
                Some((CustomType::Array, args)) => {
                    ValueKind::Array(args.into_iter().next().expect("array element type"))
                }
                Some((CustomType::Struct { custom_type }, args)) => {
                    ValueKind::Struct { custom_type, args }
                }
                Some((CustomType::Union { custom_type }, args)) => {
                    ValueKind::Union { custom_type, args }
                }
                // Only the runtime has values of these types, and it does not
                // compare, hash or show them.
                Some((
                    CustomType::External(
                        WasmExternal::AnyRef
                        | WasmExternal::Words
                        | WasmExternal::Cell
                        | WasmExternal::Digits
                        | WasmExternal::CheckedInteger,
                    )
                    | CustomType::Runtime { .. },
                    _,
                )) => panic!("a type of values that Gleam code can compare: {type_:?}"),
            }
        };
        (type_, kind)
    }
}
