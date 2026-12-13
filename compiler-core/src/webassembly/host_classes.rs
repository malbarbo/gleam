// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The conversion between the values of the custom types and the instances of
//! the classes of their variants on JavaScript, with the functions of the
//! module of the custom types, see `host`.

use super::*;
use host::{Direction, JS_MODULE};

impl<'a> Generator<'a> {
    /// Whether a value of the host type `type_` is an instance of the classes
    /// of the variants of its custom type, as on JavaScript: the ones of the
    /// `.mjs` module of the custom types of its module, see
    /// `javascript::types_module`. The types of the runtime are opaque.
    pub(super) fn is_class_type(&self, type_: &Arc<Type>) -> bool {
        let Some((module, _, _)) = type_.named_type_information() else {
            return false;
        };
        module != PRELUDE_MODULE_NAME
            && matches!(
                self.custom_type(type_),
                Some((
                    CustomType::Enum { .. } | CustomType::Struct { .. } | CustomType::Union { .. },
                    _
                ))
            )
            && !matches!(type_.as_ref(), Type::Named { package, .. } if package == RUNTIME_PACKAGE)
    }

    /// Converts a value of a custom type to an instance of the class of its
    /// variant with the function `Type$Variant` of the JavaScript target, and
    /// back with the functions `Type$isVariant`, which tells its variant, and
    /// `Type$Variant$i`, which reads its fields. A record of a type with a
    /// single variant is read without checking its class.
    pub(super) fn code_class_conversion(
        &mut self,
        type_: &Arc<Type>,
        direction: Direction,
    ) -> FunctionId {
        let (custom_type, _) = self.custom_type(type_).expect("a custom type");
        let (module, name, _) = type_.named_type_information().expect("a named type");
        let value_vt = self.val_type(type_);
        let (param_vt, result_vt, function_name) = match direction {
            Direction::ToJs => (value_vt, EXTERNREF, "_to_js"),
            Direction::FromJs => (EXTERNREF, value_vt, "_from_js"),
        };
        let constructors = match &custom_type {
            CustomType::Enum { values } => values.clone(),
            CustomType::Struct { constructor, .. } => vec![constructor.name.clone()],
            CustomType::Union { custom_type } => custom_type
                .constructors
                .iter()
                .map(|constructor| constructor.name.clone())
                .collect(),
            CustomType::External { .. } | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("a custom type with variants")
            }
        };
        // params
        let value = self.wasm_local(param_vt);
        // locals
        let tag = self.wasm_local(ValType::I32);
        let variants: Vec<_> = (0..constructors.len())
            .map(|index| self.function_variant_conversion(type_, index, direction))
            .collect();
        let fail = self.runtime_function_id(
            JS_MODULE,
            "js_unknown_variant",
            vec![self.runtime_named_type(JS_MODULE, "JsValue", vec![])],
            type_::nil(),
        );
        let checks: Vec<_> = constructors
            .iter()
            .map(|constructor| {
                self.class_function(
                    &module,
                    &format!("{name}$is{constructor}"),
                    &[EXTERNREF],
                    ValType::I32,
                )
            })
            .collect();
        let union = match &custom_type {
            CustomType::Union { custom_type } => Some((
                self.union_layout(type_),
                self.mono_union_supertype_index(type_, custom_type),
            )),
            CustomType::Enum { .. }
            | CustomType::Struct { .. }
            | CustomType::External { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array => None,
        };
        let mut function = Function::new(self, function_name, &[value], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        match direction {
            Direction::ToJs => {
                // The index of the variant of the value.
                let _ = match (&custom_type, union) {
                    (CustomType::Enum { .. }, _) => instructions.local_get(value),
                    (_, Some((layout, supertype))) => {
                        let other = (0..constructors.len())
                            .find(|index| layout.null_tag != Some(*index))
                            .expect("a variant that is not null");
                        let read_tag = |instructions: &mut Instructions<'_, '_>| {
                            let _ = if layout.tagged {
                                instructions
                                    .local_get(value)
                                    .ref_as_non_null()
                                    .struct_get(supertype, 0)
                            } else {
                                // Only one variant is not null.
                                instructions.i32_const(other as i32)
                            };
                        };
                        match layout.null_tag {
                            Some(null_tag) => instructions.local_get(value).ref_is_null().if_else(
                                ValType::I32,
                                |then| {
                                    let _ = then.i32_const(null_tag as i32);
                                },
                                read_tag,
                            ),
                            None => {
                                read_tag(&mut instructions);
                                &mut instructions
                            }
                        }
                    }
                    _ => instructions.i32_const(0),
                }
                .local_set(tag);
                for (index, (variant_type, conversion)) in variants.into_iter().enumerate() {
                    let _ = instructions
                        .local_get(tag)
                        .i32_const(index as i32)
                        .i32_eq()
                        .if_(InstrSeqType::Simple(None), |then| {
                            let _ = then.local_get(value);
                            if let Some(type_index) = variant_type {
                                let _ = then.ref_cast_non_null(HeapType::Concrete(type_index));
                            }
                            let _ = then.return_call(conversion);
                        });
                }
                let _ = instructions.unreachable();
            }
            Direction::FromJs if variants.len() == 1 => {
                self.return_wasm_value(&mut instructions, value, type_);
                let (_, conversion) = variants.into_iter().next().expect("a variant");
                let _ = instructions.local_get(value).return_call(conversion);
            }
            Direction::FromJs => {
                self.return_wasm_value(&mut instructions, value, type_);
                for ((_, conversion), check) in variants.into_iter().zip(checks) {
                    let _ = instructions.local_get(value).call(check).if_(
                        InstrSeqType::Simple(None),
                        |then| {
                            let _ = then.local_get(value).return_call(conversion);
                        },
                    );
                }
                let _ = instructions
                    .local_get(value)
                    .call(fail)
                    .drop()
                    .unreachable();
            }
        }
        let _ = instructions.end();
        function.finish(self)
    }

    /// The function that converts a value of the variant at `index` of the
    /// custom type `type_` in `direction`, and the struct type of the
    /// variant to which a value of the custom type is cast before, when it
    /// is cast. Its fields are converted to call `Type$Variant`, or read with
    /// `Type$Variant$i` and converted back to create the value.
    fn function_variant_conversion(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
        direction: Direction,
    ) -> (Option<TypeId>, FunctionId) {
        let (custom_type, args) = self.custom_type(type_).expect("a custom type");
        let (module, name, _) = type_.named_type_information().expect("a named type");
        // The struct of the variant, the fields of its values and their
        // types.
        let (variant_type, value_vt, fields, types, constructor) = match &custom_type {
            CustomType::Enum { values } => {
                let constructor = values.get(index).expect("an enum value").clone();
                (None, ValType::I32, vec![], vec![], constructor)
            }
            CustomType::Struct {
                custom_type,
                constructor,
            } => {
                let (type_index, types) =
                    self.mono_struct_type_index(type_, custom_type, constructor, &args);
                let fields = self.field_indices(&types);
                let types = Monomorphizer::variant_constructor(custom_type, constructor, &args);
                (
                    None,
                    self.val_type_ref(type_index),
                    fields
                        .into_iter()
                        .map(|field| (type_index, field))
                        .collect(),
                    types,
                    constructor.name.clone(),
                )
            }
            CustomType::Union { custom_type } => {
                let constructor = custom_type.constructors.get(index).expect("a variant");
                let layout = self.union_layout(type_);
                let types = Monomorphizer::variant_constructor(custom_type, constructor, &args);
                if layout.null_tag == Some(index) {
                    // Its fields are of unit types.
                    let supertype = self.mono_union_supertype_index(type_, custom_type);
                    let fields = types.iter().map(|_| (supertype, None)).collect();
                    (
                        None,
                        self.val_type(type_),
                        fields,
                        types,
                        constructor.name.clone(),
                    )
                } else {
                    let (_, type_index, _) =
                        self.union_subtype_index(type_, custom_type, constructor, &args);
                    let fields = layout
                        .fields(index)
                        .iter()
                        .map(|field| (type_index, *field))
                        .collect();
                    (
                        Some(type_index),
                        self.val_type_ref(type_index),
                        fields,
                        types,
                        constructor.name.clone(),
                    )
                }
            }
            CustomType::External { .. } | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("a custom type with variants")
            }
        };
        // The fields of external types represented by the runtime are converted
        // as their representation, like the params of the function.
        let types: Vec<_> = types.iter().map(|type_| self.represent(type_)).collect();
        let js_vts: Vec<_> = types
            .iter()
            .map(|type_| self.js_val_type(type_, direction))
            .collect();
        match direction {
            Direction::ToJs => {
                let new = self.class_function(
                    &module,
                    &format!("{name}${constructor}"),
                    &js_vts,
                    EXTERNREF,
                );
                let builtin =
                    BuiltinFunction::ToJs(value_vt, TypeKey::variant(type_, &constructor));
                let has_fields = !types.is_empty();
                let code = move |s: &mut Self| {
                    let conversions: Vec<_> = types
                        .iter()
                        .map(|type_| s.conversion_call(type_, direction))
                        .collect();
                    // params
                    let value = s.wasm_local(value_vt);
                    let mut function = Function::new(s, "_to_js", &[value], &[EXTERNREF]);
                    let mut instructions = function.extend_instructions(s);
                    for ((type_index, field), conversion) in fields.into_iter().zip(conversions) {
                        let _ = instructions.local_get(value).field_get(type_index, field);
                        if let Some(conversion) = conversion {
                            let _ = instructions.call(conversion);
                        }
                    }
                    let _ = instructions.call(new).end();
                    function.finish(s)
                };
                // The fields are read only from the values that the program
                // constructs, see `get_function_constructor`.
                let function = if has_fields {
                    self.get_function_constructor(builtin, type_, index, code)
                } else {
                    self.get_function_builtin(builtin, code)
                };
                (variant_type, function)
            }
            Direction::FromJs => {
                let getters: Vec<_> = js_vts
                    .iter()
                    .enumerate()
                    .map(|(i, js_vt)| {
                        self.class_function(
                            &module,
                            &format!("{name}${constructor}${i}"),
                            &[EXTERNREF],
                            *js_vt,
                        )
                    })
                    .collect();
                let conversions: Vec<_> = types
                    .iter()
                    .map(|type_| self.conversion_call(type_, direction))
                    .collect();
                let new = match custom_type {
                    CustomType::Enum { .. } => None,
                    CustomType::Struct { .. }
                    | CustomType::Union { .. }
                    | CustomType::External { .. }
                    | CustomType::Runtime { .. }
                    | CustomType::Array => Some(self.variant_constructor(
                        types.clone(),
                        type_.clone(),
                        self.variant_expect(module.clone(), constructor),
                    )),
                };
                // params
                let value = self.wasm_local(EXTERNREF);
                let result_vt = self.val_type(type_);
                let mut function = Function::new(self, "_from_js", &[value], &[result_vt]);
                let mut instructions = function.extend_instructions(self);
                for (getter, conversion) in getters.into_iter().zip(conversions) {
                    let _ = instructions.local_get(value).call(getter);
                    if let Some(conversion) = conversion {
                        let _ = instructions.call(conversion);
                    }
                }
                let _ = match new {
                    Some(new) => instructions.call(new),
                    None => instructions.i32_const(index as i32),
                };
                let _ = instructions.end();
                (variant_type, function.finish(self))
            }
        }
    }

    /// The function `name` of the `.mjs` module of the custom types of the
    /// module `module`, with params `params` and result `result`.
    fn class_function(
        &mut self,
        module: &EcoString,
        name: &str,
        params: &[ValType],
        result: ValType,
    ) -> FunctionId {
        let file = module.rsplit('/').next().expect("a module name");
        let path = self.host_module_path(&ecow::eco_format!("./{file}.mjs"), module);
        self.host_import(&path, name, params, &[result])
    }
}
