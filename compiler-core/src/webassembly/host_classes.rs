// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The conversion between the values of the custom types and the instances of
//! the classes of their variants on JavaScript, with the functions of the
//! module of the custom types, see `host`.

use super::*;
use host::Direction;

/// A variant of a custom type, whose class the host has.
struct HostVariant {
    /// The name of its constructor.
    constructor: EcoString,
    value: HostValue,
}

/// What a value of a variant is.
enum HostValue {
    /// A value of an enum, which has no fields.
    Enum,
    /// The only variant of a type.
    Struct(Record),
    /// The variant of a union that is null, whose fields are not stored.
    Null(Record),
    /// A variant of a union with a struct, to which the value is cast.
    Variant(Record),
}

impl HostValue {
    fn record(&self) -> Option<&Record> {
        match self {
            HostValue::Enum => None,
            HostValue::Struct(record) | HostValue::Null(record) | HostValue::Variant(record) => {
                Some(record)
            }
        }
    }
}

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
    /// variant with the function `Type$Variant` of the JavaScript target.
    pub(super) fn code_class_to_js(&mut self, type_: &Arc<Type>) -> FunctionId {
        let value_vt = self.val_type(type_);
        // params
        let value = self.wasm_local(value_vt);
        let (custom_type, args) = self.custom_type_expect(type_);
        let mut function = Function::new(self, "_to_js", &[value], &[EXTERNREF]);
        let mut instructions = function.extend_instructions(self);
        match custom_type {
            CustomType::Enum { .. } => {
                for (index, variant) in self.host_variants(type_).into_iter().enumerate() {
                    let conversion = self.function_variant_to_js(type_, index, variant);
                    let _ = instructions
                        .local_get(value)
                        .i32_const(index as i32)
                        .i32_eq()
                        .if_(|then| {
                            let _ = then.local_get(value).return_call(conversion);
                        });
                }
                let _ = instructions.unreachable();
            }
            CustomType::Struct { .. } => {
                let [variant] = self
                    .host_variants(type_)
                    .try_into()
                    .ok()
                    .expect("one variant");
                let conversion = self.function_variant_to_js(type_, 0, variant);
                let _ = instructions.local_get(value).return_call(conversion);
            }
            CustomType::Union { custom_type } => {
                if let Some(null) = self.union_layout(type_).null() {
                    let variant = HostVariant {
                        constructor: constructor_at(&custom_type, null).name.clone(),
                        value: HostValue::Null(self.variant_record(
                            type_,
                            &custom_type,
                            null,
                            &args,
                        )),
                    };
                    let conversion = self.function_variant_to_js(type_, null, variant);
                    let _ = instructions.local_get(value).ref_is_null().if_(|then| {
                        let _ = then.local_get(value).return_call(conversion);
                    });
                }
                let functions = self.union_functions(
                    type_,
                    &custom_type,
                    &args,
                    |s, index, constructor, record| {
                        let variant = HostVariant {
                            constructor: constructor.name.clone(),
                            value: HostValue::Variant(record),
                        };
                        s.function_variant_to_js(type_, index, variant)
                    },
                );
                let _ = instructions.union_tag(&functions, value).union_tail_call(
                    functions,
                    &[value],
                    &[],
                );
            }
            CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("a custom type with variants")
            }
        }
        function.finish(self)
    }

    /// Converts an instance of the class of a variant of a custom type with the
    /// functions `Type$isVariant` of the JavaScript target, which tell its
    /// variant. The one of a type with a single variant is not checked.
    pub(super) fn code_class_from_js(&mut self, type_: &Arc<Type>) -> FunctionId {
        let (module, name, _) = type_.named_type_information().expect("a named type");
        let result_vt = self.val_type(type_);
        // params
        let value = self.wasm_local(EXTERNREF);
        let variants: Vec<_> = self
            .host_variants(type_)
            .into_iter()
            .enumerate()
            .map(|(index, variant)| {
                let constructor = variant.constructor.clone();
                (
                    constructor,
                    self.code_variant_from_js(type_, index, &variant),
                )
            })
            .collect();
        let mut function = Function::new(self, "_from_js", &[value], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        self.return_wasm_value(&mut instructions, value, type_);
        if let [(_, conversion)] = variants.as_slice() {
            let _ = instructions.local_get(value).return_call(*conversion);
            return function.finish(self);
        }
        for (constructor, conversion) in variants {
            let is_variant = self.function_class(
                &module,
                &format!("{name}$is{constructor}"),
                &[EXTERNREF],
                ValType::I32,
            );
            let _ = instructions.local_get(value).call(is_variant).if_(|then| {
                let _ = then.local_get(value).return_call(conversion);
            });
        }
        let fail = self.function_runtime(
            JS_MODULE,
            "js_unknown_variant",
            vec![js_value_type()],
            type_::nil(),
        );
        let _ = instructions
            .local_get(value)
            .call(fail)
            .drop()
            .unreachable();
        function.finish(self)
    }

    fn host_variants(&mut self, type_: &Arc<Type>) -> Vec<HostVariant> {
        let (custom_type, args) = self.custom_type_expect(type_);
        match custom_type {
            CustomType::Enum { values } => values
                .into_iter()
                .map(|constructor| HostVariant {
                    constructor,
                    value: HostValue::Enum,
                })
                .collect(),
            CustomType::Struct { custom_type } => {
                let record = self.struct_record(type_, &custom_type, &args);
                vec![HostVariant {
                    constructor: constructor_at(&custom_type, 0).name.clone(),
                    value: HostValue::Struct(record),
                }]
            }
            CustomType::Union { custom_type } => {
                let null = self.union_layout(type_).null();
                (0..custom_type.constructors.len())
                    .map(|index| {
                        let record = self.variant_record(type_, &custom_type, index, &args);
                        HostVariant {
                            constructor: constructor_at(&custom_type, index).name.clone(),
                            value: if null == Some(index) {
                                HostValue::Null(record)
                            } else {
                                HostValue::Variant(record)
                            },
                        }
                    })
                    .collect()
            }
            CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("a custom type with variants")
            }
        }
    }

    /// The types of the fields of `variant`. The ones of external types
    /// represented by the runtime are converted as their representation, like
    /// the params of a function of the host.
    fn host_field_types(&self, variant: &HostVariant) -> Vec<Arc<Type>> {
        variant
            .value
            .record()
            .into_iter()
            .flat_map(Record::types)
            .map(|type_| self.represent(type_))
            .collect()
    }

    /// The function that converts a value of `variant`, the one at `index` of the
    /// custom type `type_`, to JavaScript: calls `Type$Variant` with its fields
    /// converted.
    fn function_variant_to_js(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
        variant: HostVariant,
    ) -> FunctionId {
        let (module, name, _) = type_.named_type_information().expect("a named type");
        let types = self.host_field_types(&variant);
        let HostVariant { constructor, value } = variant;
        let val_type = match &value {
            HostValue::Enum => ValType::I32,
            HostValue::Null(_) => self.val_type(type_),
            HostValue::Struct(record) | HostValue::Variant(record) => val_type_ref(record.type_id),
        };
        let js_vts = self.js_val_types(&types, Direction::ToJs);
        let new = self.function_class(
            &module,
            &format!("{name}${constructor}"),
            &js_vts,
            EXTERNREF,
        );
        let generated = GeneratedFunction::ToJs(val_type, TypeKey::variant(type_, &constructor));
        let has_fields = !types.is_empty();
        let code = move |s: &mut Self| {
            let conversions = s.conversion_calls(&types, Direction::ToJs);
            let record = value.record();
            // params
            let value = s.wasm_local(val_type);
            let mut function = Function::new(s, "_to_js", &[value], &[EXTERNREF]);
            let mut instructions = function.extend_instructions(s);
            if let Some(Record { type_id, fields }) = record {
                for (field, conversion) in fields.iter().zip_eq(conversions) {
                    let _ = instructions
                        .local_get(value)
                        .field_get(*type_id, field.index)
                        .call_optional(conversion);
                }
            }
            let _ = instructions.call(new);
            function.finish(s)
        };
        // The fields are read only from the values that the program
        // constructs, see `function_generated_when_constructed`.
        if has_fields {
            self.function_generated_when_constructed(generated, type_, index, code)
        } else {
            self.function_generated(generated, code)
        }
    }

    /// The function that converts an instance of the class of `variant`, the one
    /// at `index` of the custom type `type_`, back: reads its fields with
    /// `Type$Variant$i` and creates the value with them converted.
    fn code_variant_from_js(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
        variant: &HostVariant,
    ) -> FunctionId {
        let (module, name, _) = type_.named_type_information().expect("a named type");
        let types = self.host_field_types(variant);
        let constructor = &variant.constructor;
        let getters: Vec<_> = types
            .iter()
            .enumerate()
            .map(|(i, type_)| {
                let js_vt = self.js_val_type(type_, Direction::FromJs);
                self.function_class(
                    &module,
                    &format!("{name}${constructor}${i}"),
                    &[EXTERNREF],
                    js_vt,
                )
            })
            .collect();
        let conversions = self.conversion_calls(&types, Direction::FromJs);
        let new = variant
            .value
            .record()
            .map(|_| self.function_variant_constructor(type_, index));
        // params
        let value = self.wasm_local(EXTERNREF);
        let result_vt = self.val_type(type_);
        let mut function = Function::new(self, "_from_js", &[value], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        for (getter, conversion) in getters.into_iter().zip_eq(conversions) {
            let _ = instructions
                .local_get(value)
                .call(getter)
                .call_optional(conversion);
        }
        let _ = match new {
            Some(new) => instructions.call(new),
            None => instructions.i32_const(index as i32),
        };
        function.finish(self)
    }

    /// The function `name` of the `.mjs` module of the custom types of the
    /// module `module`, with params `params` and result `result`.
    fn function_class(
        &mut self,
        module: &EcoString,
        name: &str,
        params: &[ValType],
        result: ValType,
    ) -> FunctionId {
        let file = module.rsplit('/').next().expect("a module name");
        let path = self.host_module_path(&ecow::eco_format!("./{file}.mjs"), module);
        self.function_import(&path, name, params, &[result])
    }
}
