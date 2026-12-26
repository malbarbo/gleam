// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions of the host, declared as
//! `@external(webassembly, "./file.mjs", "name")`, and the values they
//! receive and return, which are the values of the JavaScript target.
//!
//! The function is imported with `externref` params and result, and called
//! through a function that converts each argument to JavaScript and the
//! result back, with functions generated for each type, like
//! `dynamic_cast`, that call the functions of `runtime/js.gleam`. A value of
//! a custom type is an instance of the class of its variant, created and
//! read with the functions of the JavaScript target for its type, from the
//! module of the custom types of its module (see `host_classes` and
//! `javascript::types_module`).
//! A function is a JavaScript function that calls it with its arguments
//! converted back, and converts its result. A value whose type is a type
//! variable of the declaration is converted by the type it is used with, as
//! the external is imported for each one. A dict is a `Dict` of the module
//! `dict.mjs` of the stdlib, as on JavaScript. A `Dynamic` is the value it
//! holds, read back as on JavaScript. A value of another type, like a type of
//! the runtime, is kept as it is: the host only keeps it.
//!
//! The values of the external types cross as they are, like a JavaScript
//! string when `string = "js_string"`.

use super::*;

/// The module of the functions of the host that create and call JavaScript
/// values, see `runtime/js.gleam`.
pub(super) const GLEAM_JS: &str = "gleam:js";

/// The module of the stdlib whose `dict.mjs`, next to its directory, has the
/// `Dict` of the JavaScript target.
const STDLIB_DICT: &str = "gleam/dict";

/// The direction in which a value crosses.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(super) enum Direction {
    ToJs,
    FromJs,
}

/// A hook of the table of a boxed value of the host type, which the function
/// `js_<name>_with` of `runtime/js.gleam` does (see `code_js_hook`).
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(super) enum JsHook {
    /// `fields`, the properties of a plain object (see `js_fields_with`).
    Fields,
    /// `index`, one property of a plain object (see `js_index_with`).
    Index,
}

impl JsHook {
    pub(super) fn name(self) -> &'static str {
        match self {
            JsHook::Fields => "fields",
            JsHook::Index => "index",
        }
    }

    /// The params of the hook after the value, and its result.
    fn signature(self) -> (Vec<Arc<Type>>, Arc<Type>) {
        match self {
            JsHook::Fields => (vec![], dynamic_fields_type()),
            JsHook::Index => (vec![dynamic_type()], dynamic_index_type()),
        }
    }
}

/// How a value is converted.
enum Conversion {
    /// It crosses as it is.
    Same,
    /// Calls this function with the value.
    Call(FunctionId),
    /// Calls `function` with the value and the globals `closures`: values of
    /// the host and the closures that convert its items.
    With {
        function: FunctionId,
        closures: Vec<GlobalId>,
    },
    /// A tuple to a JavaScript array, made by `js_array_new` and
    /// `js_array_push`.
    TupleToJs {
        type_id: TypeId,
        elements: Vec<ConvertedElement>,
        new: FunctionId,
        push: FunctionId,
    },
    /// A JavaScript array to a tuple, read by `js_array_get`.
    TupleFromJs {
        type_id: TypeId,
        elements: Vec<ConvertedElement>,
        get: FunctionId,
    },
    /// A JavaScript string, with the function that converts a value to one.
    JsString(FunctionId),
    /// A value of this type that the host only keeps, as an `externref`.
    OpaqueToJs(Arc<Type>),
    OpaqueFromJs(Arc<Type>),
    /// A `Dynamic` to JavaScript: the value of the host that it holds, which
    /// is the field `field` of the struct `other` of the variant `DOther`,
    /// boxed in `box_`, or the value that `function` makes, with the
    /// closures that convert a string, an item, and another value, which
    /// crosses in a box (see `dynamic_self_box`).
    DynamicToJs {
        other: TypeId,
        field: u32,
        box_: TypeId,
        function: FunctionId,
        closures: Vec<GlobalId>,
    },
    /// A value of the host to `Dynamic`: the `Dynamic` in a `dynamic_box`,
    /// or the `Dynamic` that `function` reads from the value of the host, with
    /// the closures that convert a string and box another value.
    DynamicFromJs {
        dynamic_box: TypeId,
        function: FunctionId,
        closures: Vec<GlobalId>,
    },
}

/// An element of a tuple that crosses.
struct ConvertedElement {
    /// Its field in the struct, `None` when it is not stored.
    field: Option<u32>,
    /// The function that converts it, unless it crosses as it is.
    conversion: Option<FunctionId>,
}

impl Instructions<'_, '_> {
    /// Pushes `values`, each one converted by the function at its position of
    /// `conversions`.
    fn converted(&mut self, values: &[LocalId], conversions: Vec<Option<FunctionId>>) -> &mut Self {
        for (value, conversion) in values.iter().zip_eq(conversions) {
            let _ = self.local_get(*value).call_optional(conversion);
        }
        self
    }

    /// Calls `function`, whose last arguments are the globals `closures`.
    pub(super) fn call_with_closures(
        &mut self,
        function: FunctionId,
        closures: Vec<GlobalId>,
    ) -> &mut Self {
        for closure in closures {
            let _ = self.global_get(closure);
        }
        self.call(function)
    }

    /// `[value] -> []`: when the `anyref` `value` is a struct of type `struct_`,
    /// runs `body` with its field `field` on the stack. The local `scratch` is
    /// for the value.
    fn if_struct_field(
        &mut self,
        struct_: TypeId,
        field: u32,
        scratch: LocalId,
        body: impl FnOnce(&mut Instructions<'_, '_>),
    ) -> &mut Self {
        self.local_tee(scratch)
            .ref_test(false, HeapType::Concrete(struct_))
            .if_(|then| {
                body(
                    then.local_get(scratch)
                        .variant_field_get(struct_, Some(field)),
                );
            })
    }
}

impl<'a> Generator<'a> {
    /// The function of the host `name` of the module `host_module`, used with
    /// type `type_`: its import, called with the arguments converted to
    /// JavaScript and whose result is converted back.
    pub(super) fn code_host_call(
        &mut self,
        host_module: &EcoString,
        name: &EcoString,
        type_: &Arc<Type>,
    ) -> FunctionId {
        let (params, return_) = type_.fn_types().expect("a function");
        let params: Vec<_> = params.iter().map(|param| self.represent(param)).collect();
        let return_ = self.represent(&return_);
        let to_js = self.conversion_calls(&params, Direction::ToJs);
        let from_js = self.conversion_call(&return_, Direction::FromJs);
        let param_types = self.val_types(params.iter().cloned());
        let return_type = self.val_type(&return_);
        let import_params = self.js_val_types(&params, Direction::ToJs);
        let import_return = self.js_val_type(&return_, Direction::FromJs);
        let import_type = self.wasm_module.types.add(&import_params, &[import_return]);
        let (import, _) = self
            .wasm_module
            .add_import_func(host_module, name, import_type);
        let params = self.wasm_locals(&param_types);
        let mut function = Function::new(
            self,
            &format!("{host_module}.{name}"),
            &params,
            &[return_type],
        );
        let _ = function
            .extend_instructions(self)
            .converted(&params, to_js)
            .call(import)
            .call_optional(from_js);
        function.finish(self)
    }

    /// The function that converts a value of type `type_` in `direction`,
    /// unless it crosses as it is.
    pub(super) fn conversion_call(
        &mut self,
        type_: &Arc<Type>,
        direction: Direction,
    ) -> Option<FunctionId> {
        if self.crosses_as_is(type_, direction) {
            None
        } else {
            Some(self.function_conversion(type_, direction))
        }
    }

    /// The `conversion_call` of each one of `types`.
    pub(super) fn conversion_calls(
        &mut self,
        types: &[Arc<Type>],
        direction: Direction,
    ) -> Vec<Option<FunctionId>> {
        types
            .iter()
            .map(|type_| self.conversion_call(type_, direction))
            .collect()
    }

    /// Whether a value of the host type `type_` crosses as it is.
    fn crosses_as_is(&self, type_: &Arc<Type>, direction: Direction) -> bool {
        matches!(self.custom_type(type_), Some((CustomType::External(_), _)))
            || (self.external_val_type(type_) == Some(EXTERNREF))
            || (type_.is_string()
                && matches!(self.base.string, StringType::Js(_))
                && direction == Direction::ToJs)
    }

    /// `fn(T) -> JsValue` to JavaScript, `fn(JsValue) -> T` back.
    fn function_conversion(&mut self, type_: &Arc<Type>, direction: Direction) -> FunctionId {
        let val_type = self.val_type(type_);
        let key = TypeKey::new(type_);
        let generated = match direction {
            Direction::ToJs => GeneratedFunction::ToJs(val_type, key),
            Direction::FromJs => GeneratedFunction::FromJs(val_type, key),
        };
        let type_ = type_.clone();
        self.function_generated(generated, |s| {
            if s.is_class_type(&type_) {
                match direction {
                    Direction::ToJs => s.code_class_to_js(&type_),
                    Direction::FromJs => s.code_class_from_js(&type_),
                }
            } else if type_.fn_types().is_some() {
                s.code_function_conversion(&type_, direction)
            } else {
                s.code_conversion(&type_, direction)
            }
        })
    }

    fn code_conversion(&mut self, type_: &Arc<Type>, direction: Direction) -> FunctionId {
        let conversion = self.conversion(type_, direction);
        let value_vt = self.val_type(type_);
        let (param_vt, result_vt, name) = match direction {
            Direction::ToJs => (value_vt, EXTERNREF, "_to_js"),
            Direction::FromJs => (EXTERNREF, value_vt, "_from_js"),
        };
        // params
        let value = self.wasm_local(param_vt);
        let mut function = Function::new(self, name, &[value], &[result_vt]);
        let mut instructions = function.extend_instructions(self);
        if direction == Direction::FromJs
            && self.casts_to_other(type_)
            && !matches!(conversion, Conversion::Same)
        {
            self.return_wasm_value(&mut instructions, value, type_);
        }
        let _ = match conversion {
            Conversion::Same => instructions.local_get(value),
            Conversion::Call(call) => instructions.local_get(value).call(call),
            Conversion::With { function, closures } => instructions
                .local_get(value)
                .call_with_closures(function, closures),
            Conversion::TupleToJs {
                type_id,
                elements,
                new,
                push,
            } => {
                let array = self.wasm_local(EXTERNREF);
                let _ = instructions.call(new).local_set(array);
                for ConvertedElement { field, conversion } in elements {
                    let _ = instructions
                        .local_get(array)
                        .local_get(value)
                        .field_get(type_id, field)
                        .call_optional(conversion);
                    let _ = instructions.call(push).drop();
                }
                instructions.local_get(array)
            }
            Conversion::TupleFromJs {
                type_id,
                elements,
                get,
            } => {
                for (index, ConvertedElement { field, conversion }) in
                    elements.into_iter().enumerate()
                {
                    let _ = instructions
                        .local_get(value)
                        .int_const(&index.into())
                        .call(get)
                        .call_optional(conversion);
                    if field.is_none() {
                        let _ = instructions.drop();
                    }
                }
                instructions.struct_new(type_id)
            }
            Conversion::JsString(to_string) => instructions
                .local_get(value)
                .call(to_string)
                .ref_as_non_null(),
            Conversion::OpaqueToJs(type_) => {
                let _ = instructions.local_get(value);
                self.any_ref_box(&type_).box_value(&mut instructions);
                instructions.extern_convert_any()
            }
            Conversion::OpaqueFromJs(type_) => {
                let _ = instructions.local_get(value).any_convert_extern();
                self.any_ref_box(&type_).unbox_value(&mut instructions);
                &mut instructions
            }
            Conversion::DynamicToJs {
                other,
                field,
                box_,
                function,
                closures,
            } => {
                let other_value = self.wasm_local(ANYREF);
                instructions
                    .local_get(value)
                    .ref_test(false, HeapType::Concrete(other))
                    .if_(|then| {
                        let _ = then
                            .local_get(value)
                            .variant_field_get(other, Some(field))
                            .if_struct_field(box_, 0, other_value, |then| {
                                let _ = then.return_();
                            });
                    })
                    .local_get(value)
                    .call_with_closures(function, closures)
            }
            Conversion::DynamicFromJs {
                dynamic_box,
                function,
                closures,
            } => {
                let other_value = self.wasm_local(ANYREF);
                instructions
                    .local_get(value)
                    .any_convert_extern()
                    .if_struct_field(dynamic_box, 0, other_value, |then| {
                        let _ = then.return_();
                    })
                    .local_get(value)
                    .call_with_closures(function, closures)
            }
        };
        function.finish(self)
    }

    fn conversion(&mut self, type_: &Arc<Type>, direction: Direction) -> Conversion {
        if self.crosses_as_is(type_, direction) {
            return Conversion::Same;
        }
        let js_value = js_value_type();
        let call = |s: &mut Self, name: &str| {
            let function = match direction {
                Direction::ToJs => {
                    s.function_runtime(JS_MODULE, name, vec![type_.clone()], js_value.clone())
                }
                Direction::FromJs => s.function_runtime(
                    JS_MODULE,
                    &format!("{name}_from"),
                    vec![js_value.clone()],
                    type_.clone(),
                ),
            };
            Conversion::Call(function)
        };
        match RuntimeType::of(type_) {
            Some(RuntimeType::Bits) => return call(self, "js_bit_array"),
            Some(RuntimeType::Dynamic) => {
                return match direction {
                    Direction::ToJs => self.dynamic_to_js(),
                    Direction::FromJs => self.dynamic_from_js(),
                };
            }
            Some(RuntimeType::Dict) => {
                let (_, _, items) = type_.named_type_information().expect("a named type");
                let export = match direction {
                    Direction::ToJs => "from",
                    Direction::FromJs => "fold",
                };
                return match self.js_dict_export(export) {
                    Some(export) => {
                        self.conversion_with(type_, "js_dict", &[export], &items, direction)
                    }
                    None => Self::conversion_opaque(type_, direction),
                };
            }
            Some(RuntimeType::StringTree | RuntimeType::JsValue) | None => {}
        }
        if type_.is_int() {
            call(self, "js_int")
        } else if type_.is_float() {
            call(self, "js_float")
        } else if type_.is_bool() {
            call(self, "js_bool")
        } else if type_.is_nil() {
            call(self, "js_nil")
        } else if type_.is_utf_codepoint() {
            call(self, "js_utf_codepoint")
        } else if type_.is_string() {
            match self.base.string {
                StringType::Utf8(_) => call(self, "js_string"),
                StringType::Js(_) => Conversion::JsString(self.function_runtime(
                    JS_MODULE,
                    "js_to_string",
                    vec![js_value.clone()],
                    js_value,
                )),
            }
        } else if let Some(item) = type_.list_type() {
            self.conversion_with(type_, "js_list", &[], &[item], direction)
        } else if let Some((ok, error)) = type_.result_types() {
            self.conversion_with(type_, "js_result", &[], &[ok, error], direction)
        } else if let Some(elements) = type_.tuple_types() {
            let Record { type_id, fields } = self.tuple_record(elements);
            let elements = fields
                .iter()
                .map(|field| ConvertedElement {
                    field: field.index,
                    conversion: self.conversion_call(&field.type_, direction),
                })
                .collect();
            match direction {
                Direction::ToJs => Conversion::TupleToJs {
                    type_id,
                    elements,
                    new: self.function_runtime(JS_MODULE, "js_array_new", vec![], js_value.clone()),
                    push: self.function_runtime(
                        JS_MODULE,
                        "js_array_push",
                        vec![js_value.clone(), js_value],
                        type_::nil(),
                    ),
                },
                Direction::FromJs => Conversion::TupleFromJs {
                    type_id,
                    elements,
                    get: self.function_runtime(
                        JS_MODULE,
                        "js_array_get",
                        vec![js_value.clone(), type_::int()],
                        js_value,
                    ),
                },
            }
        } else {
            Self::conversion_opaque(type_, direction)
        }
    }

    fn conversion_opaque(type_: &Arc<Type>, direction: Direction) -> Conversion {
        match direction {
            Direction::ToJs => Conversion::OpaqueToJs(type_.clone()),
            Direction::FromJs => Conversion::OpaqueFromJs(type_.clone()),
        }
    }

    /// Returns the wasm value of `type_` that the JavaScript value of the local
    /// `value` holds when it is a `Dynamic` that crossed to the host in its box
    /// (see `dynamic_self_box`) and holds a wasm value of `type_`, so a value
    /// cast to `Dynamic` crosses back as itself, like in the JavaScript
    /// target.
    pub(super) fn return_wasm_value(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        value: LocalId,
        type_: &Arc<Type>,
    ) {
        let boxed = self.any_ref_box(type_);
        // A variant without fields may be null.
        let RefType {
            nullable,
            heap_type,
        } = boxed.ref_type();
        if !matches!(heap_type, HeapType::Concrete(_)) {
            return;
        }
        let self_box = self.dynamic_self_box();
        let (d_other, field) = self.dynamic_other();
        let other = self.wasm_local(ANYREF);
        let _ = instructions
            .local_get(value)
            .any_convert_extern()
            .if_struct_field(self_box, 0, other, |then| {
                let _ = then.if_struct_field(d_other, field, other, |then| {
                    let _ = then
                        .local_tee(other)
                        .ref_test(nullable, heap_type)
                        .if_(|then| {
                            let _ = then.local_get(other);
                            boxed.unbox_value(then);
                            let _ = then.return_();
                        });
                });
            });
    }

    /// The struct of a `Dynamic` that crosses to the host as an opaque value.
    /// A wasm value is known by its structure only, and a union is the same
    /// type as any other union with the same shared fields, so a `Dynamic` is
    /// boxed to be told apart from the other values that the host may return
    /// as a `Dynamic`, like a value of a type variable. Its field is mutable,
    /// unlike the ones of the Gleam values, so the box has a type of its own.
    fn dynamic_self_box(&mut self) -> TypeId {
        let dynamic_vt = self.val_type(&dynamic_type());
        self.declare_type(WasmType::DynamicBox(dynamic_vt))
    }

    /// The struct of the variant `DOther` of `Dynamic` and the field of its
    /// value.
    fn dynamic_other(&mut self) -> (TypeId, u32) {
        let dynamic = dynamic_type();
        let (custom_type, args) = self.definition_expect(&dynamic);
        let index = constructor_position(&custom_type, "DOther");
        let record = self.variant_record(&dynamic, &custom_type, index, &args);
        let field = record.field(0).index.expect("the field value");
        (record.type_id, field)
    }

    /// `Conversion::DynamicToJs`.
    fn dynamic_to_js(&mut self) -> Conversion {
        let dynamic = dynamic_type();
        let js_value = js_value_type();
        let dynamic_box = self.dynamic_self_box();
        let (other, field) = self.dynamic_other();
        let AnyRefBox::Struct(box_) = self.any_ref_box(&js_value) else {
            panic!("a boxed JavaScript value")
        };
        let string_type = type_::fn_(vec![type_::string()], js_value.clone());
        let string = self.function_conversion(&type_::string(), Direction::ToJs);
        let item_type = type_::fn_(vec![dynamic.clone()], js_value.clone());
        let item = self.function_conversion(&dynamic, Direction::ToJs);
        let dict = dynamic_dict_type();
        let dict_type = type_::fn_(vec![dict.clone()], js_value.clone());
        let dict = self.function_conversion(&dict, Direction::ToJs);
        let boxed = self.code_dynamic_self_box(dynamic_box);
        let closures = vec![
            self.closure_of(string, &string_type),
            self.closure_of(item, &item_type),
            self.closure_of(dict, &dict_type),
            self.closure_of(boxed, &item_type),
        ];
        let function = self.function_runtime(
            JS_MODULE,
            "js_dynamic_with",
            vec![
                dynamic,
                string_type,
                item_type.clone(),
                dict_type,
                item_type,
            ],
            js_value,
        );
        Conversion::DynamicToJs {
            other,
            field,
            box_,
            function,
            closures,
        }
    }

    /// `fn(Dynamic) -> JsValue` that boxes a `Dynamic` in a `dynamic_box`.
    fn code_dynamic_self_box(&mut self, dynamic_box: TypeId) -> FunctionId {
        let dynamic_vt = self.val_type(&dynamic_type());
        let value = self.wasm_local(dynamic_vt);
        let mut function = Function::new(self, "_dynamic_box", &[value], &[EXTERNREF]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions
            .local_get(value)
            .struct_new(dynamic_box)
            .extern_convert_any();
        function.finish(self)
    }

    /// `Conversion::DynamicFromJs`.
    fn dynamic_from_js(&mut self) -> Conversion {
        let dynamic_box = self.dynamic_self_box();
        let (closures, closure_types) = self.js_dynamic_from_closures();
        let function = self.function_runtime(
            JS_MODULE,
            "js_dynamic_from_with",
            iter::once(js_value_type()).chain(closure_types).collect(),
            dynamic_type(),
        );
        Conversion::DynamicFromJs {
            dynamic_box,
            function,
            closures,
        }
    }

    /// The closures, and their types, that `js_dynamic_from_with` and
    /// `js_fields_with` take to read a value of the host as a `Dynamic`.
    fn js_dynamic_from_closures(&mut self) -> (Vec<GlobalId>, Vec<Arc<Type>>) {
        let js_value = js_value_type();
        let string_type = type_::fn_(vec![js_value.clone()], type_::string());
        let string = self.function_conversion(&type_::string(), Direction::FromJs);
        // A value of the host, which is compared, hashed and shown by the
        // host, see `hooked_type`.
        let other_type = type_::fn_(vec![js_value.clone()], dynamic_type());
        let other = self.function_dynamic_cast(&js_value);
        // The class of the dicts is `null` when the program has none.
        let dict_class = self.js_dict_export("default").unwrap_or_else(|| {
            let name: EcoString = "_no_dict_class".into();
            if let Some(global) = self.host_globals.get(&name) {
                return *global;
            }
            let null = ConstExpr::RefNull(RefType {
                nullable: true,
                heap_type: EXTERN_HEAP_TYPE,
            });
            let global = self.add_global(&name, EXTERNREF, null, false);
            let _ = self.host_globals.insert(name, global);
            global
        });
        let dict = dynamic_dict_type();
        let dict_type = type_::fn_(vec![js_value.clone()], dict.clone());
        let dict = self.function_conversion(&dict, Direction::FromJs);
        let closures = vec![
            self.closure_of(string, &string_type),
            dict_class,
            self.closure_of(dict, &dict_type),
            self.closure_of(other, &other_type),
        ];
        let types = vec![string_type, js_value, dict_type, other_type];
        (closures, types)
    }

    /// The function of the hook `hook` of the table of a boxed value of the
    /// host type `type_`.
    pub(super) fn function_js_hook(&mut self, type_: &Arc<Type>, hook: JsHook) -> FunctionId {
        let (params, result) = hook.signature();
        let params = iter::once(ANYREF)
            .chain(params.iter().map(|param| self.val_type(param)))
            .collect();
        let generated =
            GeneratedFunction::JsHook(hook, params, self.val_type(&result), TypeKey::new(type_));
        let type_ = type_.clone();
        self.function_generated(generated, |s| s.code_js_hook(&type_, hook))
    }

    /// Unboxes the value and calls `js_<name>_with` of the runtime with it,
    /// the other params of the hook, and the closures that read a value of the
    /// host as a `Dynamic`, and for `index` the one that converts its key.
    fn code_js_hook(&mut self, type_: &Arc<Type>, hook: JsHook) -> FunctionId {
        let (mut closures, mut closure_types) = self.js_dynamic_from_closures();
        if hook == JsHook::Index {
            let key_type = type_::fn_(vec![type_::string()], js_value_type());
            let key = self.function_conversion(&type_::string(), Direction::ToJs);
            closures.push(self.closure_of(key, &key_type));
            closure_types.push(key_type);
        }
        let (params, result) = hook.signature();
        let runtime = self.function_runtime(
            JS_MODULE,
            &format!("js_{}_with", hook.name()),
            iter::once(js_value_type())
                .chain(params.iter().cloned())
                .chain(closure_types)
                .collect(),
            result.clone(),
        );
        let result = self.val_type(&result);
        // params
        let value = self.wasm_local(ANYREF);
        let params: Vec<_> = params
            .iter()
            .map(|param| {
                let val_type = self.val_type(param);
                self.wasm_local(val_type)
            })
            .collect();
        let locals: Vec<_> = iter::once(value).chain(params.iter().copied()).collect();
        let name = format!("_js_{}", hook.name());
        let mut function = Function::new(self, &name, &locals, &[result]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(value);
        self.any_ref_box(type_).unbox_value(&mut instructions);
        for param in params {
            let _ = instructions.local_get(param);
        }
        let _ = instructions.call_with_closures(runtime, closures);
        function.finish(self)
    }

    /// Converts a value of `type_` with the function `name` of the runtime
    /// (`name_from` back), which takes the values of the host in the globals
    /// `values` and the closures that convert `items`.
    fn conversion_with(
        &mut self,
        type_: &Arc<Type>,
        name: &str,
        values: &[GlobalId],
        items: &[Arc<Type>],
        direction: Direction,
    ) -> Conversion {
        let js_value = js_value_type();
        let value = type_.clone();
        let mut closures = values.to_vec();
        let mut closure_types = vec![js_value.clone(); values.len()];
        for item in items {
            let function = self.function_conversion(item, direction);
            let closure_type = match direction {
                Direction::ToJs => type_::fn_(vec![item.clone()], js_value.clone()),
                Direction::FromJs => type_::fn_(vec![js_value.clone()], item.clone()),
            };
            closures.push(self.closure_of(function, &closure_type));
            closure_types.push(closure_type);
        }
        let function = match direction {
            Direction::ToJs => self.function_runtime(
                JS_MODULE,
                &format!("{name}_with"),
                iter::once(value).chain(closure_types).collect(),
                js_value,
            ),
            Direction::FromJs => self.function_runtime(
                JS_MODULE,
                &format!("{name}_from_with"),
                iter::once(js_value).chain(closure_types).collect(),
                value,
            ),
        };
        Conversion::With { function, closures }
    }

    /// The export `name` of the module `dict.mjs` of the stdlib, imported as a
    /// global, unless the program does not have the stdlib.
    fn js_dict_export(&mut self, name: &str) -> Option<GlobalId> {
        let _ = self.program.find_module(STDLIB_DICT)?;
        let module = self.host_module_path(&"../dict.mjs".into(), &STDLIB_DICT.into());
        let key = ecow::eco_format!("{module}#{name}");
        if let Some(global) = self.host_globals.get(&key) {
            return Some(*global);
        }
        let (global, _) = self
            .wasm_module
            .add_import_global(&module, name, EXTERNREF, false, false);
        let _ = self.host_globals.insert(key, global);
        Some(global)
    }

    /// The import of the function `name` of the host module `module`, with
    /// params `params` and results `results`.
    pub(super) fn function_import(
        &mut self,
        module: &str,
        name: &str,
        params: &[ValType],
        results: &[ValType],
    ) -> FunctionId {
        let import_name = ecow::eco_format!("{module}#{name}{params:?}{results:?}");
        self.function_once(&import_name, |s| {
            let type_ = s.wasm_module.types.add(params, results);
            let (import, _) = s.wasm_module.add_import_func(module, name, type_);
            import
        })
    }

    /// Converts a function to a JavaScript function that calls its
    /// trampoline (see `function_js_trampoline`), and a JavaScript function
    /// back to a closure that calls it, converting the arguments and the
    /// result of each call. The host keeps the pairs of closures and
    /// functions, so each one crosses as the same value every time.
    fn code_function_conversion(&mut self, type_: &Arc<Type>, direction: Direction) -> FunctionId {
        let closure_vt = self.val_type(type_);
        match direction {
            Direction::ToJs => {
                let trampoline = self.function_js_trampoline(type_);
                let function =
                    self.function_import(GLEAM_JS, "function", &[EXTERNREF, FUNCREF], &[EXTERNREF]);
                // params
                let value = self.wasm_local(closure_vt);
                let mut function_ = Function::new(self, "_to_js", &[value], &[EXTERNREF]);
                let _ = function_
                    .extend_instructions(self)
                    .local_get(value)
                    .extern_convert_any()
                    .ref_func(trampoline)
                    .call(function);
                function_.finish(self)
            }
            Direction::FromJs => {
                let (params, return_) = type_.fn_types().expect("a function type");
                let closure = self.closure_type(params, return_);
                let capture = js_function_capture();
                let code = self.function_js_call(type_);
                let closure_of =
                    self.function_import(GLEAM_JS, "closure_of", &[EXTERNREF], &[EXTERNREF]);
                let register =
                    self.function_import(GLEAM_JS, "register", &[EXTERNREF, EXTERNREF], &[]);
                // params
                let value = self.wasm_local(EXTERNREF);
                // locals
                let found = self.wasm_local(EXTERNREF);
                let new = self.wasm_local(closure_vt);
                let mut function = Function::new(self, "_from_js", &[value], &[closure_vt]);
                let mut instructions = function.extend_instructions(self);
                self.return_wasm_value(&mut instructions, value, type_);
                // A function of a closure is converted back to the closure,
                // and a closure that calls a function is registered, so the
                // function crosses back as the same function.
                let _ = instructions
                    .local_get(value)
                    .call(closure_of)
                    .local_tee(found)
                    .ref_is_null()
                    .if_else(
                        closure_vt,
                        |then| {
                            self.push_new_closure(then, &closure, code, &[capture], [value]);
                            let _ = then
                                .local_tee(new)
                                .extern_convert_any()
                                .local_get(value)
                                .call(register)
                                .local_get(new);
                        },
                        |else_| {
                            let _ = else_
                                .local_get(found)
                                .any_convert_extern()
                                .ref_cast_non_null(HeapType::Concrete(closure.type_id));
                        },
                    );
                function.finish(self)
            }
        }
    }

    /// The function that a JavaScript function calls with the closure of the
    /// function type `type_` and its arguments: it calls the closure with the
    /// arguments converted back, and converts its result to JavaScript.
    fn function_js_trampoline(&mut self, type_: &Arc<Type>) -> FunctionId {
        let (params, return_) = type_.fn_types().expect("a function type");
        let js_params: Vec<_> = iter::once(EXTERNREF)
            .chain(self.js_val_types(&params, Direction::FromJs))
            .collect();
        let js_result = self.js_val_type(&return_, Direction::ToJs);
        let generated =
            GeneratedFunction::JsTrampoline(js_params.clone(), js_result, TypeKey::new(type_));
        self.function_generated(generated, move |s| {
            let closure = s.closure_type(params.clone(), return_.clone());
            let from_js = s.conversion_calls(&params, Direction::FromJs);
            let to_js = s.conversion_call(&return_, Direction::ToJs);
            // params
            let js_params = s.wasm_locals(&js_params);
            // locals
            let closure_local = s.wasm_local(val_type_ref(closure.type_id));
            let mut function = Function::new(s, "_js_trampoline", &js_params, &[js_result]);
            let mut instructions = function.extend_instructions(s);
            let (value, arguments) = js_params.split_first().expect("the closure");
            let _ = instructions
                .local_get(*value)
                .any_convert_extern()
                .ref_cast_non_null(HeapType::Concrete(closure.type_id))
                .local_tee(closure_local)
                .converted(arguments, from_js)
                .local_get(closure_local)
                .call_closure(closure, false)
                .call_optional(to_js);
            function.finish(s)
        })
    }

    /// The code of the closures of the function type `type_` that call the
    /// JavaScript function of their environment, with the arguments converted
    /// to JavaScript, and convert its result back.
    fn function_js_call(&mut self, type_: &Arc<Type>) -> FunctionId {
        let (params, return_) = type_.fn_types().expect("a function type");
        let closure = self.closure_type(params.clone(), return_.clone());
        let param_vts: Vec<_> = iter::once(val_type_ref(closure.type_id))
            .chain(self.val_types(params.iter().cloned()))
            .collect();
        let result_vt = self.val_type(&return_);
        let generated =
            GeneratedFunction::JsCall(param_vts.clone(), result_vt, TypeKey::new(type_));
        self.function_generated(generated, move |s| {
            let to_js = s.conversion_calls(&params, Direction::ToJs);
            let from_js = s.conversion_call(&return_, Direction::FromJs);
            let js_params: Vec<_> = iter::once(EXTERNREF)
                .chain(s.js_val_types(&params, Direction::ToJs))
                .collect();
            let js_result = s.js_val_type(&return_, Direction::FromJs);
            let call = s.function_import(GLEAM_JS, "call", &js_params, &[js_result]);
            let capture = js_function_capture();
            // params
            let params = s.wasm_locals(&param_vts);
            let mut function = Function::new(s, "_js_call", &params, &[result_vt]);
            let mut instructions = function.extend_instructions(s);
            let (closure_param, arguments) = params.split_first().expect("the closure");
            s.push_environment_values(&mut instructions, &closure, *closure_param, &[capture]);
            let _ = instructions
                .converted(arguments, to_js)
                .call(call)
                .call_optional(from_js);
            function.finish(s)
        })
    }

    /// The wasm type of a value of the host type `type_` in JavaScript: the
    /// one of `type_` when it crosses as it is, an `externref` otherwise.
    pub(super) fn js_val_type(&mut self, type_: &Arc<Type>, direction: Direction) -> ValType {
        if self.crosses_as_is(type_, direction) {
            self.val_type(type_)
        } else {
            EXTERNREF
        }
    }

    /// The `js_val_type` of each one of `types`.
    pub(super) fn js_val_types(
        &mut self,
        types: &[Arc<Type>],
        direction: Direction,
    ) -> Vec<ValType> {
        types
            .iter()
            .map(|type_| self.js_val_type(type_, direction))
            .collect()
    }

    /// The name of the host module `host_module` in the program. As in a
    /// JavaScript import, a relative path is relative to the module `module`
    /// that declares it, so it is made relative to the program.
    pub(super) fn host_module_path(
        &self,
        host_module: &EcoString,
        module: &EcoString,
    ) -> EcoString {
        if !host_module.starts_with("./") && !host_module.starts_with("../") {
            return host_module.clone();
        }
        let declaring = self.program.module_named(module);
        let mut path = build_directory(declaring);
        // The `..` that leave the directory of the packages.
        let mut above = 0;
        for part in host_module.split('/') {
            match part {
                "." => {}
                ".." => {
                    if path.pop().is_none() {
                        above += 1;
                    }
                }
                _ => path.push(part),
            }
        }
        let from = build_directory(self.program.module);
        let common = if above == 0 {
            path.iter().zip(&from).take_while(|(a, b)| a == b).count()
        } else {
            0
        };
        let up = from.len() - common + above;
        let mut relative = if up == 0 { vec!["."] } else { vec![".."; up] };
        relative.extend(path.iter().skip(common));
        relative.join("/").into()
    }
}

/// The capture of the JavaScript function of the closures that call it.
fn js_function_capture() -> Capture {
    Capture {
        name: "function".into(),
        type_: js_value_type(),
        definition: SrcSpan::default(),
        is_value: true,
    }
}

/// The parts of the path of the directory of `module` in the build directory.
fn build_directory(module: &TypedModule) -> Vec<&str> {
    let mut path = vec![module.type_info.package.as_str()];
    path.extend(module.name.split('/'));
    let _ = path.pop();
    path
}
