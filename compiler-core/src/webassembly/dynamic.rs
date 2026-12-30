// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! `dynamic_cast(T)`: turns a value of type `T` into the `Dynamic` of the
//! runtime (`runtime/dynamic.gleam`), which the standard library declares as
//! `@external(webassembly, "builtins", "dynamic_cast") fn cast(a: t) -> Dynamic`.
//!
//! Ints, floats, strings, booleans, `Nil`, codepoints, lists, tuples, arrays
//! and dicts become their variant of `Dynamic`, with their items cast too. A
//! `StringTree` is a string, as on JavaScript. Any other value is boxed in an
//! `anyref`, with a table of functions generated for its type that cast it
//! back to compare, hash, inspect and view it.
//!
//! `dynamic_unsafe_cast(T)` goes the other way, for the decoders of
//! `gleam/dynamic/decode`, which check the variant first: it gives the value
//! of a `Dynamic` of an int (a codepoint too), a float, a string, a boolean
//! or a bit array.

use super::*;

pub(super) const DYNAMIC_CAST: &str = "dynamic_cast";
pub(super) const DYNAMIC_UNSAFE_CAST: &str = "dynamic_unsafe_cast";

/// How `dynamic_cast(T)` turns a value into a `Dynamic`.
enum Cast {
    /// `T` is `Dynamic`.
    Same,
    /// Calls this function with the value.
    Call(FunctionId),
    /// Calls `cast` with the string that `to_string` makes.
    StringTree {
        to_string: FunctionId,
        cast: FunctionId,
    },
    /// Calls this function without the value, for `Nil`.
    Constant(FunctionId),
    /// Calls `function` with the value and the closures that cast the items.
    With {
        function: FunctionId,
        closures: Vec<GlobalId>,
    },
    /// Puts the cast elements of a tuple in an array of `Dynamic`. Each
    /// element has its field and its cast.
    Tuple {
        type_id: TypeId,
        casts: Vec<(Option<u32>, FunctionId)>,
    },
    /// Puts the cast elements of an `Array` in an array of `Dynamic`.
    Array { type_id: TypeId, cast: FunctionId },
    /// Boxes the value with `function`, which takes the table of functions of
    /// its type. The table is made once, by `make_table` from the name of the
    /// type and `closures`, and kept in `table`.
    Other {
        boxed: AnyRefBox,
        function: FunctionId,
        table: GlobalId,
        make_table: FunctionId,
        name: GlobalId,
        closures: Vec<GlobalId>,
    },
}

/// How the values of a type are in an `anyref`.
#[derive(Clone, Copy)]
pub(super) enum AnyRefBox {
    /// In the field of this struct: the numbers and the values of the host.
    Struct(TypeId),
    /// As they are: the values of this type.
    Reference(RefType),
}

impl AnyRefBox {
    /// The type of the `anyref` of a value.
    pub(super) fn ref_type(self) -> RefType {
        match self {
            AnyRefBox::Struct(id) => RefType {
                nullable: false,
                heap_type: HeapType::Concrete(id),
            },
            AnyRefBox::Reference(ref_type) => ref_type,
        }
    }

    /// `[T] -> [anyref]`
    pub(super) fn box_value(self, instructions: &mut Instructions<'_, '_>) {
        match self {
            AnyRefBox::Struct(id) => {
                let _ = instructions.struct_new(id);
            }
            AnyRefBox::Reference(_) => {}
        }
    }

    /// `[anyref] -> [T]`
    pub(super) fn unbox_value(self, instructions: &mut Instructions<'_, '_>) {
        let RefType {
            nullable,
            heap_type,
        } = self.ref_type();
        let _ = instructions.ref_cast(nullable, heap_type);
        if let AnyRefBox::Struct(id) = self {
            let _ = instructions.struct_get(id, 0);
        }
    }
}

/// `Result(Dict(Dynamic, Dynamic), Nil)`, the fields of a `Dynamic` that
/// `decode.dict`, `==` and `hash` read.
pub(super) fn dynamic_fields_type() -> Arc<Type> {
    type_::result(dynamic_dict_type(), type_::nil())
}

/// The result of the hook `index` of a table, see `VTable`.
pub(super) fn dynamic_index_type() -> Arc<Type> {
    type_::result(type_::result(dynamic_type(), type_::nil()), type_::nil())
}

/// A hook of a `VTable` that only a value of the host has: the others get
/// `dynamic_no_<name>` of `runtime/dynamic.gleam`.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(super) enum TableHook {
    /// `fields`, the fields of the value (see `js_fields_with`).
    Fields,
    /// `index`, one field of the value (see `js_index_with`).
    Index,
}

impl TableHook {
    pub(super) fn name(self) -> &'static str {
        match self {
            TableHook::Fields => "fields",
            TableHook::Index => "index",
        }
    }

    /// The params of the hook, of which the first is the `AnyRef` of the value.
    pub(super) fn params(self) -> Vec<Arc<Type>> {
        match self {
            TableHook::Fields => vec![any_ref_type()],
            TableHook::Index => vec![any_ref_type(), dynamic_type()],
        }
    }

    pub(super) fn result(self) -> Arc<Type> {
        match self {
            TableHook::Fields => dynamic_fields_type(),
            TableHook::Index => dynamic_index_type(),
        }
    }
}

impl<'a> Generator<'a> {
    /// The `dynamic_cast` external with the type `fn(T) -> Dynamic`.
    pub(super) fn function_dynamic_cast_external(&mut self, fn_type: &Arc<Type>) -> FunctionId {
        self.function_dynamic_cast(&only_param(fn_type))
    }

    /// `dynamic_cast(T)`, `fn(T) -> Dynamic`.
    pub(super) fn function_dynamic_cast(&mut self, type_: &Arc<Type>) -> FunctionId {
        let type_ = self.represent(type_);
        let generated = GeneratedFunction::DynamicCast(
            self.val_type(&type_),
            self.val_type(&dynamic_type()),
            TypeKey::new(&type_),
        );
        self.function_generated(generated, |s| s.code_dynamic_cast(&type_))
    }

    /// The `dynamic_unsafe_cast` external with the type `fn(Dynamic) -> T`,
    /// declared by `function` in `module`: the function of the runtime that
    /// gives the value of `T`. Another `T` is an error.
    pub(super) fn function_dynamic_unsafe_cast_external(
        &mut self,
        function: &TypedFunction,
        module: &EcoString,
        fn_type: &Arc<Type>,
    ) -> FunctionId {
        let (_, type_) = fn_type.fn_types().expect("a function type");
        let type_ = self.represent(&type_);
        let name = match self.hooked_type(&type_) {
            Some(RuntimeType::Bits) => "dynamic_to_bit_array",
            None if type_.is_int() => "dynamic_to_int",
            None if type_.is_float() => "dynamic_to_float",
            None if type_.is_string() => "dynamic_to_string",
            None if type_.is_bool() => "dynamic_to_bool",
            _ => {
                self.record_error(|s| Error::UnsupportedUnsafeCast {
                    module: module.clone(),
                    location: function.location,
                    type_: s.type_pretty_name(&type_),
                });
                // The error stops the compilation, so the function never runs.
                let params = [self.val_type(&dynamic_type())];
                let results = [self.val_type(&type_)];
                return self.code_never(&params, &results);
            }
        };
        self.function_runtime(DYNAMIC_MODULE, name, vec![dynamic_type()], type_)
    }

    /// Makes the `Dynamic` of the value of type `type_` on the stack.
    pub(super) fn push_dynamic_of(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
    ) {
        let cast = self.function_dynamic_cast(type_);
        let _ = instructions.call(cast);
    }

    fn code_dynamic_cast(&mut self, type_: &Arc<Type>) -> FunctionId {
        let cast = self.dynamic_cast_plan(type_);
        let value_vt = self.val_type(type_);
        let dynamic_vt = self.val_type(&dynamic_type());
        // params
        let value = self.wasm_local(value_vt);
        let mut function = Function::new(self, DYNAMIC_CAST, &[value], &[dynamic_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = match cast {
            Cast::Same => instructions.local_get(value),
            Cast::Call(call) => instructions.local_get(value).call(call),
            Cast::StringTree { to_string, cast } => {
                instructions.local_get(value).call(to_string).call(cast)
            }
            Cast::Constant(function) => instructions.call(function),
            Cast::With { function, closures } => instructions
                .local_get(value)
                .call_with_closures(function, closures),
            Cast::Tuple { type_id, casts } => {
                let dynamics_id = self.array_type_id(&dynamic_type());
                let from_array = self.function_dynamic_from_array();
                let size = casts.len() as u32;
                for (field, cast) in casts {
                    let _ = instructions
                        .local_get(value)
                        .field_get(type_id, field)
                        .call(cast);
                }
                instructions
                    .array_new_fixed(dynamics_id, size)
                    .call(from_array)
            }
            Cast::Array { type_id, cast } => {
                let dynamics_id = self.array_type_id(&dynamic_type());
                let from_array = self.function_dynamic_from_array();
                // locals
                let dynamics_vt = val_type_ref(dynamics_id);
                let dynamics = self.wasm_local(dynamics_vt);
                let size = self.wasm_local(ValType::I32);
                let i = self.wasm_local(ValType::I32);
                // The array is filled with the first cast element, then the
                // others are set from the second.
                #[rustfmt::skip]
                let _ = instructions
                    .local_get(value)
                    .array_len()
                    .local_tee(size)
                    .i32_eqz()
                    .if_(|then| {
                        let _ = then
                            .array_new_fixed(dynamics_id, 0)
                            .call(from_array)
                            .return_();
                    })
                    .local_get(value)
                    .i32_const(0)
                    .array_get(type_id)
                    .call(cast)
                    .local_get(size)
                    .array_new(dynamics_id)
                    .local_set(dynamics)
                    .i32_const(1)
                    .local_set(i)
                    .for_index(i, size, |loop_s| {
                        let _ = loop_s
                            .local_get(dynamics)
                            .local_get(i)
                            .local_get(value)
                            .local_get(i)
                            .array_get(type_id)
                            .call(cast)
                            .array_set(dynamics_id);
                    });
                instructions.local_get(dynamics).call(from_array)
            }
            Cast::Other {
                boxed,
                function,
                table,
                make_table,
                name,
                closures,
            } => {
                let _ = instructions.local_get(value);
                boxed.box_value(&mut instructions);
                let table_vt = self.val_type(&vtable_type());
                instructions
                    .block_(table_vt, |block| {
                        let id = block.id();
                        let _ = block
                            .global_get(table)
                            .br_on_non_null(id)
                            .global_as_non_null(name)
                            .call_with_closures(make_table, closures)
                            .global_set(table)
                            .global_as_non_null(table);
                    })
                    .call(function)
            }
        };
        function.finish(self)
    }

    fn dynamic_cast_plan(&mut self, type_: &Arc<Type>) -> Cast {
        if self.casts_to_other(type_) {
            return self.dynamic_cast_other(type_);
        }
        match self.hooked_type(type_) {
            Some(RuntimeType::Dynamic) => Cast::Same,
            Some(RuntimeType::Bits) => {
                Cast::Call(self.function_dynamic("dynamic_bit_array", type_))
            }
            Some(RuntimeType::Dict) => {
                let (_, _, items) = type_.named_type_information().expect("a named type");
                self.dynamic_cast_items("dynamic_dict", type_, &items)
            }
            Some(RuntimeType::StringTree) => Cast::StringTree {
                to_string: self.function_runtime(
                    STRING_TREE_MODULE,
                    "string_tree_to_string",
                    vec![type_.clone()],
                    type_::string(),
                ),
                cast: self.function_dynamic("dynamic_string", &type_::string()),
            },
            Some(RuntimeType::JsValue) => unreachable!("cast to DOther above"),
            None if type_.is_int() => Cast::Call(self.function_dynamic("dynamic_int", type_)),
            None if type_.is_utf_codepoint() => {
                Cast::Call(self.function_dynamic("dynamic_utf_codepoint", type_))
            }
            None if type_.is_float() => Cast::Call(self.function_dynamic("dynamic_float", type_)),
            None if type_.is_string() => Cast::Call(self.function_dynamic("dynamic_string", type_)),
            None if type_.is_bool() => Cast::Call(self.function_dynamic("dynamic_bool", type_)),
            None if type_.is_nil() => Cast::Constant(self.function_dynamic_nil()),
            None => {
                if let Some(item) = type_.list_type() {
                    self.dynamic_cast_items("dynamic_list", type_, &[item])
                } else if let Some(element) = self.array_element(type_) {
                    Cast::Array {
                        type_id: self.array_type_id(&element),
                        cast: self.function_dynamic_cast(&element),
                    }
                } else if let Some(elements) = type_.tuple_types() {
                    let Record { type_id, fields } = self.tuple_record(elements);
                    let casts = fields
                        .iter()
                        .map(|field| (field.index, self.function_dynamic_cast(&field.type_)))
                        .collect();
                    Cast::Tuple { type_id, casts }
                } else {
                    unreachable!("cast to DOther above")
                }
            }
        }
    }

    /// Whether a value of `type_` is cast to `Dynamic` in a `DOther`, the
    /// only variant that can cross to the host in its box and back.
    pub(super) fn casts_to_other(&self, type_: &Arc<Type>) -> bool {
        match self.hooked_type(type_) {
            Some(RuntimeType::JsValue) => true,
            Some(_) => false,
            None => {
                !(type_.is_int()
                    || type_.is_utf_codepoint()
                    || type_.is_float()
                    || type_.is_string()
                    || type_.is_bool()
                    || type_.is_nil()
                    || type_.list_type().is_some()
                    || self.array_element(type_).is_some()
                    || type_.tuple_types().is_some())
            }
        }
    }

    /// The function `name` of the runtime, `fn(type_) -> Dynamic`.
    fn function_dynamic(&mut self, name: &str, type_: &Arc<Type>) -> FunctionId {
        self.function_runtime(DYNAMIC_MODULE, name, vec![type_.clone()], dynamic_type())
    }

    /// Casts a collection of `items` with the function `name` of the runtime,
    /// or with `name_with`, which takes the closures that cast the items, when
    /// one is not `Dynamic`.
    fn dynamic_cast_items(&mut self, name: &str, type_: &Arc<Type>, items: &[Arc<Type>]) -> Cast {
        let dynamic = dynamic_type();
        if items.iter().all(|item| item.same_as(&dynamic)) {
            return Cast::Call(self.function_dynamic(name, type_));
        }
        let closures = items
            .iter()
            .map(|item| self.dynamic_cast_closure(item))
            .collect();
        let casts = items
            .iter()
            .map(|item| type_::fn_(vec![item.clone()], dynamic.clone()));
        let function = self.function_runtime(
            DYNAMIC_MODULE,
            &format!("{name}_with"),
            iter::once(type_.clone()).chain(casts).collect(),
            dynamic.clone(),
        );
        Cast::With { function, closures }
    }

    /// Boxes a value of another type, with its table of functions.
    fn dynamic_cast_other(&mut self, type_: &Arc<Type>) -> Cast {
        let boxed = self.any_ref_box(type_);
        let name = self.string_global(&qualified_type_name(type_));
        let any_ref = any_ref_type();
        let reflection = reflection_type();
        let key = TypeKey::new(type_);
        let table = [
            (
                self.function_generated(GeneratedFunction::DynamicEqual(key.clone()), |s| {
                    s.code_dynamic_equal(type_)
                }),
                type_::fn_(vec![any_ref.clone(); 2], type_::bool()),
            ),
            (
                self.function_generated(
                    GeneratedFunction::DynamicHash(self.base.int.val_type(), key.clone()),
                    |s| s.code_dynamic_hash(type_),
                ),
                type_::fn_(vec![any_ref.clone()], self.machine_int()),
            ),
            (
                self.function_generated(
                    GeneratedFunction::DynamicInspect(self.base.string.val_type(), key.clone()),
                    |s| s.code_dynamic_inspect(type_),
                ),
                type_::fn_(vec![any_ref.clone()], type_::string()),
            ),
            self.dynamic_hook(type_, TableHook::Fields),
            self.dynamic_hook(type_, TableHook::Index),
            {
                let generated = GeneratedFunction::DynamicView(self.val_type(&reflection), key);
                (
                    self.function_generated(generated, |s| s.code_dynamic_view(type_)),
                    type_::fn_(vec![any_ref.clone()], reflection),
                )
            },
        ];
        let closures = table
            .iter()
            .map(|(function, type_)| self.closure_of(*function, type_))
            .collect();
        let params = iter::once(type_::string())
            .chain(table.into_iter().map(|(_, type_)| type_))
            .collect();
        let vtable = vtable_type();
        let make_table =
            self.function_runtime(DYNAMIC_MODULE, "dynamic_vtable", params, vtable.clone());
        let ValType::Ref(table_ref) = self.val_type(&vtable) else {
            panic!("VTable should be a reference");
        };
        let table_ref = RefType {
            nullable: true,
            ..table_ref
        };
        let table = self.add_global(
            &format!("vtable({})", qualified_type_name(type_)),
            ValType::Ref(table_ref),
            ConstExpr::RefNull(table_ref),
            true,
        );
        let function = self.function_runtime(
            DYNAMIC_MODULE,
            "dynamic_other",
            vec![any_ref, vtable],
            dynamic_type(),
        );
        Cast::Other {
            boxed,
            function,
            table,
            make_table,
            name,
            closures,
        }
    }

    /// The function of the hook `hook` of the table of a boxed value of type
    /// `type_`, and its type.
    fn dynamic_hook(&mut self, type_: &Arc<Type>, hook: TableHook) -> (FunctionId, Arc<Type>) {
        let function = if self.hooked_type(type_) == Some(RuntimeType::JsValue) {
            self.function_js_hook(type_, hook)
        } else {
            self.function_runtime(
                DYNAMIC_MODULE,
                &format!("dynamic_no_{}", hook.name()),
                hook.params(),
                hook.result(),
            )
        };
        (function, type_::fn_(hook.params(), hook.result()))
    }

    /// The closure of `dynamic_cast(T)`.
    fn dynamic_cast_closure(&mut self, type_: &Arc<Type>) -> GlobalId {
        let cast = self.function_dynamic_cast(type_);
        self.closure_of(cast, &type_::fn_(vec![type_.clone()], dynamic_type()))
    }

    /// How the values of `type_` are in an `anyref`.
    pub(super) fn any_ref_box(&mut self, type_: &Arc<Type>) -> AnyRefBox {
        match self.val_type(type_) {
            ValType::Ref(ref_type) if ValType::Ref(ref_type) != EXTERNREF => {
                AnyRefBox::Reference(ref_type)
            }
            val_type @ (ValType::Ref(_)
            | ValType::I32
            | ValType::I64
            | ValType::F32
            | ValType::F64
            | ValType::V128) => AnyRefBox::Struct(self.declare_type(WasmType::Struct {
                name: format!("Box({val_type})").into(),
                fields: vec![("value".into(), val_type)],
                kind: StructKind::Final,
            })),
        }
    }

    /// `(anyref, anyref) -> i32`: the equality of two boxed values of type `T`.
    fn code_dynamic_equal(&mut self, type_: &Arc<Type>) -> FunctionId {
        let eq = self.eq_method(type_);
        // params
        let a = self.wasm_local(ANYREF);
        let b = self.wasm_local(ANYREF);
        let mut function = Function::new(self, "_dynamic_equal", &[a, b], &[BOOL_VALTYPE]);
        let mut instructions = function.extend_instructions(self);
        let boxed = self.any_ref_box(type_);
        let _ = instructions.local_get(a);
        boxed.unbox_value(&mut instructions);
        let _ = instructions.local_get(b);
        boxed.unbox_value(&mut instructions);
        let _ = instructions.eq(eq);
        function.finish(self)
    }

    /// `(anyref) -> Int`: the hash of a boxed value of type `T`.
    fn code_dynamic_hash(&mut self, type_: &Arc<Type>) -> FunctionId {
        let hash = self.hash_method(type_);
        let int_vt = self.base.int.val_type();
        // params
        let value = self.wasm_local(ANYREF);
        let mut function = Function::new(self, "_dynamic_hash", &[value], &[int_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(value);
        self.any_ref_box(type_).unbox_value(&mut instructions);
        self.push_hash(&mut instructions, hash);
        let _ = instructions.i32_to_int();
        function.finish(self)
    }

    /// `(anyref) -> String`: the text of a boxed value of type `T`.
    fn code_dynamic_inspect(&mut self, type_: &Arc<Type>) -> FunctionId {
        let inspect = self.function_inspect(&type_::fn_(vec![type_.clone()], type_::string()));
        let string_vt = self.base.string.val_type();
        // params
        let value = self.wasm_local(ANYREF);
        let mut function = Function::new(self, "_dynamic_inspect", &[value], &[string_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(value);
        self.any_ref_box(type_).unbox_value(&mut instructions);
        let _ = instructions.call(inspect);
        function.finish(self)
    }

    /// `(anyref) -> Reflection`: one level of a boxed value of type `T`, see
    /// `dynamic_view` in the runtime.
    fn code_dynamic_view(&mut self, type_: &Arc<Type>) -> FunctionId {
        let reflection_vt = self.val_type(&reflection_type());
        let value_vt = self.val_type(type_);
        // params
        let boxed = self.wasm_local(ANYREF);
        // locals
        let value = self.wasm_local(value_vt);
        let mut function = Function::new(self, "_dynamic_view", &[boxed], &[reflection_vt]);
        let mut instructions = function.extend_instructions(self);
        let _ = instructions.local_get(boxed);
        self.any_ref_box(type_).unbox_value(&mut instructions);
        let _ = instructions.local_set(value);
        let custom_type = self.custom_type(type_).filter(|(custom_type, _)| {
            matches!(
                custom_type,
                CustomType::Enum { .. } | CustomType::Struct { .. } | CustomType::Union { .. }
            )
        });
        if let Some((arguments, _)) = type_.fn_types() {
            let function = self.function_runtime(
                DYNAMIC_MODULE,
                "dynamic_function",
                vec![self.machine_int()],
                reflection_type(),
            );
            let _ = instructions
                .int_const(&arguments.len().into())
                .call(function);
        } else if let Some((custom_type, arguments)) = custom_type {
            self.view_custom_type(&mut instructions, type_, value, &custom_type, &arguments);
        } else {
            let (module, name) = match type_.named_type_information() {
                Some((module, name, _)) => (module, name),
                None => (EcoString::new(), qualified_type_name(type_)),
            };
            let module = self.string_global(&module);
            let name = self.string_global(&name);
            let function = self.function_runtime(
                DYNAMIC_MODULE,
                "dynamic_external",
                vec![type_::string(), type_::string()],
                reflection_type(),
            );
            let _ = instructions
                .global_as_non_null(module)
                .global_as_non_null(name)
                .call(function);
        }
        function.finish(self)
    }

    /// `[] -> [Reflection]`: the `view` of `value`, of the custom type
    /// `type_`, which calls the `view` of its constructor.
    fn view_custom_type(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        value: LocalId,
        custom_type: &CustomType,
        arguments: &[Arc<Type>],
    ) {
        let reflection_vt = self.val_type(&reflection_type());
        match custom_type {
            CustomType::Enum { values } => {
                let _ =
                    instructions.block_(InstrSeqType::Simple(Some(reflection_vt)), |block| {
                        let block_id = block.id();
                        for (index, constructor) in values.iter().enumerate() {
                            let _ = block.local_get(value).i32_const(index as i32).i32_eq().if_(
                                |then_| {
                                    self.view_constant(then_, type_, constructor, &[]);
                                    let _ = then_.br(block_id);
                                },
                            );
                        }
                        let _ = block.unreachable();
                    });
            }
            CustomType::Struct { custom_type } => {
                let record = self.struct_record(type_, custom_type, arguments);
                let constructor = constructor_at(custom_type, 0);
                let view = self.function_constructor_view(type_, 0, constructor, record);
                let _ = instructions.local_get(value).call(view);
            }
            CustomType::Union { custom_type } => {
                if let Some(null) = self.union_layout(type_).null() {
                    let constructor = constructor_at(custom_type, null);
                    let record = self.variant_record(type_, custom_type, null, arguments);
                    let types = record.types().cloned().collect_vec();
                    let _ = instructions.local_get(value).ref_is_null().if_(|then_| {
                        self.view_constant(then_, type_, &constructor.name, &types);
                        let _ = then_.return_();
                    });
                }
                let functions = self.union_functions(
                    type_,
                    custom_type,
                    arguments,
                    |s, index, constructor, record| {
                        s.function_constructor_view(type_, index, constructor, record)
                    },
                );
                let _ = instructions.union_tag(&functions, value).union_tail_call(
                    functions,
                    &[value],
                    &[],
                );
            }
            CustomType::External(_) | CustomType::Runtime { .. } | CustomType::Array => {
                panic!("a custom type with constructors")
            }
        }
    }

    /// `[] -> [Reflection]`: the `view` of a constructor whose fields all
    /// have unit types, whose only value is `0`.
    fn view_constant(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        constructor: &EcoString,
        types: &[Arc<Type>],
    ) {
        let casts = types
            .iter()
            .map(|type_| self.function_dynamic_cast(type_))
            .collect_vec();
        self.view_record_start(instructions, type_, constructor, &vec![None; types.len()]);
        for cast in &casts {
            let _ = instructions.i32_const(0).call(*cast);
        }
        self.view_record_end(instructions, type_, casts.len());
    }

    /// The `view` of the constructor at `index` of `type_`, whose fields are
    /// in `record`.
    fn function_constructor_view(
        &mut self,
        type_: &Arc<Type>,
        index: usize,
        constructor: &TypedRecordConstructor,
        record: Record,
    ) -> FunctionId {
        let generated = GeneratedFunction::ConstructorView(
            val_type_ref(record.type_id),
            self.val_type(&reflection_type()),
            TypeKey::variant(type_, &constructor.name),
        );
        let constructor = constructor.clone();
        let view_type = type_.clone();
        self.function_generated_when_constructed(generated, type_, index, move |s| {
            s.code_constructor_view(&view_type, &constructor, &record)
        })
    }

    fn code_constructor_view(
        &mut self,
        type_: &Arc<Type>,
        constructor: &TypedRecordConstructor,
        record: &Record,
    ) -> FunctionId {
        let reflection_vt = self.val_type(&reflection_type());
        let value_vt = val_type_ref(record.type_id);
        // params
        let value = self.wasm_local(value_vt);
        let mut function = Function::new(self, "_view", &[value], &[reflection_vt]);
        let mut instructions = function.extend_instructions(self);
        self.view_record_start(
            &mut instructions,
            type_,
            &constructor.name,
            &labels(constructor),
        );
        for field in &record.fields {
            let cast = self.function_dynamic_cast(&field.type_);
            let _ = instructions
                .local_get(value)
                .field_get(record.type_id, field.index)
                .call(cast);
        }
        self.view_record_end(&mut instructions, type_, record.fields.len());
        function.finish(self)
    }

    /// `[] -> [String, String, String, Array(String)]`: the module, the
    /// name, the constructor and the labels of a record, for
    /// `view_record_end`.
    fn view_record_start(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        constructor: &EcoString,
        labels: &[Option<EcoString>],
    ) {
        let (module, name, _) = type_
            .named_type_information()
            .expect("a custom type to have a name");
        let module = self.string_global(&module);
        let name = self.string_global(&name);
        let constructor = self.string_global(constructor);
        let labels = labels
            .iter()
            .map(|label| self.string_global(&label.clone().unwrap_or_default()))
            .collect_vec();
        let strings_id = self.array_type_id(&type_::string());
        let _ = instructions
            .global_as_non_null(module)
            .global_as_non_null(name)
            .global_as_non_null(constructor);
        for label in &labels {
            let _ = instructions.global_as_non_null(*label);
        }
        let _ = instructions.array_new_fixed(strings_id, labels.len() as u32);
    }

    /// `[String, String, String, Array(String), Dynamic...] -> [Reflection]`:
    /// the record with the `size` fields on the stack.
    fn view_record_end(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        type_: &Arc<Type>,
        size: usize,
    ) {
        let dynamics_id = self.array_type_id(&dynamic_type());
        let opaque = self.types.is_opaque(type_);
        let arguments = vec![
            type_::string(),
            type_::string(),
            type_::string(),
            array_type(type_::string()),
            array_type(dynamic_type()),
            type_::bool(),
        ];
        let record = self.function_runtime(
            DYNAMIC_MODULE,
            "dynamic_record",
            arguments,
            reflection_type(),
        );
        let _ = instructions
            .array_new_fixed(dynamics_id, size as u32)
            .i32_const(i32::from(opaque))
            .call(record);
    }

    /// `dynamic_nil`, which makes the `Dynamic` of `Nil`.
    pub(super) fn function_dynamic_nil(&mut self) -> FunctionId {
        self.function_runtime(DYNAMIC_MODULE, "dynamic_nil", vec![], dynamic_type())
    }

    /// `dynamic_from_array`, which makes a `Dynamic` of an array of `Dynamic`.
    fn function_dynamic_from_array(&mut self) -> FunctionId {
        self.function_runtime(
            DYNAMIC_MODULE,
            "dynamic_from_array",
            vec![array_type(dynamic_type())],
            dynamic_type(),
        )
    }
}
