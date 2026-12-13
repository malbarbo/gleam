// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::*;
use strum::{EnumIter, IntoStaticStr};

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

#[derive(Hash, PartialEq, Eq, Clone, Debug)]
pub(super) enum BuiltinFunction {
    Equal(ValType, TypeKey),
    IntRepr(ValType),
    FloatRepr(ValType),
    StringRepr(ValType),
    UtfCodepointRepr,
    ListRepr(ValType, TypeKey),
    TupleRepr(ValType, TypeKey),
    FunctionRepr(ValType, TypeKey),
    CustomTypeRepr(ValType, TypeKey),
    VariantConstructor(Vec<ValType>, ValType, TypeKey),
    Inspect(ValType, TypeKey),
    InspectHook(ValType, TypeKey),
    Hash(ValType, TypeKey),
    HashInto(ValType, TypeKey),
    HashExternal(ValType, TypeKey),
    HashMix,
    FoldI64,
    /// `<>`, with the representation of `String`.
    StringConcat(ValType),
    /// `dynamic_cast(T)`, with the representations of `T` and `Dynamic`.
    DynamicCast(ValType, ValType, TypeKey),
    /// The functions of the table of a boxed `Dynamic` of type `T`: equal,
    /// hash (with the representation of `Int`) and inspect (with the
    /// representation of `String`).
    DynamicEqual(TypeKey),
    DynamicHash(ValType, TypeKey),
    DynamicInspect(ValType, TypeKey),
    /// The `view` of the table of a boxed `Dynamic` of type `T`, with the
    /// representation of `Reflection`, and the `view` of one constructor of
    /// `T`, with the representation of the constructor.
    DynamicView(ValType, TypeKey),
    ConstructorView(ValType, ValType, TypeKey),
    /// The conversion of a value of the host type `T` to JavaScript and
    /// back, with the representation of `T` (see `host.rs`).
    ToJs(ValType, TypeKey),
    FromJs(ValType, TypeKey),
    /// The hook `fields` of the table of a boxed value of the host type `T`,
    /// with the representation of its result.
    JsFields(ValType, TypeKey),
    /// The function that JavaScript calls to call a closure of the function
    /// type `T`, and the code of the closures of `T` that call a JavaScript
    /// function, with their params and result (see `host.rs`).
    JsTrampoline(Vec<ValType>, ValType, TypeKey),
    JsCall(Vec<ValType>, ValType, TypeKey),
    /// `failure_catch` and `stack_overflow_try` for the function type `T`,
    /// with the function that they run and their result (see `panic`).
    FailureCatch(ValType, ValType, TypeKey),
    StackOverflowTry(ValType, ValType, TypeKey),
    /// A function of `Array`, with its params, result and element type.
    Array {
        function: ArrayFunction,
        params: Vec<ValType>,
        result: ValType,
        element: TypeKey,
    },
}

impl BuiltinFunction {
    pub(super) fn name(&self) -> EcoString {
        match self {
            BuiltinFunction::Equal(_, name) => format!("_equal({name})").into(),
            BuiltinFunction::IntRepr(_) => "_repr(Int)".into(),
            BuiltinFunction::FloatRepr(_) => "_repr(Float)".into(),
            BuiltinFunction::StringRepr(_) => "_repr(String)".into(),
            BuiltinFunction::UtfCodepointRepr => "_repr(UtfCodepoint)".into(),
            BuiltinFunction::ListRepr(_, name) => format!("_repr({name})").into(),
            BuiltinFunction::TupleRepr(_, name) => format!("_repr({name})").into(),
            BuiltinFunction::FunctionRepr(_, name) => format!("_repr({name})").into(),
            BuiltinFunction::CustomTypeRepr(_, name) => format!("_repr({name})").into(),
            BuiltinFunction::VariantConstructor(_, _, name) => format!("_create({name})").into(),
            BuiltinFunction::Inspect(_, name) => format!("_inspect({name})").into(),
            BuiltinFunction::InspectHook(_, name) => format!("_inspect_hook({name})").into(),
            BuiltinFunction::Hash(_, name) => format!("_hash({name})").into(),
            BuiltinFunction::HashInto(_, name) => format!("_hash_into({name})").into(),
            BuiltinFunction::HashExternal(_, name) => format!("_hash_int({name})").into(),
            BuiltinFunction::StringConcat(_) => "_string_concat".into(),
            BuiltinFunction::HashMix => "_hash_mix".into(),
            BuiltinFunction::FoldI64 => "_fold_i64".into(),
            BuiltinFunction::DynamicCast(_, _, name) => format!("_dynamic_cast({name})").into(),
            BuiltinFunction::DynamicEqual(name) => format!("_dynamic_equal({name})").into(),
            BuiltinFunction::DynamicHash(_, name) => format!("_dynamic_hash({name})").into(),
            BuiltinFunction::DynamicInspect(_, name) => format!("_dynamic_inspect({name})").into(),
            BuiltinFunction::DynamicView(_, name) => format!("_dynamic_view({name})").into(),
            BuiltinFunction::ConstructorView(_, _, name) => format!("_view({name})").into(),
            BuiltinFunction::ToJs(_, name) => format!("_to_js({name})").into(),
            BuiltinFunction::FromJs(_, name) => format!("_from_js({name})").into(),
            BuiltinFunction::JsFields(_, name) => format!("_js_fields({name})").into(),
            BuiltinFunction::JsTrampoline(_, _, name) => format!("_js_trampoline({name})").into(),
            BuiltinFunction::JsCall(_, _, name) => format!("_js_call({name})").into(),
            BuiltinFunction::FailureCatch(_, _, name) => format!("failure_catch({name})").into(),
            BuiltinFunction::StackOverflowTry(_, _, name) => {
                format!("stack_overflow_try({name})").into()
            }
            BuiltinFunction::Array {
                function, element, ..
            } => format!("{}({element})", function.name()).into(),
        }
    }
}

/// A builtin that a Gleam program declares as an `@external`, named as the
/// external function.
#[derive(Hash, PartialEq, Eq, Clone, Copy, Debug, EnumIter, IntoStaticStr)]
pub(super) enum BuiltinFunctionExternal {
    #[strum(serialize = "i32_to_int")]
    I32ToInt,
    #[strum(serialize = "int_to_i32")]
    IntToI32,
    #[strum(serialize = "i64_to_int")]
    I64ToInt,
    #[strum(serialize = "int_to_i64")]
    IntToI64,
    #[strum(serialize = "f32_to_float")]
    F32ToFloat,
    #[strum(serialize = "float_to_f32")]
    FloatToF32,
    #[strum(serialize = "f64_to_float")]
    F64ToFloat,
    #[strum(serialize = "float_to_f64")]
    FloatToF64,
    #[strum(serialize = "i32_add")]
    I32Add,
    #[strum(serialize = "i32_sub")]
    I32Sub,
    #[strum(serialize = "i32_mul")]
    I32Mul,
    #[strum(serialize = "i32_and")]
    I32And,
    #[strum(serialize = "i32_or")]
    I32Or,
    #[strum(serialize = "i32_xor")]
    I32Xor,
    #[strum(serialize = "i32_shift_left")]
    I32ShiftLeft,
    #[strum(serialize = "i32_shift_right")]
    I32ShiftRight,
    #[strum(serialize = "i32_shift_right_unsigned")]
    I32ShiftRightUnsigned,
    #[strum(serialize = "i64_add")]
    I64Add,
    #[strum(serialize = "i64_sub")]
    I64Sub,
    #[strum(serialize = "i64_mul")]
    I64Mul,
    #[strum(serialize = "i64_and")]
    I64And,
    #[strum(serialize = "i64_or")]
    I64Or,
    #[strum(serialize = "i64_xor")]
    I64Xor,
    #[strum(serialize = "i64_shift_left")]
    I64ShiftLeft,
    #[strum(serialize = "i64_shift_right")]
    I64ShiftRight,
    #[strum(serialize = "i64_shift_right_unsigned")]
    I64ShiftRightUnsigned,
    #[strum(serialize = "string_to_memory")]
    StringToMemory,
    #[strum(serialize = "memory_to_string")]
    MemoryToString,
    #[strum(serialize = "memory_load_u32")]
    MemoryLoadU32,
    #[strum(serialize = "memory_load_i64")]
    MemoryLoadI64,
    #[strum(serialize = "memory_store_u32")]
    MemoryStoreU32,
    #[strum(serialize = "memory_store_i64")]
    MemoryStoreI64,
    #[strum(serialize = "int_bitwise_and")]
    IntBitwiseAnd,
    #[strum(serialize = "int_bitwise_or")]
    IntBitwiseOr,
    #[strum(serialize = "int_bitwise_exclusive_or")]
    IntBitwiseExclusiveOr,
    #[strum(serialize = "int_bitwise_shift_left")]
    IntBitwiseShiftLeft,
    #[strum(serialize = "int_bitwise_shift_right")]
    IntBitwiseShiftRight,
    #[strum(serialize = "int_to_float")]
    IntToFloat,
    #[strum(serialize = "float_floor")]
    FloatFloor,
    #[strum(serialize = "float_ceiling")]
    FloatCeiling,
    #[strum(serialize = "float_truncate")]
    FloatTruncate,
    #[strum(serialize = "float_round")]
    FloatRound,
    #[strum(serialize = "float_square_root")]
    FloatSquareRoot,
    #[strum(serialize = "string_byte_size")]
    StringByteSize,
    #[strum(serialize = "string_codeunit_slice")]
    StringCodeunitSlice,
    #[strum(serialize = "string_codeunit_size")]
    StringCodeunitSize,
    #[strum(serialize = "string_codeunit_at")]
    StringCodeunitAt,
    #[strum(serialize = "string_codepoint_at")]
    StringCodepointAt,
    #[strum(serialize = "string_codepoint_start")]
    StringCodepointStart,
    #[strum(serialize = "string_codepoint_size")]
    StringCodepointSize,
    #[strum(serialize = "string_find")]
    StringFind,
    #[strum(serialize = "string_starts_with")]
    StringStartsWith,
    #[strum(serialize = "string_ends_with")]
    StringEndsWith,
    #[strum(serialize = "string_less_than")]
    StringLessThan,
    #[strum(serialize = "string_join")]
    StringJoin,
    #[strum(serialize = "utf_codepoint_to_int")]
    UtfCodepointToInt,
    #[strum(serialize = "unsafe_int_to_utf_codepoint")]
    UnsafeIntToUtfCodepoint,
    #[strum(serialize = "bytes_new")]
    BytesNew,
    #[strum(serialize = "bytes_size")]
    BytesSize,
    #[strum(serialize = "bytes_get")]
    BytesGet,
    #[strum(serialize = "bytes_set")]
    BytesSet,
    #[strum(serialize = "bytes_is_utf8")]
    BytesIsUtf8,
    #[strum(serialize = "bits_copy")]
    BitsCopy,
    #[strum(serialize = "bytes_write_string")]
    BytesWriteString,
    #[strum(serialize = "bytes_to_memory")]
    BytesToMemory,
    #[strum(serialize = "bytes_from_memory")]
    BytesFromMemory,
    #[strum(serialize = "string_to_bits")]
    StringToBits,
    #[strum(serialize = "bytes_to_string")]
    BytesToString,
    #[strum(serialize = "float64_byte")]
    Float64Byte,
    #[strum(serialize = "float32_byte")]
    Float32Byte,
    #[strum(serialize = "float64_from_bits")]
    Float64FromBits,
    #[strum(serialize = "float32_from_bits")]
    Float32FromBits,
    #[strum(serialize = "cell_new")]
    CellNew,
    #[strum(serialize = "cell_get")]
    CellGet,
    #[strum(serialize = "cell_set")]
    CellSet,
    #[strum(serialize = "global_get")]
    GlobalGet,
    #[strum(serialize = "global_set")]
    GlobalSet,
}

impl BuiltinFunctionExternal {
    pub(super) fn name(self) -> &'static str {
        self.into()
    }

    /// The type of the params and of the result.
    pub(super) fn type_(&self) -> (Vec<BuiltinType>, BuiltinType) {
        use BuiltinFunctionExternal as B;
        use type_::{bit_array, bool, float, int, list, nil, string, utf_codepoint};
        let ext = BuiltinType::External;
        let dynamic = || {
            Arc::new(Type::Named {
                publicity: Publicity::Public,
                package: RUNTIME_PACKAGE.into(),
                module: DYNAMIC_MODULE.into(),
                name: "Dynamic".into(),
                arguments: vec![],
                inferred_variant: None,
            })
        };
        let (params, result) = match self {
            B::I32ToInt => return (vec![ext("I32")], int().into()),
            B::IntToI32 => return (vec![int().into()], ext("I32")),
            B::I64ToInt => return (vec![ext("I64")], int().into()),
            B::IntToI64 => return (vec![int().into()], ext("I64")),
            B::F32ToFloat => return (vec![ext("F32")], float().into()),
            B::FloatToF32 => return (vec![float().into()], ext("F32")),
            B::F64ToFloat => return (vec![ext("F64")], float().into()),
            B::FloatToF64 => return (vec![float().into()], ext("F64")),
            B::I32Add | B::I32Sub | B::I32Mul | B::I32And | B::I32Or | B::I32Xor => {
                return (vec![ext("I32"), ext("I32")], ext("I32"));
            }
            B::I32ShiftLeft | B::I32ShiftRight | B::I32ShiftRightUnsigned => {
                return (vec![ext("I32"), int().into()], ext("I32"));
            }
            B::I64Add | B::I64Sub | B::I64Mul | B::I64And | B::I64Or | B::I64Xor => {
                return (vec![ext("I64"), ext("I64")], ext("I64"));
            }
            B::I64ShiftLeft | B::I64ShiftRight | B::I64ShiftRightUnsigned => {
                return (vec![ext("I64"), int().into()], ext("I64"));
            }
            B::StringToMemory => {
                return (vec![string().into(), ext("I32")], ext("I32"));
            }
            B::MemoryToString => return (vec![ext("I32"), ext("I32")], string().into()),
            B::MemoryLoadU32 => return (vec![ext("I32")], ext("I32")),
            B::MemoryLoadI64 => return (vec![ext("I32")], ext("I64")),
            B::MemoryStoreU32 => return (vec![ext("I32"), ext("I32")], nil().into()),
            B::MemoryStoreI64 => return (vec![ext("I32"), ext("I64")], nil().into()),
            B::IntBitwiseAnd
            | B::IntBitwiseOr
            | B::IntBitwiseExclusiveOr
            | B::IntBitwiseShiftLeft
            | B::IntBitwiseShiftRight => (vec![int(), int()], int()),
            B::IntToFloat => (vec![int()], float()),
            B::FloatFloor | B::FloatCeiling | B::FloatSquareRoot => (vec![float()], float()),
            B::FloatTruncate | B::FloatRound => (vec![float()], int()),
            B::StringByteSize => (vec![string()], int()),
            B::StringCodeunitSlice => (vec![string(), int(), int()], string()),
            B::StringCodeunitSize => (vec![string()], int()),
            B::StringCodeunitAt | B::StringCodepointAt | B::StringCodepointStart => {
                (vec![string(), int()], int())
            }
            B::StringCodepointSize => (vec![int()], int()),
            B::StringFind => (vec![string(), string(), int()], int()),
            B::StringStartsWith | B::StringEndsWith | B::StringLessThan => {
                (vec![string(), string()], bool())
            }
            B::StringJoin => (vec![list(string()), string()], string()),
            B::UtfCodepointToInt => (vec![utf_codepoint()], int()),
            B::UnsafeIntToUtfCodepoint => (vec![int()], utf_codepoint()),
            B::BytesNew => return (vec![int().into()], ext("Words")),
            B::BytesSize => return (vec![ext("Words")], int().into()),
            B::BytesGet => return (vec![ext("Words"), int().into()], int().into()),
            B::BytesSet => {
                return (vec![ext("Words"), int().into(), int().into()], nil().into());
            }
            B::BytesIsUtf8 => {
                return (
                    vec![ext("Words"), int().into(), int().into()],
                    bool().into(),
                );
            }
            B::BitsCopy => {
                let params = vec![
                    ext("Words"),
                    int().into(),
                    ext("Words"),
                    int().into(),
                    int().into(),
                ];
                return (params, nil().into());
            }
            B::BytesWriteString => {
                return (
                    vec![ext("Words"), int().into(), string().into()],
                    nil().into(),
                );
            }
            B::BytesToMemory => {
                let params = vec![ext("Words"), int().into(), int().into(), ext("I32")];
                return (params, nil().into());
            }
            B::BytesFromMemory => return (vec![ext("I32"), int().into()], ext("Words")),
            B::StringToBits => (vec![string()], bit_array()),
            B::BytesToString => {
                return (
                    vec![ext("Words"), int().into(), int().into()],
                    string().into(),
                );
            }
            B::Float64Byte | B::Float32Byte => (vec![float(), int()], int()),
            B::Float64FromBits => (vec![int(), int()], float()),
            B::Float32FromBits => (vec![int()], float()),
            B::CellNew => return (vec![int().into()], ext("Cell")),
            B::CellGet => return (vec![ext("Cell")], int().into()),
            B::CellSet => return (vec![ext("Cell"), int().into()], nil().into()),
            B::GlobalGet => (vec![], dynamic()),
            B::GlobalSet => (vec![dynamic()], nil()),
        };
        (params.into_iter().map(Into::into).collect(), result.into())
    }
}

/// A param or the result of a `BuiltinFunctionExternal`: a Gleam type, or
/// an external type of the builtins module, by its name, whose values are
/// wasm values (see `Generator::wasm_external`).
#[derive(Debug)]
pub(super) enum BuiltinType {
    Gleam(Arc<Type>),
    External(&'static str),
}

impl From<Arc<Type>> for BuiltinType {
    fn from(type_: Arc<Type>) -> Self {
        BuiltinType::Gleam(type_)
    }
}

impl<'a> Generator<'a> {
    pub(super) fn function_start(&mut self, constants: FunctionId) -> FunctionId {
        self.code_command_start();
        self.code_start(constants)
    }

    /// Exports `_start`, the entry point of a WASI command, which calls
    /// `main`, or the function of `start` with `main`. `main` is not called
    /// by the start function, so the hosts that call `_start` or `main` after
    /// instantiating the module do not run it twice. A failure that nothing
    /// catches is printed by `_panic_exit`, see `panic`.
    fn code_command_start(&mut self) {
        let Some(main) = self.main else {
            return;
        };
        let uncaught = match (self.panic_exit, self.failure_tag) {
            (Some(panic_exit), Some(tag)) => {
                let failure = self.val_type(&self.failure_type());
                Some((panic_exit, tag, InstrSeqType::Simple(Some(failure))))
            }
            _ => None,
        };
        let main_start = self.main_start;
        let call_main = |instructions: &mut Instructions<'_, '_>| {
            let _ = match main_start {
                Some((start, main)) => instructions.global_get(main).call(start).drop(),
                None => instructions.call(main).drop(),
            };
        };
        let mut function = Function::new(self, "_start", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        match uncaught {
            Some((panic_exit, tag, failure)) => {
                let _ = instructions
                    .block_(failure, |caught| {
                        let label = caught.id();
                        let catches = vec![walrus::ir::TryTableCatch::Catch { tag, label }];
                        let _ = caught
                            .try_table(None, catches, |body| {
                                call_main(body);
                            })
                            .return_();
                    })
                    .call(panic_exit);
            }
            None => {
                call_main(&mut instructions);
            }
        }
        let _ = instructions.end();
        let start = function.finish(self);
        let _ = self.wasm_module.exports.add("_start", start);
    }

    /// The start function: configures the rust builtins, creates the strings
    /// and calls `constants`.
    fn code_start(&mut self, constants: FunctionId) -> FunctionId {
        let mut function = Function::new(self, "$start", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        // the configuration of the rust builtins
        let float_bits = match self.float {
            FloatType::F32 => 32,
            FloatType::F64 => 64,
        };
        let _ = instructions
            .i32_const(float_bits)
            .call(self.rust_function(CONFIG));
        self.code_string_literals(&mut instructions);
        self.code_bit_arrays(&mut instructions);
        let _ = instructions.call(constants).end();
        function.finish(self)
    }

    /// Creates the constants of the module. It is generated before the start
    /// function, which creates the strings and the literal bit arrays and then
    /// calls it, because the
    /// values it constructs may generate functions that use new strings (see
    /// `get_function_constructor`).
    pub(super) fn function_constants(&mut self) -> FunctionId {
        let mut function = Function::new(self, "$constants", &[], &[]);
        let mut instructions = function.extend_instructions(self);
        let scope = Scope::Global(self.globals.clone());
        for const_ in self.consts.clone() {
            match const_ {
                WasmConst::Global { dest, src } => {
                    let _ = instructions.global_get(src).global_set(dest);
                }
                WasmConst::Constant {
                    global_index,
                    value,
                } => {
                    let _ = instructions
                        .constant(self, &scope, &value)
                        .global_set(global_index);
                }
                WasmConst::Struct {
                    global_index,
                    type_index,
                    tag,
                    elements,
                } => {
                    if let Some(tag) = tag {
                        let _ = instructions.i32_const(tag);
                    }
                    let _ = instructions
                        .constants(self, &scope, &elements)
                        .struct_new(type_index)
                        .global_set(global_index);
                }
                WasmConst::Var { global_index, name } => {
                    let _ = instructions
                        .global_get(self.find_global_expect(&name).global_id())
                        .global_set(global_index);
                }
            }
        }
        let _ = instructions.end();
        function.finish(self)
    }

    pub(super) fn variant_constructor(
        &mut self,
        params: Vec<Arc<Type>>,
        return_: Arc<Type>,
        variant: Variant,
    ) -> FunctionId {
        self.constructed(&return_, variant.tag.unwrap_or(0) as usize);
        let key = match &variant.custom_type {
            CustomType::Union { .. } => TypeKey::variant(&return_, &variant.constructor.name),
            CustomType::External { .. }
            | CustomType::Enum { .. }
            | CustomType::Struct { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array => TypeKey::new(&return_),
        };
        let builtin = BuiltinFunction::VariantConstructor(
            self.val_types(params.iter().cloned()),
            self.val_type(&return_),
            key,
        );

        self.get_function_builtin(builtin, |s| {
            s.code_variant_constructor_for(return_, variant)
        })
    }

    pub(super) fn ok_variant_constructor(&mut self, ok: Arc<Type>, error: Arc<Type>) -> FunctionId {
        self.variant_constructor(
            vec![ok.clone()],
            type_::result(ok, error),
            self.variant_expect(PRELUDE_MODULE_NAME.into(), "Ok".into()),
        )
    }

    pub(super) fn error_variant_constructor(
        &mut self,
        ok: Arc<Type>,
        error: Arc<Type>,
    ) -> FunctionId {
        self.variant_constructor(
            vec![error.clone()],
            type_::result(ok, error),
            self.variant_expect(PRELUDE_MODULE_NAME.into(), "Error".into()),
        )
    }

    /// A function on values of `never_type`, which do not exist.
    pub(super) fn code_never(&mut self, params: &[ValType], results: &[ValType]) -> FunctionId {
        let params = params
            .iter()
            .map(|val_type| self.wasm_local(*val_type))
            .collect_vec();
        let mut function = Function::new(self, "_never", &params, results);
        let _ = function.extend_instructions(self).unreachable().end();
        function.finish(self)
    }

    fn code_variant_constructor_for(&mut self, return_: Arc<Type>, variant: Variant) -> FunctionId {
        let (_, _, args) = return_
            .named_type_information()
            .expect("named type information");
        let (type_index, tag, types) = match &variant.custom_type {
            CustomType::External { .. }
            | CustomType::Runtime { .. }
            | CustomType::Array
            | CustomType::Enum { .. } => {
                panic!("external/enum types should not reach code generation")
            }
            CustomType::Struct {
                custom_type,
                constructor,
                ..
            } => {
                let (type_index, types) =
                    self.mono_struct_type_index(&return_, custom_type, constructor, &args);
                (type_index, None, types)
            }
            CustomType::Union { custom_type, .. } => {
                let (_, type_index, types) = self.mono_union_subtype_index(
                    &return_,
                    custom_type,
                    &variant.constructor,
                    &args,
                );
                let tag = variant.tag.filter(|_| self.union_layout(&return_).tagged);
                (type_index, tag, types)
            }
        };
        let (null_supertype, field_mapping) =
            if let CustomType::Union { custom_type, .. } = &variant.custom_type {
                let layout = self.union_layout(&return_);
                let variant_index = custom_type
                    .constructors
                    .iter()
                    .position(|c| c.name == variant.constructor.name)
                    .expect("constructor in union");
                let null_supertype = (layout.null_tag == Some(variant_index))
                    .then(|| self.mono_union_supertype_index(&return_, custom_type));
                (null_supertype, layout.fields(variant_index).to_vec())
            } else {
                (None, self.field_indices(&types))
            };
        let result_type = self.val_type(&return_);
        // Params in Gleam (declaration) order — this is the function signature.
        let param_vts = self.val_types(types);
        self.code_variant_constructor(
            type_index,
            tag,
            null_supertype,
            &field_mapping,
            result_type,
            &param_vts,
        )
    }

    fn code_variant_constructor(
        &mut self,
        struct_index: TypeId,
        tag: Option<i32>,
        null_supertype: Option<TypeId>,
        field_mapping: &[Option<u32>],
        result_type: ValType,
        param_vts: &[ValType],
    ) -> FunctionId {
        let param_ids: Vec<LocalId> = param_vts.iter().map(|vt| self.wasm_local(*vt)).collect();

        let mut function = Function::new(self, "_create_variant", &param_ids, &[result_type]);
        let mut instructions = function.extend_instructions(self);
        if let Some(supertype_index) = null_supertype {
            let _ = instructions
                .ref_null(HeapType::Concrete(supertype_index))
                .end();
            return function.finish(self);
        }
        if let Some(tag) = tag {
            let _ = instructions.i32_const(tag);
        }
        // The params in the order of the struct fields (shared first, then
        // specific), without the ones of unit types, which are not stored.
        let params = field_mapping
            .iter()
            .zip(&param_ids)
            .filter_map(|(field_index, param)| Some((field_index.as_ref()?, param)))
            .sorted_by_key(|(field_index, _)| **field_index);
        for (_, param) in params {
            let _ = instructions.local_get(*param);
        }
        let _ = instructions.struct_new(struct_index).end();
        function.finish(self)
    }

    pub(super) fn get_function_builtin(
        &mut self,
        builtin: BuiltinFunction,
        code_fn: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        if let Some(index) = self.builtins.get(&builtin) {
            return *index;
        }
        // Register a placeholder FunctionId so recursive references can resolve;
        // later we swap its body with the real one.
        let (params, results) = self.builtin_type(&builtin);
        let placeholder_id = self.allocate_placeholder_function(&builtin.name(), &params, &results);
        let _ = self.builtins.insert(builtin, placeholder_id);
        if self.error.is_some() {
            // The code is not used, see `val_type`.
            return placeholder_id;
        }
        let real_id = code_fn(self);
        replace_function_body(&mut self.wasm_module, placeholder_id, real_id);
        placeholder_id
    }

    /// Like `get_function_builtin`, for a function that reads the fields of
    /// the constructor at `index` of `type_`, like its equality, hash and
    /// inspect. Its body is generated by `code_fn` when the program
    /// constructs values of the constructor (see `constructed`), until then
    /// it is unreachable.
    ///
    /// The equality of `T(Int)` in `type T(a) { T(a, List(T(#(a, a)))) }`
    /// reads its list, so it needs the equality of `List(T(#(Int, Int)))`,
    /// which reads `T(#(Int, Int))` only when the program constructs a
    /// `List(T(#(Int, Int)))` that is not empty; otherwise it would need the
    /// equality of every `T(#(…))`. This terminates because the program
    /// constructs values of a finite number of types.
    pub(super) fn get_function_constructor(
        &mut self,
        builtin: BuiltinFunction,
        type_: &Arc<Type>,
        index: usize,
        code_fn: impl FnOnce(&mut Self) -> FunctionId + 'a,
    ) -> FunctionId {
        if self.is_constructed(type_, index) {
            return self.get_function_builtin(builtin, code_fn);
        }
        if let Some(function) = self.builtins.get(&builtin) {
            return *function;
        }
        let (params, results) = self.builtin_type(&builtin);
        let function = self.allocate_placeholder_function(&builtin.name(), &params, &results);
        let _ = self.builtins.insert(builtin, function);
        let key = (qualified_type_name(&self.represent(type_)), index);
        self.pending
            .entry(key)
            .or_default()
            .push((function, Box::new(code_fn)));
        function
    }

    /// Records that the program constructs values of the constructor at
    /// `index` of `type_`, and generates the bodies of its functions, see
    /// `get_function_constructor`.
    pub(super) fn constructed(&mut self, type_: &Arc<Type>, index: usize) {
        let name = qualified_type_name(&self.represent(type_));
        if !self
            .constructed
            .entry(name.clone())
            .or_default()
            .insert(index)
        {
            return;
        }
        for (function, code_fn) in self.pending.remove(&(name, index)).unwrap_or_default() {
            let id = code_fn(self);
            replace_function_body(&mut self.wasm_module, function, id);
        }
    }

    /// Whether the program constructs values of the constructor at `index`
    /// of `type_`.
    fn is_constructed(&self, type_: &Arc<Type>, index: usize) -> bool {
        self.constructed
            .get(&qualified_type_name(&self.represent(type_)))
            .is_some_and(|indexes| indexes.contains(&index))
    }

    pub(super) fn is_struct(&self, type_: &Arc<Type>) -> bool {
        matches!(
            self.custom_type(type_),
            Some((CustomType::Struct { .. }, _))
        )
    }
}

/// A function of `get_function_constructor` and the code of its body.
pub(super) type PendingFunction<'a> = (
    FunctionId,
    Box<dyn FnOnce(&mut Generator<'a>) -> FunctionId + 'a>,
);

/// The label of each field of `constructor`, `None` for a field without one.
pub(super) fn labels(constructor: &TypedRecordConstructor) -> Vec<Option<EcoString>> {
    constructor
        .arguments
        .iter()
        .map(|argument| argument.label.as_ref().map(|(_, label)| label.clone()))
        .collect()
}
