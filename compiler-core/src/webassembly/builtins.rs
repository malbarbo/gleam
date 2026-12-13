// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions that the compiler generates, each one once: the ones that the
//! generated code calls, such as the equality of a type, and the ones that a
//! program declares as an `@external` of the module `"builtins"`.

use super::*;
use strum::{EnumIter, IntoStaticStr};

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

/// The functions of the builtins that the module has.
#[derive(Default)]
pub(super) struct Builtins {
    functions: HashMap<BuiltinFunction, FunctionId>,
    external: HashMap<BuiltinFunctionExternal, FunctionId>,
    /// The builtin of each function of `external`.
    external_of: HashMap<FunctionId, BuiltinFunctionExternal>,
}

impl Builtins {
    pub(super) fn get(&self, builtin: &BuiltinFunction) -> Option<FunctionId> {
        self.functions.get(builtin).copied()
    }

    /// The builtin whose function is `id`, when an external function of the
    /// program is bound to it.
    pub(super) fn external_of(&self, id: FunctionId) -> Option<BuiltinFunctionExternal> {
        self.external_of.get(&id).copied()
    }
}

impl<'a> Generator<'a> {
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

    pub(super) fn get_function_builtin(
        &mut self,
        builtin: BuiltinFunction,
        code_fn: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        if let Some(id) = self.builtins.get(&builtin) {
            return id;
        }
        let function = self.builtin_placeholder(builtin);
        if self.error.is_some() {
            // The code is not used, see `val_type`.
            return function;
        }
        let code = code_fn(self);
        replace_function_body(&mut self.wasm_module, function, code);
        function
    }

    /// Adds the function of `builtin`, still without its code, so recursive
    /// references can find it. `replace_function_body` gives it the code.
    pub(super) fn builtin_placeholder(&mut self, builtin: BuiltinFunction) -> FunctionId {
        let (params, results) = self.builtin_type(&builtin);
        let function = self.allocate_placeholder_function(&builtin.name(), &params, &results);
        let _ = self.builtins.functions.insert(builtin, function);
        function
    }

    /// The wasm type of a param or of the result of a builtin.
    pub(super) fn builtin_val_type(&mut self, type_: &BuiltinType) -> ValType {
        match type_ {
            BuiltinType::Gleam(type_) => self.val_type(type_),
            BuiltinType::External(name) => {
                let (val_type, _) = self.wasm_external(name).expect("a wasm external type");
                val_type
            }
        }
    }

    pub(super) fn builtin_type(&self, function: &BuiltinFunction) -> (Vec<ValType>, Vec<ValType>) {
        match function {
            BuiltinFunction::Equal(val_type, _) => (vec![*val_type, *val_type], vec![BOOL_VALTYPE]),
            BuiltinFunction::IntRepr(val_type)
            | BuiltinFunction::FloatRepr(val_type)
            | BuiltinFunction::StringRepr(val_type)
            | BuiltinFunction::ListRepr(val_type, _)
            | BuiltinFunction::TupleRepr(val_type, _)
            | BuiltinFunction::FunctionRepr(val_type, _)
            | BuiltinFunction::CustomTypeRepr(val_type, _) => {
                (vec![*val_type, ValType::I32], vec![ValType::I32])
            }
            BuiltinFunction::UtfCodepointRepr => {
                (vec![ValType::I32, ValType::I32], vec![ValType::I32])
            }
            BuiltinFunction::VariantConstructor(params, return_, _) => {
                (params.clone(), vec![*return_])
            }
            BuiltinFunction::Inspect(val_type, _) | BuiltinFunction::InspectHook(val_type, _) => {
                (vec![*val_type], vec![self.repr.string.val_type()])
            }
            BuiltinFunction::Hash(val_type, _) => (vec![*val_type], vec![ValType::I32]),
            BuiltinFunction::HashInto(val_type, _) => {
                (vec![*val_type, ValType::I32], vec![ValType::I32])
            }
            BuiltinFunction::HashExternal(val_type, _) => {
                (vec![*val_type], vec![self.repr.int.val_type()])
            }
            BuiltinFunction::StringConcat(string) => (vec![*string, *string], vec![*string]),
            BuiltinFunction::HashMix => (vec![ValType::I32], vec![ValType::I32]),
            BuiltinFunction::FoldI64 => (vec![ValType::I64], vec![ValType::I32]),
            BuiltinFunction::DynamicCast(val_type, dynamic, _) => (vec![*val_type], vec![*dynamic]),
            BuiltinFunction::DynamicEqual(_) => (vec![ANYREF, ANYREF], vec![BOOL_VALTYPE]),
            BuiltinFunction::DynamicHash(int, _) => (vec![ANYREF], vec![*int]),
            BuiltinFunction::DynamicInspect(string, _) => (vec![ANYREF], vec![*string]),
            BuiltinFunction::DynamicView(reflection, _) => (vec![ANYREF], vec![*reflection]),
            BuiltinFunction::ConstructorView(value, reflection, _) => {
                (vec![*value], vec![*reflection])
            }
            BuiltinFunction::ToJs(val_type, _) => (vec![*val_type], vec![EXTERNREF]),
            BuiltinFunction::FromJs(val_type, _) => (vec![EXTERNREF], vec![*val_type]),
            BuiltinFunction::JsFields(fields, _) => (vec![ANYREF], vec![*fields]),
            BuiltinFunction::JsTrampoline(params, result, _)
            | BuiltinFunction::JsCall(params, result, _) => (params.clone(), vec![*result]),
            BuiltinFunction::FailureCatch(run, result, _)
            | BuiltinFunction::StackOverflowTry(run, result, _) => (vec![*run], vec![*result]),
            BuiltinFunction::Array { params, result, .. } => (params.clone(), vec![*result]),
        }
    }

    pub(super) fn get_function_builtin_external(
        &mut self,
        builtin: BuiltinFunctionExternal,
    ) -> FunctionId {
        if let Some(id) = self.builtins.external.get(&builtin) {
            return *id;
        }

        let index = match builtin {
            BuiltinFunctionExternal::StringToMemory => self.code_string_to_memory(),
            BuiltinFunctionExternal::MemoryToString => self.code_memory_to_string(),
            BuiltinFunctionExternal::IntBitwiseShiftLeft => self.code_int_shift(true),
            BuiltinFunctionExternal::IntBitwiseShiftRight => self.code_int_shift(false),
            BuiltinFunctionExternal::FloatRound => self.code_float_round(),
            BuiltinFunctionExternal::StringCodeunitSlice => self.code_string_codeunit_slice(),
            BuiltinFunctionExternal::StringCodeunitAt => self.code_string_codeunit_at(),
            BuiltinFunctionExternal::StringCodepointAt => self.code_string_codepoint_at(),
            BuiltinFunctionExternal::StringCodepointStart => self.code_string_codepoint_start(),
            BuiltinFunctionExternal::StringCodepointSize => self.code_string_codepoint_size(),
            BuiltinFunctionExternal::StringFind => self.code_string_find(),
            BuiltinFunctionExternal::StringStartsWith => self.code_string_starts_with(),
            BuiltinFunctionExternal::StringEndsWith => self.code_string_ends_with(),
            BuiltinFunctionExternal::StringLessThan => self.code_string_less_than(),
            BuiltinFunctionExternal::StringJoin => self.code_string_join(),
            BuiltinFunctionExternal::StringToBits => self.code_string_to_bits(),
            BuiltinFunctionExternal::BytesGet => self.code_bytes_get(),
            BuiltinFunctionExternal::BytesSet => self.code_bytes_set(),
            BuiltinFunctionExternal::BitsCopy => self.code_bits_copy(),
            BuiltinFunctionExternal::BytesToString => self.code_bytes_to_string(),
            BuiltinFunctionExternal::BytesIsUtf8 => self.code_bytes_is_utf8(),
            BuiltinFunctionExternal::BytesWriteString => self.code_bytes_write_string(),
            BuiltinFunctionExternal::BytesToMemory => self.code_bytes_to_memory(),
            BuiltinFunctionExternal::BytesFromMemory => self.code_bytes_from_memory(),
            BuiltinFunctionExternal::GlobalGet => self.code_global_get(),
            BuiltinFunctionExternal::GlobalSet => self.code_global_set(),
            BuiltinFunctionExternal::StringByteSize
            | BuiltinFunctionExternal::StringCodeunitSize
            | BuiltinFunctionExternal::I32ToInt
            | BuiltinFunctionExternal::IntToI32
            | BuiltinFunctionExternal::I64ToInt
            | BuiltinFunctionExternal::IntToI64
            | BuiltinFunctionExternal::F32ToFloat
            | BuiltinFunctionExternal::FloatToF32
            | BuiltinFunctionExternal::F64ToFloat
            | BuiltinFunctionExternal::FloatToF64
            | BuiltinFunctionExternal::I32Add
            | BuiltinFunctionExternal::I32Sub
            | BuiltinFunctionExternal::I32Mul
            | BuiltinFunctionExternal::I32And
            | BuiltinFunctionExternal::I32Or
            | BuiltinFunctionExternal::I32Xor
            | BuiltinFunctionExternal::I32ShiftLeft
            | BuiltinFunctionExternal::I32ShiftRight
            | BuiltinFunctionExternal::I32ShiftRightUnsigned
            | BuiltinFunctionExternal::I64Add
            | BuiltinFunctionExternal::I64Sub
            | BuiltinFunctionExternal::I64Mul
            | BuiltinFunctionExternal::I64And
            | BuiltinFunctionExternal::I64Or
            | BuiltinFunctionExternal::I64Xor
            | BuiltinFunctionExternal::I64ShiftLeft
            | BuiltinFunctionExternal::I64ShiftRight
            | BuiltinFunctionExternal::I64ShiftRightUnsigned
            | BuiltinFunctionExternal::IntBitwiseAnd
            | BuiltinFunctionExternal::IntBitwiseOr
            | BuiltinFunctionExternal::IntBitwiseExclusiveOr
            | BuiltinFunctionExternal::IntToFloat
            | BuiltinFunctionExternal::FloatFloor
            | BuiltinFunctionExternal::FloatCeiling
            | BuiltinFunctionExternal::FloatTruncate
            | BuiltinFunctionExternal::FloatSquareRoot
            | BuiltinFunctionExternal::UtfCodepointToInt
            | BuiltinFunctionExternal::UnsafeIntToUtfCodepoint
            | BuiltinFunctionExternal::BytesNew
            | BuiltinFunctionExternal::BytesSize
            | BuiltinFunctionExternal::Float64Byte
            | BuiltinFunctionExternal::Float32Byte
            | BuiltinFunctionExternal::Float64FromBits
            | BuiltinFunctionExternal::Float32FromBits
            | BuiltinFunctionExternal::CellNew
            | BuiltinFunctionExternal::CellGet
            | BuiltinFunctionExternal::CellSet
            | BuiltinFunctionExternal::MemoryLoadU32
            | BuiltinFunctionExternal::MemoryLoadI64
            | BuiltinFunctionExternal::MemoryStoreU32
            | BuiltinFunctionExternal::MemoryStoreI64 => self.code_builtin_inline(builtin),
        };
        self.wasm_module.funcs.get_mut(index).name = Some(builtin.name().to_string());
        let _ = self.builtins.external.insert(builtin, index);
        let _ = self.builtins.external_of.insert(index, builtin);
        index
    }
}
