// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The functions that the compiler generates, each one once: the ones that the
//! generated code calls, such as the equality of a type, and the ones that a
//! program declares as an `@external` of the module `"builtins"`.

use super::*;
use strum::{EnumIter, IntoStaticStr};

#[derive(Hash, PartialEq, Eq, Clone, Debug)]
pub(super) enum GeneratedFunction {
    Equal(ValType, TypeKey),
    /// Writes the text of a value to the memory.
    Repr(ValType, TypeKey),
    VariantConstructor(Vec<ValType>, ValType, TypeKey),
    Inspect(ValType, TypeKey),
    InspectHook(ValType, TypeKey),
    Hash(ValType, TypeKey),
    HashInto(ValType, TypeKey),
    /// `hash(T)`, with the `Int` that it gives.
    HashExternal(ValType, ProgramInt, TypeKey),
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
    /// A hook of the table of a boxed value of the host type `T`, with its
    /// params and result.
    JsHook(TableHook, Vec<ValType>, ValType, TypeKey),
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

impl GeneratedFunction {
    pub(super) fn name(&self) -> EcoString {
        match self {
            GeneratedFunction::Equal(_, name) => format!("_equal({name})").into(),
            GeneratedFunction::Repr(_, name) => format!("_repr({name})").into(),
            GeneratedFunction::VariantConstructor(_, _, name) => format!("_create({name})").into(),
            GeneratedFunction::Inspect(_, name) => format!("_inspect({name})").into(),
            GeneratedFunction::InspectHook(_, name) => format!("_inspect_hook({name})").into(),
            GeneratedFunction::Hash(_, name) => format!("_hash({name})").into(),
            GeneratedFunction::HashInto(_, name) => format!("_hash_into({name})").into(),
            GeneratedFunction::HashExternal(_, _, name) => format!("_hash_int({name})").into(),
            GeneratedFunction::StringConcat(_) => "_string_concat".into(),
            GeneratedFunction::HashMix => "_hash_mix".into(),
            GeneratedFunction::FoldI64 => "_fold_i64".into(),
            GeneratedFunction::DynamicCast(_, _, name) => format!("_dynamic_cast({name})").into(),
            GeneratedFunction::DynamicEqual(name) => format!("_dynamic_equal({name})").into(),
            GeneratedFunction::DynamicHash(_, name) => format!("_dynamic_hash({name})").into(),
            GeneratedFunction::DynamicInspect(_, name) => {
                format!("_dynamic_inspect({name})").into()
            }
            GeneratedFunction::DynamicView(_, name) => format!("_dynamic_view({name})").into(),
            GeneratedFunction::ConstructorView(_, _, name) => format!("_view({name})").into(),
            GeneratedFunction::ToJs(_, name) => format!("_to_js({name})").into(),
            GeneratedFunction::FromJs(_, name) => format!("_from_js({name})").into(),
            GeneratedFunction::JsHook(hook, _, _, name) => {
                format!("_js_{}({name})", hook.name()).into()
            }
            GeneratedFunction::JsTrampoline(_, _, name) => format!("_js_trampoline({name})").into(),
            GeneratedFunction::JsCall(_, _, name) => format!("_js_call({name})").into(),
            GeneratedFunction::FailureCatch(_, _, name) => format!("failure_catch({name})").into(),
            GeneratedFunction::StackOverflowTry(_, _, name) => {
                format!("stack_overflow_try({name})").into()
            }
            GeneratedFunction::Array {
                function, element, ..
            } => format!("{}({element})", function.name()).into(),
        }
    }
}

/// A builtin that a Gleam program declares as an `@external`, named as the
/// external function.
#[derive(Hash, PartialEq, Eq, Clone, Copy, Debug, EnumIter, IntoStaticStr)]
pub(super) enum CompilerBuiltin {
    #[strum(serialize = "i32_to_int")]
    I32ToInt,
    #[strum(serialize = "int_to_i32")]
    IntToI32,
    #[strum(serialize = "i64_to_int")]
    I64ToInt,
    #[strum(serialize = "int_to_i64")]
    IntToI64,
    /// The machine `Int` to the one of the program and back, see `ints`.
    #[strum(serialize = "int_to_integer")]
    IntToInteger,
    #[strum(serialize = "integer_to_int")]
    IntegerToInt,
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
    #[strum(serialize = "int_popcount")]
    IntPopcount,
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
    #[strum(serialize = "integer_to_f64")]
    IntegerToF64,
    #[strum(serialize = "integer_from_f64")]
    IntegerFromF64,
    #[strum(serialize = "integer_is_small")]
    IntegerIsSmall,
    #[strum(serialize = "integer_small")]
    IntegerSmall,
    #[strum(serialize = "integer_big")]
    IntegerBig,
    #[strum(serialize = "integer_from_big")]
    IntegerFromBig,
    #[strum(serialize = "integer_checked")]
    IntegerChecked,
    #[strum(serialize = "integer_too_large")]
    IntegerTooLarge,
    #[strum(serialize = "digits_new")]
    DigitsNew,
    #[strum(serialize = "digits_size")]
    DigitsSize,
    #[strum(serialize = "digits_get")]
    DigitsGet,
    #[strum(serialize = "digits_set")]
    DigitsSet,
    #[strum(serialize = "digits_copy")]
    DigitsCopy,
    #[strum(serialize = "int_divide_unsigned")]
    IntDivideUnsigned,
    #[strum(serialize = "int_less_than_unsigned")]
    IntLessThanUnsigned,
    #[strum(serialize = "int_shift_right_unsigned")]
    IntShiftRightUnsigned,
    #[strum(serialize = "int_leading_zeros")]
    IntLeadingZeros,
    #[strum(serialize = "interrupt_count")]
    InterruptCount,
    #[strum(serialize = "global_get")]
    GlobalGet,
    #[strum(serialize = "global_set")]
    GlobalSet,
}

impl CompilerBuiltin {
    pub(super) fn name(self) -> &'static str {
        self.into()
    }

    /// Whether the builtin is an operation of `Int`, whose result depends on
    /// its width. The one of a program is of its `Int`, and not an adapter to
    /// the machine one.
    pub(super) fn is_of_int(self) -> bool {
        matches!(
            self,
            CompilerBuiltin::IntBitwiseAnd
                | CompilerBuiltin::IntBitwiseOr
                | CompilerBuiltin::IntBitwiseExclusiveOr
                | CompilerBuiltin::IntBitwiseShiftLeft
                | CompilerBuiltin::IntBitwiseShiftRight
                | CompilerBuiltin::IntToFloat
                | CompilerBuiltin::IntPopcount
                | CompilerBuiltin::FloatTruncate
                | CompilerBuiltin::FloatRound
        )
    }

    /// Whether only the runtime can declare the builtin.
    pub(super) fn is_of_runtime(self) -> bool {
        matches!(
            self,
            CompilerBuiltin::IntToInteger
                | CompilerBuiltin::IntegerToInt
                | CompilerBuiltin::IntegerToF64
                | CompilerBuiltin::IntegerFromF64
                | CompilerBuiltin::IntegerIsSmall
                | CompilerBuiltin::IntegerSmall
                | CompilerBuiltin::IntegerBig
                | CompilerBuiltin::IntegerFromBig
                | CompilerBuiltin::IntegerChecked
                | CompilerBuiltin::IntegerTooLarge
                | CompilerBuiltin::DigitsNew
                | CompilerBuiltin::DigitsSize
                | CompilerBuiltin::DigitsGet
                | CompilerBuiltin::DigitsSet
                | CompilerBuiltin::DigitsCopy
                | CompilerBuiltin::IntDivideUnsigned
                | CompilerBuiltin::IntLessThanUnsigned
                | CompilerBuiltin::IntShiftRightUnsigned
                | CompilerBuiltin::IntLeadingZeros
                | CompilerBuiltin::InterruptCount
        )
    }

    /// Whether the param at `index`, an `Int`, takes the low bits of an `Int`
    /// of any size, and not the nearest one that fits.
    pub(super) fn takes_low_bits(self, index: usize) -> bool {
        let is_shift = matches!(
            self,
            CompilerBuiltin::I32ShiftLeft
                | CompilerBuiltin::I32ShiftRight
                | CompilerBuiltin::I32ShiftRightUnsigned
                | CompilerBuiltin::I64ShiftLeft
                | CompilerBuiltin::I64ShiftRight
                | CompilerBuiltin::I64ShiftRightUnsigned
        );
        let is_conversion = matches!(self, CompilerBuiltin::IntToI32 | CompilerBuiltin::IntToI64);
        is_conversion || (is_shift && index == 1)
    }

    /// The type of the params and of the result.
    pub(super) fn type_(self) -> (Vec<BuiltinType>, BuiltinType) {
        use CompilerBuiltin as B;
        use WasmExternal as W;
        use WasmNumber as N;
        use type_::{bit_array, bool, float, int, list, nil, string, utf_codepoint};
        let ext = BuiltinType::External;
        let number = |number| ext(W::Number(number));
        let (params, result) = match self {
            B::I32ToInt => return (vec![number(N::I32)], int().into()),
            B::IntToI32 => return (vec![int().into()], number(N::I32)),
            B::I64ToInt => return (vec![number(N::I64)], int().into()),
            B::IntToI64 => return (vec![int().into()], number(N::I64)),
            B::IntToInteger => return (vec![int().into()], BuiltinType::Integer),
            B::IntegerToInt => return (vec![BuiltinType::Integer], int().into()),
            B::IntegerToF64 => return (vec![BuiltinType::Integer], number(N::F64)),
            B::IntegerFromF64 => return (vec![number(N::F64)], BuiltinType::Integer),
            B::IntegerIsSmall => return (vec![BuiltinType::Integer], bool().into()),
            B::IntegerSmall => return (vec![BuiltinType::Integer], int().into()),
            B::IntegerBig => return (vec![BuiltinType::Integer], big_type().into()),
            B::IntegerFromBig => return (vec![big_type().into()], BuiltinType::Integer),
            B::IntegerChecked => return (vec![BuiltinType::Integer], ext(W::CheckedInteger)),
            B::IntegerTooLarge => return (vec![], ext(W::CheckedInteger)),
            B::DigitsNew => return (vec![int().into()], ext(W::Digits)),
            B::InterruptCount => return (vec![int().into()], nil().into()),
            B::DigitsSize => return (vec![ext(W::Digits)], int().into()),
            B::DigitsGet => return (vec![ext(W::Digits), int().into()], int().into()),
            B::DigitsSet => {
                let params = vec![ext(W::Digits), int().into(), int().into()];
                return (params, nil().into());
            }
            B::DigitsCopy => {
                let params = vec![
                    ext(W::Digits),
                    int().into(),
                    ext(W::Digits),
                    int().into(),
                    int().into(),
                ];
                return (params, nil().into());
            }
            B::IntDivideUnsigned | B::IntShiftRightUnsigned => (vec![int(), int()], int()),
            B::IntLessThanUnsigned => (vec![int(), int()], bool()),
            B::IntLeadingZeros => (vec![int()], int()),
            B::F32ToFloat => return (vec![number(N::F32)], float().into()),
            B::FloatToF32 => return (vec![float().into()], number(N::F32)),
            B::F64ToFloat => return (vec![number(N::F64)], float().into()),
            B::FloatToF64 => return (vec![float().into()], number(N::F64)),
            B::I32Add | B::I32Sub | B::I32Mul | B::I32And | B::I32Or | B::I32Xor => {
                return (vec![number(N::I32), number(N::I32)], number(N::I32));
            }
            B::I32ShiftLeft | B::I32ShiftRight | B::I32ShiftRightUnsigned => {
                return (vec![number(N::I32), int().into()], number(N::I32));
            }
            B::I64Add | B::I64Sub | B::I64Mul | B::I64And | B::I64Or | B::I64Xor => {
                return (vec![number(N::I64), number(N::I64)], number(N::I64));
            }
            B::I64ShiftLeft | B::I64ShiftRight | B::I64ShiftRightUnsigned => {
                return (vec![number(N::I64), int().into()], number(N::I64));
            }
            B::StringToMemory => {
                return (vec![string().into(), number(N::I32)], number(N::I32));
            }
            B::MemoryToString => return (vec![number(N::I32), number(N::I32)], string().into()),
            B::MemoryLoadU32 => return (vec![number(N::I32)], number(N::I32)),
            B::MemoryLoadI64 => return (vec![number(N::I32)], number(N::I64)),
            B::MemoryStoreU32 => return (vec![number(N::I32), number(N::I32)], nil().into()),
            B::MemoryStoreI64 => return (vec![number(N::I32), number(N::I64)], nil().into()),
            B::IntBitwiseAnd
            | B::IntBitwiseOr
            | B::IntBitwiseExclusiveOr
            | B::IntBitwiseShiftLeft
            | B::IntBitwiseShiftRight => (vec![int(), int()], int()),
            B::IntToFloat => (vec![int()], float()),
            B::IntPopcount => (vec![int()], int()),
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
            B::BytesNew => return (vec![int().into()], ext(W::Words)),
            B::BytesSize => return (vec![ext(W::Words)], int().into()),
            B::BytesGet => return (vec![ext(W::Words), int().into()], int().into()),
            B::BytesSet => {
                return (
                    vec![ext(W::Words), int().into(), int().into()],
                    nil().into(),
                );
            }
            B::BytesIsUtf8 => {
                return (
                    vec![ext(W::Words), int().into(), int().into()],
                    bool().into(),
                );
            }
            B::BitsCopy => {
                let params = vec![
                    ext(W::Words),
                    int().into(),
                    ext(W::Words),
                    int().into(),
                    int().into(),
                ];
                return (params, nil().into());
            }
            B::BytesWriteString => {
                return (
                    vec![ext(W::Words), int().into(), string().into()],
                    nil().into(),
                );
            }
            B::BytesToMemory => {
                let params = vec![ext(W::Words), int().into(), int().into(), number(N::I32)];
                return (params, nil().into());
            }
            B::BytesFromMemory => return (vec![number(N::I32), int().into()], ext(W::Words)),
            B::StringToBits => (vec![string()], bit_array()),
            B::BytesToString => {
                return (
                    vec![ext(W::Words), int().into(), int().into()],
                    string().into(),
                );
            }
            B::Float64Byte | B::Float32Byte => (vec![float(), int()], int()),
            B::Float64FromBits => (vec![int(), int()], float()),
            B::Float32FromBits => (vec![int()], float()),
            B::CellNew => return (vec![int().into()], ext(W::Cell)),
            B::CellGet => return (vec![ext(W::Cell)], int().into()),
            B::CellSet => return (vec![ext(W::Cell), int().into()], nil().into()),
            B::GlobalGet => (vec![], dynamic_type()),
            B::GlobalSet => (vec![dynamic_type()], nil()),
        };
        (params.into_iter().map(Into::into).collect(), result.into())
    }
}

/// A param or the result of a `CompilerBuiltin`: a Gleam type, or
/// an external type whose values are wasm values.
#[derive(Debug)]
pub(super) enum BuiltinType {
    /// An `Int` is the one of the builtin, see `function_builtin_of`.
    Gleam(Arc<Type>),
    /// The `Integer` of the runtime, the `Int` of the program.
    Integer,
    External(WasmExternal),
}

impl BuiltinType {
    pub(super) fn is_int(&self) -> bool {
        match self {
            BuiltinType::Gleam(type_) => type_.is_int(),
            BuiltinType::Integer | BuiltinType::External(_) => false,
        }
    }
}

impl From<Arc<Type>> for BuiltinType {
    fn from(type_: Arc<Type>) -> Self {
        BuiltinType::Gleam(type_)
    }
}

/// The functions that the compiler wrote for the program.
#[derive(Default)]
pub(super) struct Builtins {
    generated: HashMap<GeneratedFunction, FunctionId>,
    compiler: HashMap<(CompilerBuiltin, MachineInt), FunctionId>,
    /// The builtin of each function of `compiler`, and its `Int`.
    compiler_of: HashMap<FunctionId, (CompilerBuiltin, MachineInt)>,
}

impl Builtins {
    pub(super) fn get(&self, generated: &GeneratedFunction) -> Option<FunctionId> {
        self.generated.get(generated).copied()
    }

    /// The builtin whose function is `id`, and its `Int`, when an external function of the
    /// program is bound to it.
    pub(super) fn compiler_of(&self, id: FunctionId) -> Option<(CompilerBuiltin, MachineInt)> {
        self.compiler_of.get(&id).copied()
    }
}

impl<'a> Generator<'a> {
    /// A function on values of `never_type`, which do not exist.
    pub(super) fn code_never(&mut self, params: &[ValType], results: &[ValType]) -> FunctionId {
        let params = self.wasm_locals(params);
        let mut function = Function::new(self, "_never", &params, results);
        let _ = function.extend_instructions(self).unreachable();
        function.finish(self)
    }

    pub(super) fn function_generated(
        &mut self,
        generated: GeneratedFunction,
        code_fn: impl FnOnce(&mut Self) -> FunctionId,
    ) -> FunctionId {
        if let Some(id) = self.builtins.get(&generated) {
            return id;
        }
        let function = self.generated_placeholder(generated);
        if self.error.is_some() {
            // The code is not used, see `val_type`.
            return function;
        }
        let code = code_fn(self);
        replace_function_body(&mut self.wasm_module, function, code);
        function
    }

    /// Adds the function `generated`, still without its code, so recursive
    /// references can find it. `replace_function_body` gives it the code.
    pub(super) fn generated_placeholder(&mut self, generated: GeneratedFunction) -> FunctionId {
        let (params, results) = self.generated_type(&generated);
        let function = self.allocate_placeholder_function(&generated.name(), &params, &results);
        let _ = self.builtins.generated.insert(generated, function);
        function
    }

    /// The wasm type of a param or of the result of a builtin of the `Int`
    /// `int`.
    pub(super) fn builtin_val_type(&mut self, type_: &BuiltinType, int: ProgramInt) -> ValType {
        match type_ {
            BuiltinType::Gleam(type_) if type_.is_int() => int.val_type(),
            BuiltinType::Integer => self.base.program_int.val_type(),
            BuiltinType::Gleam(type_) => self.val_type(type_),
            BuiltinType::External(external) => self.wasm_external_val_type(*external),
        }
    }

    fn generated_type(&self, function: &GeneratedFunction) -> (Vec<ValType>, Vec<ValType>) {
        match function {
            GeneratedFunction::Equal(val_type, _) => {
                (vec![*val_type, *val_type], vec![BOOL_VALTYPE])
            }
            GeneratedFunction::Repr(val_type, _) => {
                (vec![*val_type, ValType::I32], vec![ValType::I32])
            }
            GeneratedFunction::VariantConstructor(params, return_, _) => {
                (params.clone(), vec![*return_])
            }
            GeneratedFunction::Inspect(val_type, _)
            | GeneratedFunction::InspectHook(val_type, _) => {
                (vec![*val_type], vec![self.base.string.val_type()])
            }
            GeneratedFunction::Hash(val_type, _) => (vec![*val_type], vec![ValType::I32]),
            GeneratedFunction::HashInto(val_type, _) => {
                (vec![*val_type, ValType::I32], vec![ValType::I32])
            }
            GeneratedFunction::HashExternal(val_type, int, _) => {
                (vec![*val_type], vec![int.val_type()])
            }
            GeneratedFunction::StringConcat(string) => (vec![*string, *string], vec![*string]),
            GeneratedFunction::HashMix => (vec![ValType::I32], vec![ValType::I32]),
            GeneratedFunction::FoldI64 => (vec![ValType::I64], vec![ValType::I32]),
            GeneratedFunction::DynamicCast(val_type, dynamic, _) => {
                (vec![*val_type], vec![*dynamic])
            }
            GeneratedFunction::DynamicEqual(_) => (vec![ANYREF, ANYREF], vec![BOOL_VALTYPE]),
            GeneratedFunction::DynamicHash(int, _) => (vec![ANYREF], vec![*int]),
            GeneratedFunction::DynamicInspect(string, _) => (vec![ANYREF], vec![*string]),
            GeneratedFunction::DynamicView(reflection, _) => (vec![ANYREF], vec![*reflection]),
            GeneratedFunction::ConstructorView(value, reflection, _) => {
                (vec![*value], vec![*reflection])
            }
            GeneratedFunction::ToJs(val_type, _) => (vec![*val_type], vec![EXTERNREF]),
            GeneratedFunction::FromJs(val_type, _) => (vec![EXTERNREF], vec![*val_type]),
            GeneratedFunction::JsHook(_, params, result, _)
            | GeneratedFunction::JsTrampoline(params, result, _)
            | GeneratedFunction::JsCall(params, result, _) => (params.clone(), vec![*result]),
            GeneratedFunction::FailureCatch(run, result, _)
            | GeneratedFunction::StackOverflowTry(run, result, _) => (vec![*run], vec![*result]),
            GeneratedFunction::Array { params, result, .. } => (params.clone(), vec![*result]),
        }
    }

    /// The function of `builtin` for the machine `Int`.
    pub(super) fn function_compiler_builtin(&mut self, builtin: CompilerBuiltin) -> FunctionId {
        self.function_builtin_of(builtin, self.base.int)
    }

    /// The function of `builtin` for the `Int` `int`, which is the machine one
    /// unless `builtin` is an operation of `Int`, see `is_of_int`.
    pub(super) fn function_builtin_of(
        &mut self,
        builtin: CompilerBuiltin,
        int: MachineInt,
    ) -> FunctionId {
        if let Some(id) = self.builtins.compiler.get(&(builtin, int)) {
            return *id;
        }

        let id = match builtin {
            CompilerBuiltin::StringToMemory => self.code_string_to_memory(),
            CompilerBuiltin::MemoryToString => self.code_memory_to_string(),
            CompilerBuiltin::IntBitwiseShiftLeft => self.code_int_shift(Shift::Left, int),
            CompilerBuiltin::IntBitwiseShiftRight => self.code_int_shift(Shift::Right, int),
            CompilerBuiltin::FloatRound => self.code_float_round(int),
            CompilerBuiltin::StringCodeunitSlice => self.code_string_codeunit_slice(),
            CompilerBuiltin::StringCodeunitAt => self.code_string_codeunit_at(),
            CompilerBuiltin::StringCodepointAt => self.code_string_codepoint_at(),
            CompilerBuiltin::StringCodepointStart => self.code_string_codepoint_start(),
            CompilerBuiltin::StringCodepointSize => self.code_string_codepoint_size(),
            CompilerBuiltin::StringFind => self.code_string_find(),
            CompilerBuiltin::StringStartsWith => self.code_string_starts_with(),
            CompilerBuiltin::StringEndsWith => self.code_string_ends_with(),
            CompilerBuiltin::StringLessThan => self.code_string_less_than(),
            CompilerBuiltin::StringJoin => self.code_string_join(),
            CompilerBuiltin::StringToBits => self.code_string_to_bits(),
            CompilerBuiltin::BytesGet => self.code_bytes_get(),
            CompilerBuiltin::BytesSet => self.code_bytes_set(),
            CompilerBuiltin::BitsCopy => self.code_bits_copy(),
            CompilerBuiltin::BytesToString => self.code_bytes_to_string(),
            CompilerBuiltin::BytesIsUtf8 => self.code_bytes_is_utf8(),
            CompilerBuiltin::BytesWriteString => self.code_bytes_write_string(),
            CompilerBuiltin::BytesToMemory => self.code_bytes_to_memory(),
            CompilerBuiltin::BytesFromMemory => self.code_bytes_from_memory(),
            CompilerBuiltin::GlobalGet => self.code_global_get(),
            CompilerBuiltin::GlobalSet => self.code_global_set(),
            CompilerBuiltin::IntegerBig => self.code_integer_big(),
            CompilerBuiltin::InterruptCount => self.code_interrupt_count(),
            CompilerBuiltin::IntToInteger if self.base.program_int == ProgramInt::Big => {
                self.function_integer_from_machine()
            }
            CompilerBuiltin::IntegerToInt if self.base.program_int == ProgramInt::Big => {
                self.function_integer_saturated()
            }
            CompilerBuiltin::IntegerToF64 if self.base.program_int == ProgramInt::Big => {
                self.function_integer_to_float(WasmFloat::F64)
            }
            CompilerBuiltin::IntegerFromF64 if self.base.program_int == ProgramInt::Big => {
                self.function_integer_from_f64()
            }
            CompilerBuiltin::StringByteSize
            | CompilerBuiltin::StringCodeunitSize
            | CompilerBuiltin::I32ToInt
            | CompilerBuiltin::IntToI32
            | CompilerBuiltin::I64ToInt
            | CompilerBuiltin::IntToI64
            | CompilerBuiltin::IntToInteger
            | CompilerBuiltin::IntegerToInt
            | CompilerBuiltin::IntegerToF64
            | CompilerBuiltin::IntegerFromF64
            | CompilerBuiltin::IntegerIsSmall
            | CompilerBuiltin::IntegerSmall
            | CompilerBuiltin::IntegerFromBig
            | CompilerBuiltin::IntegerChecked
            | CompilerBuiltin::IntegerTooLarge
            | CompilerBuiltin::DigitsNew
            | CompilerBuiltin::DigitsSize
            | CompilerBuiltin::DigitsGet
            | CompilerBuiltin::DigitsSet
            | CompilerBuiltin::DigitsCopy
            | CompilerBuiltin::IntDivideUnsigned
            | CompilerBuiltin::IntLessThanUnsigned
            | CompilerBuiltin::IntShiftRightUnsigned
            | CompilerBuiltin::IntLeadingZeros
            | CompilerBuiltin::F32ToFloat
            | CompilerBuiltin::FloatToF32
            | CompilerBuiltin::F64ToFloat
            | CompilerBuiltin::FloatToF64
            | CompilerBuiltin::I32Add
            | CompilerBuiltin::I32Sub
            | CompilerBuiltin::I32Mul
            | CompilerBuiltin::I32And
            | CompilerBuiltin::I32Or
            | CompilerBuiltin::I32Xor
            | CompilerBuiltin::I32ShiftLeft
            | CompilerBuiltin::I32ShiftRight
            | CompilerBuiltin::I32ShiftRightUnsigned
            | CompilerBuiltin::I64Add
            | CompilerBuiltin::I64Sub
            | CompilerBuiltin::I64Mul
            | CompilerBuiltin::I64And
            | CompilerBuiltin::I64Or
            | CompilerBuiltin::I64Xor
            | CompilerBuiltin::I64ShiftLeft
            | CompilerBuiltin::I64ShiftRight
            | CompilerBuiltin::I64ShiftRightUnsigned
            | CompilerBuiltin::IntBitwiseAnd
            | CompilerBuiltin::IntBitwiseOr
            | CompilerBuiltin::IntBitwiseExclusiveOr
            | CompilerBuiltin::IntToFloat
            | CompilerBuiltin::IntPopcount
            | CompilerBuiltin::FloatFloor
            | CompilerBuiltin::FloatCeiling
            | CompilerBuiltin::FloatTruncate
            | CompilerBuiltin::FloatSquareRoot
            | CompilerBuiltin::UtfCodepointToInt
            | CompilerBuiltin::UnsafeIntToUtfCodepoint
            | CompilerBuiltin::BytesNew
            | CompilerBuiltin::BytesSize
            | CompilerBuiltin::Float64Byte
            | CompilerBuiltin::Float32Byte
            | CompilerBuiltin::Float64FromBits
            | CompilerBuiltin::Float32FromBits
            | CompilerBuiltin::CellNew
            | CompilerBuiltin::CellGet
            | CompilerBuiltin::CellSet
            | CompilerBuiltin::MemoryLoadU32
            | CompilerBuiltin::MemoryLoadI64
            | CompilerBuiltin::MemoryStoreU32
            | CompilerBuiltin::MemoryStoreI64 => self.code_builtin_inline(builtin, int),
        };
        self.wasm_module.funcs.get_mut(id).name = Some(builtin.name().to_string());
        let _ = self.builtins.compiler.insert((builtin, int), id);
        let _ = self.builtins.compiler_of.insert(id, (builtin, int));
        id
    }
}
