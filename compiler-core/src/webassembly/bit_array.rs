// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Bit arrays. The `BitArray` of the prelude is the type `Bits` of the
//! runtime module `builtins/bit_array`, which also has their functions. Here
//! is how a bit array expression is created: one whose segments are literals
//! is computed when compiling, and created once by the start function, and
//! any other one writes its segments with the functions of the runtime. The
//! patterns are in `bit_array_patterns`.

use super::*;
use crate::ast::{BitArraySegment, Endianness};
use crate::strings::{string_to_utf16_bytes, string_to_utf32_bytes};
use num_traits::ToPrimitive;

/// The largest literal integer segment whose bits are computed when
/// compiling: in an expression, they are part of the literal bits, and in a
/// pattern, they are compared with the bits of the other literals, instead
/// of with its value.
pub(super) const MAX_LITERAL_INT_SIZE: u64 = 1 << 16;

/// The bits of a literal bit array, from the most significant bit of the first byte.
#[derive(Clone, Default, PartialEq, Eq, Hash)]
pub(super) struct LiteralBits {
    /// The bytes, whose bits after `size` are zero.
    bytes: Vec<u8>,
    size: u64,
}

impl LiteralBits {
    pub(super) fn size(&self) -> u64 {
        self.size
    }

    fn push_bit(&mut self, bit: bool) {
        if self.size.is_multiple_of(8) {
            self.bytes.push(0);
        }
        if bit && let Some(last) = self.bytes.last_mut() {
            *last |= 0x80 >> (self.size % 8);
        }
        self.size += 1;
    }

    fn bit(&self, index: u64) -> bool {
        self.bytes
            .get((index / 8) as usize)
            .is_some_and(|byte| byte & (0x80 >> (index % 8)) != 0)
    }

    /// Pushes the `count` bits of `value` from bit `from`, the most
    /// significant first.
    fn push_value_bits(&mut self, value: &BigInt, from: u64, count: u64) {
        for index in (from..from + count).rev() {
            self.push_bit(value.bit(index));
        }
    }

    /// Pushes `value` in `size` bits, in two's complement. A little endian
    /// value has its bytes from the least significant, and then the bits that
    /// are left.
    fn push_int(&mut self, value: &BigInt, size: u64, endianness: Endianness) {
        if endianness.is_big() {
            self.push_value_bits(value, 0, size);
        } else {
            let whole = size / 8;
            for byte in 0..whole {
                self.push_value_bits(value, byte * 8, 8);
            }
            self.push_value_bits(value, whole * 8, size % 8);
        }
    }

    /// Pushes `segment` when it is a literal, and returns whether it is.
    pub(super) fn push_literal<V: Literal>(
        &mut self,
        segment: &BitArraySegment<V, Arc<Type>>,
        float: WasmFloat,
    ) -> bool {
        self.push_segment(segment, float).is_some()
    }

    /// Whether `segment` is a literal, written from the value of its
    /// literals.
    pub(super) fn is_literal<V: Literal>(
        segment: &BitArraySegment<V, Arc<Type>>,
        float: WasmFloat,
    ) -> bool {
        LiteralBits::default().push_literal(segment, float)
    }

    /// The unsigned integer of the bits.
    pub(super) fn unsigned(&self) -> BigInt {
        (0..self.size).fold(BigInt::ZERO, |value, index| {
            value * 2 + u8::from(self.bit(index))
        })
    }

    fn push_bits(&mut self, bits: &LiteralBits, size: u64) {
        for index in 0..size {
            self.push_bit(bits.bit(index));
        }
    }

    /// The bits of `segments`, when they are literals, with floats of type
    /// `float`.
    pub(super) fn of_literal<V: Literal>(
        segments: &[BitArraySegment<V, Arc<Type>>],
        float: WasmFloat,
    ) -> Option<LiteralBits> {
        let mut bits = LiteralBits::default();
        for segment in segments {
            bits.push_segment(segment, float)?;
        }
        Some(bits)
    }

    /// Pushes `segment`, or nothing when it is not a literal.
    fn push_segment<V: Literal>(
        &mut self,
        segment: &BitArraySegment<V, Arc<Type>>,
        float: WasmFloat,
    ) -> Option<()> {
        let size = match segment.size() {
            Some(size) => {
                let LiteralValue::Int(size) = size.literal(float)? else {
                    return None;
                };
                Some((size * segment.unit()).to_u64()?)
            }
            None => None,
        };
        let endianness = segment.endianness();
        let type_ = &segment.type_;
        match segment.value.literal(float)? {
            LiteralValue::Int(value) if type_.is_int() => {
                let size = size.unwrap_or(8);
                // A larger one is written by the runtime.
                if size > MAX_LITERAL_INT_SIZE {
                    return None;
                }
                self.push_int(&value, size, endianness);
            }
            LiteralValue::Float(value) if type_.is_float() => {
                let (bits, size) = match size.unwrap_or(64) {
                    64 => (value.to_bits(), 64),
                    32 => (u64::from((value as f32).to_bits()), 32),
                    _ => return None,
                };
                self.push_int(&bits.into(), size, endianness);
            }
            LiteralValue::String(value) if type_.is_string() => {
                let value = convert_string_escape_chars(value);
                let bytes = if segment.has_utf16_option() {
                    string_to_utf16_bytes(&value, endianness)
                } else if segment.has_utf32_option() {
                    string_to_utf32_bytes(&value, endianness)
                } else {
                    value.as_bytes().to_vec()
                };
                for byte in bytes {
                    self.push_int(&byte.into(), 8, endianness);
                }
            }
            LiteralValue::BitArray(bits) if type_.is_bit_array() => {
                let size = size.unwrap_or(bits.size);
                // A segment longer than its value fails when it is created.
                // (`bytes` is only allowed in patterns.)
                if size > bits.size {
                    return None;
                }
                self.push_bits(&bits, size);
            }
            LiteralValue::Int(_)
            | LiteralValue::Float(_)
            | LiteralValue::String(_)
            | LiteralValue::BitArray(_) => return None,
        }
        Some(())
    }
}

/// The value of a literal of a bit array.
pub(super) enum LiteralValue<'a> {
    Int(BigInt),
    Float(f64),
    String(&'a EcoString),
    BitArray(LiteralBits),
}

/// An expression or a constant that can be a literal of a bit array. A
/// float is its value in `float`, as the program sees it.
pub(super) trait Literal {
    fn literal(&self, float: WasmFloat) -> Option<LiteralValue<'_>>;
}

impl Literal for TypedExpr {
    fn literal(&self, float: WasmFloat) -> Option<LiteralValue<'_>> {
        match self {
            TypedExpr::Int { int_value, .. } => Some(LiteralValue::Int(int_value.clone())),
            TypedExpr::NegateInt { value, .. } => match value.literal(float)? {
                LiteralValue::Int(value) => Some(LiteralValue::Int(-value)),
                LiteralValue::Float(_) | LiteralValue::String(_) | LiteralValue::BitArray(_) => {
                    None
                }
            },
            TypedExpr::Float { value, .. } => Some(LiteralValue::Float(float.literal_value(value))),
            TypedExpr::String { value, .. } => Some(LiteralValue::String(value)),
            TypedExpr::BitArray { segments, .. } => {
                LiteralBits::of_literal(segments, float).map(LiteralValue::BitArray)
            }
            TypedExpr::Var { constructor, .. } => constant_literal(&constructor.variant, float),
            TypedExpr::Block { .. }
            | TypedExpr::Pipeline { .. }
            | TypedExpr::Fn { .. }
            | TypedExpr::List { .. }
            | TypedExpr::Call { .. }
            | TypedExpr::BinOp { .. }
            | TypedExpr::Case { .. }
            | TypedExpr::RecordAccess { .. }
            | TypedExpr::PositionalAccess { .. }
            | TypedExpr::ModuleSelect { .. }
            | TypedExpr::Tuple { .. }
            | TypedExpr::TupleIndex { .. }
            | TypedExpr::Todo { .. }
            | TypedExpr::Panic { .. }
            | TypedExpr::Echo { .. }
            | TypedExpr::RecordUpdate { .. }
            | TypedExpr::NegateBool { .. }
            | TypedExpr::Invalid { .. } => None,
        }
    }
}

impl Literal for TypedConstant {
    fn literal(&self, float: WasmFloat) -> Option<LiteralValue<'_>> {
        match self {
            Constant::Int { int_value, .. } => Some(LiteralValue::Int(int_value.clone())),
            Constant::Float { value, .. } => Some(LiteralValue::Float(float.literal_value(value))),
            Constant::String { value, .. } => Some(LiteralValue::String(value)),
            Constant::BitArray { segments, .. } => {
                LiteralBits::of_literal(segments, float).map(LiteralValue::BitArray)
            }
            Constant::Var { constructor, .. } => constructor
                .as_ref()
                .and_then(|constructor| constant_literal(&constructor.variant, float)),
            Constant::Tuple { .. }
            | Constant::List { .. }
            | Constant::Record { .. }
            | Constant::RecordUpdate { .. }
            | Constant::BinaryOperator { .. }
            | Constant::Invalid { .. }
            | Constant::Todo { .. } => None,
        }
    }
}

impl Literal for TypedPattern {
    fn literal(&self, _float: WasmFloat) -> Option<LiteralValue<'_>> {
        match self {
            Pattern::Int { int_value, .. } => Some(LiteralValue::Int(int_value.clone())),
            Pattern::String { value, .. } => Some(LiteralValue::String(value)),
            Pattern::BitArraySize(size) => size.compile_time_number().map(LiteralValue::Int),
            // A float is matched by its value, see `match_segment`.
            Pattern::Float { .. }
            | Pattern::Variable { .. }
            | Pattern::Assign { .. }
            | Pattern::Discard { .. }
            | Pattern::List { .. }
            | Pattern::Constructor { .. }
            | Pattern::Tuple { .. }
            | Pattern::BitArray { .. }
            | Pattern::StringPrefix { .. }
            | Pattern::Invalid { .. } => None,
        }
    }
}

/// The literal of the module constant that `variant` names.
fn constant_literal(
    variant: &ValueConstructorVariant,
    float: WasmFloat,
) -> Option<LiteralValue<'_>> {
    if let ValueConstructorVariant::ModuleConstant { literal, .. } = variant {
        literal.literal(float)
    } else {
        None
    }
}

/// The number of bits of the largest array of bytes whose length is an `i32`.
const MAX_ARRAY_BITS: i64 = i32::MAX as i64 * 8;

/// A segment of a bit array expression that is not a literal: its value,
/// its size in bits and how it is written.
struct Segment {
    value: SegmentValue,
    size: SegmentSize,
    kind: SegmentKind,
}

impl Segment {
    fn constant(value: LocalId, size: u64, kind: SegmentKind) -> Self {
        Segment {
            value: SegmentValue::Local(value),
            size: SegmentSize::Constant(size),
            kind,
        }
    }
}

enum SegmentValue {
    Local(LocalId),
    /// The bits of consecutive literal segments.
    Global(GlobalId),
}

/// The `size` option of a segment, multiplied by its unit.
enum SizeOption {
    Literal(BigInt),
    Local(LocalId),
}

#[derive(Clone, Copy)]
pub(super) enum SegmentSize {
    Constant(u64),
    Local(LocalId),
}

impl SegmentSize {
    /// Whether the size is known to be at most `size`.
    pub(super) fn is_at_most(self, size: u64) -> bool {
        match self {
            SegmentSize::Constant(constant) => constant <= size,
            SegmentSize::Local(_) => false,
        }
    }
}

/// How the bits of a segment represent its value, with the order of the bytes
/// when there is a choice.
#[derive(Clone, Copy, Debug)]
pub(super) enum SegmentKind {
    Int(Endianness),
    Float(Endianness),
    Bits,
    String(Encoding),
    Codepoint(Encoding),
}

#[derive(Clone, Copy, Debug)]
pub(super) enum Encoding {
    Utf8,
    Utf16(Endianness),
    Utf32(Endianness),
}

impl SegmentKind {
    pub(super) fn of<V>(segment: &BitArraySegment<V, Arc<Type>>) -> Self {
        let endianness = segment.endianness();
        let type_ = &segment.type_;
        if type_.is_int() {
            SegmentKind::Int(endianness)
        } else if type_.is_float() {
            SegmentKind::Float(endianness)
        } else if type_.is_bit_array() {
            SegmentKind::Bits
        } else if type_.is_string() {
            SegmentKind::String(if segment.has_utf16_option() {
                Encoding::Utf16(endianness)
            } else if segment.has_utf32_option() {
                Encoding::Utf32(endianness)
            } else {
                Encoding::Utf8
            })
        } else if type_.is_utf_codepoint() {
            SegmentKind::Codepoint(if segment.has_utf16_codepoint_option() {
                Encoding::Utf16(endianness)
            } else if segment.has_utf32_codepoint_option() {
                Encoding::Utf32(endianness)
            } else {
                Encoding::Utf8
            })
        } else {
            panic!("invalid bit array segment type {type_:?}")
        }
    }

    /// The name of the function of the runtime that writes the segment and
    /// whether it takes the size.
    fn write_function(self) -> (&'static str, bool) {
        match self {
            SegmentKind::Int(_) => ("bit_array_write_int", true),
            SegmentKind::Float(_) => ("bit_array_write_float", true),
            SegmentKind::Bits => ("bit_array_write_bits", true),
            SegmentKind::String(Encoding::Utf8) => ("bit_array_write_utf8", false),
            SegmentKind::String(Encoding::Utf16(_)) => ("bit_array_write_utf16", false),
            SegmentKind::String(Encoding::Utf32(_)) => ("bit_array_write_utf32", false),
            SegmentKind::Codepoint(Encoding::Utf8) => ("bit_array_write_codepoint_utf8", false),
            SegmentKind::Codepoint(Encoding::Utf16(_)) => {
                ("bit_array_write_codepoint_utf16", false)
            }
            SegmentKind::Codepoint(Encoding::Utf32(_)) => {
                ("bit_array_write_codepoint_utf32", false)
            }
        }
    }

    /// The type of the value of the segment in the functions of the runtime,
    /// whose `Int` is `int`.
    pub(super) fn value_type(self, int: Arc<Type>) -> Arc<Type> {
        match self {
            SegmentKind::Int(_) => int,
            SegmentKind::Float(_) => type_::float(),
            SegmentKind::Bits => type_::bit_array(),
            SegmentKind::String(_) => type_::string(),
            SegmentKind::Codepoint(_) => type_::utf_codepoint(),
        }
    }

    pub(super) fn endianness(self) -> Option<Endianness> {
        match self {
            SegmentKind::Int(endianness) | SegmentKind::Float(endianness) => Some(endianness),
            SegmentKind::Bits => None,
            SegmentKind::String(encoding) | SegmentKind::Codepoint(encoding) => {
                encoding.endianness()
            }
        }
    }
}

impl Encoding {
    /// The code points from which a code point takes one more unit.
    pub(super) fn limits(self) -> &'static [i32] {
        match self {
            Encoding::Utf8 => &[0x80, 0x800, 0x10000],
            Encoding::Utf16(_) => &[0x10000],
            Encoding::Utf32(_) => &[],
        }
    }

    pub(super) fn endianness(self) -> Option<Endianness> {
        match self {
            Encoding::Utf8 => None,
            Encoding::Utf16(endianness) | Encoding::Utf32(endianness) => Some(endianness),
        }
    }
}

/// The bit arrays of the literals, which the start function creates.
#[derive(Default)]
pub(super) struct BitArrays {
    /// The global of each one, see `bit_array_global`.
    globals: IndexMap<LiteralBits, GlobalId>,
    /// `bit_array_from_bytes` of the runtime, once a bit array is used.
    from_bytes: Option<FunctionId>,
}

impl Generator<'_> {
    /// Creates the bit array of `segments`. A literal one is a global, a
    /// single `bits` segment is its value, and any other one evaluates the
    /// values and sizes of its segments in order, creates bytes for all of
    /// them and writes each of them with the runtime:
    ///
    /// ```text
    /// from_bytes(bytes, write_2(bytes, write_1(bytes, 0, v1, s1), v2, s2))
    /// ```
    ///
    /// When the first segment is a whole bit array, the others are written
    /// after it, to the bytes of `bit_array_extend(v1, s2 + s3)`.
    pub(super) fn expression_bit_array(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        segments: &[TypedExprBitArraySegment],
    ) {
        self.push_bit_array(
            instructions,
            segments,
            &mut |generator, instructions, value| {
                let _ = instructions.expression(generator, scope, value);
            },
        );
    }

    /// Creates the bit array of the constant `segments`, as
    /// `expression_bit_array` does.
    pub(super) fn constant_bit_array(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        segments: &[TypedConstantBitArraySegment],
    ) {
        self.push_bit_array(
            instructions,
            segments,
            &mut |generator, instructions, value| {
                let _ = instructions.constant(generator, scope, value);
            },
        );
    }

    /// Creates the bit array of `segments`, whose values and sizes are pushed
    /// by `evaluate`.
    fn push_bit_array<V: Literal>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        segments: &[BitArraySegment<V, Arc<Type>>],
        evaluate: &mut impl FnMut(&mut Generator<'_>, &mut Instructions<'_, '_>, &V),
    ) {
        if let Some(bits) = LiteralBits::of_literal(segments, self.base.float) {
            let global = self.bit_array_global(bits);
            let _ = instructions.global_as_non_null(global);
            return;
        }
        if let [segment] = segments
            && segment.type_.is_bit_array()
            && segment.size().is_none()
        {
            evaluate(self, instructions, &segment.value);
            return;
        }
        let segments_start = segments.first().map(|segment| segment.location.start);
        let extended = self.extended_segment(instructions, segments, evaluate);
        let segments = segments.iter().skip(usize::from(extended.is_some()));
        let parts = self.bit_array_parts(instructions, segments, evaluate);
        // The size of the parts. A sum of the constant sizes that does not
        // fit in the `Int` is added when the program runs, so it wraps as
        // the sum of the other sizes does.
        let constants = parts.iter().filter_map(|part| match part.size {
            SegmentSize::Constant(size) => Some(size),
            SegmentSize::Local(_) => None,
        });
        let constant: BigInt = constants.clone().map(BigInt::from).sum();
        if self.base.int.fits(&constant) {
            let _ = instructions.int_const(&constant);
        } else {
            for (index, size) in constants.enumerate() {
                let _ = instructions.int_const(&size.into());
                if index > 0 {
                    let _ = instructions.int_add();
                }
            }
        }
        for part in &parts {
            if let SegmentSize::Local(size) = part.size {
                let _ = instructions.local_get(size).int_add();
            }
        }
        let is_small = constant <= MAX_ARRAY_BITS.into()
            && parts
                .iter()
                .all(|part| matches!(part.size, SegmentSize::Constant(_)));
        if self.context_int() == ProgramInt::Big
            && !is_small
            && let Some(first) = segments_start
        {
            let size = self.wasm_local(self.base.int.val_type());
            let _ = instructions.local_tee(size);
            self.check_array_size(instructions, size, first);
        }
        match extended {
            None => self.new_bit_array(instructions, parts),
            Some(first) => self.extend_bit_array(instructions, first, parts),
        }
    }

    /// The value of the first one of `segments`, evaluated to a local, when it is
    /// a whole bit array, which is extended (see `bit_array_extend`).
    fn extended_segment<V: Literal>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        segments: &[BitArraySegment<V, Arc<Type>>],
        evaluate: &mut impl FnMut(&mut Generator<'_>, &mut Instructions<'_, '_>, &V),
    ) -> Option<LocalId> {
        let first = segments.first()?;
        if !first.type_.is_bit_array()
            || first.size().is_some()
            || first.value.literal(self.base.float).is_some()
        {
            return None;
        }
        let val_type = self.val_type(&type_::bit_array());
        let local = self.wasm_local(val_type);
        evaluate(self, instructions, &first.value);
        let _ = instructions.local_set(local);
        Some(local)
    }

    /// Evaluates `segments` to the parts that are written: the literals that are
    /// together are a single one.
    fn bit_array_parts<'s, V: Literal + 's>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        segments: impl Iterator<Item = &'s BitArraySegment<V, Arc<Type>>>,
        evaluate: &mut impl FnMut(&mut Generator<'_>, &mut Instructions<'_, '_>, &V),
    ) -> Vec<Segment> {
        let mut literal = LiteralBits::default();
        let mut parts = vec![];
        for segment in segments {
            if literal.push_literal(segment, self.base.float) {
                continue;
            }
            if literal.size > 0 {
                parts.push(self.literal_segment(std::mem::take(&mut literal)));
            }
            if let Some(part) = self.segment(instructions, segment, evaluate) {
                parts.push(part);
            }
        }
        if literal.size > 0 {
            parts.push(self.literal_segment(literal));
        }
        parts
    }

    /// Replaces the size of `parts` on the stack by a new bit array with them.
    fn new_bit_array(&mut self, instructions: &mut Instructions<'_, '_>, parts: Vec<Segment>) {
        let bytes = self.wasm_local(self.base.words.val_type());
        let _ = instructions
            .int_const(&7.into())
            .int_add()
            .int_shift_by(Shift::Right, &3.into())
            .int_to_i32()
            .words_new()
            .local_set(bytes)
            .local_get(bytes);
        self.write_segments(instructions, bytes, parts, |_, instructions| {
            let _ = instructions.int_const(&0.into());
        });
        let from_bytes = self.function_bit_array_from_bytes();
        let _ = instructions.call(from_bytes);
    }

    /// Replaces the size of `parts` on the stack by the bit array `first` with
    /// them after it.
    fn extend_bit_array(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        first: LocalId,
        parts: Vec<Segment>,
    ) {
        let bytes = self.wasm_local(self.base.words.val_type());
        let size = self.wasm_local(self.base.int.val_type());
        let val_type = self.val_type(&type_::bit_array());
        let result = self.wasm_local(val_type);
        let extend = self.function_runtime(
            BIT_ARRAY_MODULE,
            "bit_array_extend",
            vec![type_::bit_array(), self.machine_int()],
            type_::bit_array(),
        );
        let _ = instructions
            .local_set(size)
            .local_get(first)
            .local_get(size)
            .call(extend)
            .local_tee(result);
        self.bits_field(instructions, "bytes");
        let _ = instructions.local_set(bytes);
        self.write_segments(instructions, bytes, parts, |s, instructions| {
            let _ = instructions.local_get(result);
            s.bits_field(instructions, "end");
            let _ = instructions.local_get(size).int_sub();
        });
        let _ = instructions.drop().local_get(result);
    }

    /// Writes `parts` to the words in the local `bytes`, the first one at the bit
    /// that `position` pushes, and pushes the bit after the last one.
    fn write_segments(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        bytes: LocalId,
        parts: Vec<Segment>,
        position: impl FnOnce(&mut Self, &mut Instructions<'_, '_>),
    ) {
        // Each part is written to the `bytes` below the position, which is the
        // result of the part before it.
        for _ in &parts {
            let _ = instructions.local_get(bytes);
        }
        position(self, instructions);
        for part in parts {
            let (mut name, takes_size) = part.kind.write_function();
            let mut module = BIT_ARRAY_MODULE;
            let int = self.machine_int();
            let mut value_type = part.kind.value_type(int.clone());
            let _ = match part.value {
                SegmentValue::Local(local) => instructions.local_get(local),
                SegmentValue::Global(global) => instructions.global_as_non_null(global),
            };
            if let SegmentKind::Int(_) = part.kind {
                match self.context_int() {
                    ProgramInt::Machine(_) => {
                        self.int_to_machine(instructions, self.context_int());
                    }
                    ProgramInt::Big if part.size.is_at_most(64) => {
                        let low_bits = self.function_integer_low_bits();
                        let _ = instructions.call(low_bits);
                    }
                    ProgramInt::Big => {
                        module = INTEGER_MODULE;
                        name = "integer_write";
                        value_type = type_::int();
                    }
                }
            }
            let mut arguments = vec![words_type(), int.clone(), value_type];
            if takes_size {
                arguments.push(int.clone());
                push_size(instructions, part.size);
            }
            if let Some(endianness) = part.kind.endianness() {
                arguments.push(type_::bool());
                push_is_little(instructions, endianness);
            }
            let id = self.function_runtime(module, name, arguments, int);
            let _ = instructions.call(id);
        }
    }

    /// The `bit_array_from_bytes` of the runtime.
    pub(super) fn function_bit_array_from_bytes(&mut self) -> FunctionId {
        if let Some(id) = self.bit_arrays.from_bytes {
            return id;
        }
        let bytes_type = words_type();
        let id = self.function_runtime(
            BIT_ARRAY_MODULE,
            "bit_array_from_bytes",
            vec![bytes_type, self.machine_int()],
            type_::bit_array(),
        );
        self.bit_arrays.from_bytes = Some(id);
        id
    }

    /// Pushes the number of bits of the `Bits` of `bits`.
    pub(super) fn push_bit_size(&mut self, instructions: &mut Instructions<'_, '_>, bits: LocalId) {
        let _ = instructions.local_get(bits);
        self.bits_field(instructions, "end");
        let _ = instructions.local_get(bits);
        self.bits_field(instructions, "start");
        let _ = instructions.int_sub();
    }

    /// Replaces the `Bits` of the runtime on the stack by its field `label`.
    fn bits_field(&mut self, instructions: &mut Instructions<'_, '_>, label: &str) {
        let bits_type = bits_type();
        let (custom_type, args) = self.definition_expect(&bits_type);
        let record = self.struct_record(&bits_type, &custom_type, &args);
        let index = constructor_at(&custom_type, 0)
            .arguments
            .iter()
            .position(|argument| matches!(&argument.label, Some((_, l)) if l == label))
            .expect("Bits to have the field");
        let _ = instructions.field_get(record.type_id, record.field(index).index);
    }

    fn literal_segment(&mut self, bits: LiteralBits) -> Segment {
        let size = SegmentSize::Constant(bits.size);
        Segment {
            value: SegmentValue::Global(self.bit_array_global(bits)),
            size,
            kind: SegmentKind::Bits,
        }
    }

    /// Evaluates the value and the size of `segment` to locals, and its size
    /// in bits when it is not constant, which fails when the segment cannot
    /// be created. None for an empty segment.
    fn segment<V: Literal>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        segment: &BitArraySegment<V, Arc<Type>>,
        evaluate: &mut impl FnMut(&mut Generator<'_>, &mut Instructions<'_, '_>, &V),
    ) -> Option<Segment> {
        let val_type = self.val_type(&segment.type_);
        let value = self.wasm_local(val_type);
        evaluate(self, instructions, &segment.value);
        let _ = instructions.local_set(value);
        let size = self.segment_size_option(instructions, segment, evaluate);
        let kind = SegmentKind::of(segment);
        // The size is computed in place when it is simple, and otherwise by a
        // function of the runtime, from the value and the size option, if
        // any.
        let size = size.as_ref();
        match (kind, size) {
            (SegmentKind::Int(_), None) => return Some(Segment::constant(value, 8, kind)),
            (SegmentKind::Float(_), None) => return Some(Segment::constant(value, 64, kind)),
            (SegmentKind::Codepoint(Encoding::Utf32(_)), _) => {
                return Some(Segment::constant(value, 32, kind));
            }
            (SegmentKind::Int(_), Some(SizeOption::Literal(size))) => {
                return size
                    .to_u64()
                    .filter(|size| *size > 0)
                    .map(|size| Segment::constant(value, size, kind));
            }
            // The size of a float, maybe a constant, is checked by the
            // runtime when it is not 16, 32 or 64.
            (SegmentKind::Float(_), Some(SizeOption::Literal(size)))
                if matches!(size.to_u64(), Some(16 | 32 | 64)) =>
            {
                return size
                    .to_u64()
                    .map(|size| Segment::constant(value, size, kind));
            }
            // A negative size is 0.
            (SegmentKind::Int(_), Some(SizeOption::Local(size))) => {
                let _ = instructions
                    .local_get(*size)
                    .int_const(&0.into())
                    .local_get(*size)
                    .int_const(&0.into())
                    .int_gt()
                    .select(None);
            }
            (SegmentKind::Bits, None) => {
                self.push_bit_size(instructions, value);
            }
            (SegmentKind::String(Encoding::Utf8), _) => {
                let _ = instructions
                    .local_get(value)
                    .string_utf8_len()
                    .i32_to_int()
                    .int_const(&8.into())
                    .int_mul();
            }
            (SegmentKind::Codepoint(encoding), _) => {
                push_codepoint_size(instructions, value, false, encoding);
            }
            (SegmentKind::Float(_), Some(_)) => {
                self.push_runtime_segment_size(instructions, "bit_array_float_size", None, size);
            }
            (SegmentKind::Bits, Some(_)) => {
                let value = Some((value, kind));
                self.push_runtime_segment_size(instructions, "bit_array_bits_size", value, size);
            }
            (SegmentKind::String(Encoding::Utf16(_)), _) => {
                let value = Some((value, kind));
                self.push_runtime_segment_size(instructions, "bit_array_utf16_size", value, size);
            }
            (SegmentKind::String(Encoding::Utf32(_)), _) => {
                let value = Some((value, kind));
                self.push_runtime_segment_size(instructions, "bit_array_utf32_size", value, size);
            }
        }
        let local = self.wasm_local(self.base.int.val_type());
        let _ = instructions.local_set(local);
        Some(Segment {
            value: SegmentValue::Local(value),
            size: SegmentSize::Local(local),
            kind,
        })
    }

    /// The size option of `segment`, if any, multiplied by its unit.
    fn segment_size_option<V: Literal>(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        segment: &BitArraySegment<V, Arc<Type>>,
        evaluate: &mut impl FnMut(&mut Generator<'_>, &mut Instructions<'_, '_>, &V),
    ) -> Option<SizeOption> {
        let size = segment.size()?;
        if let Some(LiteralValue::Int(literal)) = size.literal(self.base.float) {
            let product = literal * segment.unit();
            // A product that does not fit in the `Int`, or in the machine one
            // of the runtime, is computed when the program runs, so it fails or
            // wraps as a size from a variable does.
            // With an `Int` of any size, one that is too large for an array fails
            // there too.
            let fits = self.context_int().fits(&product) && self.base.int.fits(&product);
            let too_large =
                self.context_int() == ProgramInt::Big && product > MAX_ARRAY_BITS.into();
            if fits && !too_large {
                return Some(SizeOption::Literal(product));
            }
        }
        let local = self.wasm_local(self.base.int.val_type());
        evaluate(self, instructions, size);
        self.multiply_by_unit(instructions, segment.unit(), segment.location.start);
        self.int_to_machine(instructions, self.context_int());
        let _ = instructions.local_set(local);
        // The runtime checks the size of a segment that is not an integer.
        if self.context_int() == ProgramInt::Big && segment.type_.is_int() {
            self.check_array_size(instructions, local, segment.location.start);
        }
        Some(SizeOption::Local(local))
    }

    /// Fails with an `Int` overflow at `start` when no array has the bits of
    /// `size`.
    fn check_array_size(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        size: LocalId,
        start: u32,
    ) {
        let _ = instructions
            .local_get(size)
            .int_const(&MAX_ARRAY_BITS.into())
            .int_gt()
            .if_(|then_| self.int_overflow_failure_at_start(then_, start));
    }

    /// Multiplies the size on the stack, of the segment at `start`, by `unit`.
    pub(super) fn multiply_by_unit(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        unit: u8,
        start: u32,
    ) {
        if unit != 1 {
            self.push_int(instructions, &unit.into());
            self.int_operation(instructions, IntOperation::Mul, start);
        }
    }

    /// Pushes the size in bits of a segment, computed by the function `name` of
    /// the runtime from its `value`, if it takes it, and its size option.
    fn push_runtime_segment_size(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        name: &str,
        value: Option<(LocalId, SegmentKind)>,
        size: Option<&SizeOption>,
    ) {
        let mut arguments = vec![];
        if let Some((value, kind)) = value {
            arguments.push(kind.value_type(self.machine_int()));
            let _ = instructions.local_get(value);
        }
        if let Some(size) = size {
            arguments.push(self.machine_int());
            let _ = match size {
                SizeOption::Literal(size) => instructions.int_const(size),
                SizeOption::Local(local) => instructions.local_get(*local),
            };
        }
        let id = self.function_runtime(BIT_ARRAY_MODULE, name, arguments, self.machine_int());
        let _ = instructions.call(id);
    }

    /// The global with the bit array of `bits`, which the start function
    /// creates (see `set_bit_array_globals`).
    pub(super) fn bit_array_global(&mut self, bits: LiteralBits) -> GlobalId {
        if let Some(id) = self.bit_arrays.globals.get(&bits) {
            return *id;
        }
        // Asked now, as the start function is generated after the
        // functions.
        let _ = self.function_bit_array_from_bytes();
        let type_id = self.type_id(&type_::bit_array());
        let name = format!(
            "bit_array@{}<{} bits>",
            self.bit_arrays.globals.len(),
            bits.size
        );
        let id = self.add_global(
            &name,
            val_type_ref_nullable(type_id),
            const_expr_ref_null(type_id),
            true,
        );
        let _ = self.bit_arrays.globals.insert(bits, id);
        id
    }

    /// Creates the bit arrays of the literals, in the start function.
    pub(super) fn set_bit_array_globals(&mut self, instructions: &mut Instructions<'_, '_>) {
        let Some(from_bytes) = self.bit_arrays.from_bytes else {
            return;
        };
        for (bits, global) in self.bit_arrays.globals.clone() {
            self.push_words(instructions, &bits.bytes);
            let _ = instructions
                .int_const(&bits.size.into())
                .call(from_bytes)
                .global_set(global);
        }
    }
}

/// Pushes the size in bits of the code point of `codepoint`, an `Int` or a
/// `UtfCodepoint`, in `encoding`: one unit, and one more from each limit.
pub(super) fn push_codepoint_size(
    instructions: &mut Instructions<'_, '_>,
    codepoint: LocalId,
    is_int: bool,
    encoding: Encoding,
) {
    let unit = match encoding {
        Encoding::Utf8 => 8,
        Encoding::Utf16(_) => 16,
        Encoding::Utf32(_) => 32,
    };
    let _ = instructions.i32_const(1);
    for limit in encoding.limits() {
        let _ = instructions.local_get(codepoint);
        if is_int {
            let _ = instructions.int_to_i32();
        }
        let _ = instructions.i32_const(*limit).i32_ge_s().i32_add();
    }
    let _ = instructions.i32_const(unit).i32_mul().i32_to_int();
}

/// Pushes the argument of the functions of the runtime that tells whether the
/// segment is little endian.
pub(super) fn push_is_little(instructions: &mut Instructions<'_, '_>, endianness: Endianness) {
    let _ = instructions.bool_const(!endianness.is_big());
}

pub(super) fn push_size(instructions: &mut Instructions<'_, '_>, size: SegmentSize) {
    let _ = match size {
        SegmentSize::Constant(size) => instructions.int_const(&size.into()),
        SegmentSize::Local(size) => instructions.local_get(size),
    };
}
