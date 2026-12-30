// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The patterns of bit arrays, matched segment by segment with the functions of
//! the runtime that read them. The bits of consecutive literals are compared
//! together.

use super::*;
use crate::ast::{BitArraySegment, BitArraySize, Endianness, IntOperator, TypedBitArraySize};
use num_traits::ToPrimitive;

/// The position of a segment of a bit array pattern: a constant and the sum
/// of the sizes before it that are not constant, if any.
#[derive(Default)]
struct Position {
    constant: u64,
    local: Option<LocalId>,
}

/// A bit array being matched with the segments of its pattern.
struct BitArrayMatch<'m> {
    match_: &'m mut Match,
    /// The bit array.
    bits: LocalId,
    /// Its size.
    size: LocalId,
    position: Position,
}

/// What a pattern does when the integer that a segment reads does not fit in
/// the `Int`.
#[derive(Clone, Copy)]
enum IntDoesNotFit {
    /// The segment does not match.
    FailMatch,
    /// The program fails with an `Int` overflow.
    Overflow,
}

impl Generator<'_> {
    /// Matches the bit array on the stack with the `segments` of `pattern`,
    /// from its first bit, see the runtime module of bit arrays: consecutive
    /// literal segments are compared with the bits of their literal, and any
    /// other one checks that the bit array has its bits before reading them.
    pub(super) fn match_bit_array(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        match_: &mut Match,
        pattern: &TypedPattern,
        segments: &[TypedPatternBitArraySegment],
    ) {
        let mut matching = BitArrayMatch {
            match_,
            bits: self.pattern_local(pattern),
            size: self.wasm_local(self.base.int.val_type()),
            position: Position::default(),
        };
        let _ = instructions.local_set(matching.bits);
        self.push_bit_size(instructions, matching.bits);
        let _ = instructions.local_set(matching.size);
        let mut literal = LiteralBits::default();
        let mut ends_with_literal = true;
        for (index, segment) in segments.iter().enumerate() {
            if is_literal_segment(segment) && literal.push_literal(segment, self.base.float) {
                ends_with_literal = true;
                continue;
            }
            ends_with_literal = false;
            if literal.size() > 0 {
                self.match_literal(
                    instructions,
                    &mut matching,
                    std::mem::take(&mut literal),
                    false,
                );
            }
            let last = index + 1 == segments.len();
            self.match_segment(instructions, &mut matching, segment, last);
        }
        if ends_with_literal {
            self.match_literal(instructions, &mut matching, literal, true);
        }
    }

    /// Compares the bits of the bit array at the position with `bits`, the
    /// bits of consecutive literal segments, the `last` ones of the pattern
    /// when it ends with them. The bits of a non-negative `Int` are compared
    /// with the integer that is read.
    fn match_literal(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut BitArrayMatch<'_>,
        bits: LiteralBits,
        last: bool,
    ) {
        let size = SegmentSize::Constant(bits.size());
        check_room(instructions, matching, size, last);
        if bits.size() == 0 {
            // Nothing to compare.
        } else if bits.size() < instructions.int_bits() as u64 {
            let read = self.function_runtime(
                BIT_ARRAY_MODULE,
                "bit_array_read_int",
                vec![
                    type_::bit_array(),
                    self.machine_int(),
                    self.machine_int(),
                    type_::bool(),
                    type_::bool(),
                ],
                self.machine_int(),
            );
            push_read_arguments(instructions, matching, size);
            let _ = instructions
                .bool_const(false)
                .bool_const(false)
                .call(read)
                .int_const(&bits.unsigned())
                .int_ne()
                .br_if(matching.match_.fail_target);
        } else {
            let match_ = self.function_runtime(
                BIT_ARRAY_MODULE,
                "bit_array_match",
                vec![type_::bit_array(), self.machine_int(), type_::bit_array()],
                type_::bool(),
            );
            let global = self.bit_array_global(bits);
            push_bits_at(instructions, matching);
            let _ = instructions
                .global_as_non_null(global)
                .call(match_)
                .bool_not()
                .br_if(matching.match_.fail_target);
        }
        if !last {
            self.advance(instructions, matching, size);
        }
    }

    /// Matches `segment`, which is not a literal, the `last` one of the
    /// pattern when it is.
    fn match_segment(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut BitArrayMatch<'_>,
        segment: &TypedPatternBitArraySegment,
        last: bool,
    ) {
        let kind = SegmentKind::of(segment);
        if let SegmentKind::Codepoint(encoding) = kind {
            return self.match_codepoint(instructions, matching, &segment.value, encoding, last);
        }
        let value = segment.value.as_ref();
        if let Pattern::Assign { name, pattern, .. } = value
            && let Pattern::String { value: string, .. } = pattern.as_ref()
        {
            let assigned = (name, pattern.as_ref(), string);
            self.match_assigned_string(instructions, matching, segment, assigned, last);
            return;
        }
        if let Pattern::Int { int_value, .. } = value
            && !self.context_int().fits(int_value)
        {
            // No bits that are read are the value.
            let _ = instructions.br(matching.match_.fail_target);
            return;
        }
        let size = match segment.size() {
            Some(Pattern::BitArraySize(size)) => {
                Some(self.pattern_segment_size(instructions, matching, size, segment.unit()))
            }
            Some(size) => panic!("invalid bit array segment size {size:?}"),
            None => match kind {
                SegmentKind::Int(_) => Some(SegmentSize::Constant(8)),
                SegmentKind::Float(_) => Some(SegmentSize::Constant(64)),
                SegmentKind::Bits | SegmentKind::String(_) | SegmentKind::Codepoint(_) => None,
            },
        };
        let size = match size {
            Some(size) => {
                check_room(instructions, matching, size, last);
                size
            }
            None => {
                let whole_bytes = segment.has_bytes_option();
                SegmentSize::Local(self.rest_size(instructions, matching, whole_bytes))
            }
        };
        // A float is read even when discarded, as it must be finite.
        if !value.is_discard() || matches!(kind, SegmentKind::Float(_)) {
            self.read_segment(instructions, matching, segment, kind, size);
            if let Pattern::Float { value, .. } = value {
                self.match_float_bits(instructions, matching, value);
            } else {
                self.match_pattern(instructions, matching.match_, value);
            }
        }
        if !last {
            self.advance(instructions, matching, size);
        }
    }

    /// Matches `segment`, the literal `string` of `pattern` with the name `name`.
    fn match_assigned_string(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut BitArrayMatch<'_>,
        segment: &TypedPatternBitArraySegment,
        (name, pattern, string): (&EcoString, &TypedPattern, &EcoString),
        last: bool,
    ) {
        let literal = BitArraySegment {
            value: Box::new(pattern.clone()),
            ..segment.clone()
        };
        let bits = LiteralBits::of_literal(std::slice::from_ref(&literal), self.base.float)
            .expect("literal string segment");
        self.match_literal(instructions, matching, bits, last);
        let local = self.pattern_local(&segment.value);
        let global = self.string_global(string);
        let _ = instructions.global_as_non_null(global).local_set(local);
        matching.match_.bind(name, local);
    }

    /// The size of the rest of the bit array, in a local that fails the match when
    /// it is not of `whole_bytes`, if it has to be.
    fn rest_size(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        whole_bytes: bool,
    ) -> LocalId {
        let local = self.wasm_local(self.base.int.val_type());
        let _ = instructions.local_get(matching.size);
        push_position(instructions, &matching.position);
        let _ = instructions.int_sub().local_tee(local);
        let _ = if whole_bytes {
            instructions
                .int_const(&7.into())
                .int_and()
                .int_eqz()
                .bool_not()
                .br_if(matching.match_.fail_target)
        } else {
            instructions.drop()
        };
        local
    }

    /// Pushes the value of `segment`, of `size` bits from the position. Fails the
    /// match when it is a float that is not finite.
    fn read_segment(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        segment: &TypedPatternBitArraySegment,
        kind: SegmentKind,
        size: SegmentSize,
    ) {
        let name = match kind {
            SegmentKind::Int(_) => "bit_array_read_int",
            SegmentKind::Float(_) => "bit_array_read_float",
            SegmentKind::Bits => "bit_array_read_bits",
            SegmentKind::String(_) | SegmentKind::Codepoint(_) => {
                panic!("invalid bit array segment {kind:?}")
            }
        };
        if let SegmentKind::Int(endianness) = kind
            && self.size_may_not_fit(size, segment.signed())
        {
            // Read with wrapping, the bits of a larger integer could be the
            // literal, so they fail the match in any mode.
            if is_int_literal(&segment.value) {
                self.check_int_fits(
                    instructions,
                    matching,
                    size,
                    endianness,
                    segment,
                    IntDoesNotFit::FailMatch,
                );
            } else if self.checks_int_overflow() {
                self.check_int_fits(
                    instructions,
                    matching,
                    size,
                    endianness,
                    segment,
                    IntDoesNotFit::Overflow,
                );
            }
        }
        // An `Int` of 64 bits has the sign too.
        let machine_size = if segment.signed() { 64 } else { 63 };
        if let SegmentKind::Int(endianness) = kind
            && self.context_int() == ProgramInt::Big
            && !size.is_at_most(machine_size)
        {
            self.read_integer(instructions, matching, segment, endianness, size);
            return;
        }
        push_read_arguments(instructions, matching, size);
        let mut arguments = vec![type_::bit_array(), self.machine_int(), self.machine_int()];
        if let Some(endianness) = kind.endianness() {
            arguments.push(type_::bool());
            push_is_little(instructions, endianness);
        }
        if let SegmentKind::Int(_) = kind {
            arguments.push(type_::bool());
            let _ = instructions.bool_const(segment.signed());
        }
        let read = self.function_runtime(
            BIT_ARRAY_MODULE,
            name,
            arguments,
            kind.value_type(self.machine_int()),
        );
        let _ = instructions.call(read);
        if let SegmentKind::Int(_) = kind {
            self.machine_to_int(instructions, self.context_int());
        }
        if let SegmentKind::Float(_) = kind {
            // It is finite when subtracting it from itself gives 0.
            let float = self.wasm_local(self.base.float.val_type());
            let _ = instructions
                .local_tee(float)
                .local_get(float)
                .float_sub()
                .float_const("0.0")
                .float_ne()
                .br_if(matching.match_.fail_target)
                .local_get(float);
        }
    }

    /// Pushes the `Int` of any size of `segment`, of `size` bits from the
    /// position. One of more bits than an `Int` can have is no literal, and fails
    /// as the operation of a larger result does.
    fn read_integer(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        segment: &TypedPatternBitArraySegment,
        endianness: Endianness,
        size: SegmentSize,
    ) {
        let read = self.function_runtime(
            INTEGER_MODULE,
            "integer_read",
            vec![
                type_::bit_array(),
                self.machine_int(),
                self.machine_int(),
                type_::bool(),
                type_::bool(),
            ],
            checked_integer_type(),
        );
        let checked = self.wasm_local(EQREF);
        push_read_arguments(instructions, matching, size);
        push_is_little(instructions, endianness);
        let _ = instructions
            .bool_const(segment.signed())
            .call(read)
            .local_tee(checked)
            .ref_is_null();
        let if_not_fit = if is_int_literal(&segment.value) {
            IntDoesNotFit::FailMatch
        } else {
            IntDoesNotFit::Overflow
        };
        self.int_does_not_fit(instructions, matching, segment, if_not_fit);
        let _ = instructions.local_get(checked).ref_as_non_null();
    }

    /// Fails the match when the float on the stack is not the literal `value`.
    /// It is equal to the literal when its bits are, so 0.0 and -0.0 are
    /// different.
    fn match_float_bits(
        &self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        value: &EcoString,
    ) {
        let value = self.base.float.literal_value(value);
        let _ = match self.base.float {
            WasmFloat::F32 => instructions
                .float_reinterpret()
                .i32_const((value as f32).to_bits() as i32)
                .i32_ne(),
            WasmFloat::F64 => instructions
                .float_reinterpret()
                .i64_const(value.to_bits() as i64)
                .i64_ne(),
        };
        let _ = instructions.br_if(matching.match_.fail_target);
    }

    /// Matches a code point with `value`. The size of the segment is the one of
    /// the code point that is read.
    fn match_codepoint(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut BitArrayMatch<'_>,
        value: &TypedPattern,
        encoding: Encoding,
        last: bool,
    ) {
        let read = match encoding {
            Encoding::Utf8 => "bit_array_read_codepoint_utf8",
            Encoding::Utf16(_) => "bit_array_read_codepoint_utf16",
            Encoding::Utf32(_) => "bit_array_read_codepoint_utf32",
        };
        let mut arguments = vec![type_::bit_array(), self.machine_int()];
        push_bits_at(instructions, matching);
        if let Some(endianness) = encoding.endianness() {
            arguments.push(type_::bool());
            push_is_little(instructions, endianness);
        }
        let read = self.function_runtime(BIT_ARRAY_MODULE, read, arguments, self.machine_int());
        let codepoint = self.wasm_local(self.base.int.val_type());
        let _ = instructions
            .call(read)
            .local_tee(codepoint)
            .int_const(&0.into())
            .int_lt()
            .br_if(matching.match_.fail_target);
        let size = if let Encoding::Utf32(_) = encoding {
            SegmentSize::Constant(32)
        } else {
            let local = self.wasm_local(self.base.int.val_type());
            push_codepoint_size(instructions, codepoint, true, encoding);
            let _ = instructions.local_set(local);
            SegmentSize::Local(local)
        };
        if last {
            check_room(instructions, matching, size, true);
        }
        if !value.is_discard() {
            let _ = instructions.local_get(codepoint).int_to_i32();
            self.match_pattern(instructions, matching.match_, value);
        }
        if !last {
            self.advance(instructions, matching, size);
        }
    }

    /// The size in bits of a segment of `size` in `unit`s, in a local that
    /// fails the match when it is negative, unless it is constant.
    fn pattern_segment_size(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        size: &TypedBitArraySize,
        unit: u8,
    ) -> SegmentSize {
        if let Some(size) = size.compile_time_number() {
            // No bit array has more bits than the largest `Int`, and none
            // has a segment of a negative size.
            let max = self.int_max();
            return match (size * unit).to_u64() {
                Some(size) => SegmentSize::Constant(size.min(max)),
                None => {
                    let _ = instructions
                        .bool_const(true)
                        .br_if(matching.match_.fail_target);
                    SegmentSize::Constant(0)
                }
            };
        }
        let local = self.wasm_local(self.base.int.val_type());
        self.push_bit_array_size(instructions, &matching.match_.scope, size);
        self.multiply_by_unit(instructions, unit, size.location().start);
        self.int_to_machine(instructions, self.context_int());
        let _ = instructions
            .local_tee(local)
            .int_const(&0.into())
            .int_lt()
            .br_if(matching.match_.fail_target);
        SegmentSize::Local(local)
    }

    /// The value of `size`, with the operators of `Int`.
    fn push_bit_array_size(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        scope: &Scope,
        size: &TypedBitArraySize,
    ) {
        match size {
            BitArraySize::Int { int_value, .. } => {
                self.push_int(instructions, int_value);
            }
            BitArraySize::Variable {
                name, constructor, ..
            } => match constructor
                .as_deref()
                .map(|constructor| &constructor.variant)
            {
                // A constant, maybe of another module.
                Some(ValueConstructorVariant::ModuleConstant { literal, .. }) => {
                    self.push_constant_as(instructions, literal, &type_::int());
                }
                Some(ValueConstructorVariant::LocalVariable { location, .. }) => {
                    self.push_local_variable(instructions, scope, name, *location);
                }
                Some(
                    ValueConstructorVariant::ModuleFn { .. }
                    | ValueConstructorVariant::Record { .. },
                )
                | None => panic!("the size {name} should be a constant or a local variable"),
            },
            BitArraySize::Block { inner, .. } => {
                self.push_bit_array_size(instructions, scope, inner)
            }
            BitArraySize::BinaryOperator {
                operator,
                left,
                right,
                location,
            } => {
                self.push_bit_array_size(instructions, scope, left);
                self.push_bit_array_size(instructions, scope, right);
                match operator {
                    IntOperator::Add => {
                        self.int_operation(instructions, IntOperation::Add, location.start);
                    }
                    IntOperator::Subtract => {
                        self.int_operation(instructions, IntOperation::Sub, location.start);
                    }
                    IntOperator::Multiply => {
                        self.int_operation(instructions, IntOperation::Mul, location.start);
                    }
                    IntOperator::Divide => {
                        let operation = IntOperation::Div(self.size_division_locals());
                        self.int_operation(instructions, operation, location.start);
                    }
                    IntOperator::Remainder => {
                        let operation = IntOperation::Rem(self.size_division_locals());
                        self.int_operation(instructions, operation, location.start);
                    }
                };
            }
        }
    }

    /// The locals for the operands of a division of sizes.
    fn size_division_locals(&mut self) -> Option<DivisionLocals> {
        let ProgramInt::Machine(int) = self.context_int() else {
            return None;
        };
        Some(DivisionLocals {
            dividend: self.wasm_local(int.val_type()),
            divisor: self.wasm_local(int.val_type()),
        })
    }

    /// Returns `true` if an integer of `size` bits may not fit in an `Int`,
    /// `false` otherwise.
    fn size_may_not_fit(&self, size: SegmentSize, signed: bool) -> bool {
        let int_bits = match self.context_int() {
            ProgramInt::Machine(int) => int.bits() as u64,
            ProgramInt::Big => return false,
        };
        match size {
            SegmentSize::Constant(size) if signed => size > int_bits,
            SegmentSize::Constant(size) => size >= int_bits,
            SegmentSize::Local(_) => true,
        }
    }

    /// Does `if_not_fit` when the integer of the `size` bits of `segment`
    /// does not fit in the `Int`.
    fn check_int_fits(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        size: SegmentSize,
        endianness: Endianness,
        segment: &TypedPatternBitArraySegment,
        if_not_fit: IntDoesNotFit,
    ) {
        let fits = self.function_runtime(
            BIT_ARRAY_MODULE,
            "bit_array_int_fits",
            vec![
                type_::bit_array(),
                self.machine_int(),
                self.machine_int(),
                type_::bool(),
                type_::bool(),
                self.machine_int(),
            ],
            type_::bool(),
        );
        push_read_arguments(instructions, matching, size);
        let ProgramInt::Machine(int) = self.context_int() else {
            unreachable!("an integer that does not fit in an Int of any size")
        };
        let width = int.bits() - 1;
        push_is_little(instructions, endianness);
        let _ = instructions
            .bool_const(segment.signed())
            .int_const(&width.into())
            .call(fits)
            .bool_not();
        self.int_does_not_fit(instructions, matching, segment, if_not_fit);
    }

    /// Does `if_not_fit` when the `Bool` on the stack is `True`: the integer of
    /// `segment` does not fit in the `Int`.
    fn int_does_not_fit(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &BitArrayMatch<'_>,
        segment: &TypedPatternBitArraySegment,
        if_not_fit: IntDoesNotFit,
    ) {
        let _ = match if_not_fit {
            IntDoesNotFit::FailMatch => instructions.br_if(matching.match_.fail_target),
            IntDoesNotFit::Overflow => instructions.if_(|then_| {
                self.int_overflow_failure_at_start(then_, segment.location.start);
            }),
        };
    }

    /// The largest `Int`, which is larger than the number of bits of any bit
    /// array.
    fn int_max(&self) -> u64 {
        match self.base.int {
            MachineInt::I32 => i32::MAX as u64,
            MachineInt::I64 => i64::MAX as u64,
        }
    }

    /// Moves the position after a segment of `size` bits.
    fn advance(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut BitArrayMatch<'_>,
        size: SegmentSize,
    ) {
        match size {
            SegmentSize::Constant(size) => {
                matching.position.constant = (matching.position.constant + size).min(self.int_max())
            }
            SegmentSize::Local(size) => {
                matching.position.local = Some(match matching.position.local {
                    None => size,
                    Some(position) => {
                        let local = self.wasm_local(self.base.int.val_type());
                        let _ = instructions
                            .local_get(position)
                            .local_get(size)
                            .int_add()
                            .local_set(local);
                        local
                    }
                });
            }
        }
    }
}

/// Fails the match when the bit array does not have `size` bits from the
/// position, or more of them after the `last` segment. The bits after
/// the position are compared, as the position is not after the end.
fn check_room(
    instructions: &mut Instructions<'_, '_>,
    matching: &BitArrayMatch<'_>,
    size: SegmentSize,
    last: bool,
) {
    let _ = instructions.local_get(matching.size);
    if matching.position.constant > 0 || matching.position.local.is_some() {
        push_position(instructions, &matching.position);
        let _ = instructions.int_sub();
    }
    push_size(instructions, size);
    let _ = if last {
        instructions.int_ne()
    } else {
        instructions.int_lt()
    };
    let _ = instructions.br_if(matching.match_.fail_target);
}

/// Pushes the arguments of a `bit_array_read_*` function: the bit array,
/// the position and the size.
fn push_read_arguments(
    instructions: &mut Instructions<'_, '_>,
    matching: &BitArrayMatch<'_>,
    size: SegmentSize,
) {
    push_bits_at(instructions, matching);
    push_size(instructions, size);
}

/// Pushes the bit array of a pattern and the position.
fn push_bits_at(instructions: &mut Instructions<'_, '_>, matching: &BitArrayMatch<'_>) {
    let _ = instructions.local_get(matching.bits);
    push_position(instructions, &matching.position);
}

fn push_position(instructions: &mut Instructions<'_, '_>, position: &Position) {
    match position.local {
        None => {
            let _ = instructions.int_const(&position.constant.into());
        }
        Some(local) => {
            let _ = instructions.local_get(local);
            if position.constant > 0 {
                let _ = instructions.int_const(&position.constant.into()).int_add();
            }
        }
    }
}

/// Whether `segment` is a literal whose bits are compared with the bits of
/// the other literals: a string, or an integer of a constant size that has
/// its value.
fn is_literal_segment(segment: &TypedPatternBitArraySegment) -> bool {
    match segment.value.as_ref() {
        Pattern::String { .. } => true,
        Pattern::Int { int_value, .. } => {
            let size = match segment.size() {
                None => Some(BigInt::from(8)),
                Some(Pattern::BitArraySize(size)) => {
                    size.compile_time_number().map(|size| size * segment.unit())
                }
                Some(_) => None,
            };
            size.and_then(|size| size.to_u64()).is_some_and(|size| {
                size <= MAX_LITERAL_INT_SIZE && fits(int_value, size, segment.signed())
            })
        }
        Pattern::Float { .. }
        | Pattern::Variable { .. }
        | Pattern::BitArraySize(_)
        | Pattern::Assign { .. }
        | Pattern::Discard { .. }
        | Pattern::List { .. }
        | Pattern::Constructor { .. }
        | Pattern::Tuple { .. }
        | Pattern::BitArray { .. }
        | Pattern::StringPrefix { .. }
        | Pattern::Invalid { .. } => false,
    }
}

/// Whether `value` is an `Int` literal, also with a name: `1` or `1 as x`.
fn is_int_literal(value: &TypedPattern) -> bool {
    let value = if let Pattern::Assign { pattern, .. } = value {
        pattern.as_ref()
    } else {
        value
    };
    matches!(value, Pattern::Int { .. })
}

/// Whether `value` is an integer of `size` bits.
fn fits(value: &BigInt, size: u64, signed: bool) -> bool {
    if size == 0 {
        return *value == BigInt::ZERO;
    }
    let bound = BigInt::from(1) << size;
    if signed {
        let half = &bound >> 1;
        -&half <= *value && *value < half
    } else {
        BigInt::ZERO <= *value && *value < bound
    }
}
