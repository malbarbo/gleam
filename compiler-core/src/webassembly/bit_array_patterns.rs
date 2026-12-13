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

/// The locals of a bit array pattern while its segments are matched.
struct Matching {
    /// The bit array.
    bits: LocalId,
    /// Its size.
    size: LocalId,
    position: Position,
    fail_target: InstrSeqId,
}

impl Generator<'_> {
    /// Matches the bit array on the stack with the `segments` of `pattern`,
    /// from its first bit, see the runtime module of bit arrays: consecutive
    /// literal segments are compared with the bits of their literal, and any
    /// other one checks that the bit array has its bits before reading them.
    pub(super) fn pattern_bit_array(
        &mut self,
        locals: &Locals,
        mut scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        pattern: &TypedPattern,
        segments: &[TypedPatternBitArraySegment],
        fail_target: InstrSeqId,
    ) -> Scope {
        let mut matching = Matching {
            bits: locals.for_pattern(pattern),
            size: self.wasm_local(self.int.val_type()),
            position: Position::default(),
            fail_target,
        };
        let _ = instructions.local_set(matching.bits);
        self.push_bit_size(instructions, matching.bits);
        let _ = instructions.local_set(matching.size);
        let mut literal = Bits::default();
        let mut ends_with_literal = true;
        for (index, segment) in segments.iter().enumerate() {
            if is_literal_segment(segment) && literal.push_literal(segment, self.float) {
                ends_with_literal = true;
                continue;
            }
            ends_with_literal = false;
            if literal.size > 0 {
                self.pattern_literal(
                    instructions,
                    &mut matching,
                    std::mem::take(&mut literal),
                    false,
                );
            }
            let last = index + 1 == segments.len();
            scope = self.pattern_segment(locals, scope, instructions, &mut matching, segment, last);
        }
        if ends_with_literal {
            self.pattern_literal(instructions, &mut matching, literal, true);
        }
        scope
    }

    /// Compares the bits of the bit array at the position with `bits`, the
    /// bits of consecutive literal segments, the `last` ones of the pattern
    /// when it ends with them. The bits of a non-negative `Int` are compared
    /// with the integer that is read.
    fn pattern_literal(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut Matching,
        bits: Bits,
        last: bool,
    ) {
        let size = SegmentSize::Constant(bits.size);
        self.check_room(instructions, matching, &size, last);
        if bits.size == 0 {
            // Nothing to compare.
        } else if bits.size < instructions.int_bits() as u64 {
            let read = self.runtime_function_id(
                BIT_ARRAY_MODULE,
                "bit_array_read_int",
                vec![
                    type_::bit_array(),
                    type_::int(),
                    type_::int(),
                    type_::bool(),
                    type_::bool(),
                ],
                type_::int(),
            );
            self.push_read_arguments(instructions, matching, &size);
            let _ = instructions
                .bool_const(false)
                .bool_const(false)
                .call(read)
                .int_const(&bits.unsigned())
                .int_ne()
                .br_if(matching.fail_target);
        } else {
            let match_ = self.runtime_function_id(
                BIT_ARRAY_MODULE,
                "bit_array_match",
                vec![type_::bit_array(), type_::int(), type_::bit_array()],
                type_::bool(),
            );
            let global = self.bit_array_global(bits);
            push_bits_at(instructions, matching);
            let _ = instructions
                .global_as_non_null(global)
                .call(match_)
                .bool_not()
                .br_if(matching.fail_target);
        }
        if !last {
            self.advance(instructions, matching, size);
        }
    }

    /// Matches `segment`, which is not a literal, the `last` one of the
    /// pattern when it is.
    fn pattern_segment(
        &mut self,
        locals: &Locals,
        mut scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut Matching,
        segment: &TypedPatternBitArraySegment,
        last: bool,
    ) -> Scope {
        let type_ = &segment.type_;
        if type_.is_utf_codepoint() {
            return self.pattern_codepoint(locals, scope, instructions, matching, segment, last);
        }
        let value = segment.value.as_ref();
        if let Pattern::Assign { name, pattern, .. } = value
            && let Pattern::String { value: string, .. } = pattern.as_ref()
        {
            // The string of the literal is the value of the assignment.
            let literal = BitArraySegment {
                value: pattern.clone(),
                ..segment.clone()
            };
            let bits = Bits::of_literal(std::slice::from_ref(&literal), self.float)
                .expect("literal string segment");
            self.pattern_literal(instructions, matching, bits, last);
            let local = locals.for_pattern(value);
            let index = self.string_index(string);
            let _ = instructions.global_as_non_null(index).local_set(local);
            return scope.insert_local(name.clone(), local);
        }
        if let Pattern::Int { int_value, .. } = value
            && !self.int.fits(int_value)
        {
            // No bits that are read are the value.
            let _ = instructions.br(matching.fail_target);
            return scope;
        }
        let little = segment.endianness() == Endianness::Little;
        let size = match segment.size() {
            Some(Pattern::BitArraySize(size)) => Some(self.pattern_segment_size(
                &scope,
                instructions,
                matching,
                size,
                segment.unit(),
            )),
            Some(size) => panic!("invalid bit array segment size {size:?}"),
            None if type_.is_int() => Some(SegmentSize::Constant(8)),
            None if type_.is_float() => Some(SegmentSize::Constant(64)),
            None => None,
        };
        let size = match size {
            Some(size) => {
                self.check_room(instructions, matching, &size, last);
                size
            }
            None => {
                // The rest of the bit array, of whole bytes for `bytes`.
                let local = self.wasm_local(self.int.val_type());
                let _ = instructions.local_get(matching.size);
                push_position(instructions, &matching.position);
                let _ = instructions.int_sub().local_tee(local);
                if segment.has_bytes_option() {
                    let _ = instructions
                        .int_const(&7.into())
                        .int_and()
                        .int_eqz()
                        .bool_not()
                        .br_if(matching.fail_target);
                } else {
                    let _ = instructions.drop();
                }
                SegmentSize::Local(local)
            }
        };
        let arguments = vec![type_::bit_array(), type_::int(), type_::int()];
        // A float is read even when discarded, as it must be finite.
        if !value.is_discard() || type_.is_float() {
            // The read function, with its flags after the arguments.
            let (name, flags, result) = if type_.is_int() {
                (
                    "bit_array_read_int",
                    vec![little, segment.signed()],
                    type_::int(),
                )
            } else if type_.is_float() {
                ("bit_array_read_float", vec![little], type_::float())
            } else if type_.is_bit_array() {
                ("bit_array_read_bits", vec![], type_::bit_array())
            } else {
                panic!("invalid bit array segment type {type_:?}")
            };
            if type_.is_int()
                && self.read_can_overflow(instructions.int_bits(), value, &size, segment.signed())
            {
                self.check_int_fits(instructions, matching, &size, little, segment);
            }
            self.push_read_arguments(instructions, matching, &size);
            let mut arguments = arguments;
            for flag in flags {
                arguments.push(type_::bool());
                let _ = instructions.bool_const(flag);
            }
            let read = self.runtime_function_id(BIT_ARRAY_MODULE, name, arguments, result);
            let _ = instructions.call(read);
            if type_.is_float() {
                // It is finite when subtracting it from itself gives 0.
                let float = self.wasm_local(self.float.val_type());
                let _ = instructions
                    .local_tee(float)
                    .local_get(float)
                    .float_sub()
                    .float_const("0.0")
                    .float_ne()
                    .br_if(matching.fail_target)
                    .local_get(float);
            }
            if let Pattern::Float { value, .. } = value {
                // A float is equal to the literal when its bits are, so 0.0
                // and -0.0 are different.
                let value = self.float.literal_value(value);
                let _ = match self.float {
                    FloatType::F32 => instructions
                        .float_reinterpret()
                        .i32_const((value as f32).to_bits() as i32)
                        .i32_ne(),
                    FloatType::F64 => instructions
                        .float_reinterpret()
                        .i64_const(value.to_bits() as i64)
                        .i64_ne(),
                };
                let _ = instructions.br_if(matching.fail_target);
            } else {
                scope = self._pattern(locals, scope, instructions, value, matching.fail_target);
            }
        }
        if !last {
            self.advance(instructions, matching, size);
        }
        scope
    }

    /// Matches the code point `segment`, whose size is the size of the code
    /// point that is read.
    fn pattern_codepoint(
        &mut self,
        locals: &Locals,
        mut scope: Scope,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut Matching,
        segment: &TypedPatternBitArraySegment,
        last: bool,
    ) -> Scope {
        let write = Write::of(segment);
        let read = match write {
            Write::CodepointUtf8 => "bit_array_read_codepoint_utf8",
            Write::CodepointUtf16(_) => "bit_array_read_codepoint_utf16",
            Write::CodepointUtf32(_) => "bit_array_read_codepoint_utf32",
            Write::Int(_)
            | Write::Float(_)
            | Write::Bits
            | Write::Utf8
            | Write::Utf16(_)
            | Write::Utf32(_) => panic!("invalid code point segment {write:?}"),
        };
        let mut arguments = vec![type_::bit_array(), type_::int()];
        push_bits_at(instructions, matching);
        if let Some(little) = write.little() {
            arguments.push(type_::bool());
            let _ = instructions.bool_const(little);
        }
        let read = self.runtime_function_id(BIT_ARRAY_MODULE, read, arguments, type_::int());
        let codepoint = self.wasm_local(self.int.val_type());
        let _ = instructions
            .call(read)
            .local_tee(codepoint)
            .int_const(&0.into())
            .int_lt()
            .br_if(matching.fail_target);
        let size = if let Write::CodepointUtf32(_) = write {
            SegmentSize::Constant(32)
        } else {
            let local = self.wasm_local(self.int.val_type());
            push_codepoint_size(instructions, codepoint, true, write);
            let _ = instructions.local_set(local);
            SegmentSize::Local(local)
        };
        if last {
            self.check_room(instructions, matching, &size, true);
        }
        if !segment.value.is_discard() {
            let _ = instructions.local_get(codepoint).int_to_i32();
            scope = self._pattern(
                locals,
                scope,
                instructions,
                &segment.value,
                matching.fail_target,
            );
        }
        if !last {
            self.advance(instructions, matching, size);
        }
        scope
    }

    /// The size in bits of a segment of `size` in `unit`s, in a local that
    /// fails the match when it is negative, unless it is constant.
    fn pattern_segment_size(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        matching: &Matching,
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
                    let _ = instructions.bool_const(true).br_if(matching.fail_target);
                    SegmentSize::Constant(0)
                }
            };
        }
        let local = self.wasm_local(self.int.val_type());
        self.bit_array_size(scope, instructions, size);
        if unit != 1 {
            let _ = instructions.int_const(&unit.into());
            self.size_operation(instructions, IntOperation::Mul, size.location());
        }
        let _ = instructions
            .local_tee(local)
            .int_const(&0.into())
            .int_lt()
            .br_if(matching.fail_target);
        SegmentSize::Local(local)
    }

    /// `[Int Int] -> [Int]`: `operation` in the size of a segment at
    /// `location`, checked there when the module checks.
    pub(super) fn size_operation(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        operation: IntOperation,
        location: SrcSpan,
    ) {
        if self.checks_int_overflow() {
            self.checked_int_operation(instructions, operation, location.start);
        } else {
            let _ = match operation {
                IntOperation::Add => instructions.int_add(),
                IntOperation::Sub => instructions.int_sub(),
                IntOperation::Mul => instructions.int_mul(),
                IntOperation::Div => unreachable!("a division in a size is not checked"),
            };
        }
    }

    /// The value of `size`, with the operators of `Int`.
    fn bit_array_size(
        &mut self,
        scope: &Scope,
        instructions: &mut Instructions<'_, '_>,
        size: &TypedBitArraySize,
    ) {
        match size {
            BitArraySize::Int { int_value, .. } => {
                let _ = instructions.int_const(int_value);
            }
            BitArraySize::Variable {
                name, constructor, ..
            } => match constructor
                .as_deref()
                .map(|constructor| &constructor.variant)
            {
                // A constant, maybe of another module.
                Some(ValueConstructorVariant::ModuleConstant { literal, .. }) => {
                    self.constant_value(instructions, literal, &type_::int());
                }
                Some(ValueConstructorVariant::LocalVariable { location, .. }) => {
                    let location = Some(*location);
                    self.expression_var(scope, instructions, name, &type_::int(), location);
                }
                _ => self.expression_var(scope, instructions, name, &type_::int(), None),
            },
            BitArraySize::Block { inner, .. } => self.bit_array_size(scope, instructions, inner),
            BitArraySize::BinaryOperator {
                operator,
                left,
                right,
                location,
            } => {
                self.bit_array_size(scope, instructions, left);
                self.bit_array_size(scope, instructions, right);
                let _ = match operator {
                    IntOperator::Add => {
                        self.size_operation(instructions, IntOperation::Add, *location);
                        instructions
                    }
                    IntOperator::Subtract => {
                        self.size_operation(instructions, IntOperation::Sub, *location);
                        instructions
                    }
                    IntOperator::Multiply => {
                        self.size_operation(instructions, IntOperation::Mul, *location);
                        instructions
                    }
                    IntOperator::Divide | IntOperator::Remainder => {
                        let dividend = self.wasm_local(self.int.val_type());
                        let divisor = self.wasm_local(self.int.val_type());
                        if *operator == IntOperator::Divide {
                            instructions.int_div(dividend, divisor)
                        } else {
                            instructions.int_rem(dividend, divisor)
                        }
                    }
                };
            }
        }
    }

    /// Fails the match when the bit array does not have `size` bits from the
    /// position, or more of them after the `last` segment. The bits after
    /// the position are compared, as the position is not after the end.
    fn check_room(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &Matching,
        size: &SegmentSize,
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
        let _ = instructions.br_if(matching.fail_target);
    }

    /// Returns `true` if the module checks `Int` overflow and the integer of
    /// `size` bits that `value` binds may not fit in an `Int` of `int_bits`,
    /// `false` otherwise. A literal that is read does not match when it does
    /// not fit.
    fn read_can_overflow(
        &self,
        int_bits: i32,
        value: &TypedPattern,
        size: &SegmentSize,
        signed: bool,
    ) -> bool {
        let int_bits = int_bits as u64;
        self.checks_int_overflow()
            && !matches!(value, Pattern::Int { .. })
            && match size {
                SegmentSize::Constant(size) if signed => *size > int_bits,
                SegmentSize::Constant(size) => *size >= int_bits,
                SegmentSize::Local(_) => true,
            }
    }

    /// Fails with an `Int` overflow at `segment` when the integer of its
    /// `size` bits does not fit in the `Int`.
    fn check_int_fits(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &Matching,
        size: &SegmentSize,
        little: bool,
        segment: &TypedPatternBitArraySegment,
    ) {
        let fits = self.runtime_function_id(
            BIT_ARRAY_MODULE,
            "bit_array_int_fits",
            vec![
                type_::bit_array(),
                type_::int(),
                type_::int(),
                type_::bool(),
                type_::bool(),
                type_::int(),
            ],
            type_::bool(),
        );
        self.push_read_arguments(instructions, matching, size);
        let width = instructions.int_bits() - 1;
        let _ = instructions
            .bool_const(little)
            .bool_const(segment.signed())
            .int_const(&width.into())
            .call(fits)
            .bool_not()
            .if_(InstrSeqType::Simple(None), |then_| {
                self.int_overflow_failure_at_start(then_, segment.location.start);
            });
    }

    /// Pushes the arguments of a `bit_array_read_*` function: the bit array,
    /// the position and the size.
    fn push_read_arguments(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &Matching,
        size: &SegmentSize,
    ) {
        push_bits_at(instructions, matching);
        push_size(instructions, size);
    }

    /// The largest `Int`, which is larger than the number of bits of any bit
    /// array.
    fn int_max(&self) -> u64 {
        match self.int {
            IntType::I32 => i32::MAX as u64,
            IntType::I64 => i64::MAX as u64,
        }
    }

    /// Moves the position after a segment of `size` bits.
    fn advance(
        &mut self,
        instructions: &mut Instructions<'_, '_>,
        matching: &mut Matching,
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
                        let local = self.wasm_local(self.int.val_type());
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

/// Pushes the size in bits of the code point of `codepoint`, an `Int` or a
/// `UtfCodepoint`, in the UTF-8 or UTF-16 of `write`: one unit, and one more
/// from each limit.
pub(super) fn push_codepoint_size(
    instructions: &mut Instructions<'_, '_>,
    codepoint: LocalId,
    is_int: bool,
    write: Write,
) {
    let (limits, unit): (&[i32], i32) = if let Write::CodepointUtf8 = write {
        (&[0x80, 0x800, 0x10000], 8)
    } else {
        (&[0x10000], 16)
    };
    let _ = instructions.i32_const(1);
    for limit in limits {
        let _ = instructions.local_get(codepoint);
        if is_int {
            let _ = instructions.int_to_i32();
        }
        let _ = instructions.i32_const(*limit).i32_ge_s().i32_add();
    }
    let _ = instructions.i32_const(unit).i32_mul().i32_to_int();
}

/// Pushes the bit array of a pattern and the position.
fn push_bits_at(instructions: &mut Instructions<'_, '_>, matching: &Matching) {
    let _ = instructions.local_get(matching.bits);
    push_position(instructions, &matching.position);
}

pub(super) fn push_size(instructions: &mut Instructions<'_, '_>, size: &SegmentSize) {
    let _ = match size {
        SegmentSize::Constant(size) => instructions.int_const(&(*size).into()),
        SegmentSize::Local(size) => instructions.local_get(*size),
    };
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

/// Whether `value` is an integer of `size` bits.
pub(super) fn fits(value: &BigInt, size: u64, signed: bool) -> bool {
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
