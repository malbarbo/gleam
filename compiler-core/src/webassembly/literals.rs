// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The check that the numeric literals of the program fit in the wasm types of
//! `Int` and `Float`.

use super::*;

/// Checks that the numeric literals of `modules` fit in the types of `Int` and
/// `Float`.
pub(super) fn validate_numeric_literals(
    modules: &[&TypedModule],
    int: ProgramInt,
    float: WasmFloat,
) -> Result<(), Error> {
    for module in modules {
        validate_module_numeric_literals(module, int, float)?;
    }
    Ok(())
}

fn validate_module_numeric_literals(
    module: &TypedModule,
    int: ProgramInt,
    float: WasmFloat,
) -> Result<(), Error> {
    let mut validator = Validator {
        module: module.name.clone(),
        int,
        float,
        error: None,
    };
    validator.visit_typed_module(module);
    validator.error.map_or(Ok(()), Err)
}

/// The check of a module, up to its first error.
struct Validator {
    module: EcoString,
    int: ProgramInt,
    float: WasmFloat,
    error: Option<Error>,
}

impl Validator {
    fn int(&mut self, location: SrcSpan, int_value: &BigInt) {
        if self.error.is_some() {
            return;
        }
        if !self.int.fits(int_value) {
            self.error = Some(Error::IntLiteralOutOfRange {
                module: self.module.clone(),
                location,
                value: int_value.to_string().into(),
                target: self.int.name().into(),
            });
        }
    }

    /// The integers of a bit array have no code yet with an `Int` of any size.
    fn segment(&mut self, location: SrcSpan) {
        if self.error.is_none() && self.int == ProgramInt::Big {
            self.error = Some(Error::UnsupportedFeature {
                location,
                feature: "an integer in a bit array with int = \"big\"".into(),
            });
        }
    }

    fn float(&mut self, location: SrcSpan, value: &EcoString) {
        if self.error.is_some() {
            return;
        }
        if self.float.literal(value).is_none() {
            self.error = Some(Error::FloatLiteralOutOfRange {
                module: self.module.clone(),
                location,
                value: value.clone(),
                target: self.float.name().into(),
            });
        }
    }
}

impl<'ast> Visit<'ast> for Validator {
    fn visit_typed_expr_int(
        &mut self,
        location: &'ast SrcSpan,
        _type_: &'ast Arc<Type>,
        _value: &'ast EcoString,
        int_value: &'ast BigInt,
    ) {
        self.int(*location, int_value);
    }

    fn visit_typed_pattern_int(
        &mut self,
        location: &'ast SrcSpan,
        _value: &'ast EcoString,
        int_value: &'ast BigInt,
    ) {
        self.int(*location, int_value);
    }

    fn visit_typed_constant_int(
        &mut self,
        location: &'ast SrcSpan,
        _value: &'ast EcoString,
        int_value: &'ast BigInt,
    ) {
        self.int(*location, int_value);
    }

    fn visit_typed_pattern_bit_array(
        &mut self,
        _location: &'ast SrcSpan,
        segments: &'ast [TypedPatternBitArraySegment],
    ) {
        // As in an expression, a literal segment is matched with the
        // value of its literal.
        for segment in segments {
            if !LiteralBits::is_literal(segment, self.float) {
                if segment.type_.is_int() {
                    self.segment(segment.location);
                }
                self.visit_typed_pattern(&segment.value);
            }
            for option in &segment.options {
                // Nor does a size that is a literal.
                if let BitArrayOption::Size { value, .. } = option
                    && let Pattern::BitArraySize(size) = value.as_ref()
                    && size.compile_time_number().is_some()
                {
                    continue;
                }
                self.visit_typed_pattern_bit_array_option(option);
            }
        }
    }

    fn visit_typed_bit_array_size_int(
        &mut self,
        location: &'ast SrcSpan,
        _string_value: &'ast EcoString,
        int_value: &'ast BigInt,
    ) {
        self.int(*location, int_value);
    }

    fn visit_typed_expr_bit_array_segment(&mut self, segment: &'ast TypedExprBitArraySegment) {
        // A literal integer is written from the value of its literal,
        // which does not need to fit in an Int.
        if segment.type_.is_int() && LiteralBits::is_literal(segment, self.float) {
            for option in &segment.options {
                self.visit_typed_bit_array_option(option);
            }
        } else {
            if segment.type_.is_int() {
                self.segment(segment.location);
            }
            visit::visit_typed_expr_bit_array_segment(self, segment);
        }
    }

    fn visit_typed_constant_bit_array(
        &mut self,
        _location: &'ast SrcSpan,
        segments: &'ast [TypedConstantBitArraySegment],
    ) {
        // As in an expression.
        for segment in segments {
            if !(segment.type_.is_int() && LiteralBits::is_literal(segment, self.float)) {
                if segment.type_.is_int() {
                    self.segment(segment.location);
                }
                self.visit_typed_constant(&segment.value);
            }
            if let Some(size) = segment.size() {
                self.visit_typed_constant(size);
            }
        }
    }

    fn visit_typed_expr_float(
        &mut self,
        location: &'ast SrcSpan,
        _type_: &'ast Arc<Type>,
        value: &'ast EcoString,
    ) {
        self.float(*location, value);
    }

    fn visit_typed_pattern_float(&mut self, location: &'ast SrcSpan, value: &'ast EcoString) {
        self.float(*location, value);
    }

    fn visit_typed_constant_float(
        &mut self,
        location: &'ast SrcSpan,
        value: &'ast EcoString,
        _float_value: &'ast LiteralFloatValue,
    ) {
        self.float(*location, value);
    }
}
