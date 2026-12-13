// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! The check that the numeric literals of the program fit in the wasm types of
//! `Int` and `Float`.

use super::*;

impl<'a> Generator<'a> {
    /// Checks that the numeric literals of the program fit in their
    /// WebAssembly types.
    pub(super) fn validate_numeric_literals(&self) -> Result<(), Error> {
        for module in self.modules {
            self.validate_module_numeric_literals(module)?;
        }
        Ok(())
    }

    fn validate_module_numeric_literals(&self, module: &TypedModule) -> Result<(), Error> {
        struct Validator {
            module: EcoString,
            int: WasmInt,
            float: WasmFloat,
            error: Option<Error>,
        }

        impl Validator {
            fn int(&mut self, location: &SrcSpan, int_value: &BigInt) {
                if self.error.is_some() {
                    return;
                }
                if !self.int.fits(int_value) {
                    self.error = Some(Error::IntLiteralOutOfRange {
                        module: self.module.clone(),
                        location: *location,
                        value: int_value.to_string().into(),
                        target: match self.int {
                            WasmInt::I32 => "I32".into(),
                            WasmInt::I64 => "I64".into(),
                        },
                    });
                }
            }

            fn float(&mut self, location: &SrcSpan, value: &EcoString) {
                if self.error.is_some() {
                    return;
                }
                if !self.float.fits(value) {
                    self.error = Some(Error::FloatLiteralOutOfRange {
                        module: self.module.clone(),
                        location: *location,
                        value: value.clone(),
                        target: match self.float {
                            WasmFloat::F32 => "F32".into(),
                            WasmFloat::F64 => "F64".into(),
                        },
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
                self.int(location, int_value);
            }

            fn visit_typed_pattern_int(
                &mut self,
                location: &'ast SrcSpan,
                _value: &'ast EcoString,
                int_value: &'ast BigInt,
            ) {
                self.int(location, int_value);
            }

            fn visit_typed_constant_int(
                &mut self,
                location: &'ast SrcSpan,
                _value: &'ast EcoString,
                int_value: &'ast BigInt,
            ) {
                self.int(location, int_value);
            }

            fn visit_typed_pattern_bit_array(
                &mut self,
                _location: &'ast SrcSpan,
                segments: &'ast [TypedPatternBitArraySegment],
            ) {
                // As in an expression, a literal segment is matched with the
                // value of its literal.
                for segment in segments {
                    if !Bits::is_literal(segment, self.float) {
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
                self.int(location, int_value);
            }

            fn visit_typed_expr_bit_array_segment(
                &mut self,
                segment: &'ast TypedExprBitArraySegment,
            ) {
                // A literal integer is written from the value of its literal,
                // which does not need to fit in an Int.
                if segment.type_.is_int() && Bits::is_literal(segment, self.float) {
                    for option in &segment.options {
                        self.visit_typed_bit_array_option(option);
                    }
                } else {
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
                    if !(segment.type_.is_int() && Bits::is_literal(segment, self.float)) {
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
                self.float(location, value);
            }

            fn visit_typed_pattern_float(
                &mut self,
                location: &'ast SrcSpan,
                value: &'ast EcoString,
            ) {
                self.float(location, value);
            }

            fn visit_typed_constant_float(
                &mut self,
                location: &'ast SrcSpan,
                value: &'ast EcoString,
                _float_value: &'ast LiteralFloatValue,
            ) {
                self.float(location, value);
            }
        }

        let mut v = Validator {
            module: module.name.clone(),
            int: self.repr.int,
            float: self.repr.float,
            error: None,
        };
        v.visit_typed_module(module);
        match v.error {
            Some(e) => Err(e),
            None => Ok(()),
        }
    }
}
