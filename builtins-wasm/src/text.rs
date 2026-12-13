// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2025 The Gleam contributors

use alloc::string::String;
use unicode_segmentation::{GraphemeCursor, UnicodeSegmentation};

pub fn length(s: &str) -> i64 {
    if s.is_ascii() {
        // Every ASCII character is a grapheme, except "\r\n", which is one.
        return (s.len() - s.matches("\r\n").count()) as i64;
    }
    s.graphemes(true).count() as i64
}

pub fn lowercase(s: &str) -> String {
    s.to_lowercase()
}

pub fn uppercase(s: &str) -> String {
    s.to_uppercase()
}

/// Whether a grapheme ends between two neighbor code points.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GraphemeBreak {
    Never = 0,
    Always = 1,
    /// It depends on the code points before them, as with flags, sequences of
    /// emojis and the conjuncts of Indic scripts.
    Depends = 2,
}

/// Whether a grapheme ends between `before` and `after`. A value that is not
/// a code point counts as U+FFFD.
pub fn grapheme_break(before: i64, after: i64) -> GraphemeBreak {
    let code_point = |n: i64| {
        u32::try_from(n)
            .ok()
            .and_then(char::from_u32)
            .unwrap_or(char::REPLACEMENT_CHARACTER)
    };
    let mut buffer = [0; 8];
    let middle = code_point(before).encode_utf8(&mut buffer).len();
    let end = middle + code_point(after).encode_utf8(&mut buffer[middle..]).len();
    let Ok(pair) = core::str::from_utf8(&buffer[..end]) else {
        panic!("two code points are not UTF-8")
    };
    // The text before the pair, which the cursor asks for when it needs it.
    const CONTEXT: usize = 4;
    let mut cursor = GraphemeCursor::new(CONTEXT + middle, CONTEXT + end, true);
    match cursor.is_boundary(pair, CONTEXT) {
        Ok(false) => GraphemeBreak::Never,
        Ok(true) => GraphemeBreak::Always,
        Err(_) => GraphemeBreak::Depends,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn graphemes_and_length() {
        assert_eq!(length(""), 0);
        assert_eq!(length("abc"), 3);
        assert_eq!(length("e\u{301}"), 1);
        assert_eq!(length("🇧🇷🇺🇸"), 2);
        assert_eq!(length("👨‍👩‍👧"), 1);
        assert_eq!(length("\r\n"), 1);
    }

    #[test]
    fn case() {
        assert_eq!(lowercase("ΟΔΟΣ"), "οδος");
        assert_eq!(lowercase("AbC"), "abc");
        assert_eq!(uppercase("straße"), "STRASSE");
        assert_eq!(uppercase("abc"), "ABC");
        assert_eq!(lowercase("İ"), "i\u{307}");
    }

    #[test]
    fn grapheme_breaks() {
        use GraphemeBreak::*;
        let cases = [
            ('a', 'b', Always),
            ('\r', '\n', Never),
            ('\n', '\r', Always),
            ('a', '\u{301}', Never),
            ('\u{301}', 'a', Always),
            ('\u{1100}', '\u{1161}', Never),
            ('🇧', 'a', Always),
            ('🇧', '🇷', Depends),
            ('\u{200D}', '👩', Depends),
            ('\u{200D}', 'a', Always),
            ('क', 'क', Always),
            ('\u{94D}', 'क', Depends),
        ];
        for (before, after, expected) in cases {
            let found = grapheme_break(before as i64, after as i64);
            assert_eq!(found, expected, "{before:?} {after:?}");
        }
        assert_eq!(grapheme_break(-1, 0xD800), Always);
        assert_eq!(grapheme_break(i64::MAX, 0x301), Never);
    }

    /// The code in Gleam asks only about pairs with a bigger code point.
    #[test]
    fn small_code_points_are_separate() {
        for before in 0..0x300 {
            for after in 0..0x300 {
                let expected = match (before, after) {
                    (0xD, 0xA) => GraphemeBreak::Never,
                    _ => GraphemeBreak::Always,
                };
                assert_eq!(grapheme_break(before, after), expected);
            }
        }
    }
}
