//! Character and string literals and their escapes (§1.6.3).

use super::{Lexer, diagnostics};
use crate::ast::token::{Literal, TokenKind};

/// Where an escape appears: an unknown escape is an error in a character literal and a warning
/// in a string, which keeps both characters (§1.6.3, rule 3).
#[derive(Clone, Copy, PartialEq, Eq)]
enum Quote {
    Char,
    String,
}

impl Lexer<'_> {
    pub(super) fn lex_string(&mut self, start: usize) -> TokenKind {
        self.cursor.bump();
        let mut value = String::new();
        loop {
            match self.cursor.peek() {
                None => {
                    let span = self.span(start, start + 1);
                    self.report(diagnostics::unterminated_string(span));
                    break;
                }
                Some('"') => {
                    self.cursor.bump();
                    break;
                }
                Some('\\') => self.lex_escape(&mut value, Quote::String),
                // A line ending inside a string is one line feed, whatever the file uses.
                Some('\r') if self.cursor.peek_nth(1) == Some('\n') => {
                    self.cursor.bump();
                }
                Some(character) => {
                    self.cursor.bump();
                    value.push(character);
                }
            }
        }
        TokenKind::Literal(Literal::String(self.interner.intern(&value)))
    }

    pub(super) fn lex_char(&mut self, start: usize) -> TokenKind {
        self.cursor.bump();
        let mut value = String::new();
        loop {
            match self.cursor.peek() {
                None | Some('\n') => {
                    let span = self.span(start, start + 1);
                    self.report(diagnostics::unterminated_char(span));
                    break;
                }
                Some('\'') => {
                    self.cursor.bump();
                    self.check_char_length(start, &value);
                    break;
                }
                Some('\\') => self.lex_escape(&mut value, Quote::Char),
                Some(character) => {
                    self.cursor.bump();
                    value.push(character);
                }
            }
        }
        TokenKind::Literal(Literal::Char(value.chars().next().unwrap_or('\0')))
    }

    /// A character literal holds exactly one scalar value (§1.6.3, rule 1).
    fn check_char_length(&mut self, start: usize, value: &str) {
        let span = self.span_from(start);
        match value.chars().count() {
            0 => self.report(diagnostics::empty_char(span)),
            1 => {}
            _ => self.report(diagnostics::char_too_long(span)),
        }
    }

    /// Reads one escape and appends what it stands for.
    fn lex_escape(&mut self, value: &mut String, quote: Quote) {
        let start = self.cursor.position();
        self.cursor.bump();
        let Some(letter) = self.cursor.bump() else {
            return; // the end of the file: the literal reports itself unterminated
        };
        let simple = match letter {
            'n' => Some('\n'),
            'r' => Some('\r'),
            't' => Some('\t'),
            '0' => Some('\0'),
            '\\' => Some('\\'),
            '\'' => Some('\''),
            '"' => Some('"'),
            _ => None,
        };
        if let Some(character) = simple {
            value.push(character);
            return;
        }
        match letter {
            'x' => value.push(self.lex_hex_escape(start)),
            'u' => value.push(self.lex_unicode_escape(start)),
            _ => self.unknown_escape(start, letter, value, quote),
        }
    }

    fn unknown_escape(
        &mut self,
        start: usize,
        letter: char,
        value: &mut String,
        quote: Quote,
    ) {
        let span = self.span_from(start);
        let escape = format!("\\{letter}");
        match quote {
            Quote::Char => {
                self.report(diagnostics::unknown_escape_in_char(span, &escape))
            }
            Quote::String => self
                .report(diagnostics::unknown_escape_in_string(span, &escape)),
        }
        if quote == Quote::String {
            value.push('\\');
        }
        value.push(letter);
    }

    /// `\x` and two hexadecimal digits from 00 to 7F.
    fn lex_hex_escape(&mut self, start: usize) -> char {
        let digits_start = self.cursor.position();
        for _ in 0..2 {
            if self
                .cursor
                .peek()
                .is_some_and(|character| character.is_ascii_hexdigit())
            {
                self.cursor.bump();
            }
        }
        let digits = self.cursor.slice(digits_start, self.cursor.position());
        let value = u32::from_str_radix(digits, 16)
            .ok()
            .filter(|&value| digits.len() == 2 && value <= 0x7f);
        match value.and_then(char::from_u32) {
            Some(character) => character,
            None => {
                let span = self.span_from(start);
                self.report(diagnostics::malformed_escape(
                    span,
                    "`\\x` takes two hexadecimal digits from 00 to 7F",
                ));
                char::REPLACEMENT_CHARACTER
            }
        }
    }

    /// `\u{...}`: one to six hexadecimal digits naming a scalar value.
    fn lex_unicode_escape(&mut self, start: usize) -> char {
        let shape = "`\\u` takes `{`, one to six hexadecimal digits and `}`";
        if !self.cursor.eat('{') {
            let span = self.span_from(start);
            self.report(diagnostics::malformed_escape(span, shape));
            return char::REPLACEMENT_CHARACTER;
        }
        let digits_start = self.cursor.position();
        self.cursor
            .eat_while(|character| character.is_ascii_hexdigit());
        let digits = self.cursor.slice(digits_start, self.cursor.position());
        if !self.cursor.eat('}') || digits.is_empty() || digits.len() > 6 {
            let span = self.span_from(start);
            self.report(diagnostics::malformed_escape(span, shape));
            return char::REPLACEMENT_CHARACTER;
        }
        let value = u32::from_str_radix(digits, 16).unwrap_or(u32::MAX);
        if let Some(character) = char::from_u32(value) {
            return character;
        }
        let why = if (0xd800..=0xdfff).contains(&value) {
            format!("`\\u{{{digits}}}` is a surrogate, not a character")
        } else {
            format!("`\\u{{{digits}}}` is above 10FFFF")
        };
        let span = self.span_from(start);
        self.report(diagnostics::malformed_escape(span, &why));
        char::REPLACEMENT_CHARACTER
    }
}
