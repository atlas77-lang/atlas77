//! Integer and floating-point literals (§1.6.1, §1.6.2, Appendix A.1).

use super::word::is_word_character;
use super::{Lexer, diagnostics};
use crate::ast::token::{Literal, TokenKind};

#[derive(Clone, Copy)]
enum Base {
    Hexadecimal,
    Octal,
    Binary,
}

impl Base {
    fn from_prefix_letter(letter: char) -> Option<Base> {
        match letter.to_ascii_lowercase() {
            'x' => Some(Base::Hexadecimal),
            'o' => Some(Base::Octal),
            'b' => Some(Base::Binary),
            _ => None,
        }
    }

    fn radix(self) -> u32 {
        match self {
            Base::Hexadecimal => 16,
            Base::Octal => 8,
            Base::Binary => 2,
        }
    }

    fn name(self) -> &'static str {
        match self {
            Base::Hexadecimal => "hexadecimal",
            Base::Octal => "octal",
            Base::Binary => "binary",
        }
    }
}

impl Lexer<'_> {
    pub(super) fn lex_number(&mut self, start: usize) -> TokenKind {
        let prefix = self
            .cursor
            .peek_nth(1)
            .filter(|_| self.cursor.peek() == Some('0'));
        match prefix.and_then(Base::from_prefix_letter) {
            Some(base) => self.lex_based(start, base),
            None => self.lex_decimal(start),
        }
    }

    /// `0x1F`, `0o17`, `0b1010`, each with an optional `u`.
    fn lex_based(&mut self, start: usize, base: Base) -> TokenKind {
        self.cursor.bump();
        let letter = self.cursor.bump().unwrap_or('x');
        if letter.is_ascii_uppercase() {
            let span = self.span_from(start);
            let written =
                self.cursor.slice(start, self.cursor.position()).to_owned();
            self.report(diagnostics::uppercase_prefix(span, &written));
        }
        let digits_start = self.cursor.position();
        self.cursor.eat_while(is_word_character);
        let body = self.cursor.slice(digits_start, self.cursor.position());
        let (digits, unsigned) = match body.strip_suffix('u') {
            Some(digits) => (digits, true),
            None => (body, false),
        };
        let value = self.based_value(start, digits_start, digits, base);
        TokenKind::Literal(Literal::Integer { value, unsigned })
    }

    /// Checks the digits of a based literal and computes its value; 0 after an error.
    fn based_value(
        &mut self,
        start: usize,
        digits_start: usize,
        digits: &str,
        base: Base,
    ) -> u64 {
        let digits_end = digits_start + digits.len();
        if let Some(index) = digits.find(|character: char| {
            !character.is_ascii_hexdigit() && character != '_'
        }) {
            let suffix = &digits[index..];
            let span = self.span(digits_start + index, digits_end);
            self.report(diagnostics::invalid_suffix(span, suffix));
            return 0;
        }
        if let Some(index) = digits.find(|character: char| {
            character != '_' && !character.is_digit(base.radix())
        }) {
            let digit = digits[index..].chars().next().unwrap_or('0');
            let span =
                self.span(digits_start + index, digits_start + index + 1);
            self.report(diagnostics::invalid_digit(span, digit, base.name()));
            return 0;
        }
        if !digits.contains(|character: char| character.is_ascii_hexdigit()) {
            let span = self.span(start, digits_end);
            let prefix = self.cursor.slice(start, digits_start).to_owned();
            self.report(diagnostics::missing_digits(span, &prefix));
            return 0;
        }
        if !self.check_separators(digits, digits_start) {
            return 0;
        }
        self.integer_value(start, digits_end, digits, base.radix())
    }

    /// `1_000`, `1.5`, `6.674_30e-11`, `1e9`, `123f`, `42u`.
    fn lex_decimal(&mut self, start: usize) -> TokenKind {
        let mut groups = vec![self.eat_digit_group()];
        let mut is_float = false;
        let fraction_follows = self.cursor.peek() == Some('.')
            && self
                .cursor
                .peek_nth(1)
                .is_some_and(|character| character.is_ascii_digit());
        if fraction_follows {
            self.cursor.bump();
            groups.push(self.eat_digit_group());
            is_float = true;
        }
        if self.exponent_follows() {
            self.cursor.bump();
            if !self.cursor.eat('+') {
                self.cursor.eat('-');
            }
            groups.push(self.eat_digit_group());
            is_float = true;
        }
        let number_end = self.cursor.position();
        let suffix_start = number_end;
        self.cursor.eat_while(is_word_character);
        let suffix = self.cursor.slice(suffix_start, self.cursor.position());
        let separators_valid =
            groups.into_iter().all(|(group_start, group_end)| {
                let group = self.cursor.slice(group_start, group_end);
                self.check_separators(group, group_start)
            });
        match (suffix, is_float) {
            ("", true) | ("f", _) => self.float_literal(start, number_end),
            ("", false) | ("u", false) => {
                let digits = self.cursor.slice(start, number_end);
                let value = if separators_valid {
                    self.integer_value(start, number_end, digits, 10)
                } else {
                    0
                };
                TokenKind::Literal(Literal::Integer {
                    value,
                    unsigned: suffix == "u",
                })
            }
            _ => {
                let span = self.span(suffix_start, self.cursor.position());
                let suffix = suffix.to_owned();
                self.report(diagnostics::invalid_suffix(span, &suffix));
                TokenKind::Literal(Literal::Integer {
                    value: 0,
                    unsigned: false,
                })
            }
        }
    }

    /// Digits and separators; returns where they start and end.
    fn eat_digit_group(&mut self) -> (usize, usize) {
        let start = self.cursor.position();
        self.cursor.eat_while(|character| {
            character.is_ascii_digit() || character == '_'
        });
        (start, self.cursor.position())
    }

    /// `e` or `E`, an optional sign, then a digit.
    fn exponent_follows(&self) -> bool {
        if !matches!(self.cursor.peek(), Some('e' | 'E')) {
            return false;
        }
        match self.cursor.peek_nth(1) {
            Some('+' | '-') => self
                .cursor
                .peek_nth(2)
                .is_some_and(|character| character.is_ascii_digit()),
            next => next.is_some_and(|character| character.is_ascii_digit()),
        }
    }

    fn float_literal(&mut self, start: usize, number_end: usize) -> TokenKind {
        let digits: String = self
            .cursor
            .slice(start, number_end)
            .chars()
            .filter(|&character| character != '_')
            .collect();
        TokenKind::Literal(Literal::Float {
            digits: self.interner.intern(&digits),
        })
    }

    /// One `_` may separate two digits; anywhere else it is an error (§1.6.1, rule 1).
    /// Reports the first misplaced one and returns whether all were valid.
    fn check_separators(&mut self, group: &str, group_start: usize) -> bool {
        let bytes = group.as_bytes();
        let misplaced = (0..bytes.len()).find(|&index| {
            bytes[index] == b'_'
                && (index == 0
                    || index + 1 == bytes.len()
                    || bytes[index + 1] == b'_')
        });
        let Some(index) = misplaced else {
            return true;
        };
        let span = self.span(group_start + index, group_start + index + 1);
        self.report(diagnostics::misplaced_separator(span));
        false
    }

    /// The value of checked digits; reports a value above `u64::MAX` (§1.6.1, rule 3).
    fn integer_value(
        &mut self,
        start: usize,
        end: usize,
        digits: &str,
        radix: u32,
    ) -> u64 {
        let value = digits
            .chars()
            .filter_map(|character| character.to_digit(radix))
            .try_fold(0u64, |value, digit| {
                value
                    .checked_mul(u64::from(radix))?
                    .checked_add(u64::from(digit))
            });
        value.unwrap_or_else(|| {
            let span = self.span(start, end);
            self.report(diagnostics::integer_too_large(span));
            0
        })
    }
}
