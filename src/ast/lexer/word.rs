//! Identifiers and keywords (§1.4, §1.5).

use super::{Lexer, diagnostics};
use crate::ast::token::{Keyword, TokenKind};

impl Lexer<'_> {
    pub(super) fn lex_word(&mut self) -> TokenKind {
        let start = self.cursor.position();
        self.cursor.bump();
        self.cursor.eat_while(is_word_character);
        let text = self.cursor.slice(start, self.cursor.position());
        if text == "_" {
            return TokenKind::Underscore;
        }
        if !text.is_ascii() {
            // Reported here, then read as an identifier so the parser does not report it again.
            let span = self.span_from(start);
            self.report(diagnostics::non_ascii_identifier(span, text));
            return TokenKind::Ident(self.interner.intern(text));
        }
        let Some(keyword) = Keyword::from_text(text) else {
            return TokenKind::Ident(self.interner.intern(text));
        };
        let Some(feature) = keyword.reserved_for() else {
            return TokenKind::Keyword(keyword);
        };
        // Reported here, then read as an identifier so the parser does not report it again.
        let span = self.span_from(start);
        self.report(diagnostics::reserved_keyword(span, text, feature));
        TokenKind::Ident(self.interner.intern(text))
    }
}

/// A character the lexer keeps in a word. Identifiers are ASCII (§1.4), but any letter or digit
/// is taken, so that `température` or `12µs` is one token reported once.
pub(super) fn is_word_character(character: char) -> bool {
    character.is_alphanumeric() || character == '_'
}
