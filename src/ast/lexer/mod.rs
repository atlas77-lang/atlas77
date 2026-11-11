//! The lexer (§1): text to tokens. It never stops at an error: it reports it, produces an
//! `Error` token or a best-effort literal, and goes on.

mod cursor;
mod diagnostics;
mod number;
mod text;
mod trivia;
mod word;

use crate::ast::token::{
    DocBlock, DocId, Punctuation, Token, TokenKind, TokenStream,
};
use crate::base::diagnostics::{Diagnostic, DiagnosticSink};
use crate::base::index::IndexVec;
use crate::base::intern::Interner;
use crate::base::source::{FileId, Span};
use cursor::Cursor;

/// Splits a file's text into tokens, ending with `EndOfFile`.
pub fn lex(
    file: FileId,
    text: &str,
    interner: &mut Interner,
    diagnostics: &mut DiagnosticSink,
) -> TokenStream {
    let lexer = Lexer {
        cursor: Cursor::new(text),
        file,
        interner,
        diagnostics,
        tokens: Vec::new(),
        docs: IndexVec::new(),
        open_doc: None,
    };
    lexer.run()
}

struct Lexer<'a> {
    cursor: Cursor<'a>,
    file: FileId,
    interner: &'a mut Interner,
    diagnostics: &'a mut DiagnosticSink,
    tokens: Vec<Token>,
    docs: IndexVec<DocId, DocBlock>,
    /// The last documentation block, while no token has followed it yet: a blank line seen
    /// before the next token marks it as documenting no declaration.
    open_doc: Option<DocId>,
}

impl Lexer<'_> {
    fn run(mut self) -> TokenStream {
        loop {
            self.skip_trivia();
            if self.cursor.is_at_end() {
                let end = self.cursor.position();
                self.push(TokenKind::EndOfFile, end);
                break;
            }
            self.lex_token();
        }
        TokenStream {
            tokens: self.tokens,
            docs: self.docs,
        }
    }

    fn lex_token(&mut self) {
        self.open_doc = None;
        let start = self.cursor.position();
        let Some(character) = self.cursor.peek() else {
            return;
        };
        let kind = match character {
            '_' => self.lex_word(),
            '0'..='9' => self.lex_number(start),
            '"' => self.lex_string(start),
            '\'' => self.lex_char(start),
            // Any letter, so a non-ASCII identifier is one token with one error (§1.4, rule 2).
            _ if character.is_alphabetic() => self.lex_word(),
            _ => self.lex_punct(start),
        };
        self.push(kind, start);
    }

    fn lex_punct(&mut self, start: usize) -> TokenKind {
        let Some(punct) = Punctuation::longest_prefix(self.cursor.rest())
        else {
            let character = self.cursor.bump().unwrap_or_default();
            let span = self.span_from(start);
            self.report(diagnostics::invalid_character(span, character));
            return TokenKind::Error;
        };
        self.cursor.eat_str(punct.text());
        let Some(feature) = punct.reserved_for() else {
            return TokenKind::Punct(punct);
        };
        let span = self.span_from(start);
        let diagnostic = match punct {
            Punctuation::LeftArrow => diagnostics::reserved_left_arrow(span),
            _ => diagnostics::reserved_token(span, punct.text(), feature),
        };
        self.report(diagnostic);
        TokenKind::Error
    }

    fn push(&mut self, kind: TokenKind, start: usize) {
        let span = self.span_from(start);
        self.tokens.push(Token { kind, span });
    }

    /// The span from `start` to the cursor.
    fn span_from(&self, start: usize) -> Span {
        self.span(start, self.cursor.position())
    }

    fn span(&self, start: usize, end: usize) -> Span {
        let offset = |position: usize| {
            u32::try_from(position)
                .expect("the source map checked the file size")
        };
        Span::new(self.file, offset(start), offset(end))
    }

    fn report(&mut self, diagnostic: Diagnostic) {
        self.diagnostics.push(diagnostic);
    }
}

#[cfg(test)]
mod tests;
