//! Synchronization after a syntax error: skip tokens, keeping track of brackets, to a point
//! where parsing can resume.

use super::Parser;
use crate::ast::token::{Keyword, Punctuation, TokenKind, symbols};

/// Where to stop skipping.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Level {
    /// A statement or a match arm: after its `;`, or before the `}` closing the block.
    Statement,
    /// A member of a type or a concept.
    Member,
    /// An item.
    Item,
}

impl Parser<'_> {
    pub(super) fn recover_statement(&mut self) {
        self.recover(Level::Statement);
    }

    pub(super) fn recover_member(&mut self) {
        self.recover(Level::Member);
    }

    pub(super) fn recover_item(&mut self) {
        self.recover(Level::Item);
    }

    fn recover(&mut self, level: Level) {
        let mut depth = 0usize;
        let mut consumed = false;
        loop {
            let kind = self.peek_kind();
            if depth == 0 {
                match kind {
                    TokenKind::EndOfFile
                    | TokenKind::Punct(Punctuation::CloseBrace) => return,
                    TokenKind::Punct(Punctuation::Semicolon) => {
                        self.bump();
                        return;
                    }
                    _ if consumed
                        && level != Level::Statement
                        && self.at_declaration_start(level) =>
                    {
                        return;
                    }
                    _ => {}
                }
            }
            match kind {
                TokenKind::EndOfFile => return,
                TokenKind::Punct(
                    Punctuation::OpenBrace
                    | Punctuation::OpenParen
                    | Punctuation::OpenBracket,
                ) => depth += 1,
                TokenKind::Punct(
                    Punctuation::CloseParen | Punctuation::CloseBracket,
                ) => depth = depth.saturating_sub(1),
                TokenKind::Punct(Punctuation::CloseBrace) => {
                    depth -= 1;
                    if depth == 0 && level != Level::Statement {
                        // A body ended: the declaration it belonged to is over.
                        self.bump();
                        return;
                    }
                }
                _ => {}
            }
            self.bump();
            consumed = true;
        }
    }

    /// Whether the next token can start a declaration of this level.
    fn at_declaration_start(&self, level: Level) -> bool {
        let shared = matches!(
            self.peek_kind(),
            TokenKind::Keyword(
                Keyword::Fun
                    | Keyword::Const
                    | Keyword::ConstAssert
                    | Keyword::Public
                    | Keyword::Private
            ) | TokenKind::Punct(Punctuation::Hash)
        ) || self.at_contextual(symbols::TYPE);
        let specific = match level {
            Level::Item => {
                matches!(
                    self.peek_kind(),
                    TokenKind::Keyword(
                        Keyword::Struct
                            | Keyword::Union
                            | Keyword::Enum
                            | Keyword::Concept
                            | Keyword::Namespace
                            | Keyword::Import
                            | Keyword::Extern
                    )
                ) || self.at_contextual(symbols::GLOBAL)
                    || self.at_contextual(symbols::PRIMITIVE)
            }
            Level::Member => self.at_keyword(Keyword::Operator),
            Level::Statement => false,
        };
        shared || specific
    }
}
