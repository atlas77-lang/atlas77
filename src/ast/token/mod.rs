//! Tokens (§1.3 to §1.7). The lexer produces a `TokenStream`; the parser reads it.

mod keyword;
mod punctuation;
pub mod symbols;

pub use keyword::Keyword;
pub use punctuation::Punctuation;

use crate::base::index::IndexVec;
use crate::base::intern::Symbol;
use crate::base::source::Span;

#[derive(Clone, Copy, PartialEq, Debug)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum TokenKind {
    /// An identifier, contextual keywords included (`global`, `is`, `mut`, `type`, `primitive`):
    /// the parser decides where they are keywords (§1.5).
    Ident(Symbol),
    /// `_` alone (§1.4, rule 3).
    Underscore,
    Keyword(Keyword),
    Literal(Literal),
    Punct(Punctuation),
    /// A block of `//!` lines (§1.2, rules 4 to 6).
    Doc(DocId),
    /// Text the lexer could not read; it has been reported.
    Error,
    EndOfFile,
}

/// A literal's value, decoded and checked by the lexer.
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Literal {
    Integer {
        value: u64,
        unsigned: bool,
    },
    /// The digits, without separators or suffix (`6.67430e-11`, `123`). They are converted when
    /// the literal's type is known, so a `float32` is rounded once, from the decimal text.
    Float {
        digits: Symbol,
    },
    Char(char),
    /// The decoded contents.
    String(Symbol),
}

crate::define_index!(
    /// A documentation block in a `TokenStream`.
    pub struct DocId;
);

/// One block of consecutive `//!` lines.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct DocBlock {
    /// The lines without their `//!` and one following space, joined by line feeds.
    pub text: String,
    pub span: Span,
    /// Only whitespace comes before the block in its file.
    pub starts_file: bool,
    /// A blank line separates the block from the next token, so it documents no declaration.
    pub blank_line_after: bool,
}

/// The tokens of one file, ending with `EndOfFile`, and the documentation blocks they refer to.
#[derive(Debug)]
pub struct TokenStream {
    pub tokens: Vec<Token>,
    pub docs: IndexVec<DocId, DocBlock>,
}
