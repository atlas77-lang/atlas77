//! Patterns (§7, Appendix A.6). They are one level deep.

use super::{Ident, Path};
use crate::ast::token::Literal;
use crate::base::source::Span;

#[derive(Clone, PartialEq, Debug)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum PatternKind {
    Wildcard,
    /// An integer (possibly negative), character or string literal.
    Literal {
        negative: bool,
        literal: Literal,
    },
    Bool(bool),
    /// A constant or a payload-free variant: `color::red`.
    Path(Path),
    /// `.red` (with `bindings: None`), `.circle(r)`, `shape::rect(w, h)`.
    Variant {
        name: VariantName,
        bindings: Option<Vec<Binding>>,
    },
    /// An identifier, which always binds (§7.1, rule 6).
    Binding(Ident),
    Error,
}

#[derive(Clone, PartialEq, Debug)]
pub enum VariantName {
    Shorthand(Ident),
    Path(Path),
}

/// One element of a variant's payload.
#[derive(Clone, Copy, PartialEq, Debug)]
pub struct Binding {
    pub kind: BindingKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum BindingKind {
    Wildcard,
    Name(Ident),
    /// `&mut name` (§7.1, rule 7).
    MutableReference(Ident),
}
