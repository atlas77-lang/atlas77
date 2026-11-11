//! The abstract syntax tree of one file: the syntax as written (CODING_GUIDELINES §3, rule 1).
//!
//! Nodes live in one arena per category and refer to each other by typed id. The parser builds
//! an `Ast` once; nothing modifies it afterwards. Every category has an `Error` kind, which the
//! parser produces where it recovered from a syntax error that it reported.

mod expr;
mod item;
mod pattern;
mod stmt;
mod ty;

pub use expr::*;
pub use item::*;
pub use pattern::*;
pub use stmt::*;
pub use ty::*;

use crate::base::index::IndexVec;
use crate::base::intern::Symbol;
use crate::base::source::{FileId, Span};

crate::define_index!(
    pub struct ItemId;
);
crate::define_index!(
    pub struct MemberId;
);
crate::define_index!(
    pub struct ExprId;
);
crate::define_index!(
    pub struct StmtId;
);
crate::define_index!(
    pub struct BlockId;
);
crate::define_index!(
    pub struct PatternId;
);
crate::define_index!(
    pub struct TypeExprId;
);

#[derive(Debug)]
pub struct Ast {
    pub file: FileId,
    /// The documentation block that opens the file (§1.2, rule 5).
    pub doc: Option<String>,
    /// `#![cfg(...)]` (§15.1).
    pub attribute: Option<Attribute>,
    /// The items at the top level of the file, in order.
    pub top_level: Vec<ItemId>,
    pub items: IndexVec<ItemId, Item>,
    pub members: IndexVec<MemberId, Member>,
    pub exprs: IndexVec<ExprId, Expr>,
    pub stmts: IndexVec<StmtId, Stmt>,
    pub blocks: IndexVec<BlockId, Block>,
    pub patterns: IndexVec<PatternId, Pattern>,
    pub types: IndexVec<TypeExprId, TypeExpr>,
}

impl Ast {
    pub fn new(file: FileId) -> Ast {
        Ast {
            file,
            doc: None,
            attribute: None,
            top_level: Vec::new(),
            items: IndexVec::new(),
            members: IndexVec::new(),
            exprs: IndexVec::new(),
            stmts: IndexVec::new(),
            blocks: IndexVec::new(),
            patterns: IndexVec::new(),
            types: IndexVec::new(),
        }
    }
}

/// An identifier as written, with its span.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Ident {
    pub name: Symbol,
    pub span: Span,
}

/// What a `let`, a `for`, a parameter or a closure parameter binds: a name, or `_`.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Name {
    Ident(Ident),
    Wildcard(Span),
}

impl Name {
    pub fn span(self) -> Span {
        match self {
            Name::Ident(ident) => ident.span,
            Name::Wildcard(span) => span,
        }
    }
}
