//! Statements and blocks (§6, Appendix A.6).

use super::{
    BinaryOp, BlockId, ConstAssert, Constant, ExprId, Name, StmtId, TypeExprId,
};
use crate::base::source::Span;

#[derive(Clone, PartialEq, Debug)]
pub struct Block {
    pub stmts: Vec<StmtId>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum StmtKind {
    Let {
        name: Name,
        ty: Option<TypeExprId>,
        value: Option<ExprId>,
    },
    Const(Constant),
    ConstAssert(ConstAssert),
    /// `place = value;`, or `place op= value;` with `op`.
    Assign {
        place: ExprId,
        op: Option<BinaryOp>,
        value: ExprId,
    },
    /// An expression statement. `semicolon` is false only for an `if` or `match` written as a
    /// statement (§6.5, rule 2).
    Expr {
        expr: ExprId,
        semicolon: bool,
    },
    While {
        condition: ExprId,
        body: BlockId,
    },
    Loop(BlockId),
    For {
        binding: Name,
        iterable: ExprId,
        body: BlockId,
    },
    Delete(ExprId),
    Block(BlockId),
    Error,
}
