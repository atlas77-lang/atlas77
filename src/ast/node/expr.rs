//! Expressions (§5, §10, Appendix A.5).

use super::{
    BlockId, ExprId, GenericArgs, Ident, Name, Path, PatternId, TypeExprId,
};
use crate::ast::token::Literal;
use crate::base::source::Span;

#[derive(Clone, PartialEq, Debug)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum ExprKind {
    Literal(Literal),
    Bool(bool),
    Null,
    /// `()`.
    Unit,
    This,
    Path(Path),
    /// `.name`, a variant named by its shorthand (§5.8, rule 8).
    Variant(Ident),
    /// Kept so the printer needs no precedence and later passes can warn about missing
    /// parentheses (§5.4, rule 3).
    Paren(ExprId),
    Unary {
        op: UnaryOp,
        operand: ExprId,
    },
    Binary {
        op: BinaryOp,
        left: ExprId,
        right: ExprId,
    },
    Is {
        scrutinee: ExprId,
        pattern: PatternId,
    },
    As {
        value: ExprId,
        ty: TypeExprId,
    },
    Call {
        callee: ExprId,
        args: Vec<Argument>,
    },
    /// `receiver.name(args)` or `receiver->name(args)`: always a method (§5.9, rule 2).
    MethodCall {
        receiver: ExprId,
        arrow: bool,
        name: Ident,
        generics: Option<GenericArgs>,
        args: Vec<Argument>,
    },
    Field {
        base: ExprId,
        arrow: bool,
        name: Ident,
        generics: Option<GenericArgs>,
    },
    Index {
        base: ExprId,
        index: ExprId,
    },
    /// `e?`.
    Try(ExprId),
    /// `{}`, `{ .x = 1 }`, `geo::vec2 { .x = 1 }`.
    ObjectLiteral {
        ty: Option<Path>,
        fields: Vec<FieldInit>,
    },
    /// `{ a, b }`, a call to `new` (§5.8, rule 2).
    BraceNew {
        ty: Option<Path>,
        args: Vec<Argument>,
    },
    Array(Vec<ExprId>),
    ArrayRepeat {
        value: ExprId,
        count: ExprId,
    },
    If(If),
    Match(Match),
    Closure(Closure),
    Return(Option<ExprId>),
    Break,
    Continue,
    /// `T: C<...>`, in a `const_assert` condition (§3.9, rule 2).
    Satisfies {
        ty: TypeExprId,
        constraint: Path,
    },
    Error,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum UnaryOp {
    Negate,
    Not,
    BitNot,
    Deref,
    AddressOf,
    Move,
}

impl UnaryOp {
    pub fn text(self) -> &'static str {
        match self {
            UnaryOp::Negate => "-",
            UnaryOp::Not => "!",
            UnaryOp::BitNot => "~",
            UnaryOp::Deref => "*",
            UnaryOp::AddressOf => "&",
            UnaryOp::Move => "move ",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum BinaryOp {
    Or,
    And,
    BitOr,
    BitXor,
    BitAnd,
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    ShiftLeft,
    ShiftRight,
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
}

impl BinaryOp {
    pub fn text(self) -> &'static str {
        match self {
            BinaryOp::Or => "||",
            BinaryOp::And => "&&",
            BinaryOp::BitOr => "|",
            BinaryOp::BitXor => "^",
            BinaryOp::BitAnd => "&",
            BinaryOp::Equal => "==",
            BinaryOp::NotEqual => "!=",
            BinaryOp::Less => "<",
            BinaryOp::LessEqual => "<=",
            BinaryOp::Greater => ">",
            BinaryOp::GreaterEqual => ">=",
            BinaryOp::ShiftLeft => "<<",
            BinaryOp::ShiftRight => ">>",
            BinaryOp::Add => "+",
            BinaryOp::Subtract => "-",
            BinaryOp::Multiply => "*",
            BinaryOp::Divide => "/",
            BinaryOp::Remainder => "%",
        }
    }

    /// The precedence level of §5.4: 1 binds loosest.
    pub fn level(self) -> u8 {
        match self {
            BinaryOp::Or => 1,
            BinaryOp::And => 2,
            BinaryOp::BitOr => 3,
            BinaryOp::BitXor => 4,
            BinaryOp::BitAnd => 5,
            BinaryOp::Equal | BinaryOp::NotEqual => 6,
            BinaryOp::Less
            | BinaryOp::LessEqual
            | BinaryOp::Greater
            | BinaryOp::GreaterEqual => 7,
            BinaryOp::ShiftLeft | BinaryOp::ShiftRight => 8,
            BinaryOp::Add | BinaryOp::Subtract => 9,
            BinaryOp::Multiply | BinaryOp::Divide | BinaryOp::Remainder => 10,
        }
    }
}

/// An argument of a call or of the positional brace form.
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Argument {
    Value(ExprId),
    /// `arguments...`, a pack expanded (§9.8).
    Expansion(Ident),
}

/// `.name = value` in an object literal.
#[derive(Clone, Copy, PartialEq, Debug)]
pub struct FieldInit {
    pub name: Ident,
    pub value: ExprId,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct If {
    pub condition: ExprId,
    pub then: BlockId,
    pub otherwise: Option<Else>,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Else {
    Block(BlockId),
    /// `else if`: the nested `if` expression.
    If(ExprId),
}

#[derive(Clone, PartialEq, Debug)]
pub struct Match {
    pub scrutinee: ExprId,
    pub arms: Vec<Arm>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Arm {
    pub patterns: Vec<PatternId>,
    pub body: Body,
    pub span: Span,
}

/// The body of a match arm or a closure: `=> expression` or a block.
#[derive(Clone, Copy, PartialEq, Debug)]
pub enum Body {
    Expr(ExprId),
    Block(BlockId),
}

#[derive(Clone, PartialEq, Debug)]
pub struct Closure {
    /// `None` when no capture list is written, `Some` for `fun[...]`, even when empty.
    pub captures: Option<Vec<Capture>>,
    pub params: Vec<ClosureParam>,
    pub result: Option<TypeExprId>,
    pub body: Body,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub struct Capture {
    pub mode: CaptureMode,
    /// The captured name; `None` for `this`.
    pub name: Option<Ident>,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum CaptureMode {
    Copy,
    Move,
    Reference,
    MutableReference,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub struct ClosureParam {
    pub name: Name,
    pub ty: Option<TypeExprId>,
    pub span: Span,
}
