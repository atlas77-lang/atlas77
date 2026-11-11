//! Types and paths (§4, Appendix A.4).

use super::{ExprId, Ident, TypeExprId};
use crate::ast::token::Keyword;
use crate::base::source::Span;

#[derive(Clone, PartialEq, Debug)]
pub struct TypeExpr {
    pub kind: TypeKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum TypeKind {
    Primitive(PrimitiveType),
    /// `This` alone.
    This,
    Path(Path),
    Pointer {
        mutable: bool,
        pointee: TypeExprId,
    },
    Reference {
        mutable: bool,
        referent: TypeExprId,
    },
    Slice {
        mutable: bool,
        element: TypeExprId,
    },
    Array {
        element: TypeExprId,
        length: ExprId,
    },
    Function {
        params: Vec<FunctionTypeParam>,
        result: Option<TypeExprId>,
    },
    /// `!`.
    Never,
    /// `_`, inside constraint arguments.
    Infer,
    Paren(TypeExprId),
    Error,
}

/// Function types carry no attributes (§4.7, rule 5).
#[derive(Clone, PartialEq, Debug)]
pub struct FunctionTypeParam {
    pub kind: FunctionTypeParamKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum FunctionTypeParamKind {
    Type(TypeExprId),
    /// `Args...`.
    Pack(Ident),
}

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum PrimitiveType {
    Bool,
    Char,
    Float32,
    Float64,
    Int8,
    Int16,
    Int32,
    Int64,
    Intsz,
    Str,
    Uint8,
    Uint16,
    Uint32,
    Uint64,
    Uintsz,
    Unit,
}

impl PrimitiveType {
    pub fn from_keyword(keyword: Keyword) -> Option<PrimitiveType> {
        let primitive = match keyword {
            Keyword::Bool => PrimitiveType::Bool,
            Keyword::Char => PrimitiveType::Char,
            Keyword::Float32 => PrimitiveType::Float32,
            Keyword::Float64 => PrimitiveType::Float64,
            Keyword::Int8 => PrimitiveType::Int8,
            Keyword::Int16 => PrimitiveType::Int16,
            Keyword::Int32 => PrimitiveType::Int32,
            Keyword::Int64 => PrimitiveType::Int64,
            Keyword::Intsz => PrimitiveType::Intsz,
            Keyword::Str => PrimitiveType::Str,
            Keyword::Uint8 => PrimitiveType::Uint8,
            Keyword::Uint16 => PrimitiveType::Uint16,
            Keyword::Uint32 => PrimitiveType::Uint32,
            Keyword::Uint64 => PrimitiveType::Uint64,
            Keyword::Uintsz => PrimitiveType::Uintsz,
            Keyword::Unit => PrimitiveType::Unit,
            _ => return None,
        };
        Some(primitive)
    }

    pub fn keyword(self) -> Keyword {
        match self {
            PrimitiveType::Bool => Keyword::Bool,
            PrimitiveType::Char => Keyword::Char,
            PrimitiveType::Float32 => Keyword::Float32,
            PrimitiveType::Float64 => Keyword::Float64,
            PrimitiveType::Int8 => Keyword::Int8,
            PrimitiveType::Int16 => Keyword::Int16,
            PrimitiveType::Int32 => Keyword::Int32,
            PrimitiveType::Int64 => Keyword::Int64,
            PrimitiveType::Intsz => Keyword::Intsz,
            PrimitiveType::Str => Keyword::Str,
            PrimitiveType::Uint8 => Keyword::Uint8,
            PrimitiveType::Uint16 => Keyword::Uint16,
            PrimitiveType::Uint32 => Keyword::Uint32,
            PrimitiveType::Uint64 => Keyword::Uint64,
            PrimitiveType::Uintsz => Keyword::Uintsz,
            PrimitiveType::Unit => Keyword::Unit,
        }
    }
}

/// `a::b<T>::c`. In expressions and patterns the first segment may also be `This` or a
/// primitive type (`int32::maximum`); in types too, when more segments follow (`This::item`).
#[derive(Clone, PartialEq, Debug)]
pub struct Path {
    pub segments: Vec<PathSegment>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct PathSegment {
    pub name: SegmentName,
    pub generics: Option<GenericArgs>,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum SegmentName {
    Ident(Ident),
    This,
    Primitive(PrimitiveType),
}

#[derive(Clone, PartialEq, Debug)]
pub struct GenericArgs {
    pub args: Vec<GenericArg>,
    /// Written `::<...>`.
    pub turbofish: bool,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum GenericArg {
    Type(TypeExprId),
    /// A constant expression: `N * 2`, `16`.
    Const(ExprId),
    /// `.name = Type`, in a constraint (§9.3.2).
    Binding {
        name: Ident,
        ty: TypeExprId,
    },
    /// `Args...`.
    Pack(Ident),
}
