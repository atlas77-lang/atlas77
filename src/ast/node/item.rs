//! Items, members and what they share (§3, Appendix A.3).

use super::{BlockId, ExprId, Ident, ItemId, MemberId, Name, Path, TypeExprId};
use crate::base::intern::Symbol;
use crate::base::source::Span;

#[derive(Clone, PartialEq, Debug)]
pub struct Item {
    pub doc: Option<String>,
    pub attributes: Vec<Attribute>,
    pub visibility: Option<(Visibility, Span)>,
    /// `extern`, with its language string when written: `extern "C"`.
    pub extern_abi: Option<ExternAbi>,
    pub kind: ItemKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum ItemKind {
    Function(Function),
    Struct(TypeBody),
    Union(TypeBody),
    Enum(Enum),
    Concept(Concept),
    Const(Constant),
    Global(Global),
    TypeAlias(TypeAlias),
    Namespace(Namespace),
    Import(Import),
    ConstAssert(ConstAssert),
    Primitive(PrimitiveBlock),
    Error,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Visibility {
    Public,
    Private,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct ExternAbi {
    pub span: Span,
    pub language: Option<Symbol>,
}

/// `#[name]`, `#[name(arguments)]` (§15.1). Arguments are expressions, a named one written
/// `.name = value`; pass 4 checks them against the directive.
#[derive(Clone, PartialEq, Debug)]
pub struct Attribute {
    pub name: Ident,
    /// `None` for `#[name]`, `Some` for `#[name(...)]`, even when empty.
    pub arguments: Option<Vec<AttributeArgument>>,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub struct AttributeArgument {
    pub name: Option<Ident>,
    pub value: ExprId,
}

/// A function, a method, a concept requirement or an `extern` function (§3.2).
#[derive(Clone, PartialEq, Debug)]
pub struct Function {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub params: Vec<Param>,
    pub result: Option<DeclaredType>,
    /// `None` when the body is `;`.
    pub body: Option<BlockId>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct GenericParam {
    pub name: Ident,
    pub kind: GenericParamKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum GenericParamKind {
    /// `T`, `T: C1 + C2`.
    Type { constraints: Vec<Path> },
    /// `const N: uintsz`.
    Const { ty: TypeExprId },
    /// `Args...`.
    Pack,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Param {
    pub attributes: Vec<Attribute>,
    pub kind: ParamKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Debug)]
pub enum ParamKind {
    Receiver(Receiver),
    /// `name: Type`.
    Typed {
        name: Name,
        ty: TypeExprId,
    },
    /// `arguments: Args...`, a pack parameter.
    Pack {
        name: Name,
        pack: Ident,
    },
    /// `...`, C's variadic list.
    CVariadic,
}

/// `this`, `&this`, `&mut this` (§3.6, rule 1).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Receiver {
    Value,
    Reference,
    MutableReference,
}

/// A result type or an alias target: a type, or `_: Constraint`, some type satisfying it.
#[derive(Clone, PartialEq, Debug)]
pub enum DeclaredType {
    Type(TypeExprId),
    Satisfying { underscore: Span, constraint: Path },
}

/// The body of a struct or a union.
#[derive(Clone, PartialEq, Debug)]
pub struct TypeBody {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub members: Vec<MemberId>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Enum {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    /// `: T`.
    pub tag: Option<TypeExprId>,
    pub variants: Vec<Variant>,
    pub members: Vec<MemberId>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Variant {
    pub doc: Option<String>,
    pub attributes: Vec<Attribute>,
    pub name: Ident,
    pub payload: Option<Vec<TypeExprId>>,
    pub discriminant: Option<ExprId>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Concept {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    /// `: C1 + C2`.
    pub includes: Vec<Path>,
    /// The requirements, or `None` for a concept declared with `;`.
    pub requirements: Option<Vec<MemberId>>,
}

/// `const name: T = value;`, or `extern const name: T;` without a value.
#[derive(Clone, PartialEq, Debug)]
pub struct Constant {
    pub name: Ident,
    pub ty: TypeExprId,
    pub value: Option<ExprId>,
}

/// `global name: T = value;`, or `extern global name: T;` without a value.
#[derive(Clone, PartialEq, Debug)]
pub struct Global {
    pub name: Ident,
    pub ty: TypeExprId,
    pub value: Option<ExprId>,
}

/// `type name<T> = target;`, or `type name;` in a concept.
#[derive(Clone, PartialEq, Debug)]
pub struct TypeAlias {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub target: Option<DeclaredType>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Namespace {
    pub path: Vec<Ident>,
    pub items: Vec<ItemId>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Import {
    pub path: Vec<Ident>,
    pub alias: Option<Ident>,
}

/// `const_assert(condition, "message");` (§3.9).
#[derive(Clone, PartialEq, Debug)]
pub struct ConstAssert {
    pub condition: ExprId,
    pub message: Option<(Symbol, Span)>,
}

/// `primitive<T> [T] { ... }` (§3.14).
#[derive(Clone, PartialEq, Debug)]
pub struct PrimitiveBlock {
    pub generics: Vec<GenericParam>,
    pub ty: TypeExprId,
    pub members: Vec<MemberId>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Member {
    pub doc: Option<String>,
    pub attributes: Vec<Attribute>,
    pub kind: MemberKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum MemberKind {
    /// `public:` or `private:` (§2.5, rule 2).
    Label(Visibility),
    Field(Field),
    Function(Function),
    Operator(Operator),
    Const(Constant),
    TypeAlias(TypeAlias),
    ConstAssert(ConstAssert),
    Error,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Field {
    pub name: Ident,
    pub ty: TypeExprId,
    pub default: Option<ExprId>,
}

/// `operator add(&this, other: &R) -> R { ... }` (§3.6, rule 3).
#[derive(Clone, PartialEq, Debug)]
pub struct Operator {
    pub generics: Vec<GenericParam>,
    pub name: Ident,
    pub params: Vec<Param>,
    pub result: Option<DeclaredType>,
    pub body: Option<BlockId>,
}
