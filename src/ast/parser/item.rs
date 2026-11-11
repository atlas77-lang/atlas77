//! Items (§3, Appendix A.3).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{
    Concept, ConstAssert, Constant, Enum, ExternAbi, Global, Import, Item,
    ItemId, ItemKind, Namespace, PrimitiveBlock, TypeAlias, TypeBody,
    Visibility,
};
use crate::ast::token::{Keyword, Literal, Punctuation, TokenKind, symbols};
use crate::base::source::Span;

impl Parser<'_> {
    pub(super) fn parse_file(&mut self) {
        if self.at(Punctuation::Hash) && self.nth_is(1, Punctuation::Bang) {
            match self.parse_attribute(true) {
                Ok(attribute) => self.ast.attribute = Some(attribute),
                Err(_) => self.recover_item(),
            }
        }
        while !self.at_end() {
            if self.at(Punctuation::CloseBrace) {
                let token = self.bump();
                self.report(diagnostics::unmatched_close(token.span, "`}`"));
                continue;
            }
            let item = self.parse_item();
            self.ast.top_level.push(item);
        }
    }

    /// An item; after an error, an `Error` item, once the parser has skipped past it.
    pub(super) fn parse_item(&mut self) -> ItemId {
        let start = self.peek().span;
        let doc = self.take_doc();
        let item = match self.parse_item_parts(doc.clone(), start) {
            Ok(item) => item,
            Err(_) => {
                self.recover_item();
                Item {
                    doc,
                    attributes: Vec::new(),
                    visibility: None,
                    extern_abi: None,
                    kind: ItemKind::Error,
                    span: self.span_from(start),
                }
            }
        };
        self.ast.items.push(item)
    }

    fn parse_item_parts(
        &mut self,
        doc: Option<String>,
        start: Span,
    ) -> ParseResult<Item> {
        let attributes = self.parse_attributes()?;
        let visibility = self.parse_visibility();
        let extern_abi = self.parse_extern_abi();
        let kind = self.parse_item_kind(extern_abi.is_some())?;
        Ok(Item {
            doc,
            attributes,
            visibility,
            extern_abi,
            kind,
            span: self.span_from(start),
        })
    }

    fn parse_visibility(&mut self) -> Option<(Visibility, Span)> {
        let visibility = match self.peek_kind() {
            TokenKind::Keyword(Keyword::Public) => Visibility::Public,
            TokenKind::Keyword(Keyword::Private) => Visibility::Private,
            _ => return None,
        };
        Some((visibility, self.bump().span))
    }

    /// `extern`, or `extern "C"`.
    fn parse_extern_abi(&mut self) -> Option<ExternAbi> {
        let span = self.peek().span;
        if !self.eat_keyword(Keyword::Extern) {
            return None;
        }
        let language = match self.peek_kind() {
            TokenKind::Literal(Literal::String(language)) => {
                self.bump();
                Some(language)
            }
            _ => None,
        };
        Some(ExternAbi {
            span: self.span_from(span),
            language,
        })
    }

    fn parse_item_kind(&mut self, is_extern: bool) -> ParseResult<ItemKind> {
        let kind = match self.peek_kind() {
            TokenKind::Keyword(Keyword::Fun) => {
                ItemKind::Function(self.parse_function()?)
            }
            TokenKind::Keyword(Keyword::Struct) => {
                ItemKind::Struct(self.parse_type_body(Keyword::Struct)?)
            }
            TokenKind::Keyword(Keyword::Union) => {
                ItemKind::Union(self.parse_type_body(Keyword::Union)?)
            }
            TokenKind::Keyword(Keyword::Enum) => {
                ItemKind::Enum(self.parse_enum()?)
            }
            TokenKind::Keyword(Keyword::Concept) => {
                ItemKind::Concept(self.parse_concept()?)
            }
            TokenKind::Keyword(Keyword::Const) => {
                ItemKind::Const(self.parse_constant(is_extern)?)
            }
            TokenKind::Keyword(Keyword::Namespace) => {
                ItemKind::Namespace(self.parse_namespace()?)
            }
            TokenKind::Keyword(Keyword::Import) => {
                ItemKind::Import(self.parse_import()?)
            }
            TokenKind::Keyword(Keyword::ConstAssert) => {
                ItemKind::ConstAssert(self.parse_const_assert()?)
            }
            TokenKind::Ident(symbols::GLOBAL) => {
                ItemKind::Global(self.parse_global(is_extern)?)
            }
            TokenKind::Ident(symbols::TYPE) => {
                ItemKind::TypeAlias(self.parse_type_alias()?)
            }
            TokenKind::Ident(symbols::PRIMITIVE) => {
                ItemKind::Primitive(self.parse_primitive_block()?)
            }
            _ => return Err(self.unexpected("an item")),
        };
        Ok(kind)
    }

    /// `struct name<T> { members }` and `union name { members }`.
    fn parse_type_body(&mut self, keyword: Keyword) -> ParseResult<TypeBody> {
        self.expect_keyword(keyword)?;
        let name = self.expect_ident("a type name")?;
        let generics = self.parse_generic_params()?;
        let members = self.parse_members()?;
        Ok(TypeBody {
            name,
            generics,
            members,
        })
    }

    /// `enum name<T>: tag { variants members }` (§3.5).
    fn parse_enum(&mut self) -> ParseResult<Enum> {
        self.expect_keyword(Keyword::Enum)?;
        let name = self.expect_ident("an enum name")?;
        let generics = self.parse_generic_params()?;
        let tag = if self.eat(Punctuation::Colon) {
            Some(self.parse_type()?)
        } else {
            None
        };
        let (variants, members) = self.parse_enum_body()?;
        Ok(Enum {
            name,
            generics,
            tag,
            variants,
            members,
        })
    }

    /// `concept name<T>: C1 + C2 { requirements }`, or with `;` (§3.7).
    fn parse_concept(&mut self) -> ParseResult<Concept> {
        self.expect_keyword(Keyword::Concept)?;
        let name = self.expect_ident("a concept name")?;
        let generics = self.parse_generic_params()?;
        let mut includes = Vec::new();
        if self.eat(Punctuation::Colon) {
            includes.push(self.parse_type_path()?);
            while self.eat(Punctuation::Plus) {
                includes.push(self.parse_type_path()?);
            }
        }
        let requirements = if self.eat(Punctuation::Semicolon) {
            None
        } else {
            Some(self.parse_members()?)
        };
        Ok(Concept {
            name,
            generics,
            includes,
            requirements,
        })
    }

    /// `const name: T = value;`; an `extern` constant has no value.
    pub(super) fn parse_constant(
        &mut self,
        is_extern: bool,
    ) -> ParseResult<Constant> {
        self.expect_keyword(Keyword::Const)?;
        let name = self.expect_ident("a constant name")?;
        self.expect(Punctuation::Colon)?;
        let ty = self.parse_type()?;
        let value = self.parse_initializer(is_extern)?;
        Ok(Constant { name, ty, value })
    }

    /// `global name: T = value;` (§3.10).
    fn parse_global(&mut self, is_extern: bool) -> ParseResult<Global> {
        self.bump();
        let name = self.expect_ident("a global name")?;
        self.expect(Punctuation::Colon)?;
        let ty = self.parse_type()?;
        let value = self.parse_initializer(is_extern)?;
        Ok(Global { name, ty, value })
    }

    /// `= value;`, or `;` alone for an `extern` declaration.
    fn parse_initializer(
        &mut self,
        is_extern: bool,
    ) -> ParseResult<Option<crate::ast::node::ExprId>> {
        let value = if is_extern {
            None
        } else {
            self.expect(Punctuation::Equal)?;
            Some(self.parse_expr()?)
        };
        self.expect_semicolon();
        Ok(value)
    }

    /// `type name<T> = target;`, or `type name;` (§3.11, §3.7).
    pub(super) fn parse_type_alias(&mut self) -> ParseResult<TypeAlias> {
        self.bump();
        let name = self.expect_ident("an alias name")?;
        let generics = self.parse_generic_params()?;
        let target = if self.eat(Punctuation::Equal) {
            Some(self.parse_declared_type()?)
        } else {
            None
        };
        self.expect_semicolon();
        Ok(TypeAlias {
            name,
            generics,
            target,
        })
    }

    /// `namespace a::b { items }` (§2.2).
    fn parse_namespace(&mut self) -> ParseResult<Namespace> {
        self.expect_keyword(Keyword::Namespace)?;
        let path = self.parse_simple_path("a namespace name")?;
        self.expect(Punctuation::OpenBrace)?;
        let mut items = Vec::new();
        while !self.at(Punctuation::CloseBrace) && !self.at_end() {
            items.push(self.parse_item());
        }
        self.expect(Punctuation::CloseBrace)?;
        Ok(Namespace { path, items })
    }

    /// `import a::b as c;` (§2.6).
    fn parse_import(&mut self) -> ParseResult<Import> {
        self.expect_keyword(Keyword::Import)?;
        let path = self.parse_simple_path("a name to import")?;
        let alias = if self.eat_keyword(Keyword::As) {
            Some(self.expect_ident("a name")?)
        } else {
            None
        };
        self.expect_semicolon();
        Ok(Import { path, alias })
    }

    /// `const_assert(condition)` or `const_assert(condition, "message")`, then `;` (§3.9).
    pub(super) fn parse_const_assert(&mut self) -> ParseResult<ConstAssert> {
        self.expect_keyword(Keyword::ConstAssert)?;
        self.expect(Punctuation::OpenParen)?;
        let condition = self.parse_const_assert_condition()?;
        let message = if self.eat(Punctuation::Comma) {
            match self.peek_kind() {
                TokenKind::Literal(Literal::String(message)) => {
                    Some((message, self.bump().span))
                }
                _ => return Err(self.unexpected("a string literal")),
            }
        } else {
            None
        };
        self.expect(Punctuation::CloseParen)?;
        self.expect_semicolon();
        Ok(ConstAssert { condition, message })
    }

    /// `primitive<T> [T] { members }` (§3.14).
    fn parse_primitive_block(&mut self) -> ParseResult<PrimitiveBlock> {
        self.bump();
        let generics = self.parse_generic_params()?;
        let ty = self.parse_type()?;
        let members = self.parse_members()?;
        Ok(PrimitiveBlock {
            generics,
            ty,
            members,
        })
    }
}
