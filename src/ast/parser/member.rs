//! Members of types and concepts, functions, operators and enum variants (§3.2 to §3.7).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{
    Attribute, BlockId, DeclaredType, Field, Function, Member, MemberId,
    MemberKind, Name, Operator, Param, ParamKind, Receiver, Variant,
    Visibility,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind, symbols};
use crate::base::source::Span;

impl Parser<'_> {
    /// `{ members }`.
    pub(super) fn parse_members(&mut self) -> ParseResult<Vec<MemberId>> {
        self.expect(Punctuation::OpenBrace)?;
        let mut members = Vec::new();
        while !self.at(Punctuation::CloseBrace) && !self.at_end() {
            members.push(self.parse_member());
        }
        self.expect(Punctuation::CloseBrace)?;
        Ok(members)
    }

    /// `{ variants members }`: variants first (Appendix A.3, rule 2).
    pub(super) fn parse_enum_body(
        &mut self,
    ) -> ParseResult<(Vec<Variant>, Vec<MemberId>)> {
        self.expect(Punctuation::OpenBrace)?;
        let mut variants = Vec::new();
        let mut members = Vec::new();
        while !self.at(Punctuation::CloseBrace) && !self.at_end() {
            let start = self.peek().span;
            let doc = self.take_doc();
            let Ok(attributes) = self.parse_attributes() else {
                self.recover_member();
                continue;
            };
            if !self.at_variant() {
                members.push(self.finish_member(start, doc, attributes));
                continue;
            }
            if !members.is_empty() {
                self.report(diagnostics::variant_after_member(
                    self.peek().span,
                ));
            }
            match self.parse_variant(start, doc, attributes) {
                Ok(variant) => variants.push(variant),
                Err(_) => self.recover_member(),
            }
        }
        self.expect(Punctuation::CloseBrace)?;
        Ok((variants, members))
    }

    fn at_variant(&self) -> bool {
        matches!(self.peek_kind(), TokenKind::Ident(_))
            && matches!(
                self.nth_kind(1),
                TokenKind::Punct(
                    Punctuation::OpenParen
                        | Punctuation::Equal
                        | Punctuation::Semicolon
                )
            )
    }

    /// `name;`, `name(T, U);`, `name = 10;` (§3.5).
    fn parse_variant(
        &mut self,
        start: Span,
        doc: Option<String>,
        attributes: Vec<Attribute>,
    ) -> ParseResult<Variant> {
        let name = self.expect_ident("a variant name")?;
        let payload = if self.eat(Punctuation::OpenParen) {
            Some(self.unrestricted(|parser| {
                parser.parse_comma_list(
                    Punctuation::CloseParen,
                    Parser::parse_type,
                )
            })?)
        } else {
            None
        };
        let discriminant = if self.eat(Punctuation::Equal) {
            Some(self.parse_expr()?)
        } else {
            None
        };
        self.expect_semicolon();
        Ok(Variant {
            doc,
            attributes,
            name,
            payload,
            discriminant,
            span: self.span_from(start),
        })
    }

    /// A member; after an error, an `Error` member, once the parser has skipped past it.
    pub(super) fn parse_member(&mut self) -> MemberId {
        let start = self.peek().span;
        let doc = self.take_doc();
        match self.parse_attributes() {
            Ok(attributes) => self.finish_member(start, doc, attributes),
            Err(_) => {
                self.recover_member();
                self.error_member(start, doc)
            }
        }
    }

    /// The rest of a member whose documentation and attributes are already read.
    fn finish_member(
        &mut self,
        start: Span,
        doc: Option<String>,
        attributes: Vec<Attribute>,
    ) -> MemberId {
        match self.parse_member_kind() {
            Ok(kind) => {
                let span = self.span_from(start);
                self.ast.members.push(Member {
                    doc,
                    attributes,
                    kind,
                    span,
                })
            }
            Err(_) => {
                self.recover_member();
                self.error_member(start, doc)
            }
        }
    }

    fn error_member(&mut self, start: Span, doc: Option<String>) -> MemberId {
        let span = self.span_from(start);
        self.ast.members.push(Member {
            doc,
            attributes: Vec::new(),
            kind: MemberKind::Error,
            span,
        })
    }

    fn parse_member_kind(&mut self) -> ParseResult<MemberKind> {
        let kind = match self.peek_kind() {
            TokenKind::Keyword(
                keyword @ (Keyword::Public | Keyword::Private),
            ) => {
                return self.parse_label(keyword);
            }
            TokenKind::Keyword(Keyword::Fun) => {
                MemberKind::Function(self.parse_function()?)
            }
            TokenKind::Keyword(Keyword::Operator) => {
                MemberKind::Operator(self.parse_operator()?)
            }
            TokenKind::Keyword(Keyword::Const) => {
                MemberKind::Const(self.parse_constant(false)?)
            }
            TokenKind::Keyword(Keyword::ConstAssert) => {
                MemberKind::ConstAssert(self.parse_const_assert()?)
            }
            TokenKind::Ident(symbols::TYPE)
                if matches!(self.nth_kind(1), TokenKind::Ident(_)) =>
            {
                MemberKind::TypeAlias(self.parse_type_alias()?)
            }
            TokenKind::Ident(_) if self.nth_is(1, Punctuation::Colon) => {
                MemberKind::Field(self.parse_field()?)
            }
            TokenKind::Punct(Punctuation::Tilde) => {
                let span = self.peek().span;
                return Err(self.report(diagnostics::tilde_destructor(span)));
            }
            _ => return Err(self.unexpected("a member")),
        };
        Ok(kind)
    }

    /// `public:` and `private:`; a visibility keyword before a member is an error that
    /// suggests a label (§2.5, rule 2), and the member is read anyway.
    fn parse_label(&mut self, keyword: Keyword) -> ParseResult<MemberKind> {
        let token = self.bump();
        if self.eat(Punctuation::Colon) {
            let visibility = match keyword {
                Keyword::Public => Visibility::Public,
                _ => Visibility::Private,
            };
            return Ok(MemberKind::Label(visibility));
        }
        self.report(diagnostics::member_visibility(token.span, keyword.text()));
        self.parse_member_kind()
    }

    /// `name: T = default;` (§3.3).
    fn parse_field(&mut self) -> ParseResult<Field> {
        let name = self.expect_ident("a field name")?;
        self.expect(Punctuation::Colon)?;
        let ty = self.parse_type()?;
        let default = if self.eat(Punctuation::Equal) {
            Some(self.parse_expr()?)
        } else {
            None
        };
        self.expect_semicolon();
        Ok(Field { name, ty, default })
    }

    /// `fun name<T>(params) -> result body` (§3.2).
    pub(super) fn parse_function(&mut self) -> ParseResult<Function> {
        self.expect_keyword(Keyword::Fun)?;
        let name = self.expect_ident("a function name")?;
        let generics = self.parse_generic_params()?;
        let params = self.parse_params()?;
        let result = self.parse_result()?;
        let body = self.parse_body()?;
        Ok(Function {
            name,
            generics,
            params,
            result,
            body,
        })
    }

    /// `operator name(params)`, `operator<T> name(params)` (§3.6). `operator as` is
    /// deferred (§8.6): it is reported, and the member is skipped.
    fn parse_operator(&mut self) -> ParseResult<Operator> {
        self.expect_keyword(Keyword::Operator)?;
        let generics = self.parse_generic_params()?;
        if self.at_keyword(Keyword::As) {
            let span = self.peek().span;
            return Err(self.report(diagnostics::operator_as(span)));
        }
        let name = self.expect_ident("an operator name")?;
        let params = self.parse_params()?;
        let result = self.parse_result()?;
        let body = self.parse_body()?;
        Ok(Operator {
            generics,
            name,
            params,
            result,
            body,
        })
    }

    fn parse_result(&mut self) -> ParseResult<Option<DeclaredType>> {
        if self.eat(Punctuation::Arrow) {
            Ok(Some(self.parse_declared_type()?))
        } else {
            Ok(None)
        }
    }

    /// A block, or `;` for no body.
    fn parse_body(&mut self) -> ParseResult<Option<BlockId>> {
        if self.eat(Punctuation::Semicolon) {
            return Ok(None);
        }
        Ok(Some(self.parse_block()?))
    }

    /// A type, or `_: Constraint`.
    pub(super) fn parse_declared_type(&mut self) -> ParseResult<DeclaredType> {
        if self.peek_kind() == TokenKind::Underscore
            && self.nth_is(1, Punctuation::Colon)
        {
            let underscore = self.bump().span;
            self.bump();
            let constraint = self.parse_type_path()?;
            return Ok(DeclaredType::Satisfying {
                underscore,
                constraint,
            });
        }
        Ok(DeclaredType::Type(self.parse_type()?))
    }

    /// `(params)`.
    fn parse_params(&mut self) -> ParseResult<Vec<Param>> {
        self.expect(Punctuation::OpenParen)?;
        self.unrestricted(|parser| {
            parser
                .parse_comma_list(Punctuation::CloseParen, Parser::parse_param)
        })
    }

    fn parse_param(&mut self) -> ParseResult<Param> {
        let start = self.peek().span;
        let attributes = self.parse_attributes()?;
        let kind = if let Some(receiver) = self.parse_receiver() {
            ParamKind::Receiver(receiver)
        } else if self.eat(Punctuation::Ellipsis) {
            ParamKind::CVariadic
        } else {
            let name = self.parse_name("a parameter name")?;
            self.expect(Punctuation::Colon)?;
            if matches!(self.peek_kind(), TokenKind::Ident(_))
                && self.nth_is(1, Punctuation::Ellipsis)
            {
                let pack = self.expect_ident("a pack")?;
                self.bump();
                ParamKind::Pack { name, pack }
            } else {
                ParamKind::Typed {
                    name,
                    ty: self.parse_type()?,
                }
            }
        };
        Ok(Param {
            attributes,
            kind,
            span: self.span_from(start),
        })
    }

    /// `this`, `&this`, `&mut this`.
    fn parse_receiver(&mut self) -> Option<Receiver> {
        if self.eat_keyword(Keyword::This) {
            return Some(Receiver::Value);
        }
        if !self.at(Punctuation::Ampersand) {
            return None;
        }
        let this = TokenKind::Keyword(Keyword::This);
        if self.nth_kind(1) == this {
            self.bump();
            self.bump();
            return Some(Receiver::Reference);
        }
        if self.nth_kind(1) == TokenKind::Ident(symbols::MUT)
            && self.nth_kind(2) == this
        {
            self.bump();
            self.bump();
            self.bump();
            return Some(Receiver::MutableReference);
        }
        None
    }

    /// A name, or `_`.
    pub(super) fn parse_name(&mut self, what: &str) -> ParseResult<Name> {
        if self.peek_kind() == TokenKind::Underscore {
            return Ok(Name::Wildcard(self.bump().span));
        }
        Ok(Name::Ident(self.expect_ident(what)?))
    }
}
