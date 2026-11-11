//! Types (§4.1, Appendix A.4).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{
    FunctionTypeParam, FunctionTypeParamKind, PrimitiveType, TypeExpr,
    TypeExprId, TypeKind,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind, symbols};
use crate::base::source::Span;

impl Parser<'_> {
    pub(super) fn parse_type(&mut self) -> ParseResult<TypeExprId> {
        let start = self.peek().span;
        let kind = self.nested(Parser::parse_type_kind)?;
        let span = self.span_from(start);
        Ok(self.ast.types.push(TypeExpr { kind, span }))
    }

    fn parse_type_kind(&mut self) -> ParseResult<TypeKind> {
        let path_follows = self.nth_is(1, Punctuation::ColonColon);
        match self.peek_kind() {
            TokenKind::Keyword(Keyword::ThisType) if !path_follows => {
                self.bump();
                Ok(TypeKind::This)
            }
            TokenKind::Keyword(keyword)
                if keyword.is_primitive_type() && !path_follows =>
            {
                self.bump();
                let primitive = PrimitiveType::from_keyword(keyword)
                    .expect("is_primitive_type matches from_keyword");
                Ok(TypeKind::Primitive(primitive))
            }
            _ if self.at_path_start() => {
                Ok(TypeKind::Path(self.parse_type_path()?))
            }
            TokenKind::Punct(Punctuation::Star) => self.parse_pointer_type(),
            TokenKind::Punct(
                Punctuation::Ampersand | Punctuation::AmpersandAmpersand,
            ) => self.parse_reference_type(),
            TokenKind::Punct(Punctuation::OpenBracket) => {
                self.parse_slice_or_array_type()
            }
            TokenKind::Keyword(Keyword::Fun) => self.parse_function_type(),
            TokenKind::Punct(Punctuation::Bang) => {
                self.bump();
                Ok(TypeKind::Never)
            }
            TokenKind::Underscore => {
                self.bump();
                Ok(TypeKind::Infer)
            }
            TokenKind::Punct(Punctuation::OpenParen) => {
                self.bump();
                let inner = self.unrestricted(Parser::parse_type)?;
                self.expect(Punctuation::CloseParen)?;
                Ok(TypeKind::Paren(inner))
            }
            _ => Err(self.unexpected("a type")),
        }
    }

    /// `*T`, `*mut T` (§4.4). v1's `*const T` is reported and read as `*T`.
    fn parse_pointer_type(&mut self) -> ParseResult<TypeKind> {
        self.bump();
        let mutable = self.eat_contextual(symbols::MUT);
        if !mutable && self.at_keyword(Keyword::Const) {
            let span = self.bump().span;
            self.report(diagnostics::const_pointer(span));
        }
        let pointee = self.parse_type()?;
        Ok(TypeKind::Pointer { mutable, pointee })
    }

    /// `&T`, `&mut T` (§4.5). `& &T` and `&&T` are errors (§4.5, rule 6), read as `&T`.
    fn parse_reference_type(&mut self) -> ParseResult<TypeKind> {
        let token = self.bump();
        if token.kind == TokenKind::Punct(Punctuation::AmpersandAmpersand)
            || self.at(Punctuation::Ampersand)
        {
            let span = token.span;
            self.report(diagnostics::reference_to_reference(span));
            self.eat(Punctuation::Ampersand);
        }
        let mutable = self.eat_contextual(symbols::MUT);
        let referent = self.parse_type()?;
        Ok(TypeKind::Reference { mutable, referent })
    }

    /// `[T]`, `[mut T]`, `[T; N]` (§4.6).
    fn parse_slice_or_array_type(&mut self) -> ParseResult<TypeKind> {
        self.bump();
        let mutable = self.eat_contextual(symbols::MUT);
        let element = self.unrestricted(Parser::parse_type)?;
        if !mutable && self.eat(Punctuation::Semicolon) {
            let length = self.unrestricted(Parser::parse_expr)?;
            self.expect(Punctuation::CloseBracket)?;
            return Ok(TypeKind::Array { element, length });
        }
        self.expect(Punctuation::CloseBracket)?;
        Ok(TypeKind::Slice { mutable, element })
    }

    /// `fun(&T, Args...) -> R` (§4.7).
    fn parse_function_type(&mut self) -> ParseResult<TypeKind> {
        self.bump();
        self.expect(Punctuation::OpenParen)?;
        let params = self.unrestricted(|parser| {
            parser.parse_comma_list(
                Punctuation::CloseParen,
                Parser::parse_function_type_param,
            )
        })?;
        let result = if self.eat(Punctuation::Arrow) {
            Some(self.parse_type()?)
        } else {
            None
        };
        Ok(TypeKind::Function { params, result })
    }

    /// A parameter type, or a pack. Attributes are reported and read past (§15.1, rule 2).
    fn parse_function_type_param(&mut self) -> ParseResult<FunctionTypeParam> {
        let start: Span = self.peek().span;
        if self.at(Punctuation::Hash) {
            let span = self.peek().span;
            self.report(diagnostics::attribute_on_function_type(span));
            self.parse_attributes()?;
        }
        let kind = if matches!(self.peek_kind(), TokenKind::Ident(_))
            && self.nth_is(1, Punctuation::Ellipsis)
        {
            let pack = self.expect_ident("a pack")?;
            self.bump();
            FunctionTypeParamKind::Pack(pack)
        } else {
            FunctionTypeParamKind::Type(self.parse_type()?)
        };
        Ok(FunctionTypeParam {
            kind,
            span: self.span_from(start),
        })
    }
}
