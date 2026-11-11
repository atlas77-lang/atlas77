//! Generic parameters and generic arguments (§3.2.2, Appendix A.4).

use super::{ParseResult, Parser, Restrictions};
use crate::ast::node::{
    GenericArg, GenericArgs, GenericParam, GenericParamKind,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind};

impl Parser<'_> {
    /// `<T, const N: uintsz, Args...>`, or nothing.
    pub(super) fn parse_generic_params(
        &mut self,
    ) -> ParseResult<Vec<GenericParam>> {
        if !self.eat(Punctuation::Less) {
            return Ok(Vec::new());
        }
        self.parse_angle_list(Parser::parse_generic_param)
    }

    fn parse_generic_param(&mut self) -> ParseResult<GenericParam> {
        let start = self.peek().span;
        if self.eat_keyword(Keyword::Const) {
            let name = self.expect_ident("a parameter name")?;
            self.expect(Punctuation::Colon)?;
            let ty = self.parse_type()?;
            return Ok(GenericParam {
                name,
                kind: GenericParamKind::Const { ty },
                span: self.span_from(start),
            });
        }
        let name = self.expect_ident("a generic parameter")?;
        let kind = if self.eat(Punctuation::Ellipsis) {
            GenericParamKind::Pack
        } else {
            let mut constraints = Vec::new();
            if self.eat(Punctuation::Colon) {
                constraints.push(self.parse_type_path()?);
                while self.eat(Punctuation::Plus) {
                    constraints.push(self.parse_type_path()?);
                }
            }
            GenericParamKind::Type { constraints }
        };
        Ok(GenericParam {
            name,
            kind,
            span: self.span_from(start),
        })
    }

    /// `<args>`, the `<` (and a `::` before it) not yet consumed.
    pub(super) fn parse_generic_args(
        &mut self,
        turbofish: bool,
    ) -> ParseResult<GenericArgs> {
        let start = self.peek().span;
        if turbofish {
            self.expect(Punctuation::ColonColon)?;
        }
        self.expect(Punctuation::Less)?;
        let args = self.parse_angle_list(Parser::parse_generic_arg)?;
        Ok(GenericArgs {
            args,
            turbofish,
            span: self.span_from(start),
        })
    }

    /// Elements separated by commas up to a closing `>`, which may be split from `>>`. The
    /// `<` is already consumed.
    fn parse_angle_list<T>(
        &mut self,
        mut element: impl FnMut(&mut Self) -> ParseResult<T>,
    ) -> ParseResult<Vec<T>> {
        let mut elements = Vec::new();
        loop {
            if self.eat_closing_angle() {
                return Ok(elements);
            }
            elements.push(self.nested(|parser| element(parser))?);
            if self.eat(Punctuation::Comma) {
                continue;
            }
            if self.eat_closing_angle() {
                return Ok(elements);
            }
            return Err(self.unexpected("`,` or `>`"));
        }
    }

    /// A type, a constant expression, `.name = Type`, or `Args...` (A.4, rule 2).
    fn parse_generic_arg(&mut self) -> ParseResult<GenericArg> {
        let is_binding = self.at(Punctuation::Dot)
            && matches!(self.nth_kind(1), TokenKind::Ident(_));
        if is_binding {
            self.bump();
            let name = self.expect_ident("an alias name")?;
            self.expect(Punctuation::Equal)?;
            let ty = self.parse_type()?;
            return Ok(GenericArg::Binding { name, ty });
        }
        if matches!(self.peek_kind(), TokenKind::Ident(_))
            && self.nth_is(1, Punctuation::Ellipsis)
        {
            let pack = self.expect_ident("a pack")?;
            self.bump();
            return Ok(GenericArg::Pack(pack));
        }
        let ends_argument = |parser: &Parser<'_>| {
            parser.at(Punctuation::Comma) || parser.at_closing_angle()
        };
        if let Some(ty) = self.speculate(Parser::parse_type, ends_argument) {
            return Ok(GenericArg::Type(ty));
        }
        let restrictions = Restrictions {
            no_greater: true,
            ..Restrictions::default()
        };
        let value = self.with_restrictions(restrictions, Parser::parse_expr)?;
        Ok(GenericArg::Const(value))
    }
}
