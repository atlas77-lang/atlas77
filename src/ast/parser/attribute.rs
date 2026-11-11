//! Attributes (§15.1, Appendix A.2).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{Attribute, AttributeArgument};
use crate::ast::token::{Punctuation, TokenKind};

impl Parser<'_> {
    /// The `#[...]` attributes before a declaration.
    pub(super) fn parse_attributes(&mut self) -> ParseResult<Vec<Attribute>> {
        let mut attributes = Vec::new();
        while self.at(Punctuation::Hash) {
            if self.nth_is(1, Punctuation::Bang) {
                let span = self.peek().span;
                self.report(diagnostics::misplaced_file_attribute(span));
                self.parse_attribute(true)?;
                continue;
            }
            attributes.push(self.parse_attribute(false)?);
        }
        Ok(attributes)
    }

    /// `#[name]`, `#[name(arguments)]`, or with `inner`, `#![name(arguments)]`.
    pub(super) fn parse_attribute(
        &mut self,
        inner: bool,
    ) -> ParseResult<Attribute> {
        let start = self.expect(Punctuation::Hash)?;
        if inner {
            self.expect(Punctuation::Bang)?;
        }
        self.expect(Punctuation::OpenBracket)?;
        let name = self.expect_ident("an attribute name")?;
        let arguments = if self.eat(Punctuation::OpenParen) {
            let list = self.unrestricted(|parser| {
                parser.parse_comma_list(
                    Punctuation::CloseParen,
                    Parser::parse_attribute_argument,
                )
            })?;
            Some(list)
        } else {
            None
        };
        self.expect(Punctuation::CloseBracket)?;
        Ok(Attribute {
            name,
            arguments,
            span: self.span_from(start),
        })
    }

    /// `value`, or `.name = value`.
    fn parse_attribute_argument(&mut self) -> ParseResult<AttributeArgument> {
        let named = self.at(Punctuation::Dot)
            && matches!(self.nth_kind(1), TokenKind::Ident(_))
            && self.nth_is(2, Punctuation::Equal);
        if !named {
            let value = self.parse_expr()?;
            return Ok(AttributeArgument { name: None, value });
        }
        self.bump();
        let name = self.expect_ident("an argument name")?;
        self.expect(Punctuation::Equal)?;
        let value = self.parse_expr()?;
        Ok(AttributeArgument {
            name: Some(name),
            value,
        })
    }
}
