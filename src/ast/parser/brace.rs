//! Brace initialization (§5.8).

use super::{ParseResult, Parser};
use crate::ast::node::{ExprKind, FieldInit, Path};
use crate::ast::token::{Punctuation, TokenKind};

impl Parser<'_> {
    /// `{}`, `{ .x = 1, .y = 2 }` or `{ a, b }`, with the type written before it if any. The
    /// tokens after `{` decide the form (§5.8, rule 2).
    pub(super) fn parse_brace_initializer(
        &mut self,
        ty: Option<Path>,
    ) -> ParseResult<ExprKind> {
        self.expect(Punctuation::OpenBrace)?;
        let is_object_literal =
            self.at(Punctuation::CloseBrace) || self.at_field_init();
        if !is_object_literal {
            let args = self.unrestricted(|parser| {
                parser.parse_comma_list(
                    Punctuation::CloseBrace,
                    Parser::parse_argument,
                )
            })?;
            return Ok(ExprKind::BraceNew { ty, args });
        }
        let fields = self.unrestricted(|parser| {
            parser.parse_comma_list(
                Punctuation::CloseBrace,
                Parser::parse_field_init,
            )
        })?;
        Ok(ExprKind::ObjectLiteral { ty, fields })
    }

    /// `.` followed by an identifier and `=`.
    fn at_field_init(&self) -> bool {
        self.at(Punctuation::Dot)
            && matches!(self.nth_kind(1), TokenKind::Ident(_))
            && self.nth_is(2, Punctuation::Equal)
    }

    fn parse_field_init(&mut self) -> ParseResult<FieldInit> {
        let start = self.expect(Punctuation::Dot)?;
        let name = self.expect_ident("a field name")?;
        self.expect(Punctuation::Equal)?;
        let value = self.parse_expr()?;
        Ok(FieldInit {
            name,
            value,
            span: self.span_from(start),
        })
    }
}
