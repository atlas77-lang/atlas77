//! Closures (§10.1).

use super::{ParseResult, Parser};
use crate::ast::node::{
    Body, Capture, CaptureMode, Closure, ClosureParam, ExprKind,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind, symbols};

impl Parser<'_> {
    /// `fun[captures](params) -> R => expression` or `... { block }`.
    pub(super) fn parse_closure_kind(&mut self) -> ParseResult<ExprKind> {
        self.expect_keyword(Keyword::Fun)?;
        let captures = if self.eat(Punctuation::OpenBracket) {
            Some(self.parse_comma_list(
                Punctuation::CloseBracket,
                Parser::parse_capture,
            )?)
        } else {
            None
        };
        self.expect(Punctuation::OpenParen)?;
        let params = self.unrestricted(|parser| {
            parser.parse_comma_list(
                Punctuation::CloseParen,
                Parser::parse_closure_param,
            )
        })?;
        let result = if self.eat(Punctuation::Arrow) {
            Some(self.parse_type()?)
        } else {
            None
        };
        // §10.1, rule 2: a `=>` body extends as far as an expression can.
        let body = if self.eat(Punctuation::FatArrow) {
            Body::Expr(self.parse_expr()?)
        } else {
            Body::Block(self.parse_block()?)
        };
        Ok(ExprKind::Closure(Closure {
            captures,
            params,
            result,
            body,
        }))
    }

    /// `x`, `move x`, `&x`, `&mut x`, with `this` in place of `x` (§10.2).
    fn parse_capture(&mut self) -> ParseResult<Capture> {
        let start = self.peek().span;
        let mode = if self.eat_keyword(Keyword::Move) {
            CaptureMode::Move
        } else if self.eat(Punctuation::Ampersand) {
            if self.eat_contextual(symbols::MUT) {
                CaptureMode::MutableReference
            } else {
                CaptureMode::Reference
            }
        } else {
            CaptureMode::Copy
        };
        let name = match self.peek_kind() {
            TokenKind::Keyword(Keyword::This) => {
                self.bump();
                None
            }
            _ => Some(self.expect_ident("a name to capture")?),
        };
        Ok(Capture {
            mode,
            name,
            span: self.span_from(start),
        })
    }

    fn parse_closure_param(&mut self) -> ParseResult<ClosureParam> {
        let start = self.peek().span;
        let name = self.parse_name("a parameter name")?;
        let ty = if self.eat(Punctuation::Colon) {
            Some(self.parse_type()?)
        } else {
            None
        };
        Ok(ClosureParam {
            name,
            ty,
            span: self.span_from(start),
        })
    }
}
