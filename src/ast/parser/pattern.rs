//! Patterns (§7.1, Appendix A.6).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{
    Binding, BindingKind, Ident, Pattern, PatternId, PatternKind, VariantName,
};
use crate::ast::token::{Keyword, Literal, Punctuation, TokenKind, symbols};

impl Parser<'_> {
    pub(super) fn parse_pattern(&mut self) -> ParseResult<PatternId> {
        let start = self.peek().span;
        let kind = self.nested(Parser::parse_pattern_kind)?;
        let span = self.span_from(start);
        Ok(self.ast.patterns.push(Pattern { kind, span }))
    }

    fn parse_pattern_kind(&mut self) -> ParseResult<PatternKind> {
        match self.peek_kind() {
            TokenKind::Underscore => {
                self.bump();
                Ok(PatternKind::Wildcard)
            }
            TokenKind::Punct(Punctuation::Minus) => {
                self.bump();
                self.parse_literal_pattern(true)
            }
            TokenKind::Literal(_) => self.parse_literal_pattern(false),
            TokenKind::Keyword(Keyword::True) => {
                self.bump();
                Ok(PatternKind::Bool(true))
            }
            TokenKind::Keyword(Keyword::False) => {
                self.bump();
                Ok(PatternKind::Bool(false))
            }
            TokenKind::Punct(Punctuation::Dot) => {
                self.bump();
                let name = VariantName::Shorthand(
                    self.expect_ident("a variant name")?,
                );
                self.parse_variant_pattern(name)
            }
            TokenKind::Ident(name)
                if !self.nth_is(1, Punctuation::ColonColon)
                    && !self.nth_is(1, Punctuation::Less) =>
            {
                let span = self.bump().span;
                Ok(PatternKind::Binding(Ident { name, span }))
            }
            _ if self.at_path_start() => {
                let path = self.parse_expr_path()?;
                if self.at(Punctuation::OpenParen) {
                    return self.parse_variant_pattern(VariantName::Path(path));
                }
                Ok(PatternKind::Path(path))
            }
            _ => Err(self.unexpected("a pattern")),
        }
    }

    /// An integer (possibly after `-`), character or string literal (§7.1, rule 3).
    fn parse_literal_pattern(
        &mut self,
        negative: bool,
    ) -> ParseResult<PatternKind> {
        let token = self.peek();
        match token.kind {
            TokenKind::Literal(Literal::Float { .. }) => {
                self.bump();
                return Err(self.report(diagnostics::float_pattern(token.span)));
            }
            TokenKind::Literal(Literal::Integer { .. }) => {}
            TokenKind::Literal(_) if !negative => {}
            _ => return Err(self.unexpected("an integer literal")),
        }
        let TokenKind::Literal(literal) = self.bump().kind else {
            return Err(self.unexpected("a literal"));
        };
        Ok(PatternKind::Literal { negative, literal })
    }

    /// The bindings of a variant with a payload, when `(` follows.
    fn parse_variant_pattern(
        &mut self,
        name: VariantName,
    ) -> ParseResult<PatternKind> {
        let bindings = if self.eat(Punctuation::OpenParen) {
            Some(self.parse_comma_list(
                Punctuation::CloseParen,
                Parser::parse_binding,
            )?)
        } else {
            None
        };
        Ok(PatternKind::Variant { name, bindings })
    }

    /// `_`, `name` or `&mut name` (§7.1, rule 1).
    fn parse_binding(&mut self) -> ParseResult<Binding> {
        let start = self.peek().span;
        let kind = match self.peek_kind() {
            TokenKind::Underscore => {
                self.bump();
                BindingKind::Wildcard
            }
            TokenKind::Punct(Punctuation::Ampersand) => {
                self.bump();
                if !self.eat_contextual(symbols::MUT) {
                    return Err(self.unexpected("`mut`"));
                }
                BindingKind::MutableReference(self.expect_ident("a name")?)
            }
            _ => BindingKind::Name(
                self.expect_ident("a name, `_` or `&mut name`")?,
            ),
        };
        Ok(Binding {
            kind,
            span: self.span_from(start),
        })
    }
}
