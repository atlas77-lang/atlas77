//! Postfix operations and primary expressions (§5.4 level 13, Appendix A.5).

use super::{ParseResult, Parser};
use crate::ast::node::{Else, ExprId, ExprKind, If, Match};
use crate::ast::token::{Keyword, Punctuation, TokenKind};
use crate::base::source::Span;

impl Parser<'_> {
    /// A primary followed by calls, indexing, `.`, `->` and `?`.
    pub(super) fn parse_postfix(&mut self) -> ParseResult<ExprId> {
        let start = self.peek().span;
        let mut expr = self.parse_primary()?;
        loop {
            let kind = match self.peek_kind() {
                TokenKind::Punct(Punctuation::OpenParen) => ExprKind::Call {
                    callee: expr,
                    args: self.parse_arguments()?,
                },
                TokenKind::Punct(Punctuation::OpenBracket) => {
                    self.bump();
                    let index = self.unrestricted(Parser::parse_expr)?;
                    self.expect(Punctuation::CloseBracket)?;
                    ExprKind::Index { base: expr, index }
                }
                TokenKind::Punct(Punctuation::Question) => {
                    self.bump();
                    ExprKind::Try(expr)
                }
                TokenKind::Punct(Punctuation::Dot | Punctuation::Arrow) => {
                    self.parse_member_access(expr)?
                }
                _ => return Ok(expr),
            };
            let span = self.span_from(start);
            expr = self.new_expr(kind, span);
        }
    }

    /// `.name`, `->name`, with generic arguments and a call when written. A call makes it a
    /// method call (§5.9, rule 2).
    fn parse_member_access(&mut self, base: ExprId) -> ParseResult<ExprKind> {
        let arrow = self.bump().kind == TokenKind::Punct(Punctuation::Arrow);
        let name = self.expect_ident("a field or method name")?;
        let generics = if self.at(Punctuation::ColonColon)
            && self.nth_is(1, Punctuation::Less)
        {
            Some(self.parse_generic_args(true)?)
        } else if self.at(Punctuation::Less) {
            self.speculate_expr_generics()
        } else {
            None
        };
        if !self.at(Punctuation::OpenParen) {
            return Ok(ExprKind::Field {
                base,
                arrow,
                name,
                generics,
            });
        }
        Ok(ExprKind::MethodCall {
            receiver: base,
            arrow,
            name,
            generics,
            args: self.parse_arguments()?,
        })
    }

    fn parse_primary(&mut self) -> ParseResult<ExprId> {
        let start = self.peek().span;
        let kind = self.parse_primary_kind()?;
        let span = self.span_from(start);
        Ok(self.new_expr(kind, span))
    }

    fn parse_primary_kind(&mut self) -> ParseResult<ExprKind> {
        let kind = match self.peek_kind() {
            TokenKind::Literal(literal) => {
                self.bumped(ExprKind::Literal(literal))
            }
            TokenKind::Keyword(Keyword::True) => {
                self.bumped(ExprKind::Bool(true))
            }
            TokenKind::Keyword(Keyword::False) => {
                self.bumped(ExprKind::Bool(false))
            }
            TokenKind::Keyword(Keyword::Null) => self.bumped(ExprKind::Null),
            TokenKind::Keyword(Keyword::This) => self.bumped(ExprKind::This),
            TokenKind::Keyword(Keyword::Break) => self.bumped(ExprKind::Break),
            TokenKind::Keyword(Keyword::Continue) => {
                self.bumped(ExprKind::Continue)
            }
            TokenKind::Keyword(Keyword::Return) => self.parse_return()?,
            TokenKind::Keyword(Keyword::If) => ExprKind::If(self.parse_if()?),
            TokenKind::Keyword(Keyword::Match) => {
                ExprKind::Match(self.parse_match()?)
            }
            TokenKind::Keyword(Keyword::Fun) => {
                return self.parse_closure_kind();
            }
            TokenKind::Punct(Punctuation::OpenParen) => {
                self.parse_parenthesized()?
            }
            TokenKind::Punct(Punctuation::OpenBracket) => self.parse_array()?,
            TokenKind::Punct(Punctuation::OpenBrace)
                if !self.restrictions.no_brace_initializer =>
            {
                self.parse_brace_initializer(None)?
            }
            TokenKind::Punct(Punctuation::Dot)
                if matches!(self.nth_kind(1), TokenKind::Ident(_)) =>
            {
                self.bump();
                ExprKind::Variant(self.expect_ident("a variant name")?)
            }
            _ if self.at_path_start() => self.parse_path_expr()?,
            _ => return Err(self.unexpected("an expression")),
        };
        Ok(kind)
    }

    fn bumped(&mut self, kind: ExprKind) -> ExprKind {
        self.bump();
        kind
    }

    /// A path, and a typed brace initializer when `{` follows outside a condition.
    fn parse_path_expr(&mut self) -> ParseResult<ExprKind> {
        let path = self.parse_expr_path()?;
        if self.at(Punctuation::OpenBrace)
            && !self.restrictions.no_brace_initializer
        {
            return self.parse_brace_initializer(Some(path));
        }
        Ok(ExprKind::Path(path))
    }

    /// `return`, with a value when one follows.
    fn parse_return(&mut self) -> ParseResult<ExprKind> {
        self.bump();
        if !self.at_expression_start() {
            return Ok(ExprKind::Return(None));
        }
        Ok(ExprKind::Return(Some(self.parse_expr()?)))
    }

    /// `()` or `(expression)`. A satisfaction test stays allowed inside (§3.9, rule 2).
    fn parse_parenthesized(&mut self) -> ParseResult<ExprKind> {
        self.bump();
        if self.eat(Punctuation::CloseParen) {
            return Ok(ExprKind::Unit);
        }
        let restrictions = super::Restrictions {
            satisfaction_tests: self.restrictions.satisfaction_tests,
            ..super::Restrictions::default()
        };
        let inner = self.with_restrictions(restrictions, Parser::parse_expr)?;
        self.expect(Punctuation::CloseParen)?;
        Ok(ExprKind::Paren(inner))
    }

    /// `[a, b]`, `[value; count]`, `[]` (§5.12).
    fn parse_array(&mut self) -> ParseResult<ExprKind> {
        self.bump();
        if self.eat(Punctuation::CloseBracket) {
            return Ok(ExprKind::Array(Vec::new()));
        }
        let first = self.unrestricted(Parser::parse_expr)?;
        if self.eat(Punctuation::Semicolon) {
            let count = self.unrestricted(Parser::parse_expr)?;
            self.expect(Punctuation::CloseBracket)?;
            return Ok(ExprKind::ArrayRepeat {
                value: first,
                count,
            });
        }
        let mut elements = vec![first];
        if self.eat(Punctuation::Comma) {
            let rest = self.unrestricted(|parser| {
                parser.parse_comma_list(
                    Punctuation::CloseBracket,
                    Parser::parse_expr,
                )
            })?;
            elements.extend(rest);
        } else {
            self.expect(Punctuation::CloseBracket)?;
        }
        Ok(ExprKind::Array(elements))
    }

    /// `if condition { } else if condition { } else { }` (§5.13).
    pub(super) fn parse_if(&mut self) -> ParseResult<If> {
        self.expect_keyword(Keyword::If)?;
        let condition = self.parse_condition()?;
        let then = self.parse_block()?;
        if !self.eat_keyword(Keyword::Else) {
            return Ok(If {
                condition,
                then,
                otherwise: None,
            });
        }
        let otherwise = if self.at_keyword(Keyword::If) {
            let start: Span = self.peek().span;
            let nested = self.parse_if()?;
            let span = self.span_from(start);
            Else::If(self.new_expr(ExprKind::If(nested), span))
        } else {
            Else::Block(self.parse_block()?)
        };
        Ok(If {
            condition,
            then,
            otherwise: Some(otherwise),
        })
    }

    /// `match scrutinee { arms }` (§5.13).
    pub(super) fn parse_match(&mut self) -> ParseResult<Match> {
        self.expect_keyword(Keyword::Match)?;
        let scrutinee = self.parse_condition()?;
        self.expect(Punctuation::OpenBrace)?;
        let mut arms = Vec::new();
        while !self.at(Punctuation::CloseBrace) && !self.at_end() {
            match self.unrestricted(Parser::parse_arm) {
                Ok(arm) => arms.push(arm),
                Err(_) => self.recover_statement(),
            }
        }
        self.expect(Punctuation::CloseBrace)?;
        Ok(Match { scrutinee, arms })
    }

    /// The condition of `if` and `while`, the scrutinee of `match`, the expression after
    /// `in`: a `{` there opens the block (Appendix A.5, rule 3).
    pub(super) fn parse_condition(&mut self) -> ParseResult<ExprId> {
        let restrictions = super::Restrictions {
            no_brace_initializer: true,
            ..super::Restrictions::default()
        };
        self.with_restrictions(restrictions, Parser::parse_expr)
    }
}
