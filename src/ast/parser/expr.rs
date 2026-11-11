//! Expressions (§5, Appendix A.5): binary operators by precedence climbing over §5.4's
//! levels, then prefix operators, postfix operations and primaries.

use super::{ParseResult, Parser, Restrictions, diagnostics};
use crate::ast::node::{Argument, BinaryOp, Expr, ExprId, ExprKind, UnaryOp};
use crate::ast::token::{Keyword, Punctuation, TokenKind, symbols};
use crate::base::source::Span;

/// What follows an operand at the binary level.
#[derive(Clone, Copy)]
enum Operator {
    Binary(BinaryOp),
    As,
    Is,
}

/// `as` is level 11 and `is` level 7 (§5.4).
const AS_LEVEL: u8 = 11;
const IS_LEVEL: u8 = 7;

impl Parser<'_> {
    pub(super) fn parse_expr(&mut self) -> ParseResult<ExprId> {
        self.nested(|parser| parser.parse_binary(0))
    }

    pub(super) fn new_expr(&mut self, kind: ExprKind, span: Span) -> ExprId {
        self.ast.exprs.push(Expr { kind, span })
    }

    /// Operators of a level above `minimum`. Each operand on the right is read at the
    /// operator's own level, so operators of one level associate to the left (§5.4, rule 1).
    fn parse_binary(&mut self, minimum: u8) -> ParseResult<ExprId> {
        let start = self.peek().span;
        let mut left = self.parse_unary()?;
        let mut previous_level = None;
        while let Some(operator) = self.peek_operator() {
            let level = match operator {
                Operator::Binary(op) => op.level(),
                Operator::As => AS_LEVEL,
                Operator::Is => IS_LEVEL,
            };
            if level <= minimum {
                break;
            }
            let operator_span = self.bump().span;
            // §5.4, rule 2: comparisons do not chain.
            if matches!(level, 6 | 7) && previous_level == Some(level) {
                self.report(diagnostics::chained_comparison(operator_span));
            }
            previous_level = Some(level);
            let kind = match operator {
                Operator::Binary(op) => {
                    let right = self.parse_binary(level)?;
                    ExprKind::Binary { op, left, right }
                }
                Operator::As => ExprKind::As {
                    value: left,
                    ty: self.parse_type()?,
                },
                Operator::Is => ExprKind::Is {
                    scrutinee: left,
                    pattern: self.parse_pattern()?,
                },
            };
            let span = self.span_from(start);
            left = self.new_expr(kind, span);
        }
        Ok(left)
    }

    fn peek_operator(&self) -> Option<Operator> {
        let op = match self.peek_kind() {
            TokenKind::Keyword(Keyword::As) => return Some(Operator::As),
            TokenKind::Ident(symbols::IS) => return Some(Operator::Is),
            TokenKind::Punct(punct) => binary_operator(punct)?,
            _ => return None,
        };
        let closes_generics = matches!(
            op,
            BinaryOp::Greater | BinaryOp::GreaterEqual | BinaryOp::ShiftRight
        );
        if closes_generics && self.restrictions.no_greater {
            return None;
        }
        Some(Operator::Binary(op))
    }

    /// Prefix operators (§5.4, level 12).
    fn parse_unary(&mut self) -> ParseResult<ExprId> {
        if self.restrictions.satisfaction_tests
            && let Some(test) = self.speculate_satisfaction_test()
        {
            return Ok(test);
        }
        let start = self.peek().span;
        let op = match self.peek_kind() {
            TokenKind::Punct(Punctuation::Minus) => UnaryOp::Negate,
            TokenKind::Punct(Punctuation::Bang) => UnaryOp::Not,
            TokenKind::Punct(Punctuation::Tilde) => UnaryOp::BitNot,
            TokenKind::Punct(Punctuation::Star) => UnaryOp::Deref,
            TokenKind::Punct(
                Punctuation::Ampersand | Punctuation::AmpersandAmpersand,
            ) => UnaryOp::AddressOf,
            TokenKind::Keyword(Keyword::Move) => UnaryOp::Move,
            _ => return self.parse_postfix(),
        };
        let token = self.bump();
        if op == UnaryOp::AddressOf && self.at_contextual(symbols::MUT) {
            let span = token.span.to(self.peek().span);
            self.bump();
            self.report(diagnostics::mutable_address_of(span));
        }
        let mut operand = self.nested(Parser::parse_unary)?;
        if token.kind == TokenKind::Punct(Punctuation::AmpersandAmpersand) {
            // `&&x` is `&(&x)`.
            let inner = Span::new(
                token.span.file,
                token.span.start + 1,
                self.previous_span().end,
            );
            operand = self.new_expr(ExprKind::Unary { op, operand }, inner);
        }
        let span = self.span_from(start);
        Ok(self.new_expr(ExprKind::Unary { op, operand }, span))
    }

    /// `T: C<...>` in a `const_assert` condition (Appendix A.5, rule 7): a type followed by a
    /// single `:`.
    fn speculate_satisfaction_test(&mut self) -> Option<ExprId> {
        let start = self.peek().span;
        let parse_test = |parser: &mut Self| {
            let ty = parser.parse_type()?;
            parser.expect(Punctuation::Colon)?;
            let constraint = parser.parse_type_path()?;
            Ok((ty, constraint))
        };
        let (ty, constraint) = self.speculate(parse_test, |_| true)?;
        let span = self.span_from(start);
        Some(self.new_expr(ExprKind::Satisfies { ty, constraint }, span))
    }

    pub(super) fn parse_const_assert_condition(
        &mut self,
    ) -> ParseResult<ExprId> {
        let restrictions = Restrictions {
            satisfaction_tests: true,
            ..Restrictions::default()
        };
        self.with_restrictions(restrictions, Parser::parse_expr)
    }

    /// `(arguments)`, the `(` not yet consumed.
    pub(super) fn parse_arguments(&mut self) -> ParseResult<Vec<Argument>> {
        self.expect(Punctuation::OpenParen)?;
        self.unrestricted(|parser| {
            parser.parse_comma_list(
                Punctuation::CloseParen,
                Parser::parse_argument,
            )
        })
    }

    /// An expression, or `name...` expanding a pack (§9.8).
    pub(super) fn parse_argument(&mut self) -> ParseResult<Argument> {
        if matches!(self.peek_kind(), TokenKind::Ident(_))
            && self.nth_is(1, Punctuation::Ellipsis)
        {
            let pack = self.expect_ident("a pack")?;
            self.bump();
            return Ok(Argument::Expansion(pack));
        }
        Ok(Argument::Value(self.parse_expr()?))
    }

    /// Whether the next token can start an expression, for `return` with or without a value.
    pub(super) fn at_expression_start(&self) -> bool {
        match self.peek_kind() {
            TokenKind::Ident(_)
            | TokenKind::Literal(_)
            | TokenKind::Underscore => true,
            TokenKind::Keyword(keyword) => {
                keyword.is_primitive_type()
                    || matches!(
                        keyword,
                        Keyword::True
                            | Keyword::False
                            | Keyword::Null
                            | Keyword::This
                            | Keyword::ThisType
                            | Keyword::If
                            | Keyword::Match
                            | Keyword::Fun
                            | Keyword::Move
                            | Keyword::Return
                            | Keyword::Break
                            | Keyword::Continue
                    )
            }
            TokenKind::Punct(punct) => matches!(
                punct,
                Punctuation::OpenParen
                    | Punctuation::OpenBracket
                    | Punctuation::OpenBrace
                    | Punctuation::Dot
                    | Punctuation::Minus
                    | Punctuation::Bang
                    | Punctuation::Tilde
                    | Punctuation::Star
                    | Punctuation::Ampersand
                    | Punctuation::AmpersandAmpersand
            ),
            TokenKind::Doc(_) | TokenKind::Error | TokenKind::EndOfFile => {
                false
            }
        }
    }
}

fn binary_operator(punct: Punctuation) -> Option<BinaryOp> {
    let op = match punct {
        Punctuation::PipePipe => BinaryOp::Or,
        Punctuation::AmpersandAmpersand => BinaryOp::And,
        Punctuation::Pipe => BinaryOp::BitOr,
        Punctuation::Caret => BinaryOp::BitXor,
        Punctuation::Ampersand => BinaryOp::BitAnd,
        Punctuation::EqualEqual => BinaryOp::Equal,
        Punctuation::BangEqual => BinaryOp::NotEqual,
        Punctuation::Less => BinaryOp::Less,
        Punctuation::LessEqual => BinaryOp::LessEqual,
        Punctuation::Greater => BinaryOp::Greater,
        Punctuation::GreaterEqual => BinaryOp::GreaterEqual,
        Punctuation::ShiftLeft => BinaryOp::ShiftLeft,
        Punctuation::ShiftRight => BinaryOp::ShiftRight,
        Punctuation::Plus => BinaryOp::Add,
        Punctuation::Minus => BinaryOp::Subtract,
        Punctuation::Star => BinaryOp::Multiply,
        Punctuation::Slash => BinaryOp::Divide,
        Punctuation::Percent => BinaryOp::Remainder,
        _ => return None,
    };
    Some(op)
}
