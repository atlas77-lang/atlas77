//! Blocks, statements and match arms (§6, Appendix A.6).

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::{
    Arm, BinaryOp, Block, BlockId, Body, ExprKind, Stmt, StmtId, StmtKind,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind};

impl Parser<'_> {
    /// `{ statements }`. A statement with an error becomes an `Error` statement, and the
    /// block goes on with the next one.
    pub(super) fn parse_block(&mut self) -> ParseResult<BlockId> {
        let start = self.expect(Punctuation::OpenBrace)?;
        let stmts =
            self.nested(|parser| Ok(parser.unrestricted(Parser::parse_stmts)))?;
        self.expect(Punctuation::CloseBrace)?;
        let span = self.span_from(start);
        Ok(self.ast.blocks.push(Block { stmts, span }))
    }

    fn parse_stmts(&mut self) -> Vec<StmtId> {
        let mut stmts = Vec::new();
        while !self.at(Punctuation::CloseBrace) && !self.at_end() {
            let start = self.peek().span;
            let kind = match self.parse_stmt() {
                Ok(Some(kind)) => kind,
                Ok(None) => continue,
                Err(_) => {
                    self.recover_statement();
                    StmtKind::Error
                }
            };
            let span = self.span_from(start);
            stmts.push(self.ast.stmts.push(Stmt { kind, span }));
        }
        stmts
    }

    /// A statement, or `None` for a lone `;`, which is a warning (Appendix A.6, rule 2).
    fn parse_stmt(&mut self) -> ParseResult<Option<StmtKind>> {
        let kind = match self.peek_kind() {
            TokenKind::Punct(Punctuation::Semicolon) => {
                let span = self.bump().span;
                self.report(diagnostics::redundant_semicolon(span));
                return Ok(None);
            }
            TokenKind::Punct(Punctuation::Hash) => {
                let span = self.peek().span;
                self.report(diagnostics::attribute_on_statement(span));
                self.parse_attributes()?;
                return self.parse_stmt();
            }
            TokenKind::Keyword(Keyword::Let) => self.parse_let()?,
            TokenKind::Keyword(Keyword::Const) => {
                StmtKind::Const(self.parse_constant(false)?)
            }
            TokenKind::Keyword(Keyword::ConstAssert) => {
                StmtKind::ConstAssert(self.parse_const_assert()?)
            }
            TokenKind::Keyword(Keyword::While) => self.parse_while()?,
            TokenKind::Keyword(Keyword::Loop) => {
                self.bump();
                StmtKind::Loop(self.parse_block()?)
            }
            TokenKind::Keyword(Keyword::For) => self.parse_for()?,
            TokenKind::Keyword(Keyword::Delete) => {
                self.bump();
                let place = self.parse_expr()?;
                self.expect_semicolon();
                StmtKind::Delete(place)
            }
            TokenKind::Punct(Punctuation::OpenBrace) => {
                StmtKind::Block(self.parse_block()?)
            }
            TokenKind::Keyword(Keyword::If | Keyword::Match) => {
                self.parse_control_stmt()?
            }
            _ => self.parse_expr_stmt()?,
        };
        Ok(Some(kind))
    }

    /// `let name: T = value;`, `let name: T;`, `let _ = value;` (§6.2).
    fn parse_let(&mut self) -> ParseResult<StmtKind> {
        self.bump();
        let name = self.parse_name("a variable name")?;
        let ty = if self.eat(Punctuation::Colon) {
            Some(self.parse_type()?)
        } else {
            None
        };
        let value = if self.eat(Punctuation::Equal) {
            Some(self.parse_expr()?)
        } else {
            None
        };
        self.expect_semicolon();
        Ok(StmtKind::Let { name, ty, value })
    }

    fn parse_while(&mut self) -> ParseResult<StmtKind> {
        self.bump();
        let condition = self.parse_condition()?;
        let body = self.parse_block()?;
        Ok(StmtKind::While { condition, body })
    }

    /// `for name in expression { }` (§12.2).
    fn parse_for(&mut self) -> ParseResult<StmtKind> {
        self.bump();
        let binding = self.parse_name("a loop variable")?;
        self.expect_keyword(Keyword::In)?;
        let iterable = self.parse_condition()?;
        let body = self.parse_block()?;
        Ok(StmtKind::For {
            binding,
            iterable,
            body,
        })
    }

    /// `if` and `match` at the start of a statement take no `;` (§6.5, rule 2).
    fn parse_control_stmt(&mut self) -> ParseResult<StmtKind> {
        let start = self.peek().span;
        let kind = if self.at_keyword(Keyword::If) {
            ExprKind::If(self.parse_if()?)
        } else {
            ExprKind::Match(self.parse_match()?)
        };
        let span = self.span_from(start);
        let expr = self.new_expr(kind, span);
        Ok(StmtKind::Expr {
            expr,
            semicolon: false,
        })
    }

    /// `expression;`, `place = value;`, `place op= value;` (§6.3 to §6.5).
    fn parse_expr_stmt(&mut self) -> ParseResult<StmtKind> {
        let expr = self.parse_expr()?;
        if let Some(op) = self.peek_assignment() {
            self.bump();
            let value = self.parse_expr()?;
            self.expect_semicolon();
            return Ok(StmtKind::Assign {
                place: expr,
                op,
                value,
            });
        }
        self.expect_semicolon();
        Ok(StmtKind::Expr {
            expr,
            semicolon: true,
        })
    }

    /// `Some(None)` for `=`, `Some(Some(op))` for `op=`.
    fn peek_assignment(&self) -> Option<Option<BinaryOp>> {
        let TokenKind::Punct(punct) = self.peek_kind() else {
            return None;
        };
        let op = match punct {
            Punctuation::Equal => return Some(None),
            Punctuation::PlusEqual => BinaryOp::Add,
            Punctuation::MinusEqual => BinaryOp::Subtract,
            Punctuation::StarEqual => BinaryOp::Multiply,
            Punctuation::SlashEqual => BinaryOp::Divide,
            Punctuation::PercentEqual => BinaryOp::Remainder,
            Punctuation::AmpersandEqual => BinaryOp::BitAnd,
            Punctuation::PipeEqual => BinaryOp::BitOr,
            Punctuation::CaretEqual => BinaryOp::BitXor,
            Punctuation::ShiftLeftEqual => BinaryOp::ShiftLeft,
            Punctuation::ShiftRightEqual => BinaryOp::ShiftRight,
            _ => return None,
        };
        Some(Some(op))
    }

    /// `p1, p2 => expression;` or `p1 => { block }` (§5.13, rule 2).
    pub(super) fn parse_arm(&mut self) -> ParseResult<Arm> {
        let start = self.peek().span;
        let mut patterns = vec![self.parse_pattern()?];
        while self.eat(Punctuation::Comma) {
            patterns.push(self.parse_pattern()?);
        }
        self.expect(Punctuation::FatArrow)?;
        let body = if self.at(Punctuation::OpenBrace) {
            let block = self.parse_block()?;
            if self.at(Punctuation::Semicolon) {
                let span = self.bump().span;
                self.report(diagnostics::redundant_semicolon(span));
            }
            Body::Block(block)
        } else {
            let expr = self.parse_expr()?;
            self.expect_semicolon();
            Body::Expr(expr)
        };
        Ok(Arm {
            patterns,
            body,
            span: self.span_from(start),
        })
    }
}
