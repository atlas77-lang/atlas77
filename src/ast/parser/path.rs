//! Paths in types and in expressions (Appendix A.4, A.5).

use super::{ParseResult, Parser};
use crate::ast::node::{
    GenericArgs, Ident, Path, PathSegment, PrimitiveType, SegmentName,
};
use crate::ast::token::{Keyword, Punctuation, TokenKind};

/// Where a path is read: in a type, `<` always begins generic arguments; in an expression,
/// only when they parse and are followed by one of §5.5's tokens.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Context {
    Type,
    Expression,
}

impl Parser<'_> {
    /// `a::b`, as in namespaces and imports: identifiers only.
    pub(super) fn parse_simple_path(
        &mut self,
        what: &str,
    ) -> ParseResult<Vec<Ident>> {
        let mut path = vec![self.expect_ident(what)?];
        while self.eat(Punctuation::ColonColon) {
            path.push(self.expect_ident(what)?);
        }
        Ok(path)
    }

    pub(super) fn parse_type_path(&mut self) -> ParseResult<Path> {
        self.parse_path(Context::Type)
    }

    pub(super) fn parse_expr_path(&mut self) -> ParseResult<Path> {
        self.parse_path(Context::Expression)
    }

    /// Whether the next token can start a path.
    pub(super) fn at_path_start(&self) -> bool {
        match self.peek_kind() {
            TokenKind::Ident(_) | TokenKind::Keyword(Keyword::ThisType) => true,
            TokenKind::Keyword(keyword) => keyword.is_primitive_type(),
            _ => false,
        }
    }

    fn parse_path(&mut self, context: Context) -> ParseResult<Path> {
        let start = self.peek().span;
        let mut segments = vec![self.parse_first_segment(context)?];
        while self.at(Punctuation::ColonColon)
            && matches!(self.nth_kind(1), TokenKind::Ident(_))
        {
            self.bump();
            let segment_start = self.peek().span;
            let name = SegmentName::Ident(self.expect_ident("a name")?);
            let generics = self.parse_path_generics(context)?;
            segments.push(PathSegment {
                name,
                generics,
                span: self.span_from(segment_start),
            });
        }
        Ok(Path {
            segments,
            span: self.span_from(start),
        })
    }

    fn parse_first_segment(
        &mut self,
        context: Context,
    ) -> ParseResult<PathSegment> {
        let start = self.peek().span;
        let name = match self.peek_kind() {
            TokenKind::Ident(name) => {
                let span = self.bump().span;
                SegmentName::Ident(Ident { name, span })
            }
            TokenKind::Keyword(Keyword::ThisType) => {
                self.bump();
                SegmentName::This
            }
            TokenKind::Keyword(keyword) if keyword.is_primitive_type() => {
                self.bump();
                let primitive = PrimitiveType::from_keyword(keyword)
                    .expect("is_primitive_type matches from_keyword");
                SegmentName::Primitive(primitive)
            }
            _ => return Err(self.unexpected("a name")),
        };
        let generics = self.parse_path_generics(context)?;
        Ok(PathSegment {
            name,
            generics,
            span: self.span_from(start),
        })
    }

    fn parse_path_generics(
        &mut self,
        context: Context,
    ) -> ParseResult<Option<GenericArgs>> {
        if self.at(Punctuation::ColonColon) && self.nth_is(1, Punctuation::Less)
        {
            return Ok(Some(self.parse_generic_args(true)?));
        }
        if !self.at(Punctuation::Less) {
            return Ok(None);
        }
        match context {
            Context::Type => Ok(Some(self.parse_generic_args(false)?)),
            Context::Expression => Ok(self.speculate_expr_generics()),
        }
    }

    /// Generic arguments after a name in an expression, kept only when they parse and the
    /// token after them is one of `(`, `::`, `{`, `)`, `]`, `}`, `,`, `;`, or the end of the
    /// file (§5.5, rule 1). Otherwise `<` is the comparison.
    pub(super) fn speculate_expr_generics(&mut self) -> Option<GenericArgs> {
        self.speculate(
            |parser| parser.parse_generic_args(false),
            |parser| {
                parser.at_end()
                    || matches!(
                        parser.peek_kind(),
                        TokenKind::Punct(
                            Punctuation::OpenParen
                                | Punctuation::ColonColon
                                | Punctuation::OpenBrace
                                | Punctuation::CloseParen
                                | Punctuation::CloseBracket
                                | Punctuation::CloseBrace
                                | Punctuation::Comma
                                | Punctuation::Semicolon
                        )
                    )
            },
        )
    }
}
