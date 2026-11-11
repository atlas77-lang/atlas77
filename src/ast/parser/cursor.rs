//! Reading tokens: lookahead, consumption, expectations, closing-angle splitting and
//! speculation snapshots.

use super::{ParseResult, Parser, diagnostics};
use crate::ast::node::Ident;
use crate::ast::token::{Keyword, Punctuation, Token, TokenKind};
use crate::base::intern::Symbol;
use crate::base::source::Span;

/// Where the parser was, so a speculative parse can be undone: the cursor, and the lengths of
/// every arena and of the diagnostics.
pub(super) struct Snapshot {
    position: usize,
    split: Option<Token>,
    previous: Span,
    diagnostics: usize,
    lengths: [usize; 7],
}

impl Parser<'_> {
    pub(super) fn peek(&self) -> Token {
        self.nth(0)
    }

    pub(super) fn peek_kind(&self) -> TokenKind {
        self.peek().kind
    }

    /// The token `n` positions ahead; `nth(0)` is the next one.
    pub(super) fn nth(&self, n: usize) -> Token {
        let (offset, n) = match self.split {
            Some(token) if n == 0 => return token,
            Some(_) => (1, n - 1),
            None => (0, n),
        };
        let index = (self.position + offset + n).min(self.tokens.len() - 1);
        self.tokens[index]
    }

    pub(super) fn nth_kind(&self, n: usize) -> TokenKind {
        self.nth(n).kind
    }

    pub(super) fn bump(&mut self) -> Token {
        let token = match self.split.take() {
            Some(token) => token,
            None => {
                let token = self.peek();
                if self.position + 1 < self.tokens.len() {
                    self.position += 1;
                }
                token
            }
        };
        self.previous = token.span;
        token
    }

    /// The span of the token consumed last.
    pub(super) fn previous_span(&self) -> Span {
        self.previous
    }

    /// From `start` to the end of the token consumed last.
    pub(super) fn span_from(&self, start: Span) -> Span {
        let end = self.previous_span();
        if end.end < start.start {
            return start;
        }
        start.to(end)
    }

    pub(super) fn at(&self, punct: Punctuation) -> bool {
        self.peek_kind() == TokenKind::Punct(punct)
    }

    pub(super) fn nth_is(&self, n: usize, punct: Punctuation) -> bool {
        self.nth_kind(n) == TokenKind::Punct(punct)
    }

    pub(super) fn at_keyword(&self, keyword: Keyword) -> bool {
        self.peek_kind() == TokenKind::Keyword(keyword)
    }

    /// An identifier used as a contextual keyword (§1.5): `global`, `is`, `mut`, `type`,
    /// `primitive`.
    pub(super) fn at_contextual(&self, word: Symbol) -> bool {
        self.peek_kind() == TokenKind::Ident(word)
    }

    pub(super) fn at_end(&self) -> bool {
        self.peek_kind() == TokenKind::EndOfFile
    }

    pub(super) fn eat(&mut self, punct: Punctuation) -> bool {
        let found = self.at(punct);
        if found {
            self.bump();
        }
        found
    }

    pub(super) fn eat_keyword(&mut self, keyword: Keyword) -> bool {
        let found = self.at_keyword(keyword);
        if found {
            self.bump();
        }
        found
    }

    pub(super) fn eat_contextual(&mut self, word: Symbol) -> bool {
        let found = self.at_contextual(word);
        if found {
            self.bump();
        }
        found
    }

    pub(super) fn expect(&mut self, punct: Punctuation) -> ParseResult<Span> {
        if self.at(punct) {
            return Ok(self.bump().span);
        }
        Err(self.unexpected(&format!("`{}`", punct.text())))
    }

    pub(super) fn expect_keyword(
        &mut self,
        keyword: Keyword,
    ) -> ParseResult<Span> {
        if self.at_keyword(keyword) {
            return Ok(self.bump().span);
        }
        Err(self.unexpected(&format!("`{}`", keyword.text())))
    }

    pub(super) fn expect_ident(&mut self, what: &str) -> ParseResult<Ident> {
        match self.peek_kind() {
            TokenKind::Ident(name) => {
                let span = self.bump().span;
                Ok(Ident { name, span })
            }
            _ => Err(self.unexpected(what)),
        }
    }

    /// A missing `;` is reported, but the construct before it is kept: the next token most
    /// likely starts the next statement. Before an `Error` token, the lexer's report stands
    /// for both.
    pub(super) fn expect_semicolon(&mut self) {
        if !self.eat(Punctuation::Semicolon)
            && self.peek_kind() != TokenKind::Error
        {
            let span = self.previous_span().end_point();
            let found = self.describe(self.peek_kind());
            self.report(diagnostics::missing_semicolon(span, &found));
        }
    }

    /// Reports that `expected` was not found, unless the token found is an `Error` token,
    /// which the lexer already reported.
    pub(super) fn unexpected(&mut self, expected: &str) -> super::Reported {
        let token = self.peek();
        if token.kind == TokenKind::Error {
            return super::Reported;
        }
        let found = self.describe(token.kind);
        self.report(diagnostics::expected(token.span, expected, &found))
    }

    /// How a token is named in a message.
    pub(super) fn describe(&self, kind: TokenKind) -> String {
        match kind {
            TokenKind::Ident(name) => {
                format!("`{}`", self.interner.resolve(name))
            }
            TokenKind::Underscore => "`_`".to_owned(),
            TokenKind::Keyword(keyword) => format!("`{}`", keyword.text()),
            TokenKind::Punct(punct) => format!("`{}`", punct.text()),
            TokenKind::Literal(_) => "a literal".to_owned(),
            TokenKind::Doc(_) => "a documentation comment".to_owned(),
            TokenKind::Error => "an invalid token".to_owned(),
            TokenKind::EndOfFile => "the end of the file".to_owned(),
        }
    }

    /// Consumes a `>` closing a generic list, splitting `>>`, `>=` and `>>=` (§1.3, rule 2).
    pub(super) fn eat_closing_angle(&mut self) -> bool {
        let token = self.peek();
        let rest = match token.kind {
            TokenKind::Punct(Punctuation::Greater) => {
                self.bump();
                return true;
            }
            TokenKind::Punct(Punctuation::ShiftRight) => Punctuation::Greater,
            TokenKind::Punct(Punctuation::GreaterEqual) => Punctuation::Equal,
            TokenKind::Punct(Punctuation::ShiftRightEqual) => {
                Punctuation::GreaterEqual
            }
            _ => return false,
        };
        self.bump();
        let file = token.span.file;
        let first = token.span.start;
        self.previous = Span::new(file, first, first + 1);
        let span = Span::new(file, first + 1, token.span.end);
        self.split = Some(Token {
            kind: TokenKind::Punct(rest),
            span,
        });
        true
    }

    /// Whether the next token can close a generic list.
    pub(super) fn at_closing_angle(&self) -> bool {
        matches!(
            self.peek_kind(),
            TokenKind::Punct(
                Punctuation::Greater
                    | Punctuation::ShiftRight
                    | Punctuation::GreaterEqual
                    | Punctuation::ShiftRightEqual
            )
        )
    }

    pub(super) fn snapshot(&self) -> Snapshot {
        Snapshot {
            position: self.position,
            split: self.split,
            previous: self.previous,
            diagnostics: self.diagnostics.len(),
            lengths: self.arena_lengths(),
        }
    }

    /// Undoes everything since `snapshot`: tokens read, nodes built, diagnostics reported.
    pub(super) fn restore(&mut self, snapshot: Snapshot) {
        self.position = snapshot.position;
        self.split = snapshot.split;
        self.previous = snapshot.previous;
        self.diagnostics.truncate(snapshot.diagnostics);
        let [items, members, exprs, stmts, blocks, patterns, types] =
            snapshot.lengths;
        self.ast.items.truncate(items);
        self.ast.members.truncate(members);
        self.ast.exprs.truncate(exprs);
        self.ast.stmts.truncate(stmts);
        self.ast.blocks.truncate(blocks);
        self.ast.patterns.truncate(patterns);
        self.ast.types.truncate(types);
    }

    fn arena_lengths(&self) -> [usize; 7] {
        [
            self.ast.items.len(),
            self.ast.members.len(),
            self.ast.exprs.len(),
            self.ast.stmts.len(),
            self.ast.blocks.len(),
            self.ast.patterns.len(),
            self.ast.types.len(),
        ]
    }

    /// Elements separated by commas, up to `close`, which is consumed. A trailing comma is
    /// allowed (Appendix A, decision on every list). The opening token is already consumed.
    pub(super) fn parse_comma_list<T>(
        &mut self,
        close: Punctuation,
        mut element: impl FnMut(&mut Self) -> ParseResult<T>,
    ) -> ParseResult<Vec<T>> {
        let mut elements = Vec::new();
        loop {
            if self.eat(close) {
                return Ok(elements);
            }
            elements.push(element(self)?);
            if self.eat(Punctuation::Comma) {
                continue;
            }
            if self.eat(close) {
                return Ok(elements);
            }
            return Err(self.unexpected(&format!("`,` or `{}`", close.text())));
        }
    }

    /// Runs `parse` speculatively: keeps its result when it succeeds and `accept` agrees,
    /// otherwise undoes it and returns `None`.
    pub(super) fn speculate<T>(
        &mut self,
        parse: impl FnOnce(&mut Self) -> ParseResult<T>,
        accept: impl FnOnce(&Self) -> bool,
    ) -> Option<T> {
        let snapshot = self.snapshot();
        match parse(self) {
            Ok(value) if accept(self) => Some(value),
            _ => {
                self.restore(snapshot);
                None
            }
        }
    }
}
