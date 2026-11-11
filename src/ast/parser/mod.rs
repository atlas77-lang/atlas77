//! The parser (Appendix A): tokens to an `Ast`. Recursive descent for items, statements, types
//! and patterns; precedence climbing for binary operators (§5.4).
//!
//! Errors: a function that fails returns `Err(Reported)` after pushing exactly one diagnostic.
//! Blocks, match arms, members and items catch it, skip to a synchronization point
//! (`recovery.rs`) and record an `Error` node, so one mistake gives one message.

mod attribute;
mod brace;
mod closure;
mod cursor;
mod diagnostics;
mod docs;
mod expr;
mod generics;
mod item;
mod member;
mod path;
mod pattern;
mod postfix;
mod recovery;
mod stmt;
mod ty;

use crate::ast::node::Ast;
use crate::ast::token::{DocBlock, DocId, Token, TokenStream};
use crate::base::diagnostics::{Diagnostic, DiagnosticSink};
use crate::base::index::IndexVec;
use crate::base::intern::Interner;
use crate::base::source::{FileId, Span};

/// Parses one file's tokens.
pub fn parse(
    file: FileId,
    stream: TokenStream,
    interner: &Interner,
    diagnostics: &mut DiagnosticSink,
) -> Ast {
    let mut parser = Parser::new(file, stream, interner, diagnostics);
    parser.parse_file();
    parser.finish()
}

/// The error has been reported; the caller recovers.
#[derive(Debug)]
pub(super) struct Reported;

type ParseResult<T> = Result<T, Reported>;

/// Deeper nesting is an error rather than a stack overflow (Appendix A.5, rule 8).
const MAXIMUM_DEPTH: u32 = 256;

/// Context that changes how an expression is read (Appendix A.5).
#[derive(Clone, Copy, Default)]
struct Restrictions {
    /// In a condition, a scrutinee or after `in`: `{` opens the block (rule 3).
    no_brace_initializer: bool,
    /// In a generic argument list: `>` closes the list (A.4, rule 2).
    no_greater: bool,
    /// In a `const_assert` condition: `T: C` is a satisfaction test (rule 7).
    satisfaction_tests: bool,
}

struct Parser<'a> {
    /// The tokens without documentation blocks, ending with `EndOfFile`.
    tokens: Vec<Token>,
    position: usize,
    /// The rest of a token split to close a generic list (§1.3, rule 2), read before
    /// `tokens[position]`.
    split: Option<Token>,
    /// The span of the token consumed last.
    previous: Span,
    docs: IndexVec<DocId, DocBlock>,
    /// For each token, the documentation block written just before it.
    doc_before: Vec<Option<DocId>>,
    doc_used: IndexVec<DocId, bool>,
    ast: Ast,
    interner: &'a Interner,
    diagnostics: &'a mut DiagnosticSink,
    restrictions: Restrictions,
    depth: u32,
}

impl<'a> Parser<'a> {
    fn new(
        file: FileId,
        stream: TokenStream,
        interner: &'a Interner,
        diagnostics: &'a mut DiagnosticSink,
    ) -> Parser<'a> {
        let (tokens, doc_before) = docs::separate(stream.tokens);
        let doc_used = stream.docs.iter().map(|_| false).collect();
        let previous = tokens[0].span.start_point();
        Parser {
            tokens,
            position: 0,
            split: None,
            previous,
            docs: stream.docs,
            doc_before,
            doc_used,
            ast: Ast::new(file),
            interner,
            diagnostics,
            restrictions: Restrictions::default(),
            depth: 0,
        }
    }

    fn finish(mut self) -> Ast {
        self.report_unused_docs();
        self.ast
    }

    fn report(&mut self, diagnostic: Diagnostic) -> Reported {
        self.diagnostics.push(diagnostic);
        Reported
    }

    /// Runs `parse` one level deeper, failing past `MAXIMUM_DEPTH`.
    fn nested<T>(
        &mut self,
        parse: impl FnOnce(&mut Self) -> ParseResult<T>,
    ) -> ParseResult<T> {
        if self.depth >= MAXIMUM_DEPTH {
            let span = self.peek().span;
            return Err(self.report(diagnostics::nesting_too_deep(span)));
        }
        self.depth += 1;
        let result = parse(self);
        self.depth -= 1;
        result
    }

    /// Runs `parse` with other restrictions, restoring the current ones afterwards.
    fn with_restrictions<T>(
        &mut self,
        restrictions: Restrictions,
        parse: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = std::mem::replace(&mut self.restrictions, restrictions);
        let result = parse(self);
        self.restrictions = saved;
        result
    }

    /// Runs `parse` with no restriction: inside parentheses, brackets, braces and argument
    /// lists, where a `{` or a `>` cannot be mistaken.
    fn unrestricted<T>(&mut self, parse: impl FnOnce(&mut Self) -> T) -> T {
        self.with_restrictions(Restrictions::default(), parse)
    }
}

#[cfg(test)]
mod tests;
