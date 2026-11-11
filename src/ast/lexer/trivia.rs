//! Whitespace, comments and documentation blocks (§1.2).

use super::{Lexer, diagnostics};
use crate::ast::token::{DocBlock, TokenKind};

impl Lexer<'_> {
    /// Skips whitespace and comments up to the next token. Documentation blocks become `Doc`
    /// tokens on the way.
    pub(super) fn skip_trivia(&mut self) {
        loop {
            if self.skip_whitespace() >= 2 {
                self.mark_blank_line();
            }
            let rest = self.cursor.rest();
            if rest.starts_with("//!") {
                self.lex_doc_block();
            } else if rest.starts_with("//") {
                self.cursor.eat_while(|character| character != '\n');
            } else if rest.starts_with("/*") {
                self.skip_block_comment();
            } else {
                return;
            }
        }
    }

    /// Skips whitespace (§1.2, rule 1) and returns how many line feeds it held: two or more
    /// mean a blank line.
    fn skip_whitespace(&mut self) -> usize {
        let mut line_feeds = 0;
        self.cursor.eat_while(|character| {
            line_feeds += usize::from(character == '\n');
            matches!(character, ' ' | '\t' | '\n' | '\r' | '\u{c}')
        });
        line_feeds
    }

    fn mark_blank_line(&mut self) {
        if let Some(doc) = self.open_doc {
            self.docs[doc].blank_line_after = true;
        }
    }

    /// A block comment runs to the first `*/`; block comments do not nest (§1.2, rule 3).
    fn skip_block_comment(&mut self) {
        let start = self.cursor.position();
        self.cursor.eat_str("/*");
        match self.cursor.rest().find("*/") {
            Some(length) => {
                let end = self.cursor.position() + length + 2;
                while self.cursor.position() < end {
                    self.cursor.bump();
                }
            }
            None => {
                let span = self.span(start, start + 2);
                self.report(diagnostics::unclosed_block_comment(span));
                self.cursor.eat_while(|_| true);
            }
        }
    }

    /// Consecutive `//!` lines form one block (§1.2, rule 4).
    fn lex_doc_block(&mut self) {
        let start = self.cursor.position();
        let starts_file = self.tokens.is_empty();
        let mut lines: Vec<&str> = Vec::new();
        let mut end;
        loop {
            self.cursor.eat_str("//!");
            let line_start = self.cursor.position();
            self.cursor.eat_while(|character| character != '\n');
            end = self.cursor.position();
            let line = self.cursor.slice(line_start, end);
            let line = line.strip_suffix('\r').unwrap_or(line);
            lines.push(line.strip_prefix(' ').unwrap_or(line));
            if !self.next_line_continues_doc() {
                break;
            }
            self.cursor.eat_while(|character| {
                matches!(character, ' ' | '\t' | '\n' | '\r')
            });
        }
        let block = DocBlock {
            text: lines.join("\n"),
            span: self.span(start, end),
            starts_file,
            blank_line_after: false,
        };
        let doc = self.docs.push(block);
        self.tokens.push(crate::ast::token::Token {
            kind: TokenKind::Doc(doc),
            span: self.span(start, end),
        });
        self.open_doc = Some(doc);
    }

    /// Whether the next line, after indentation, is another `//!` line.
    fn next_line_continues_doc(&self) -> bool {
        let Some(next_line) = self.cursor.rest().strip_prefix('\n') else {
            return false;
        };
        next_line.trim_start_matches([' ', '\t']).starts_with("//!")
    }
}
