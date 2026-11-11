use super::lex;
use crate::ast::token::{
    Keyword, Literal, Punctuation, TokenKind, TokenStream, symbols,
};
use crate::base::diagnostics::{DiagnosticSink, Severity};
use crate::base::intern::Interner;
use crate::base::source::SourceMap;
use std::path::PathBuf;

struct Lexed {
    stream: TokenStream,
    interner: Interner,
    diagnostics: Vec<(Severity, &'static str)>,
}

fn lexed(text: &str) -> Lexed {
    let mut sources = SourceMap::default();
    let file = sources
        .add(PathBuf::from("test.atlas"), text.to_owned())
        .expect("small file");
    let mut interner = Interner::with_predefined(symbols::PREDEFINED);
    let mut sink = DiagnosticSink::default();
    let stream = lex(file, sources.file(file).text(), &mut interner, &mut sink);
    let diagnostics = sink
        .iter()
        .map(|diagnostic| (diagnostic.severity, diagnostic.id))
        .collect();
    Lexed {
        stream,
        interner,
        diagnostics,
    }
}

/// The kinds of the tokens, without the final `EndOfFile`.
fn kinds(text: &str) -> Vec<TokenKind> {
    let lexed = lexed(text);
    assert!(
        lexed.diagnostics.is_empty(),
        "unexpected diagnostics: {:?}",
        lexed.diagnostics
    );
    let mut kinds: Vec<TokenKind> =
        lexed.stream.tokens.iter().map(|token| token.kind).collect();
    assert_eq!(kinds.pop(), Some(TokenKind::EndOfFile));
    kinds
}

fn single_literal(text: &str) -> Literal {
    match kinds(text).as_slice() {
        [TokenKind::Literal(literal)] => *literal,
        other => panic!("expected one literal, got {other:?}"),
    }
}

fn errors(text: &str) -> Vec<&'static str> {
    lexed(text)
        .diagnostics
        .into_iter()
        .map(|(_, id)| id)
        .collect()
}

#[test]
fn identifiers_keywords_and_underscore() {
    let lexed = lexed("fun main _ _x été global");
    let kinds: Vec<TokenKind> =
        lexed.stream.tokens.iter().map(|token| token.kind).collect();
    assert_eq!(kinds[0], TokenKind::Keyword(Keyword::Fun));
    assert!(
        matches!(kinds[1], TokenKind::Ident(symbol) if lexed.interner.resolve(symbol) == "main")
    );
    assert_eq!(kinds[2], TokenKind::Underscore);
    assert!(
        matches!(kinds[3], TokenKind::Ident(symbol) if lexed.interner.resolve(symbol) == "_x")
    );
    assert!(
        matches!(kinds[4], TokenKind::Ident(symbol) if lexed.interner.resolve(symbol) == "été")
    );
    assert_eq!(kinds[5], TokenKind::Ident(symbols::GLOBAL));
}

#[test]
fn reserved_keyword_is_reported_and_read_as_identifier() {
    let lexed = lexed("class");
    assert_eq!(
        lexed.diagnostics,
        vec![(Severity::Error, "reserved-keyword")]
    );
    assert!(matches!(lexed.stream.tokens[0].kind, TokenKind::Ident(_)));
}

#[test]
fn punctuation_takes_the_longest_match() {
    assert_eq!(
        kinds(">>= :: ... -> =>"),
        vec![
            TokenKind::Punct(Punctuation::ShiftRightEqual),
            TokenKind::Punct(Punctuation::ColonColon),
            TokenKind::Punct(Punctuation::Ellipsis),
            TokenKind::Punct(Punctuation::Arrow),
            TokenKind::Punct(Punctuation::FatArrow),
        ]
    );
}

#[test]
fn reserved_tokens_are_errors() {
    assert_eq!(errors("a..b"), vec!["reserved-token"]);
    assert_eq!(errors("x<-1"), vec!["reserved-token"]);
    assert_eq!(errors("@"), vec!["invalid-character"]);
    assert_eq!(errors("a\u{a0}b"), vec!["invalid-character"]);
}

#[test]
fn integers() {
    let integer = |value, unsigned| Literal::Integer { value, unsigned };
    assert_eq!(single_literal("1_000_000"), integer(1_000_000, false));
    assert_eq!(single_literal("0xFF"), integer(255, false));
    assert_eq!(single_literal("0xFFu"), integer(255, true));
    assert_eq!(single_literal("0o17"), integer(15, false));
    assert_eq!(single_literal("0b1010"), integer(10, false));
    assert_eq!(single_literal("007"), integer(7, false));
    assert_eq!(single_literal("42u"), integer(42, true));
    assert_eq!(
        single_literal("18446744073709551615u"),
        integer(u64::MAX, true)
    );
}

#[test]
fn malformed_integers() {
    assert_eq!(errors("1__0"), vec!["misplaced-digit-separator"]);
    assert_eq!(errors("10_"), vec!["misplaced-digit-separator"]);
    assert_eq!(errors("0x_1"), vec!["misplaced-digit-separator"]);
    assert_eq!(errors("0x"), vec!["missing-digits"]);
    assert_eq!(errors("0b102"), vec!["invalid-digit"]);
    assert_eq!(errors("0X1F"), vec!["uppercase-literal-prefix"]);
    assert_eq!(errors("12px"), vec!["invalid-literal-suffix"]);
    assert_eq!(errors("1U"), vec!["invalid-literal-suffix"]);
    assert_eq!(errors("18446744073709551616"), vec!["integer-too-large"]);
}

#[test]
fn floats_keep_their_digits() {
    let lexed = lexed("1.5 6.674_30e-11 1e9 2.5E+3 123f");
    let digits: Vec<&str> = lexed
        .stream
        .tokens
        .iter()
        .filter_map(|token| match token.kind {
            TokenKind::Literal(Literal::Float { digits }) => {
                Some(lexed.interner.resolve(digits))
            }
            _ => None,
        })
        .collect();
    assert_eq!(digits, vec!["1.5", "6.67430e-11", "1e9", "2.5E+3", "123"]);
}

#[test]
fn a_point_without_digits_after_it_is_member_access() {
    assert_eq!(
        kinds("1.max"),
        vec![
            TokenKind::Literal(Literal::Integer {
                value: 1,
                unsigned: false
            }),
            TokenKind::Punct(Punctuation::Dot),
            kinds("max")[0],
        ]
    );
    assert_eq!(errors("1.5u"), vec!["invalid-literal-suffix"]);
}

#[test]
fn strings_and_escapes() {
    // The second literal holds a real CRLF line ending, which becomes one line feed.
    let lexed = lexed("\"a\\tb\\x41\\u{1F600}\" \"line\r\nnext\"");
    let texts: Vec<&str> = lexed
        .stream
        .tokens
        .iter()
        .filter_map(|token| match token.kind {
            TokenKind::Literal(Literal::String(text)) => {
                Some(lexed.interner.resolve(text))
            }
            _ => None,
        })
        .collect();
    assert_eq!(texts, vec!["a\tbA\u{1F600}", "line\nnext"]);
}

#[test]
fn unknown_escape_warns_in_strings_and_keeps_the_backslash() {
    let lexed = lexed(r#""C:\path""#);
    assert_eq!(
        lexed.diagnostics,
        vec![(Severity::Warning, "unknown-escape")]
    );
    let TokenKind::Literal(Literal::String(text)) = lexed.stream.tokens[0].kind
    else {
        panic!("expected a string");
    };
    assert_eq!(lexed.interner.resolve(text), "C:\\path");
}

#[test]
fn malformed_text_literals() {
    assert_eq!(errors(r#""\x80""#), vec!["malformed-escape"]);
    assert_eq!(errors(r#""\u{D800}""#), vec!["malformed-escape"]);
    assert_eq!(errors(r#""\u{110000}""#), vec!["malformed-escape"]);
    assert_eq!(errors(r#""\u41""#), vec!["malformed-escape"]);
    assert_eq!(errors("\"open"), vec!["unterminated-string"]);
    assert_eq!(errors("'ab'"), vec!["char-too-long"]);
    assert_eq!(errors("''"), vec!["empty-char"]);
    assert_eq!(errors("'a"), vec!["unterminated-char"]);
    assert_eq!(errors(r"'\q'"), vec!["unknown-escape"]);
}

#[test]
fn characters() {
    assert_eq!(single_literal("'a'"), Literal::Char('a'));
    assert_eq!(single_literal(r"'\''"), Literal::Char('\''));
    assert_eq!(single_literal("'€'"), Literal::Char('€'));
}

#[test]
fn comments_are_skipped_and_block_comments_do_not_nest() {
    assert_eq!(kinds("// line\n/* block */ /* a /* b */"), vec![]);
    assert_eq!(errors("/* open"), vec!["unclosed-block-comment"]);
}

#[test]
fn doc_blocks_join_consecutive_lines() {
    let lexed = lexed("//! first\n//!second\n    //! third\nfun");
    assert_eq!(lexed.stream.docs.len(), 1);
    let block = lexed.stream.docs.iter().next().expect("one block");
    assert_eq!(block.text, "first\nsecond\nthird");
    assert!(block.starts_file);
    assert!(!block.blank_line_after);
}

#[test]
fn a_blank_line_detaches_a_doc_block() {
    let lexed = lexed("//! file\n\n// note\n//! item\nfun");
    let blocks: Vec<_> = lexed.stream.docs.iter().collect();
    assert_eq!(blocks.len(), 2);
    assert!(blocks[0].starts_file && blocks[0].blank_line_after);
    assert!(!blocks[1].starts_file && !blocks[1].blank_line_after);
}

#[test]
fn spans_cover_tokens() {
    let lexed = lexed("let x = 10;");
    let spans: Vec<(u32, u32)> = lexed
        .stream
        .tokens
        .iter()
        .map(|token| (token.span.start, token.span.end))
        .collect();
    assert_eq!(
        spans,
        vec![(0, 3), (4, 5), (6, 7), (8, 10), (10, 11), (11, 11)]
    );
}
