//! Text forms of intermediate representations, for `atlas77 dump`.

use super::Session;
use crate::ast::token::{Literal, TokenKind, TokenStream};
use std::fmt::Write as _;

/// One token per line: its position, then its kind and text.
pub fn tokens(session: &Session, stream: &TokenStream) -> String {
    let mut output = String::new();
    for token in &stream.tokens {
        let location = session.sources.location(token.span);
        let description = describe(session, stream, token.kind);
        writeln!(
            output,
            "{}:{} {description}",
            location.line, location.column
        )
        .expect("writing to a String cannot fail");
    }
    output
}

fn describe(
    session: &Session,
    stream: &TokenStream,
    kind: TokenKind,
) -> String {
    let text = |symbol| session.interner.resolve(symbol);
    match kind {
        TokenKind::Ident(symbol) => format!("ident {}", text(symbol)),
        TokenKind::Underscore => "underscore".to_owned(),
        TokenKind::Keyword(keyword) => format!("keyword {}", keyword.text()),
        TokenKind::Punct(punct) => format!("punct {}", punct.text()),
        TokenKind::Literal(Literal::Integer { value, unsigned }) => {
            format!("integer {value}{}", if unsigned { "u" } else { "" })
        }
        TokenKind::Literal(Literal::Float { digits }) => {
            format!("float {}", text(digits))
        }
        TokenKind::Literal(Literal::Char(character)) => {
            format!("char {character:?}")
        }
        TokenKind::Literal(Literal::String(symbol)) => {
            format!("string {:?}", text(symbol))
        }
        TokenKind::Doc(doc) => format!("doc {:?}", stream.docs[doc].text),
        TokenKind::Error => "error".to_owned(),
        TokenKind::EndOfFile => "end-of-file".to_owned(),
    }
}
