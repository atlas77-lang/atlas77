//! The lexer's messages, one constructor each (CODING_GUIDELINES §4, rule 2).

use crate::base::diagnostics::Diagnostic;
use crate::base::source::Span;

pub fn invalid_character(span: Span, character: char) -> Diagnostic {
    let shown = if character.is_whitespace() || character.is_control() {
        format!("U+{:04X}", u32::from(character))
    } else {
        format!("`{character}`")
    };
    let diagnostic = Diagnostic::error(
        "invalid-character",
        span,
        format!("{shown} is not allowed here"),
    );
    if character.is_whitespace() {
        // §1.2, rule 1: only space, tab, line feed, form feed and carriage return separate tokens.
        diagnostic.with_note(
            "only spaces, tabs, form feeds and line endings are whitespace",
        )
    } else {
        diagnostic
    }
}

pub fn unclosed_block_comment(span: Span) -> Diagnostic {
    Diagnostic::error(
        "unclosed-block-comment",
        span,
        "block comment is never closed",
    )
    .with_note("block comments do not nest")
}

pub fn unterminated_string(span: Span) -> Diagnostic {
    Diagnostic::error(
        "unterminated-string",
        span,
        "string literal is never closed",
    )
}

pub fn unterminated_char(span: Span) -> Diagnostic {
    Diagnostic::error(
        "unterminated-char",
        span,
        "character literal is never closed",
    )
}

pub fn empty_char(span: Span) -> Diagnostic {
    Diagnostic::error("empty-char", span, "character literal is empty")
}

pub fn char_too_long(span: Span) -> Diagnostic {
    Diagnostic::error(
        "char-too-long",
        span,
        "character literal holds more than one character",
    )
    .with_note("a string literal is written with double quotes")
}

pub fn unknown_escape_in_char(span: Span, escape: &str) -> Diagnostic {
    Diagnostic::error(
        "unknown-escape",
        span,
        format!("unknown escape `{escape}`"),
    )
}

pub fn unknown_escape_in_string(span: Span, escape: &str) -> Diagnostic {
    // §1.6.3, rule 3: a warning in a string, which keeps both characters.
    Diagnostic::warning(
        "unknown-escape",
        span,
        format!("unknown escape `{escape}`, kept as written"),
    )
    .with_suggestion(
        span,
        format!("\\{escape}"),
        "write `\\\\` for a backslash",
    )
}

pub fn malformed_escape(span: Span, why: &str) -> Diagnostic {
    Diagnostic::error("malformed-escape", span, why.to_owned())
}

pub fn misplaced_separator(span: Span) -> Diagnostic {
    Diagnostic::error(
        "misplaced-digit-separator",
        span,
        "`_` must sit between two digits",
    )
}

pub fn missing_digits(span: Span, after: &str) -> Diagnostic {
    Diagnostic::error(
        "missing-digits",
        span,
        format!("`{after}` must be followed by digits"),
    )
}

pub fn invalid_digit(span: Span, digit: char, base: &str) -> Diagnostic {
    Diagnostic::error(
        "invalid-digit",
        span,
        format!("`{digit}` is not a {base} digit"),
    )
}

pub fn uppercase_prefix(span: Span, written: &str) -> Diagnostic {
    let lower = written.to_lowercase();
    Diagnostic::error(
        "uppercase-literal-prefix",
        span,
        format!("base prefixes are lowercase: write `{lower}`"),
    )
    .with_suggestion(span, lower, "use the lowercase prefix")
}

pub fn invalid_suffix(span: Span, suffix: &str) -> Diagnostic {
    Diagnostic::error(
        "invalid-literal-suffix",
        span,
        format!("`{suffix}` is not a literal suffix"),
    )
    .with_note("`u` makes an integer unsigned, and `f` makes a decimal literal floating point")
}

pub fn integer_too_large(span: Span) -> Diagnostic {
    Diagnostic::error(
        "integer-too-large",
        span,
        "integer literal does not fit in 64 bits",
    )
}

pub fn non_ascii_identifier(span: Span, text: &str) -> Diagnostic {
    Diagnostic::error(
        "non-ascii-identifier",
        span,
        format!("`{text}` is not an identifier: identifiers are ASCII letters, digits and `_`"),
    )
    .with_note("text outside ASCII belongs in string literals and comments")
}

pub fn reserved_keyword(
    span: Span,
    keyword: &str,
    feature: &str,
) -> Diagnostic {
    Diagnostic::error(
        "reserved-keyword",
        span,
        format!("`{keyword}` is reserved for {feature}"),
    )
}

pub fn reserved_token(span: Span, token: &str, feature: &str) -> Diagnostic {
    Diagnostic::error(
        "reserved-token",
        span,
        format!(
            "`{token}` is reserved for {feature}, which is not in the core"
        ),
    )
}

pub fn reserved_left_arrow(span: Span) -> Diagnostic {
    reserved_token(span, "<-", "guaranteed construction in place")
        .with_suggestion(
            span,
            "< -",
            "for a comparison with a negative value, add a space",
        )
}
