//! The parser's messages, one constructor each (CODING_GUIDELINES §4, rule 2).

use crate::base::diagnostics::Diagnostic;
use crate::base::source::Span;

pub fn expected(span: Span, expected: &str, found: &str) -> Diagnostic {
    Diagnostic::error(
        "unexpected-token",
        span,
        format!("expected {expected}, found {found}"),
    )
}

pub fn missing_semicolon(span: Span, found: &str) -> Diagnostic {
    Diagnostic::error(
        "missing-semicolon",
        span,
        format!("expected `;`, found {found}"),
    )
    .with_suggestion(span, ";", "add `;`")
    .with_note("every expression statement ends with `;`, the last one of a block included")
}

pub fn nesting_too_deep(span: Span) -> Diagnostic {
    Diagnostic::error(
        "nesting-too-deep",
        span,
        "expressions, types, patterns and blocks nest more than 256 levels deep here",
    )
}

pub fn doc_documents_nothing(span: Span) -> Diagnostic {
    Diagnostic::warning(
        "doc-comment-documents-nothing",
        span,
        "this documentation comment documents nothing",
    )
    .with_note(
        "a `//!` block documents the declaration right after it, with no blank line between; \
         one that opens the file and is followed by a blank line documents the file",
    )
}

pub fn redundant_semicolon(span: Span) -> Diagnostic {
    Diagnostic::warning("redundant-semicolon", span, "unnecessary `;`")
        .with_suggestion(span, "", "remove it")
}

pub fn chained_comparison(span: Span) -> Diagnostic {
    Diagnostic::error("chained-comparison", span, "comparisons do not chain")
        .with_note("write `a < b && b < c`, or parenthesize to compare a comparison's result")
}

pub fn member_visibility(span: Span, keyword: &str) -> Diagnostic {
    Diagnostic::error(
        "member-visibility",
        span,
        format!("a member carries no visibility of its own: use a `{keyword}:` label"),
    )
    .with_note("each label applies to the members after it, until the next label")
}

pub fn variant_after_member(span: Span) -> Diagnostic {
    Diagnostic::error(
        "variant-after-member",
        span,
        "an enum's variants come before its members",
    )
}

pub fn reference_to_reference(span: Span) -> Diagnostic {
    Diagnostic::error(
        "reference-to-reference",
        span,
        "no reference designates a reference",
    )
}

pub fn const_pointer(span: Span) -> Diagnostic {
    Diagnostic::error(
        "const-pointer",
        span,
        "`*const T` is written `*T`: a pointer is read-only unless written `*mut T`",
    )
    .with_suggestion(span, "", "remove `const`")
}

pub fn mutable_address_of(span: Span) -> Diagnostic {
    Diagnostic::error(
        "mutable-address-of",
        span,
        "`&mut` is not an expression: `&e` takes an address, and references are formed by binding",
    )
}

pub fn tilde_destructor(span: Span) -> Diagnostic {
    Diagnostic::error(
        "tilde-destructor",
        span,
        "a destructor is written `fun destroy(&mut this) { ... }`",
    )
}

pub fn attribute_on_statement(span: Span) -> Diagnostic {
    Diagnostic::error(
        "attribute-on-statement",
        span,
        "statements and expressions carry no attributes",
    )
}

pub fn attribute_on_function_type(span: Span) -> Diagnostic {
    Diagnostic::error(
        "attribute-on-function-type",
        span,
        "the parameters of a function type carry no attributes",
    )
    .with_note("`#[escapes]` belongs on the parameter of a function declaration, not on its type")
}

pub fn operator_as(span: Span) -> Diagnostic {
    Diagnostic::error(
        "operator-as",
        span,
        "user-defined conversions with `operator as` are not in the core",
    )
    .with_note("write a named method instead: `fun to_kelvin(&this) -> kelvin`")
}

pub fn misplaced_file_attribute(span: Span) -> Diagnostic {
    Diagnostic::error(
        "misplaced-file-attribute",
        span,
        "`#![...]` must come before the first item of the file",
    )
}

pub fn float_pattern(span: Span) -> Diagnostic {
    Diagnostic::error(
        "float-pattern",
        span,
        "floating-point values are never matched against literals",
    )
}

pub fn unmatched_close(span: Span, found: &str) -> Diagnostic {
    Diagnostic::error(
        "unmatched-delimiter",
        span,
        format!("{found} closes nothing"),
    )
}
