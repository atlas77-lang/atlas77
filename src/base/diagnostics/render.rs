use super::Diagnostic;
use crate::base::source::SourceMap;

/// Renders a diagnostic as one line, in the form GCC and Clang use, which editors already
/// parse: `src/geo.atlas:12:5: error[unclosed-comment]: block comment is never closed`.
pub fn one_line(diagnostic: &Diagnostic, sources: &SourceMap) -> String {
    let span = diagnostic.span();
    let location = sources.location(span);
    format!(
        "{}:{}:{}: {}[{}]: {}",
        sources.file(span.file).path().display(),
        location.line,
        location.column,
        diagnostic.severity.name(),
        diagnostic.id,
        diagnostic.message,
    )
}

#[cfg(test)]
mod tests {
    use super::one_line;
    use crate::base::diagnostics::Diagnostic;
    use crate::base::source::{SourceMap, Span};
    use std::path::PathBuf;

    #[test]
    fn renders_path_line_column_severity_id_and_message() {
        let mut sources = SourceMap::default();
        let file = sources
            .add(
                PathBuf::from("geo.atlas"),
                "fun f() {\n    /* open\n".to_owned(),
            )
            .expect("small file");
        let diagnostic = Diagnostic::error(
            "unclosed-comment",
            Span::new(file, 14, 16),
            "block comment is never closed",
        );
        assert_eq!(
            one_line(&diagnostic, &sources),
            "geo.atlas:2:5: error[unclosed-comment]: block comment is never closed"
        );
    }
}
