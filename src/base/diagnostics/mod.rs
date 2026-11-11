//! The one diagnostic type of the compiler (CODING_GUIDELINES §4).
//!
//! A diagnostic carries everything a renderer needs: severity, a stable id, a message, a
//! primary span, secondary labels, notes and suggestions. Today only the one-line form is
//! rendered (`render::one_line`); the rest is kept for a fuller renderer later.

mod render;
mod sink;

pub use render::one_line;
pub use sink::DiagnosticSink;

use crate::base::source::Span;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Severity {
    Error,
    Warning,
}

impl Severity {
    pub fn name(self) -> &'static str {
        match self {
            Severity::Error => "error",
            Severity::Warning => "warning",
        }
    }
}

/// A span with a message about it. The message may be empty.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Label {
    pub span: Span,
    pub message: String,
}

/// A replacement that fixes the problem.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Suggestion {
    pub span: Span,
    pub replacement: String,
    pub message: String,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Diagnostic {
    pub severity: Severity,
    /// A stable kebab-case name, such as `unclosed-comment`. Tests match it (`//~ ERROR id`),
    /// so messages can be reworded freely.
    pub id: &'static str,
    pub message: String,
    pub primary: Label,
    pub secondary: Vec<Label>,
    pub notes: Vec<String>,
    pub suggestions: Vec<Suggestion>,
}

impl Diagnostic {
    pub fn error(
        id: &'static str,
        span: Span,
        message: impl Into<String>,
    ) -> Diagnostic {
        Diagnostic::new(Severity::Error, id, span, message.into())
    }

    pub fn warning(
        id: &'static str,
        span: Span,
        message: impl Into<String>,
    ) -> Diagnostic {
        Diagnostic::new(Severity::Warning, id, span, message.into())
    }

    fn new(
        severity: Severity,
        id: &'static str,
        span: Span,
        message: String,
    ) -> Diagnostic {
        Diagnostic {
            severity,
            id,
            message,
            primary: Label {
                span,
                message: String::new(),
            },
            secondary: Vec::new(),
            notes: Vec::new(),
            suggestions: Vec::new(),
        }
    }

    /// Sets the message of the primary label.
    pub fn with_primary_label(
        mut self,
        message: impl Into<String>,
    ) -> Diagnostic {
        self.primary.message = message.into();
        self
    }

    pub fn with_label(
        mut self,
        span: Span,
        message: impl Into<String>,
    ) -> Diagnostic {
        self.secondary.push(Label {
            span,
            message: message.into(),
        });
        self
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Diagnostic {
        self.notes.push(note.into());
        self
    }

    pub fn with_suggestion(
        mut self,
        span: Span,
        replacement: impl Into<String>,
        message: impl Into<String>,
    ) -> Diagnostic {
        self.suggestions.push(Suggestion {
            span,
            replacement: replacement.into(),
            message: message.into(),
        });
        self
    }

    pub fn span(&self) -> Span {
        self.primary.span
    }
}
