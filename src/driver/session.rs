use crate::ast::token::symbols;
use crate::base::diagnostics::{Diagnostic, DiagnosticSink};
use crate::base::intern::Interner;
use crate::base::source::{FileId, SourceMap, Span};
use std::path::{Path, PathBuf};

/// What every pass of one compilation shares (CODING_GUIDELINES §8, rule 2).
#[derive(Debug)]
pub struct Session {
    pub sources: SourceMap,
    pub interner: Interner,
    pub diagnostics: DiagnosticSink,
}

/// A failure outside the program, such as a file that cannot be read. It has no span.
#[derive(Debug)]
pub struct DriverError {
    pub message: String,
}

impl DriverError {
    pub fn new(message: impl Into<String>) -> DriverError {
        DriverError {
            message: message.into(),
        }
    }
}

impl Session {
    pub fn new() -> Session {
        Session {
            sources: SourceMap::default(),
            interner: Interner::with_predefined(symbols::PREDEFINED),
            diagnostics: DiagnosticSink::default(),
        }
    }

    /// Reads a file into the source map. A file that is not valid UTF-8 is reported (§1.1,
    /// rule 1) and returns `None`: it is not lexed.
    pub fn load(&mut self, path: &Path) -> Result<Option<FileId>, DriverError> {
        let bytes = std::fs::read(path).map_err(|error| {
            DriverError::new(format!("cannot read {}: {error}", path.display()))
        })?;
        let (text, invalid_at) = match String::from_utf8(bytes) {
            Ok(text) => (text, None),
            Err(error) => {
                let valid_up_to = error.utf8_error().valid_up_to();
                let text =
                    String::from_utf8_lossy(error.as_bytes()).into_owned();
                // The source map drops a byte order mark, which shifts offsets.
                let mark = if text.starts_with('\u{feff}') { 3 } else { 0 };
                (text, Some(valid_up_to.saturating_sub(mark)))
            }
        };
        let file = self.add_text(path.to_owned(), text)?;
        let Some(offset) = invalid_at else {
            return Ok(Some(file));
        };
        let offset = u32::try_from(offset)
            .expect("the source map checked the file size");
        self.diagnostics.push(Diagnostic::error(
            "invalid-utf8",
            Span::new(file, offset, offset),
            "the file is not valid UTF-8 from here",
        ));
        Ok(None)
    }

    /// Adds text that is not read from a file, such as a printed AST, under a path that names
    /// it in diagnostics.
    pub fn add_text(
        &mut self,
        path: PathBuf,
        text: String,
    ) -> Result<FileId, DriverError> {
        self.sources.add(path.clone(), text).map_err(|_| {
            DriverError::new(format!("{} is larger than 4 GiB", path.display()))
        })
    }
}

impl Default for Session {
    fn default() -> Self {
        Session::new()
    }
}
