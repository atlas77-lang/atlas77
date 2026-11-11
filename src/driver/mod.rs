//! The order of passes. This is the only module that knows it; the passes themselves only know
//! their input and output (CODING_GUIDELINES §8, rule 3).

pub mod dump;
mod files;
mod session;

pub use files::source_files;
pub use session::{DriverError, Session};

use crate::ast::node::Ast;
use crate::ast::token::TokenStream;
use crate::ast::{lexer, parser};
use crate::base::source::FileId;
use std::path::{Path, PathBuf};

/// Loads and lexes one file. `None` when the file could not be lexed (it was reported).
pub fn lex_file(
    session: &mut Session,
    path: &Path,
) -> Result<Option<(FileId, TokenStream)>, DriverError> {
    let Some(file) = session.load(path)? else {
        return Ok(None);
    };
    Ok(Some((file, lex(session, file))))
}

/// Loads, lexes and parses one file. `None` when the file could not be lexed (it was
/// reported).
pub fn parse_file(
    session: &mut Session,
    path: &Path,
) -> Result<Option<Ast>, DriverError> {
    let Some((file, stream)) = lex_file(session, path)? else {
        return Ok(None);
    };
    Ok(Some(parse(session, file, stream)))
}

/// Lexes and parses text that is not read from a file, named `path` in diagnostics.
pub fn parse_text(
    session: &mut Session,
    path: PathBuf,
    text: String,
) -> Result<Ast, DriverError> {
    let file = session.add_text(path, text)?;
    let stream = lex(session, file);
    Ok(parse(session, file, stream))
}

/// Checks every source file a path names (`source_files`). In M1, checking stops after
/// parsing.
pub fn check(path: &Path) -> Result<Session, DriverError> {
    let mut session = Session::new();
    for file in source_files(path)? {
        parse_file(&mut session, &file)?;
    }
    Ok(session)
}

fn lex(session: &mut Session, file: FileId) -> TokenStream {
    lexer::lex(
        file,
        session.sources.file(file).text(),
        &mut session.interner,
        &mut session.diagnostics,
    )
}

fn parse(session: &mut Session, file: FileId, stream: TokenStream) -> Ast {
    parser::parse(file, stream, &session.interner, &mut session.diagnostics)
}
