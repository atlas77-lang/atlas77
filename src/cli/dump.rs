use super::{Outcome, Stage, report};
use crate::ast;
use crate::driver::{self, Session};
use std::path::Path;

/// Prints the stage's form of the file to standard output and its diagnostics to standard
/// error.
pub fn run(stage: Stage, file: &Path) -> Outcome {
    let mut session = Session::new();
    let text = match stage {
        Stage::Tokens => driver::lex_file(&mut session, file)?
            .map(|(_, stream)| driver::dump::tokens(&session, &stream)),
        Stage::Ast => driver::parse_file(&mut session, file)?
            .map(|ast| ast::print::print(&ast, &session.interner)),
    };
    if let Some(text) = text {
        print!("{text}");
    }
    Ok(report(session))
}
