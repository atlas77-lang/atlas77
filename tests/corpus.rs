//! The `.atlas` corpus (CODING_GUIDELINES §7): every file under `tests/corpus/` and
//! `examples/` is checked, and its diagnostics compared with the expectations written in it:
//!
//! ```text
//! let x = 1 //~ ERROR missing-semicolon        a diagnostic on this line
//! //~^ WARNING redundant-semicolon            on the line above (one `^` per line up)
//! ```
//!
//! Every diagnostic must be expected and every expectation met. A file that expects nothing
//! must also print stably: printing it, parsing the result and printing again gives the same
//! text, with no diagnostic.

use atlas_77::ast::print::print;
use atlas_77::base::diagnostics::Severity;
use atlas_77::driver::{self, Session};
use std::path::{Path, PathBuf};

#[derive(Clone, PartialEq, Eq, Debug)]
struct Expectation {
    line: u32,
    severity: Severity,
    id: String,
}

#[test]
fn corpus() {
    let mut failures = Vec::new();
    let mut files = Vec::new();
    for directory in ["tests/corpus", "examples"] {
        files.extend(
            driver::source_files(Path::new(directory))
                .expect("the corpus directories exist"),
        );
    }
    assert!(!files.is_empty(), "the corpus is empty");
    for file in &files {
        if let Err(failure) = check_file(file) {
            failures.push(format!("{}:\n{failure}", file.display()));
        }
    }
    assert!(
        failures.is_empty(),
        "{} of {} files failed:\n\n{}",
        failures.len(),
        files.len(),
        failures.join("\n\n")
    );
}

fn check_file(path: &Path) -> Result<(), String> {
    let text =
        std::fs::read_to_string(path).map_err(|error| error.to_string())?;
    let expected = expectations(&text)?;
    let mut session = Session::new();
    let ast = driver::parse_file(&mut session, path)
        .map_err(|error| error.message)?;
    let actual = reported(&session);
    compare(&expected, &actual)?;
    match ast {
        Some(ast) if expected.is_empty() => {
            round_trip(&print(&ast, &session.interner))
        }
        _ => Ok(()),
    }
}

/// `//~ ERROR id`, `//~^^ WARNING id`.
fn expectations(text: &str) -> Result<Vec<Expectation>, String> {
    let mut expectations = Vec::new();
    for (index, line) in text.lines().enumerate() {
        let Some((_, annotation)) = line.split_once("//~") else {
            continue;
        };
        let up = annotation
            .chars()
            .take_while(|&character| character == '^')
            .count();
        let mut words = annotation[up..].split_whitespace();
        let severity = match words.next() {
            Some("ERROR") => Severity::Error,
            Some("WARNING") => Severity::Warning,
            other => {
                return Err(format!(
                    "line {}: expected ERROR or WARNING after //~, found {other:?}",
                    index + 1
                ));
            }
        };
        let id = words
            .next()
            .ok_or(format!("line {}: //~ needs an id", index + 1))?;
        let line =
            u32::try_from(index + 1 - up).map_err(|error| error.to_string())?;
        expectations.push(Expectation {
            line,
            severity,
            id: id.to_owned(),
        });
    }
    Ok(expectations)
}

fn reported(session: &Session) -> Vec<Expectation> {
    session
        .diagnostics
        .iter()
        .map(|diagnostic| Expectation {
            line: session.sources.location(diagnostic.span()).line,
            severity: diagnostic.severity,
            id: diagnostic.id.to_owned(),
        })
        .collect()
}

fn compare(
    expected: &[Expectation],
    actual: &[Expectation],
) -> Result<(), String> {
    let mut unmatched_expected: Vec<&Expectation> = expected.iter().collect();
    let mut unexpected = Vec::new();
    for diagnostic in actual {
        match unmatched_expected
            .iter()
            .position(|expectation| *expectation == diagnostic)
        {
            Some(index) => {
                unmatched_expected.remove(index);
            }
            None => unexpected.push(diagnostic),
        }
    }
    if unmatched_expected.is_empty() && unexpected.is_empty() {
        return Ok(());
    }
    let mut message = String::new();
    for expectation in unmatched_expected {
        message.push_str(&format!(
            "  missing    line {}: {:?} {}\n",
            expectation.line, expectation.severity, expectation.id
        ));
    }
    for diagnostic in unexpected {
        message.push_str(&format!(
            "  unexpected line {}: {:?} {}\n",
            diagnostic.line, diagnostic.severity, diagnostic.id
        ));
    }
    Err(message)
}

/// Printing is stable through a reparse, and the printed form parses without diagnostics.
fn round_trip(first: &str) -> Result<(), String> {
    let mut session = Session::new();
    let ast = driver::parse_text(
        &mut session,
        PathBuf::from("<printed>"),
        first.to_owned(),
    )
    .map_err(|error| error.message)?;
    let reparsed = reported(&session);
    if !reparsed.is_empty() {
        return Err(format!(
            "the printed form has diagnostics: {reparsed:?}\n--- printed ---\n{first}"
        ));
    }
    let second = print(&ast, &session.interner);
    if first != second {
        return Err(format!(
            "printing is not stable\n--- first ---\n{first}\n--- second ---\n{second}"
        ));
    }
    Ok(())
}
