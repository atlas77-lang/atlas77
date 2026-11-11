//! The command line (§18.6). Each command is a file; `build` and `run` arrive with the C
//! backend (ROADMAP M2).

mod check;
mod dump;
mod new;

use crate::base::diagnostics;
use crate::driver::{DriverError, Session};
use clap::{Parser, Subcommand, ValueEnum};
use std::path::PathBuf;
use std::process::ExitCode;

#[derive(Parser)]
#[command(name = "atlas77", version, about = "The Atlas77 compiler")]
struct Cli {
    #[command(subcommand)]
    command: Command,
}

#[derive(Subcommand)]
enum Command {
    /// Check a file, a project or a directory, without generating code
    Check {
        /// A file, a project directory, or a directory of files [default: .]
        path: Option<PathBuf>,
    },
    /// Print an intermediate form of one file, for compiler development
    Dump { stage: Stage, file: PathBuf },
    /// Create a project: atlas.toml and src/main.atlas
    New { path: PathBuf },
}

#[derive(Clone, Copy, ValueEnum)]
enum Stage {
    Tokens,
    Ast,
}

/// Runs the command line. Exit status: 0 on success, 1 when the program has errors, 2 when the
/// command line is wrong (clap's own exit).
pub fn run() -> ExitCode {
    let cli = Cli::parse();
    let outcome = match cli.command {
        Command::Check { path } => {
            check::run(&path.unwrap_or_else(|| PathBuf::from(".")))
        }
        Command::Dump { stage, file } => dump::run(stage, &file),
        Command::New { path } => new::run(&path),
    };
    match outcome {
        Ok(code) => code,
        Err(error) => {
            eprintln!("error: {}", error.message);
            ExitCode::FAILURE
        }
    }
}

/// Prints a session's diagnostics to standard error, in source order, and returns the exit
/// status they call for.
fn report(session: Session) -> ExitCode {
    let has_errors = session.diagnostics.has_errors();
    for diagnostic in session.diagnostics.into_sorted() {
        eprintln!("{}", diagnostics::one_line(&diagnostic, &session.sources));
    }
    if has_errors {
        ExitCode::FAILURE
    } else {
        ExitCode::SUCCESS
    }
}

type Outcome = Result<ExitCode, DriverError>;
