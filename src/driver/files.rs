//! Which files a command works on.

use super::DriverError;
use std::path::{Path, PathBuf};

/// The source files a path names:
/// - a file: itself;
/// - a project (a directory holding `atlas.toml`, §18.1): the `.atlas` files below its `src/`;
/// - any other directory: its `.atlas` files and those of the directories below it, where a
///   project below again contributes only its `src/`.
///
/// The files are sorted, so output does not depend on the file system's order.
pub fn source_files(path: &Path) -> Result<Vec<PathBuf>, DriverError> {
    if path.is_file() {
        return Ok(vec![path.to_owned()]);
    }
    if !path.is_dir() {
        return Err(DriverError::new(format!(
            "{} does not exist",
            path.display()
        )));
    }
    let mut files = Vec::new();
    collect(path, &mut files)?;
    files.sort();
    Ok(files)
}

fn collect(
    directory: &Path,
    files: &mut Vec<PathBuf>,
) -> Result<(), DriverError> {
    let directory = if directory.join("atlas.toml").is_file() {
        directory.join("src")
    } else {
        directory.to_owned()
    };
    if !directory.is_dir() {
        return Ok(());
    }
    let entries = std::fs::read_dir(&directory).map_err(|error| {
        DriverError::new(format!(
            "cannot read {}: {error}",
            directory.display()
        ))
    })?;
    for entry in entries {
        let path = entry
            .map_err(|error| {
                DriverError::new(format!(
                    "cannot read {}: {error}",
                    directory.display()
                ))
            })?
            .path();
        if path.is_dir() {
            collect(&path, files)?;
        } else if path
            .extension()
            .is_some_and(|extension| extension == "atlas")
        {
            files.push(path);
        }
    }
    Ok(())
}
