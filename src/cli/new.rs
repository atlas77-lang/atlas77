use super::Outcome;
use crate::ast::token::Keyword;
use crate::driver::DriverError;
use std::path::Path;
use std::process::ExitCode;

/// Creates a project (§18.1): `atlas.toml` naming the library after the directory, and an
/// empty `src/main.atlas`.
pub fn run(path: &Path) -> Outcome {
    let not_empty = path
        .read_dir()
        .map(|mut entries| entries.next().is_some())
        .unwrap_or(false);
    if not_empty || path.is_file() {
        return Err(DriverError::new(format!(
            "{} already exists and is not empty",
            path.display()
        )));
    }
    let stem = path
        .file_name()
        .map(|name| name.to_string_lossy().into_owned())
        .unwrap_or_default();
    let name = library_name(&stem);
    write(&path.join("src"), "main.atlas", "fun main() {}\n")?;
    write(
        path,
        "atlas.toml",
        &format!("[package]\nname = \"{name}\"\n"),
    )?;
    println!("created {} (library `{name}`)", path.display());
    Ok(ExitCode::SUCCESS)
}

/// A directory name made into an identifier as §2.1, rule 4 does for one-file programs: every
/// character that cannot appear in an identifier becomes `_`, and `_` goes before a leading
/// digit. A keyword or `_` alone gets a trailing `_`.
fn library_name(stem: &str) -> String {
    let mut name: String = stem
        .chars()
        .map(|character| {
            if character.is_ascii_alphanumeric() || character == '_' {
                character
            } else {
                '_'
            }
        })
        .collect();
    if !name.starts_with(|character: char| {
        character == '_' || character.is_ascii_alphabetic()
    }) {
        name.insert(0, '_');
    }
    if name == "_" || Keyword::from_text(&name).is_some() {
        name.push('_');
    }
    name
}

fn write(
    directory: &Path,
    file: &str,
    contents: &str,
) -> Result<(), DriverError> {
    let path = directory.join(file);
    std::fs::create_dir_all(directory)
        .and_then(|()| std::fs::write(&path, contents))
        .map_err(|error| {
            DriverError::new(format!(
                "cannot write {}: {error}",
                path.display()
            ))
        })
}

#[cfg(test)]
mod tests {
    use super::library_name;

    #[test]
    fn names_become_identifiers() {
        assert_eq!(library_name("game"), "game");
        assert_eq!(library_name("my-game"), "my_game");
        assert_eq!(library_name("2d engine"), "_2d_engine");
        assert_eq!(library_name("loop"), "loop_");
        assert_eq!(library_name(""), "__");
        assert_eq!(library_name("café"), "caf_");
    }
}
