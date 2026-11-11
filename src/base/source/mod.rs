//! Source files and positions in them. Every node and diagnostic points into a file through a
//! `Span`; lines and columns are computed only when a diagnostic is rendered.

mod span;

pub use span::Span;

use crate::base::index::IndexVec;
use std::path::{Path, PathBuf};

crate::define_index!(
    /// A file in the `SourceMap`.
    pub struct FileId;
);

/// A line and column, both counted from 1. Columns count Unicode scalar values (§1.1, rule 3).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Location {
    pub line: u32,
    pub column: u32,
}

/// One source file's text, with the offsets where its lines start.
#[derive(Debug)]
pub struct SourceFile {
    path: PathBuf,
    text: String,
    line_starts: Vec<u32>,
}

impl SourceFile {
    pub fn path(&self) -> &Path {
        &self.path
    }

    pub fn text(&self) -> &str {
        &self.text
    }

    /// The line and column of a byte offset. A line ends at a line feed (§1.1, rule 3), so a
    /// carriage return before it is the last character of its line.
    pub fn location(&self, offset: u32) -> Location {
        let line_index = match self.line_starts.binary_search(&offset) {
            Ok(index) => index,
            Err(next) => next - 1,
        };
        let line_start = self.line_starts[line_index] as usize;
        let end = (offset as usize).min(self.text.len());
        let column = self
            .text
            .get(line_start..end)
            .map_or(0, |prefix| prefix.chars().count());
        Location {
            line: line_number(line_index),
            column: line_number(column),
        }
    }
}

fn line_number(index: usize) -> u32 {
    u32::try_from(index + 1)
        .expect("a file has fewer than u32::MAX lines and columns")
}

/// A file was larger than spans can address.
#[derive(Debug)]
pub struct SourceTooLarge;

/// Every source file of a compilation.
#[derive(Debug, Default)]
pub struct SourceMap {
    files: IndexVec<FileId, SourceFile>,
}

impl SourceMap {
    /// Adds a file. A byte order mark at its start is dropped (§1.1, rule 2), so offsets count
    /// from the first character after it.
    pub fn add(
        &mut self,
        path: PathBuf,
        text: String,
    ) -> Result<FileId, SourceTooLarge> {
        let text = match text.strip_prefix('\u{feff}') {
            Some(rest) => rest.to_owned(),
            None => text,
        };
        if u32::try_from(text.len()).is_err() {
            return Err(SourceTooLarge);
        }
        let line_starts = line_starts(&text);
        Ok(self.files.push(SourceFile {
            path,
            text,
            line_starts,
        }))
    }

    pub fn file(&self, id: FileId) -> &SourceFile {
        &self.files[id]
    }

    /// The text a span covers.
    pub fn snippet(&self, span: Span) -> &str {
        &self.file(span.file).text[span.start as usize..span.end as usize]
    }

    pub fn location(&self, span: Span) -> Location {
        self.file(span.file).location(span.start)
    }
}

fn line_starts(text: &str) -> Vec<u32> {
    let mut starts = vec![0];
    for (offset, byte) in text.bytes().enumerate() {
        if byte == b'\n' {
            starts.push(
                u32::try_from(offset + 1).expect("the file size was checked"),
            );
        }
    }
    starts
}

#[cfg(test)]
mod tests {
    use super::{Location, SourceMap, Span};
    use std::path::PathBuf;

    fn map_with(text: &str) -> (SourceMap, super::FileId) {
        let mut map = SourceMap::default();
        let file = map
            .add(PathBuf::from("test.atlas"), text.to_owned())
            .expect("small file");
        (map, file)
    }

    #[test]
    fn lines_end_at_line_feeds() {
        let (map, file) = map_with("ab\r\ncd\nef");
        let at = |offset| map.file(file).location(offset);
        assert_eq!(at(0), Location { line: 1, column: 1 });
        assert_eq!(at(2), Location { line: 1, column: 3 }); // the carriage return
        assert_eq!(at(4), Location { line: 2, column: 1 });
        assert_eq!(at(8), Location { line: 3, column: 2 });
    }

    #[test]
    fn columns_count_scalar_values() {
        let (map, file) = map_with("é€x");
        // `x` is at byte 5 (2 bytes for é, 3 for €) but is the third character.
        assert_eq!(map.file(file).location(5), Location { line: 1, column: 3 });
    }

    #[test]
    fn byte_order_mark_is_dropped() {
        let (map, file) = map_with("\u{feff}fun");
        assert_eq!(map.snippet(Span::new(file, 0, 3)), "fun");
    }

    #[test]
    fn end_of_file_has_a_location() {
        let (map, file) = map_with("a\n");
        assert_eq!(map.file(file).location(2), Location { line: 2, column: 1 });
    }
}
