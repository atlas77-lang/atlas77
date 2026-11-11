/// Reads a file's characters, tracking the byte offset.
pub struct Cursor<'text> {
    text: &'text str,
    position: usize,
}

impl<'text> Cursor<'text> {
    pub fn new(text: &'text str) -> Cursor<'text> {
        Cursor { text, position: 0 }
    }

    /// The byte offset of the next character.
    pub fn position(&self) -> usize {
        self.position
    }

    pub fn is_at_end(&self) -> bool {
        self.position >= self.text.len()
    }

    /// The text from the next character on.
    pub fn rest(&self) -> &'text str {
        &self.text[self.position..]
    }

    /// The text between two offsets.
    pub fn slice(&self, start: usize, end: usize) -> &'text str {
        &self.text[start..end]
    }

    pub fn peek(&self) -> Option<char> {
        self.rest().chars().next()
    }

    /// The character `n` characters ahead: `peek_nth(0)` is `peek()`.
    pub fn peek_nth(&self, n: usize) -> Option<char> {
        self.rest().chars().nth(n)
    }

    pub fn bump(&mut self) -> Option<char> {
        let character = self.peek()?;
        self.position += character.len_utf8();
        Some(character)
    }

    /// Consumes `expected` if it is next.
    pub fn eat(&mut self, expected: char) -> bool {
        if self.peek() == Some(expected) {
            self.position += expected.len_utf8();
            return true;
        }
        false
    }

    /// Consumes `prefix` if the text continues with it.
    pub fn eat_str(&mut self, prefix: &str) -> bool {
        if self.rest().starts_with(prefix) {
            self.position += prefix.len();
            return true;
        }
        false
    }

    pub fn eat_while(&mut self, mut keep: impl FnMut(char) -> bool) {
        while let Some(character) = self.peek() {
            if !keep(character) {
                break;
            }
            self.position += character.len_utf8();
        }
    }
}
