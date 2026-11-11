//! Interned strings (CODING_GUIDELINES §3, rule 4): identifiers and string literal contents are
//! stored once and compared as integers.

use std::collections::HashMap;
use std::rc::Rc;

/// An interned string. Two symbols are equal exactly when their strings are.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash, Debug)]
pub struct Symbol(u32);

impl Symbol {
    /// The symbol of the `index`-th string given to `Interner::with_predefined`. Lets a module
    /// declare constants for the words it compares against (`ast::token::symbols`).
    pub const fn predefined(index: u32) -> Symbol {
        Symbol(index)
    }
}

/// Maps strings to symbols and back.
#[derive(Debug, Default)]
pub struct Interner {
    symbols: HashMap<Rc<str>, Symbol>,
    strings: Vec<Rc<str>>,
}

impl Interner {
    /// An interner whose first symbols are `words`, in order, so `Symbol::predefined(i)` is
    /// `words[i]`.
    pub fn with_predefined(words: &[&str]) -> Interner {
        let mut interner = Interner::default();
        for word in words {
            interner.intern(word);
        }
        assert_eq!(
            interner.strings.len(),
            words.len(),
            "predefined words must be distinct"
        );
        interner
    }

    pub fn intern(&mut self, text: &str) -> Symbol {
        if let Some(&symbol) = self.symbols.get(text) {
            return symbol;
        }
        let index = u32::try_from(self.strings.len())
            .expect("fewer than u32::MAX symbols");
        let symbol = Symbol(index);
        let text: Rc<str> = Rc::from(text);
        self.strings.push(Rc::clone(&text));
        self.symbols.insert(text, symbol);
        symbol
    }

    pub fn resolve(&self, symbol: Symbol) -> &str {
        &self.strings[symbol.0 as usize]
    }
}

#[cfg(test)]
mod tests {
    use super::{Interner, Symbol};

    #[test]
    fn equal_strings_give_equal_symbols() {
        let mut interner = Interner::default();
        let first = interner.intern("vector");
        let second = interner.intern("vector");
        let other = interner.intern("string");
        assert_eq!(first, second);
        assert_ne!(first, other);
        assert_eq!(interner.resolve(other), "string");
    }

    #[test]
    fn predefined_words_come_first() {
        let mut interner = Interner::with_predefined(&["global", "is"]);
        assert_eq!(interner.intern("is"), Symbol::predefined(1));
        assert_eq!(interner.resolve(Symbol::predefined(0)), "global");
    }
}
