//! Words the parser compares identifiers against. The session's interner is created with
//! `PREDEFINED`, so each constant is the symbol of its word.

use crate::base::intern::Symbol;

pub const PREDEFINED: &[&str] = &["global", "is", "mut", "type", "primitive"];

/// `global`, a keyword when it starts an item (§1.5).
pub const GLOBAL: Symbol = Symbol::predefined(0);
/// `is`, a keyword after a complete expression.
pub const IS: Symbol = Symbol::predefined(1);
/// `mut`, a keyword after `*`, `&` or `[` in a type, `&` in a receiver, a capture or a pattern.
pub const MUT: Symbol = Symbol::predefined(2);
/// `type`, a keyword when it starts an item or a member.
pub const TYPE: Symbol = Symbol::predefined(3);
/// `primitive`, a keyword when it starts an item.
pub const PRIMITIVE: Symbol = Symbol::predefined(4);

#[cfg(test)]
mod tests {
    use super::{GLOBAL, IS, MUT, PREDEFINED, PRIMITIVE, TYPE};
    use crate::base::intern::Interner;

    #[test]
    fn constants_match_their_words() {
        let interner = Interner::with_predefined(PREDEFINED);
        assert_eq!(interner.resolve(GLOBAL), "global");
        assert_eq!(interner.resolve(IS), "is");
        assert_eq!(interner.resolve(MUT), "mut");
        assert_eq!(interner.resolve(TYPE), "type");
        assert_eq!(interner.resolve(PRIMITIVE), "primitive");
    }
}
