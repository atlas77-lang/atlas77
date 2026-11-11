/// The strict keywords (§1.5), reserved ones included. Contextual keywords are identifiers.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Keyword {
    // declarations
    Concept,
    Const,
    ConstAssert,
    Enum,
    Extern,
    Fun,
    Import,
    Let,
    Namespace,
    Operator,
    Struct,
    Union,
    // visibility
    Private,
    Public,
    // control flow
    Break,
    Continue,
    Else,
    For,
    If,
    In,
    Loop,
    Match,
    Return,
    While,
    // expressions
    As,
    Delete,
    Move,
    This,
    // literals
    False,
    Null,
    True,
    // types
    ThisType,
    Bool,
    Char,
    Float32,
    Float64,
    Int8,
    Int16,
    Int32,
    Int64,
    Intsz,
    Str,
    Uint8,
    Uint16,
    Uint32,
    Uint64,
    Uintsz,
    Unit,
    // reserved, with no meaning in the core
    Atomic,
    Auto,
    Catch,
    Class,
    Comptime,
    Extend,
    Implicit,
    Sealed,
    Then,
    Throw,
    Try,
    Where,
}

impl Keyword {
    pub fn from_text(text: &str) -> Option<Keyword> {
        KEYWORDS
            .iter()
            .find(|(spelling, _)| *spelling == text)
            .map(|&(_, keyword)| keyword)
    }

    pub fn text(self) -> &'static str {
        KEYWORDS
            .iter()
            .find(|(_, keyword)| *keyword == self)
            .map_or("", |(spelling, _)| spelling)
    }

    /// For a reserved keyword, the feature it is kept for (Part II), named in its error.
    pub fn reserved_for(self) -> Option<&'static str> {
        match self {
            Keyword::Atomic => Some("atomic types"),
            Keyword::Auto | Keyword::Where => {
                Some("abbreviated and `where` constraints")
            }
            Keyword::Comptime => Some("compile-time evaluation"),
            Keyword::Implicit => Some("implicit conversions"),
            Keyword::Extend => Some("`extend` blocks, which were dropped"),
            Keyword::Sealed => Some("sealed concepts, which were dropped"),
            Keyword::Throw | Keyword::Try | Keyword::Catch => {
                Some("exceptions, which were dropped")
            }
            Keyword::Class | Keyword::Then => Some("no feature yet"),
            _ => None,
        }
    }

    /// The primitive type a keyword names (§4.2), `str` included.
    pub fn is_primitive_type(self) -> bool {
        matches!(
            self,
            Keyword::Bool
                | Keyword::Char
                | Keyword::Float32
                | Keyword::Float64
                | Keyword::Int8
                | Keyword::Int16
                | Keyword::Int32
                | Keyword::Int64
                | Keyword::Intsz
                | Keyword::Str
                | Keyword::Uint8
                | Keyword::Uint16
                | Keyword::Uint32
                | Keyword::Uint64
                | Keyword::Uintsz
                | Keyword::Unit
        )
    }
}

const KEYWORDS: &[(&str, Keyword)] = &[
    ("concept", Keyword::Concept),
    ("const", Keyword::Const),
    ("const_assert", Keyword::ConstAssert),
    ("enum", Keyword::Enum),
    ("extern", Keyword::Extern),
    ("fun", Keyword::Fun),
    ("import", Keyword::Import),
    ("let", Keyword::Let),
    ("namespace", Keyword::Namespace),
    ("operator", Keyword::Operator),
    ("struct", Keyword::Struct),
    ("union", Keyword::Union),
    ("private", Keyword::Private),
    ("public", Keyword::Public),
    ("break", Keyword::Break),
    ("continue", Keyword::Continue),
    ("else", Keyword::Else),
    ("for", Keyword::For),
    ("if", Keyword::If),
    ("in", Keyword::In),
    ("loop", Keyword::Loop),
    ("match", Keyword::Match),
    ("return", Keyword::Return),
    ("while", Keyword::While),
    ("as", Keyword::As),
    ("delete", Keyword::Delete),
    ("move", Keyword::Move),
    ("this", Keyword::This),
    ("false", Keyword::False),
    ("null", Keyword::Null),
    ("true", Keyword::True),
    ("This", Keyword::ThisType),
    ("bool", Keyword::Bool),
    ("char", Keyword::Char),
    ("float32", Keyword::Float32),
    ("float64", Keyword::Float64),
    ("int8", Keyword::Int8),
    ("int16", Keyword::Int16),
    ("int32", Keyword::Int32),
    ("int64", Keyword::Int64),
    ("intsz", Keyword::Intsz),
    ("str", Keyword::Str),
    ("uint8", Keyword::Uint8),
    ("uint16", Keyword::Uint16),
    ("uint32", Keyword::Uint32),
    ("uint64", Keyword::Uint64),
    ("uintsz", Keyword::Uintsz),
    ("unit", Keyword::Unit),
    ("__atomic", Keyword::Atomic),
    ("auto", Keyword::Auto),
    ("catch", Keyword::Catch),
    ("class", Keyword::Class),
    ("comptime", Keyword::Comptime),
    ("extend", Keyword::Extend),
    ("implicit", Keyword::Implicit),
    ("sealed", Keyword::Sealed),
    ("then", Keyword::Then),
    ("throw", Keyword::Throw),
    ("try", Keyword::Try),
    ("where", Keyword::Where),
];

#[cfg(test)]
mod tests {
    use super::{KEYWORDS, Keyword};

    #[test]
    fn spellings_round_trip() {
        for &(spelling, keyword) in KEYWORDS {
            assert_eq!(Keyword::from_text(spelling), Some(keyword));
            assert_eq!(keyword.text(), spelling);
        }
        assert_eq!(Keyword::from_text("global"), None); // contextual
    }
}
