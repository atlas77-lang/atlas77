/// Punctuation (§1.7), reserved tokens included.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Punctuation {
    OpenParen,
    CloseParen,
    OpenBracket,
    CloseBracket,
    OpenBrace,
    CloseBrace,
    Comma,
    Semicolon,
    Colon,
    ColonColon,
    Dot,
    Ellipsis,
    Arrow,
    FatArrow,
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    Ampersand,
    Pipe,
    Caret,
    Tilde,
    ShiftLeft,
    ShiftRight,
    AmpersandAmpersand,
    PipePipe,
    Bang,
    EqualEqual,
    BangEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Equal,
    PlusEqual,
    MinusEqual,
    StarEqual,
    SlashEqual,
    PercentEqual,
    AmpersandEqual,
    PipeEqual,
    CaretEqual,
    ShiftLeftEqual,
    ShiftRightEqual,
    Hash,
    Question,
    // reserved, with no meaning in the core
    DotDot,
    DotDotEqual,
    LeftArrow,
}

impl Punctuation {
    /// The longest punctuation token at the start of `text` (§1.3, rule 1).
    pub fn longest_prefix(text: &str) -> Option<Punctuation> {
        PUNCTUATION
            .iter()
            .find(|(spelling, _)| text.starts_with(spelling))
            .map(|&(_, punct)| punct)
    }

    pub fn text(self) -> &'static str {
        PUNCTUATION
            .iter()
            .find(|(_, punct)| *punct == self)
            .map_or("", |(spelling, _)| spelling)
    }

    /// For a reserved token, the feature it is kept for, named in its error (§1.7).
    pub fn reserved_for(self) -> Option<&'static str> {
        match self {
            Punctuation::DotDot | Punctuation::DotDotEqual => Some("ranges"),
            Punctuation::LeftArrow => Some("guaranteed construction in place"),
            _ => None,
        }
    }
}

/// Longest spellings first, so the first match is the longest.
const PUNCTUATION: &[(&str, Punctuation)] = &[
    ("...", Punctuation::Ellipsis),
    ("..=", Punctuation::DotDotEqual),
    ("<<=", Punctuation::ShiftLeftEqual),
    (">>=", Punctuation::ShiftRightEqual),
    ("::", Punctuation::ColonColon),
    ("..", Punctuation::DotDot),
    ("->", Punctuation::Arrow),
    ("=>", Punctuation::FatArrow),
    ("<-", Punctuation::LeftArrow),
    ("<<", Punctuation::ShiftLeft),
    (">>", Punctuation::ShiftRight),
    ("&&", Punctuation::AmpersandAmpersand),
    ("||", Punctuation::PipePipe),
    ("==", Punctuation::EqualEqual),
    ("!=", Punctuation::BangEqual),
    ("<=", Punctuation::LessEqual),
    (">=", Punctuation::GreaterEqual),
    ("+=", Punctuation::PlusEqual),
    ("-=", Punctuation::MinusEqual),
    ("*=", Punctuation::StarEqual),
    ("/=", Punctuation::SlashEqual),
    ("%=", Punctuation::PercentEqual),
    ("&=", Punctuation::AmpersandEqual),
    ("|=", Punctuation::PipeEqual),
    ("^=", Punctuation::CaretEqual),
    ("(", Punctuation::OpenParen),
    (")", Punctuation::CloseParen),
    ("[", Punctuation::OpenBracket),
    ("]", Punctuation::CloseBracket),
    ("{", Punctuation::OpenBrace),
    ("}", Punctuation::CloseBrace),
    (",", Punctuation::Comma),
    (";", Punctuation::Semicolon),
    (":", Punctuation::Colon),
    (".", Punctuation::Dot),
    ("+", Punctuation::Plus),
    ("-", Punctuation::Minus),
    ("*", Punctuation::Star),
    ("/", Punctuation::Slash),
    ("%", Punctuation::Percent),
    ("&", Punctuation::Ampersand),
    ("|", Punctuation::Pipe),
    ("^", Punctuation::Caret),
    ("~", Punctuation::Tilde),
    ("!", Punctuation::Bang),
    ("<", Punctuation::Less),
    (">", Punctuation::Greater),
    ("=", Punctuation::Equal),
    ("#", Punctuation::Hash),
    ("?", Punctuation::Question),
];

#[cfg(test)]
mod tests {
    use super::{PUNCTUATION, Punctuation};

    #[test]
    fn longest_match_wins() {
        assert_eq!(
            Punctuation::longest_prefix(">>= 1"),
            Some(Punctuation::ShiftRightEqual)
        );
        assert_eq!(
            Punctuation::longest_prefix(">> 1"),
            Some(Punctuation::ShiftRight)
        );
        assert_eq!(
            Punctuation::longest_prefix("...x"),
            Some(Punctuation::Ellipsis)
        );
        assert_eq!(
            Punctuation::longest_prefix("<-1"),
            Some(Punctuation::LeftArrow)
        );
        assert_eq!(Punctuation::longest_prefix("@"), None);
    }

    #[test]
    fn spellings_round_trip() {
        for &(spelling, punct) in PUNCTUATION {
            assert_eq!(Punctuation::longest_prefix(spelling), Some(punct));
            assert_eq!(punct.text(), spelling);
        }
    }
}
