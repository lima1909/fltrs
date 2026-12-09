use std::fmt;

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum TokenKind {
    // Relation
    Eq,
    Neq,
    Lt,
    Le,
    Gt,
    Ge,
    In,
    Like,
    Sounds,
    Fuzzy,
    Between,
    /// Extionsion of a custom defined relation: ^[a-zA-Z][a-zA-Z0-9_]*$
    Custom,

    // Logical
    /// Logical AND
    And,
    /// Logical OR
    Or,
    /// NOT
    Not,

    // Grouping
    /// open parentheses
    LParen,
    /// closing parentheses
    RParen,

    // Datatype
    /// Boolean: true|false
    Bool,
    /// Integer: -?[0-9]+
    Int,
    /// Float: -?[0-9]+.[0-9]+
    Float,
    /// Text in single or double quotes. The token spans the content without the quotes: ^(?:"[a-zA-Z][a-zA-Z0-9_]*"|'[a-zA-Z][a-zA-Z0-9_]*')$.
    Text,
}

impl fmt::Display for TokenKind {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            // Relation
            TokenKind::Eq => "=",
            TokenKind::Neq => "!=",
            TokenKind::Lt => "<",
            TokenKind::Le => "<=",
            TokenKind::Gt => ">",
            TokenKind::Ge => ">=",
            TokenKind::In => "in",
            TokenKind::Like => "like",
            TokenKind::Sounds => "sounds",
            TokenKind::Fuzzy => "fuzzy",
            TokenKind::Between => "between",
            TokenKind::Custom => "custom",

            // Logical
            TokenKind::And => "and",
            TokenKind::Or => "or",
            TokenKind::Not => "not",

            // Grouping
            TokenKind::LParen => "(",
            TokenKind::RParen => ")",

            // Datatype
            TokenKind::Bool => "bool",
            TokenKind::Int => "int",
            TokenKind::Float => "float",
            TokenKind::Text => "text",
        };
        // pad instead of write!: supports width and alignment, e.g. {:>8}
        fm.pad(s)
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub struct Token {
    start: usize,
    end: usize,
    kind: TokenKind,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum LexerErrorKind {
    WrongTokenKind(TokenKind),
    WithMessage(String),
    /// End of file/input
    Eof,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct LexerError {
    pos: usize,
    kind: LexerErrorKind,
    got: Option<u8>,
}

impl fmt::Display for LexerError {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { pos, kind, got } = self;
        match kind {
            LexerErrorKind::WrongTokenKind(tk) => write!(
                fm,
                "invalid input at position: {pos}, for token kind: {tk}, got: '{c}'",
                c = got.map(|b| b as char).unwrap_or(' ')
            ),
            LexerErrorKind::WithMessage(msg) => write!(
                fm,
                "invalid input at position: {pos}, with error message: '{msg}', got: '{c}'",
                c = got.map(|b| b as char).unwrap_or(' ')
            ),
            LexerErrorKind::Eof => write!(fm, "end of input"),
        }
    }
}

impl std::error::Error for LexerError {}

pub type Result = std::result::Result<Token, LexerError>;

#[derive(Debug)]
pub struct Lexer<'a> {
    input: &'a [u8],
    pos: usize,
}

impl<'a> Lexer<'a> {
    pub fn new<R>(input: &'a R) -> Self
    where
        R: AsRef<[u8]> + ?Sized,
    {
        Self {
            input: input.as_ref(),
            pos: 0,
        }
    }

    pub fn next_token(&mut self) -> Result {
        use LexerErrorKind::*;

        // ignore whitespaces
        self.skip_whitespace();

        // check, is EOF
        let Some(&b) = self.input.get(self.pos) else {
            return Err(self.error(self.pos, Eof));
        };

        // only constant patterns, so the match compiles to a jump table
        match b {
            b'a'..=b'z' | b'A'..=b'Z' => Ok(self.read_keyword()),
            b'"' | b'\'' => self.read_text(b),
            b'0'..=b'9' => Ok(self.read_number()),
            b'-' => {
                if self.peek_is_digit() {
                    Ok(self.read_number())
                } else {
                    // a single - is not a valid token
                    Err(self.error(self.pos + 1, WrongTokenKind(TokenKind::Int)))
                }
            }
            b'=' => Ok(self.token(TokenKind::Eq, 1)),
            b'(' => Ok(self.token(TokenKind::LParen, 1)),
            b')' => Ok(self.token(TokenKind::RParen, 1)),
            b'!' => {
                if self.peek_is(b'=') {
                    Ok(self.token(TokenKind::Neq, 2))
                } else {
                    // a single ! is not a valid token (yet)
                    // self.token(TokenKind::Invalid, 1)
                    Err(self.error(self.pos + 1, WrongTokenKind(TokenKind::Eq)))
                }
            }
            b'<' => {
                if self.peek_is(b'=') {
                    Ok(self.token(TokenKind::Le, 2))
                } else {
                    Ok(self.token(TokenKind::Lt, 1))
                }
            }
            b'>' => {
                if self.peek_is(b'=') {
                    Ok(self.token(TokenKind::Ge, 2))
                } else {
                    Ok(self.token(TokenKind::Gt, 1))
                }
            }
            _ => Err(self.error(self.pos, WrongTokenKind(TokenKind::Custom))),
        }
    }

    #[inline(always)]
    fn read_keyword(&mut self) -> Token {
        let start = self.pos;
        let bytes = self.input;

        // Slicing auf &bytes[start..] eliminiert den unteren Bounds-Check;
        // iter().position() eliminiert den Bounds-Check komplett!
        let len = bytes[start..]
            .iter()
            .position(|&b| !IS_IDENT[b as usize])
            .unwrap_or(bytes.len() - start);

        let end = start + len;
        let ident = &bytes[start..end];
        self.pos = end;

        // Keywords are compared as one integer: the ident is loaded into a u64,
        // lowercased with | 0x20 and padded with spaces. The match on the length
        // is a jump table, so an ident costs at most two integer compares.
        let kind = match len {
            2 => match lower_word::<2>(ident) {
                OR => TokenKind::Or,
                IN => TokenKind::In,
                _ => TokenKind::Custom,
            },
            3 => match lower_word::<3>(ident) {
                AND => TokenKind::And,
                NOT => TokenKind::Not,
                _ => TokenKind::Custom,
            },
            4 => match lower_word::<4>(ident) {
                TRUE => TokenKind::Bool,
                LIKE => TokenKind::Like,
                _ => TokenKind::Custom,
            },
            5 => match lower_word::<5>(ident) {
                FALSE => TokenKind::Bool,
                FUZZY => TokenKind::Fuzzy,
                _ => TokenKind::Custom,
            },
            6 => match lower_word::<6>(ident) {
                SOUNDS => TokenKind::Sounds,
                _ => TokenKind::Custom,
            },
            7 => match lower_word::<7>(ident) {
                BETWEEN => TokenKind::Between,
                _ => TokenKind::Custom,
            },
            _ => TokenKind::Custom,
        };

        Token { start, end, kind }
    }

    /// Reads a text up to the closing quote, which is the same byte as the opening quote.
    /// There are no escape sequences: a " can be used inside of '...' and vice versa.
    /// The token spans only the content, so the text can be used without any copy.
    #[inline(always)]
    fn read_text(&mut self, quote: u8) -> Result {
        let bytes = self.input;
        // skip the opening quote
        let start = self.pos + 1;

        match bytes[start..].iter().position(|&b| b == quote) {
            Some(len) => {
                let end = start + len;
                // skip the closing quote
                self.pos = end + 1;
                Ok(Token {
                    start,
                    end,
                    kind: TokenKind::Text,
                })
            }
            None => {
                // no closing quote: the rest of the input (with the opening quote) is invalid
                self.pos = bytes.len();
                let pos = bytes.len() - 1;
                Err(self.error(
                    pos,
                    LexerErrorKind::WithMessage(format!(
                        "missing closing quote: {q}",
                        q = quote as char
                    )),
                ))
            }
        }
    }

    /// Reads an Int (-?[0-9]+) or a Float (-?[0-9]+.[0-9]+).
    /// The caller guarantees, that the current byte is a digit or a - followed by a digit.
    /// The lexer sees the . anyway, so the parser gets the kind for free
    /// and can convert the token without scanning it again.
    #[inline(always)]
    fn read_number(&mut self) -> Token {
        let bytes = self.input;
        let start = self.pos;

        // skip the first byte: a digit or the sign
        let mut end = start + 1 + count_digits(&bytes[start + 1..]);
        let mut kind = TokenKind::Int;

        // a . belongs only to the number, if a digit follows: 1.5, but not 1. or 1.a
        if let [b'.', b'0'..=b'9', ..] = &bytes[end..] {
            end += 2 + count_digits(&bytes[end + 2..]);
            kind = TokenKind::Float;
        }

        self.pos = end;
        Token { start, end, kind }
    }

    #[inline(always)]
    fn skip_whitespace(&mut self) {
        let bytes = self.input;
        let mut pos = self.pos;

        while pos < bytes.len()
            && (bytes[pos] == b' '
                || bytes[pos] == b'\t'
                || bytes[pos] == b'\n'
                || bytes[pos] == b'\r')
        {
            pos += 1;
        }

        self.pos = pos;
    }

    /// Creates a token with the given length at the current position and consumes it.
    #[inline(always)]
    fn token(&mut self, kind: TokenKind, len: usize) -> Token {
        let start = self.pos;
        self.pos += len;
        Token {
            start,
            end: self.pos,
            kind,
        }
    }

    #[inline(always)]
    fn error(&mut self, pos: usize, kind: LexerErrorKind) -> LexerError {
        LexerError {
            pos,
            kind,
            got: self.input.get(pos).copied(),
        }
    }

    /// Checks whether the byte after the current position is a digit.
    #[inline(always)]
    fn peek_is_digit(&self) -> bool {
        matches!(self.input.get(self.pos + 1), Some(b'0'..=b'9'))
    }

    /// Checks whether the byte after the current position is b.
    #[inline(always)]
    fn peek_is(&self, b: u8) -> bool {
        self.input.get(self.pos + 1) == Some(&b)
    }

    #[inline(always)]
    pub fn is_input_utf8(&self) -> bool {
        std::str::from_utf8(self.input).is_ok()
    }

    #[inline(always)]
    pub fn token_as_str(&self, token: &Token) -> &'a str {
        std::str::from_utf8(&self.input[token.start..token.end]).unwrap()
    }
}

const OR: u64 = u64::from_le_bytes(*b"or      ");
const IN: u64 = u64::from_le_bytes(*b"in      ");
const AND: u64 = u64::from_le_bytes(*b"and     ");
const NOT: u64 = u64::from_le_bytes(*b"not     ");
const TRUE: u64 = u64::from_le_bytes(*b"true    ");
const LIKE: u64 = u64::from_le_bytes(*b"like    ");
const FALSE: u64 = u64::from_le_bytes(*b"false   ");
const FUZZY: u64 = u64::from_le_bytes(*b"fuzzy   ");
const SOUNDS: u64 = u64::from_le_bytes(*b"sounds  ");
const BETWEEN: u64 = u64::from_le_bytes(*b"between ");

/// Loads the first N bytes (N <= 8) of the ident into a u64, ASCII-lowercased
/// and padded with spaces. N is a constant, so the copy is a fixed-size load.
#[inline(always)]
fn lower_word<const N: usize>(ident: &[u8]) -> u64 {
    const { assert!(N <= 8, "N is max 8") };

    let mut buf = [0u8; 8];
    buf[..N].copy_from_slice(&ident[..N]);
    u64::from_le_bytes(buf) | 0x2020_2020_2020_2020
}

// const fn lower_word<const N: usize>(ident: &[u8]) -> u64 {
//     const { assert!(N <= 8, "N is max 8") };
//
//     let mut buf = [0u8; 8];
//     let mut i = 0;
//     while i < N {
//         buf[i] = ident[i];
//         i += 1;
//     }
//     u64::from_le_bytes(buf) | 0x2020_2020_2020_2020
// }

/// Counts the leading ASCII digits.
#[inline(always)]
fn count_digits(bytes: &[u8]) -> usize {
    bytes
        .iter()
        .position(|b| !b.is_ascii_digit())
        .unwrap_or(bytes.len())
}

// #[inline(always)]
// const fn count_digits(bytes: &[u8]) -> usize {
//     let mut i = 0;
//     while i < bytes.len() && bytes[i].is_ascii_digit() {
//         i += 1;
//     }
//     i
// }

/// 256-Byte-Table to compile time, generate: true for [a-zA-Z0-9_]
const IS_IDENT: [bool; 256] = {
    let mut table = [false; 256];
    let mut i = 0;
    while i < 256 {
        let b = i as u8;
        table[i] = b.is_ascii_alphanumeric() || b == b'_';
        i += 1;
    }
    table
};

#[cfg(test)]
mod test {
    use super::*;
    use test_case::test_case;
    use TokenKind::*;

    #[test_case("= "              => (Eq,    0, 1, "="))]
    #[test_case("!="              => (Neq,   0, 2, "!="))]
    #[test_case(" != 1"           => (Neq,   1, 3, "!="))]
    #[test_case("<"               => (Lt,    0, 1, "<"))]
    #[test_case("<1"              => (Lt,    0, 1, "<"))]
    #[test_case("<="              => (Le,    0, 2, "<="))]
    #[test_case(">"               => (Gt,    0, 1, ">"))]
    #[test_case("> ="             => (Gt,    0, 1, ">"))]
    #[test_case(">1"              => (Gt,    0, 1, ">"))]
    #[test_case(">="              => (Ge,    0, 2, ">="))]
    #[test_case("("               => (LParen, 0, 1, "("))]
    #[test_case(")"               => (RParen, 0, 1, ")"))]
    #[test_case(" (a"             => (LParen, 1, 2, "("))]
    #[test_case("()"              => (LParen, 0, 1, "("))]
    #[test_case(")("              => (RParen, 0, 1, ")"))]
    #[test_case(" oR "            => (Or,    1, 3, "oR"))]
    #[test_case(" AND "           => (And,   1, 4, "AND"))]
    #[test_case("not "            => (Not,   0, 3, "not"))]
    #[test_case("In"              => (In,    0, 2, "In"))]
    #[test_case("like"            => (Like,    0, 4, "like"))]
    #[test_case(" LiKe 1"         => (Like,    1, 5, "LiKe"))]
    #[test_case("fuzzy"           => (Fuzzy,   0, 5, "fuzzy"))]
    #[test_case("FUZZY"           => (Fuzzy,   0, 5, "FUZZY"))]
    #[test_case("sounds"          => (Sounds,  0, 6, "sounds"))]
    #[test_case("Sounds "         => (Sounds,  0, 6, "Sounds"))]
    #[test_case("between"         => (Between, 0, 7, "between"))]
    #[test_case("BETWEEN"         => (Between, 0, 7, "BETWEEN"))]
    #[test_case("true"            => (Bool,  0, 4, "true"))]
    #[test_case(" \ttrue"         => (Bool,  2, 6, "true"))]
    #[test_case(" \rtrue"         => (Bool,  2, 6, "true"))]
    #[test_case(" \nfalse"        => (Bool,  2, 7, "false"))]
    #[test_case(" false\n"        => (Bool,  1, 6, "false"))]
    #[test_case(r#""abc""#        => (Text, 1, 4, "abc"))]
    #[test_case("'abc'"           => (Text, 1, 4, "abc"))]
    #[test_case(r#" "a b" "#      => (Text, 2, 5, "a b"))]
    #[test_case(r#""""#           => (Text, 1, 1, ""))]
    #[test_case("''"              => (Text, 1, 1, ""))]
    #[test_case(r#""it's""#       => (Text, 1, 5, "it's"))]
    #[test_case(r#"'say "hi"'"#   => (Text, 1, 9, r#"say "hi""#))]
    #[test_case(r#""äö€""#        => (Text, 1, 8, "äö€"))]
    #[test_case(r#""🚀""#         => (Text, 1, 5, "🚀"))]
    #[test_case(r#""true and (""# => (Text, 1, 11, "true and ("))]
    #[test_case("0"               => (Int,   0, 1, "0"))]
    #[test_case("42"              => (Int,   0, 2, "42"))]
    #[test_case(" 42 "            => (Int,   1, 3, "42"))]
    #[test_case("-42"             => (Int,   0, 3, "-42"))]
    #[test_case("007"             => (Int,   0, 3, "007"))]
    #[test_case("42)"             => (Int,   0, 2, "42"))]
    #[test_case("1a34"            => (Int,   0, 1, "1"))]
    #[test_case("1."              => (Int,   0, 1, "1"))]
    #[test_case("1.a"             => (Int,   0, 1, "1"))]
    #[test_case("1.5"             => (Float, 0, 3, "1.5"))]
    #[test_case("-1.34"           => (Float, 0, 5, "-1.34"))]
    #[test_case(" 0.25 "          => (Float, 1, 5, "0.25"))]
    #[test_case("3.14159)"        => (Float, 0, 7, "3.14159"))]
    #[test_case("1.2.3"           => (Float, 0, 3, "1.2"))]
    #[test_case("likes"           => (Custom,   0, 5, "likes"))]
    #[test_case("sound"           => (Custom,   0, 5, "sound"))]
    #[test_case("betweens"        => (Custom,   0, 8, "betweens"))]
    #[test_case("between1"        => (Custom,   0, 8, "between1"))]
    #[test_case("l1ke"            => (Custom,   0, 4, "l1ke"))]
    #[test_case("or_"             => (Custom,   0, 3, "or_"))]
    #[test_case("no_1"            => (Custom,   0, 4, "no_1"))]
    #[test_case("ident"           => (Custom, 0, 5, "ident"))]
    #[test_case("id_ent"          => (Custom, 0, 6, "id_ent"))]
    #[test_case("Id_enT"          => (Custom, 0, 6, "Id_enT"))]
    #[test_case("order"           => (Custom, 0, 5, "order"))]
    #[test_case("a1 = 1"          => (Custom, 0, 2, "a1"))]
    #[test_case("a1€ = 1"         => (Custom, 0, 2, "a1"))]
    fn next_token_ok(input: &str) -> (TokenKind, usize, usize, &str) {
        let mut lexer = Lexer::new(input);
        let token = lexer.next_token().unwrap();
        let text = lexer.token_as_str(&token);
        (token.kind, token.start, token.end, text)
    }

    #[test_case("-"        => LexerError{pos: 1, kind: LexerErrorKind::WrongTokenKind(TokenKind::Int),    got: None})]
    #[test_case("-a"       => LexerError{pos: 1, kind: LexerErrorKind::WrongTokenKind(TokenKind::Int),    got: Some(b'a')})]
    #[test_case("- 1"      => LexerError{pos: 1, kind: LexerErrorKind::WrongTokenKind(TokenKind::Int),    got: Some(b' ')})]
    #[test_case("!"        => LexerError{pos: 1, kind: LexerErrorKind::WrongTokenKind(TokenKind::Eq),     got: None})]
    #[test_case("!a"       => LexerError{pos: 1, kind: LexerErrorKind::WrongTokenKind(TokenKind::Eq),     got: Some(b'a')})]
    #[test_case("&"        => LexerError{pos: 0, kind: LexerErrorKind::WrongTokenKind(TokenKind::Custom), got: Some(b'&')})]
    #[test_case("äö€"      => LexerError{pos: 0, kind: LexerErrorKind::WrongTokenKind(TokenKind::Custom), got: Some("ä".as_bytes()[0])})]
    #[test_case(".5"       => LexerError{pos: 0, kind: LexerErrorKind::WrongTokenKind(TokenKind::Custom), got: Some(b'.')})]
    #[test_case(r#""abc"#  => LexerError{pos: 3, kind: LexerErrorKind::WithMessage("missing closing quote: \"".into()), got: Some(b'c')})]
    #[test_case(r#"""#     => LexerError{pos: 0, kind: LexerErrorKind::WithMessage("missing closing quote: \"".into()), got: Some(b'"')})]
    #[test_case(r#"'abc"#  => LexerError{pos: 3, kind: LexerErrorKind::WithMessage("missing closing quote: '".into()), got: Some(b'c')})]
    #[test_case(r#"'abc""# => LexerError{pos: 4, kind: LexerErrorKind::WithMessage("missing closing quote: '".into()), got: Some(b'"')})]
    #[test_case(""         => LexerError{pos: 0, kind: LexerErrorKind::Eof, got: None})]
    fn next_token_error(input: &str) -> LexerError {
        let mut lexer = Lexer::new(input);
        lexer.next_token().err().unwrap()
    }

    #[test]
    fn parens_sequence() {
        let input = "not (a = b or (c))";
        let mut lexer = Lexer::new(input);
        let mut kinds = Vec::new();
        loop {
            match lexer.next_token() {
                Ok(token) => kinds.push(token.kind),
                Err(err) => {
                    assert_eq!(err.kind, LexerErrorKind::Eof);
                    break;
                }
            };
        }
        assert_eq!(
            kinds,
            [Not, LParen, Custom, Eq, Custom, Or, LParen, Custom, RParen, RParen]
        );
        // the whole input is consumed, not stopped at an unknown byte
        assert_eq!(lexer.pos, input.len());
    }

    #[test_case(Eq => "=")]
    #[test_case(Neq => "!=")]
    #[test_case(Lt => "<")]
    #[test_case(Le => "<=")]
    #[test_case(Gt => ">")]
    #[test_case(Ge => ">=")]
    #[test_case(In => "in")]
    #[test_case(Like => "like")]
    #[test_case(Sounds => "sounds")]
    #[test_case(Fuzzy => "fuzzy")]
    #[test_case(Between => "between")]
    #[test_case(And => "and")]
    #[test_case(Or => "or")]
    #[test_case(Not => "not")]
    #[test_case(Custom => "custom")]
    #[test_case(LParen => "(")]
    #[test_case(RParen => ")")]
    #[test_case(Bool => "bool")]
    #[test_case(Int => "int")]
    #[test_case(Float => "float")]
    #[test_case(Text => "text")]
    fn display(kind: TokenKind) -> String {
        kind.to_string()
    }

    #[test]
    fn display_with_width() {
        assert_eq!(format!("[{:>5}]", Le), "[   <=]");
        assert_eq!(format!("[{:<6}]", Int), "[int   ]");
    }

    #[test]
    fn number_sequence() {
        let input = "x >= -3 and y < 2.5 or z between 1 and 10";
        let mut lexer = Lexer::new(input);
        let mut tokens = Vec::new();
        loop {
            match lexer.next_token() {
                Ok(token) => {
                    let text = lexer.token_as_str(&token);
                    tokens.push((token.kind, text));
                }
                Err(err) => {
                    assert_eq!(err.kind, LexerErrorKind::Eof);
                    break;
                }
            };
        }
        assert_eq!(
            tokens,
            [
                (Custom, "x"),
                (Ge, ">="),
                (Int, "-3"),
                (And, "and"),
                (Custom, "y"),
                (Lt, "<"),
                (Float, "2.5"),
                (Or, "or"),
                (Custom, "z"),
                (Between, "between"),
                (Int, "1"),
                (And, "and"),
                (Int, "10"),
            ]
        );
        // the token text can be converted directly
        assert_eq!(tokens[2].1.parse::<i32>(), Ok(-3));
        assert_eq!(tokens[6].1.parse::<f64>(), Ok(2.5));
    }

    #[test]
    fn text_sequence() {
        let input = r#"name = "Paul" or name like 'P*'x"#;
        let mut lexer = Lexer::new(input);
        let mut tokens = Vec::new();
        loop {
            match lexer.next_token() {
                Ok(token) => {
                    let text = lexer.token_as_str(&token);
                    tokens.push((token.kind, text));
                }
                Err(err) => {
                    assert_eq!(err.kind, LexerErrorKind::Eof);
                    break;
                }
            };
        }
        assert_eq!(
            tokens,
            [
                (Custom, "name"),
                (Eq, "="),
                (Text, "Paul"),
                (Or, "or"),
                (Custom, "name"),
                (Like, "like"),
                (Text, "P*"),
                (Custom, "x"),
            ]
        );
    }
}
