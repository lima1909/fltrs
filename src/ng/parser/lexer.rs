use std::fmt;

#[repr(u8)]
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum TokenKind {
    // Operations (Op)
    Eq = 0,
    Neq = 1,
    Lt = 2,
    Le = 3,
    Gt = 4,
    Ge = 5,
    OneOf = 6,
    Like = 7,
    Fuzzy = 8,
    Sounds = 9,
    Between = 10,

    /// path or custom-extionsion of a user defined operation: ^[a-zA-Z][a-zA-Z0-9_]*$
    Ident,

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
    /// Separator of the values in a list: oneof (1, 2, 3)
    Comma,

    // Value datatypes
    /// Boolean: true|false
    Bool,
    /// Integer: -?[0-9]+
    Int,
    /// Float: -?[0-9]+.[0-9]+
    Float,
    /// Text in single or double quotes. The token spans the content without the quotes: ^(?:"[a-zA-Z][a-zA-Z0-9_]*"|'[a-zA-Z][a-zA-Z0-9_]*')$.
    Text,
    /// A placeholder for a value: \$[0-9]+
    Param,

    /// The end of the input, the lexer returns it again and again.
    Eof,
    /// Not a valid token, the content says why.
    Error(TokenError),
}

/// Why a token is not valid. The position is the position of the token.
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum TokenError {
    /// A `!` without a `=`: only `!=` is valid. The token is the byte behind the `!`.
    BangWithoutEqual,
    /// A `-` without a digit. The token is the byte behind the `-`.
    MinusWithoutDigit,
    /// A `$` without a digit: a placeholder is `$1`. The token is the byte behind the `$`.
    DollarWithoutDigit,
    /// A text without the closing quote, with the opening quote: `"` or `'`.
    /// The token is the last byte of the input.
    MissingClosingQuote(u8),
    /// A character, which is not the start of any token.
    /// The token spans the whole character, which can be longer than one byte.
    UnexpectedChar,
}

impl fmt::Display for TokenError {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            TokenError::BangWithoutEqual => fm.write_str("expected '=' after '!'"),
            TokenError::MinusWithoutDigit => fm.write_str("expected a digit after '-'"),
            TokenError::DollarWithoutDigit => fm.write_str("expected a digit after '$'"),
            TokenError::MissingClosingQuote(quote) => {
                write!(fm, "missing closing quote: '{}'", *quote as char)
            }
            TokenError::UnexpectedChar => fm.write_str("unexpected character"),
        }
    }
}

impl std::error::Error for TokenError {}

impl fmt::Display for TokenKind {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        let s = match self {
            // Operations
            TokenKind::Eq => "=",
            TokenKind::Neq => "!=",
            TokenKind::Lt => "<",
            TokenKind::Le => "<=",
            TokenKind::Gt => ">",
            TokenKind::Ge => ">=",
            TokenKind::OneOf => "oneof",
            TokenKind::Like => "like",
            TokenKind::Fuzzy => "fuzzy",
            TokenKind::Sounds => "sounds",
            TokenKind::Between => "between",
            TokenKind::Ident => "ident",

            // Logical
            TokenKind::And => "and",
            TokenKind::Or => "or",
            TokenKind::Not => "not",

            // Grouping
            TokenKind::LParen => "(",
            TokenKind::RParen => ")",
            TokenKind::Comma => ",",

            // Datatype
            TokenKind::Bool => "bool",
            TokenKind::Int => "int",
            TokenKind::Float => "float",
            TokenKind::Text => "text",
            TokenKind::Param => "placeholder",

            TokenKind::Eof => "end of the input",
            TokenKind::Error(_) => "invalid token",
        };
        // pad instead of write!: supports width and alignment, e.g. {:>8}
        fm.pad(s)
    }
}

/// A token is a slice of the input (`start..end`) and its kind.
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub struct Token {
    start: u16,
    end: u16,
    kind: TokenKind,
}

impl Token {
    /// The only place, where the positions are converted: the [`Lexer`] accepts only
    /// an input up to [`MAX_INPUT_LEN`], so the positions are never truncated.
    #[inline(always)]
    fn new(start: usize, end: usize, kind: TokenKind) -> Self {
        debug_assert!(start <= end && end <= u16::MAX as usize);

        Self {
            start: start as u16,
            end: end as u16,
            kind,
        }
    }

    /// Byte position in the input, where the token starts.
    #[inline(always)]
    pub fn start(&self) -> usize {
        self.start as usize
    }

    /// Byte position in the input, where the token ends (exclusive).
    #[inline(always)]
    pub fn end(&self) -> usize {
        self.end as usize
    }

    #[inline(always)]
    pub fn kind(&self) -> TokenKind {
        self.kind
    }
}

#[derive(Debug, Clone)]
pub struct Lexer<'a> {
    input: &'a str,
    pos: usize,
}

/// The longest input of the [`Lexer`] in bytes.
///
/// The positions of a [`Token`] are stored as `u16`, so a token has only 8 bytes and
/// is returned in a register. One position is reserved: the end of an error token
/// can be one byte behind the end of the input.
pub const MAX_INPUT_LEN: usize = u16::MAX as usize - 1;

impl<'a> Lexer<'a> {
    /// Creates a lexer for the input.
    ///
    /// # Panics
    ///
    /// **Panics, if the input is longer than [`MAX_INPUT_LEN`] bytes.**
    /// Check the length before, if the input is not under your control.
    pub fn new(input: &'a str) -> Self {
        assert!(
            input.len() <= MAX_INPUT_LEN,
            "the input is too long: {} bytes, the maximum is {MAX_INPUT_LEN} bytes",
            input.len()
        );
        Self { input, pos: 0 }
    }

    /// The input as bytes: this is only a cast, no copy and no check.
    #[inline(always)]
    fn bytes(&self) -> &'a [u8] {
        self.input.as_bytes()
    }

    /// The next token. The lexer never fails: the end of the input is the token
    /// [`TokenKind::Eof`] and an invalid input is the token [`TokenKind::Error`].
    pub fn next_token(&mut self) -> Token {
        // ignore whitespaces
        self.skip_whitespace();

        // check, is EOF
        let Some(&b) = self.bytes().get(self.pos) else {
            return Token::new(self.pos, self.pos, TokenKind::Eof);
        };

        // only constant patterns, so the match compiles to a jump table
        match b {
            b'a'..=b'z' | b'A'..=b'Z' => self.read_keyword(),
            b'"' | b'\'' => self.read_text(b),
            b'0'..=b'9' => self.read_number(),
            b'-' => {
                if self.peek_is_digit() {
                    self.read_number()
                } else {
                    // a single - is not a valid token
                    self.error_token(self.pos + 1, TokenError::MinusWithoutDigit)
                }
            }
            b'$' => {
                if self.peek_is_digit() {
                    let len = 1 + count_digits(&self.bytes()[self.pos + 1..]);
                    self.token(TokenKind::Param, len)
                } else {
                    // a single $ is not a valid token
                    self.error_token(self.pos + 1, TokenError::DollarWithoutDigit)
                }
            }
            b'=' => self.token(TokenKind::Eq, 1),
            b'(' => self.token(TokenKind::LParen, 1),
            b')' => self.token(TokenKind::RParen, 1),
            b',' => self.token(TokenKind::Comma, 1),
            b'!' => {
                if self.peek_is(b'=') {
                    self.token(TokenKind::Neq, 2)
                } else {
                    // a single ! is not a valid token (yet)
                    self.error_token(self.pos + 1, TokenError::BangWithoutEqual)
                }
            }
            b'<' => {
                let is_eq = self.peek_is(b'=') as usize; //  if '=' 1, else 0
                let kind = if is_eq == 1 {
                    TokenKind::Le
                } else {
                    TokenKind::Lt
                };
                self.token(kind, 1 + is_eq)
            }
            b'>' => {
                let is_eq = self.peek_is(b'=') as usize; // if '=' 1, else 0
                let kind = if is_eq == 1 {
                    TokenKind::Ge
                } else {
                    TokenKind::Gt
                };
                self.token(kind, 1 + is_eq)
            }
            _ => self.unexpected_char_token(),
        }
    }

    #[inline(always)]
    fn read_keyword(&mut self) -> Token {
        let start = self.pos;
        let bytes = self.bytes();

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
                _ => TokenKind::Ident,
            },
            3 => match lower_word::<3>(ident) {
                AND => TokenKind::And,
                NOT => TokenKind::Not,
                _ => TokenKind::Ident,
            },
            4 => match lower_word::<4>(ident) {
                TRUE => TokenKind::Bool,
                LIKE => TokenKind::Like,
                _ => TokenKind::Ident,
            },
            5 => match lower_word::<5>(ident) {
                FALSE => TokenKind::Bool,
                FUZZY => TokenKind::Fuzzy,
                ONEOF => TokenKind::OneOf,
                _ => TokenKind::Ident,
            },
            6 => match lower_word::<6>(ident) {
                SOUNDS => TokenKind::Sounds,
                _ => TokenKind::Ident,
            },
            7 => match lower_word::<7>(ident) {
                BETWEEN => TokenKind::Between,
                _ => TokenKind::Ident,
            },
            _ => TokenKind::Ident,
        };

        Token::new(start, end, kind)
    }

    /// Reads a text up to the closing quote, which is the same byte as the opening quote.
    /// There are no escape sequences: a " can be used inside of '...' and vice versa.
    /// The token spans only the content, so the text can be used without any copy.
    #[inline(always)]
    fn read_text(&mut self, quote: u8) -> Token {
        let bytes = self.bytes();
        // skip the opening quote
        let start = self.pos + 1;

        match bytes[start..].iter().position(|&b| b == quote) {
            Some(len) => {
                let end = start + len;
                // skip the closing quote
                self.pos = end + 1;
                Token::new(start, end, TokenKind::Text)
            }
            None => {
                // no closing quote: the rest of the input (with the opening quote) is invalid
                self.pos = bytes.len();
                let pos = bytes.len() - 1;
                self.error_token(pos, TokenError::MissingClosingQuote(quote))
            }
        }
    }

    /// Reads an Int (-?[0-9]+) or a Float (-?[0-9]+.[0-9]+).
    /// The caller guarantees, that the current byte is a digit or a - followed by a digit.
    /// The lexer sees the . anyway, so the parser gets the kind for free
    /// and can convert the token without scanning it again.
    #[inline(always)]
    fn read_number(&mut self) -> Token {
        let bytes = self.bytes();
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
        Token::new(start, end, kind)
    }

    #[inline(always)]
    fn skip_whitespace(&mut self) {
        let bytes = self.bytes();
        let mut pos = self.pos;

        // fast exit: the most tokens start directly, e.g. after an identifier or a (
        if pos < bytes.len() && bytes[pos] > b' ' {
            return;
        }

        while pos < bytes.len() && is_whitespace(bytes[pos]) {
            pos += 1;
        }

        self.pos = pos;
    }

    /// Creates a token with the given length at the current position and consumes it.
    #[inline(always)]
    fn token(&mut self, kind: TokenKind, len: usize) -> Token {
        let start = self.pos;
        self.pos += len;
        Token::new(start, self.pos, kind)
    }

    /// The token for an invalid input: it spans the byte at `pos`.
    /// The error path is marked as cold.
    #[cold]
    #[inline(never)]
    fn error_token(&mut self, pos: usize, error: TokenError) -> Token {
        // TODO
        // self.pos += 1;
        Token::new(pos, pos + 1, TokenKind::Error(error))
    }

    /// The token for a character, which is not the start of any token. It spans the
    /// whole character, so the text of the token is always valid, e.g. `ä` or `€`.
    /// The length is only computed here, on the cold error path.
    #[cold]
    #[inline(never)]
    fn unexpected_char_token(&mut self) -> Token {
        let start = self.pos;
        // the position is always a char boundary: every token before ends next to an ASCII byte
        let len = self.input[start..].chars().next().map_or(1, char::len_utf8);
        Token::new(
            start,
            start + len,
            TokenKind::Error(TokenError::UnexpectedChar),
        )
    }

    /// Checks whether the byte after the current position is a digit.
    #[inline(always)]
    fn peek_is_digit(&self) -> bool {
        matches!(self.bytes().get(self.pos + 1), Some(b'0'..=b'9'))
    }

    /// Checks whether the byte after the current position is b.
    #[inline(always)]
    fn peek_is(&self, b: u8) -> bool {
        self.bytes().get(self.pos + 1) == Some(&b)
    }

    /// The text of the token. The borders of a valid token are always next to an
    /// ASCII byte, so this needs no UTF-8 validation.
    ///
    /// The error token [`TokenError::UnexpectedChar`] spans the unexpected character. The other
    /// error tokens mark only a position: it can be inside of a character or behind
    /// the end of the input. Then the text is empty, this never panics.
    #[inline(always)]
    pub fn token_as_str(&self, token: &Token) -> &'a str {
        // the same checks as the index operator, but without the panic
        self.input.get(token.start()..token.end()).unwrap_or("")
    }
}

// the keywords are computed with the same function as the input
const OR: u64 = lower_word::<2>(b"or");
const AND: u64 = lower_word::<3>(b"and");
const NOT: u64 = lower_word::<3>(b"not");
const TRUE: u64 = lower_word::<4>(b"true");
const LIKE: u64 = lower_word::<4>(b"like");
const FALSE: u64 = lower_word::<5>(b"false");
const FUZZY: u64 = lower_word::<5>(b"fuzzy");
const ONEOF: u64 = lower_word::<5>(b"oneof");
const SOUNDS: u64 = lower_word::<6>(b"sounds");
const BETWEEN: u64 = lower_word::<7>(b"between");

/// Loads the first N bytes (N <= 8) of the ident into a u64, ASCII-lowercased
/// and padded with spaces. N is a constant, so the loop becomes a fixed-size load.
#[inline(always)]
const fn lower_word<const N: usize>(ident: &[u8]) -> u64 {
    // compile error instead of a runtime panic, if N is too big
    const { assert!(N <= 8, "N is max 8") };

    let mut buf = [0u8; 8];
    let mut i = 0;
    while i < N {
        buf[i] = ident[i];
        i += 1;
    }
    u64::from_le_bytes(buf) | 0x2020_2020_2020_2020
}

/// One bit for every whitespace: space, \t, \n and \r.
const WHITESPACE: u64 = (1 << b' ') | (1 << b'\t') | (1 << b'\n') | (1 << b'\r');

/// Checks the byte with one compare and one bit test instead of four compares.
#[inline(always)]
const fn is_whitespace(b: u8) -> bool {
    b <= b' ' && (WHITESPACE >> b) & 1 == 1
}

/// Counts the leading ASCII digits.
#[inline(always)]
fn count_digits(bytes: &[u8]) -> usize {
    bytes
        .iter()
        .position(|b| !b.is_ascii_digit())
        .unwrap_or(bytes.len())
}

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
    #[test_case(","               => (Comma,  0, 1, ","))]
    #[test_case(" ,1"             => (Comma,  1, 2, ","))]
    #[test_case(" oR "            => (Or,    1, 3, "oR"))]
    #[test_case(" AND "           => (And,   1, 4, "AND"))]
    #[test_case("not "            => (Not,   0, 3, "not"))]
    #[test_case("OneOf"              => (OneOf,    0, 5, "OneOf"))]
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
    #[test_case("$1"              => (Param, 0, 2, "$1"))]
    #[test_case(" $65535 "        => (Param, 1, 7, "$65535"))]
    #[test_case("$12a"            => (Param, 0, 3, "$12"))]
    #[test_case("$1.5"            => (Param, 0, 2, "$1"))]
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
    #[test_case("likes"           => (Ident,   0, 5, "likes"))]
    #[test_case("sound"           => (Ident,   0, 5, "sound"))]
    #[test_case("betweens"        => (Ident,   0, 8, "betweens"))]
    #[test_case("between1"        => (Ident,   0, 8, "between1"))]
    #[test_case("l1ke"            => (Ident,   0, 4, "l1ke"))]
    #[test_case("or_"             => (Ident,   0, 3, "or_"))]
    #[test_case("no_1"            => (Ident,   0, 4, "no_1"))]
    #[test_case("ident"           => (Ident, 0, 5, "ident"))]
    #[test_case("id_ent"          => (Ident, 0, 6, "id_ent"))]
    #[test_case("Id_enT"          => (Ident, 0, 6, "Id_enT"))]
    #[test_case("order"           => (Ident, 0, 5, "order"))]
    #[test_case("a1 = 1"          => (Ident, 0, 2, "a1"))]
    #[test_case("a1€ = 1"         => (Ident, 0, 2, "a1"))]
    fn next_token_ok(input: &str) -> (TokenKind, usize, usize, &str) {
        let mut lexer = Lexer::new(input);
        let token = lexer.next_token();
        let text = lexer.token_as_str(&token);
        (token.kind, token.start(), token.end(), text)
    }

    // an unexpected character is the text of the token, the other error tokens are only
    // a position: inside of a character or behind the end of the input they have no text
    #[test_case("!"     => "")]
    #[test_case("!ä"    => "")]
    #[test_case("-"     => "")]
    #[test_case("äö€"   => "ä")]
    #[test_case(" 🚀"    => "🚀")]
    #[test_case("\"ä"  => "")]
    #[test_case("!a"    => "a")]
    #[test_case("&"     => "&")]
    #[test_case("'abc"  => "c")]
    fn token_as_str_error(input: &str) -> &str {
        let mut lexer = Lexer::new(input);
        let token = lexer.next_token();
        assert!(matches!(token.kind, Error(_)));
        lexer.token_as_str(&token)
    }

    // the position of the token is the invalid byte
    #[test_case("-"        => (TokenError::MinusWithoutDigit, 1, 2))]
    #[test_case("-a"       => (TokenError::MinusWithoutDigit, 1, 2))]
    #[test_case("- 1"      => (TokenError::MinusWithoutDigit, 1, 2))]
    #[test_case("$"        => (TokenError::DollarWithoutDigit, 1, 2))]
    #[test_case("$a"       => (TokenError::DollarWithoutDigit, 1, 2))]
    #[test_case("$ 1"      => (TokenError::DollarWithoutDigit, 1, 2))]
    #[test_case("$-1"      => (TokenError::DollarWithoutDigit, 1, 2))]
    #[test_case("!"        => (TokenError::BangWithoutEqual, 1, 2))]
    #[test_case("!a"       => (TokenError::BangWithoutEqual, 1, 2))]
    #[test_case("&"        => (TokenError::UnexpectedChar, 0, 1))]
    #[test_case("äö€"      => (TokenError::UnexpectedChar, 0, 2))]
    #[test_case("€"        => (TokenError::UnexpectedChar, 0, 3))]
    #[test_case(" 🚀"      => (TokenError::UnexpectedChar, 1, 5))]
    #[test_case(".5"       => (TokenError::UnexpectedChar, 0, 1))]
    #[test_case("\"abc"   => (TokenError::MissingClosingQuote(b'"'), 3, 4))]
    #[test_case("\""      => (TokenError::MissingClosingQuote(b'"'), 0, 1))]
    #[test_case("'abc"     => (TokenError::MissingClosingQuote(b'\''), 3, 4))]
    #[test_case("'abc\""  => (TokenError::MissingClosingQuote(b'\''), 4, 5))]
    fn next_token_error(input: &str) -> (TokenError, usize, usize) {
        let mut lexer = Lexer::new(input);
        let token = lexer.next_token();
        let Error(error) = token.kind else {
            panic!("expected an error, got: {:?}", token.kind);
        };
        (error, token.start(), token.end())
    }

    #[test_case(""       => (0, 0))]
    #[test_case("  \t"  => (3, 3))]
    fn next_token_eof(input: &str) -> (usize, usize) {
        let mut lexer = Lexer::new(input);
        let token = lexer.next_token();
        assert_eq!(token.kind, Eof);
        // the end of the input is returned again and again
        assert_eq!(lexer.next_token(), token);
        (token.start(), token.end())
    }

    /// All tokens up to the end of the input.
    fn tokens<'a>(lexer: &mut Lexer<'a>) -> Vec<(TokenKind, &'a str)> {
        let mut tokens = Vec::new();
        loop {
            let token = lexer.next_token();
            match token.kind {
                Eof => return tokens,
                Error(error) => panic!("{error} at position {}", token.start()),
                kind => tokens.push((kind, lexer.token_as_str(&token))),
            }
        }
    }

    fn kinds(lexer: &mut Lexer<'_>) -> Vec<TokenKind> {
        tokens(lexer).into_iter().map(|(kind, _)| kind).collect()
    }

    #[test]
    fn parens_sequence() {
        let input = "not (a = b or (c))";
        let mut lexer = Lexer::new(input);
        assert_eq!(
            kinds(&mut lexer),
            [Not, LParen, Ident, Eq, Ident, Or, LParen, Ident, RParen, RParen]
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
    #[test_case(OneOf => "oneof")]
    #[test_case(Like => "like")]
    #[test_case(Sounds => "sounds")]
    #[test_case(Fuzzy => "fuzzy")]
    #[test_case(Between => "between")]
    #[test_case(And => "and")]
    #[test_case(Or => "or")]
    #[test_case(Not => "not")]
    #[test_case(Ident => "ident")]
    #[test_case(LParen => "(")]
    #[test_case(RParen => ")")]
    #[test_case(Comma => ",")]
    #[test_case(Bool => "bool")]
    #[test_case(Int => "int")]
    #[test_case(Float => "float")]
    #[test_case(Text => "text")]
    #[test_case(Param => "placeholder")]
    #[test_case(Eof => "end of the input")]
    #[test_case(Error(TokenError::UnexpectedChar) => "invalid token")]
    fn display(kind: TokenKind) -> String {
        kind.to_string()
    }

    #[test_case(TokenError::BangWithoutEqual => "expected '=' after '!'")]
    #[test_case(TokenError::MinusWithoutDigit => "expected a digit after '-'")]
    #[test_case(TokenError::DollarWithoutDigit => "expected a digit after '$'")]
    #[test_case(TokenError::MissingClosingQuote(b'"') => "missing closing quote: '\"'")]
    #[test_case(TokenError::MissingClosingQuote(b'\'') => "missing closing quote: '''")]
    #[test_case(TokenError::UnexpectedChar => "unexpected character")]
    fn display_error(error: TokenError) -> String {
        error.to_string()
    }

    #[test]
    fn token_is_small() {
        // fits into one register
        assert_eq!(std::mem::size_of::<Token>(), 8);
        assert_eq!(std::mem::size_of::<Option<Token>>(), 8);
    }

    #[test]
    fn max_input_len() {
        // the longest input: the last token ends at the end of the input
        let input = format!("{}x", " ".repeat(MAX_INPUT_LEN - 1));
        let mut lexer = Lexer::new(&input);
        let token = lexer.next_token();
        assert_eq!(
            (token.kind, token.start(), token.end()),
            (Ident, MAX_INPUT_LEN - 1, MAX_INPUT_LEN)
        );
        let token = lexer.next_token();
        assert_eq!(
            (token.kind, token.start(), token.end()),
            (Eof, MAX_INPUT_LEN, MAX_INPUT_LEN)
        );

        // an error token can end one byte behind the end of the input
        let input = format!("{}!", " ".repeat(MAX_INPUT_LEN - 1));
        let token = Lexer::new(&input).next_token();
        assert_eq!(
            (token.kind, token.start(), token.end()),
            (
                Error(TokenError::BangWithoutEqual),
                MAX_INPUT_LEN,
                MAX_INPUT_LEN + 1
            )
        );
    }

    #[test]
    #[should_panic(expected = "the input is too long: 65535 bytes, the maximum is 65534 bytes")]
    fn input_too_long() {
        // one byte more than the maximum
        let input = " ".repeat(MAX_INPUT_LEN + 1);
        let _ = Lexer::new(&input);
    }

    #[test]
    fn whitespace() {
        for b in 0..=u8::MAX {
            assert_eq!(
                is_whitespace(b),
                matches!(b, b' ' | b'\t' | b'\n' | b'\r'),
                "byte: {b}"
            );
        }

        // all kinds of whitespace between the tokens and at the end
        let mut lexer = Lexer::new("a \t\r\n =\n\n1 \t");
        assert_eq!(kinds(&mut lexer), [Ident, Eq, Int]);
        assert_eq!(lexer.pos, lexer.input.len());
    }

    #[test]
    fn keyword_consts() {
        // padded with spaces, because of the | 0x20
        assert_eq!(OR, u64::from_le_bytes(*b"or      "));
        assert_eq!(BETWEEN, u64::from_le_bytes(*b"between "));
        // not case-sensitive
        assert_eq!(lower_word::<7>(b"BeTwEeN"), BETWEEN);
        // only the first N bytes are used
        assert_eq!(lower_word::<2>(b"order"), OR);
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
        let tokens = tokens(&mut lexer);
        assert_eq!(
            tokens,
            [
                (Ident, "x"),
                (Ge, ">="),
                (Int, "-3"),
                (And, "and"),
                (Ident, "y"),
                (Lt, "<"),
                (Float, "2.5"),
                (Or, "or"),
                (Ident, "z"),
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
        let tokens = tokens(&mut lexer);
        assert_eq!(
            tokens,
            [
                (Ident, "name"),
                (Eq, "="),
                (Text, "Paul"),
                (Or, "or"),
                (Ident, "name"),
                (Like, "like"),
                (Text, "P*"),
                (Ident, "x"),
            ]
        );
    }
}

#[cfg(test)]
mod proptests {
    use super::{TokenKind::*, *};
    use proptest::prelude::*;

    /// A valid token: the expected kind, the source and the expected text of the token.
    type Tok = (TokenKind, String, String);

    fn same(kind: TokenKind, s: String) -> Tok {
        (kind, s.clone(), s)
    }

    /// A keyword in random upper and lower case.
    fn keyword(kind: TokenKind, word: &'static str) -> impl Strategy<Value = Tok> {
        prop::collection::vec(any::<bool>(), word.len()).prop_map(move |upper| {
            let s = word
                .chars()
                .zip(upper)
                .map(|(c, u)| if u { c.to_ascii_uppercase() } else { c })
                .collect();
            same(kind, s)
        })
    }

    const KEYWORDS: [&str; 10] = [
        "or", "oneof", "and", "not", "true", "like", "false", "fuzzy", "sounds", "between",
    ];

    fn token() -> impl Strategy<Value = Tok> {
        prop_oneof![
            prop::sample::select(vec![
                (Eq, "="),
                (Neq, "!="),
                (Lt, "<"),
                (Le, "<="),
                (Gt, ">"),
                (Ge, ">="),
                (LParen, "("),
                (RParen, ")"),
                (Comma, ","),
            ])
            .prop_map(|(kind, s)| same(kind, s.to_string())),
            keyword(And, "and"),
            keyword(Or, "or"),
            keyword(Not, "not"),
            keyword(OneOf, "oneof"),
            keyword(Like, "like"),
            keyword(Fuzzy, "fuzzy"),
            keyword(Sounds, "sounds"),
            keyword(Between, "between"),
            keyword(Bool, "true"),
            keyword(Bool, "false"),
            "[a-zA-Z][a-zA-Z0-9_]{0,12}"
                .prop_filter("is a keyword", |s| !KEYWORDS
                    .contains(&s.to_ascii_lowercase().as_str()))
                .prop_map(|s| same(Ident, s)),
            "-?[0-9]{1,10}".prop_map(|s| same(Int, s)),
            "-?[0-9]{1,6}\\.[0-9]{1,6}".prop_map(|s| same(Float, s)),
            // the token spans the content without the quotes
            "[^\"]{0,20}".prop_map(|s| (Text, format!("\"{s}\""), s)),
            "[^']{0,20}".prop_map(|s| (Text, format!("'{s}'"), s)),
        ]
    }

    proptest! {
        /// Any input: the lexer never panics, terminates and the tokens are in order.
        #[test]
        fn never_panics_and_spans_are_sane(input in "\\PC{0,200}") {
            let mut lexer = Lexer::new(&input);
            let mut last_end = 0;

            // every valid token consumes at least one byte, so this must terminate
            for _ in 0..=input.len() {
                let token = lexer.next_token();
                match token.kind() {
                    Eof => {
                        prop_assert_eq!(token.start(), input.len());
                        prop_assert_eq!(token.end(), input.len());
                        // the end of the input is returned again and again
                        prop_assert_eq!(lexer.next_token(), token);
                        return Ok(());
                    }
                    // an error token doesn't consume the input: stop here
                    Error(_) => {
                        prop_assert!(last_end <= token.start());
                        prop_assert!(token.start() <= input.len());
                        // must not panic
                        let text = lexer.token_as_str(&token);
                        if token.kind() == Error(TokenError::UnexpectedChar) {
                            // the whole unexpected character
                            prop_assert_eq!(text.chars().count(), 1);
                            prop_assert_eq!(token.end(), token.start() + text.len());
                        } else {
                            // only a position: one ASCII byte or empty
                            prop_assert_eq!(token.end(), token.start() + 1);
                            prop_assert!(text.len() <= 1);
                        }
                        return Ok(());
                    }
                    _ => {
                        prop_assert!(last_end <= token.start());
                        prop_assert!(token.start() <= token.end());
                        prop_assert!(token.end() <= input.len());
                        // must not panic: the borders are char boundaries
                        let _ = lexer.token_as_str(&token);
                        last_end = token.end();
                    }
                }
            }
            prop_assert!(false, "the lexer made no progress");
        }

        /// Valid tokens, separated by whitespaces, are returned as they were generated.
        #[test]
        fn roundtrip(
            toks in prop::collection::vec((token(), "[ \t\r\n]{1,3}"), 0..30),
            leading in "[ \t\r\n]{0,3}",
        ) {
            let mut input = leading;
            for ((_, src, _), ws) in &toks {
                input.push_str(src);
                input.push_str(ws);
            }

            let mut lexer = Lexer::new(&input);
            for ((kind, _, text), _) in &toks {
                let token = lexer.next_token();
                prop_assert_eq!(token.kind(), *kind);
                prop_assert_eq!(lexer.token_as_str(&token), text);
            }
            prop_assert_eq!(lexer.next_token().kind(), Eof);
        }
    }
}
