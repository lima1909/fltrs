//! Single-pass parser for the filter query, without a separate lexer.
//!
//! The result is the same [`Ast`] as the result of the parser with the lexer, so both
//! can be used with the optimizer. Only the [`ParseError`] is its own.
//!
//! Grammar (lowest precedence first):
//!
//! ```text
//! expr      := xor ( "or" xor )*
//! xor       := and ( "xor" and )*
//! and       := unary ( "and" unary )*
//! unary     := "not" unary | "(" expr ")" | predicate
//! predicate := IDENT? op value
//!            | IDENT? "between" value "and" value
//!            | IDENT? "oneof" "(" value ( "," value )* ")"
//! op        := "=" | "!=" | "<" | "<=" | ">" | ">=" | "like" | "sounds" | "fuzzy" | custom
//! custom    := IDENT, which is registered as custom operator, see [`parse_with_custom_ops`]
//! value     := BOOL | INT | FLOAT | TEXT
//! ```
//!
use super::ast::Values;
pub use super::ast::{Ast, Children, Node, NodeId, Op, Predicate, Value};
use std::fmt;

/// The longest input in bytes, a longer input is a panic of [`parse`].
pub const MAX_INPUT_LEN: usize = u16::MAX as usize - 1;

//TODO: can we use the same error for parser and parser_spp?
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum ErrorKind {
    /// A description of what was expected instead.
    Expected(&'static str),
    /// An identifier at the position of an operator, which is not registered as custom operator.
    UnknownOp,
    InvalidNumber,
    /// A `!` without a `=`: only `!=` is valid. The position is the byte behind the `!`.
    BangWithoutEqual,
    /// A `-` without a digit. The position is the byte behind the `-`.
    MinusWithoutDigit,
    /// A text without the closing quote, with the opening quote: `"` or `'`.
    /// The position is the last byte of the input.
    MissingClosingQuote(u8),
    /// A character, which is not the start of any token.
    UnexpectedChar,
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct ParseError {
    /// Byte position in the input, where the error starts.
    pub pos: usize,
    /// Byte position in the input, where the error ends (exclusive).
    pub end: usize,
    /// What is at the position, like `ident`, `int` or `)`.
    /// `None` at the end of the input or if it is not a valid token.
    pub found: Option<&'static str>,
    pub kind: ErrorKind,
    /// A copy of the input, to show the position of the error. It is only created in the
    /// case of an error.
    input: Box<str>,
}

impl ParseError {
    /// The input of the parser, which leads to this error.
    pub fn input(&self) -> &str {
        &self.input
    }

    /// The error at the token, which starts at `pos`. An invalid token is always the
    /// error itself, no matter what the parser expected at this position.
    #[cold]
    #[inline(never)]
    fn new(input: &str, pos: usize, kind: ErrorKind) -> Self {
        let (pos, end, found) = describe(input, pos);
        let (kind, found) = match found {
            Found::Token(name) => (kind, Some(name)),
            Found::End => (kind, None),
            Found::Invalid(kind) => (kind, None),
        };

        Self {
            pos,
            end,
            found,
            kind,
            input: input.into(),
        }
    }

    /// Writes the line of the input with the error and marks the position:
    ///
    /// ```text
    ///   x = 1 and y ! 2
    ///                ^
    /// ```
    fn fmt_marker(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        use fmt::Write;

        let input = &*self.input;

        // the positions must be inside of the input and never inside of a character
        let mut start = self.pos.min(input.len());
        while !input.is_char_boundary(start) {
            start -= 1;
        }
        let mut end = self.end.clamp(start, input.len());
        while !input.is_char_boundary(end) {
            end += 1;
        }

        // only the line with the error
        let line_start = input[..start].rfind('\n').map_or(0, |i| i + 1);
        let line_end = input[start..].find('\n').map_or(input.len(), |i| start + i);
        let line = &input[line_start..line_end];
        let line = line.strip_suffix('\r').unwrap_or(line);

        write!(fm, "\n  {line}\n  ")?;
        // a tab stays a tab, so the marker is at the right position
        for c in input[line_start..start].chars() {
            fm.write_char(if c == '\t' { '\t' } else { ' ' })?;
        }
        // one marker per character, at least one (e.g. at the end of the input)
        let len = input[start..end.min(line_end)].chars().count().max(1);
        for _ in 0..len {
            fm.write_char('^')?;
        }
        Ok(())
    }
}

impl fmt::Display for ParseError {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            pos, found, kind, ..
        } = self;
        match kind {
            ErrorKind::Expected(what) => match found {
                Some(found) => write!(fm, "expected {what}, found '{found}' at position {pos}"),
                None => write!(
                    fm,
                    "expected {what}, found the end of the input at position {pos}"
                ),
            },
            ErrorKind::UnknownOp => write!(fm, "unknown operator at position {pos}"),
            ErrorKind::InvalidNumber => write!(fm, "invalid number at position {pos}"),
            ErrorKind::BangWithoutEqual => write!(fm, "expected '=' after '!' at position {pos}"),
            ErrorKind::MinusWithoutDigit => {
                write!(fm, "expected a digit after '-' at position {pos}")
            }
            ErrorKind::MissingClosingQuote(quote) => write!(
                fm,
                "missing closing quote: '{}' at position {pos}",
                *quote as char
            ),
            ErrorKind::UnexpectedChar => write!(fm, "unexpected character at position {pos}"),
        }?;

        if self.input.is_empty() {
            return Ok(());
        }

        self.fmt_marker(fm)
    }
}

impl std::error::Error for ParseError {}

pub type Result<T> = std::result::Result<T, ParseError>;

/// What is in the input at the position of an error.
enum Found {
    /// A valid token, with its name for the error message.
    Token(&'static str),
    /// The end of the input.
    End,
    /// Not a valid token.
    Invalid(ErrorKind),
}

/// Describes the token, which starts at `pos`, for an error: where it starts,
/// where it ends and what it is. `pos` is the end of the input or the first byte of
/// the token (not a whitespace).
///
/// This is the only place, which looks at the input like a lexer. It is only used
/// to create an error, so it does not need to be fast.
#[cold]
#[inline(never)]
fn describe(input: &str, pos: usize) -> (usize, usize, Found) {
    let bytes = input.as_bytes();
    let Some(&first) = bytes.get(pos) else {
        return (pos, pos, Found::End);
    };
    let next = bytes.get(pos + 1).copied();
    let token = |len: usize, name: &'static str| (pos, pos + len, Found::Token(name));
    // an invalid token spans one byte
    let invalid = |pos: usize, kind: ErrorKind| (pos, pos + 1, Found::Invalid(kind));

    match first {
        b'a'..=b'z' | b'A'..=b'Z' => {
            let (len, word) = read_word(&bytes[pos..]);
            let name = match word {
                Word::Ident => "ident",
                Word::Not => "not",
                Word::And => "and",
                Word::Or => "or",
                Word::Xor => "xor",
                Word::Bool => "bool",
                Word::Op(Op::OneOf) => "oneof",
                Word::Op(Op::Like) => "like",
                Word::Op(Op::Fuzzy) => "fuzzy",
                Word::Op(Op::Sounds) => "sounds",
                Word::Op(_) => "between",
            };
            token(len, name)
        }
        // the text is the content without the quotes
        b'"' | b'\'' => match bytes[pos + 1..].iter().position(|&b| b == first) {
            Some(len) => (pos + 1, pos + 1 + len, Found::Token("text")),
            None => invalid(bytes.len() - 1, ErrorKind::MissingClosingQuote(first)),
        },
        b'-' if !matches!(next, Some(b'0'..=b'9')) => {
            invalid(pos + 1, ErrorKind::MinusWithoutDigit)
        }
        b'0'..=b'9' | b'-' => {
            let (len, is_float) = read_number(&bytes[pos..]);
            token(len, if is_float { "float" } else { "int" })
        }
        b'=' => token(1, "="),
        b'(' => token(1, "("),
        b')' => token(1, ")"),
        b',' => token(1, ","),
        b'!' if next == Some(b'=') => token(2, "!="),
        b'!' => invalid(pos + 1, ErrorKind::BangWithoutEqual),
        b'<' if next == Some(b'=') => token(2, "<="),
        b'<' => token(1, "<"),
        b'>' if next == Some(b'=') => token(2, ">="),
        b'>' => token(1, ">"),
        // the whole character, which can be longer than one byte
        _ => {
            let len = input[pos..].chars().next().map_or(1, char::len_utf8);
            (pos, pos + len, Found::Invalid(ErrorKind::UnexpectedChar))
        }
    }
}

/// Parses the query into an [`Ast`].
///
/// # Panics
///
/// Panics, if the input is longer than [`MAX_INPUT_LEN`] bytes: the positions in the input
/// and the nodes of the [`Ast`] are counted with `u16`. An input of this size is not a query
/// of a user, so the caller is responsible for the limit, if the input is not trusted.
///
/// The nesting of `(` and `not` is not limited and it is parsed with recursion: an input,
/// which is nested very deep (like `((((...`), overflows the stack. That is not a panic,
/// it aborts the process. With a stack of 2 MiB (the default of a thread) the limit is
/// about 7 000 levels in a release build and about 250 levels in a debug build.
pub fn parse(input: &str) -> Result<Ast<'_>> {
    parse_with_custom_ops(input, &[])
}

/// Parses the query into an [`Ast`] with additional custom operators.
///
/// A custom operator is written like an identifier (`[a-zA-Z][a-zA-Z0-9_]*`), is not
/// case-sensitive and has exactly one value: `name starts_with "P"` or `starts_with "P"`.
///
/// The error shows the position in the input:
///
/// ```text
/// expected a value, found 'ident' at position 12
///   x = 1 and y = z
///                 ^
/// ```
///
/// # Panics
///
/// Panics, if the input is longer than [`MAX_INPUT_LEN`] bytes: the positions in the input
/// and the nodes of the [`Ast`] are counted with `u16`. An input of this size is not a query
/// of a user, so the caller is responsible for the limit, if the input is not trusted.
///
/// The nesting of `(` and `not` is not limited and it is parsed with recursion: an input,
/// which is nested very deep (like `((((...`), overflows the stack. That is not a panic,
/// it aborts the process. With a stack of 2 MiB (the default of a thread) the limit is
/// about 7 000 levels in a release build and about 250 levels in a debug build.
pub fn parse_with_custom_ops<'a>(
    input: &'a str,
    custom_ops: &'a [&'static str],
) -> Result<Ast<'a>> {
    // the positions and the indexes rely on the limit
    if input.len() > MAX_INPUT_LEN {
        too_long(input.len());
    }

    let mut parser = Parser {
        input,
        custom_ops,
        pos: 0,
        nodes: Vec::with_capacity(estimate_capacity(input)),
        // the most queries have no `oneof` and no `between`
        values: Vec::new(),
        error: None,
    };

    parser.skip_whitespace();
    // starts with expr: or
    let root = parser.parse_expr();
    if root.is_some() && parser.pos != input.len() {
        // for example x = 1 y = 2 -> expect an and after x = 1
        parser.error = Some((
            parser.pos,
            ErrorKind::Expected("'and', 'or', 'xor' or the end of the input"),
        ));
    }

    match (root, parser.error) {
        (Some(()), None) => Ok(Ast {
            nodes: parser.nodes,
            values: parser.values,
        }),
        // every `None` of a parse function has stored its reason before
        (_, error) => {
            let (pos, kind) = error.unwrap_or((parser.pos, ErrorKind::Expected("a valid query")));
            Err(ParseError::new(input, pos, kind))
        }
    }
}

/// PANICS: the input is longer than [`MAX_INPUT_LEN`]. It is not a part of the parse
/// function, so the message is not created in the hot path.
#[cold]
#[inline(never)]
fn too_long(len: usize) -> ! {
    panic!("the input is too long: {len} bytes, the maximum is {MAX_INPUT_LEN} bytes");
}

#[derive(Debug)]
struct Parser<'a> {
    input: &'a str,
    custom_ops: &'a [&'static str],
    /// The position is always the start of the next token: every function, which
    /// consumes a token, skips the whitespaces behind it.
    pos: usize,

    /// In postorder: a node is pushed, when all its children are pushed.
    nodes: Vec<Node<'a>>,
    /// List of Values for [`Op::OneOf`] and [`Op::Between`]
    values: Vec<Value<'a>>,

    /// Why the input is not valid and the position of the token, which is wrong.
    /// It is set by [`Parser::fail`], together with the `None` of the parse function.
    error: Option<(usize, ErrorKind)>,
}

impl<'a> Parser<'a> {
    /// The input as bytes: this is only a cast, no copy and no check.
    #[inline(always)]
    fn bytes(&self) -> &'a [u8] {
        self.input.as_bytes()
    }

    /// The first byte of the next token, `None` at the end of the input.
    #[inline(always)]
    fn current(&self) -> Option<u8> {
        self.bytes().get(self.pos).copied()
    }

    /// The input is not valid: stores the reason and the position of the wrong token.
    /// The result is always `None`, so the parse functions can return it directly.
    #[cold]
    #[inline(never)]
    fn fail<T>(&mut self, pos: usize, kind: ErrorKind) -> Option<T> {
        self.error = Some((pos, kind));
        None
    }

    #[inline(always)]
    fn skip_whitespace(&mut self) {
        let bytes = self.bytes();
        let mut pos = self.pos;
        while pos < bytes.len() && is_whitespace(bytes[pos]) {
            pos += 1;
        }
        self.pos = pos;
    }

    /// Consumes the token with the given length.
    #[inline(always)]
    fn consume(&mut self, len: usize) {
        self.pos += len;
        self.skip_whitespace();
    }

    /// Consumes the byte, if it is the next token: `(`, `)` or `,`
    #[inline(always)]
    fn consume_byte(&mut self, b: u8) -> bool {
        let found = self.current() == Some(b);
        if found {
            self.consume(1);
        }
        found
    }

    /// Is the next token the keyword with the length N? The keyword must end there:
    /// `and` is a keyword, `android` and `and_1` are identifiers.
    #[inline(always)]
    fn is_keyword<const N: usize>(&self, keyword: u64) -> bool {
        let rest = &self.bytes()[self.pos..];
        rest.len() >= N
            && lower_word::<N>(rest) == keyword
            && !rest.get(N).is_some_and(|&b| IS_IDENT[b as usize])
    }

    /// Consumes the keyword, if it is the next token.
    #[inline(always)]
    fn consume_keyword<const N: usize>(&mut self, keyword: u64) -> bool {
        let found = self.is_keyword::<N>(keyword);
        if found {
            self.consume(N);
        }
        found
    }

    /// Consumes an identifier. The caller guarantees, that the current byte is a letter.
    #[inline(always)]
    fn consume_word(&mut self) -> (&'a str, Word) {
        let start = self.pos;
        let (len, word) = read_word(&self.bytes()[start..]);
        // the borders are next to an ASCII byte, so this never panics
        let text = &self.input[start..start + len];
        self.consume(len);
        (text, word)
    }

    /// Consumes an operator, which is not a word: `=`, `!=`, `<`, `<=`, `>` or `>=`
    #[inline(always)]
    fn consume_op(&mut self) -> Option<Op> {
        let bytes = self.bytes();
        let next_is_eq = bytes.get(self.pos + 1) == Some(&b'=');

        let (op, len) = match bytes.get(self.pos)? {
            b'=' => (Op::Eq, 1),
            b'!' if next_is_eq => (Op::Neq, 2),
            b'<' if next_is_eq => (Op::Le, 2),
            b'<' => (Op::Lt, 1),
            b'>' if next_is_eq => (Op::Ge, 2),
            b'>' => (Op::Gt, 1),
            _ => return None,
        };
        self.consume(len);
        Some(op)
    }

    /// expr := xor ( "or" xor )*
    fn parse_expr(&mut self) -> Option<()> {
        let start = self.nodes.len();

        // the rule: AND before XOR before OR
        self.parse_xor()?;
        if !self.consume_keyword::<2>(OR) {
            return Some(());
        }

        // the chain `a or b or c` is one node: its children are all nodes since `start`
        let mut len = 1;
        loop {
            self.parse_xor()?;
            len += 1;
            if !self.consume_keyword::<2>(OR) {
                break;
            }
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::Or { len, size });
        Some(())
    }

    /// xor := and ( "xor" and )*
    #[inline(always)]
    fn parse_xor(&mut self) -> Option<()> {
        let start = self.nodes.len();

        self.parse_and()?;
        if !self.consume_keyword::<3>(XOR) {
            return Some(());
        }

        // the chain `a xor b xor c` is one node: an odd number of the children must match
        let mut len = 1;
        loop {
            self.parse_and()?;
            len += 1;
            if !self.consume_keyword::<3>(XOR) {
                break;
            }
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::Xor { len, size });
        Some(())
    }

    /// and := unary ( "and" unary )*
    fn parse_and(&mut self) -> Option<()> {
        let start = self.nodes.len();

        self.parse_unary()?;
        if !self.consume_keyword::<3>(AND) {
            return Some(());
        }

        let mut len = 1;
        loop {
            self.parse_unary()?;
            len += 1;
            if !self.consume_keyword::<3>(AND) {
                break;
            }
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::And { len, size });
        Some(())
    }

    /// unary     := "not" unary | "(" expr ")" | predicate
    /// predicate := IDENT? op values
    fn parse_unary(&mut self) -> Option<()> {
        let start = self.pos;

        // split into optional path and operator: name =
        let (path, op) = match self.current() {
            Some(b'(') => {
                self.consume(1);
                self.parse_expr()?;
                if !self.consume_byte(b')') {
                    return self.fail(self.pos, ErrorKind::Expected("')'"));
                }
                // the parentheses are not a node
                return Some(());
            }
            Some(b'a'..=b'z' | b'A'..=b'Z') => match self.consume_word() {
                (_, Word::Not) => {
                    self.parse_unary()?;
                    // the child is the node before
                    self.nodes.push(Node::Not);
                    return Some(());
                }
                // this identifier is the path or a custom operator without a path
                (ident, Word::Ident) => self.parse_op(ident)?,
                // an operator without a path: like 'P*'
                (_, Word::Op(op)) => (None, op),
                // `and`, `or`, `xor`, `true` or `false`
                _ => return self.fail(start, EXPECTED_PREDICATE),
            },
            // an operator without a path: > 5
            _ => match self.consume_op() {
                Some(op) => (None, op),
                None => return self.fail(start, EXPECTED_PREDICATE),
            },
        };

        // parse the different values
        let values = match op {
            Op::Between | Op::OneOf => self.parse_values(op)?,
            _ => Values::One(self.parse_value()?),
        };

        self.nodes
            .push(Node::Predicate(Predicate { path, op, values }));
        Some(())
    }

    /// The identifier is already consumed: it is the path, if an operator follows.
    /// Otherwise it must be a custom operator and the next token is its value.
    #[inline(always)]
    fn parse_op(&mut self, ident: &'a str) -> Option<(Option<&'a str>, Op)> {
        // name = ...
        if let Some(op) = self.consume_op() {
            return Some((Some(ident), op));
        }

        if let Some(b'a'..=b'z' | b'A'..=b'Z') = self.current() {
            let start = self.pos;
            match self.consume_word() {
                // name like ...
                (_, Word::Op(op)) => return Some((Some(ident), op)),
                // name starts_with ...
                (name, Word::Ident) => {
                    return match self.custom_op(name) {
                        Some(op) => Some((Some(ident), op)),
                        None => self.fail(start, ErrorKind::UnknownOp),
                    }
                }
                // starts_with true: the word is not an operator, so it is not consumed
                _ => self.pos = start,
            }
        }

        // starts_with "P"
        match self.custom_op(ident) {
            Some(op) => Some((None, op)),
            None => self.fail(self.pos, ErrorKind::Expected("an operator")),
        }
    }

    /// The values of the operators with more than one value:
    ///
    /// between := value "and" value
    /// in      := "(" value ( "," value )* ")"
    ///
    /// The most predicates have one value, so this is not a part of [`Self::parse_unary`].
    #[inline(never)]
    fn parse_values(&mut self, op: Op) -> Option<Values<'a>> {
        if self.values.capacity() == 0 {
            // the first list of values
            self.values.reserve_exact(estimate_capacity(self.input));
        }
        let pos = self.values.len() as u16;

        if op == Op::Between {
            let lower = self.parse_value()?;
            self.values.push(lower);
            if !self.consume_keyword::<3>(AND) {
                return self.fail(self.pos, ErrorKind::Expected("'and'"));
            }
            let upper = self.parse_value()?;
            self.values.push(upper);
        } else {
            if !self.consume_byte(b'(') {
                return self.fail(self.pos, ErrorKind::Expected("'('"));
            }
            loop {
                let value = self.parse_value()?;
                self.values.push(value);
                if !self.consume_byte(b',') {
                    break;
                }
            }
            if !self.consume_byte(b')') {
                return self.fail(self.pos, ErrorKind::Expected("',' or ')'"));
            }
        }

        let len = self.values.len() as u16 - pos;
        Some(Values::Many { pos, len })
    }

    /// value := BOOL | INT | FLOAT | TEXT
    #[inline(always)]
    fn parse_value(&mut self) -> Option<Value<'a>> {
        let bytes = self.bytes();
        let start = self.pos;

        let (value, end) = match bytes.get(start) {
            // a text up to the closing quote, there are no escape sequences
            Some(&quote @ (b'"' | b'\'')) => {
                let start = start + 1;
                match bytes[start..].iter().position(|&b| b == quote) {
                    // the content without the quotes, the closing quote is consumed
                    Some(len) => (
                        Value::Text(&self.input[start..start + len]),
                        start + len + 1,
                    ),
                    None => return self.fail(self.pos, EXPECTED_VALUE),
                }
            }
            // Int: -?[0-9]+ or Float: -?[0-9]+.[0-9]+
            Some(&first @ (b'0'..=b'9' | b'-')) => {
                if first == b'-' && !matches!(bytes.get(start + 1), Some(b'0'..=b'9')) {
                    return self.fail(start, EXPECTED_VALUE);
                }
                let (len, is_float) = read_number(&bytes[start..]);
                let end = start + len;
                let text = &self.input[start..end];

                let value = if is_float {
                    text.parse().ok().map(Value::Float)
                } else {
                    // `None` means: out of range
                    text.parse().ok().map(Value::Int)
                };
                match value {
                    Some(value) => (value, end),
                    None => return self.fail(start, ErrorKind::InvalidNumber),
                }
            }
            Some(b't' | b'T') if self.is_keyword::<4>(TRUE) => (Value::Bool(true), start + 4),
            Some(b'f' | b'F') if self.is_keyword::<5>(FALSE) => (Value::Bool(false), start + 5),
            _ => return self.fail(start, EXPECTED_VALUE),
        };

        self.pos = end;
        self.skip_whitespace();
        Some(value)
    }

    /// Finds the registered custom operator. This is only called for an identifier
    /// at the position of an operator, so queries without custom operators pay nothing.
    #[inline]
    fn custom_op(&self, name: &str) -> Option<Op> {
        self.custom_ops
            .iter()
            .find(|op| op.eq_ignore_ascii_case(name))
            .map(|op| Op::Custom(op))
    }
}

/// The estimated number of nodes (and so of values of `oneof` / `between`) of the input.
///
/// The grammar is simple: a query is a list of predicates, combined with `and` / `or` / `xor`,
/// and a predicate with its logical operator (`a = 1 and `) needs seldom less than 8 bytes.
/// So a list is allocated once, in the right size, and almost never grows:
/// the half of the time of a parser like this is spent in the allocator.
#[inline(always)]
fn estimate_capacity(input: &str) -> usize {
    input.len() / 8 + 1
}

/// What an identifier ([a-zA-Z][a-zA-Z0-9_]*) is.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Word {
    /// No keyword: a path or a custom operator.
    Ident,
    Not,
    And,
    Or,
    Xor,
    /// `true` or `false`
    Bool,
    /// `oneof`, `like`, `fuzzy`, `sounds` or `between`
    Op(Op),
}

/// Reads an identifier at the start of the bytes: its length and what it is.
#[inline(always)]
fn read_word(bytes: &[u8]) -> (usize, Word) {
    let len = bytes
        .iter()
        .position(|&b| !IS_IDENT[b as usize])
        .unwrap_or(bytes.len());

    // Keywords are compared as one integer: the identifier is loaded into a u64,
    // lowercased with | 0x20 and padded with spaces. The match on the length
    // is a jump table, so an identifier costs at most two integer compares.
    let word = match len {
        2 => match lower_word::<2>(bytes) {
            OR => Word::Or,
            _ => Word::Ident,
        },
        3 => match lower_word::<3>(bytes) {
            NOT => Word::Not,
            AND => Word::And,
            XOR => Word::Xor,
            _ => Word::Ident,
        },
        4 => match lower_word::<4>(bytes) {
            LIKE => Word::Op(Op::Like),
            TRUE => Word::Bool,
            _ => Word::Ident,
        },
        5 => match lower_word::<5>(bytes) {
            FUZZY => Word::Op(Op::Fuzzy),
            ONEOF => Word::Op(Op::OneOf),
            FALSE => Word::Bool,
            _ => Word::Ident,
        },
        6 => match lower_word::<6>(bytes) {
            SOUNDS => Word::Op(Op::Sounds),
            _ => Word::Ident,
        },
        7 => match lower_word::<7>(bytes) {
            BETWEEN => Word::Op(Op::Between),
            _ => Word::Ident,
        },
        _ => Word::Ident,
    };
    (len, word)
}

/// Reads an Int (-?[0-9]+) or a Float (-?[0-9]+.[0-9]+) at the start of the bytes:
/// its length and whether it is a Float.
/// The caller guarantees, that the first byte is a digit or a - followed by a digit.
#[inline(always)]
fn read_number(bytes: &[u8]) -> (usize, bool) {
    // skip the first byte: a digit or the sign
    let len = 1 + count_digits(&bytes[1..]);

    // a . belongs only to the number, if a digit follows: 1.5, but not 1. or 1.a
    if let [b'.', b'0'..=b'9', ..] = &bytes[len..] {
        (len + 2 + count_digits(&bytes[len + 2..]), true)
    } else {
        (len, false)
    }
}

/// Counts the leading ASCII digits.
#[inline(always)]
fn count_digits(bytes: &[u8]) -> usize {
    bytes
        .iter()
        .position(|b| !b.is_ascii_digit())
        .unwrap_or(bytes.len())
}

// the keywords are computed with the same function as the input
const OR: u64 = lower_word::<2>(b"or");
const AND: u64 = lower_word::<3>(b"and");
const NOT: u64 = lower_word::<3>(b"not");
const XOR: u64 = lower_word::<3>(b"xor");
const TRUE: u64 = lower_word::<4>(b"true");
const LIKE: u64 = lower_word::<4>(b"like");
const FALSE: u64 = lower_word::<5>(b"false");
const FUZZY: u64 = lower_word::<5>(b"fuzzy");
const ONEOF: u64 = lower_word::<5>(b"oneof");
const SOUNDS: u64 = lower_word::<6>(b"sounds");
const BETWEEN: u64 = lower_word::<7>(b"between");

/// Loads the first N bytes (N <= 8) into a u64, ASCII-lowercased and padded
/// with spaces. N is a constant, so the loop becomes a fixed-size load.
#[inline(always)]
const fn lower_word<const N: usize>(bytes: &[u8]) -> u64 {
    // compile error instead of a runtime panic, if N is too big
    const { assert!(N <= 8, "N is max 8") };

    let mut buf = [0u8; 8];
    let mut i = 0;
    while i < N {
        buf[i] = bytes[i];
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

/// 256-Byte-Table, generated at compile time: true for [a-zA-Z0-9_]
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

const EXPECTED_PREDICATE: ErrorKind = ErrorKind::Expected("a path, an operator, 'not' or '('");
const EXPECTED_VALUE: ErrorKind = ErrorKind::Expected("a value");

#[cfg(test)]
mod test {
    use super::*;
    use test_case::test_case;

    // predicates
    #[test_case("x = 1"                  => "x = 1" ; "x eq 1")]
    #[test_case("= 1"                    => "= 1"   ; "eq 1")]
    #[test_case(" x!=-1 "                => "x != -1")]
    #[test_case("x < 1.5"                => "x < 1.5")]
    #[test_case("x <= -0.25"             => "x <= -0.25")]
    #[test_case("x > 1"                  => "x > 1")]
    #[test_case("x >= 1"                 => "x >= 1")]
    #[test_case("ok = TRUE"              => "ok = true")]
    #[test_case("ok = False"             => "ok = false")]
    #[test_case(r#"name = "Paul""#       => "name = 'Paul'")]
    #[test_case("name like 'P*'"         => "name like 'P*'")]
    #[test_case("name sounds 'Meier'"    => "name sounds 'Meier'")]
    #[test_case("name fuzzy 'Maier'"     => "name fuzzy 'Maier'")]
    #[test_case(r#"name = "äö€""#        => "name = 'äö€'")]
    #[test_case("x between 1 and 5"      => "x between 1 5")]
    #[test_case("between 'a' and 'f'"    => "between 'a' 'f'")]
    #[test_case("x oneof (1)"               => "x oneof 1")]
    #[test_case("x oneof (1, 2,3)"          => "x oneof 1 2 3")]
    #[test_case("oneof ('a', 'b')"          => "oneof 'a' 'b'")]
    // logic and precedence
    #[test_case("a = 1 and b = 2"            => "(and a = 1 b = 2)")]
    #[test_case("a = 1 or b = 2"             => "(or a = 1 b = 2)")]
    #[test_case("a = 1 or b = 2 and c = 3"   => "(or a = 1 (and b = 2 c = 3))")]
    #[test_case("a = 1 and b = 2 or c = 3"   => "(or (and a = 1 b = 2) c = 3)")]
    #[test_case("(a = 1 or b = 2) and c = 3" => "(and (or a = 1 b = 2) c = 3)")]
    // a chain is one node, parentheses are kept as they are
    #[test_case("a = 1 and b = 2 and c = 3"  => "(and a = 1 b = 2 c = 3)")]
    #[test_case("a = 1 or b = 2 or c = 3"    => "(or a = 1 b = 2 c = 3)")]
    #[test_case("(a = 1 and b = 2) and c = 3" => "(and (and a = 1 b = 2) c = 3)")]
    #[test_case("a = 1 and (b = 2 and c = 3)" => "(and a = 1 (and b = 2 c = 3))")]
    #[test_case("a = 1 and b = 2 or c = 3 and d = 4 or e = 5" => "(or (and a = 1 b = 2) (and c = 3 d = 4) e = 5)")]
    // xor: after `and`, before `or`
    #[test_case("a = 1 xor b = 2"            => "(xor a = 1 b = 2)")]
    #[test_case("a = 1 XOR b = 2 xOr c = 3"  => "(xor a = 1 b = 2 c = 3)")]
    #[test_case("a = 1 or b = 2 xor c = 3"   => "(or a = 1 (xor b = 2 c = 3))")]
    #[test_case("a = 1 xor b = 2 or c = 3"   => "(or (xor a = 1 b = 2) c = 3)")]
    #[test_case("a = 1 xor b = 2 and c = 3"  => "(xor a = 1 (and b = 2 c = 3))")]
    #[test_case("a = 1 and b = 2 xor c = 3"  => "(xor (and a = 1 b = 2) c = 3)")]
    #[test_case("a = 1 or b = 2 xor c = 3 and d = 4 xor e = 5 or f = 6" => "(or a = 1 (xor b = 2 (and c = 3 d = 4) e = 5) f = 6)")]
    #[test_case("(a = 1 xor b = 2) xor c = 3" => "(xor (xor a = 1 b = 2) c = 3)")]
    #[test_case("(a = 1 or b = 2) xor c = 3" => "(xor (or a = 1 b = 2) c = 3)")]
    #[test_case("not a = 1 xor b = 2"        => "(xor (not a = 1) b = 2)")]
    #[test_case("not (a = 1 xor b = 2)"      => "(not (xor a = 1 b = 2))")]
    #[test_case("xor1 = 1 xor xorx = 2"      => "(xor xor1 = 1 xorx = 2)")]
    #[test_case("x between 1 and 5 xor y = 2" => "(xor x between 1 5 y = 2)")]
    #[test_case("not a = 1"                  => "(not a = 1)")]
    #[test_case("not a = 1 and b = 2"        => "(and (not a = 1) b = 2)")]
    #[test_case("not (a = 1 and b = 2)"      => "(not (and a = 1 b = 2))")]
    #[test_case("not not a = 1"              => "(not (not a = 1))")]
    #[test_case("((a = 1))"                  => "a = 1")]
    #[test_case("> 1 and < 5"                => "(and > 1 < 5)")]
    #[test_case("not( (= 1 or = 5) and > 1)" => "(not (and (or = 1 = 5) > 1))")]
    #[test_case("x between 1 and 5 and y = 2" => "(and x between 1 5 y = 2)")]
    #[test_case("x oneof (1, 2) or y oneof (3)"    => "(or x oneof 1 2 y oneof 3)")]
    fn parse_ok(input: &str) -> String {
        parse(input).unwrap().to_string()
    }

    #[test_case(""                 => (0,  None,          Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x"                => (1,  None,          Expected("an operator")))]
    #[test_case("x 1"              => (2,  Some("int"),   Expected("an operator")))]
    #[test_case("x ="              => (3,  None,          Expected("a value")))]
    #[test_case("x = y"            => (4,  Some("ident"), Expected("a value")))]
    #[test_case("x = 1 y = 2"      => (6,  Some("ident"), Expected("'and', 'or', 'xor' or the end of the input")))]
    #[test_case("x = 1 and"        => (9,  None,          Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x = 1 xor"        => (9,  None,          Expected("a path, an operator, 'not' or '('")))]
    #[test_case("xor = 1"          => (0,  Some("xor"),    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x = 1 xor xor"    => (10, Some("xor"),    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("(x = 1"           => (6,  None,          Expected("')'")))]
    #[test_case("x = 1)"           => (5,  Some(")"),     Expected("'and', 'or', 'xor' or the end of the input")))]
    #[test_case("x between 1 or 2" => (12, Some("or"),    Expected("'and'")))]
    #[test_case("x oneof 1"           => (8,  Some("int"),   Expected("'('")))]
    #[test_case("x oneof ()"          => (9,  Some(")"),     Expected("a value")))]
    #[test_case("x oneof (1 2)"       => (11,  Some("int"),   Expected("',' or ')'")))]
    #[test_case("x oneof (1,)"        => (11,  Some(")"),     Expected("a value")))]
    #[test_case("x = 99999999999999999999" => (4, Some("int"), InvalidNumber))]
    fn parse_err(input: &str) -> (usize, Option<&'static str>, ErrorKind) {
        let err = parse(input).unwrap_err();
        (err.pos, err.found, err.kind)
    }

    const CUSTOM_OPS: &[&str] = &["starts_with", "len"];

    #[test_case("name starts_with 'P'"          => "name starts_with 'P'")]
    #[test_case("starts_with 'P'"               => "starts_with 'P'")]
    #[test_case("name STARTS_WITH 'P'"          => "name starts_with 'P'")]
    #[test_case("name len 3"                    => "name len 3")]
    #[test_case("len 3 and starts_with 'P'"     => "(and len 3 starts_with 'P')")]
    #[test_case("not (name len 3 or x = 1)"     => "(not (or name len 3 x = 1))")]
    // a builtin operator wins: `len` is here the path
    #[test_case("len = 3"                       => "len = 3")]
    #[test_case("len > 3"                       => "len > 3")]
    #[test_case("len len 3"                     => "len len 3")]
    fn parse_custom_ok(input: &str) -> String {
        parse_with_custom_ops(input, CUSTOM_OPS)
            .unwrap()
            .to_string()
    }

    use ErrorKind::*;

    #[test_case("name ends_with 'P'"   => (5,  Some("ident"), UnknownOp))]
    #[test_case("ends_with 'P'"        => (11, Some("text"),  Expected("an operator")))]
    #[test_case("name starts_with"     => (16, None,          Expected("a value")))]
    #[test_case("starts_with"          => (11, None,          Expected("a value")))]
    #[test_case("name starts_with x"   => (17, Some("ident"), Expected("a value")))]
    #[test_case("a b c 1"              => (2,  Some("ident"), UnknownOp))]
    fn parse_custom_err(input: &str) -> (usize, Option<&'static str>, ErrorKind) {
        let err = parse_with_custom_ops(input, CUSTOM_OPS).unwrap_err();
        (err.pos, err.found, err.kind)
    }

    #[test]
    fn custom_op_is_the_registered_name() {
        let ast = parse_with_custom_ops("name Starts_With 'P'", CUSTOM_OPS).unwrap();
        let Node::Predicate(Predicate {
            op: Op::Custom(name),
            ..
        }) = *ast.node(ast.root())
        else {
            panic!("expected a custom operator");
        };
        // the same pointer as the registered name, not a slice of the query
        assert!(std::ptr::eq(name, CUSTOM_OPS[0]));
    }

    #[test]
    fn without_custom_ops() {
        let err = parse("name starts_with 'P'").unwrap_err();
        assert_eq!(
            err.to_string(),
            "unknown operator at position 5\n  name starts_with 'P'\n       ^^^^^^^^^^^"
        );
        assert_eq!((err.pos, err.end, err.kind), (5, 16, UnknownOp));
    }

    // invalid tokens: there is no lexer, the position is the invalid byte
    #[test_case("x = 1 #"  => (6, 7, UnexpectedChar))]
    #[test_case("#"        => (0, 1, UnexpectedChar))]
    #[test_case("x = -"    => (5, 6, MinusWithoutDigit))]
    #[test_case("x ! 1"    => (3, 4, BangWithoutEqual))]
    #[test_case("x = 'abc" => (7, 8, MissingClosingQuote(b'\'')))]
    #[test_case("x = \"abc" => (7, 8, MissingClosingQuote(b'"')))]
    #[test_case("x oneof (1, 'a)" => (14, 15, MissingClosingQuote(b'\'')))]
    fn parse_invalid_token_err(input: &str) -> (usize, usize, ErrorKind) {
        let err = parse(input).unwrap_err();
        assert_eq!(err.found, None);
        (err.pos, err.end, err.kind)
    }

    #[test]
    fn err_source() {
        use std::error::Error;

        // there is no lexer, so an invalid token is a kind of the parse error: no error has a source
        let err = parse("x = 1 #").unwrap_err();
        assert_eq!(err.kind, UnexpectedChar);
        assert!(err.source().is_none());
        assert!(parse("x = y").unwrap_err().source().is_none());
    }

    /// The error message, the line of the input and the marker.
    fn err_lines(input: &str) -> Vec<String> {
        let err = parse(input).unwrap_err();
        assert_eq!(err.input(), input);
        err.to_string().lines().map(String::from).collect()
    }

    #[test]
    fn err_marker() {
        // the whole token is marked
        assert_eq!(
            err_lines("x = 1 and name = other"),
            [
                "expected a value, found 'ident' at position 17",
                "  x = 1 and name = other",
                "                   ^^^^^",
            ]
        );
        assert_eq!(
            err_lines("x = 1 or y between 1 or 5"),
            [
                "expected 'and', found 'or' at position 21",
                "  x = 1 or y between 1 or 5",
                "                       ^^",
            ]
        );
        // the end of the input: the marker is behind the last character
        assert_eq!(
            err_lines("(x = 1"),
            [
                "expected ')', found the end of the input at position 6",
                "  (x = 1",
                "        ^",
            ]
        );
        assert_eq!(
            err_lines("x = 1 and  "),
            [
                "expected a path, an operator, 'not' or '(', found the end of the input at position 11",
                "  x = 1 and  ",
                "             ^",
            ]
        );
        // invalid tokens
        assert_eq!(
            err_lines("x = 1 # y"),
            [
                "unexpected character at position 6",
                "  x = 1 # y",
                "        ^",
            ]
        );
        assert_eq!(
            err_lines("x = 'abc"),
            [
                "missing closing quote: ''' at position 7",
                "  x = 'abc",
                "         ^"
            ]
        );
    }

    #[test]
    fn err_marker_unicode() {
        // one marker per character, not per byte
        assert_eq!(
            err_lines("x = 'äö€' y"),
            [
                "expected 'and', 'or', 'xor' or the end of the input, found 'ident' at position 14",
                "  x = 'äö€' y",
                "            ^",
            ]
        );
        assert_eq!(
            err_lines("x 'äö€'"),
            [
                "expected an operator, found 'text' at position 3",
                "  x 'äö€'",
                "     ^^^",
            ]
        );
        // the position is inside of a character
        assert_eq!(
            err_lines("x = 'ä"),
            [
                "missing closing quote: ''' at position 6",
                "  x = 'ä",
                "       ^"
            ]
        );
        let lines = err_lines("x = ä");
        assert_eq!(lines[1..], ["  x = ä", "      ^"]);
    }

    #[test]
    fn err_marker_multiline() {
        // only the line with the error is shown, a tab stays a tab
        assert_eq!(
            err_lines("x = 1\r\n\tand y ! 2\nor z = 3"),
            [
                "expected '=' after '!' at position 15",
                "  \tand y ! 2",
                "  \t       ^",
            ]
        );
        assert_eq!(
            err_lines("x = 1 and\n"),
            [
                "expected a path, an operator, 'not' or '(', found the end of the input at position 10",
                "  ",
                "  ^",
            ]
        );
    }

    #[test]
    fn err_without_input() {
        // an error, which was not created by the parser, has no input to show
        let err = ParseError {
            pos: 0,
            end: 1,
            found: None,
            kind: UnexpectedChar,
            input: Box::default(),
        };
        assert_eq!(err.input(), "");
        assert_eq!(err.to_string().lines().count(), 1);
        // also for an empty input, there is nothing to show
        assert_eq!(parse("").unwrap_err().to_string().lines().count(), 1);
    }

    #[test]
    fn longest_input() {
        // the longest input: filled up with spaces
        let ok = format!("x = 1{}", " ".repeat(MAX_INPUT_LEN - 5));
        assert_eq!(ok.len(), MAX_INPUT_LEN);
        assert_eq!(parse(&ok).unwrap().to_string(), "x = 1");

        // the last token ends at the end of the input
        let ok = format!("{}x = 1", " ".repeat(MAX_INPUT_LEN - 5));
        assert_eq!(parse(&ok).unwrap().to_string(), "x = 1");

        // an error at the end of the longest input
        let err = parse(&format!("{}x !", " ".repeat(MAX_INPUT_LEN - 3))).unwrap_err();
        assert_eq!(
            (err.pos, err.end, err.kind),
            (MAX_INPUT_LEN, MAX_INPUT_LEN + 1, BangWithoutEqual)
        );
    }

    #[test]
    #[should_panic(expected = "the input is too long: 65535 bytes, the maximum is 65534 bytes")]
    fn too_long() {
        // one byte more than the longest input
        let input = format!("x = 1{}", " ".repeat(MAX_INPUT_LEN - 4));
        let _ = parse(&input);
    }

    #[test_case(1)]
    #[test_case(7)]
    #[test_case(8)]
    #[test_case(9)]
    #[test_case(16)]
    #[test_case(17)]
    #[test_case(43)]
    fn long_chains(len: usize) {
        // (a0_0 = 0 and a0_1 = 1 and ...) or (a1_0 = 0 and ...) or ...
        let and = |i: usize, sep: &str| {
            (0..len)
                .map(|j| format!("a{i}_{j} = {j}"))
                .collect::<Vec<_>>()
                .join(sep)
        };
        let input = (0..len)
            .map(|i| format!("({})", and(i, " and ")))
            .collect::<Vec<_>>()
            .join(" or ");

        let expected = if len == 1 {
            and(0, " ")
        } else {
            let ors = (0..len)
                .map(|i| format!("(and {})", and(i, " ")))
                .collect::<Vec<_>>()
                .join(" ");
            format!("(or {ors})")
        };

        let ast = parse(&input).unwrap();
        assert_eq!(ast.to_string(), expected);
        // the children are not stored: there is one node per predicate, per `and` and for the `or`
        let nodes = if len == 1 { 1 } else { len * len + len + 1 };
        assert_eq!(ast.nodes.len(), nodes);
        assert_eq!(
            ast.children(ast.root()).len(),
            if len == 1 { 0 } else { len }
        );
    }

    #[test]
    fn flat_ast() {
        let ast = parse("a = 1 and b oneof (2, 3)").unwrap();
        // the children are before their parent, the root is the last node
        assert_eq!(ast.nodes.len(), 3);
        assert_eq!(ast.root(), 2);
        assert_eq!(*ast.node(2), Node::And { len: 2, size: 2 });
        // from the last to the first
        assert_eq!(ast.children(2).collect::<Vec<_>>(), [1, 0]);
        // a single value is a part of its predicate, only the values of `oneof` are in the list
        assert_eq!(ast.values, [Value::Int(2), Value::Int(3)]);

        let predicate = Predicate {
            path: Some("a"),
            op: Op::Eq,
            values: Values::One(Value::Int(1)),
        };
        assert_eq!(*ast.node(0), Node::Predicate(predicate));
        assert_eq!(ast.values(&predicate), [Value::Int(1)]);

        let predicate = Predicate {
            path: Some("b"),
            op: Op::OneOf,
            values: Values::Many { pos: 0, len: 2 },
        };
        assert_eq!(*ast.node(1), Node::Predicate(predicate));
        assert_eq!(ast.values(&predicate), [Value::Int(2), Value::Int(3)]);
    }

    #[test]
    fn result() {
        let ast = parse("a = 1 and (b oneof (2, 3) or not c like 'x')").unwrap();
        assert_eq!(
            ast.to_string(),
            "(and a = 1 (or b oneof 2 3 (not c like 'x')))"
        );

        let err = parse("x = 1 and y ! 2").unwrap_err();
        assert_eq!((err.pos, err.end, err.found), (13, 14, None));
        assert_eq!(err.kind, ErrorKind::BangWithoutEqual);
        assert_eq!(err.input(), "x = 1 and y ! 2");
        assert_eq!(
            err.to_string(),
            "expected '=' after '!' at position 13\n  x = 1 and y ! 2\n               ^"
        );

        let err = parse("x = 1 and y = z").unwrap_err();
        assert_eq!((err.pos, err.end, err.found), (14, 15, Some("ident")));
        assert_eq!(err.kind, ErrorKind::Expected("a value"));
    }

    /// The nodes are in postorder and the children are returned from the last to the first.
    #[test]
    fn ast_api() {
        let ast =
            parse("a = 1 and (b oneof (2, 3) or not not c like 'x') and not (d > 4 and e < 5)")
                .unwrap();
        let path = |id: NodeId| match ast.node(id) {
            Node::Predicate(predicate) => predicate.path.unwrap(),
            node => panic!("expected a predicate, got: {node:?}"),
        };

        let root = ast.root();
        assert_eq!(*ast.node(root), Node::And { len: 3, size: 10 });
        let children = ast.children(root);
        assert_eq!(children.len(), 3);
        let [not, or, a]: [NodeId; 3] = children.collect::<Vec<_>>().try_into().unwrap();

        // a = 1
        assert_eq!(path(a), "a");
        assert_eq!(ast.children(a).len(), 0);
        let Node::Predicate(predicate) = ast.node(a) else {
            unreachable!()
        };
        assert_eq!(predicate.op, Op::Eq);
        assert_eq!(ast.values(predicate), [Value::Int(1)]);

        // b oneof (2, 3) or not not c like 'x'
        assert_eq!(*ast.node(or), Node::Or { len: 2, size: 4 });
        let [not_not, b]: [NodeId; 2] = ast.children(or).collect::<Vec<_>>().try_into().unwrap();
        let Node::Predicate(predicate) = ast.node(b) else {
            unreachable!()
        };
        assert_eq!((predicate.path, predicate.op), (Some("b"), Op::OneOf));
        assert_eq!(ast.values(predicate), [Value::Int(2), Value::Int(3)]);
        assert_eq!(*ast.node(not_not), Node::Not);
        assert_eq!(*ast.node(ast.child_for_not(not_not)), Node::Not);
        assert_eq!(path(ast.child_for_not(ast.child_for_not(not_not))), "c");

        // not (d > 4 and e < 5)
        assert_eq!(*ast.node(not), Node::Not);
        let and = ast.child_for_not(not);
        assert_eq!(*ast.node(and), Node::And { len: 2, size: 2 });
        let paths: Vec<_> = ast.children(and).map(path).collect();
        assert_eq!(paths, ["e", "d"]);

        // one predicate: the root has no children
        let ast = parse("x between 1 and 5").unwrap();
        assert_eq!(ast.root(), 0);
        assert_eq!(ast.children(ast.root()).count(), 0);
        let Node::Predicate(predicate) = ast.node(0) else {
            unreachable!()
        };
        assert_eq!(ast.values(predicate), [Value::Int(1), Value::Int(5)]);
    }
}

#[cfg(test)]
mod proptests {
    use super::*;
    use proptest::prelude::*;

    const CUSTOM_OPS: [&str; 1] = ["starts_with"];

    /// The pieces of a query: the most random combinations are not valid, but close to it.
    const PIECES: [&str; 50] = [
        "a",
        "b1",
        "x_y",
        "not",
        "and",
        "or",
        "xor",
        "XOR",
        "oneof",
        "like",
        "between",
        "fuzzy",
        "sounds",
        "true",
        "false",
        "starts_with",
        "NOT",
        "AND",
        "Or",
        "OneOf",
        "TRUE",
        "=",
        "!=",
        "<",
        "<=",
        ">",
        ">=",
        "(",
        ")",
        ",",
        "1",
        "-2",
        "3.5",
        "-0.25",
        "'x'",
        "\"y z\"",
        "''",
        " ",
        " ",
        " ",
        " ",
        "  ",
        "\n",
        "\t",
        "!",
        "-",
        ".",
        "#",
        "ä",
        "'",
    ];

    /// A generated part of a query, together with the S-expression, which the parser must return.
    #[derive(Debug, Clone)]
    struct Query {
        input: String,
        expected: String,
        /// A chain of `and` / `or` / `xor` needs parentheses as child of an other node.
        is_chain: bool,
    }

    impl Query {
        /// The input as child of an other node.
        fn child(&self) -> String {
            if self.is_chain {
                format!("({})", self.input)
            } else {
                self.input.clone()
            }
        }
    }

    fn whitespace() -> impl Strategy<Value = String> {
        prop_oneof![
            3 => Just(" ".to_string()),
            1 => "[ \t\r\n]{0,3}",
        ]
    }

    /// A value: as it is written in the query and as it is shown by the [`Ast`].
    fn value() -> impl Strategy<Value = (String, String)> {
        prop_oneof![
            "-?[0-9]{1,5}".prop_map(|int| {
                let expected = int.parse::<i64>().unwrap().to_string();
                (int, expected)
            }),
            "-?[0-9]{1,3}\\.[0-9]{1,3}".prop_map(|float| {
                let expected = format!("{:?}", float.parse::<f64>().unwrap());
                (float, expected)
            }),
            "'[a-z ä(),=]{0,5}'".prop_map(|text| (text.clone(), text)),
            "\"[a-z ']{0,5}\"".prop_map(|text| {
                let expected = format!("'{}'", &text[1..text.len() - 1]);
                (text, expected)
            }),
            "[tT][rR][uU][eE]|[fF][aA][lL][sS][eE]".prop_map(|bool| {
                let expected = bool.to_lowercase();
                (bool, expected)
            }),
        ]
    }

    fn path() -> impl Strategy<Value = String> {
        prop_oneof![
            3 => "[a-z][a-z0-9_]{0,4}",
            // keywords as a part of the path
            1 => "(and|or|xor|not|oneof|true|false|like|between)[a-z0-9_]{1,2}",
        ]
        // a single keyword is not a path
        .prop_filter("is a keyword or a custom operator", |path| {
            ![
                "and",
                "or",
                "xor",
                "not",
                "oneof",
                "true",
                "false",
                "like",
                "fuzzy",
                "sounds",
                "between",
                "starts_with",
            ]
            .contains(&path.as_str())
        })
    }

    /// A valid predicate, with and without a path.
    fn predicate() -> impl Strategy<Value = Query> {
        let path =
            prop_oneof![3 => path().prop_map(|path| format!("{path} ")), 1 => Just(String::new())];
        let rest = prop_oneof![
            (
                "=|!=|<|<=|>|>=| like| LIKE| fuzzy| Fuzzy| sounds| SOUNDS| starts_with| Starts_With",
                whitespace(),
                value()
            )
                .prop_map(|(op, ws, (value, expected))| (
                    format!("{op} {ws}{value}"),
                    format!("{} {expected}", op.trim().to_lowercase())
                )),
            (value(), "[aA][nN][dD]", value()).prop_map(|((lower, exp_lower), and, (upper, exp_upper))| (
                format!("between {lower} {and} {upper}"),
                format!("between {exp_lower} {exp_upper}")
            )),
            (prop::collection::vec(value(), 1..5), whitespace()).prop_map(|(values, ws)| {
                let (inputs, expected): (Vec<_>, Vec<_>) = values.into_iter().unzip();
                (
                    format!("oneof{ws}({})", inputs.join(&format!("{ws},{ws}"))),
                    format!("oneof {}", expected.join(" ")),
                )
            }),
        ];
        (path, rest).prop_map(|(path, (input, expected))| Query {
            input: format!("{path}{input}"),
            expected: format!("{path}{expected}"),
            is_chain: false,
        })
    }

    /// A valid query.
    fn query() -> impl Strategy<Value = Query> {
        predicate().prop_recursive(5, 48, 6, |inner| {
            prop_oneof![
                // a chain is one node
                (
                    prop::collection::vec(inner.clone(), 2..6),
                    "[aA][nN][dD]|[oO][rR]|[xX][oO][rR]",
                    whitespace()
                )
                    .prop_map(|(children, op, ws)| {
                        let inputs: Vec<_> = children.iter().map(Query::child).collect();
                        let expected: Vec<_> =
                            children.iter().map(|c| c.expected.as_str()).collect();
                        Query {
                            input: inputs.join(&format!(" {op} {ws}")),
                            expected: format!("({} {})", op.to_lowercase(), expected.join(" ")),
                            is_chain: true,
                        }
                    }),
                // the parentheses are not a node
                (inner.clone(), whitespace()).prop_map(|(child, ws)| Query {
                    input: format!("({ws}{}{ws})", child.input),
                    expected: child.expected,
                    is_chain: false,
                }),
                (inner, "[nN][oO][tT]").prop_map(|(child, not)| Query {
                    input: format!("{not} {}", child.child()),
                    expected: format!("(not {})", child.expected),
                    is_chain: false,
                }),
            ]
        })
    }

    /// Number of the nodes of the subtree, by walking over the children.
    fn count_nodes(ast: &Ast<'_>, id: NodeId) -> usize {
        match ast.node(id) {
            Node::And { len, .. } | Node::Or { len, .. } | Node::Xor { len, .. } => {
                let children = ast.children(id);
                assert!(*len >= 2);
                assert_eq!(children.len(), *len as usize);
                1 + children.map(|child| count_nodes(ast, child)).sum::<usize>()
            }
            Node::Not => 1 + count_nodes(ast, ast.child_for_not(id)),
            // only the optimizer creates constants
            Node::True | Node::False => 1,
            Node::Predicate(predicate) => {
                let values = ast.values(predicate).len();
                match predicate.op {
                    Op::Between => assert_eq!(values, 2),
                    Op::OneOf => assert!(values >= 1),
                    _ => assert_eq!(values, 1),
                }
                1
            }
        }
    }

    /// Any input: the parser must not panic and the result must be consistent.
    fn check(input: &str) -> std::result::Result<(), TestCaseError> {
        match parse_with_custom_ops(input, &CUSTOM_OPS) {
            Ok(ast) => {
                // every node belongs to the tree, exactly once
                prop_assert_eq!(count_nodes(&ast, ast.root()), ast.nodes.len());
                prop_assert!(!ast.to_string().is_empty());
            }
            Err(err) => {
                prop_assert!(err.pos <= err.end, "{:?}", err);
                prop_assert!(err.pos <= input.len(), "{:?}", err);
                prop_assert_eq!(err.input(), input);
                // the message and, if there is an input, the line with the marker
                let lines = if input.is_empty() { 1 } else { 3 };
                let msg = err.to_string();
                prop_assert_eq!(msg.split('\n').count(), lines, "{}", msg);
                prop_assert!(
                    msg.is_empty() || input.is_empty() || msg.ends_with('^'),
                    "{}",
                    msg
                );
            }
        }
        Ok(())
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(2000))]

        #[test]
        fn valid_queries(query in query()) {
            let ast = parse_with_custom_ops(&query.input, &CUSTOM_OPS);
            prop_assert!(ast.is_ok(), "{}: {:?}", query.input, ast);
            prop_assert_eq!(ast.unwrap().to_string(), query.expected, "{}", query.input);
            check(&query.input)?;
        }

        /// A valid query with one change: a byte is removed or a piece is inserted.
        #[test]
        fn broken_queries(
            query in query(),
            pos in any::<prop::sample::Index>(),
            piece in prop::option::of(prop::sample::select(&PIECES[..])),
        ) {
            let mut input = query.input;
            let mut pos = pos.index(input.len() + 1);
            while !input.is_char_boundary(pos) {
                pos -= 1;
            }
            match piece {
                Some(piece) => input.insert_str(pos, piece),
                None if pos < input.len() => { input.remove(pos); },
                None => {}
            }
            check(&input)?;
        }

        #[test]
        fn random_pieces(pieces in prop::collection::vec(prop::sample::select(&PIECES[..]), 0..12)) {
            check(&pieces.concat())?;
        }

        #[test]
        fn any_input(input in "\\PC{0,60}") {
            check(&input)?;
        }
    }
}
