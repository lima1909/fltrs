//! Parser for the filter query.
//!
//! Grammar (lowest precedence first):
//!
//! ```text
//! expr      := xor ( "or" xor )*
//! xor       := and ( "xor" and )*
//! and       := unary ( "and" unary )*
//! unary     := "not" unary | "(" expr ")" | predicate
//! predicate := CUSTOM? op value
//!            | CUSTOM? "between" value "and" value
//!            | CUSTOM? "oneof" "(" value ( "," value )* ")"
//! op        := "=" | "!=" | "<" | "<=" | ">" | ">=" | "like" | "sounds" | "fuzzy" | custom
//! custom    := CUSTOM, which is registered as custom operator, see [`parse_with`]
//! value     := BOOL | INT | FLOAT | TEXT
//! ```
use super::ast::Values;
pub use super::ast::{Ast, Children, Node, NodeId, Op, Predicate, Value};
use super::lexer::{Lexer, Token, TokenError, TokenKind};
use std::fmt;

impl TryFrom<TokenKind> for Op {
    type Error = ();

    #[inline(always)]
    fn try_from(kind: TokenKind) -> std::prelude::v1::Result<Self, Self::Error> {
        Ok(match kind {
            TokenKind::Eq => Op::Eq,
            TokenKind::Neq => Op::Neq,
            TokenKind::Lt => Op::Lt,
            TokenKind::Le => Op::Le,
            TokenKind::Gt => Op::Gt,
            TokenKind::Ge => Op::Ge,
            TokenKind::Like => Op::Like,
            TokenKind::Sounds => Op::Sounds,
            TokenKind::Fuzzy => Op::Fuzzy,
            TokenKind::OneOf => Op::OneOf,
            TokenKind::Between => Op::Between,
            _ => return Err(()),
        })
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum ErrorKind {
    /// A description of what was expected instead.
    Expected(&'static str),
    /// An identifier at the position of an operator, which is not registered as custom operator.
    UnknownOp,
    InvalidNumber,
    /// The input is not a valid token, e.g. an unknown character or a text without closing quote.
    Lexer(TokenError),
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct ParseError {
    /// Byte position in the input, where the error starts.
    pub pos: usize,
    /// Byte position in the input, where the error ends (exclusive).
    pub end: usize,
    /// The token at the position, `None` at the end of the input or for an invalid token.
    pub found: Option<TokenKind>,
    pub kind: ErrorKind,
    /// A copy of the input, to show the position of the error. It is only created in the
    /// case of an error and it is empty, if the error was not created by [`parse`].
    input: Box<str>,
}

impl ParseError {
    /// The input of the parser, which leads to this error.
    pub fn input(&self) -> &str {
        &self.input
    }

    #[cold]
    #[inline(never)]
    fn with_input(mut self, input: &str) -> Self {
        self.input = input.into();
        self
    }

    /// Writes the line of the input with the error and marks the position:
    ///
    /// ```text
    ///   x = 1 and y ! 2
    ///               ^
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
            ErrorKind::Lexer(err) => write!(fm, "{err} at position {pos}"),
        }?;

        if self.input.is_empty() {
            return Ok(());
        }

        self.fmt_marker(fm)
    }
}

impl std::error::Error for ParseError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match &self.kind {
            ErrorKind::Lexer(err) => Some(err),
            _ => None,
        }
    }
}

pub type Result<T> = std::result::Result<T, ParseError>;

/// Parses the query into an [`Ast`].
///
/// # Panics
///
/// Panics, if the input is longer than [`MAX_INPUT_LEN`](super::lexer::MAX_INPUT_LEN) bytes: the positions in the input
/// and the nodes of the [`Ast`] are counted with `u16`. An input of this size is not a query
/// of a user, so the caller is responsible for the limit, if the input is not trusted.
///
/// The nesting of `(` and `not` is not limited and it is parsed with recursion: an input,
/// which is nested very deep (like `((((...`), overflows the stack. That is not a panic,
/// it aborts the process. With a stack of 2 MiB (the default of a thread) the limit is
/// about 1 700 levels in a release build and about 450 levels in a debug build.
pub fn parse(input: &str) -> Result<Ast<'_>> {
    // the copy of the input for the error is only created in the case of an error
    parse_inner(input, &[]).map_err(|err| err.with_input(input))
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
/// Panics, if the input is longer than [`MAX_INPUT_LEN`](super::lexer::MAX_INPUT_LEN) bytes: the positions in the input
/// and the nodes of the [`Ast`] are counted with `u16`. An input of this size is not a query
/// of a user, so the caller is responsible for the limit, if the input is not trusted.
///
/// The nesting of `(` and `not` is not limited and it is parsed with recursion: an input,
/// which is nested very deep (like `((((...`), overflows the stack. That is not a panic,
/// it aborts the process. With a stack of 2 MiB (the default of a thread) the limit is
/// about 1 700 levels in a release build and about 450 levels in a debug build.
pub fn parse_with_custom_ops<'a>(
    input: &'a str,
    custom_ops: &'a [&'static str],
) -> Result<Ast<'a>> {
    // the copy of the input for the error is only created in the case of an error
    parse_inner(input, custom_ops).map_err(|err| err.with_input(input))
}

#[inline(always)]
fn parse_inner<'a>(input: &'a str, custom_ops: &'a [&'static str]) -> Result<Ast<'a>> {
    let mut parser = Parser::new(input, custom_ops)?;
    // starts with expr: or
    parser.parse_expr()?;

    if parser.current_token.is_some() {
        // for example x = 1 y = 2 -> expect an and after x = 1
        return Err(parser.create_parseerror(ErrorKind::Expected(
            "'and', 'or', 'xor' or the end of the input",
        )));
    }

    Ok(Ast {
        nodes: parser.nodes,
        values: parser.values,
    })
}

struct Parser<'a> {
    input: &'a str,
    custom_ops: &'a [&'static str],
    lexer: Lexer<'a>,
    /// The current token (one token lookahead), `None` at the end of the input.
    current_token: Option<Token>,

    /// In postorder: a node is pushed, when all its children are pushed.
    nodes: Vec<Node<'a>>,
    /// Only the values of `oneof` and `between`.
    values: Vec<Value<'a>>,
}

impl<'a> Parser<'a> {
    fn new(input: &'a str, custom_ops: &'a [&'static str]) -> Result<Self> {
        let mut parser = Self {
            input,
            custom_ops,
            // PANICS for an input, which is longer than `MAX_INPUT_LEN`
            lexer: Lexer::new(input),
            current_token: None,
            nodes: Vec::with_capacity(estimate_capacity(input)),
            // the most queries have no `oneof` and no `between`
            values: Vec::new(),
        };

        // read the first token
        parser.next_token()?;
        Ok(parser)
    }

    #[inline(always)]
    fn next_token(&mut self) -> Result<()> {
        let tok = self.lexer.next_token();
        match tok.kind() {
            TokenKind::Eof => self.current_token = None,
            TokenKind::Error(error) => return Err(Self::create_lexererror(tok, error)),
            _ => self.current_token = Some(tok),
        }
        Ok(())
    }

    /// expr := xor ( "or" xor )*
    fn parse_expr(&mut self) -> Result<()> {
        let start = self.nodes.len();

        // the rule: AND before XOR before OR
        self.parse_xor()?;
        if self.get_tokenkind() != Some(TokenKind::Or) {
            return Ok(());
        }

        // the chain `a or b or c` is one node: its children are all nodes since `start`
        let mut len = 1;
        while self.get_tokenkind() == Some(TokenKind::Or) {
            self.next_token()?;
            self.parse_xor()?;
            len += 1;
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::Or { len, size });
        Ok(())
    }

    /// xor := and ( "xor" and )*
    fn parse_xor(&mut self) -> Result<()> {
        let start = self.nodes.len();

        self.parse_and()?;
        if self.get_tokenkind() != Some(TokenKind::Xor) {
            return Ok(());
        }

        // the chain `a xor b xor c` is one node: an odd number of the children must match
        let mut len = 1;
        while self.get_tokenkind() == Some(TokenKind::Xor) {
            self.next_token()?;
            self.parse_and()?;
            len += 1;
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::Xor { len, size });
        Ok(())
    }

    /// and := unary ( "and" unary )*
    fn parse_and(&mut self) -> Result<()> {
        let start = self.nodes.len();

        self.parse_unary()?;
        if self.get_tokenkind() != Some(TokenKind::And) {
            return Ok(());
        }

        let mut len = 1;
        while self.get_tokenkind() == Some(TokenKind::And) {
            self.next_token()?;
            self.parse_unary()?;
            len += 1;
        }

        let size = (self.nodes.len() - start) as u16;
        self.nodes.push(Node::And { len, size });
        Ok(())
    }

    /// unary := "not" unary | "(" expr ")" | predicate
    // unary means: one symbol: ! (not) or (
    fn parse_unary(&mut self) -> Result<()> {
        match self.get_tokenkind() {
            Some(TokenKind::Not) => {
                self.next_token()?;
                self.parse_unary()?;
                // the child is the node before
                self.nodes.push(Node::Not);
                Ok(())
            }
            Some(TokenKind::LParen) => {
                self.next_token()?;
                self.parse_expr()?;
                self.check_tokenkind(TokenKind::RParen, "')'")?;
                // the parentheses are not a node
                Ok(())
            }
            _ => self.parse_predicate(),
        }
    }

    /// predicate := IDENT? op value
    ///            | IDENT? "=" | ">" | ... value
    ///            | IDENT? "between" value "and" value
    ///            | IDENT? "oneof" "(" value ( "," value )* ")"
    fn parse_predicate(&mut self) -> Result<()> {
        let mut path = None;
        let op;

        // split into optional path and operation: name =
        match self.current_token {
            // this Ident is the path
            Some(tok) if tok.kind() == TokenKind::Ident => {
                let ident = self.get_tokentext(tok);
                self.next_token()?;

                match self.current_token {
                    // this Ident is the custom operatoin, for example: 'starts_with'
                    Some(tok) if tok.kind() == TokenKind::Ident => {
                        let Some(custom) = self.custom_op(self.get_tokentext(tok)) else {
                            return Err(self.create_parseerror(ErrorKind::UnknownOp));
                        };
                        path = Some(ident);
                        op = custom;
                        self.next_token()?;
                    }

                    // the builtin operation: =,>,<
                    _ => {
                        if let Some(builtin) =
                            self.get_tokenkind().and_then(|tk| tk.try_into().ok())
                        {
                            // name = ...
                            path = Some(ident);
                            op = builtin;
                            self.next_token()?;
                        } else if let Some(custom) = self.custom_op(ident) {
                            // starts_with ... (without path, the current token is already the value)
                            op = custom;
                        } else {
                            return Err(self.create_parseerror(ErrorKind::Expected("an operator")));
                        }
                    }
                }
            }

            // NO Ident found -> no path is defined
            _ => {
                // map the current tokenkind to the Op, if exist (builtin)
                let Some(builtin) = self.get_tokenkind().and_then(|tk| tk.try_into().ok()) else {
                    return Err(self.create_parseerror(ErrorKind::Expected(
                        "a path, an operator, 'not' or '('",
                    )));
                };
                op = builtin;
                self.next_token()?;
            }
        }

        // parse the different values
        let values = match op {
            Op::Between | Op::OneOf => self.parse_values(op)?,
            _ => Values::One(self.parse_value()?),
        };

        self.nodes
            .push(Node::Predicate(Predicate { path, op, values }));
        Ok(())
    }

    /// The values of the operators with more than one value:
    ///
    /// between := value "and" value
    /// in      := "(" value ( "," value )* ")"
    ///
    /// The most predicates have one value, so this is not a part of [`Self::parse_predicate`].
    #[inline(never)]
    fn parse_values(&mut self, op: Op) -> Result<Values<'a>> {
        if self.values.capacity() == 0 {
            // the first list of values
            self.values.reserve_exact(estimate_capacity(self.input));
        }
        let pos = self.values.len() as u16;

        if op == Op::Between {
            let lower = self.parse_value()?;
            self.values.push(lower);
            self.check_tokenkind(TokenKind::And, "'and'")?;
            let upper = self.parse_value()?;
            self.values.push(upper);
        } else {
            self.check_tokenkind(TokenKind::LParen, "'('")?;
            loop {
                let value = self.parse_value()?;
                self.values.push(value);
                if self.get_tokenkind() != Some(TokenKind::Comma) {
                    break;
                }
                self.next_token()?;
            }
            self.check_tokenkind(TokenKind::RParen, "',' or ')'")?;
        }

        let len = self.values.len() as u16 - pos;
        Ok(Values::Many { pos, len })
    }

    /// value := BOOL | INT | FLOAT | TEXT
    #[inline(always)]
    fn parse_value(&mut self) -> Result<Value<'a>> {
        let Some(tok) = self.current_token else {
            return Err(self.create_parseerror(ErrorKind::Expected("a value")));
        };

        let value = match tok.kind() {
            // the lexer accepts only `true` or `false` (in any case), so the first byte is enough
            TokenKind::Bool => Value::Bool(self.input.as_bytes()[tok.start()] | 0x20 == b't'),
            TokenKind::Int => match self.get_tokentext(tok).parse() {
                Ok(i) => Value::Int(i),
                // out of range
                Err(_) => return Err(self.create_parseerror(ErrorKind::InvalidNumber)),
            },
            TokenKind::Float => match self.get_tokentext(tok).parse() {
                Ok(f) => Value::Float(f),
                Err(_) => return Err(self.create_parseerror(ErrorKind::InvalidNumber)),
            },
            TokenKind::Text => Value::Text(self.get_tokentext(tok)),
            _ => return Err(self.create_parseerror(ErrorKind::Expected("a value"))),
        };
        self.next_token()?;
        Ok(value)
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

    #[inline(always)]
    fn check_tokenkind(&mut self, kind: TokenKind, expected: &'static str) -> Result<()> {
        if self.get_tokenkind() != Some(kind) {
            return Err(self.create_parseerror(ErrorKind::Expected(expected)));
        }
        self.next_token()
    }

    /// The kind of the current token, `None` at the end of the input.
    #[inline(always)]
    fn get_tokenkind(&self) -> Option<TokenKind> {
        self.current_token.map(|tok| tok.kind())
    }

    /// The text of the token.
    #[inline(always)]
    fn get_tokentext(&self, tok: Token) -> &'a str {
        // The token borders are always next to an ASCII byte, so this never panics.
        // The check for the char boundary is much cheaper than a UTF-8 validation.
        &self.input[tok.start()..tok.end()]
    }

    #[cold]
    #[inline(never)]
    fn create_parseerror(&self, kind: ErrorKind) -> ParseError {
        // at the end of the input, the error is behind the last character
        let (pos, end) = self
            .current_token
            .map_or((self.input.len(), self.input.len()), |tok| {
                (tok.start(), tok.end())
            });
        ParseError {
            pos,
            end,
            found: self.get_tokenkind(),
            kind,
            input: Box::default(),
        }
    }

    /// The error for an invalid token of the lexer: the marker shows the token.
    #[cold]
    #[inline(never)]
    fn create_lexererror(tok: Token, error: TokenError) -> ParseError {
        ParseError {
            pos: tok.start(),
            end: tok.end(),
            found: None,
            kind: ErrorKind::Lexer(error),
            input: Box::default(),
        }
    }
}

/// The estimated number of nodes (and so of values of `oneof` / `between`) of the input.
///
/// A predicate with its logical operator (`a = 1 and `) needs seldom less than 8 bytes.
/// So a list is allocated once, in the right size, and almost never grows.
#[inline(always)]
fn estimate_capacity(input: &str) -> usize {
    input.len() / 8 + 1
}

#[cfg(test)]
mod test {
    use crate::ng::parser::lexer::{TokenError, MAX_INPUT_LEN};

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

    #[test_case(""                 => (0,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x"                => (1,  None,                    Expected("an operator")))]
    #[test_case("x 1"              => (2,  Some(TokenKind::Int),    Expected("an operator")))]
    #[test_case("x ="              => (3,  None,                    Expected("a value")))]
    #[test_case("x = y"            => (4,  Some(TokenKind::Ident), Expected("a value")))]
    #[test_case("x = 1 y = 2"      => (6,  Some(TokenKind::Ident), Expected("'and', 'or', 'xor' or the end of the input")))]
    #[test_case("x = 1 and"        => (9,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x = 1 xor"        => (9,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("xor = 1"          => (0,  Some(TokenKind::Xor),    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x = 1 xor xor"    => (10, Some(TokenKind::Xor),    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("(x = 1"           => (6,  None,                    Expected("')'")))]
    #[test_case("x = 1)"           => (5,  Some(TokenKind::RParen), Expected("'and', 'or', 'xor' or the end of the input")))]
    #[test_case("x between 1 or 2" => (12, Some(TokenKind::Or),     Expected("'and'")))]
    #[test_case("x oneof 1"           => (8,  Some(TokenKind::Int),    Expected("'('")))]
    #[test_case("x oneof ()"          => (9,  Some(TokenKind::RParen), Expected("a value")))]
    #[test_case("x oneof (1 2)"       => (11,  Some(TokenKind::Int),    Expected("',' or ')'")))]
    #[test_case("x oneof (1,)"        => (11,  Some(TokenKind::RParen), Expected("a value")))]
    #[test_case("x = 99999999999999999999" => (4, Some(TokenKind::Int), InvalidNumber))]
    fn parse_err(input: &str) -> (usize, Option<TokenKind>, ErrorKind) {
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

    #[test_case("name ends_with 'P'"   => (5,  Some(TokenKind::Ident), UnknownOp))]
    #[test_case("ends_with 'P'"        => (11, Some(TokenKind::Text),   Expected("an operator")))]
    #[test_case("name starts_with"     => (16, None,                    Expected("a value")))]
    #[test_case("starts_with"          => (11, None,                    Expected("a value")))]
    #[test_case("name starts_with x"   => (17, Some(TokenKind::Ident), Expected("a value")))]
    #[test_case("a b c 1"              => (2,  Some(TokenKind::Ident), UnknownOp))]
    fn parse_custom_err(input: &str) -> (usize, Option<TokenKind>, ErrorKind) {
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

    // invalid tokens are reported by the lexer: the position is the invalid byte
    #[test_case("x = 1 #"  => (6, 7, TokenError::UnexpectedChar))]
    #[test_case("#"        => (0, 1, TokenError::UnexpectedChar))]
    #[test_case("x = -"    => (5, 6, TokenError::MinusWithoutDigit))]
    #[test_case("x ! 1"    => (3, 4, TokenError::BangWithoutEqual))]
    #[test_case("x = 'abc" => (7, 8, TokenError::MissingClosingQuote(b'\'')))]
    #[test_case("x = \"abc" => (7, 8, TokenError::MissingClosingQuote(b'"')))]
    #[test_case("x oneof (1, 'a)" => (14, 15, TokenError::MissingClosingQuote(b'\'')))]
    fn parse_lexer_err(input: &str) -> (usize, usize, TokenError) {
        let err = parse(input).unwrap_err();
        assert_eq!(err.found, None);
        let ErrorKind::Lexer(token_err) = err.kind else {
            panic!("expected a lexer error, got: {:?}", err.kind);
        };
        (err.pos, err.end, token_err)
    }

    #[test]
    fn err_source() {
        use std::error::Error;

        // the error of the lexer is the source of the parse error
        let err = parse("x = 1 #").unwrap_err();
        assert_eq!(err.kind, ErrorKind::Lexer(TokenError::UnexpectedChar));
        assert_eq!(err.source().unwrap().to_string(), "unexpected character");
        // other errors have no source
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
        // errors of the lexer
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
        // the position of the lexer is inside of a character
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
            kind: ErrorKind::Lexer(TokenError::UnexpectedChar),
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
            (
                MAX_INPUT_LEN,
                MAX_INPUT_LEN + 1,
                ErrorKind::Lexer(TokenError::BangWithoutEqual)
            )
        );
    }

    #[test]
    #[should_panic(expected = "the input is too long: 65535 bytes, the maximum is 65534 bytes")]
    fn too_long() {
        // one byte more than the longest input
        let input = format!("x = 1{}", " ".repeat(MAX_INPUT_LEN - 4));
        let _ = parse(&input);
    }

    /// Long chains, also nested: the order of the children must be the same as in the query.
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
