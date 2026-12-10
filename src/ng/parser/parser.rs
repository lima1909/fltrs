//! Parser for the filter query.
//!
//! Grammar (lowest precedence first):
//!
//! ```text
//! expr      := and ( "or" and )*
//! and       := unary ( "and" unary )*
//! unary     := "not" unary | "(" expr ")" | predicate
//! predicate := CUSTOM? op value
//!            | CUSTOM? "between" value "and" value
//!            | CUSTOM? "in" "(" value ( "," value )* ")"
//! op        := "=" | "!=" | "<" | "<=" | ">" | ">=" | "like" | "sounds" | "fuzzy" | custom
//! custom    := CUSTOM, which is registered as custom operator, see [`parse_with`]
//! value     := BOOL | INT | FLOAT | TEXT
//! ```
//!
//! Why it is fast:
//! - The AST is flat: all nodes are in one `Vec`, all values in a second one.
//!   A node refers to its children by index, so there is no `Box` per node.
//! - Nothing is copied: paths and texts are slices of the input.
//! - One token lookahead, no backtracking: every token is lexed exactly once.
//! - The error path is marked as cold.

use super::lexer::{Lexer, LexerError, LexerErrorKind, Token, TokenKind};
use std::fmt;

/// Max nesting of `(` and `not`, protects the stack against inputs like `((((((...`.
const MAX_DEPTH: u32 = 128;

/// Index of a [`Node`] in the [`Ast`].
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub struct NodeId(u32);

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum Op {
    Eq,
    Neq,
    Lt,
    Le,
    Gt,
    Ge,
    Like,
    Sounds,
    Fuzzy,
    /// has one or more values: `in (1, 2, 3)`
    In,
    /// has exactly two values: `between 1 and 5`
    Between,
    /// An operator registered with [`parse_with`]: `name starts_with "P"`.
    /// It is the registered name, not the spelling in the query.
    Custom(&'static str),
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Value<'a> {
    Bool(bool),
    Int(i64),
    Float(f64),
    Text(&'a str),
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Node<'a> {
    And(NodeId, NodeId),
    Or(NodeId, NodeId),
    Not(NodeId),
    Pred {
        /// `None` means the item itself: `> 5`
        path: Option<&'a str>,
        // like: `=`, `>`, `<`, ...
        op: Op,
        /// Position of the first value in [`Ast::values`].
        first: u32,
        /// Number of the values: `in`: 1.., `between`: 2, otherwise 1
        len: u32,
    },
}

/// The result of [`parse`]: a flat tree.
#[derive(Debug, PartialEq, Clone)]
pub struct Ast<'a> {
    nodes: Vec<Node<'a>>,
    values: Vec<Value<'a>>,
    root: NodeId,
}

impl<'a> Ast<'a> {
    #[inline]
    pub fn root(&self) -> NodeId {
        self.root
    }

    #[inline]
    pub fn node(&self, id: NodeId) -> &Node<'a> {
        &self.nodes[id.0 as usize]
    }

    /// The values of a [`Node::Pred`].
    #[inline]
    pub fn values(&self, first: u32, len: u32) -> &[Value<'a>] {
        &self.values[first as usize..(first + len) as usize]
    }
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum ErrorKind {
    /// A description of what was expected instead.
    Expected(&'static str),
    /// An identifier at the position of an operator, which is not registered as custom operator.
    UnknownOp,
    InvalidNumber,
    TooDeep,
    /// The input is not a valid token, e.g. an unknown character or a text without closing quote.
    Lexer(LexerError),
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
    // TODO: is &'a str possible and faster?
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
            ErrorKind::TooDeep => write!(fm, "nesting is too deep at position {pos}"),
            ErrorKind::Lexer(err) => err.fmt(fm),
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

impl From<LexerError> for ParseError {
    #[cold]
    #[inline(never)]
    fn from(err: LexerError) -> Self {
        Self {
            pos: err.pos,
            // the lexer reports only one position: the marker shows this character
            end: err.pos + 1,
            found: None,
            kind: ErrorKind::Lexer(err),
            input: Box::default(),
        }
    }
}

pub type Result<T> = std::result::Result<T, ParseError>;

/// Parses the query into an [`Ast`].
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
/// expected a value, found 'custom' at position 12
///   x = 1 and y = z
///                 ^
/// ```
pub fn parse_with_custom_ops<'a>(input: &'a str, custom_ops: &[&'static str]) -> Result<Ast<'a>> {
    // the copy of the input for the error is only created in the case of an error
    parse_inner(input, custom_ops).map_err(|err| err.with_input(input))
}

#[inline(always)]
fn parse_inner<'a>(input: &'a str, custom_ops: &[&'static str]) -> Result<Ast<'a>> {
    let mut parser = Parser::new(input, custom_ops)?;
    // starts with expr
    let root = parser.or()?;

    if parser.current_token.is_some() {
        return Err(
            parser.create_parseerror(ErrorKind::Expected("'and', 'or' or the end of the input"))
        );
    }

    Ok(Ast {
        nodes: parser.nodes,
        values: parser.values,
        root,
    })
}

struct Parser<'a, 'c> {
    input: &'a str,
    custom_ops: &'c [&'static str],

    lexer: Lexer<'a>,
    /// The current token (one token lookahead), `None` at the end of the input.
    current_token: Option<Token>,

    // TODO: use AST instead?
    nodes: Vec<Node<'a>>,
    values: Vec<Value<'a>>,
    depth: u32,
}

impl<'a, 'c> Parser<'a, 'c> {
    fn new(input: &'a str, custom_ops: &'c [&'static str]) -> Result<Self> {
        let mut parser = Self {
            input,
            custom_ops,
            lexer: Lexer::new(input),
            current_token: None,
            // enough for the most queries without growing
            // TODO: is smaller faster? maybe 10?
            nodes: Vec::with_capacity(16),
            values: Vec::with_capacity(16),
            depth: 0,
        };
        // read the first token
        // TODO: handle Error? or Eof?
        parser.next_token()?;
        Ok(parser)
    }

    #[inline(always)]
    fn next_token(&mut self) -> Result<()> {
        match self.lexer.next_token() {
            Ok(tok) => self.current_token = Some(tok),
            Err(err) => {
                // the end of the input is not an error for the parser
                if !matches!(err.kind, LexerErrorKind::Eof) {
                    return Err(err.into());
                }
                self.current_token = None;
            }
        }
        Ok(())
    }

    /// expr := and ( "or" and )*
    fn or(&mut self) -> Result<NodeId> {
        // the rule: AND before OR
        let mut left = self.and()?;
        while self.tokenkind() == Some(TokenKind::Or) {
            self.next_token()?;
            let right = self.and()?;
            left = self.push(Node::Or(left, right));
        }
        Ok(left)
    }

    /// and := unary ( "and" unary )*
    fn and(&mut self) -> Result<NodeId> {
        let mut left = self.unary()?;
        while self.tokenkind() == Some(TokenKind::And) {
            self.next_token()?;
            let right = self.unary()?;
            left = self.push(Node::And(left, right));
        }
        Ok(left)
    }

    /// unary := "not" unary | "(" expr ")" | predicate
    fn unary(&mut self) -> Result<NodeId> {
        match self.tokenkind() {
            Some(TokenKind::Not) => {
                self.check_depth()?;
                self.next_token()?;
                let node = self.unary()?;
                self.depth -= 1;
                Ok(self.push(Node::Not(node)))
            }
            Some(TokenKind::LParen) => {
                self.check_depth()?;
                self.next_token()?;
                let node = self.or()?;
                self.check_tokekind(TokenKind::RParen, "')'")?;
                self.depth -= 1;
                Ok(node)
            }
            _ => self.predicate(),
        }
    }

    /// predicate := CUSTOM? op value
    ///            | CUSTOM? "between" value "and" value
    ///            | CUSTOM? "in" "(" value ( "," value )* ")"
    fn predicate(&mut self) -> Result<NodeId> {
        let mut path = None;
        let op;

        match self.current_token {
            Some(tok) if tok.kind == TokenKind::Custom => {
                let ident = self.tokentext(tok);
                self.next_token()?;

                match self.current_token {
                    // name starts_with ...
                    Some(tok) if tok.kind == TokenKind::Custom => {
                        let Some(custom) = self.custom_op(self.tokentext(tok)) else {
                            return Err(self.create_parseerror(ErrorKind::UnknownOp));
                        };
                        path = Some(ident);
                        op = custom;
                        self.next_token()?;
                    }
                    _ => {
                        if let Some(builtin) = self.tokenkind().and_then(builtin_op) {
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
            _ => {
                let Some(builtin) = self.tokenkind().and_then(builtin_op) else {
                    return Err(self.create_parseerror(ErrorKind::Expected(
                        "a path, an operator, 'not' or '('",
                    )));
                };
                op = builtin;
                self.next_token()?;
            }
        }

        let first = self.values.len() as u32;
        match op {
            Op::Between => {
                self.value()?;
                self.check_tokekind(TokenKind::And, "'and'")?;
                self.value()?;
            }
            Op::In => {
                self.check_tokekind(TokenKind::LParen, "'('")?;
                self.value()?;
                while self.tokenkind() == Some(TokenKind::Comma) {
                    self.next_token()?;
                    self.value()?;
                }
                self.check_tokekind(TokenKind::RParen, "',' or ')'")?;
            }
            _ => self.value()?,
        }
        let len = self.values.len() as u32 - first;

        Ok(self.push(Node::Pred {
            path,
            op,
            first,
            len,
        }))
    }

    /// value := BOOL | INT | FLOAT | TEXT
    #[inline(always)]
    fn value(&mut self) -> Result<()> {
        let Some(tok) = self.current_token else {
            return Err(self.create_parseerror(ErrorKind::Expected("a value")));
        };

        let value = match tok.kind {
            // the lexer accepts only `true` or `false` (in any case), so the first byte is enough
            TokenKind::Bool => Value::Bool(self.input.as_bytes()[tok.start] | 0x20 == b't'),
            TokenKind::Int => match self.tokentext(tok).parse() {
                Ok(i) => Value::Int(i),
                // out of range
                Err(_) => return Err(self.create_parseerror(ErrorKind::InvalidNumber)),
            },
            TokenKind::Float => match self.tokentext(tok).parse() {
                Ok(f) => Value::Float(f),
                Err(_) => return Err(self.create_parseerror(ErrorKind::InvalidNumber)),
            },
            TokenKind::Text => Value::Text(self.tokentext(tok)),
            _ => return Err(self.create_parseerror(ErrorKind::Expected("a value"))),
        };
        self.values.push(value);
        self.next_token()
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

    /// The kind of the current token, `None` at the end of the input.
    #[inline(always)]
    fn tokenkind(&self) -> Option<TokenKind> {
        self.current_token.map(|tok| tok.kind)
    }

    /// The text of the token.
    #[inline(always)]
    fn tokentext(&self, tok: Token) -> &'a str {
        // The token borders are always next to an ASCII byte, so this never panics.
        // The check for the char boundary is much cheaper than a UTF-8 validation.
        &self.input[tok.start..tok.end]
    }

    #[inline(always)]
    fn push(&mut self, node: Node<'a>) -> NodeId {
        let id = NodeId(self.nodes.len() as u32);
        self.nodes.push(node);
        id
    }

    #[cold]
    #[inline(never)]
    fn create_parseerror(&self, kind: ErrorKind) -> ParseError {
        // at the end of the input, the error is behind the last character
        let (pos, end) = self
            .current_token
            .map_or((self.input.len(), self.input.len()), |tok| {
                (tok.start, tok.end)
            });
        ParseError {
            pos,
            end,
            found: self.tokenkind(),
            kind,
            input: Box::default(),
        }
    }

    #[inline(always)]
    fn check_tokekind(&mut self, kind: TokenKind, what: &'static str) -> Result<()> {
        if self.tokenkind() != Some(kind) {
            return Err(self.create_parseerror(ErrorKind::Expected(what)));
        }
        self.next_token()
    }

    #[inline(always)]
    fn check_depth(&mut self) -> Result<()> {
        self.depth += 1;
        if self.depth > MAX_DEPTH {
            return Err(self.create_parseerror(ErrorKind::TooDeep));
        }
        Ok(())
    }
}

#[inline(always)]
fn builtin_op(kind: TokenKind) -> Option<Op> {
    Some(match kind {
        TokenKind::Eq => Op::Eq,
        TokenKind::Neq => Op::Neq,
        TokenKind::Lt => Op::Lt,
        TokenKind::Le => Op::Le,
        TokenKind::Gt => Op::Gt,
        TokenKind::Ge => Op::Ge,
        TokenKind::Like => Op::Like,
        TokenKind::Sounds => Op::Sounds,
        TokenKind::Fuzzy => Op::Fuzzy,
        TokenKind::In => Op::In,
        TokenKind::Between => Op::Between,
        _ => return None,
    })
}

#[cfg(test)]
mod test {
    use crate::ng::parser::lexer::{self, LexerErrorKind};

    use super::*;
    use test_case::test_case;

    /// Renders the tree as S-expression: `(and (= x 1) (not (> 2)))`
    fn render(ast: &Ast, id: NodeId, out: &mut String) {
        use std::fmt::Write;

        match *ast.node(id) {
            Node::And(l, r) | Node::Or(l, r) => {
                out.push_str(if matches!(ast.node(id), Node::And(..)) {
                    "(and "
                } else {
                    "(or "
                });
                render(ast, l, out);
                out.push(' ');
                render(ast, r, out);
                out.push(')');
            }
            Node::Not(n) => {
                out.push_str("(not ");
                render(ast, n, out);
                out.push(')');
            }
            Node::Pred {
                path,
                op,
                first,
                len,
            } => {
                let op = match op {
                    Op::Eq => "=",
                    Op::Neq => "!=",
                    Op::Lt => "<",
                    Op::Le => "<=",
                    Op::Gt => ">",
                    Op::Ge => ">=",
                    Op::Like => "like",
                    Op::Sounds => "sounds",
                    Op::Fuzzy => "fuzzy",
                    Op::In => "in",
                    Op::Between => "between",
                    Op::Custom(name) => name,
                };
                write!(out, "({op}").unwrap();
                if let Some(path) = path {
                    write!(out, " {path}").unwrap();
                }
                for v in ast.values(first, len) {
                    match v {
                        Value::Bool(b) => write!(out, " {b}").unwrap(),
                        Value::Int(i) => write!(out, " {i}").unwrap(),
                        Value::Float(f) => write!(out, " {f:?}").unwrap(),
                        Value::Text(t) => write!(out, " '{t}'").unwrap(),
                    }
                }
                out.push(')');
            }
        }
    }

    // predicates
    #[test_case("x = 1"                  => "(= x 1)")]
    #[test_case("= 1"                    => "(= 1)")]
    #[test_case(" x!=-1 "                => "(!= x -1)")]
    #[test_case("x < 1.5"                => "(< x 1.5)")]
    #[test_case("x <= -0.25"             => "(<= x -0.25)")]
    #[test_case("x > 1"                  => "(> x 1)")]
    #[test_case("x >= 1"                 => "(>= x 1)")]
    #[test_case("ok = TRUE"              => "(= ok true)")]
    #[test_case("ok = False"             => "(= ok false)")]
    #[test_case(r#"name = "Paul""#       => "(= name 'Paul')")]
    #[test_case("name like 'P*'"         => "(like name 'P*')")]
    #[test_case("name sounds 'Meier'"    => "(sounds name 'Meier')")]
    #[test_case("name fuzzy 'Maier'"     => "(fuzzy name 'Maier')")]
    #[test_case(r#"name = "äö€""#        => "(= name 'äö€')")]
    #[test_case("x between 1 and 5"      => "(between x 1 5)")]
    #[test_case("between 'a' and 'f'"    => "(between 'a' 'f')")]
    #[test_case("x in (1)"               => "(in x 1)")]
    #[test_case("x in (1, 2,3)"          => "(in x 1 2 3)")]
    #[test_case("in ('a', 'b')"          => "(in 'a' 'b')")]
    // logic and precedence
    #[test_case("a = 1 and b = 2"            => "(and (= a 1) (= b 2))")]
    #[test_case("a = 1 or b = 2"             => "(or (= a 1) (= b 2))")]
    #[test_case("a = 1 or b = 2 and c = 3"   => "(or (= a 1) (and (= b 2) (= c 3)))")]
    #[test_case("a = 1 and b = 2 or c = 3"   => "(or (and (= a 1) (= b 2)) (= c 3))")]
    #[test_case("(a = 1 or b = 2) and c = 3" => "(and (or (= a 1) (= b 2)) (= c 3))")]
    #[test_case("a = 1 and b = 2 and c = 3"  => "(and (and (= a 1) (= b 2)) (= c 3))")]
    #[test_case("not a = 1"                  => "(not (= a 1))")]
    #[test_case("not a = 1 and b = 2"        => "(and (not (= a 1)) (= b 2))")]
    #[test_case("not (a = 1 and b = 2)"      => "(not (and (= a 1) (= b 2)))")]
    #[test_case("not not a = 1"              => "(not (not (= a 1)))")]
    #[test_case("((a = 1))"                  => "(= a 1)")]
    #[test_case("> 1 and < 5"                => "(and (> 1) (< 5))")]
    #[test_case("not( (= 1 or = 5) and > 1)" => "(not (and (or (= 1) (= 5)) (> 1)))")]
    #[test_case("x between 1 and 5 and y = 2" => "(and (between x 1 5) (= y 2))")]
    #[test_case("x in (1, 2) or y in (3)"    => "(or (in x 1 2) (in y 3))")]
    fn parse_ok(input: &str) -> String {
        let ast = parse(input).unwrap();
        let mut out = String::new();
        render(&ast, ast.root(), &mut out);
        out
    }

    const CUSTOM_OPS: &[&str] = &["starts_with", "len"];

    #[test_case("name starts_with 'P'"          => "(starts_with name 'P')")]
    #[test_case("starts_with 'P'"               => "(starts_with 'P')")]
    #[test_case("name STARTS_WITH 'P'"          => "(starts_with name 'P')")]
    #[test_case("name len 3"                    => "(len name 3)")]
    #[test_case("len 3 and starts_with 'P'"     => "(and (len 3) (starts_with 'P'))")]
    #[test_case("not (name len 3 or x = 1)"     => "(not (or (len name 3) (= x 1)))")]
    // a builtin operator wins: `len` is here the path
    #[test_case("len = 3"                       => "(= len 3)")]
    #[test_case("len > 3"                       => "(> len 3)")]
    #[test_case("len len 3"                     => "(len len 3)")]
    fn parse_custom_ok(input: &str) -> String {
        let ast = parse_with_custom_ops(input, CUSTOM_OPS).unwrap();
        let mut out = String::new();
        render(&ast, ast.root(), &mut out);
        out
    }

    use ErrorKind::*;

    #[test_case("name ends_with 'P'"   => (5,  Some(TokenKind::Custom), UnknownOp))]
    #[test_case("ends_with 'P'"        => (11, Some(TokenKind::Text),   Expected("an operator")))]
    #[test_case("name starts_with"     => (16, None,                    Expected("a value")))]
    #[test_case("starts_with"          => (11, None,                    Expected("a value")))]
    #[test_case("name starts_with x"   => (17, Some(TokenKind::Custom), Expected("a value")))]
    #[test_case("a b c 1"              => (2,  Some(TokenKind::Custom), UnknownOp))]
    fn parse_custom_err(input: &str) -> (usize, Option<TokenKind>, ErrorKind) {
        let err = parse_with_custom_ops(input, CUSTOM_OPS).unwrap_err();
        (err.pos, err.found, err.kind)
    }

    #[test]
    fn custom_op_is_the_registered_name() {
        let ast = parse_with_custom_ops("name Starts_With 'P'", CUSTOM_OPS).unwrap();
        let Node::Pred {
            op: Op::Custom(name),
            ..
        } = *ast.node(ast.root())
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

    #[test_case(""                 => (0,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x"                => (1,  None,                    Expected("an operator")))]
    #[test_case("x 1"              => (2,  Some(TokenKind::Int),    Expected("an operator")))]
    #[test_case("x ="              => (3,  None,                    Expected("a value")))]
    #[test_case("x = y"            => (4,  Some(TokenKind::Custom), Expected("a value")))]
    #[test_case("x = 1 y = 2"      => (6,  Some(TokenKind::Custom), Expected("'and', 'or' or the end of the input")))]
    #[test_case("x = 1 and"        => (9,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("(x = 1"           => (6,  None,                    Expected("')'")))]
    #[test_case("x = 1)"           => (5,  Some(TokenKind::RParen), Expected("'and', 'or' or the end of the input")))]
    #[test_case("x between 1 or 2" => (12, Some(TokenKind::Or),     Expected("'and'")))]
    #[test_case("x in 1"           => (5,  Some(TokenKind::Int),    Expected("'('")))]
    #[test_case("x in ()"          => (6,  Some(TokenKind::RParen), Expected("a value")))]
    #[test_case("x in (1 2)"       => (8,  Some(TokenKind::Int),    Expected("',' or ')'")))]
    #[test_case("x in (1,)"        => (8,  Some(TokenKind::RParen), Expected("a value")))]
    #[test_case("x = 99999999999999999999" => (4, Some(TokenKind::Int), InvalidNumber))]
    fn parse_err(input: &str) -> (usize, Option<TokenKind>, ErrorKind) {
        let err = parse(input).unwrap_err();
        (err.pos, err.found, err.kind)
    }

    // invalid tokens are reported by the lexer
    #[test_case("x = 1 #"  => (6, LexerErrorKind::WrongTokenKind{expected: TokenKind::Custom}, Some(b'#')))]
    #[test_case("#"        => (0, LexerErrorKind::WrongTokenKind{expected: TokenKind::Custom}, Some(b'#')))]
    #[test_case("x = -"    => (5, LexerErrorKind::WrongTokenKind{expected: TokenKind::Int}, None))]
    #[test_case("x ! 1"    => (3, LexerErrorKind::WrongTokenKind{expected: TokenKind::Eq}, Some(b' ')))]
    #[test_case("x = 'abc" => (7, LexerErrorKind::MissingClosingQuote(b'\''), Some(b'c')))]
    #[test_case("x in (1, 'a)" => (11, LexerErrorKind::MissingClosingQuote(b'\''), Some(b')')))]
    fn parse_lexer_err(input: &str) -> (usize, LexerErrorKind, Option<u8>) {
        let err = parse(input).unwrap_err();
        assert_eq!(err.found, None);
        let ErrorKind::Lexer(lexer_err) = err.kind else {
            panic!("expected a lexer error, got: {:?}", err.kind);
        };
        // the parser reports the same position as the lexer
        assert_eq!(err.pos, lexer_err.pos);
        (lexer_err.pos, lexer_err.kind, lexer_err.char)
    }

    #[test]
    fn err_from_lexer() {
        use std::error::Error;

        let mut lexer = lexer::Lexer::new("#");
        let lexer_err = lexer.next_token().unwrap_err();
        let err = ParseError::from(lexer_err);
        assert_eq!((err.pos, err.found), (0, None));
        assert_eq!(err.kind, ErrorKind::Lexer(lexer_err));
        // the lexer error is the source of the parse error
        assert_eq!(err.source().unwrap().to_string(), lexer_err.to_string());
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
                "expected a value, found 'custom' at position 17",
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
                "invalid char: '#' at position: 6, excepted token: custom",
                "  x = 1 # y",
                "        ^",
            ]
        );
        assert_eq!(
            err_lines("x = 'abc"),
            ["missing closing quote: '''", "  x = 'abc", "         ^"]
        );
    }

    #[test]
    fn err_marker_unicode() {
        // one marker per character, not per byte
        assert_eq!(
            err_lines("x = 'äö€' y"),
            [
                "expected 'and', 'or' or the end of the input, found 'custom' at position 14",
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
            ["missing closing quote: '''", "  x = 'ä", "       ^"]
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
                "invalid char: ' ' at position: 15, excepted token: =",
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
        let mut lexer = lexer::Lexer::new("#");
        let err = ParseError::from(lexer.next_token().unwrap_err());
        assert_eq!(err.input(), "");
        assert_eq!(err.to_string().lines().count(), 1);
        // also for an empty input, there is nothing to show
        assert_eq!(parse("").unwrap_err().to_string().lines().count(), 1);
    }

    #[test]
    fn too_deep() {
        let ok = format!("{}x = 1{}", "(".repeat(128), ")".repeat(128));
        assert!(parse(&ok).is_ok());

        let input = format!("{}x = 1{}", "(".repeat(129), ")".repeat(129));
        let err = parse(&input).unwrap_err();
        assert_eq!((err.pos, err.kind), (128, TooDeep));

        // must not overflow the stack
        let err = parse(&"not ".repeat(100_000)).unwrap_err();
        assert_eq!(err.kind, TooDeep);
    }

    #[test]
    fn flat_ast() {
        let ast = parse("a = 1 and b in (2, 3)").unwrap();
        // the children are before their parent, the root is the last node
        assert_eq!(ast.nodes.len(), 3);
        assert_eq!(ast.root(), NodeId(2));
        assert_eq!(ast.values, [Value::Int(1), Value::Int(2), Value::Int(3)]);
        assert_eq!(
            *ast.node(NodeId(1)),
            Node::Pred {
                path: Some("b"),
                op: Op::In,
                first: 1,
                len: 2
            }
        );
    }
}
