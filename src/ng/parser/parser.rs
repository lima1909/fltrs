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
//! - The AST is flat: all nodes are in one `Vec`, the children of `and` / `or` in a second one
//!   and all values in a third one. A node refers to its children by index, so there is
//!   no `Box` per node.
//! - Nothing is copied: paths and texts are slices of the input.
//! - One token lookahead, no backtracking: every token is lexed exactly once.
//! - The error path is marked as cold.
use super::lexer::{Lexer, Token, TokenError, TokenKind, MAX_INPUT_LEN};
use std::fmt;

#[repr(u8)]
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum Op {
    Eq = 0,
    Neq = 1,
    Lt = 2,
    Le = 3,
    Gt = 4,
    Ge = 5,
    /// has one or more values: `in (1, 2, 3)`
    In = 6,
    Like = 7,
    Fuzzy = 8,
    Sounds = 9,
    /// has exactly two values: `between 1 and 5`
    Between = 10,

    /// An operator registered with [`parse_with`]: `name starts_with "P"`.
    /// It is the registered name, not the spelling in the query.
    Custom(&'static str),
}

impl fmt::Display for Op {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Op::Eq => write!(fm, "="),
            Op::Neq => write!(fm, "!="),
            Op::Lt => write!(fm, "<"),
            Op::Le => write!(fm, "<="),
            Op::Gt => write!(fm, ">"),
            Op::Ge => write!(fm, ">="),
            Op::Like => write!(fm, "like"),
            Op::Sounds => write!(fm, "sounds"),
            Op::Fuzzy => write!(fm, "fuzzy"),
            Op::In => write!(fm, "in"),
            Op::Between => write!(fm, "between"),
            Op::Custom(name) => write!(fm, "{name}"),
        }
    }
}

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
            TokenKind::In => Op::In,
            TokenKind::Between => Op::Between,
            _ => return Err(()),
        })
    }
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Value<'a> {
    Bool(bool),
    Int(i64),
    Float(f64),
    Text(&'a str),
}

impl fmt::Display for Value<'_> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Bool(b) => write!(fm, "{b}"),
            Value::Int(i) => write!(fm, "{i}"),
            Value::Float(f) => write!(fm, "{f:?}"),
            Value::Text(t) => write!(fm, "'{t}'"),
        }
    }
}

/// One condition: `name = 'Paul'`, `age between 18 and 67` or `> 5`
#[derive(Debug, PartialEq, Clone, Copy)]
pub struct Predicate<'a> {
    /// `None` means the item itself: `> 5`
    pub path: Option<&'a str>,
    // like: `=`, `>`, `<`, ...
    pub op: Op,
    /// Position of the first value, see [`Ast::values`].
    pub val_pos: u32,
    /// Number of the values: `in`: 1.., `between`: 2, otherwise 1
    pub num_of_vals: u32,
}

impl Predicate<'_> {
    /// The positions of the values in the values of the [`Ast`].
    #[inline]
    pub(crate) fn values(&self) -> std::ops::Range<usize> {
        self.val_pos as usize..(self.val_pos + self.num_of_vals) as usize
    }
}

/// Index of a [`Node`] in the [`Ast`].
pub type NodeId = u32;

/// A node of the [`Ast`]. The parser and the optimizer use the same nodes,
/// so a query can be executed with or without the optimizer.
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Node<'a> {
    /// Matches every item. Only the optimizer creates it.
    True,
    /// Matches no item, like `a > 10 and a < 5`. Only the optimizer creates it.
    False,
    /// Two or more children, see [`Ast::children`].
    And {
        first: u32,
        len: u32,
    },
    /// Two or more children, see [`Ast::children`].
    Or {
        first: u32,
        len: u32,
    },
    Not(NodeId),
    Predicate(Predicate<'a>),
}

/// The result of [`parse`]: a flat tree.
#[derive(Debug, PartialEq, Clone)]
pub struct Ast<'a> {
    pub(crate) nodes: Vec<Node<'a>>,
    /// The children of all [`Node::And`] and [`Node::Or`].
    pub(crate) children: Vec<NodeId>,
    pub(crate) values: Vec<Value<'a>>,
    pub(crate) root: NodeId,
}

impl<'a> Ast<'a> {
    #[inline]
    pub fn root(&self) -> NodeId {
        self.root
    }

    #[inline]
    pub fn node(&self, id: NodeId) -> &Node<'a> {
        &self.nodes[id as usize]
    }

    /// The children of a [`Node::And`] or a [`Node::Or`].
    #[inline]
    pub fn children(&self, first: u32, len: u32) -> &[NodeId] {
        &self.children[first as usize..(first + len) as usize]
    }

    /// The values of a [`Node::Predicate`].
    #[inline]
    pub fn values(&self, predicate: &Predicate<'a>) -> &[Value<'a>] {
        &self.values[predicate.values()]
    }

    fn fmt_node(&self, id: NodeId, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self.node(id) {
            Node::True => fm.write_str("true"),
            Node::False => fm.write_str("false"),
            Node::And { first, len } => self.fmt_children("and", first, len, fm),
            Node::Or { first, len } => self.fmt_children("or", first, len, fm),
            Node::Not(child) => {
                fm.write_str("(not ")?;
                self.fmt_node(child, fm)?;
                fm.write_str(")")
            }
            Node::Predicate(predicate) => {
                if let Some(path) = predicate.path {
                    write!(fm, "{path} ")?;
                }
                write!(fm, "{}", predicate.op)?;
                for value in self.values(&predicate) {
                    write!(fm, " {value}")?;
                }
                Ok(())
            }
        }
    }

    fn fmt_children(
        &self,
        name: &str,
        first: u32,
        len: u32,
        fm: &mut fmt::Formatter<'_>,
    ) -> fmt::Result {
        write!(fm, "({name}")?;
        for child in self.children(first, len) {
            fm.write_str(" ")?;
            self.fmt_node(*child, fm)?;
        }
        fm.write_str(")")
    }
}

/// Shows the tree as S-expression: `(and a = 1 (or b > 2 (not c like 'x')))`.
impl fmt::Display for Ast<'_> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_node(self.root, fm)
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum ErrorKind {
    /// A description of what was expected instead.
    Expected(&'static str),
    /// An identifier at the position of an operator, which is not registered as custom operator.
    UnknownOp,
    InvalidNumber,
    TooDeep,
    /// The input is longer than [`MAX_INPUT_LEN`] bytes.
    TooLong,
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
    /// case of an error and it is empty, if the error was not created by [`parse`] or
    /// if the input is too long.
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
        // an input, which is too long, is not copied and not shown
        if self.kind != ErrorKind::TooLong {
            self.input = input.into();
        }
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
            ErrorKind::TooLong => write!(
                fm,
                "the input is too long: {len} bytes, the maximum is {MAX_INPUT_LEN} bytes",
                len = self.end
            ),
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
    let root = parser.parse_expr()?;

    if parser.current_token.is_some() {
        // for example x = 1 y = 2 -> expect an and after x = 1
        return Err(
            parser.create_parseerror(ErrorKind::Expected("'and', 'or' or the end of the input"))
        );
    }

    Ok(Ast {
        nodes: parser.nodes,
        children: parser.children,
        values: parser.values,
        root,
    })
}

/// Max nesting of `(` and `not`, protects the stack against inputs like `((((((...`.
const MAX_DEPTH: u32 = 128;

/// The children of one chain `a and b and c`. The most chains are short, so the
/// children are collected on the stack and the `scratch` is not allocated at all.
/// Only a longer chain moves its children, block by block, into the `scratch`.
struct Chain {
    buf: [NodeId; Chain::INLINE],
    len: usize,
    /// The children of this chain in the `scratch` start here.
    start: usize,
}

impl Chain {
    const INLINE: usize = 8;

    #[inline(always)]
    fn new(scratch: &[NodeId], first_child: NodeId) -> Self {
        let mut buf = [0; Self::INLINE];
        buf[0] = first_child;
        Self {
            buf,
            len: 1,
            start: scratch.len(),
        }
    }

    #[inline(always)]
    fn push(&mut self, scratch: &mut Vec<NodeId>, child: NodeId) {
        if self.len == Self::INLINE {
            // a nested chain is finished before, so the own children are at the end
            scratch.extend_from_slice(&self.buf);
            self.len = 0;
        }
        self.buf[self.len] = child;
        self.len += 1;
    }
}

struct Parser<'a> {
    input: &'a str,
    custom_ops: &'a [&'static str],
    lexer: Lexer<'a>,
    /// The current token (one token lookahead), `None` at the end of the input.
    current_token: Option<Token>,

    nodes: Vec<Node<'a>>,
    children: Vec<NodeId>,
    values: Vec<Value<'a>>,
    /// Stack of the children of long chains of `and` / `or`, see [`Chain`].
    /// A nested `and` / `or` is finished first, so the children can not be
    /// collected directly in `children`.
    scratch: Vec<NodeId>,

    depth: u32,
}

impl<'a> Parser<'a> {
    fn new(input: &'a str, custom_ops: &'a [&'static str]) -> Result<Self> {
        // the lexer panics for an input, which is too long
        if input.len() > MAX_INPUT_LEN {
            return Err(Self::create_toolongerror(input));
        }

        let mut parser = Self {
            input,
            custom_ops,
            lexer: Lexer::new(input),
            current_token: None,
            // enough for the most queries without growing
            nodes: Vec::with_capacity(16),
            values: Vec::with_capacity(16),
            // a query with only one predicate needs no children
            children: Vec::new(),
            scratch: Vec::new(),
            depth: 0,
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

    /// expr := and ( "or" and )*
    fn parse_expr(&mut self) -> Result<NodeId> {
        // the rule: AND before OR
        let first_child = self.parse_and()?;
        if self.get_tokenkind() != Some(TokenKind::Or) {
            return Ok(first_child);
        }

        // all children of the chain `a or b or c` are collected for one node
        let mut chain = Chain::new(&self.scratch, first_child);
        while self.get_tokenkind() == Some(TokenKind::Or) {
            self.next_token()?;
            let child = self.parse_and()?;
            chain.push(&mut self.scratch, child);
        }

        let (first, len) = self.push_children(chain);
        Ok(self.push(Node::Or { first, len }))
    }

    /// and := unary ( "and" unary )*
    fn parse_and(&mut self) -> Result<NodeId> {
        let first_child = self.parse_unary()?;
        if self.get_tokenkind() != Some(TokenKind::And) {
            return Ok(first_child);
        }

        let mut chain = Chain::new(&self.scratch, first_child);
        while self.get_tokenkind() == Some(TokenKind::And) {
            self.next_token()?;
            let child = self.parse_unary()?;
            chain.push(&mut self.scratch, child);
        }

        let (first, len) = self.push_children(chain);
        Ok(self.push(Node::And { first, len }))
    }

    /// Moves the collected children of the chain into `children`.
    #[inline(always)]
    fn push_children(&mut self, chain: Chain) -> (u32, u32) {
        let first = self.children.len() as u32;
        // the older children first: they are only in the scratch, if the chain is long
        if self.scratch.len() > chain.start {
            self.children.extend(self.scratch.drain(chain.start..));
        }
        self.children.extend_from_slice(&chain.buf[..chain.len]);
        (first, self.children.len() as u32 - first)
    }

    /// unary := "not" unary | "(" expr ")" | predicate
    // unary means: one symbol: ! (not) or (
    fn parse_unary(&mut self) -> Result<NodeId> {
        match self.get_tokenkind() {
            Some(TokenKind::Not) => {
                self.check_depth()?;
                self.next_token()?;
                let node = self.parse_unary()?;
                self.depth -= 1;
                Ok(self.push(Node::Not(node)))
            }
            Some(TokenKind::LParen) => {
                self.check_depth()?;
                self.next_token()?;
                let node = self.parse_expr()?;
                self.check_tokenkind(TokenKind::RParen, "')'")?;
                self.depth -= 1;
                Ok(node)
            }
            _ => self.parse_predicate(),
        }
    }

    /// predicate := IDENT? op value
    ///            | IDENT? "=" | ">" | ... value
    ///            | IDENT? "between" value "and" value
    ///            | IDENT? "in" "(" value ( "," value )* ")"
    fn parse_predicate(&mut self) -> Result<NodeId> {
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
        let val_pos = self.values.len() as u32;
        match op {
            Op::Between => {
                self.parse_value()?;
                self.check_tokenkind(TokenKind::And, "'and'")?;
                self.parse_value()?;
            }
            Op::In => {
                self.check_tokenkind(TokenKind::LParen, "'('")?;
                self.parse_value()?;
                while self.get_tokenkind() == Some(TokenKind::Comma) {
                    self.next_token()?;
                    self.parse_value()?;
                }
                self.check_tokenkind(TokenKind::RParen, "',' or ')'")?;
            }
            _ => self.parse_value()?,
        }
        let num_of_vals = self.values.len() as u32 - val_pos;

        Ok(self.push(Node::Predicate(Predicate {
            path,
            op,
            val_pos,
            num_of_vals,
        })))
    }

    /// value := BOOL | INT | FLOAT | TEXT
    // parse the value and push it to the values list
    #[inline(always)]
    fn parse_value(&mut self) -> Result<()> {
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

    #[inline(always)]
    fn push(&mut self, node: Node<'a>) -> NodeId {
        let id = self.nodes.len() as u32;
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

    /// The error for an input, which is longer than [`MAX_INPUT_LEN`]: `end` is the length.
    #[cold]
    #[inline(never)]
    fn create_toolongerror(input: &str) -> ParseError {
        ParseError {
            pos: MAX_INPUT_LEN,
            end: input.len(),
            found: None,
            kind: ErrorKind::TooLong,
            input: Box::default(),
        }
    }

    // to avoid: not not not ... or ((((((...
    #[inline(always)]
    fn check_depth(&mut self) -> Result<()> {
        self.depth += 1;
        if self.depth > MAX_DEPTH {
            return Err(self.create_parseerror(ErrorKind::TooDeep));
        }
        Ok(())
    }
}

#[cfg(test)]
mod test {
    use crate::ng::parser::lexer::TokenError;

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
    #[test_case("x in (1)"               => "x in 1")]
    #[test_case("x in (1, 2,3)"          => "x in 1 2 3")]
    #[test_case("in ('a', 'b')"          => "in 'a' 'b'")]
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
    #[test_case("not a = 1"                  => "(not a = 1)")]
    #[test_case("not a = 1 and b = 2"        => "(and (not a = 1) b = 2)")]
    #[test_case("not (a = 1 and b = 2)"      => "(not (and a = 1 b = 2))")]
    #[test_case("not not a = 1"              => "(not (not a = 1))")]
    #[test_case("((a = 1))"                  => "a = 1")]
    #[test_case("> 1 and < 5"                => "(and > 1 < 5)")]
    #[test_case("not( (= 1 or = 5) and > 1)" => "(not (and (or = 1 = 5) > 1))")]
    #[test_case("x between 1 and 5 and y = 2" => "(and x between 1 5 y = 2)")]
    #[test_case("x in (1, 2) or y in (3)"    => "(or x in 1 2 y in 3)")]
    fn parse_ok(input: &str) -> String {
        parse(input).unwrap().to_string()
    }

    #[test_case(""                 => (0,  None,                    Expected("a path, an operator, 'not' or '('")))]
    #[test_case("x"                => (1,  None,                    Expected("an operator")))]
    #[test_case("x 1"              => (2,  Some(TokenKind::Int),    Expected("an operator")))]
    #[test_case("x ="              => (3,  None,                    Expected("a value")))]
    #[test_case("x = y"            => (4,  Some(TokenKind::Ident), Expected("a value")))]
    #[test_case("x = 1 y = 2"      => (6,  Some(TokenKind::Ident), Expected("'and', 'or' or the end of the input")))]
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
    #[test_case("x in (1, 'a)" => (11, 12, TokenError::MissingClosingQuote(b'\'')))]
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
                "expected 'and', 'or' or the end of the input, found 'ident' at position 14",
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
    fn too_deep() {
        let ok = format!("{}x = 1{}", "(".repeat(128), ")".repeat(128));
        assert!(parse(&ok).is_ok());

        let input = format!("{}x = 1{}", "(".repeat(129), ")".repeat(129));
        let err = parse(&input).unwrap_err();
        assert_eq!((err.pos, err.kind), (128, TooDeep));

        // must not overflow the stack (the longest possible chain of `not`)
        let err = parse(&"not ".repeat(MAX_INPUT_LEN / 4)).unwrap_err();
        assert_eq!(err.kind, TooDeep);
    }

    #[test]
    fn too_long() {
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

        // one byte more is too long: the input is not copied and not shown
        let input = format!("x = 1{}", " ".repeat(MAX_INPUT_LEN - 4));
        let err = parse(&input).unwrap_err();
        assert_eq!(
            (err.pos, err.end, err.kind),
            (MAX_INPUT_LEN, MAX_INPUT_LEN + 1, TooLong)
        );
        assert_eq!(err.input(), "");
        assert_eq!(
            err.to_string(),
            "the input is too long: 65535 bytes, the maximum is 65534 bytes"
        );
    }

    /// Chains, which are longer than [`Chain::INLINE`], move their children into the scratch.
    /// The order of the children must be the same, also for nested long chains.
    #[test_case(1)]
    #[test_case(Chain::INLINE - 1)]
    #[test_case(Chain::INLINE)]
    #[test_case(Chain::INLINE + 1)]
    #[test_case(2 * Chain::INLINE)]
    #[test_case(2 * Chain::INLINE + 1)]
    #[test_case(5 * Chain::INLINE + 3)]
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
        // every child belongs to exactly one node
        let children = if len == 1 { 0 } else { len * len + len };
        assert_eq!(ast.children.len(), children);
    }

    #[test]
    fn flat_ast() {
        let ast = parse("a = 1 and b in (2, 3)").unwrap();
        // the children are before their parent, the root is the last node
        assert_eq!(ast.nodes.len(), 3);
        assert_eq!(ast.root(), 2);
        assert_eq!(*ast.node(2), Node::And { first: 0, len: 2 });
        assert_eq!(ast.children(0, 2), [0, 1]);
        assert_eq!(ast.values, [Value::Int(1), Value::Int(2), Value::Int(3)]);

        let predicate = Predicate {
            path: Some("b"),
            op: Op::In,
            val_pos: 1,
            num_of_vals: 2,
        };
        assert_eq!(*ast.node(1), Node::Predicate(predicate));
        assert_eq!(ast.values(&predicate), [Value::Int(2), Value::Int(3)]);
    }
}
