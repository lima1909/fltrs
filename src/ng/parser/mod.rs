//! The parsers of a filter query and what they share: the [`Ast`](ast::Ast) as result
//! and the [`ParseError`].
//!
//! parser steps:
//! - parse → Ast
//! - optimize → Ast (optional)
//! - Filter::compile(ast) → Filter
//!
pub mod ast;
pub mod filter;
pub mod lexer;
pub mod optimizer;
#[allow(clippy::module_inception)]
pub mod parser;
pub mod parser_spp;
pub mod query;

use lexer::{TokenError, TokenKind};
use std::fmt;

/// Why a query is not valid: the error of both parsers.
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum ErrorKind {
    /// A description of what was expected instead.
    Expected(&'static str),
    /// An identifier at the position of an operator, which is not registered as custom operator.
    UnknownOp,
    InvalidNumber,
    /// The number of a placeholder is not `1` to `65535`: `$0`
    InvalidParam,
    /// The input is not a valid token, e.g. an unknown character or a text without closing quote.
    Token(TokenError),
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct ParseError {
    /// Byte position in the input, where the error starts.
    pub pos: usize,
    /// Byte position in the input, where the error ends (exclusive).
    pub end: usize,
    /// The token at the position, like [`TokenKind::Ident`] or [`TokenKind::RParen`].
    /// `None` at the end of the input or for an invalid token.
    pub found: Option<TokenKind>,
    pub kind: ErrorKind,
    /// A copy of the input, to show the position of the error. It is only created in the
    /// case of an error and it is empty, if the error was not created by a parser.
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
            ErrorKind::InvalidParam => write!(
                fm,
                "invalid placeholder at position {pos}: the number must be 1 to 65535"
            ),
            ErrorKind::Token(err) => write!(fm, "{err} at position {pos}"),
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
            ErrorKind::Token(err) => Some(err),
            _ => None,
        }
    }
}

pub type Result<T> = std::result::Result<T, ParseError>;
