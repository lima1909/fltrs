//! Executes a query for items, which are single values without fields:
//! numbers, texts or booleans.
//!
//! It has two phases:
//! - [`Filter::compile`] translates the [`Ast`] once: it checks the types of the values and
//!   chooses the comparison for every operator. Every error of the query is found here.
//! - [`Filter::matches`] checks one item. It does not know the [`Ast`] anymore.
//!
//! ```
//! use fltrs::ng::parser::{filter::Filter, optimizer::optimize, parser::parse};
//!
//! let ast = optimize(parse("> 2 and <= 10 or = 42")?);
//! let filter = Filter::<i32>::compile(&ast)?;
//!
//! let numbers = [1, 3, 10, 11, 42];
//! let hits: Vec<_> = numbers.iter().filter(|n| filter.matches(n)).collect();
//! assert_eq!(hits, [&3, &10, &42]);
//! # Ok::<(), Box<dyn std::error::Error>>(())
//! ```
//!
//! An item has no fields, so a predicate must not have a path: `> 2` instead of `age > 2`.
//!
//! | Type of the items | Operators | Values |
//! |---|---|---|
//! | `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32` | `=` `!=` `<` `<=` `>` `>=` `between` `oneof` | integers and floats |
//! | `f32`, `f64` | `=` `!=` `<` `<=` `>` `>=` `between` `oneof` | integers and floats |
//! | `str`, `String` | `=` `!=` `<` `<=` `>` `>=` `between` `oneof` `like` | texts |
//! | `bool` | `=` `!=` `oneof` | booleans |
//!
//! - An integer is compared with a float like a number: `> 2.5` matches `3`, `= 2.5` matches
//!   no integer.
//! - Texts are compared byte by byte (case-sensitive).
//! - `like` is like in SQL: `%` is any number of characters and `_` is exactly one character.
//!   There is no escape character.
//! - `sounds`, `fuzzy` and custom operators are not supported yet.
//!
//! # Placeholders
//!
//! A value of a query can be a placeholder: `$1`, `$2`, ... The query is parsed (and
//! optimized) only once and [`Filter::compile_with`] sets the values:
//!
//! ```
//! use fltrs::ng::parser::{filter::Filter, parser::parse};
//!
//! let ast = parse("between $1 and $2 or = $1")?;
//!
//! let filter = Filter::<i32>::compile_with(&ast, &[3.into(), 5.into()])?;
//! assert!(filter.matches(&4));
//! assert!(!filter.matches(&7));
//!
//! let filter = Filter::<i32>::compile_with(&ast, &[7.into(), 9.into()])?;
//! assert!(filter.matches(&7));
//! # Ok::<(), Box<dyn std::error::Error>>(())
//! ```
//!
//! A text is used as it is, so it needs no quotes and it can not change the query.
//!
//! An item is checked in a loop, without recursion: the logic of the query is translated
//! into jumps, so a predicate, which is not needed for the result, is skipped.
//! Only [`Filter::compile`] uses recursion and the nesting of the query is not limited,
//! see [`parse`](super::parser::parser::parse).
use super::ast::{Ast, Node, NodeId, Op, Predicate, Value};
use std::borrow::Borrow;
use std::fmt;

/// Why a query can not be executed for the type of the items.
#[derive(Debug, PartialEq, Clone)]
pub enum FilterError {
    /// The query has a path, but the items have no fields: `age > 2` instead of `> 2`.
    Path(String),
    /// The operator is not supported for the type of the items: `like` for a number.
    Op {
        op: Op,
        /// The type of the items.
        item: &'static str,
    },
    /// The value has not the type of the items: `> 'abc'` for a number.
    Value {
        op: Op,
        /// The value, as it is shown by the [`Ast`].
        value: String,
        /// The type of the items.
        item: &'static str,
    },
    /// The placeholder with this number has no value: `$2`, but there is only one value.
    Param(u16),
}

impl fmt::Display for FilterError {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            FilterError::Path(path) => write!(
                fm,
                "the path '{path}' is not supported: the items are values without fields"
            ),
            FilterError::Op { op, item } => {
                write!(
                    fm,
                    "the operator '{op}' is not supported for the type {item}"
                )
            }
            FilterError::Param(number) => {
                write!(fm, "the placeholder ${number} has no value")
            }
            FilterError::Value { op, value, item } => write!(
                fm,
                "the value {value} of the operator '{op}' is not supported for the type {item}"
            ),
        }
    }
}

impl std::error::Error for FilterError {}

/// Why a predicate can not be translated, see [`Filterable::check`].
#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum CheckError {
    /// The operator is not supported.
    Op,
    /// The value with this index is not supported.
    Value(usize),
    /// The path is not supported.
    Path,
}

/// A type, whose values can be filtered with a [`Filter`].
pub trait Filterable {
    /// A predicate, which is translated for this type.
    type Check;

    /// The name of the type, for the [`FilterError`].
    const NAME: &'static str;

    /// Translates a predicate into an Check. It is called once per predicate of the query.
    ///
    /// The number of the `values` is checked by the creator of the [`Ast`]:
    /// `between`: 2, `oneof`: 1.., otherwise 1
    fn create(path: Option<&str>, op: Op, values: &[Value<'_>]) -> Result<Self::Check, CheckError>;

    /// Checks one item. It is called for every item and every predicate.
    fn matches(check: &Self::Check, item: &Self) -> bool;
}

/// A translated comparison with the values of a query.
#[derive(Debug, PartialEq, Clone)]
pub enum Cmp<T> {
    /// Matches every item: `!= 2.5` for an integer.
    Always,
    /// Matches no item: `= 2.5` for an integer.
    Never,

    Eq(T),
    Ne(T),
    Lt(T),
    Le(T),
    Gt(T),
    Ge(T),

    /// Lower and upper bound, both inclusive.
    Between(T, T),
    OneOf(Box<[T]>),
}

impl<T> Cmp<T> {
    /// Is the operator a comparison? Only then [`Cmp::new`] has a result.
    pub fn supports(op: Op) -> bool {
        matches!(
            op,
            Op::Eq | Op::Neq | Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Between | Op::OneOf
        )
    }

    /// `values` are the values of the predicate, already converted. They are taken
    /// one by one: only `oneof` needs a list, all other operators have no allocation.
    /// The first error of `values` is the error of the comparison.
    pub fn new(
        op: Op,
        mut values: impl Iterator<Item = Result<T, CheckError>>,
    ) -> Result<Self, CheckError> {
        let mut next = || values.next().unwrap_or(Err(CheckError::Value(0)));
        Ok(match op {
            Op::Eq => Cmp::Eq(next()?),
            Op::Neq => Cmp::Ne(next()?),
            Op::Lt => Cmp::Lt(next()?),
            Op::Le => Cmp::Le(next()?),
            Op::Gt => Cmp::Gt(next()?),
            Op::Ge => Cmp::Ge(next()?),
            Op::Between => Cmp::Between(next()?, next()?),
            Op::OneOf => {
                // not `collect`: with a `Result` it does not know the len and the
                // list has to grow
                let mut list = Vec::with_capacity(values.size_hint().0);
                for value in values {
                    list.push(value?);
                }
                Cmp::OneOf(list.into())
            }
            _ => return Err(CheckError::Op),
        })
    }

    #[inline]
    pub fn matches<I>(&self, item: &I) -> bool
    where
        T: Borrow<I>,
        I: PartialOrd + ?Sized,
    {
        match self {
            Cmp::Always => true,
            Cmp::Never => false,
            Cmp::Eq(value) => item == value.borrow(),
            Cmp::Ne(value) => item != value.borrow(),
            Cmp::Lt(value) => item < value.borrow(),
            Cmp::Le(value) => item <= value.borrow(),
            Cmp::Gt(value) => item > value.borrow(),
            Cmp::Ge(value) => item >= value.borrow(),
            Cmp::Between(lower, upper) => item >= lower.borrow() && item <= upper.borrow(),
            Cmp::OneOf(values) => values.iter().any(|value| item == value.borrow()),
        }
    }
}

impl<T: fmt::Display> Cmp<T> {
    /// Writes the comparison like it is written in a query, `value` writes one value.
    fn fmt_with(
        &self,
        fm: &mut fmt::Formatter<'_>,
        value: impl Fn(&T, &mut fmt::Formatter<'_>) -> fmt::Result,
    ) -> fmt::Result {
        let mut one = |op: &str, v: &T| {
            write!(fm, "{op} ")?;
            value(v, fm)
        };
        match self {
            Cmp::Always => fm.write_str("true"),
            Cmp::Never => fm.write_str("false"),
            Cmp::Eq(v) => one("=", v),
            Cmp::Ne(v) => one("!=", v),
            Cmp::Lt(v) => one("<", v),
            Cmp::Le(v) => one("<=", v),
            Cmp::Gt(v) => one(">", v),
            Cmp::Ge(v) => one(">=", v),
            Cmp::Between(lower, upper) => {
                one("between", lower)?;
                one(" and", upper)
            }
            Cmp::OneOf(values) => {
                fm.write_str("oneof (")?;
                for (i, v) in values.iter().enumerate() {
                    if i > 0 {
                        fm.write_str(", ")?;
                    }
                    value(v, fm)?;
                }
                fm.write_str(")")
            }
        }
    }
}

/// Shows the comparison like it is written in a query: `> 5`, `between 1 and 5` or
/// `oneof (1, 2)`. [`Cmp::Always`] is `true` and [`Cmp::Never`] is `false`.
impl<T: fmt::Display> fmt::Display for Cmp<T> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_with(fm, |value, fm| write!(fm, "{value}"))
    }
}

/// Converts the values one by one, a value without a result is an error with its
/// position.
fn convert<'v, T>(
    values: &'v [Value<'_>],
    to: impl Fn(&Value<'_>) -> Option<T> + 'v,
) -> impl Iterator<Item = Result<T, CheckError>> + 'v {
    values
        .iter()
        .enumerate()
        .map(move |(i, value)| to(value).ok_or(CheckError::Value(i)))
}

// ---------- integers ----------

/// The first float, which is too big for an `i64`: 2^63
const I64_END: f64 = 9_223_372_036_854_775_808.0;

/// `float` has no fraction. `above` / `below` are the results, if it is not an `i64`.
fn bound(float: f64, cmp: fn(i64) -> Cmp<i64>, above: Cmp<i64>, below: Cmp<i64>) -> Cmp<i64> {
    if float >= I64_END {
        above
    } else if float < -I64_END {
        below
    } else {
        cmp(float as i64)
    }
}

/// One of the six comparisons of an integer with one value. A float is translated into
/// the integer with the same result: `> 2.5` is `> 2` and `>= 2.5` is `>= 3`.
///
/// `None`, if the value is not a number.
fn int_cmp(op: Op, value: &Value<'_>) -> Option<Cmp<i64>> {
    use Cmp::{Always, Never};

    let float = match *value {
        Value::Int(int) => {
            return Some(match op {
                Op::Eq => Cmp::Eq(int),
                Op::Neq => Cmp::Ne(int),
                Op::Lt => Cmp::Lt(int),
                Op::Le => Cmp::Le(int),
                Op::Gt => Cmp::Gt(int),
                _ => Cmp::Ge(int),
            })
        }
        Value::Float(float) => float,
        _ => return None,
    };

    // nothing is equal to NaN and nothing is less or greater
    if float.is_nan() {
        return Some(if op == Op::Neq { Always } else { Never });
    }
    let is_int = float.fract() == 0.0;
    Some(match op {
        Op::Eq if is_int => bound(float, Cmp::Eq, Never, Never),
        Op::Eq => Never,
        Op::Neq if is_int => bound(float, Cmp::Ne, Always, Always),
        Op::Neq => Always,
        Op::Lt => bound(float.ceil(), Cmp::Lt, Always, Never),
        Op::Le => bound(float.floor(), Cmp::Le, Always, Never),
        Op::Gt => bound(float.floor(), Cmp::Gt, Never, Always),
        _ => bound(float.ceil(), Cmp::Ge, Never, Always),
    })
}

fn int_check(op: Op, values: &[Value<'_>]) -> Result<Cmp<i64>, CheckError> {
    let cmp = |op: Op, i: usize| {
        values
            .get(i)
            .and_then(|value| int_cmp(op, value))
            .ok_or(CheckError::Value(i))
    };

    Ok(match op {
        Op::Eq | Op::Neq | Op::Lt | Op::Le | Op::Gt | Op::Ge => cmp(op, 0)?,
        Op::Between => match (cmp(Op::Ge, 0)?, cmp(Op::Le, 1)?) {
            (Cmp::Ge(lower), Cmp::Le(upper)) if lower <= upper => Cmp::Between(lower, upper),
            (Cmp::Ge(lower), Cmp::Always) => Cmp::Ge(lower),
            (Cmp::Always, Cmp::Le(upper)) => Cmp::Le(upper),
            (Cmp::Always, Cmp::Always) => Cmp::Always,
            _ => Cmp::Never,
        },
        Op::OneOf => {
            let mut ints = Vec::with_capacity(values.len());
            for i in 0..values.len() {
                // a float with a fraction is equal to no integer
                if let Cmp::Eq(int) = cmp(Op::Eq, i)? {
                    ints.push(int);
                }
            }
            if ints.is_empty() {
                Cmp::Never
            } else {
                Cmp::OneOf(ints.into())
            }
        }
        _ => return Err(CheckError::Op),
    })
}

macro_rules! filterable_int {
    ($($int:ty)+) => {$(
        impl Filterable for $int {
            type Check = Cmp<i64>;
            const NAME: &'static str = stringify!($int);

            fn create(_path: Option<&str>, op: Op, values: &[Value<'_>]) -> Result<Self::Check, CheckError> {
                int_check(op, values)
            }

            #[inline]
            fn matches(check: &Self::Check, item: &Self) -> bool {
                check.matches(&i64::from(*item))
            }
        }
    )+};
}

filterable_int!(i8 i16 i32 i64 u8 u16 u32);

// ---------- floats ----------

fn float_check(op: Op, values: &[Value<'_>]) -> Result<Cmp<f64>, CheckError> {
    // a wrong operator is the error, not its value
    if !Cmp::<f64>::supports(op) {
        return Err(CheckError::Op);
    }
    let floats = convert(values, |value| match *value {
        Value::Int(int) => Some(int as f64),
        Value::Float(float) => Some(float),
        _ => None,
    });
    Cmp::new(op, floats)
}

macro_rules! filterable_float {
    ($($float:ty)+) => {$(
        impl Filterable for $float {
            type Check = Cmp<f64>;
            const NAME: &'static str = stringify!($float);

            fn create(_path: Option<&str>, op: Op, values: &[Value<'_>]) -> Result<Self::Check, CheckError> {
                float_check(op, values)
            }

            #[inline]
            fn matches(check: &Self::Check, item: &Self) -> bool {
                check.matches(&f64::from(*item))
            }
        }
    )+};
}

filterable_float!(f32 f64);

// ---------- bool ----------

impl Filterable for bool {
    type Check = Cmp<bool>;
    const NAME: &'static str = "bool";

    fn create(
        _path: Option<&str>,
        op: Op,
        values: &[Value<'_>],
    ) -> Result<Self::Check, CheckError> {
        if !matches!(op, Op::Eq | Op::Neq | Op::OneOf) {
            return Err(CheckError::Op);
        }
        let bools = convert(values, |value| match *value {
            Value::Bool(bool) => Some(bool),
            _ => None,
        });
        Cmp::new(op, bools)
    }

    #[inline]
    fn matches(check: &Self::Check, item: &Self) -> bool {
        check.matches(item)
    }
}

// ---------- text ----------

/// A translated predicate for a text.
#[derive(Debug, PartialEq, Clone)]
pub struct TextCheck(Text);

#[derive(Debug, PartialEq, Clone)]
enum Text {
    Cmp(Cmp<Box<str>>),
    /// `like 'abc%'`
    StartsWith(Box<str>),
    /// `like '%abc'`
    EndsWith(Box<str>),
    /// `like '%abc%'`
    Contains(Box<str>),
    /// Every other pattern of `like`.
    Like(Box<str>),
}

impl Text {
    /// The most patterns are simple: they need no search with steps back.
    fn like(pattern: &str) -> Self {
        let has = |text: &str| text.contains(['%', '_']);
        if !has(pattern) {
            return Text::Cmp(Cmp::Eq(pattern.into()));
        }

        let (start, end) = (pattern.strip_prefix('%'), pattern.strip_suffix('%'));
        match (start, end) {
            (Some(rest), _) if !has(rest) => Text::EndsWith(rest.into()),
            (_, Some(rest)) if !has(rest) => Text::StartsWith(rest.into()),
            (Some(rest), Some(_)) if rest.len() > 1 && !has(&rest[..rest.len() - 1]) => {
                Text::Contains(rest[..rest.len() - 1].into())
            }
            _ => Text::Like(pattern.into()),
        }
    }
}

/// Shows the predicate like it is written in a query: `= 'Paul'` or `like 'P%'`.
impl fmt::Display for TextCheck {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.0 {
            Text::Cmp(cmp) => cmp.fmt_with(fm, |text, fm| write!(fm, "'{text}'")),
            Text::StartsWith(start) => write!(fm, "like '{start}%'"),
            Text::EndsWith(end) => write!(fm, "like '%{end}'"),
            Text::Contains(part) => write!(fm, "like '%{part}%'"),
            Text::Like(pattern) => write!(fm, "like '{pattern}'"),
        }
    }
}

/// The length of the character in bytes, `first` is its first byte.
#[inline]
fn char_len(first: u8) -> usize {
    match first {
        0..=0x7f => 1,
        0x80..=0xdf => 2,
        0xe0..=0xef => 3,
        _ => 4,
    }
}

/// `%` is any number of characters and `_` is exactly one character.
fn like(pattern: &[u8], text: &[u8]) -> bool {
    let (mut p, mut t) = (0, 0);
    // the position behind the last `%` and the position in the text, where it ends
    let mut retry: Option<(usize, usize)> = None;

    while t < text.len() {
        match pattern.get(p) {
            Some(b'%') => {
                p += 1;
                // at first the `%` is empty
                retry = Some((p, t));
            }
            Some(b'_') => {
                p += 1;
                t += char_len(text[t]);
            }
            Some(&byte) if byte == text[t] => {
                p += 1;
                t += 1;
            }
            _ => match retry {
                // the last `%` gets one more character
                Some((behind, end)) => {
                    let end = end + char_len(text[end]);
                    retry = Some((behind, end));
                    p = behind;
                    t = end;
                }
                None => return false,
            },
        }
    }

    // the text is at its end: only `%` may be left
    pattern[p..].iter().all(|&byte| byte == b'%')
}

fn text_check(op: Op, values: &[Value<'_>]) -> Result<TextCheck, CheckError> {
    fn text<'a>(value: &Value<'a>) -> Option<&'a str> {
        match *value {
            Value::Text(text) => Some(text),
            _ => None,
        }
    }

    Ok(TextCheck(match op {
        Op::Like => {
            let pattern = values.first().and_then(text).ok_or(CheckError::Value(0))?;
            Text::like(pattern)
        }
        _ => {
            // a wrong operator is the error, not its value
            if !Cmp::<Box<str>>::supports(op) {
                return Err(CheckError::Op);
            }
            let texts = convert(values, |value| text(value).map(Box::from));
            Text::Cmp(Cmp::new(op, texts)?)
        }
    }))
}

impl Filterable for str {
    type Check = TextCheck;
    const NAME: &'static str = "str";

    fn create(
        _path: Option<&str>,
        op: Op,
        values: &[Value<'_>],
    ) -> Result<Self::Check, CheckError> {
        text_check(op, values)
    }

    #[inline]
    fn matches(check: &Self::Check, item: &Self) -> bool {
        match &check.0 {
            Text::Cmp(cmp) => cmp.matches(item),
            Text::StartsWith(start) => item.starts_with(&**start),
            Text::EndsWith(end) => item.ends_with(&**end),
            Text::Contains(part) => item.contains(&**part),
            Text::Like(pattern) => like(pattern.as_bytes(), item.as_bytes()),
        }
    }
}

macro_rules! filterable_text {
    ($($text:ty)+) => {$(
        impl Filterable for $text {
            type Check = TextCheck;
            const NAME: &'static str = stringify!($text);

            fn create(_path: Option<&str>, op: Op, values: &[Value<'_>]) -> Result<Self::Check, CheckError> {
                text_check(op, values)
            }

            #[inline]
            fn matches(check: &Self::Check, item: &Self) -> bool {
                <str as Filterable>::matches(check, item)
            }
        }
    )+};
}

filterable_text!(
  String
  Box<str>
  std::rc::Rc<str>
  std::sync::Arc<str>
  std::borrow::Cow<'_, str>
);

// ---------- filter ----------

/// Index of a [`Step`] or one of the two results.
type Target = u16;

/// The item matches.
const TRUE: Target = Target::MAX;
/// The item does not match. Every other target is smaller.
const FALSE: Target = Target::MAX - 1;

/// One step of a [`Filter`]: a predicate, the next step depends on its result.
///
/// The logic of the query is translated into jumps: `and`, `or` and `not` need no step of
/// their own, they are only the targets of the predicates. So an item is checked in a loop
/// without recursion and a predicate, which is not needed for the result, is skipped.
#[derive(Debug, Clone)]
struct Step<C> {
    check: C,
    on_true: Target,
    on_false: Target,
}

/// Translates the nodes of an [`Ast`] into [`Step`]s, from the end to the start.
struct Compiler<'s, 'a, T: Filterable + ?Sized> {
    ast: &'s Ast<'a>,
    steps: Vec<Step<T::Check>>,

    /// The values for the placeholders: the first one is the value of `$1`.
    params: &'s [Value<'s>],
    /// The values of a predicate with more than one value, with the values of its
    /// placeholders. It is only used for placeholders and it is one list for all predicates.
    bound: Vec<Value<'s>>,
}

impl<'s, T: Filterable + ?Sized> Compiler<'s, '_, T> {
    fn param(&self, number: u16) -> Result<Value<'s>, FilterError> {
        // the first placeholder is `$1`
        (number as usize)
            .checked_sub(1)
            .and_then(|i| self.params.get(i))
            .copied()
            .ok_or(FilterError::Param(number))
    }

    /// Translates a predicate. A placeholder is replaced by its value before, so
    /// [`Filterable::check`] does not know it.
    fn check(&mut self, predicate: &Predicate<'s>) -> Result<T::Check, FilterError> {
        // if let Some(path) = predicate.path {
        //     return Err(FilterError::Path(path.into()));
        // }
        let one;
        let values: &[Value<'s>] = match self.ast.values(predicate) {
            // the most predicates have one value: no list
            [Value::Param(number)] => {
                one = [self.param(*number)?];
                &one
            }
            values if values.iter().any(|value| matches!(value, Value::Param(_))) => {
                self.bound.clear();
                for value in values {
                    let value = match *value {
                        Value::Param(number) => self.param(number)?,
                        value => value,
                    };
                    self.bound.push(value);
                }
                &self.bound
            }
            values => values,
        };

        let op = predicate.op;
        let path = predicate.path;
        T::create(path, op, values).map_err(|err| match err {
            CheckError::Op => FilterError::Op { op, item: T::NAME },
            CheckError::Value(i) => FilterError::Value {
                op,
                value: values.get(i).map(Value::to_string).unwrap_or_default(),
                item: T::NAME,
            },
            CheckError::Path => FilterError::Path(path.map_or("NO-PATH".into(), |p| p.into())),
        })
    }

    /// The children in the order, in which they are checked: [`Ast::children`] returns
    /// the child, which the optimizer wants to be checked first, at first.
    fn children(&self, id: NodeId) -> Vec<NodeId> {
        self.ast.children(id).collect()
    }

    /// Creates the steps of a node and returns the first of them. `on_true` and `on_false`
    /// are the targets for the result of the node.
    ///
    /// The recursion is as deep as the nesting of the query (it is not limited).
    fn nodes_to_steps(
        &mut self,
        id: NodeId,
        on_true: Target,
        on_false: Target,
    ) -> Result<Target, FilterError> {
        Ok(match *self.ast.node(id) {
            // a constant is no step: it is its target
            Node::True => on_true,
            Node::False => on_false,
            // a `not` is no step: it swaps the targets
            Node::Not => self.nodes_to_steps(self.ast.child_for_not(id), on_false, on_true)?,
            Node::And { .. } => {
                // a child, which does not match, is the result: the next child is not checked
                let mut next = on_true;
                for child in self.children(id).into_iter().rev() {
                    next = self.nodes_to_steps(child, next, on_false)?;
                }
                next
            }
            Node::Or { .. } => {
                // a child, which matches, is the result: the next child is not checked
                let mut next = on_false;
                for child in self.children(id).into_iter().rev() {
                    next = self.nodes_to_steps(child, on_true, next)?;
                }
                next
            }
            Node::Predicate(predicate) => {
                let check = self.check(&predicate)?;

                // the nodes of an `Ast` are counted with `u16`, so this is always a `Target`
                let target = self.steps.len() as Target;
                self.steps.push(Step {
                    check,
                    on_true,
                    on_false,
                });
                target
            }
        })
    }
}

/// A query, which is translated for the items of the type `T`, see the [module](self).
pub struct Filter<T: Filterable + ?Sized> {
    /// The steps in the order, in which they are executed: a jump goes always forward.
    code: Vec<Step<T::Check>>,
    /// The first step, or the result of a query without a predicate.
    entry: Target,
    /// The query is only one predicate: `Some(true)`, if it must not match (`not = 5`).
    /// This is the most common query and it needs no loop.
    single: Option<bool>,
}

impl<T: Filterable + ?Sized> Filter<T> {
    /// Translates the query. The [`Ast`] is not needed afterwards.
    ///
    /// A query with a placeholder (`$1`) is an error: [`Filter::compile_with`]
    pub fn compile(ast: &Ast<'_>) -> Result<Self, FilterError> {
        Self::compile_with(ast, &[])
    }

    /// Translates a query with placeholders: `params` are their values, the first one is
    /// the value of `$1`. A value is checked like a value of the query, so the error for a
    /// value with a wrong type is the [`FilterError::Value`].
    ///
    /// The [`Ast`] is not changed, so it can be translated again with other values. The
    /// values are not needed afterwards. A value without a placeholder is ignored.
    pub fn compile_with(ast: &Ast<'_>, params: &[Value<'_>]) -> Result<Self, FilterError> {
        let mut compiler = Compiler::<T> {
            ast,
            steps: Vec::with_capacity(ast.nodes.len()),
            params,
            bound: Vec::new(),
        };
        let entry = compiler.nodes_to_steps(ast.root(), TRUE, FALSE)?;

        // The code is created from the end to the start, because a step must know its
        // targets. It is turned around, so it is executed from the start to the end.
        let mut code = compiler.steps; //TODO: is this a copy or move?
        code.reverse();
        let last = code.len().wrapping_sub(1) as Target;
        let turn = |target: Target| {
            if target < FALSE {
                last - target
            } else {
                target
            }
        };
        //TODO: can we do the turn in the compile step?
        for step in &mut code {
            step.on_true = turn(step.on_true);
            step.on_false = turn(step.on_false);
        }

        let entry = turn(entry);
        // the predicate must be the first step and its result must be the result of the query:
        // not for `= 5 and false`, where the predicate is never needed
        let single = match code.as_slice() {
            [step] if entry == 0 => match (step.on_true, step.on_false) {
                (TRUE, FALSE) => Some(false),
                (FALSE, TRUE) => Some(true),
                _ => None,
            },
            _ => None,
        };
        Ok(Self {
            code,
            entry,
            single,
        })
    }

    /// Does the item match the query?
    #[inline]
    pub fn matches(&self, item: &T) -> bool {
        if let (Some(negate), Some(step)) = (self.single, self.code.first()) {
            // without a jump, which depends on the item
            return T::matches(&step.check, item) != negate;
        }

        let mut pc = self.entry;
        while pc < FALSE {
            let step = &self.code[pc as usize];
            pc = if T::matches(&step.check, item) {
                step.on_true
            } else {
                step.on_false
            };
        }
        pc == TRUE
    }
}

/// Shows the steps of the filter as a table, one line per step: where the next step is
/// and its predicate. A target is the number of a step or the result (`TRUE` / `FALSE`).
///
/// `> 0 and < 5 or = 9`:
///
/// ```text
/// start: 0
///    0  true -> TRUE   false -> 1      = 9
///    1  true -> 2      false -> FALSE  < 5
///    2  true -> TRUE   false -> FALSE  > 0
/// ```
impl<T: Filterable + ?Sized> fmt::Display for Filter<T>
where
    T::Check: fmt::Display,
{
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        /// A target: a step or a result.
        struct To(Target);

        impl fmt::Display for To {
            fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
                match self.0 {
                    TRUE => fm.pad("TRUE"),
                    FALSE => fm.pad("FALSE"),
                    step => fm.pad(&step.to_string()),
                }
            }
        }

        write!(fm, "start: {}", To(self.entry))?;
        for (i, step) in self.code.iter().enumerate() {
            write!(
                fm,
                "\n{i:>4}  true -> {:<5}  false -> {:<5}  {}",
                To(step.on_true),
                To(step.on_false),
                step.check
            )?;
        }
        Ok(())
    }
}

impl<T: Filterable + ?Sized> fmt::Debug for Filter<T>
where
    T::Check: fmt::Debug,
{
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        fm.debug_struct("Filter")
            .field("entry", &self.entry)
            .field("code", &self.code)
            .finish()
    }
}

impl<T: Filterable + ?Sized> Clone for Filter<T>
where
    T::Check: Clone,
{
    fn clone(&self) -> Self {
        Self {
            code: self.code.clone(),
            entry: self.entry,
            single: self.single,
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::ng::parser::optimizer::optimize;
    use crate::ng::parser::query::{self, Expr};
    use crate::ng::parser::{parser::parse, parser_spp};
    use test_case::test_case;

    #[test]
    fn filter_i8_list() {
        let ast = parse("> 0 or = -2 ").unwrap();
        let filter = Filter::<i8>::compile(&ast).unwrap();
        let result = [1, 2, 3, 0, -1, -2]
            .iter()
            .filter(|item| filter.matches(item))
            .cloned()
            .collect::<Vec<_>>();
        assert_eq!(vec![1, 2, 3, -2], result);
        println!("{filter}");
    }

    /// The items, which match the query: with both parsers, with and without the optimizer.
    fn hits<T: Filterable + Clone + PartialEq + fmt::Debug>(input: &str, items: &[T]) -> Vec<T> {
        let ast = parse(input).unwrap();
        assert_eq!(ast, parser_spp::parse(input).unwrap(), "{input}");
        hits_of(ast, items)
    }

    fn hits_of<T: Filterable + Clone + PartialEq + fmt::Debug>(
        ast: Ast<'_>,
        items: &[T],
    ) -> Vec<T> {
        let run = |ast: &Ast<'_>| -> Vec<T> {
            let filter = Filter::<T>::compile(ast).unwrap();
            items
                .iter()
                .filter(|item| filter.matches(item))
                .cloned()
                .collect()
        };
        let hits = run(&ast);
        assert_eq!(hits, run(&optimize(ast.clone())), "optimized: {ast}");
        hits
    }

    const INTS: [i64; 7] = [-3, 0, 1, 2, 3, 5, 10];

    #[test_case("= 2"                 => vec![2])]
    #[test_case("!= 2"                => vec![-3, 0, 1, 3, 5, 10])]
    #[test_case("< 2"                 => vec![-3, 0, 1])]
    #[test_case("<= 2"                => vec![-3, 0, 1, 2])]
    #[test_case("> 2"                 => vec![3, 5, 10])]
    #[test_case(">= 2"                => vec![2, 3, 5, 10])]
    #[test_case("= 4"                 => Vec::<i64>::new())]
    #[test_case("between 1 and 3"     => vec![1, 2, 3])]
    #[test_case("between 3 and 1"     => Vec::<i64>::new())]
    #[test_case("between 5 and 5"     => vec![5])]
    #[test_case("oneof (5, -3, 7)"    => vec![-3, 5])]
    #[test_case("oneof (7)"           => Vec::<i64>::new())]
    // logic
    #[test_case("> 0 and < 5"         => vec![1, 2, 3])]
    #[test_case("< 0 or > 5"          => vec![-3, 10])]
    #[test_case("not > 0"             => vec![-3, 0])]
    #[test_case("not (> 0 and < 5)"   => vec![-3, 0, 5, 10])]
    #[test_case("not not = 1"         => vec![1])]
    #[test_case("= 1 or > 2 and < 10" => vec![1, 3, 5])]
    #[test_case("(= 1 or > 2) and < 10" => vec![1, 3, 5])]
    #[test_case("> 10 and < 5"        => Vec::<i64>::new(); "impossible")]
    fn int(input: &str) -> Vec<i64> {
        hits(input, &INTS)
    }

    // a float is compared like a number
    #[test_case("= 2.0"                  => vec![2])]
    #[test_case("= 2.5"                  => Vec::<i64>::new())]
    #[test_case("!= 2.0"                 => vec![-3, 0, 1, 3, 5, 10])]
    #[test_case("!= 2.5"                 => vec![-3, 0, 1, 2, 3, 5, 10])]
    #[test_case("> 2.5"                  => vec![3, 5, 10])]
    #[test_case("> 2.0"                  => vec![3, 5, 10])]
    #[test_case(">= 2.5"                 => vec![3, 5, 10])]
    #[test_case(">= 2.0"                 => vec![2, 3, 5, 10])]
    #[test_case("< 2.5"                  => vec![-3, 0, 1, 2])]
    #[test_case("< 2.0"                  => vec![-3, 0, 1])]
    #[test_case("<= 2.5"                 => vec![-3, 0, 1, 2])]
    #[test_case("<= 2.0"                 => vec![-3, 0, 1, 2])]
    #[test_case("> -2.5"                 => vec![0, 1, 2, 3, 5, 10])]
    #[test_case(">= -3.5"                => vec![-3, 0, 1, 2, 3, 5, 10])]
    #[test_case("< -2.5"                 => vec![-3])]
    #[test_case("<= -3.5"                => Vec::<i64>::new())]
    #[test_case("between 0.5 and 3.5"    => vec![1, 2, 3])]
    #[test_case("between 1 and 2.5"      => vec![1, 2])]
    #[test_case("between 2.2 and 2.8"    => Vec::<i64>::new())]
    #[test_case("oneof (1.0, 2.5, 5)"    => vec![1, 5])]
    #[test_case("oneof (1.5, 2.5)"       => Vec::<i64>::new())]
    fn int_with_float(input: &str) -> Vec<i64> {
        hits(input, &INTS)
    }

    #[test]
    fn int_with_huge_float() {
        let ints = [i64::MIN, -1, 0, 1, i64::MAX];
        let run = |expr: Expr<'_>| hits_of(expr.into_ast(), &ints);
        let none = Vec::<i64>::new();

        // 1e30 and 2^63 are no `i64`
        for big in [1e30, I64_END, f64::INFINITY] {
            assert_eq!(run(query::gt(None, big)), none, "{big}");
            assert_eq!(run(query::ge(None, big)), none, "{big}");
            assert_eq!(run(query::eq(None, big)), none, "{big}");
            assert_eq!(run(query::lt(None, big)), ints, "{big}");
            assert_eq!(run(query::le(None, big)), ints, "{big}");
            assert_eq!(run(query::ne(None, big)), ints, "{big}");
            assert_eq!(run(query::between(None, 0, big)), [0, 1, i64::MAX]);
            assert_eq!(run(query::between(None, big, 0)), none, "{big}");
            assert_eq!(run(query::oneof(None, [big, 1.0])), [1], "{big}");
        }
        for small in [-1e30, f64::NEG_INFINITY] {
            assert_eq!(run(query::gt(None, small)), ints, "{small}");
            assert_eq!(run(query::ge(None, small)), ints, "{small}");
            assert_eq!(run(query::ne(None, small)), ints, "{small}");
            assert_eq!(run(query::lt(None, small)), none, "{small}");
            assert_eq!(run(query::le(None, small)), none, "{small}");
            assert_eq!(run(query::eq(None, small)), none, "{small}");
            assert_eq!(run(query::between(None, small, 0)), [i64::MIN, -1, 0]);
            assert_eq!(run(query::between(None, small, 1e30)), ints, "{small}");
        }
        // -2^63 is the smallest `i64`
        assert_eq!(run(query::ge(None, -I64_END)), ints);
        assert_eq!(run(query::eq(None, -I64_END)), [i64::MIN]);
        assert_eq!(run(query::lt(None, -I64_END)), none);
        assert_eq!(run(query::gt(None, -I64_END)), [-1, 0, 1, i64::MAX]);
    }

    #[test]
    fn nan() {
        let ints = [-1i64, 0, 1];
        let floats = [-1.0, 0.0, f64::NAN];
        let nan = f64::NAN;

        for build in [query::eq, query::lt, query::le, query::gt, query::ge] {
            let ast = build(None, nan).into_ast();
            assert!(hits_of(ast.clone(), &ints).is_empty(), "{ast}");
            let filter = Filter::<f64>::compile(&ast).unwrap();
            assert!(!floats.iter().any(|f| filter.matches(f)), "{ast}");
        }
        // every item is not equal to NaN, also NaN itself
        let ast = query::ne(None, nan).into_ast();
        assert_eq!(hits_of(ast.clone(), &ints), ints);
        let filter = Filter::<f64>::compile(&ast).unwrap();
        assert!(floats.iter().all(|f| filter.matches(f)));

        assert!(hits_of(query::between(None, nan, 5).into_ast(), &ints).is_empty());
        assert!(hits_of(query::between(None, 0, nan).into_ast(), &ints).is_empty());
        assert_eq!(
            hits_of(query::oneof(None, [nan, 1.0]).into_ast(), &ints),
            [1]
        );
    }

    #[test]
    fn int_types() {
        assert_eq!(hits("> 5 and < 200", &[0u8, 6, 199, 200, 255]), [6, 199]);
        assert_eq!(
            hits("< 0 or > 100", &[-128i8, -1, 0, 100, 127]),
            [-128, -1, 127]
        );
        // a value, which is not a value of the type of the items
        assert_eq!(hits("< 1000", &[0u8, 255]), [0, 255]);
        assert_eq!(hits("> -1", &[0u8, 255]), [0, 255]);
        assert_eq!(hits("= -1", &[0u8, 255]), Vec::<u8>::new());
        assert_eq!(hits("oneof (-1, 300, 7)", &[0u8, 7]), [7]);
        assert_eq!(hits(">= 65535", &[0u16, 65535]), [65535]);
        assert_eq!(hits("> 4000000000", &[0u32, u32::MAX]), [u32::MAX]);
        assert_eq!(hits("between -5 and 5", &[-6i16, -5, 5, 6]), [-5, 5]);
        assert_eq!(hits("!= 0", &[i32::MIN, 0, i32::MAX]), [i32::MIN, i32::MAX]);
    }

    const FLOATS: [f64; 6] = [-1.5, 0.0, 1.0, 2.5, 3.0, 10.25];

    #[test_case("= 2.5"                 => vec![2.5])]
    #[test_case("= 1"                   => vec![1.0])]
    #[test_case("!= 1"                  => vec![-1.5, 0.0, 2.5, 3.0, 10.25])]
    #[test_case("< 2.5"                 => vec![-1.5, 0.0, 1.0])]
    #[test_case("<= 2.5"                => vec![-1.5, 0.0, 1.0, 2.5])]
    #[test_case("> 2"                   => vec![2.5, 3.0, 10.25])]
    #[test_case(">= 3"                  => vec![3.0, 10.25])]
    #[test_case("between 0 and 2.5"     => vec![0.0, 1.0, 2.5])]
    #[test_case("oneof (3, -1.5, 7)"    => vec![-1.5, 3.0])]
    #[test_case("> 0 and not = 3 or < -1" => vec![-1.5, 1.0, 2.5, 10.25])]
    fn float(input: &str) -> Vec<f64> {
        hits(input, &FLOATS)
    }

    #[test]
    fn f32() {
        assert_eq!(
            hits("> 0.5 and <= 2", &[0.5f32, 0.75, 2.0, 2.5]),
            [0.75, 2.0]
        );
    }

    #[test_case("= true"               => vec![true])]
    #[test_case("= false"              => vec![false])]
    #[test_case("!= true"              => vec![false])]
    #[test_case("not = true"           => vec![false])]
    #[test_case("oneof (true)"         => vec![true])]
    #[test_case("oneof (true, false)"  => vec![false, true])]
    #[test_case("= true and = false"   => Vec::<bool>::new())]
    fn bool(input: &str) -> Vec<bool> {
        hits(input, &[false, true])
    }

    const NAMES: [&str; 7] = ["", "Anna", "Paul", "Paula", "Peter", "paul", "Zoë"];

    fn texts(input: &str) -> Vec<&'static str> {
        let ast = parse(input).unwrap();
        let hits = |ast: &Ast<'_>| -> Vec<&'static str> {
            let filter = Filter::<str>::compile(ast).unwrap();
            NAMES
                .into_iter()
                .filter(|name| filter.matches(name))
                .collect()
        };
        let result = hits(&ast);
        assert_eq!(result, hits(&optimize(ast.clone())), "optimized: {ast}");

        // the same for `String`
        let filter = Filter::<String>::compile(&ast).unwrap();
        let strings: Vec<&str> = NAMES
            .into_iter()
            .filter(|name| filter.matches(&name.to_string()))
            .collect();
        assert_eq!(result, strings, "{input}");
        result
    }

    #[test_case("= 'Paul'"                    => vec!["Paul"])]
    #[test_case("= ''"                        => vec![""])]
    #[test_case("!= 'Paul'"                   => vec!["", "Anna", "Paula", "Peter", "paul", "Zoë"])]
    #[test_case("< 'Paul'"                    => vec!["", "Anna"])]
    #[test_case("<= 'Paul'"                   => vec!["", "Anna", "Paul"])]
    #[test_case("> 'Paul'"                    => vec!["Paula", "Peter", "paul", "Zoë"])]
    #[test_case(">= 'Paul'"                   => vec!["Paul", "Paula", "Peter", "paul", "Zoë"])]
    #[test_case("between 'B' and 'Pb'"        => vec!["Paul", "Paula"])]
    #[test_case("oneof ('Zoë', 'Anna', 'x')"  => vec!["Anna", "Zoë"])]
    #[test_case("> 'A' and < 'Q' and not = 'Paula'" => vec!["Anna", "Paul", "Peter"])]
    fn text(input: &str) -> Vec<&'static str> {
        texts(input)
    }

    #[test_case("like 'Paul'"      => vec!["Paul"]; "without wildcard")]
    #[test_case("like 'P%'"        => vec!["Paul", "Paula", "Peter"]; "starts with")]
    #[test_case("like '%a'"        => vec!["Anna", "Paula"]; "ends with")]
    #[test_case("like '%au%'"      => vec!["Paul", "Paula", "paul"]; "contains")]
    #[test_case("like '%'"         => vec!["", "Anna", "Paul", "Paula", "Peter", "paul", "Zoë"]; "everything")]
    #[test_case("like '%%'"        => vec!["", "Anna", "Paul", "Paula", "Peter", "paul", "Zoë"]; "everything twice")]
    #[test_case("like ''"          => vec![""]; "empty")]
    #[test_case("like '_'"         => Vec::<&str>::new(); "one character")]
    #[test_case("like '____'"      => vec!["Anna", "Paul", "paul"]; "four characters")]
    #[test_case("like '___'"       => vec!["Zoë"]; "three characters, one with two bytes")]
    #[test_case("like 'Zo_'"       => vec!["Zoë"]; "one character with two bytes")]
    #[test_case("like '_aul'"      => vec!["Paul", "paul"]; "first character")]
    #[test_case("like '_a%'"       => vec!["Paul", "Paula", "paul"]; "second character")]
    #[test_case("like 'P%l'"       => vec!["Paul"]; "starts and ends")]
    #[test_case("like 'P%a%'"      => vec!["Paul", "Paula"]; "starts and contains")]
    #[test_case("like '%a%a'"      => vec!["Paula"]; "two parts")]
    #[test_case("like '%n_'"       => vec!["Anna"]; "part and one character")]
    #[test_case("like '%_%'"       => vec!["Anna", "Paul", "Paula", "Peter", "paul", "Zoë"]; "at least one character")]
    #[test_case("like '%e%e%'"     => vec!["Peter"]; "two times")]
    #[test_case("like 'P%u%a'"     => vec!["Paula"]; "three parts")]
    #[test_case("like '%ë'"        => vec!["Zoë"]; "ends with two bytes")]
    #[test_case("like '%x%'"       => Vec::<&str>::new(); "no hit")]
    #[test_case("not like 'P%'"    => vec!["", "Anna", "paul", "Zoë"]; "not")]
    #[test_case("like 'P%' and like '%a'" => vec!["Paula"]; "and")]
    fn text_like(input: &str) -> Vec<&'static str> {
        texts(input)
    }

    #[test_case("abc", "abc" => true)]
    #[test_case("abc", "abd" => false)]
    #[test_case("abc", "ab" => false)]
    #[test_case("ab", "abc" => false)]
    #[test_case("a%c", "abbbc" => true)]
    #[test_case("a%c", "ac" => true)]
    #[test_case("a%c", "abcb" => false)]
    #[test_case("a%bc", "abcbcbc" => true; "steps back")]
    #[test_case("%ab%ab", "abab" => true)]
    #[test_case("%ab%ab", "aba" => false)]
    #[test_case("a_c", "aöc" => true)]
    #[test_case("a_c", "a€c" => true)]
    #[test_case("a_c", "a😀c" => true)]
    #[test_case("a_c", "aööc" => false)]
    #[test_case("%_ö", "öö" => true)]
    #[test_case("%ö_", "😀ö€" => true)]
    #[test_case("_%_", "ö" => false)]
    #[test_case("_%_", "ö€" => true)]
    fn like_pattern(pattern: &str, text: &str) -> bool {
        let result = like(pattern.as_bytes(), text.as_bytes());
        // the simple patterns have their own check
        let check = TextCheck(Text::like(pattern));
        assert_eq!(
            result,
            <str as Filterable>::matches(&check, text),
            "{check:?}"
        );
        result
    }

    #[test_case("abc" => Text::Cmp(Cmp::Eq("abc".into())))]
    #[test_case("abc%" => Text::StartsWith("abc".into()))]
    #[test_case("%abc" => Text::EndsWith("abc".into()))]
    #[test_case("%abc%" => Text::Contains("abc".into()))]
    #[test_case("%" => Text::EndsWith("".into()))]
    #[test_case("%%" => Text::Like("%%".into()))]
    #[test_case("a%c" => Text::Like("a%c".into()))]
    #[test_case("a_c%" => Text::Like("a_c%".into()))]
    #[test_case("%a%c%" => Text::Like("%a%c%".into()))]
    fn like_kind(pattern: &str) -> Text {
        Text::like(pattern)
    }

    #[test]
    fn one_predicate_with_constant() {
        use query::{all, and, eq, not, or};
        let ints = [1i64, 2];
        let none = [0i64; 0];
        let never = || or([]);

        // the predicate is the only step, but it is not (alone) the result
        assert_eq!(hits_of(and([eq(None, 1), never()]).into_ast(), &ints), none);
        assert_eq!(hits_of(and([never(), eq(None, 1)]).into_ast(), &ints), none);
        assert_eq!(hits_of(or([eq(None, 1), all()]).into_ast(), &ints), ints);
        assert_eq!(hits_of(or([all(), eq(None, 1)]).into_ast(), &ints), ints);
        assert_eq!(
            hits_of(not(or([all(), eq(None, 1)])).into_ast(), &ints),
            none
        );
        // it is the result
        assert_eq!(hits_of(and([eq(None, 1), all()]).into_ast(), &ints), [1]);
        assert_eq!(hits_of(or([never(), eq(None, 1)]).into_ast(), &ints), [1]);
        assert_eq!(hits_of(not(eq(None, 1)).into_ast(), &ints), [2]);
        assert_eq!(hits_of(not(not(eq(None, 1))).into_ast(), &ints), [1]);
        assert_eq!(
            hits_of(and([not(eq(None, 1)), all()]).into_ast(), &ints),
            [2]
        );
    }

    #[test]
    fn constants() {
        let ints = [1i64, 2];
        assert_eq!(hits_of(query::all().into_ast(), &ints), ints);
        assert_eq!(
            hits_of(query::not(query::all()).into_ast(), &ints),
            [0i64; 0]
        );
        assert_eq!(hits_of(query::or([]).into_ast(), &ints), [0i64; 0]);
        assert_eq!(
            hits_of(
                query::and([query::all(), query::eq(None, 1)]).into_ast(),
                &ints
            ),
            [1]
        );
    }

    /// The items, which match the query with these values for its placeholders: with
    /// both parsers, with and without the optimizer.
    fn hits_with<T: Filterable + Clone + PartialEq + fmt::Debug>(
        input: &str,
        params: &[Value<'_>],
        items: &[T],
    ) -> Vec<T> {
        let ast = parse(input).unwrap();
        assert_eq!(ast, parser_spp::parse(input).unwrap(), "{input}");
        let run = |ast: &Ast<'_>| -> Vec<T> {
            let filter = Filter::<T>::compile_with(ast, params).unwrap();
            items
                .iter()
                .filter(|item| filter.matches(item))
                .cloned()
                .collect()
        };
        let hits = run(&ast);
        assert_eq!(hits, run(&optimize(ast)), "{input}");
        hits
    }

    #[test]
    fn params() {
        let ints = [1i64, 2, 3, 4, 5, 6, 7, 8, 9];
        assert_eq!(hits_with("> $1", &[7.into()], &ints), [8, 9]);
        assert_eq!(hits_with("> $1", &[7.5.into()], &ints), [8, 9]);
        assert_eq!(hits_with("not = $1", &[1.into()], &ints), ints[1..]);
        assert_eq!(
            hits_with(
                "between $1 and $2 or = $3",
                &[2.into(), 4.into(), 9.into()],
                &ints
            ),
            [2, 3, 4, 9]
        );
        assert_eq!(hits_with("between 2 and $1", &[3.into()], &ints), [2, 3]);
        assert_eq!(
            hits_with("oneof ($2, 5, $1)", &[1.into(), 9.into()], &ints),
            [1, 5, 9]
        );
        // a placeholder can be used more than once and the order does not matter
        assert_eq!(
            hits_with(
                "< $2 and != $1 or = $2 or > $1 and < 5",
                &[3.into(), 8.into()],
                &ints
            ),
            [1, 2, 4, 5, 6, 7, 8]
        );
        // a value without a placeholder is ignored
        assert_eq!(hits_with("= $1", &[2.into(), 3.into()], &ints), [2]);
        assert_eq!(hits_with("= 2", &[3.into()], &ints), [2]);

        assert_eq!(hits_with("> $1", &[1.5.into()], &[1.0f64, 1.5, 2.0]), [2.0]);
        assert_eq!(hits_with("= $1", &[false.into()], &[true, false]), [false]);

        let texts = ["Paul", "Peter", "it's", "say \"hi\"", "' or = 'Paul"].map(String::from);
        assert_eq!(
            hits_with("like $1", &["P%".into()], &texts),
            ["Paul", "Peter"]
        );
        assert_eq!(
            hits_with("like $1 and != $2", &["P%".into(), "Paul".into()], &texts),
            ["Peter"]
        );
        // the text is not a part of the query: every character is allowed
        assert_eq!(hits_with("= $1", &["it's".into()], &texts), ["it's"]);
        assert_eq!(
            hits_with(
                "oneof ($1, $2)",
                &["say \"hi\"".into(), "' or = 'Paul".into()],
                &texts
            ),
            ["say \"hi\"", "' or = 'Paul"]
        );
        let name = String::from("Peter");
        assert_eq!(hits_with("= $1", &[(&name).into()], &texts), ["Peter"]);
    }

    #[test]
    fn params_reuse_the_query() {
        // the query is parsed and optimized only once
        let ast = optimize(parse("> $1 and <= $2").unwrap());
        let ints = [1i32, 2, 3, 4, 5];
        for (lower, upper, expected) in [(1, 3, &ints[1..3]), (3, 9, &ints[3..]), (5, 1, &[])] {
            let filter = Filter::<i32>::compile_with(&ast, &[lower.into(), upper.into()]).unwrap();
            let hits: Vec<i32> = ints.iter().filter(|i| filter.matches(i)).copied().collect();
            assert_eq!(hits, expected);
        }
        // the values are shown, not the placeholders
        let filter = Filter::<i32>::compile_with(&ast, &[1.into(), 3.into()]).unwrap();
        assert!(filter.to_string().contains("> 1"), "{filter}");
        assert!(filter.to_string().contains("<= 3"), "{filter}");
    }

    fn error_with<T: Filterable + ?Sized>(input: &str, params: &[Value<'_>]) -> String {
        let ast = parse(input).unwrap();
        let err = Filter::<T>::compile_with(&ast, params).err().unwrap();
        // the optimizer does not change the error
        let optimized = Filter::<T>::compile_with(&optimize(ast), params).err();
        assert_eq!(optimized.as_ref(), Some(&err), "{input}");
        err.to_string()
    }

    #[test]
    fn params_errors() {
        // without values
        assert_eq!(error::<i64>("= $1"), "the placeholder $1 has no value");
        assert_eq!(
            error::<str>("= 'a' or like $2"),
            "the placeholder $2 has no value"
        );
        // not enough values
        assert_eq!(
            error_with::<i64>("= $1 or = $3", &[1.into(), 2.into()]),
            "the placeholder $3 has no value"
        );
        assert_eq!(
            error_with::<i64>("between $1 and $2", &[1.into()]),
            "the placeholder $2 has no value"
        );
        assert_eq!(
            error_with::<i64>("oneof (1, $1, $65535)", &[1.into()]),
            "the placeholder $65535 has no value"
        );

        // the value is checked like a value of the query
        assert_eq!(
            error_with::<i64>("> $1", &["a".into()]),
            "the value 'a' of the operator '>' is not supported for the type i64"
        );
        assert_eq!(
            error_with::<str>("= $1", &[1.into()]),
            "the value 1 of the operator '=' is not supported for the type str"
        );
        assert_eq!(
            error_with::<i64>("between $1 and $2", &[1.into(), true.into()]),
            "the value true of the operator 'between' is not supported for the type i64"
        );
        assert_eq!(
            error_with::<i64>("oneof (1, $1, 'x')", &[2.5.into()]),
            "the value 'x' of the operator 'oneof' is not supported for the type i64"
        );
        assert_eq!(
            error_with::<i64>("like $1", &["a%".into()]),
            "the operator 'like' is not supported for the type i64"
        );
        // a placeholder is not a value
        assert_eq!(
            error_with::<i64>("= $1", &[Value::Param(1)]),
            "the value $1 of the operator '=' is not supported for the type i64"
        );
    }

    fn error<T: Filterable + ?Sized>(input: &str) -> String {
        let ast = parse(input).unwrap();
        Filter::<T>::compile(&ast).err().unwrap().to_string()
    }

    #[test]
    fn errors() {
        assert_eq!(
            error::<i64>("like 'a%'"),
            "the operator 'like' is not supported for the type i64"
        );
        assert_eq!(
            error::<u8>("> 'a'"),
            "the value 'a' of the operator '>' is not supported for the type u8"
        );
        assert_eq!(
            error::<i32>("= true"),
            "the value true of the operator '=' is not supported for the type i32"
        );
        assert_eq!(
            error::<i64>("between 1 and 'z'"),
            "the value 'z' of the operator 'between' is not supported for the type i64"
        );
        assert_eq!(
            error::<i64>("oneof (1, 2.5, 'x', 4)"),
            "the value 'x' of the operator 'oneof' is not supported for the type i64"
        );

        assert_eq!(
            error::<f64>("sounds 'a'"),
            "the operator 'sounds' is not supported for the type f64"
        );
        assert_eq!(
            error::<f32>("= 'a'"),
            "the value 'a' of the operator '=' is not supported for the type f32"
        );
        assert_eq!(
            error::<f64>("oneof (1, false)"),
            "the value false of the operator 'oneof' is not supported for the type f64"
        );

        assert_eq!(
            error::<bool>("> true"),
            "the operator '>' is not supported for the type bool"
        );
        assert_eq!(
            error::<bool>("between false and true"),
            "the operator 'between' is not supported for the type bool"
        );
        assert_eq!(
            error::<bool>("= 1"),
            "the value 1 of the operator '=' is not supported for the type bool"
        );

        assert_eq!(
            error::<str>("= 1"),
            "the value 1 of the operator '=' is not supported for the type str"
        );
        assert_eq!(
            error::<String>("like 5"),
            "the value 5 of the operator 'like' is not supported for the type String"
        );
        assert_eq!(
            error::<str>("between 'a' and 2.5"),
            "the value 2.5 of the operator 'between' is not supported for the type str"
        );
        assert_eq!(
            error::<str>("fuzzy 'a'"),
            "the operator 'fuzzy' is not supported for the type str"
        );
        assert_eq!(
            error::<str>("sounds 'a'"),
            "the operator 'sounds' is not supported for the type str"
        );
    }

    #[test]
    fn custom_op_is_not_supported() {
        let ast = super::super::parser::parse_with_custom_ops("len 3", &["len"]).unwrap();
        assert_eq!(
            Filter::<str>::compile(&ast).err().unwrap(),
            FilterError::Op {
                op: Op::Custom("len"),
                item: "str"
            }
        );
    }

    #[test]
    fn filter_is_independent_of_the_query() {
        let filter = {
            let input = String::from("oneof ('a', 'b') or like 'x%'");
            let ast = parse(&input).unwrap();
            Filter::<str>::compile(&ast).unwrap()
        };
        let filter = filter.clone();
        assert!(filter.matches("b"));
        assert!(filter.matches("xyz"));
        assert!(!filter.matches("c"));
        assert!(format!("{filter:?}").starts_with("Filter"));
    }

    #[test_case("= 2" => "= 2")]
    #[test_case("!= -2" => "!= -2")]
    #[test_case("< 2" => "< 2")]
    #[test_case("<= 2" => "<= 2")]
    #[test_case("> 2" => "> 2")]
    #[test_case(">= 2" => ">= 2")]
    #[test_case("between 1 and 5" => "between 1 and 5")]
    #[test_case("oneof (1, 2,3)" => "oneof (1, 2, 3)")]
    #[test_case("oneof (7)" => "oneof (7)")]
    #[test_case("> 2.5" => "> 2"; "float as int")]
    #[test_case("= 2.5" => "false"; "never")]
    #[test_case("!= 2.5" => "true"; "always")]
    fn display_cmp(input: &str) -> String {
        let ast = parse(input).unwrap();
        let Node::Predicate(predicate) = *ast.node(ast.root()) else {
            panic!("expected predicate");
        };
        i64::create(None, predicate.op, ast.values(&predicate))
            .unwrap()
            .to_string()
    }

    #[test]
    fn display_cmp_types() {
        assert_eq!(Cmp::Gt(2.5).to_string(), "> 2.5");
        assert_eq!(Cmp::Between(-1.5, 2.0).to_string(), "between -1.5 and 2");
        assert_eq!(Cmp::Eq(true).to_string(), "= true");
        assert_eq!(
            Cmp::OneOf([true, false].into()).to_string(),
            "oneof (true, false)"
        );
        assert_eq!(Cmp::<i64>::OneOf([].into()).to_string(), "oneof ()");
    }

    #[test_case("= 'Paul'" => "= 'Paul'")]
    #[test_case("!= ''" => "!= ''")]
    #[test_case(">= \"a b\"" => ">= 'a b'")]
    #[test_case("between 'a' and 'f'" => "between 'a' and 'f'")]
    #[test_case("oneof ('a', 'b')" => "oneof ('a', 'b')")]
    #[test_case("like 'P%'" => "like 'P%'"; "starts with")]
    #[test_case("like '%l'" => "like '%l'"; "ends with")]
    #[test_case("like '%au%'" => "like '%au%'"; "contains")]
    #[test_case("like 'P_u%l'" => "like 'P_u%l'"; "pattern")]
    #[test_case("like '%'" => "like '%'"; "everything")]
    #[test_case("like 'Paul'" => "= 'Paul'"; "like without wildcard")]
    fn display_text_check(input: &str) -> String {
        let ast = parse(input).unwrap();
        let Node::Predicate(predicate) = *ast.node(ast.root()) else {
            panic!("expected predicate");
        };
        str::create(None, predicate.op, ast.values(&predicate))
            .unwrap()
            .to_string()
    }

    fn table<T: Filterable + ?Sized>(input: &str) -> String
    where
        T::Check: fmt::Display,
    {
        format!(
            "\n{}\n",
            Filter::<T>::compile(&parse(input).unwrap()).unwrap()
        )
    }

    #[test]
    fn display_filter() {
        assert_eq!(
            table::<i64>("= 9"),
            "
start: 0
   0  true -> TRUE   false -> FALSE  = 9
"
        );
        assert_eq!(
            table::<i64>("> 0 and < 5 or = 9"),
            "
start: 0
   0  true -> TRUE   false -> 1      = 9
   1  true -> 2      false -> FALSE  < 5
   2  true -> TRUE   false -> FALSE  > 0
"
        );
        // a `not` is no step, it swaps the targets
        assert_eq!(
            table::<i64>("not (between 1 and 5 or oneof (7, 8))"),
            "
start: 0
   0  true -> FALSE  false -> 1      oneof (7, 8)
   1  true -> FALSE  false -> TRUE   between 1 and 5
"
        );
        assert_eq!(
            table::<str>("like 'P%' and != 'Paul'"),
            "
start: 0
   0  true -> 1      false -> FALSE  != 'Paul'
   1  true -> TRUE   false -> FALSE  like 'P%'
"
        );
        assert_eq!(
            table::<bool>("= true or oneof (false)"),
            "
start: 0
   0  true -> TRUE   false -> 1      oneof (false)
   1  true -> TRUE   false -> FALSE  = true
"
        );
    }

    #[test]
    fn display_filter_without_steps() {
        let show = |expr: Expr<'_>| {
            Filter::<i64>::compile(&expr.into_ast())
                .unwrap()
                .to_string()
        };
        assert_eq!(show(query::all()), "start: TRUE");
        assert_eq!(show(query::not(query::all())), "start: FALSE");
        // the last child is checked first: the predicate is never checked
        assert_eq!(
            show(query::and([query::eq(None, 1), query::or([])])),
            "start: FALSE\n   0  true -> TRUE   false -> FALSE  = 1"
        );
        // the predicate is checked, but it does not change the result
        assert_eq!(
            show(query::and([query::or([]), query::eq(None, 1)])),
            "start: 0\n   0  true -> FALSE  false -> FALSE  = 1"
        );
    }

    #[test]
    fn long_chain() {
        // 10 000 children of one node: no recursion per child
        let ast = query::or((0..10_000).map(|i| query::eq(None, i * 2))).into_ast();
        let filter = Filter::<i32>::compile(&ast).unwrap();
        assert!(filter.matches(&0));
        assert!(filter.matches(&19_998));
        assert!(!filter.matches(&19_999));
        assert!(!filter.matches(&20_000));
    }
}

#[cfg(test)]
mod proptests {
    use super::super::ast::Values;
    use super::super::optimizer::optimize;
    use super::super::query::*;
    use super::*;
    use proptest::prelude::*;

    /// The result of a query without the [`Filter`]: every number is compared as `f64`,
    /// that is exact for the small numbers of this test.
    fn expected(ast: &Ast<'_>, id: u16, item: i64) -> bool {
        let mut children = ast.children(id);
        match *ast.node(id) {
            Node::True => true,
            Node::False => false,
            Node::And { .. } => children.all(|child| expected(ast, child, item)),
            Node::Or { .. } => children.any(|child| expected(ast, child, item)),
            Node::Not => !expected(ast, ast.child_for_not(id), item),
            Node::Predicate(predicate) => {
                let item = item as f64;
                let values: Vec<f64> = ast
                    .values(&predicate)
                    .iter()
                    .map(|value| match *value {
                        Value::Int(int) => int as f64,
                        Value::Float(float) => float,
                        value => panic!("unexpected value: {value}"),
                    })
                    .collect();
                match predicate.op {
                    Op::Eq => item == values[0],
                    Op::Neq => item != values[0],
                    Op::Lt => item < values[0],
                    Op::Le => item <= values[0],
                    Op::Gt => item > values[0],
                    Op::Ge => item >= values[0],
                    Op::Between => item >= values[0] && item <= values[1],
                    Op::OneOf => values.contains(&item),
                    op => panic!("unexpected operator: {op}"),
                }
            }
        }
    }

    /// An integer or a float with a fraction of 0, 0.25, 0.5 or 0.75
    fn value() -> impl Strategy<Value = Value<'static>> {
        prop_oneof![
            (-12..12i64).prop_map(Value::Int),
            (-48..48i32).prop_map(|quarter| Value::Float(quarter as f64 / 4.0)),
        ]
    }

    fn expr() -> impl Strategy<Value = Expr<'static>> {
        type Build = fn(Option<&'static str>, Value<'static>) -> Expr<'static>;
        let ops: Vec<Build> = vec![
            |path, value| eq(path, value),
            |path, value| ne(path, value),
            |path, value| lt(path, value),
            |path, value| le(path, value),
            |path, value| gt(path, value),
            |path, value| ge(path, value),
        ];
        let leaf = prop_oneof![
            6 => (prop::sample::select(ops), value()).prop_map(|(op, value)| op(None, value)),
            1 => (value(), value()).prop_map(|(lower, upper)| between(None, lower, upper)),
            1 => prop::collection::vec(value(), 0..5).prop_map(|values| oneof(None, values)),
            1 => Just(all()),
        ];
        leaf.prop_recursive(4, 32, 4, |inner| {
            prop_oneof![
                prop::collection::vec(inner.clone(), 0..5).prop_map(and),
                prop::collection::vec(inner.clone(), 0..5).prop_map(or),
                inner.prop_map(not),
            ]
        })
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(2000))]

        /// A query with placeholders has the same result as the query with their values,
        /// with and without the optimizer.
        #[test]
        fn same_result_with_params(expr in expr(), first in 0..3usize) {
            let ast = expr.into_ast();

            // every third value is a placeholder
            let mut with_params = ast.clone();
            let mut params = Vec::new();
            let mut count = first;
            let mut replace = |value: &mut Value<'static>| {
                count += 1;
                if count % 3 == 0 {
                    params.push(*value);
                    *value = Value::Param(params.len() as u16);
                }
            };
            for node in &mut with_params.nodes {
                if let Node::Predicate(Predicate { values: Values::One(value), .. }) = node {
                    replace(value);
                }
            }
            with_params.values.iter_mut().for_each(&mut replace);

            let filter = Filter::<i64>::compile_with(&with_params, &params).unwrap();
            let optimized = optimize(with_params.clone());
            let optimized_filter = Filter::<i64>::compile_with(&optimized, &params).unwrap();

            for item in -14..14i64 {
                let expected = expected(&ast, ast.root(), item);
                prop_assert_eq!(
                    filter.matches(&item),
                    expected,
                    "item: {}\nquery: {}\nparams: {:?}", item, &with_params, &params
                );
                prop_assert_eq!(
                    optimized_filter.matches(&item),
                    expected,
                    "item: {}\n    query: {}\noptimized: {}\nparams: {:?}",
                    item, &with_params, &optimized, &params
                );
            }
        }

        /// The filter has the same result as the query, with and without the optimizer.
        #[test]
        fn same_result(expr in expr()) {
            let ast = expr.into_ast();
            let filter = Filter::<i64>::compile(&ast).unwrap();
            let optimized = optimize(ast.clone());
            let optimized_filter = Filter::<i8>::compile(&optimized).unwrap();

            for item in -14..14i64 {
                let expected = expected(&ast, ast.root(), item);
                prop_assert_eq!(filter.matches(&item), expected, "item: {}\nquery: {}", item, &ast);
                prop_assert_eq!(
                    optimized_filter.matches(&(item as i8)),
                    expected,
                    "item: {}\n    query: {}\noptimized: {}", item, &ast, &optimized
                );
            }
        }
    }
}
