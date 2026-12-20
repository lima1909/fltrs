//! A query, which is built with functions instead of parsing a string.
//!
//! The result is the same [`Ast`] as the result of the parsers, so it can be used
//! in the same way, with and without the optimizer:
//!
//! ```
//! use fltrs::ng::parser::{parser::parse, query::*};
//!
//! let query = and([
//!     or([eq("name", "Paul"), like("name", "Pe%")]),
//!     between("age", 18, 67),
//!     not(oneof("city", ["Berlin", "Hamburg"])),
//! ]);
//!
//! let ast = parse(
//!     "(name = 'Paul' or name like 'Pe%') and age between 18 and 67 \
//!      and not city oneof ('Berlin', 'Hamburg')",
//! )
//! .unwrap();
//! assert_eq!(query.into_ast(), ast);
//! ```
//!
//! The path of a predicate is optional, `None` means the item itself: `gt(None, 5)` is `> 5`.
//!
//! The functions return an [`Expr`] and [`Expr::into_ast`] creates the [`Ast`]. A query of a
//! parser can be a part of the query: `and([parse("name = 'Paul'")?.into(), gt("age", 18)])`.
//!
//! # Allocations
//!
//! A predicate is not a tree: it has no list of nodes and it needs no allocation
//! (only `oneof` has a list, for its values). Only `and`, `or`, `xor` and `not` create a list,
//! `and` / `or` / `xor` one for all their children. The nodes of an [`Ast`] are in postorder, so
//! a list is already a part of the result and nothing is translated at the end.
//!
//! # Panics
//!
//! The nodes and the values of `oneof` and `between` of an [`Ast`] are counted with `u16`.
//! [`Expr::into_ast`] panics, if the query has more than [`MAX_VALUES`] nodes or more than
//! [`MAX_VALUES`] values. A query of this size is not written by hand, so the caller is
//! responsible for the limit, if the query is built from data, which is not trusted
//! (for example a list of ids for [`oneof`]).
//!
//! The nesting of `and`, `or`, `xor` and `not` is not limited. The tree is read with recursion
//! (for example by the optimizer), so a query, which is nested very deep (some thousand
//! levels), overflows the stack. That is not a panic, it aborts the process.
use super::ast::{Ast, Node, Op, Predicate, Value, Values};
use std::ops::Not;

/// The most nodes of a query and the most values of all `oneof` and `between` of a query
/// together, more are a panic of [`Expr::into_ast`].
pub const MAX_VALUES: usize = u16::MAX as usize;

/// A part of a query: a predicate or parts, which are combined with [`and`], [`or`], [`xor`]
/// and [`not()`]. [`Expr::into_ast`] creates the [`Ast`].
#[derive(Debug, PartialEq, Clone)]
pub struct Expr<'a>(Repr<'a>);

#[derive(Debug, PartialEq, Clone)]
enum Repr<'a> {
    /// A predicate with one value or a constant: no list.
    Leaf(Node<'a>),
    /// `between`: the two values need no list.
    Between(Option<&'a str>, [Value<'a>; 2]),
    /// `oneof`: only the list of the values.
    OneOf(Option<&'a str>, Vec<Value<'a>>),
    /// `and`, `or`, `xor` or `not`: the nodes in postorder, like the nodes of the [`Ast`].
    /// The counters of the nodes are only valid, if the limits are kept,
    /// that is checked by [`Expr::into_ast`].
    Tree(Ast<'a>),
}

impl<'a> Expr<'a> {
    /// Creates the [`Ast`]: the same as the result of the parsers for the same query.
    ///
    /// # Panics
    ///
    /// Panics, if the query has more than [`MAX_VALUES`] nodes or more than [`MAX_VALUES`]
    /// values of `oneof` and `between`: see the [module](self#panics).
    #[track_caller]
    pub fn into_ast(self) -> Ast<'a> {
        let ast = self.into_tree(1);
        assert!(
            ast.nodes.len() <= MAX_VALUES && ast.values.len() <= MAX_VALUES,
            "the query is too big: {} nodes and {} values, \
             the maximum are {MAX_VALUES} nodes and {MAX_VALUES} values",
            ast.nodes.len(),
            ast.values.len()
        );
        ast
    }

    /// The nodes as list: a predicate gets a list for `capacity` nodes.
    fn into_tree(self, capacity: usize) -> Ast<'a> {
        match self.0 {
            Repr::Tree(ast) => ast,
            repr => {
                let mut ast = Ast {
                    nodes: Vec::with_capacity(capacity),
                    values: Vec::new(),
                };
                Expr(repr).write_into(&mut ast);
                ast
            }
        }
    }

    /// The number of the nodes.
    fn size(&self) -> usize {
        match &self.0 {
            Repr::Tree(ast) => ast.nodes.len(),
            _ => 1,
        }
    }

    /// Writes the nodes behind the nodes of `ast`.
    #[inline]
    fn write_into(self, ast: &mut Ast<'a>) {
        // wrapping: a query, which is too big, is a panic of `into_ast`, not here
        match self.0 {
            Repr::Leaf(node) => ast.nodes.push(node),
            Repr::Between(path, values) => {
                let pos = ast.values.len() as u16;
                ast.values.extend_from_slice(&values);
                ast.nodes.push(Node::Predicate(Predicate {
                    path,
                    op: Op::Between,
                    values: Values::Many { pos, len: 2 },
                }));
            }
            Repr::OneOf(path, values) => {
                let (pos, len) = (ast.values.len() as u16, values.len() as u16);
                if ast.values.is_empty() {
                    // the list is not copied
                    ast.values = values;
                } else {
                    ast.values.extend_from_slice(&values);
                }
                ast.nodes.push(Node::Predicate(Predicate {
                    path,
                    op: Op::OneOf,
                    values: Values::Many { pos, len },
                }));
            }
            // The nodes refer to each other only by their distance, so they are copied as
            // one block. Only the positions of the values must be moved, if both have values.
            Repr::Tree(mut other) => {
                let start = ast.nodes.len();
                ast.nodes.extend_from_slice(&other.nodes);

                if other.values.is_empty() {
                    // no `oneof` and no `between`: nothing to do
                } else if ast.values.is_empty() {
                    // the positions stay the same and the list is not copied
                    std::mem::swap(&mut ast.values, &mut other.values);
                } else {
                    let offset = ast.values.len() as u16;
                    for node in &mut ast.nodes[start..] {
                        if let Node::Predicate(Predicate {
                            values: Values::Many { pos, .. },
                            ..
                        }) = node
                        {
                            *pos = pos.wrapping_add(offset);
                        }
                    }
                    ast.values.extend_from_slice(&other.values);
                }
            }
        }
    }

    /// One node with all children: `and` or `or`.
    fn junction(kind: Kind, children: impl IntoIterator<Item = Expr<'a>>) -> Self {
        let mut children = children.into_iter();
        let Some(first) = children.next() else {
            // nothing to check: `and` matches every item, `or` and `xor` match no item
            return Expr(Repr::Leaf(match kind {
                Kind::And => Node::True,
                Kind::Or | Kind::Xor => Node::False,
            }));
        };
        // one child needs no node
        let Some(second) = children.next() else {
            return first;
        };

        // one allocation for all children: exact, if the other children are predicates
        let capacity = first.size() + second.size() + children.size_hint().0 + 1;
        let mut ast = Ast {
            nodes: Vec::with_capacity(capacity),
            values: Vec::new(),
        };
        first.write_into(&mut ast);
        second.write_into(&mut ast);
        let mut len: usize = 2;
        for child in children {
            child.write_into(&mut ast);
            len += 1;
        }

        // all nodes up to here are the nodes of the children
        let (len, size) = (len as u16, ast.nodes.len() as u16);
        ast.nodes.push(match kind {
            Kind::And => Node::And { len, size },
            Kind::Or => Node::Or { len, size },
            Kind::Xor => Node::Xor { len, size },
        });
        Expr(Repr::Tree(ast))
    }

    fn predicate(path: Option<&'a str>, op: Op, value: Value<'a>) -> Self {
        Expr(Repr::Leaf(Node::Predicate(Predicate {
            path,
            op,
            values: Values::One(value),
        })))
    }
}

/// A query of a parser as a part of a query: `and([parse("a = 1")?.into(), eq("b", 2)])`.
impl<'a> From<Ast<'a>> for Expr<'a> {
    fn from(ast: Ast<'a>) -> Self {
        Expr(Repr::Tree(ast))
    }
}

impl<'a> From<Expr<'a>> for Ast<'a> {
    fn from(expr: Expr<'a>) -> Self {
        expr.into_ast()
    }
}

#[derive(Clone, Copy)]
enum Kind {
    And,
    Or,
    Xor,
}

/// All children must match. The children can be any number of [`Expr`]:
/// no child matches every item (see [`all`]) and one child is the child itself.
///
/// A child, which is an `and` itself, stays its own node, like with parentheses in a query string.
pub fn and<'a>(children: impl IntoIterator<Item = Expr<'a>>) -> Expr<'a> {
    Expr::junction(Kind::And, children)
}

/// At least one child must match. The children can be any number of [`Expr`]:
/// no child matches no item and one child is the child itself.
///
/// A child, which is an `or` itself, stays its own node, like with parentheses in a query string.
pub fn or<'a>(children: impl IntoIterator<Item = Expr<'a>>) -> Expr<'a> {
    Expr::junction(Kind::Or, children)
}

/// An odd number of the children must match, with two children exactly one of them:
/// `xor([a, b, c])` is the same as `(a xor b) xor c`. The children can be any number of
/// [`Expr`]: no child matches no item and one child is the child itself.
///
/// A child, which is a `xor` itself, stays its own node, like with parentheses in a query string.
pub fn xor<'a>(children: impl IntoIterator<Item = Expr<'a>>) -> Expr<'a> {
    Expr::junction(Kind::Xor, children)
}

/// The child must not match: `not(eq("a", 1))` is `not a = 1`. The same as `!eq("a", 1)`.
pub fn not(child: Expr<'_>) -> Expr<'_> {
    // the child and the `not`, which is the node behind its child
    let mut ast = child.into_tree(2);
    ast.nodes.push(Node::Not);
    Expr(Repr::Tree(ast))
}

/// Matches every item, there is no filter.
pub const fn all<'a>() -> Expr<'a> {
    Expr(Repr::Leaf(Node::True))
}

/// `path = value`
pub fn eq<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Eq, value.into())
}

/// `path != value`
pub fn ne<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Neq, value.into())
}

/// `path < value`
pub fn lt<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Lt, value.into())
}

/// `path <= value`
pub fn le<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Le, value.into())
}

/// `path > value`
pub fn gt<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Gt, value.into())
}

/// `path >= value`
pub fn ge<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Ge, value.into())
}

/// `path like value`
pub fn like<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Like, value.into())
}

/// `path sounds value`: a phonetic search
pub fn sounds<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Sounds, value.into())
}

/// `path fuzzy value`
pub fn fuzzy<'a>(path: impl Into<Option<&'a str>>, value: impl Into<Value<'a>>) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Fuzzy, value.into())
}

/// `path oneof (values)`. Without a value no item matches.
pub fn oneof<'a, V: Into<Value<'a>>>(
    path: impl Into<Option<&'a str>>,
    values: impl IntoIterator<Item = V>,
) -> Expr<'a> {
    let values: Vec<Value<'a>> = values.into_iter().map(Into::into).collect();
    if values.is_empty() {
        // `oneof ()` is not a valid query, an empty list contains no value
        return Expr(Repr::Leaf(Node::False));
    }
    Expr(Repr::OneOf(path.into(), values))
}

/// `path between lower and upper`
pub fn between<'a>(
    path: impl Into<Option<&'a str>>,
    lower: impl Into<Value<'a>>,
    upper: impl Into<Value<'a>>,
) -> Expr<'a> {
    Expr(Repr::Between(path.into(), [lower.into(), upper.into()]))
}

/// A custom operator: `custom("name", "starts_with", "P")` is `name starts_with 'P'`.
pub fn custom<'a>(
    path: impl Into<Option<&'a str>>,
    op: &'static str,
    value: impl Into<Value<'a>>,
) -> Expr<'a> {
    Expr::predicate(path.into(), Op::Custom(op), value.into())
}

/// `!a` is `not a`.
impl<'a> Not for Expr<'a> {
    type Output = Expr<'a>;

    fn not(self) -> Self::Output {
        not(self)
    }
}

impl From<bool> for Value<'_> {
    fn from(value: bool) -> Self {
        Value::Bool(value)
    }
}

impl<'a> From<&'a str> for Value<'a> {
    fn from(value: &'a str) -> Self {
        Value::Text(value)
    }
}

impl<'a> From<&'a String> for Value<'a> {
    fn from(value: &'a String) -> Self {
        Value::Text(value)
    }
}

macro_rules! value_from {
    ($variant:ident: $($ty:ty),+) => {
        $(impl From<$ty> for Value<'_> {
            fn from(value: $ty) -> Self {
                Value::$variant(value.into())
            }
        })+
    };
}

value_from!(Int: i8, i16, i32, i64, u8, u16, u32);
value_from!(Float: f32, f64);

#[cfg(test)]
mod test {
    use super::super::{optimizer::optimize, parser, parser_spp};
    use super::*;
    use test_case::test_case;

    /// Both parsers must create the same tree for the query string.
    #[track_caller]
    fn check(expr: Expr<'_>, query: &str) {
        let ast = expr.into_ast();
        assert_eq!(ast, parser::parse(query).unwrap(), "{query}");
        assert_eq!(ast, parser_spp::parse(query).unwrap(), "{query}");
    }

    #[test]
    fn predicates() {
        check(eq("x", 1), "x = 1");
        check(ne("x", -1), "x != -1");
        check(lt("x", 1.5), "x < 1.5");
        check(le("x", -0.25), "x <= -0.25");
        check(gt("x", 1u8), "x > 1");
        check(ge("x", 1i64), "x >= 1");
        check(eq("ok", true), "ok = true");
        check(eq("name", "Paul"), "name = 'Paul'");
        check(eq("name", &String::from("Paul")), "name = 'Paul'");
        check(like("name", "P*"), "name like 'P*'");
        check(sounds("name", "Meier"), "name sounds 'Meier'");
        check(fuzzy("name", "Maier"), "name fuzzy 'Maier'");
        check(between("x", 1, 5), "x between 1 and 5");
        check(between("x", 1, 5.5), "x between 1 and 5.5");
        check(oneof("x", [1]), "x oneof (1)");
        check(oneof("x", vec![1, 2, 3]), "x oneof (1, 2, 3)");
        check(oneof("x", ["a", "b"]), "x oneof ('a', 'b')");
    }

    #[test]
    fn without_path() {
        check(gt(None, 5), "> 5");
        check(like(None, "P*"), "like 'P*'");
        check(between(None, "a", "f"), "between 'a' and 'f'");
        check(oneof(None, [1, 2]), "oneof (1, 2)");
        check(and([gt(None, 1), lt(None, 5)]), "> 1 and < 5");
    }

    #[test]
    fn custom_op() {
        const CUSTOM_OPS: &[&str] = &["starts_with"];

        let ast = custom("name", "starts_with", "P").into_ast();
        let query = "name starts_with 'P'";
        assert_eq!(
            ast,
            parser::parse_with_custom_ops(query, CUSTOM_OPS).unwrap()
        );

        let ast = not(custom(None, "starts_with", "P")).into_ast();
        let query = "not starts_with 'P'";
        assert_eq!(
            ast,
            parser_spp::parse_with_custom_ops(query, CUSTOM_OPS).unwrap()
        );
    }

    #[test]
    fn logic() {
        check(and([eq("a", 1), eq("b", 2)]), "a = 1 and b = 2");
        check(or([eq("a", 1), eq("b", 2)]), "a = 1 or b = 2");
        check(xor([eq("a", 1), eq("b", 2)]), "a = 1 xor b = 2");
        check(
            xor([eq("a", 1), eq("b", 2), eq("c", 3)]),
            "a = 1 xor b = 2 xor c = 3",
        );
        check(
            or([eq("a", 1), xor([eq("b", 2), and([eq("c", 3), eq("d", 4)])])]),
            "a = 1 or b = 2 xor c = 3 and d = 4",
        );
        check(
            xor([xor([eq("a", 1), eq("b", 2)]), not(eq("c", 3))]),
            "(a = 1 xor b = 2) xor not c = 3",
        );
        check(
            and([eq("a", 1), eq("b", 2), eq("c", 3)]),
            "a = 1 and b = 2 and c = 3",
        );
        check(
            or([eq("a", 1), and([eq("b", 2), eq("c", 3)])]),
            "a = 1 or b = 2 and c = 3",
        );
        check(
            and([or([eq("a", 1), eq("b", 2)]), eq("c", 3)]),
            "(a = 1 or b = 2) and c = 3",
        );
        check(not(eq("a", 1)), "not a = 1");
        check(not(not(eq("a", 1))), "not not a = 1");
        check(and([not(eq("a", 1)), eq("b", 2)]), "not a = 1 and b = 2");
        check(not(and([eq("a", 1), eq("b", 2)])), "not (a = 1 and b = 2)");
        check(
            and([
                or([eq("name", "Paul"), like("name", "Pe%")]),
                between("age", 18, 67),
                not(oneof("city", ["Berlin", "Hamburg"])),
            ]),
            "(name = 'Paul' or name like 'Pe%') and age between 18 and 67 \
             and not city oneof ('Berlin', 'Hamburg')",
        );
        // every kind of iterator
        check(or((1..=3).map(|i| eq("a", i))), "a = 1 or a = 2 or a = 3");
    }

    /// A nested node of the same kind stays its own node, like with parentheses.
    #[test]
    fn nested_is_not_flattened() {
        check(
            and([and([eq("a", 1), eq("b", 2)]), eq("c", 3)]),
            "(a = 1 and b = 2) and c = 3",
        );
        check(
            and([eq("a", 1), and([eq("b", 2), eq("c", 3)])]),
            "a = 1 and (b = 2 and c = 3)",
        );
        check(
            or([or([eq("a", 1), eq("b", 2)]), or([eq("c", 3), eq("d", 4)])]),
            "(a = 1 or b = 2) or (c = 3 or d = 4)",
        );
    }

    #[test]
    fn one_child_is_the_child() {
        check(and([eq("a", 1)]), "a = 1");
        check(or([between("a", 1, 5)]), "a between 1 and 5");
        check(xor([oneof("a", [1, 5])]), "a oneof (1, 5)");
        check(and([or([eq("a", 1), eq("b", 2)])]), "a = 1 or b = 2");
        check(and(Some(eq("a", 1))), "a = 1");
    }

    #[test]
    fn without_children() {
        // the parsers can not create constants, so the plan of the optimizer is compared
        assert_eq!(all().into_ast().to_string(), "true");
        assert_eq!(and([]).into_ast().to_string(), "true");
        assert_eq!(or([]).into_ast().to_string(), "false");
        assert_eq!(xor([]).into_ast().to_string(), "false");
        assert_eq!(oneof("a", [0i64; 0]).into_ast().to_string(), "false");

        let plan = |expr: Expr<'_>| optimize(expr.into_ast()).to_string();
        assert_eq!(plan(and([all(), eq("a", 1)])), "a = 1");
        assert_eq!(plan(or([all(), eq("a", 1)])), "true");
        assert_eq!(plan(not(all())), "false");
        assert_eq!(plan(and([eq("a", 1), oneof("b", [0i64; 0])])), "false");
        assert_eq!(plan(or([eq("a", 1), or([])])), "a = 1");
        assert_eq!(plan(xor([eq("a", 1), xor([])])), "a = 1");
        assert_eq!(plan(xor([eq("a", 1), all()])), "a != 1");
        assert_eq!(plan(xor([all(), all(), eq("a", 1)])), "a = 1");
        assert_eq!(plan(xor([all(), all(), all()])), "true");
        // a child, which is a constant after it is built
        assert_eq!(plan(xor([eq("a", 1), or([all(), eq("b", 2)])])), "a != 1");
        assert_eq!(
            plan(xor([
                and([eq("a", 1), eq("b", 2)]),
                or([all(), eq("c", 3)])
            ])),
            "(or a != 1 b != 2)"
        );
        // without a carrier for the `not`: the first child is the constant
        assert_eq!(
            plan(xor([
                or([all(), eq("c", 3)]),
                and([eq("a", 1), eq("b", 2)]),
            ])),
            "(not (and a = 1 b = 2))"
        );
    }

    /// `!` is the same as the function.
    #[test]
    fn not_operator() {
        check(!eq("a", 1), "not a = 1");
        check(!!between("a", 1, 2), "not not a between 1 and 2");
        check(!oneof("a", [1, 2]), "not a oneof (1, 2)");
        check(!and([eq("a", 1), eq("b", 2)]), "not (a = 1 and b = 2)");
        check(and([!eq("a", 1), eq("b", 2)]), "not a = 1 and b = 2");
        assert_eq!(!eq("a", 1), not(eq("a", 1)));
    }

    /// The values of `oneof` and `between` are in one list: the positions must be moved.
    #[test]
    fn many_values() {
        let expr = or([
            and([
                oneof("a", [1, 2, 3]),
                eq("b", 4),
                or([between("c", 5, 6), not(oneof("d", ["x", "y"]))]),
                between("e", 7.5, 8.5),
            ]),
            oneof("f", [9]),
            and([between("g", 10, 11), oneof("h", [12, 13])]),
        ]);
        let query = "a oneof (1, 2, 3) and b = 4 and (c between 5 and 6 or not d oneof ('x', 'y')) \
                     and e between 7.5 and 8.5 or f oneof (9) or (g between 10 and 11 and h oneof (12, 13))";
        check(expr.clone(), query);

        let ast = expr.into_ast();
        assert_eq!(ast.values.len(), 14);
        assert_eq!(
            ast.to_string(),
            "(or (and a oneof 1 2 3 b = 4 (or c between 5 6 (not d oneof 'x' 'y')) e between 7.5 8.5) \
             f oneof 9 (and g between 10 11 h oneof 12 13))"
        );

        // the first child has no values: the list of a later child is used as it is
        check(
            and([
                eq("a", 1),
                oneof("b", [2, 3]),
                between("c", 4, 5),
                oneof("d", [6]),
            ]),
            "a = 1 and b oneof (2, 3) and c between 4 and 5 and d oneof (6)",
        );
        check(
            or([
                eq("a", 1),
                and([eq("b", 2), between("c", 3, 4)]),
                oneof("d", [5]),
            ]),
            "a = 1 or (b = 2 and c between 3 and 4) or d oneof (5)",
        );
    }

    #[test]
    fn with_optimizer() {
        let expr = and([
            not(or([ne("a", 1), not(and([eq("b", 2), eq("c", 3)]))])),
            ge("d", 1),
            le("d", 5),
        ]);
        let query = "not (a != 1 or not (b = 2 and c = 3)) and d >= 1 and d <= 5";
        check(expr.clone(), query);
        assert_eq!(
            optimize(expr.into_ast()),
            optimize(parser::parse(query).unwrap())
        );
    }

    /// A long chain is one node.
    #[test]
    fn long_chain() {
        let ast = and((0..1_000).map(|i| eq("a", i))).into_ast();
        assert_eq!(
            *ast.node(ast.root()),
            Node::And {
                len: 1_000,
                size: 1_000
            }
        );
        // the number of the children is not known before
        let ast = or((0..1_000).filter(|i| i % 2 == 0).map(|i| eq("a", i))).into_ast();
        assert_eq!(
            *ast.node(ast.root()),
            Node::Or {
                len: 500,
                size: 500
            }
        );
    }

    /// The nesting is not limited.
    #[test]
    fn deep() {
        let expr = (0..500).fold(eq("a", 1), |expr, i| {
            not(and([eq("b", i), or([eq("c", i), expr])]))
        });
        let ast = expr.into_ast();
        assert_eq!(ast.nodes.len(), 1 + 500 * 5);
        // the tree can be read with recursion
        assert!(!ast.to_string().is_empty());
        assert!(!optimize(ast).to_string().is_empty());
    }

    /// A query of the parser can be a part of the query.
    #[test]
    fn with_parser() {
        let parsed =
            || parser_spp::parse("name = 'Paul' and city oneof ('Berlin', 'Bonn')").unwrap();
        check(
            parsed().into(),
            "name = 'Paul' and city oneof ('Berlin', 'Bonn')",
        );
        check(
            and([parsed().into(), gt("age", 18), oneof("zip", [1, 2])]),
            "(name = 'Paul' and city oneof ('Berlin', 'Bonn')) and age > 18 and zip oneof (1, 2)",
        );
        check(
            or([between("age", 18, 67), not(parsed().into())]),
            "age between 18 and 67 or not (name = 'Paul' and city oneof ('Berlin', 'Bonn'))",
        );
    }

    #[test]
    fn most_nodes() {
        // the root is the last of all nodes: u16::MAX nodes are possible
        let max = u16::MAX as usize - 1;
        let ast = or((0..max).map(|i| eq("a", i as i64))).into_ast();
        let root = ast.root();
        assert_eq!(root as usize, max);
        let (len, size) = (max as u16, max as u16);
        assert_eq!(*ast.node(root), Node::Or { len, size });
        assert_eq!(ast.children(root).len(), max);
        assert_eq!(ast.children(root).last(), Some(0));
    }

    // one node more
    #[test_case(|| or((0..MAX_VALUES).map(|i| eq("a", i as i64))) => panics "the query is too big: 65536 nodes and 0 values" ; "nodes")]
    #[test_case(|| (0..MAX_VALUES).fold(eq("a", 0), |expr, _| not(expr)) => panics "the query is too big: 65536 nodes and 0 values" ; "not")]
    // much more: the counters of the nodes are wrong, but `into_ast` knows the real number
    #[test_case(|| and((0..3 * MAX_VALUES).map(|i| eq("a", i as i64))) => panics "the query is too big: 196606 nodes and 0 values" ; "much more")]
    // one value more: in one list or in more lists
    #[test_case(|| oneof("a", 0..=MAX_VALUES as u32) => panics "the query is too big: 1 nodes and 65536 values" ; "values")]
    #[test_case(|| and([oneof("a", 0..MAX_VALUES as u32), between("b", 1, 2)]) => panics "the query is too big: 3 nodes and 65537 values" ; "values of two predicates")]
    #[test_case(|| or([between("b", 1, 2), oneof("a", 0..MAX_VALUES as u32), oneof("c", [1])]) => panics "the query is too big: 4 nodes and 65538 values" ; "values of three predicates")]
    fn too_big(query: fn() -> Expr<'static>) {
        let _ = query().into_ast();
    }

    #[test]
    fn most_values() {
        let ast = oneof("a", 0..MAX_VALUES as u32).into_ast();
        let Node::Predicate(predicate) = ast.node(ast.root()) else {
            panic!("expected a predicate");
        };
        assert_eq!(ast.values(predicate).len(), MAX_VALUES);
    }
}

#[cfg(test)]
mod proptests {
    use super::super::{parser, parser_spp};
    use super::*;
    use proptest::prelude::*;

    /// A value, which is written in the query string in the same way as it is shown.
    #[derive(Debug, Clone)]
    enum Val {
        Bool(bool),
        Int(i64),
        Float(f64),
        Text(String),
    }

    impl Val {
        fn value(&self) -> Value<'_> {
            match self {
                Val::Bool(b) => Value::Bool(*b),
                Val::Int(i) => Value::Int(*i),
                Val::Float(f) => Value::Float(*f),
                Val::Text(t) => Value::Text(t),
            }
        }

        fn query(&self) -> String {
            self.value().to_string()
        }
    }

    /// A query as tree: it is the source of the query string and of the [`Expr`].
    #[derive(Debug, Clone)]
    enum Tree {
        One(Option<String>, Op, Val),
        Between(Option<String>, Val, Val),
        OneOf(Option<String>, Vec<Val>),
        Not(Box<Tree>),
        And(Vec<Tree>),
        Or(Vec<Tree>),
        Xor(Vec<Tree>),
    }

    impl Tree {
        fn expr(&self) -> Expr<'_> {
            match self {
                Tree::One(path, op, value) => Expr::predicate(path.as_deref(), *op, value.value()),
                Tree::Between(path, lower, upper) => {
                    between(path.as_deref(), lower.value(), upper.value())
                }
                Tree::OneOf(path, values) => oneof(path.as_deref(), values.iter().map(Val::value)),
                Tree::Not(child) => not(child.expr()),
                Tree::And(children) => and(children.iter().map(Tree::expr)),
                Tree::Or(children) => or(children.iter().map(Tree::expr)),
                Tree::Xor(children) => xor(children.iter().map(Tree::expr)),
            }
        }

        fn query(&self) -> String {
            let path =
                |path: &Option<String>| path.as_ref().map_or(String::new(), |p| format!("{p} "));
            let chain = |children: &[Tree], op: &str| {
                let children: Vec<_> = children.iter().map(Tree::child_query).collect();
                children.join(op)
            };
            match self {
                Tree::One(p, op, value) => format!("{}{op} {}", path(p), value.query()),
                Tree::Between(p, lower, upper) => {
                    format!("{}between {} and {}", path(p), lower.query(), upper.query())
                }
                Tree::OneOf(p, values) => {
                    let values: Vec<_> = values.iter().map(Val::query).collect();
                    format!("{}oneof ({})", path(p), values.join(", "))
                }
                Tree::Not(child) => format!("not {}", child.child_query()),
                Tree::And(children) => chain(children, " and "),
                Tree::Or(children) => chain(children, " or "),
                Tree::Xor(children) => chain(children, " xor "),
            }
        }

        /// A child with children needs parentheses.
        fn child_query(&self) -> String {
            match self {
                Tree::And(_) | Tree::Or(_) | Tree::Xor(_) => format!("({})", self.query()),
                _ => self.query(),
            }
        }
    }

    fn val() -> impl Strategy<Value = Val> {
        prop_oneof![
            any::<bool>().prop_map(Val::Bool),
            any::<i64>().prop_map(Val::Int),
            // with a fraction, which is shown without an exponent
            (-100_000..100_000i32).prop_map(|i| Val::Float(i as f64 / 8.0)),
            "[a-z ä(),=\"]{0,5}".prop_map(Val::Text),
        ]
    }

    fn path() -> impl Strategy<Value = Option<String>> {
        // the prefix is never a keyword
        prop::option::weighted(0.8, "p[a-z0-9_]{0,4}")
    }

    fn predicate() -> impl Strategy<Value = Tree> {
        let op = prop::sample::select(vec![
            Op::Eq,
            Op::Neq,
            Op::Lt,
            Op::Le,
            Op::Gt,
            Op::Ge,
            Op::Like,
            Op::Sounds,
            Op::Fuzzy,
        ]);
        prop_oneof![
            4 => (path(), op, val()).prop_map(|(path, op, value)| Tree::One(path, op, value)),
            1 => (path(), val(), val()).prop_map(|(path, lower, upper)| Tree::Between(path, lower, upper)),
            1 => (path(), prop::collection::vec(val(), 1..5)).prop_map(|(path, values)| Tree::OneOf(path, values)),
        ]
    }

    fn tree() -> impl Strategy<Value = Tree> {
        predicate().prop_recursive(5, 48, 5, |inner| {
            prop_oneof![
                prop::collection::vec(inner.clone(), 2..6).prop_map(Tree::And),
                prop::collection::vec(inner.clone(), 2..6).prop_map(Tree::Or),
                prop::collection::vec(inner.clone(), 2..6).prop_map(Tree::Xor),
                inner.prop_map(|child| Tree::Not(Box::new(child))),
            ]
        })
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(2000))]

        /// The functions create the same tree as the parsers.
        #[test]
        fn same_as_parsers(tree in tree()) {
            let query = tree.query();
            let ast = parser::parse(&query);
            prop_assert!(ast.is_ok(), "{}: {:?}", query, ast);
            let ast = ast.unwrap();
            prop_assert_eq!(&ast, &parser_spp::parse(&query).unwrap(), "{}", &query);

            prop_assert_eq!(&tree.expr().into_ast(), &ast, "{}", &query);
        }
    }
}
