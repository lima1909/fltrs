//! Optimizer: rewrites the [`Ast`] of the parser into a [`Plan`], which is cheaper to execute.
//!
//! Rules (all in one pass over the tree):
//! - `not` is pushed down to the predicates, so no `not` is left above `and` / `or`:
//!   - double negative: `not not A` -> `A`
//!   - De Morgan: `not (A or B)` -> `not A and not B`, `not (A and B)` -> `not A or not B`
//!   - inverted operator: `not (a < 5)` -> `a >= 5`, `not (a != 5)` -> `a = 5`, ...
//! - nested `and` / `or` are flattened: `(A and B) and C` -> `and(A, B, C)`
//! - duplicates are removed: `A and A` -> `A`
//! - ranges: `a >= 1 and a <= 5` -> `a between 1 and 5`, `a > 10 and a < 5` -> `false`
//! - constants are folded: `false and A` -> `false`, `true and A` -> `A`, ...
//! - the children are ordered by the number of estimated matches (see [`Estimate`]):
//!   `and` starts with the smallest set, `or` with the biggest.

use super::parser::{Ast, Node, NodeId, Op, Value};
use std::cmp::{Ordering, Reverse};
use std::fmt;

/// Up to this number of children, an `and` / `or` is checked for duplicates and ranges.
const MAX_PAIRWISE: usize = 64;

/// Index of an [`Expr`] in the [`Plan`].
pub type ExprId = u32;

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Expr<'a> {
    /// Matches every item.
    True,
    /// Matches no item, like `a > 10 and a < 5`.
    False,
    /// Two or more children, see [`Plan::children`]. The most selective child is the first.
    And { first: u32, len: u32 },
    /// Two or more children, see [`Plan::children`].
    Or { first: u32, len: u32 },
    /// The child is always an [`Expr::Pred`], with an operator which can not be inverted.
    Not(ExprId),
    Predicate {
        path: Option<&'a str>,
        op: Op,
        /// Position of the first value in [`Plan::values`].
        val_pos: u32,
        num_of_vals: u32,
    },
}

/// The result of [`optimize`]: a flat tree, like the [`Ast`].
#[derive(Debug, PartialEq, Clone)]
pub struct Plan<'a> {
    exprs: Vec<Expr<'a>>,
    children: Vec<ExprId>,
    values: Vec<Value<'a>>,
    root: ExprId,
}

impl<'a> Plan<'a> {
    #[inline]
    pub fn root(&self) -> ExprId {
        self.root
    }

    #[inline]
    pub fn expr(&self, id: ExprId) -> &Expr<'a> {
        &self.exprs[id as usize]
    }

    /// The children of an [`Expr::And`] or an [`Expr::Or`].
    #[inline]
    pub fn children(&self, first: u32, len: u32) -> &[ExprId] {
        &self.children[first as usize..(first + len) as usize]
    }

    /// The values of an [`Expr::Pred`].
    #[inline]
    pub fn values(&self, first: u32, len: u32) -> &[Value<'a>] {
        &self.values[first as usize..(first + len) as usize]
    }
}

/// Estimates, how many items match a predicate. It is only used to compare predicates
/// with each other, so every scale is possible (the number of items, a percentage, a rank).
pub trait Estimate {
    fn estimate(&self, path: Option<&str>, op: Op, values: &[Value<'_>]) -> u64;
}

/// The default [`Estimate`]: a rough guess, which knows only the operator.
/// An index, which knows the real numbers, should replace it.
pub struct ByOp;

impl Estimate for ByOp {
    fn estimate(&self, _path: Option<&str>, op: Op, values: &[Value<'_>]) -> u64 {
        match op {
            Op::Eq => 10,
            Op::In => 10 * values.len() as u64,
            Op::Between => 30,
            Op::Like | Op::Sounds | Op::Fuzzy => 40,
            Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Custom(_) => 50,
            Op::Neq => 90,
        }
    }
}

pub fn optimize(ast: Ast<'_>) -> Plan<'_> {
    optimize_with_estimate(ast, &ByOp)
}

pub fn optimize_with_estimate<'a, E: Estimate>(ast: Ast<'a>, estimate: &E) -> Plan<'a> {
    let Ast {
        nodes,
        values,
        root,
    } = ast;

    let mut optimizer = Optimizer {
        estimate,
        exprs: Vec::with_capacity(nodes.len()),
        matches: Vec::with_capacity(nodes.len()),
        children: Vec::with_capacity(nodes.len()),
        nodes,
        values,
        todo: Vec::new(),
        scratch: Vec::new(),
    };
    let root = optimizer.build(root, false);

    Plan {
        exprs: optimizer.exprs,
        children: optimizer.children,
        values: optimizer.values,
        root,
    }
}

struct Optimizer<'a, 'e, E> {
    /// The nodes of the `Ast`
    nodes: Vec<Node<'a>>,
    /// The values of the `Ast`, new values (`between`) are appended.
    values: Vec<Value<'a>>,

    estimate: &'e E,

    exprs: Vec<Expr<'a>>,
    /// The estimated matches for every `Expr` (same index as `exprs`).
    matches: Vec<u64>,
    children: Vec<ExprId>,

    /// Stack of the nodes, which are not visited yet (shared by all `and` / `or`).
    todo: Vec<(NodeId, bool)>,
    /// Stack of the children, which are collected for the current `and` / `or`.
    scratch: Vec<ExprId>,
}

impl<'a, E: Estimate> Optimizer<'a, '_, E> {
    /// `negate` means: there is an odd number of `not` above this node.
    ///
    /// The recursion is only as deep as the nesting of the parentheses (limited by the parser),
    /// a long chain like `a and b and c and ...` is handled in a loop.
    fn build(&mut self, mut id: NodeId, mut negate: bool) -> ExprId {
        loop {
            match self.nodes[id as usize] {
                // RULE: Not(Not(A)) -> A, the `not` is never built, only counted
                Node::Not(child) => {
                    id = child;
                    negate = !negate;
                }
                // RULE (De Morgan): a negated `and` is an `or` with negated children
                Node::And(..) => return self.junction(id, negate, !negate),
                Node::Or(..) => return self.junction(id, negate, negate),
                Node::Predicate {
                    path,
                    op,
                    val_pos,
                    num_of_vals,
                } => return self.pred(path, op, val_pos, num_of_vals, negate),
            }
        }
    }

    fn pred(
        &mut self,
        path: Option<&'a str>,
        op: Op,
        val_pos: u32,
        num_of_vals: u32,
        negate: bool,
    ) -> ExprId {
        // RULE: NOT (A < B) -> A >= B, ...
        let (op, not) = match (negate, op) {
            (false, op) => (op, false),
            (true, Op::Eq) => (Op::Neq, false),
            (true, Op::Neq) => (Op::Eq, false),
            (true, Op::Lt) => (Op::Ge, false),
            (true, Op::Le) => (Op::Gt, false),
            (true, Op::Gt) => (Op::Le, false),
            (true, Op::Ge) => (Op::Lt, false),
            (true, op) => (op, true),
        };

        let values = &self.values[val_pos as usize..(val_pos + num_of_vals) as usize];
        let matches = self.estimate.estimate(path, op, values);
        let pred = self.push_exprs_and_estimate(
            Expr::Predicate {
                path,
                op,
                val_pos,
                num_of_vals,
            },
            matches,
        );

        if not {
            // the real number of items is unknown, so a `not` is always a big set
            self.push_exprs_and_estimate(Expr::Not(pred), u64::MAX - matches)
        } else {
            pred
        }
    }

    /// Builds an `and` (`is_and`) or an `or` with all its children, also the children of nested
    /// nodes of the same kind: `(A and B) and (C and D)` -> `and(A, B, C, D)`.
    fn junction(&mut self, id: NodeId, negate: bool, is_and: bool) -> ExprId {
        let todo_start = self.todo.len();
        let start = self.scratch.len();
        let mut decided = false;

        self.todo.push((id, negate));
        while self.todo.len() > todo_start {
            let (id, negate) = self.todo.pop().unwrap();
            match self.nodes[id as usize] {
                Node::Not(child) => self.todo.push((child, !negate)),
                // same kind: the children are my children (right first, to keep the order)
                Node::And(left, right) if is_and != negate => {
                    self.todo.push((right, negate));
                    self.todo.push((left, negate));
                }
                Node::Or(left, right) if is_and == negate => {
                    self.todo.push((right, negate));
                    self.todo.push((left, negate));
                }
                _ => {
                    let child = self.build(id, negate);
                    match (self.exprs[child as usize], is_and) {
                        // RULE: A and TRUE -> A, A or FALSE -> A
                        (Expr::True, true) | (Expr::False, false) => {}
                        // RULE: A and FALSE -> FALSE, A or TRUE -> TRUE
                        (Expr::False, true) | (Expr::True, false) => {
                            decided = true;
                            break;
                        }
                        _ => self.scratch.push(child),
                    }
                }
            }
        }
        self.todo.truncate(todo_start);

        // every child is compared with every other child, that is too expensive for huge queries
        if !decided && self.scratch.len() - start <= MAX_PAIRWISE {
            self.remove_duplicates(start);
            if is_and {
                decided = self.merge_ranges(start);
            }
        }
        if decided {
            self.scratch.truncate(start);
            return self.constant(!is_and);
        }

        let len = self.scratch.len() - start;
        match len {
            // all children are removed: `TRUE and TRUE` or `FALSE or FALSE`
            0 => self.constant(is_and),
            1 => self.scratch.pop().unwrap(),
            _ => {
                let matches = &self.matches;
                let children = &mut self.scratch[start..];
                // stable: with the same estimation, the order of the query is preserved
                let estimated = if is_and {
                    children.sort_by_key(|c| matches[*c as usize]);
                    matches[children[0] as usize]
                } else {
                    children.sort_by_key(|c| Reverse(matches[*c as usize]));
                    children
                        .iter()
                        .fold(0u64, |sum, c| sum.saturating_add(matches[*c as usize]))
                };

                let first = self.children.len() as u32;
                self.children.extend(self.scratch.drain(start..));
                let len = len as u32;
                let expr = if is_and {
                    Expr::And { first, len }
                } else {
                    Expr::Or { first, len }
                };
                self.push_exprs_and_estimate(expr, estimated)
            }
        }
    }

    /// RULE: A and A -> A, A or A -> A
    fn remove_duplicates(&mut self, start: usize) {
        let mut i = start;
        while i < self.scratch.len() {
            let mut j = i + 1;
            while j < self.scratch.len() {
                if self.same(self.scratch[i], self.scratch[j]) {
                    self.scratch.remove(j);
                } else {
                    j += 1;
                }
            }
            i += 1;
        }
    }

    /// Only predicates are compared, a nested `and` / `or` is never the same.
    fn same(&self, a: ExprId, b: ExprId) -> bool {
        match (self.exprs[a as usize], self.exprs[b as usize]) {
            (Expr::Not(a), Expr::Not(b)) => self.same(a, b),
            (
                Expr::Predicate {
                    path: path_a,
                    op: op_a,
                    val_pos: first_a,
                    num_of_vals: len_a,
                },
                Expr::Predicate {
                    path: path_b,
                    op: op_b,
                    val_pos: first_b,
                    num_of_vals: len_b,
                },
            ) => {
                path_a == path_b
                    && op_a == op_b
                    && self.values[first_a as usize..(first_a + len_a) as usize]
                        == self.values[first_b as usize..(first_b + len_b) as usize]
            }
            _ => false,
        }
    }

    /// Looks in the children of an `and` for a lower and an upper bound of the same path.
    ///
    /// RULE: A >= X and A <= Y -> A between X and Y
    /// RULE: A > 10 and A < 5 -> FALSE, in this case the result is `true`
    fn merge_ranges(&mut self, start: usize) -> bool {
        let mut i = start;
        while i < self.scratch.len() {
            let mut j = i + 1;
            while j < self.scratch.len() {
                let (Some(a), Some(b)) = (self.bound(self.scratch[i]), self.bound(self.scratch[j]))
                else {
                    j += 1;
                    continue;
                };
                // one must be the lower and the other the upper bound
                let (lower, upper) = if a.is_lower { (a, b) } else { (b, a) };
                if a.path != b.path || a.is_lower == b.is_lower {
                    j += 1;
                    continue;
                }

                let inclusive = lower.inclusive && upper.inclusive;
                match compare(lower.value, upper.value) {
                    Some(Ordering::Greater) => return true,
                    Some(Ordering::Equal) if !inclusive => return true,
                    Some(_) if inclusive => {
                        let first = self.values.len() as u32;
                        self.values.push(lower.value);
                        self.values.push(upper.value);

                        let (path, op) = (lower.path, Op::Between);
                        let values = &self.values[first as usize..];
                        let matches = self.estimate.estimate(path, op, values);
                        let len = 2;
                        self.scratch[i] = self.push_exprs_and_estimate(
                            Expr::Predicate {
                                path,
                                op,
                                val_pos: first,
                                num_of_vals: len,
                            },
                            matches,
                        );
                        self.scratch.remove(j);
                        // `i` is not a bound anymore
                        break;
                    }
                    _ => j += 1,
                }
            }
            i += 1;
        }
        false
    }

    fn bound(&self, id: ExprId) -> Option<Bound<'a>> {
        let Expr::Predicate {
            path,
            op,
            val_pos: first,
            num_of_vals: 1,
        } = self.exprs[id as usize]
        else {
            return None;
        };
        let (is_lower, inclusive) = match op {
            Op::Gt => (true, false),
            Op::Ge => (true, true),
            Op::Lt => (false, false),
            Op::Le => (false, true),
            _ => return None,
        };
        Some(Bound {
            path,
            value: self.values[first as usize],
            is_lower,
            inclusive,
        })
    }

    fn constant(&mut self, value: bool) -> ExprId {
        if value {
            self.push_exprs_and_estimate(Expr::True, u64::MAX)
        } else {
            self.push_exprs_and_estimate(Expr::False, 0)
        }
    }

    fn push_exprs_and_estimate(&mut self, expr: Expr<'a>, matches: u64) -> ExprId {
        let id: ExprId = self.exprs.len() as u32;
        self.exprs.push(expr);
        self.matches.push(matches);
        id
    }
}

#[derive(Clone, Copy)]
struct Bound<'a> {
    path: Option<&'a str>,
    value: Value<'a>,
    is_lower: bool,
    inclusive: bool,
}

/// Compares only numbers, `None` for all other values (and for `NaN`).
fn compare(a: Value<'_>, b: Value<'_>) -> Option<Ordering> {
    match (a, b) {
        (Value::Int(a), Value::Int(b)) => Some(a.cmp(&b)),
        (Value::Float(a), Value::Float(b)) => a.partial_cmp(&b),
        (Value::Int(a), Value::Float(b)) => (a as f64).partial_cmp(&b),
        (Value::Float(a), Value::Int(b)) => a.partial_cmp(&(b as f64)),
        _ => None,
    }
}

/// Shows the plan as S-expression: `(and a = 1 (or b > 2 (not c like "x")))`.
impl fmt::Display for Plan<'_> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_expr(self.root, fm)
    }
}

impl Plan<'_> {
    fn fmt_expr(&self, id: ExprId, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self.expr(id) {
            Expr::True => fm.write_str("true"),
            Expr::False => fm.write_str("false"),
            Expr::And { first, len } => self.fmt_children("and", first, len, fm),
            Expr::Or { first, len } => self.fmt_children("or", first, len, fm),
            Expr::Not(child) => {
                fm.write_str("(not ")?;
                self.fmt_expr(child, fm)?;
                fm.write_str(")")
            }
            Expr::Predicate {
                path,
                op,
                val_pos: first,
                num_of_vals: len,
            } => {
                if let Some(path) = path {
                    write!(fm, "{path} ")?;
                }
                fm.write_fmt(format_args!("{op}"))?;
                self.values(first, len)
                    .iter()
                    .for_each(|v| write!(fm, " {v}").unwrap());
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
            self.fmt_expr(*child, fm)?;
        }
        fm.write_str(")")
    }
}

#[cfg(test)]
mod tests {
    use super::super::parser::{parse, parse_with_custom_ops};
    use super::*;
    use test_case::test_case;

    fn plan(input: &str) -> String {
        optimize(parse(input).unwrap()).to_string()
    }

    #[test_case("a = 1", "a = 1"; "nothing to do")]
    #[test_case("not not a = 1", "a = 1"; "double negative")]
    #[test_case("not not not a like 'x'", "(not a like 'x')"; "triple negative")]
    #[test_case("not a = 1", "a != 1"; "not eq")]
    #[test_case("not a != 1", "a = 1"; "not neq")]
    #[test_case("not a < 1", "a >= 1"; "not lt")]
    #[test_case("not a <= 1", "a > 1"; "not le")]
    #[test_case("not a > 1", "a <= 1"; "not gt")]
    #[test_case("not a >= 1", "a < 1"; "not ge")]
    #[test_case("not a in (1, 2)", "(not a in 1 2)"; "not in")]
    #[test_case("not > 5", "<= 5"; "without path")]
    fn not(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("not (a = 1 or b = 2)", "(and a != 1 b != 2)"; "not or")]
    #[test_case("not (a != 1 and b != 2)", "(or a = 1 b = 2)"; "not and")]
    #[test_case(
        "not (a != 1 and (b != 2 or not c like 'x'))",
        "(or a = 1 (and b = 2 c like 'x'))"; "nested"
    )]
    #[test_case("not (not (a = 1 or b = 2))", "(or a = 1 b = 2)"; "double negative")]
    fn de_morgan(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("a = 1 and b = 2 and c = 3", "(and a = 1 b = 2 c = 3)"; "and chain")]
    #[test_case("a = 1 and (b = 2 and (c = 3 and d = 4))", "(and a = 1 b = 2 c = 3 d = 4)"; "and right")]
    #[test_case("a = 1 or (b = 2 or c = 3) or d = 4", "(or a = 1 b = 2 c = 3 d = 4)"; "or")]
    #[test_case("a = 1 or b = 2 and c = 3", "(or a = 1 (and b = 2 c = 3))"; "mixed")]
    #[test_case("not (a != 1 or not (b = 2 and c = 3))", "(and a = 1 b = 2 c = 3)"; "after de morgan")]
    fn flatten(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("a = 1 and a = 1", "a = 1"; "and")]
    #[test_case("a = 1 or b = 2 or a = 1", "(or a = 1 b = 2)"; "or")]
    #[test_case("a like 'x' and not not a like 'x'", "a like 'x'"; "double negative")]
    #[test_case("a = 1 and a = 2", "(and a = 1 a = 2)"; "not the same")]
    fn duplicates(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("a >= 1 and a <= 5", "a between 1 5"; "between")]
    #[test_case("a <= 5 and b = 2 and a >= 1", "(and b = 2 a between 1 5)"; "between with others")]
    #[test_case("a >= 1.5 and a <= 5", "a between 1.5 5"; "int and float")]
    #[test_case("not a < 1 and not a > 5", "a between 1 5"; "after inverting")]
    #[test_case("a > 1 and a < 5", "(and a > 1 a < 5)"; "exclusive is not between")]
    #[test_case("a >= 1 and b <= 5", "(and a >= 1 b <= 5)"; "different paths")]
    #[test_case("a >= 1 or a <= 5", "(or a >= 1 a <= 5)"; "not for or")]
    #[test_case("a >= 'a' and a <= 'z'", "(and a >= 'a' a <= 'z')"; "only numbers")]
    #[test_case("a > 10 and a < 5", "false"; "impossible")]
    #[test_case("a > 5 and a <= 5", "false"; "impossible equal")]
    #[test_case("a > 1 and a > 7 and a < 5", "false"; "impossible second lower bound")]
    #[test_case("b = 1 and (a > 10 and a < 5)", "false"; "false and")]
    #[test_case("b = 1 or (a > 10 and a < 5)", "b = 1"; "false or")]
    #[test_case("not (a > 10 and a < 5)", "(or a <= 10 a >= 5)"; "negated is not impossible")]
    #[test_case("not (a <= 10 or a >= 5)", "false"; "impossible after de morgan")]
    #[test_case("b = 1 or not (a <= 10 or a >= 5) or c = 2", "(or b = 1 c = 2)"; "false in or")]
    #[test_case("b = 1 and not (a <= 10 or a >= 5) or c = 2", "c = 2"; "false in and in or")]
    fn ranges(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("a != 1 and b > 2 and c = 3", "(and c = 3 b > 2 a != 1)"; "and")]
    #[test_case("a = 1 and b in (1, 2, 3) and c in (1)", "(and a = 1 c in 1 b in 1 2 3)"; "and in")]
    #[test_case("not a like 'x' and b != 1", "(and b != 1 (not a like 'x'))"; "not is the last")]
    #[test_case("c = 3 or b > 2 or a != 1", "(or a != 1 b > 2 c = 3)"; "or")]
    #[test_case("(a != 1 or b != 2) and c > 3", "(and c > 3 (or a != 1 b != 2))"; "and with or")]
    fn order(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test]
    fn custom_estimate() {
        /// knows the real number of the items
        struct Index;

        impl Estimate for Index {
            fn estimate(&self, path: Option<&str>, _op: Op, _values: &[Value<'_>]) -> u64 {
                match path {
                    Some("city") => 5_000,
                    Some("name") => 3,
                    _ => 100,
                }
            }
        }

        let ast = parse("city = 'Berlin' and age > 30 and name = 'Paul'").unwrap();
        assert_eq!(
            "(and name = 'Paul' age > 30 city = 'Berlin')",
            optimize_with_estimate(ast, &Index).to_string()
        );
    }

    #[test]
    fn custom_op() {
        let ast = parse_with_custom_ops("not name starts_with 'P'", &["starts_with"]).unwrap();
        assert_eq!("(not name starts_with 'P')", optimize(ast).to_string());
    }

    #[test]
    fn long_chain() {
        // must not overflow the stack
        let mut input = String::from("a0 = 0");
        for i in 1..100_000 {
            input.push_str(&format!(" and a{i} = {i}"));
        }
        let plan = optimize(parse(&input).unwrap());
        assert_eq!(
            Expr::And {
                first: 0,
                len: 100_000
            },
            *plan.expr(plan.root())
        );
    }

    #[test]
    fn plan_api() {
        let plan = optimize(parse("a = 1 and b in (2, 3)").unwrap());
        let Expr::And { first, len } = *plan.expr(plan.root()) else {
            panic!("expected and");
        };
        let children = plan.children(first, len);
        assert_eq!(2, children.len());

        let Expr::Predicate {
            path,
            op,
            val_pos: first,
            num_of_vals: len,
        } = *plan.expr(children[1])
        else {
            panic!("expected pred");
        };
        assert_eq!(Some("b"), path);
        assert_eq!(Op::In, op);
        assert_eq!([Value::Int(2), Value::Int(3)], plan.values(first, len));
    }
}
