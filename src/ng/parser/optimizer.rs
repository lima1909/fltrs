//! Optimizer: rewrites the [`Ast`] of the parser into an [`Ast`], which is cheaper to execute.
//! It is optional: both trees have the same nodes and the same result.
//!
//! Rules (all in one pass over the tree):
//! - `not` is pushed down to the predicates, so no `not` is left above `and` / `or`.
//!   A `not` is never built, it only flips a flag, so `not not A` is `A` for free:
//!   - De Morgan: `not (A or B)` -> `not A and not B`, `not (A and B)` -> `not A or not B`
//!   - inverted operator: `not (a < 5)` -> `a >= 5`, `not (a != 5)` -> `a = 5`, ...
//! - nested `and` / `or` are flattened: `(A and B) and C` -> `and(A, B, C)`
//! - duplicates are removed: `A and A` -> `A`
//! - ranges: `a >= 1 and a <= 5` -> `a between 1 and 5`, `a > 10 and a < 5` -> `false`
//! - constants are folded: `false and A` -> `false`, `true and A` -> `A`, ...
//! - `xor`: nested `xor` are flattened, a `not` above it is pushed into one child, where it
//!   is the cheapest (`not (A xor B)` -> `not A xor B`), the constants are folded
//!   (`A xor false` -> `A`, `A xor true` -> `not A`) and duplicates cancel each other
//!   (`A xor A xor B` -> `B`, `A xor not A xor B` -> `not B`).
//!   All children of a `xor` must be checked, so their order is the order of the query.
//! - the children are ordered by the number of estimated matches (see [`Estimate`]):
//!   `and` starts with the smallest set, `or` with the biggest.
//!   The children of a node are read from the last to the first (see [`Ast::children`]),
//!   so the child, which should be checked first, is the last one:
//!   `a != 1 and b = 2` -> `(and a != 1 b = 2)`, `b = 2` is checked first.
//!
//! The inverted operator and the ranges are only correct, if an item has exactly one value
//! for the path. For a list of values `[3, 7]` both are true: `a < 5` and `a >= 5`.
//! That's why these rules are only used for a path with [`Estimate::can_invert`].

use super::ast::{Ast, Children, Node, NodeId, Op, Predicate, Value, Values};
use std::cmp::{Ordering, Reverse};

/// Up to this number of children, an `and` / `or` is checked for duplicates and ranges.
const MAX_PAIRWISE: usize = 64;

/// What the optimizer needs to know about the data.
pub trait Estimate {
    /// Estimates, how many items match a predicate. It is only used to compare predicates
    /// with each other, so every scale is possible (the number of items, a percentage, a rank).
    fn estimate(&self, path: Option<&str>, op: Op, values: &[Value<'_>]) -> u64;

    /// Is `not (a < 5)` the same as `a >= 5` for this path?
    ///
    /// This is only true, if every item has exactly one value for the path.
    /// It must be `false` for a list of values or if the value can be missing.
    /// With `false` a `not` stays in front of the predicate and no range is built.
    fn can_invert(&self, _path: Option<&str>) -> bool {
        true
    }
}

/// The default [`Estimate`]: a rough guess, which knows only the operator.
/// An index, which knows the real numbers, should replace it.
pub struct ByOp;

impl Estimate for ByOp {
    fn estimate(&self, _path: Option<&str>, op: Op, values: &[Value<'_>]) -> u64 {
        match op {
            Op::Eq => 10,
            Op::OneOf => 10 * values.len() as u64,
            Op::Between => 30,
            Op::Like | Op::Sounds | Op::Fuzzy => 40,
            Op::Lt | Op::Le | Op::Gt | Op::Ge | Op::Custom(_) => 50,
            Op::Neq => 90,
        }
    }
}

pub fn optimize(ast: Ast<'_>) -> Ast<'_> {
    optimize_with_estimate(ast, &ByOp)
}

pub fn optimize_with_estimate<'a, E: Estimate>(ast: Ast<'a>, estimate: &E) -> Ast<'a> {
    let root = ast.root();
    let Ast { nodes, values } = ast;

    let mut optimizer = Optimizer {
        estimate,
        // the optimized tree is (almost) never bigger
        nodes: Vec::with_capacity(nodes.len()),
        children: Vec::with_capacity(nodes.len()),
        input_nodes: nodes,
        values,
        todo: Vec::new(),
        scratch: Vec::new(),
    };
    let root = optimizer.build(root, false).id;

    // the input is not needed anymore, so the result is written into its place
    let mut nodes = std::mem::take(&mut optimizer.input_nodes);
    nodes.clear();
    optimizer.write(root, &mut nodes);

    Ast {
        nodes,
        values: optimizer.values,
    }
}

/// Index of a [`Built`] node.
type BuiltId = u32;

/// A node of the result, while it is built. The children are reordered and removed,
/// so they are collected in a list. At the end the tree is written in postorder
/// (see [`Optimizer::write`]), where the children need no list.
#[derive(Clone, Copy, PartialEq)]
enum Built<'a> {
    True,
    False,
    And { first: u32, len: u32 },
    Or { first: u32, len: u32 },
    Xor { first: u32, len: u32 },
    Not(BuiltId),
    Predicate(Predicate<'a>),
}

/// `and` or `or`: both are built in the same way, only the constants and the order differ.
#[derive(Clone, Copy, PartialEq)]
enum Kind {
    And,
    Or,
}

impl Kind {
    /// RULE (De Morgan): a negated `and` is an `or` (with negated children) and vice versa.
    fn negate_if(self, negate: bool) -> Self {
        match (self, negate) {
            (kind, false) => kind,
            (Kind::And, true) => Kind::Or,
            (Kind::Or, true) => Kind::And,
        }
    }

    /// The child, which can be removed: `A and TRUE` -> `A`, `A or FALSE` -> `A`
    fn neutral(self) -> Built<'static> {
        match self {
            Kind::And => Built::True,
            Kind::Or => Built::False,
        }
    }

    /// The child, which is already the result: `A and FALSE` -> `FALSE`, `A or TRUE` -> `TRUE`
    fn absorbing(self) -> Built<'static> {
        match self {
            Kind::And => Built::False,
            Kind::Or => Built::True,
        }
    }
}

/// A node of the input without the `not`s above it, they are folded into `negate`.
#[derive(Clone, Copy)]
enum Step<'a> {
    /// `kind` is the kind after De Morgan, `negate` is for the children.
    /// `id` is the node of the input, which has the children.
    Junction {
        kind: Kind,
        id: NodeId,
        negate: bool,
    },
    /// `id` is the node of the input, which has the children.
    Xor { id: NodeId, negate: bool },
    Predicate {
        predicate: Predicate<'a>,
        negate: bool,
    },
    /// [`Built::True`] or [`Built::False`], the `not`s are already applied.
    Constant(Built<'static>),
}

impl Step<'_> {
    /// The same node with one more `not` above it.
    fn negated(self) -> Self {
        match self {
            Step::Junction { kind, id, negate } => Step::Junction {
                kind: kind.negate_if(true),
                id,
                negate: !negate,
            },
            Step::Xor { id, negate } => Step::Xor {
                id,
                negate: !negate,
            },
            Step::Predicate { predicate, negate } => Step::Predicate {
                predicate,
                negate: !negate,
            },
            Step::Constant(Built::True) => Step::Constant(Built::False),
            Step::Constant(_) => Step::Constant(Built::True),
        }
    }
}

/// A node, which is already built, with its estimated matches.
#[derive(Clone, Copy)]
struct Child {
    id: BuiltId,
    matches: u64,
}

struct Optimizer<'a, 'e, E> {
    /// The nodes of the input, in postorder.
    input_nodes: Vec<Node<'a>>,
    /// The values of the input, new values (`between`) are appended.
    values: Vec<Value<'a>>,

    estimate: &'e E,

    /// The nodes of the result.
    nodes: Vec<Built<'a>>,
    /// The children of the result.
    children: Vec<BuiltId>,

    /// Stack of the input nodes, which are not visited yet (shared by all `and` / `or`).
    todo: Vec<(NodeId, bool)>,
    /// Stack of the children, which are collected for the current `and` / `or`.
    scratch: Vec<Child>,
}

impl<'a, E: Estimate> Optimizer<'a, '_, E> {
    /// `negate` means: there is an odd number of `not` above this node.
    ///
    /// The recursion is as deep as the nesting of `and` / `or` in the tree (it is not limited),
    /// a long chain like `a and b and c and ...` is handled in a loop.
    fn build(&mut self, id: NodeId, negate: bool) -> Child {
        let step = self.resolve(id, negate);
        self.emit(step)
    }

    /// Skips all `not`s: a `not` is never built, it only flips `negate`.
    fn resolve(&self, mut id: NodeId, mut negate: bool) -> Step<'a> {
        loop {
            match self.input_nodes[id as usize] {
                // the child of a `not` is the node before
                Node::Not => {
                    id -= 1;
                    negate = !negate;
                }
                Node::And { .. } => {
                    let kind = Kind::And.negate_if(negate);
                    return Step::Junction { kind, id, negate };
                }
                Node::Or { .. } => {
                    let kind = Kind::Or.negate_if(negate);
                    return Step::Junction { kind, id, negate };
                }
                Node::Xor { .. } => return Step::Xor { id, negate },
                Node::Predicate(predicate) => return Step::Predicate { predicate, negate },
                // RULE: NOT(TRUE) -> FALSE, NOT(FALSE) -> TRUE
                // the parser creates no constants, but the input can be already optimized
                Node::True if negate => return Step::Constant(Built::False),
                Node::False if negate => return Step::Constant(Built::True),
                Node::True => return Step::Constant(Built::True),
                Node::False => return Step::Constant(Built::False),
            }
        }
    }

    fn emit(&mut self, step: Step<'a>) -> Child {
        match step {
            Step::Junction { kind, id, negate } => self.junction(kind, id, negate),
            Step::Xor { id, negate } => self.xor(id, negate),
            Step::Predicate { predicate, negate } => self.predicate(predicate, negate),
            Step::Constant(node) => self.constant(node),
        }
    }

    fn predicate(&mut self, predicate: Predicate<'a>, negate: bool) -> Child {
        // RULE: NOT (A < B) -> A >= B, ...
        let inverse = if negate && self.estimate.can_invert(predicate.path) {
            inverse(predicate.op)
        } else {
            None
        };
        // without an inverse, the `not` stays in front of the predicate
        let needs_not = negate && inverse.is_none();
        let predicate = Predicate {
            op: inverse.unwrap_or(predicate.op),
            ..predicate
        };

        let values = predicate.values.as_slice(&self.values);
        let matches = self.estimate.estimate(predicate.path, predicate.op, values);
        let child = self.push(Built::Predicate(predicate), matches);

        if needs_not {
            // the real number of items is unknown, so a `not` is always a big set
            self.push(Built::Not(child.id), u64::MAX - matches)
        } else {
            child
        }
    }

    /// Puts the children of an input node on the stack.
    fn push_todo(&mut self, id: NodeId, negate: bool) {
        // from the last to the first, because it is a stack: so the order of the query is preserved
        self.todo
            .extend(Children::new(&self.input_nodes, id).map(|child| (child, negate)));
    }

    /// Builds an `and` / `or` with all its children, also the children of nested nodes
    /// of the same kind: `(A and B) and (C and D)` -> `and(A, B, C, D)`.
    fn junction(&mut self, kind: Kind, id: NodeId, negate: bool) -> Child {
        let todo_start = self.todo.len();
        let start = self.scratch.len();

        self.push_todo(id, negate);
        while self.todo.len() > todo_start {
            let (id, negate) = self.todo.pop().unwrap();
            match self.resolve(id, negate) {
                // RULE (flatten): the children of the same kind are my children
                Step::Junction {
                    kind: nested,
                    id,
                    negate,
                } if nested == kind => self.push_todo(id, negate),
                step => {
                    let child = self.emit(step);
                    let node = self.nodes[child.id as usize];
                    // RULE: A and FALSE -> FALSE, A or TRUE -> TRUE
                    if node == kind.absorbing() {
                        self.todo.truncate(todo_start);
                        self.scratch.truncate(start);
                        return child;
                    }
                    // RULE: A and TRUE -> A, A or FALSE -> A
                    if node != kind.neutral() {
                        self.scratch.push(child);
                    }
                }
            }
        }

        // every child is compared with every other child, that is too expensive for huge queries
        if self.scratch.len() - start <= MAX_PAIRWISE {
            self.remove_duplicates(start);
            if kind == Kind::And && self.merge_ranges(start) == Ranges::Impossible {
                self.scratch.truncate(start);
                return self.constant(Built::False);
            }
        }

        self.finish(kind, start)
    }

    /// Builds a `xor` with all its children, also the children of nested `xor`:
    /// `(A xor B) xor C` -> `xor(A, B, C)`.
    ///
    /// A `xor` matches, if an odd number of its children matches. So every `not` and every
    /// `true` only flips the result: they are counted in `odd` and at most one `not` is left.
    fn xor(&mut self, id: NodeId, negate: bool) -> Child {
        let todo_start = self.todo.len();
        // RULE: NOT (A xor B) -> NOT A xor B
        let mut odd = negate;

        // first all children are collected, so the `not` can be pushed into one of them
        let mut steps = Vec::new();
        self.push_todo(id, false);
        while self.todo.len() > todo_start {
            let (id, _) = self.todo.pop().unwrap();
            match self.resolve(id, false) {
                // RULE (flatten): the children of a nested `xor` are my children
                Step::Xor { id, negate } => {
                    odd ^= negate;
                    self.push_todo(id, false);
                }
                // RULE: A xor TRUE -> NOT A, A xor FALSE -> A
                Step::Constant(node) => odd ^= node == Built::True,
                step => steps.push(step),
            }
        }

        // every child is compared with every other child, that is too expensive for huge queries
        if steps.len() <= MAX_PAIRWISE {
            odd ^= self.cancel_predicates(&mut steps);
        }

        // The carrier is the child, which gets the `not`. It is built at the end, because
        // an other child can be a constant after it is built: `a > 10 and a < 5`.
        // A predicate is never a constant and the cheapest node for a `not`,
        // the best is a predicate, which needs no `not` at all.
        let carrier = steps
            .iter()
            .position(|step| match step {
                Step::Predicate { predicate, negate } => {
                    *negate
                        || (inverse(predicate.op).is_some()
                            && self.estimate.can_invert(predicate.path))
                }
                _ => false,
            })
            .or_else(|| {
                steps
                    .iter()
                    .position(|step| matches!(step, Step::Predicate { .. }))
            })
            .unwrap_or(0);

        let start = self.scratch.len();
        let mut carrier_pos = start;
        for (i, step) in steps.iter().enumerate() {
            if i == carrier {
                carrier_pos = self.scratch.len();
                continue;
            }
            let child = self.emit(*step);
            match self.nodes[child.id as usize] {
                Built::True => odd = !odd,
                Built::False => {}
                _ => self.scratch.push(child),
            }
        }
        if let Some(step) = steps.get(carrier) {
            let step = if std::mem::take(&mut odd) {
                step.negated()
            } else {
                *step
            };
            let child = self.emit(step);
            match self.nodes[child.id as usize] {
                Built::True => odd = true,
                Built::False => {}
                // the order of the query is preserved
                _ => self.scratch.insert(carrier_pos, child),
            }
        }

        // again: predicates can be the same after they are built, `not a < 1 xor a >= 1`
        if self.scratch.len() - start <= MAX_PAIRWISE {
            self.cancel_duplicates(start);
        }

        let child = match self.scratch.len() - start {
            0 => self.constant(Built::False),
            1 => self.scratch.pop().unwrap(),
            len => {
                // every child must be checked: the order of the query is preserved
                let matches = self.scratch[start..]
                    .iter()
                    .fold(0u64, |sum, c| sum.saturating_add(c.matches));

                let first = self.children.len() as u32;
                self.children
                    .extend(self.scratch.drain(start..).map(|c| c.id));

                let len = len as u32;
                self.push(Built::Xor { first, len }, matches)
            }
        };

        // only without a carrier: no children or the carrier is a constant after it is built
        if odd {
            self.negate(child)
        } else {
            child
        }
    }

    /// The same as [`Self::cancel_duplicates`], but before the children are built,
    /// so the `not` is known. Returns `true`, if the removed children are `TRUE`.
    ///
    /// RULE: A xor A -> FALSE, A xor NOT A -> TRUE
    fn cancel_predicates(&self, steps: &mut Vec<Step<'a>>) -> bool {
        let mut odd = false;
        let mut i = 0;
        'next: while i < steps.len() {
            if let Step::Predicate {
                predicate: a,
                negate: negate_a,
            } = steps[i]
            {
                for j in i + 1..steps.len() {
                    let Step::Predicate {
                        predicate: b,
                        negate: negate_b,
                    } = steps[j]
                    else {
                        continue;
                    };
                    if self.same_predicate(&a, &b) {
                        odd ^= negate_a != negate_b;
                        steps.remove(j);
                        steps.remove(i);
                        // the child at `i` is a new one
                        continue 'next;
                    }
                }
            }
            i += 1;
        }
        odd
    }

    /// RULE: A xor A -> FALSE, so both are removed: `A xor A xor B` -> `B`
    fn cancel_duplicates(&mut self, start: usize) {
        let mut i = start;
        'next: while i < self.scratch.len() {
            for j in i + 1..self.scratch.len() {
                if self.same(self.scratch[i].id, self.scratch[j].id) {
                    self.scratch.remove(j);
                    self.scratch.remove(i);
                    // the child at `i` is a new one
                    continue 'next;
                }
            }
            i += 1;
        }
    }

    /// A `not` above a node, which is already built.
    fn negate(&mut self, child: Child) -> Child {
        match self.nodes[child.id as usize] {
            Built::True => self.constant(Built::False),
            Built::False => self.constant(Built::True),
            Built::Not(inner) => Child {
                id: inner,
                matches: u64::MAX - child.matches,
            },
            Built::Predicate(predicate) => self.predicate(predicate, true),
            _ => self.push(Built::Not(child.id), u64::MAX - child.matches),
        }
    }

    /// Moves the collected children (`scratch[start..]`) into the result.
    fn finish(&mut self, kind: Kind, start: usize) -> Child {
        match self.scratch.len() - start {
            // all children are removed: `TRUE and TRUE` or `FALSE or FALSE`
            0 => self.constant(kind.neutral()),
            1 => self.scratch.pop().unwrap(),
            len => {
                let children = &mut self.scratch[start..];
                // The children are read from the last to the first, so the child, which
                // should be checked first, must be the last one.
                // stable: with the same estimation, the order of the query is preserved
                let matches = match kind {
                    // the smallest set is checked first, the result can not be bigger
                    Kind::And => {
                        children.sort_by_key(|c| Reverse(c.matches));
                        children[len - 1].matches
                    }
                    // the biggest set is checked first, the result can be the sum of all
                    Kind::Or => {
                        children.sort_by_key(|c| c.matches);
                        children
                            .iter()
                            .fold(0u64, |sum, c| sum.saturating_add(c.matches))
                    }
                };

                let first = self.children.len() as u32;
                self.children
                    .extend(self.scratch.drain(start..).map(|c| c.id));

                let len = len as u32;
                let node = match kind {
                    Kind::And => Built::And { first, len },
                    Kind::Or => Built::Or { first, len },
                };
                self.push(node, matches)
            }
        }
    }

    /// RULE: A and A -> A, A or A -> A
    fn remove_duplicates(&mut self, start: usize) {
        let mut i = start;
        while i < self.scratch.len() {
            let mut j = i + 1;
            while j < self.scratch.len() {
                if self.same(self.scratch[i].id, self.scratch[j].id) {
                    self.scratch.remove(j);
                } else {
                    j += 1;
                }
            }
            i += 1;
        }
    }

    /// Only predicates are compared, a nested `and` / `or` is never the same.
    fn same(&self, a: BuiltId, b: BuiltId) -> bool {
        match (self.nodes[a as usize], self.nodes[b as usize]) {
            (Built::Not(a), Built::Not(b)) => self.same(a, b),
            (Built::Predicate(a), Built::Predicate(b)) => self.same_predicate(&a, &b),
            _ => false,
        }
    }

    fn same_predicate(&self, a: &Predicate<'a>, b: &Predicate<'a>) -> bool {
        a.path == b.path
            && a.op == b.op
            && a.values.as_slice(&self.values) == b.values.as_slice(&self.values)
    }

    /// Looks in the children of an `and` (`scratch[start..]`) for a lower and an upper bound
    /// of the same path.
    ///
    /// RULE: A >= X and A <= Y -> A between X and Y
    /// RULE: A > 10 and A < 5 -> FALSE
    fn merge_ranges(&mut self, start: usize) -> Ranges {
        let mut i = start;
        while i < self.scratch.len() {
            // the most children are not a bound, so the inner loop is skipped
            if let Some(a) = self.bound(self.scratch[i].id) {
                let mut j = i + 1;
                while j < self.scratch.len() {
                    let pair = match self.bound(self.scratch[j].id) {
                        // one must be the lower and the other the upper bound
                        Some(b) if a.path == b.path && a.is_lower != b.is_lower => {
                            if a.is_lower {
                                range(a, b)
                            } else {
                                range(b, a)
                            }
                        }
                        _ => Range::Open,
                    };

                    match pair {
                        Range::Open => j += 1,
                        Range::Impossible => return Ranges::Impossible,
                        Range::Between(lower, upper) => {
                            self.scratch[i] = self.between(a.path, lower, upper);
                            self.scratch.remove(j);
                            // `i` is not a bound anymore
                            break;
                        }
                    }
                }
            }
            i += 1;
        }
        Ranges::Possible
    }

    fn between(&mut self, path: Option<&'a str>, lower: Value<'a>, upper: Value<'a>) -> Child {
        let predicate = Predicate {
            path,
            op: Op::Between,
            values: Values::Many {
                pos: self.values.len() as u16,
                len: 2,
            },
        };
        self.values.push(lower);
        self.values.push(upper);

        let values = predicate.values.as_slice(&self.values);
        let matches = self.estimate.estimate(path, predicate.op, values);
        self.push(Built::Predicate(predicate), matches)
    }

    /// `a > 5` is a lower bound and `a <= 5` is an upper bound, if the path can be inverted.
    fn bound(&self, id: BuiltId) -> Option<Bound<'a>> {
        let Built::Predicate(Predicate {
            path,
            op,
            values: Values::One(value),
        }) = self.nodes[id as usize]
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
        // with more than one value per item, two bounds are not a range: [3, 12] matches
        // `a > 10 and a < 5`
        if !self.estimate.can_invert(path) {
            return None;
        }
        Some(Bound {
            path,
            value,
            is_lower,
            inclusive,
        })
    }

    /// `node` is [`Built::True`] or [`Built::False`].
    fn constant(&mut self, node: Built<'static>) -> Child {
        let matches = if node == Built::True { u64::MAX } else { 0 };
        self.push(node, matches)
    }

    fn push(&mut self, node: Built<'a>, matches: u64) -> Child {
        let id = self.nodes.len() as BuiltId;
        self.nodes.push(node);
        Child { id, matches }
    }

    /// Writes the subtree in postorder: first all children, then the node itself.
    /// Only the nodes of the result are written, so nothing is left of removed nodes.
    ///
    /// The recursion is as deep as the nesting of the result (it is not limited).
    fn write(&self, id: BuiltId, out: &mut Vec<Node<'a>>) {
        let node = match self.nodes[id as usize] {
            Built::True => Node::True,
            Built::False => Node::False,
            Built::Predicate(predicate) => Node::Predicate(predicate),
            Built::Not(child) => {
                self.write(child, out);
                Node::Not
            }
            Built::And { first, len } => {
                let size = self.write_children(first, len, out);
                Node::And {
                    len: len as u16,
                    size,
                }
            }
            Built::Or { first, len } => {
                let size = self.write_children(first, len, out);
                Node::Or {
                    len: len as u16,
                    size,
                }
            }
            Built::Xor { first, len } => {
                let size = self.write_children(first, len, out);
                Node::Xor {
                    len: len as u16,
                    size,
                }
            }
        };
        out.push(node);
    }

    /// Returns the number of the written nodes.
    fn write_children(&self, first: u32, len: u32, out: &mut Vec<Node<'a>>) -> u16 {
        let start = out.len();
        for child in &self.children[first as usize..(first + len) as usize] {
            self.write(*child, out);
        }
        (out.len() - start) as u16
    }
}

/// `not (a < 5)` -> `a >= 5`, `None` for an operator without an inverse.
fn inverse(op: Op) -> Option<Op> {
    Some(match op {
        Op::Eq => Op::Neq,
        Op::Neq => Op::Eq,
        Op::Lt => Op::Ge,
        Op::Le => Op::Gt,
        Op::Gt => Op::Le,
        Op::Ge => Op::Lt,
        _ => return None,
    })
}

/// The result of [`Optimizer::merge_ranges`].
#[derive(PartialEq)]
enum Ranges {
    Possible,
    /// One range matches nothing, so the whole `and` is `FALSE`.
    Impossible,
}

#[derive(Clone, Copy)]
struct Bound<'a> {
    path: Option<&'a str>,
    value: Value<'a>,
    is_lower: bool,
    inclusive: bool,
}

/// What a lower and an upper bound of the same path are together.
enum Range<'a> {
    /// `a >= 1 and a <= 5`
    Between(Value<'a>, Value<'a>),
    /// `a > 10 and a < 5`
    Impossible,
    /// Not comparable (only numbers are) or exclusive (`a > 1 and a < 5`): nothing to do.
    Open,
}

fn range<'a>(lower: Bound<'a>, upper: Bound<'a>) -> Range<'a> {
    let inclusive = lower.inclusive && upper.inclusive;
    match compare(lower.value, upper.value) {
        Some(Ordering::Greater) => Range::Impossible,
        Some(Ordering::Equal) if !inclusive => Range::Impossible,
        Some(_) if inclusive => Range::Between(lower.value, upper.value),
        _ => Range::Open,
    }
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

#[cfg(test)]
mod tests {
    use super::super::lexer::MAX_INPUT_LEN;
    use super::super::parser::{parse, parse_with_custom_ops};
    use super::*;
    use test_case::test_case;

    fn plan(input: &str) -> String {
        let optimized = optimize(parse(input).unwrap());
        // the result of the optimizer is stable: there is nothing left to do
        let plan = optimized.to_string();
        assert_eq!(plan, optimize(optimized).to_string(), "{input}");
        // the single-pass parser creates the same tree, so the plan is the same
        let ast = super::super::parser_spp::parse(input).unwrap();
        assert_eq!(ast, parse(input).unwrap(), "{input}");
        assert_eq!(plan, optimize(ast).to_string(), "{input}");
        plan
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
    #[test_case("not a oneof (1, 2)", "(not a oneof 1 2)"; "not oneof")]
    #[test_case("not > 5", "<= 5"; "without path")]
    fn not(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("not (a = 1 or b = 2)", "(and a != 1 b != 2)"; "not or")]
    #[test_case("not (a != 1 and b != 2)", "(or a = 1 b = 2)"; "not and")]
    #[test_case(
        "not (a != 1 and (b != 2 or not c like 'x'))",
        "(or a = 1 (and c like 'x' b = 2))"; "nested"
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

    #[test_case("a = 1 xor b = 2", "(xor a = 1 b = 2)"; "nothing to do")]
    #[test_case("c = 3 xor b oneof (1, 2) xor a != 1", "(xor c = 3 b oneof 1 2 a != 1)"; "order of the query")]
    #[test_case("(a = 1 xor b = 2) xor (c = 3 xor d = 4)", "(xor a = 1 b = 2 c = 3 d = 4)"; "flatten")]
    #[test_case("a = 1 xor (b = 2 or c = 3) xor d = 4 and e = 5", "(xor a = 1 (or b = 2 c = 3) (and d = 4 e = 5))"; "other nodes are children")]
    #[test_case("not (a = 1 xor b = 2)", "(xor a != 1 b = 2)"; "not")]
    #[test_case("not (a like 'x' xor b = 2)", "(xor a like 'x' b != 2)"; "not into the predicate with inverse")]
    #[test_case("not (a like 'x' xor b like 'y')", "(xor (not a like 'x') b like 'y')"; "not without inverse")]
    #[test_case("not (a like 'x' xor not b like 'y')", "(xor a like 'x' b like 'y')"; "not into the predicate with not")]
    #[test_case("a = 1 xor not a = 1", "true"; "duplicate with not")]
    #[test_case("a like 'x' xor b = 2 xor not a like 'x'", "b != 2"; "duplicate with not and an other")]
    #[test_case("not a < 1 xor a >= 1 xor b = 2", "b = 2"; "duplicates after inverting")]
    #[test_case("not not (a = 1 xor b = 2)", "(xor a = 1 b = 2)"; "double negative")]
    #[test_case("not ((a = 1 or b = 2) xor c = 3)", "(xor (or a = 1 b = 2) c != 3)"; "not into the first predicate")]
    #[test_case("not ((a = 1 or b = 2) xor (c = 3 and d = 4))", "(xor (and a != 1 b != 2) (and c = 3 d = 4))"; "not into the first child")]
    #[test_case("not a = 1 xor not b = 2", "(xor a != 1 b != 2)"; "not of the children")]
    #[test_case("a = 1 xor not (b = 2 xor c = 3)", "(xor a != 1 b = 2 c = 3)"; "not of a nested xor")]
    #[test_case("a = 1 xor not (b = 2 xor not (c = 3 xor d = 4))", "(xor a = 1 b = 2 c = 3 d = 4)"; "two nots of nested xor")]
    #[test_case("a = 1 xor a = 1", "false"; "duplicates")]
    #[test_case("a = 1 xor b = 2 xor a = 1", "b = 2"; "duplicates with an other")]
    #[test_case("a = 1 xor a = 1 xor a = 1", "a = 1"; "three duplicates")]
    #[test_case("a = 1 xor b = 2 xor a = 1 xor b = 2 xor c = 3 xor d = 4", "(xor c = 3 d = 4)"; "two pairs")]
    #[test_case("not (a = 1 xor a = 1)", "true"; "not duplicates")]
    #[test_case("a = 1 xor (b > 10 and b < 5)", "a = 1"; "false child")]
    #[test_case("(b > 10 and b < 5) xor (c > 10 and c < 5)", "false"; "only false children")]
    #[test_case("a = 1 and (b = 2 xor b = 2)", "false"; "false in and")]
    #[test_case("a = 1 or (b = 2 xor b = 2)", "a = 1"; "false in or")]
    #[test_case("not (a = 1 and (b = 2 xor c = 3))", "(or a != 1 (xor b != 2 c = 3))"; "after de morgan")]
    fn xor(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case(&[Node::True], "(xor a != 1 b = 2)"; "true")]
    #[test_case(&[Node::False], "(xor a = 1 b = 2)"; "false")]
    #[test_case(&[Node::True, Node::True], "(xor a = 1 b = 2)"; "two true")]
    #[test_case(&[Node::True, Node::Not], "(xor a = 1 b = 2)"; "not true")]
    fn xor_with_constant(constant: &[Node<'static>], expected: &str) {
        // the parser creates no constants, so the tree is built by hand: a = 1 xor <constant> xor b = 2
        let predicate = |path, value| {
            Node::Predicate(Predicate {
                path: Some(path),
                op: Op::Eq,
                values: Values::One(Value::Int(value)),
            })
        };
        let mut nodes = vec![predicate("a", 1)];
        nodes.extend_from_slice(constant);
        nodes.push(predicate("b", 2));
        let (len, size) = (
            2 + constant.iter().filter(|n| **n != Node::Not).count() as u16,
            nodes.len() as u16,
        );
        nodes.push(Node::Xor { len, size });

        let ast = Ast {
            nodes,
            values: vec![],
        };
        assert_eq!(expected, optimize(ast).to_string());
    }

    #[test]
    fn xor_only_constants() {
        let xor = |nodes: &[Node<'static>]| {
            let mut nodes = nodes.to_vec();
            let len = nodes.len() as u16;
            nodes.push(Node::Xor { len, size: len });
            optimize(Ast {
                nodes,
                values: vec![],
            })
            .to_string()
        };
        assert_eq!("false", xor(&[Node::False, Node::False]));
        assert_eq!("true", xor(&[Node::True, Node::False]));
        assert_eq!("false", xor(&[Node::True, Node::True]));
        assert_eq!("true", xor(&[Node::True, Node::True, Node::True]));
    }

    #[test_case("not (tags < 5 xor a < 5)", "(xor tags < 5 a >= 5)"; "not into the predicate with inverse")]
    #[test_case("not (tags < 5 xor tags > 7)", "(xor (not tags < 5) tags > 7)"; "not stays")]
    fn xor_can_not_invert(input: &str, expected: &str) {
        let ast = parse(input).unwrap();
        assert_eq!(expected, optimize_with_estimate(ast, &Tags).to_string());
    }

    #[test_case("a = 1 and a = 1", "a = 1"; "and")]
    #[test_case("a = 1 or b = 2 or a = 1", "(or a = 1 b = 2)"; "or")]
    #[test_case("a like 'x' and not not a like 'x'", "a like 'x'"; "double negative")]
    #[test_case("a = 1 and a = 2", "(and a = 1 a = 2)"; "not the same")]
    fn duplicates(input: &str, expected: &str) {
        assert_eq!(expected, plan(input));
    }

    #[test_case("a >= 1 and a <= 5", "a between 1 5"; "between")]
    #[test_case("a <= 5 and b = 2 and a >= 1", "(and a between 1 5 b = 2)"; "between with others")]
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

    // the last child is checked first
    #[test_case("a != 1 and b > 2 and c = 3", "(and a != 1 b > 2 c = 3)"; "and")]
    #[test_case("a = 1 and b oneof (1, 2, 3) and c oneof (1)", "(and b oneof 1 2 3 a = 1 c oneof 1)"; "and oneof")]
    #[test_case("not a like 'x' and b != 1", "(and (not a like 'x') b != 1)"; "not is checked last")]
    #[test_case("c = 3 or b > 2 or a != 1", "(or c = 3 b > 2 a != 1)"; "or")]
    #[test_case("(a != 1 or b != 2) and c > 3", "(and (or a != 1 b != 2) c > 3)"; "and with or")]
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
            "(and city = 'Berlin' age > 30 name = 'Paul')",
            optimize_with_estimate(ast, &Index).to_string()
        );
    }

    /// `tags` is a list of values, so it can not be inverted
    struct Tags;

    impl Estimate for Tags {
        fn estimate(&self, path: Option<&str>, op: Op, values: &[Value<'_>]) -> u64 {
            ByOp.estimate(path, op, values)
        }

        fn can_invert(&self, path: Option<&str>) -> bool {
            path != Some("tags")
        }
    }

    #[test_case("not tags < 5", "(not tags < 5)"; "not lt")]
    #[test_case("not tags = 5", "(not tags = 5)"; "not eq")]
    #[test_case("not not tags < 5", "tags < 5"; "double negative")]
    #[test_case("not (tags < 5 or a < 5)", "(and (not tags < 5) a >= 5)"; "de morgan")]
    #[test_case("tags >= 1 and tags <= 5", "(and tags >= 1 tags <= 5)"; "no between")]
    #[test_case("tags > 10 and tags < 5", "(and tags > 10 tags < 5)"; "not impossible")]
    #[test_case("not tags < 1 and not tags > 5", "(and (not tags < 1) (not tags > 5))"; "no between after not")]
    #[test_case("tags > 10 and tags > 10", "tags > 10"; "duplicates are still removed")]
    #[test_case("a >= 1 and tags > 3 and a <= 5", "(and tags > 3 a between 1 5)"; "other paths are not affected")]
    fn can_not_invert(input: &str, expected: &str) {
        let ast = parse(input).unwrap();
        assert_eq!(expected, optimize_with_estimate(ast, &Tags).to_string());
    }

    #[test]
    fn custom_op() {
        let ast = parse_with_custom_ops("not name starts_with 'P'", &["starts_with"]).unwrap();
        assert_eq!("(not name starts_with 'P')", optimize(ast).to_string());
    }

    #[test]
    fn long_chain() {
        // must not overflow the stack: the longest chain, which fits into the input
        // (`a=1` has only 3 bytes, but the same predicates would be removed as duplicates)
        let mut input = String::from("a0=0");
        let mut len: u16 = 1;
        loop {
            let next = format!(" and a{len}={len}");
            if input.len() + next.len() > MAX_INPUT_LEN {
                break;
            }
            input.push_str(&next);
            len += 1;
        }
        assert!(len > 4_000, "{len}");

        let plan = optimize(parse(&input).unwrap());
        assert_eq!(Node::And { len, size: len }, *plan.node(plan.root()));
    }

    #[test]
    fn ast_api() {
        let ast = optimize(parse("a = 1 and b oneof (2, 3)").unwrap());
        assert_eq!(Node::And { len: 2, size: 2 }, *ast.node(ast.root()));
        // the child, which is checked first, is returned first
        let children: Vec<NodeId> = ast.children(ast.root()).collect();
        assert_eq!(2, children.len());

        let Node::Predicate(predicate) = *ast.node(children[0]) else {
            panic!("expected predicate");
        };
        assert_eq!((Some("a"), Op::Eq), (predicate.path, predicate.op));
        assert_eq!([Value::Int(1)], ast.values(&predicate));

        let Node::Predicate(predicate) = *ast.node(children[1]) else {
            panic!("expected predicate");
        };
        assert_eq!(Some("b"), predicate.path);
        assert_eq!(Op::OneOf, predicate.op);
        assert_eq!([Value::Int(2), Value::Int(3)], ast.values(&predicate));
    }

    #[test_case(Node::True, "false"; "not true")]
    #[test_case(Node::False, "true"; "not false")]
    fn not_constant(constant: Node<'static>, expected: &str) {
        // the parser creates no constants, so the tree is built by hand: not <constant>
        let ast = Ast {
            nodes: vec![constant, Node::Not],
            values: vec![],
        };
        assert_eq!(expected, optimize(ast).to_string());
    }
}

#[cfg(test)]
mod proptests {
    use super::super::query::{all, and, eq, ne, not, or, xor, Expr};
    use super::*;
    use proptest::prelude::*;

    /// Every path is a variable, which is `true` or `false`: `v0 = 1` is the variable itself
    /// and `v0 != 1` is its opposite.
    const VARS: [&str; 4] = ["v0", "v1", "v2", "v3"];

    /// `vars` has one bit per variable.
    fn eval(ast: &Ast<'_>, id: NodeId, vars: u8) -> bool {
        let mut children = ast.children(id);
        match *ast.node(id) {
            Node::True => true,
            Node::False => false,
            Node::And { .. } => children.all(|child| eval(ast, child, vars)),
            Node::Or { .. } => children.any(|child| eval(ast, child, vars)),
            Node::Xor { .. } => children.fold(false, |odd, child| odd ^ eval(ast, child, vars)),
            Node::Not => !eval(ast, ast.child_for_not(id), vars),
            Node::Predicate(predicate) => {
                let var = VARS
                    .iter()
                    .position(|var| Some(*var) == predicate.path)
                    .unwrap();
                let value = vars & (1 << var) != 0;
                match predicate.op {
                    Op::Eq => value,
                    Op::Neq => !value,
                    op => panic!("unexpected operator: {op}"),
                }
            }
        }
    }

    fn expr() -> impl Strategy<Value = Expr<'static>> {
        let leaf = prop_oneof![
            8 => (0..VARS.len(), any::<bool>()).prop_map(|(var, is_eq)| {
                if is_eq {
                    eq(VARS[var], 1)
                } else {
                    ne(VARS[var], 1)
                }
            }),
            1 => Just(all()),
            1 => Just(or([])),
        ];
        leaf.prop_recursive(5, 48, 5, |inner| {
            prop_oneof![
                1 => prop::collection::vec(inner.clone(), 0..5).prop_map(and),
                1 => prop::collection::vec(inner.clone(), 0..5).prop_map(or),
                3 => prop::collection::vec(inner.clone(), 0..5).prop_map(xor),
                2 => inner.prop_map(not),
            ]
        })
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(2000))]

        /// The optimizer does not change, which items match.
        #[test]
        fn same_result(expr in expr()) {
            let ast = expr.into_ast();
            let optimized = optimize(ast.clone());
            for vars in 0..1u8 << VARS.len() {
                prop_assert_eq!(
                    eval(&ast, ast.root(), vars),
                    eval(&optimized, optimized.root(), vars),
                    "vars: {:04b}\n   query: {}\noptimized: {}", vars, &ast, &optimized
                );
            }
        }
    }
}
