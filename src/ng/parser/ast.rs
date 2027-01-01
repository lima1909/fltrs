//! The tree of a filter query: the result of both parsers and of the optimizer.
//!
//! The AST is flat: all nodes are in one `Vec`, in postorder. The children of a node are
//! directly before it, so they are not stored at all and there is no `Box` per node.
//! A single value is a part of its predicate, only the values of `oneof` and `between`
//! are in a second `Vec`.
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

    Like = 6,
    Fuzzy = 7,
    Sounds = 8,

    /// has one or more values: `oneof (1, 2, 3)`
    OneOf = 9,
    /// has exactly two values: `between 1 and 5`
    Between = 10,

    /// An operator registered as custom operator of a parser: `name starts_with "P"`.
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
            Op::OneOf => write!(fm, "oneof"),
            Op::Between => write!(fm, "between"),
            Op::Custom(name) => write!(fm, "{name}"),
        }
    }
}

#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Value<'a> {
    Bool(bool),
    Int(i64),
    Float(f64),
    Text(&'a str),
    /// A placeholder for a value, which is not a part of the query: `$1`. It is the
    /// number of the placeholder, the first one is `1`.
    ///
    /// The value is set, when the query is translated, see
    /// [`Filter::compile_with`](super::filter::Filter::compile_with).
    Param(u16),
}

impl fmt::Display for Value<'_> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Bool(b) => write!(fm, "{b}"),
            Value::Int(i) => write!(fm, "{i}"),
            Value::Float(f) => write!(fm, "{f:?}"),
            Value::Text(t) => write!(fm, "'{t}'"),
            Value::Param(number) => write!(fm, "${number}"),
        }
    }
}

pub trait FromValue<'a>: Sized {
    fn to(value: &Value<'a>) -> Option<Self>;
}

impl<'a> FromValue<'a> for bool {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Bool(v) => Some(v),
            _ => None,
        }
    }
}

impl<'a> FromValue<'a> for i64 {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Int(v) => Some(v),
            Value::Float(v) => {
                // const MIN: f64 = i64::MIN as f64;
                // const MAX_EXCL: f64 = -(i64::MIN as f64);
                //
                // let r = v.round(); // or .trunc(), .floor(), .ceil()
                // if !r.is_finite() || r < MIN || r >= MAX_EXCL {
                //     None
                // } else {
                //     Some(v as i64)
                // }

                //TODO: is this correct or above
                if v.fract() == 0.0 {
                    Some(v as i64)
                } else {
                    None
                }
            }
            _ => None,
        }
    }
}

impl<'a> FromValue<'a> for f64 {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Int(v) => Some(v as f64),
            Value::Float(v) => Some(v),
            _ => None,
        }
    }
}

impl<'a> FromValue<'a> for &'a str {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Text(v) => Some(v),
            _ => None,
        }
    }
}

impl<'a> FromValue<'a> for String {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Text(v) => Some(v.into()),
            _ => None,
        }
    }
}

impl<'a> FromValue<'a> for Box<str> {
    fn to(value: &Value<'a>) -> Option<Self> {
        match *value {
            Value::Text(v) => Some(Box::from(v)),
            _ => None,
        }
    }
}

/// The values of a [`Predicate`].
#[derive(Debug, PartialEq, Clone, Copy)]
pub(crate) enum Values<'a> {
    /// The most predicates have exactly one value: it needs no place in the list.
    One(Value<'a>),
    /// `oneof`: 1.., `between`: 2 values in the list of the [`Ast`].
    Many { pos: u16, len: u16 },
}

impl<'a> Values<'a> {
    /// The values as slice, `list` are the values of the [`Ast`].
    #[inline]
    pub(crate) fn as_slice<'s>(&'s self, list: &'s [Value<'a>]) -> &'s [Value<'a>] {
        match self {
            Values::One(value) => std::slice::from_ref(value),
            Values::Many { pos, len } => &list[*pos as usize..*pos as usize + *len as usize],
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
    /// See [`Ast::values`].
    pub(crate) values: Values<'a>,
}

/// Index of a [`Node`] in the [`Ast`].
pub type NodeId = u16;

/// A node of the [`Ast`]. The parser and the optimizer use the same nodes,
/// so a query can be executed with or without the optimizer.
///
/// The nodes are in postorder: every child is before its parent and a subtree is
/// one block of nodes, which ends with its root.
#[derive(Debug, PartialEq, Clone, Copy)]
pub enum Node<'a> {
    /// Matches every item. The parsers never create it, only the optimizer and the query functions.
    True,
    /// Matches no item, like `a > 10 and a < 5`. The parsers never create it,
    /// only the optimizer and the query functions.
    False,
    /// Two or more children, see [`Ast::children`].
    And {
        /// Number of the children.
        len: u16,
        /// Number of the nodes of all children: they are directly before this node.
        size: u16,
    },
    /// Two or more children, see [`Ast::children`].
    Or {
        /// Number of the children.
        len: u16,
        /// Number of the nodes of all children: they are directly before this node.
        size: u16,
    },
    /// The child is the node directly before, see [`Ast::child_for_not`].
    Not,
    Predicate(Predicate<'a>),
}

/// The result of the parsers and of the optimizer: a flat tree.
#[derive(Debug, PartialEq, Clone)]
pub struct Ast<'a> {
    /// In postorder: the root is the last node.
    pub(crate) nodes: Vec<Node<'a>>,
    /// Only the values of `oneof` and `between`.
    pub(crate) values: Vec<Value<'a>>,
}

impl<'a> Ast<'a> {
    /// The root is the last node.
    #[inline]
    pub fn root(&self) -> NodeId {
        self.nodes.len() as NodeId - 1
    }

    #[inline]
    pub fn node(&self, id: NodeId) -> &Node<'a> {
        &self.nodes[id as usize]
    }

    /// The child of a [`Node::Not`].
    #[inline]
    pub fn child_for_not(&self, id: NodeId) -> NodeId {
        id - 1
    }

    /// The children of a [`Node::And`] or a [`Node::Or`], **from the last to the first**:
    /// `a and b and c` returns `c`, `b`, `a`. For every other node there are no children.
    ///
    /// The children are not stored: the last child is the node before its parent and
    /// every other child is the node before the subtree of its sibling.
    ///
    /// The optimizer puts the child, which should be checked first, at the end:
    /// so it is the first child, which is returned here.
    #[inline]
    pub fn children(&self, id: NodeId) -> Children<'_, 'a> {
        Children::new(&self.nodes, id)
    }

    /// The values of a [`Node::Predicate`]: `oneof`: 1.., `between`: 2, otherwise 1
    #[inline]
    pub fn values<'s>(&'s self, predicate: &'s Predicate<'a>) -> &'s [Value<'a>] {
        predicate.values.as_slice(&self.values)
    }

    fn fmt_node(&self, id: NodeId, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self.node(id) {
            Node::True => fm.write_str("true"),
            Node::False => fm.write_str("false"),
            Node::And { .. } => self.fmt_children("and", id, fm),
            Node::Or { .. } => self.fmt_children("or", id, fm),
            Node::Not => {
                fm.write_str("(not ")?;
                self.fmt_node(self.child_for_not(id), fm)?;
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

    fn fmt_children(&self, name: &str, id: NodeId, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fm, "({name}")?;
        // in the order of the nodes: from the first to the last
        let mut children: Vec<NodeId> = self.children(id).collect();
        children.reverse();
        for child in children {
            fm.write_str(" ")?;
            self.fmt_node(child, fm)?;
        }
        fm.write_str(")")
    }
}

/// Shows the tree as S-expression: `(and a = 1 (or b > 2 (not c like 'x')))`.
impl fmt::Display for Ast<'_> {
    fn fmt(&self, fm: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.fmt_node(self.root(), fm)
    }
}

/// The children of a node, from the last to the first, see [`Ast::children`].
#[derive(Debug, Clone)]
pub struct Children<'s, 'a> {
    nodes: &'s [Node<'a>],
    /// The root of the next child.
    next: NodeId,
    /// Number of the children, which are not returned yet.
    len: u16,
}

impl<'s, 'a> Children<'s, 'a> {
    #[inline]
    pub(crate) fn new(nodes: &'s [Node<'a>], id: NodeId) -> Self {
        let len = match nodes[id as usize] {
            Node::And { len, .. } | Node::Or { len, .. } => len,
            _ => 0,
        };
        Self {
            nodes,
            next: id.wrapping_sub(1),
            len,
        }
    }
}

impl Iterator for Children<'_, '_> {
    type Item = NodeId;

    /*
    1)  exampe query: a = 1 and (b = 2 or c = 3)


    Index	Node	            Details
    ---------------------------------------------------------------------------------------------------------
    0	        Node::Predicate	    path: Some("a"), op: Op::Eq, values: Values::One(Value::Int(1))
    1	        Node::Predicate	    path: Some("b"), op: Op::Eq, values: Values::One(Value::Int(2))
    2	        Node::Predicate	    path: Some("c"), op: Op::Eq, values: Values::One(Value::Int(3))
    3	        Node::Or	    len: 2 (2 children [1, 2]), size: 2 (start = 1; nodes.len - start; 3 - 1)
    4	        Node::And	    len: 2 (2 children [0, 3]), size: 4 (start = 0; nodes.len - start; 4 - 0)

    Index:  [0]     [1]     [2]     [3]                 [4]
    Node:   a = 1   b = 2   c = 3   Or(len=2, size=2)   And(len=2, size=4)

    * start with root (ast.root()), this is index 4 (And) => Children::new(&nodes, 4)
        - rootID: 4 (And)
            - next: Or  => Some(3) , children: 3 ('Or', direct left: id(4) - 1 = 3)
            - next: a=1 => Some(0) , id = 3 (OR), 2 (size of Or), 1 is or himself: 3 - (2 + 1) = 0
            - next: None
        - rootID: 3 (Or)
            - next: c=3 => Some(2) , children: 2 ('c=3', direct left: id(3) - 1 = 2)
            - next: b=2 => Some(1) , id = 2 (c=3), 0 (no size), 1 is or himself: 2 - (0 + 1) = 1
            - next: None

    */

    #[inline]
    fn next(&mut self) -> Option<NodeId> {
        if self.len == 0 {
            return None;
        }
        self.len -= 1;

        let child = self.next;
        // skip the subtree of the child: a `not` has only the node before it
        let mut root = child;
        while self.nodes[root as usize] == Node::Not {
            root -= 1;
        }
        let size = match self.nodes[root as usize] {
            Node::And { size, .. } | Node::Or { size, .. } => size,
            _ => 0,
        };
        self.next = root.wrapping_sub(size + 1);
        Some(child)
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.len as usize, Some(self.len as usize))
    }
}

impl ExactSizeIterator for Children<'_, '_> {}
