pub mod nodes;
mod runtime;

pub use nodes::*;
pub use runtime::*;

use crate::{
    intern::{Interner, simple::SimpleInterner},
    span::{Span, Spanned},
    token::Tokens,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum AssignOp {
    None,
    Add,
    Sub,
    Mul,
    // TODO: integer division
    Div,
    Rem,
}

#[rustfmt::skip]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum InfixOp {
    Or, And,
    Eq, Ne,
    Gt, Ge, Lt, Le,
    Add, Sub,
    // TODO: integer division
    Mul, Div, Rem,
}

impl InfixOp {
    #[inline]
    pub fn is_logical(self) -> bool {
        match self {
            InfixOp::Or | InfixOp::And => true,

            InfixOp::Eq
            | InfixOp::Ne
            | InfixOp::Gt
            | InfixOp::Ge
            | InfixOp::Lt
            | InfixOp::Le
            | InfixOp::Add
            | InfixOp::Sub
            | InfixOp::Mul
            | InfixOp::Div
            | InfixOp::Rem => false,
        }
    }

    #[inline]
    pub fn is_comparison(self) -> bool {
        match self {
            InfixOp::Eq | InfixOp::Ne | InfixOp::Gt | InfixOp::Ge | InfixOp::Lt | InfixOp::Le => {
                true
            }

            InfixOp::Or
            | InfixOp::And
            | InfixOp::Add
            | InfixOp::Sub
            | InfixOp::Mul
            | InfixOp::Div
            | InfixOp::Rem => false,
        }
    }

    #[inline]
    pub fn is_eq(self) -> bool {
        match self {
            InfixOp::Eq | InfixOp::Ne => true,

            InfixOp::Gt
            | InfixOp::Ge
            | InfixOp::Lt
            | InfixOp::Le
            | InfixOp::Or
            | InfixOp::And
            | InfixOp::Add
            | InfixOp::Sub
            | InfixOp::Mul
            | InfixOp::Div
            | InfixOp::Rem => false,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum PrefixOp {
    Minus,
    Not,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum RangeKind {
    // a..=b
    Inclusive,
    // a..b
    Exclusive,
}

macro_rules! roundtrip_u24_op {
    ($T:ident { $($val:literal => $var:ident),* $(,)? }) => {
        impl $T {
            pub(crate) fn from_u24(v: u24) -> Self {
                match v.get() {
                    $($val => Self::$var,)*
                    other => unreachable!("invalid {} tag: {other}", stringify!($T)),
                }
            }

            pub(crate) fn into_u24(self) -> u24 {
                u24::new(self as u32)
            }
        }
    };
}

/// Float which can't hold a NaN.
#[allow(non_camel_case_types)]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct f64n(u64);

impl f64n {
    #[inline]
    pub fn new(v: f64) -> Self {
        Self(v.to_bits())
    }

    #[inline]
    pub fn get(self) -> f64 {
        f64::from_bits(self.0)
    }
}

impl std::fmt::Debug for f64n {
    #[inline]
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&self.get(), f)
    }
}

impl std::ops::Add<f64n> for f64n {
    type Output = f64n;

    fn add(self, rhs: f64n) -> Self::Output {
        f64n::new(self.get() + rhs.get())
    }
}

impl std::ops::Sub<f64n> for f64n {
    type Output = f64n;

    fn sub(self, rhs: f64n) -> Self::Output {
        f64n::new(self.get() - rhs.get())
    }
}

impl std::ops::Mul<f64n> for f64n {
    type Output = f64n;

    fn mul(self, rhs: f64n) -> Self::Output {
        f64n::new(self.get() * rhs.get())
    }
}

impl std::ops::Div<f64n> for f64n {
    type Output = f64n;

    fn div(self, rhs: f64n) -> Self::Output {
        f64n::new(self.get() / rhs.get())
    }
}

impl std::ops::Rem<f64n> for f64n {
    type Output = f64n;

    fn rem(self, rhs: f64n) -> Self::Output {
        f64n::new(self.get() % rhs.get())
    }
}

roundtrip_u24_op!(AssignOp {
    0 => None,
    1 => Add,
    2 => Sub,
    3 => Mul,
    4 => Div,
    5 => Rem,
});
roundtrip_u24_op!(InfixOp {
    0 => Or,
    1 => And,
    2 => Eq,
    3 => Ne,
    4 => Gt,
    5 => Ge,
    6 => Lt,
    7 => Le,
    8 => Add,
    9 => Sub,
    10 => Mul,
    11 => Div,
    12 => Rem,
});
roundtrip_u24_op!(PrefixOp {
    0 => Minus,
    1 => Not,
});
roundtrip_u24_op!(RangeKind {
    0 => Inclusive,
    1 => Exclusive,
});

declare_intern_id!(pub StrId);
declare_intern_id!(pub IdentId);
declare_intern_id!(pub IntId);
declare_intern_id!(pub FloatId);

pub use private::Ast;
mod private {
    use super::*;

    pub struct Ast {
        root: Option<Root>,
        pub(crate) nodes: Vec<Packed>,
        pub(crate) spans: Vec<Span>,
        pub(crate) strings: Interner<StrId>,
        pub(crate) idents: Interner<IdentId>,
        pub(crate) ints: SimpleInterner<IntId, i64>,
        pub(crate) floats: SimpleInterner<FloatId, f64n>,
    }

    impl Ast {
        pub(crate) fn new(tokens: &Tokens<'_>) -> Self {
            Self {
                root: None,

                // le shrug
                nodes: Vec::with_capacity(tokens.len() / 2),
                spans: Vec::with_capacity(tokens.len() / 2),
                strings: Interner::with_capacity(tokens.len() / 16),
                idents: Interner::with_capacity(tokens.len() / 8),

                // really spitballin here
                ints: SimpleInterner::with_capacity(128),
                floats: SimpleInterner::with_capacity(128),
            }
        }

        pub(crate) fn set_root(&mut self, root: Root) {
            assert!(self.root.is_none());
            self.root = Some(root);
        }

        pub fn root(&self) -> Node<'_, Root> {
            let root = self.root.unwrap();
            Node {
                ast: self,
                node: root,
            }
        }

        pub fn nodes(&self) -> &[Packed] {
            &self.nodes
        }

        pub(crate) fn intern_ident(&mut self, ident: &str) -> IdentId {
            self.idents.intern(ident)
        }

        pub(crate) fn intern_str(&mut self, str: &str) -> StrId {
            self.strings.intern(str)
        }

        pub(crate) fn intern_int(&mut self, v: i64) -> IntId {
            self.ints.intern(v)
        }

        pub(crate) fn intern_float(&mut self, v: f64) -> FloatId {
            self.floats.intern(f64n::new(v))
        }

        pub(super) fn append(&mut self, nodes: &[Spanned<Packed>]) -> u32 {
            let index = self.nodes.len() as u32;

            self.spans.reserve(nodes.len());
            self.nodes.reserve(nodes.len());

            for node in nodes {
                self.spans.push(node.span);
                self.nodes.push(node.into_inner());
            }

            index
        }

        pub(super) fn append_packed<T: PackedNode>(&mut self, nodes: &[Spanned<T>]) -> u32 {
            let index = self.nodes.len() as u32;

            self.spans.reserve(nodes.len());
            self.nodes.reserve(nodes.len());

            for node in nodes {
                self.spans.push(node.span);
                self.nodes.push(node.into_inner().into_packed());
            }

            index
        }
    }
}

macro_rules! roundtrip_u56_id {
    ($T:ident) => {
        impl $T {
            pub(crate) fn from_u56(v: u56) -> Self {
                use crate::intern::Intern as _;
                let v = v.get() as u32;
                unsafe { Self::from_index(v) }
            }

            pub(crate) fn into_u56(self) -> u56 {
                use crate::intern::Intern as _;
                let v = self.index();
                u56::new(v as u64)
            }
        }
    };
}

roundtrip_u56_id!(StrId);
roundtrip_u56_id!(IdentId);
roundtrip_u56_id!(IntId);
roundtrip_u56_id!(FloatId);

impl std::fmt::Debug for Ast {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.root().fmt(f)
    }
}

macro_rules! interned_node_get {
    ($ty:ty, $out:ty, $kind:ident, $what_str:literal) => {
        impl<'a> Node<'a, $ty> {
            pub fn get(&self) -> &'a $out {
                self.ast
                    .$kind
                    .get(self.id().value)
                    .expect(concat!($what_str, " exists in `self.ast`"))
            }
        }
    };
}

interned_node_get!(Ident, str, idents, "ident");
interned_node_get!(Str, str, strings, "string");
interned_node_get!(Float64, f64n, floats, "float");
interned_node_get!(Int64, i64, ints, "integer");

macro_rules! interned_value_debug {
    ($ty:ty, $kind:ident) => {
        impl<'a> std::fmt::Debug for ValueNode<'a, $ty> {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                std::fmt::Debug::fmt(
                    self.ast
                        .$kind
                        .get(self.value)
                        .expect("interned value exists in `self.ast`"),
                    f,
                )
            }
        }
    };
}

interned_value_debug!(StrId, strings);
interned_value_debug!(IdentId, idents);
interned_value_debug!(IntId, ints);
interned_value_debug!(FloatId, floats);

macro_rules! delegate_value_debug {
    ($ty:ty) => {
        impl<'a> std::fmt::Debug for ValueNode<'a, $ty> {
            fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
                std::fmt::Debug::fmt(&self.value, f)
            }
        }
    };
}

delegate_value_debug!(u32);
delegate_value_debug!(f32);
delegate_value_debug!(i32);
delegate_value_debug!(bool);
delegate_value_debug!(InfixOp);
delegate_value_debug!(PrefixOp);
delegate_value_debug!(AssignOp);
delegate_value_debug!(RangeKind);

impl std::fmt::Debug for Packed {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.kind())
    }
}
