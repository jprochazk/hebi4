use std::{marker::PhantomData, num::NonZeroU64};

use super::{Ast, NodeKind};
use crate::span::Span;

#[allow(non_camel_case_types)]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct u24(u32);

impl u24 {
    pub const MAX: u24 = u24(0x00FF_FFFF);
    pub const MIN: u24 = u24(0);
    pub const ZERO: u24 = u24(0);

    #[inline]
    pub const fn new(v: u32) -> Self {
        assert!(v <= Self::MAX.0, "value is out of bounds for u24");
        Self(v)
    }

    #[inline]
    pub const fn get(self) -> u32 {
        self.0
    }
}

impl std::fmt::Debug for u24 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <u32 as std::fmt::Debug>::fmt(&self.get(), f)
    }
}

#[allow(non_camel_case_types)]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct u56(u64);

impl u56 {
    pub const MAX: u56 = u56(0x00FF_FFFF_FFFF_FFFF);
    pub const MIN: u56 = u56(0);
    pub const ZERO: u56 = u56(0);

    #[inline]
    pub const fn new(v: u64) -> Self {
        assert!(v <= Self::MAX.0, "value is out of bounds for u56");
        Self(v)
    }

    #[inline]
    pub const fn get(self) -> u64 {
        self.0
    }

    #[inline]
    pub(crate) const fn from_u56(v: u56) -> Self {
        v
    }

    #[inline]
    pub(crate) const fn into_u56(self) -> u56 {
        self
    }
}

impl std::fmt::Debug for u56 {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        <u64 as std::fmt::Debug>::fmt(&self.get(), f)
    }
}

pub(crate) trait IntoU56 {
    fn into_u56(self) -> u56;
}

pub(crate) trait FromU56 {
    fn from_u56(v: u56) -> Self;
}

impl IntoU56 for bool {
    #[inline]
    fn into_u56(self) -> u56 {
        u56::new(self as u64)
    }
}

impl FromU56 for bool {
    #[inline]
    fn from_u56(v: u56) -> Self {
        v.get() != 0
    }
}

impl IntoU56 for f32 {
    #[inline]
    fn into_u56(self) -> u56 {
        u56::new(self.to_bits() as u64)
    }
}

impl FromU56 for f32 {
    #[inline]
    fn from_u56(v: u56) -> Self {
        f32::from_bits(v.get() as u32)
    }
}

impl IntoU56 for u32 {
    #[inline]
    fn into_u56(self) -> u56 {
        u56::new(self as u64)
    }
}

impl FromU56 for u32 {
    #[inline]
    fn from_u56(v: u56) -> Self {
        v.get() as u32
    }
}

impl IntoU56 for i32 {
    #[inline]
    fn into_u56(self) -> u56 {
        u56::new(self as u32 as u64)
    }
}

impl FromU56 for i32 {
    #[inline]
    fn from_u56(v: u56) -> Self {
        v.get() as u32 as i32
    }
}

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Packed(NonZeroU64);

const _: () = assert!(size_of::<Option<Packed>>() == size_of::<Packed>());

impl Packed {
    #[inline]
    pub fn kind(&self) -> NodeKind {
        NodeKind::from_u8(self.0.get() as u8)
    }

    #[inline]
    pub(crate) fn kind_only(kind: NodeKind) -> Self {
        let raw = kind as u8 as u64;
        Self(NonZeroU64::new(raw).expect("NodeKind tag must be non-zero"))
    }

    #[inline]
    pub(crate) fn fixed_arity(kind: NodeKind, index: u32) -> Self {
        Self::fixed_arity_inline(kind, u24::ZERO, index)
    }

    #[inline]
    pub(crate) fn fixed_arity_inline(kind: NodeKind, value: u24, index: u32) -> Self {
        let raw = (kind as u8 as u64) | ((value.get() as u64) << 8) | ((index as u64) << 32);
        Self(NonZeroU64::new(raw).expect("NodeKind tag must be non-zero"))
    }

    #[inline]
    pub(crate) fn variable_arity(kind: NodeKind, length: u24, index: u32) -> Self {
        Self::fixed_arity_inline(kind, length, index)
    }

    #[inline]
    pub(crate) fn mixed_arity(kind: NodeKind, length: u24, index: u32) -> Self {
        Self::fixed_arity_inline(kind, length, index)
    }

    #[inline]
    pub(crate) fn inline(kind: NodeKind, value: u56) -> Self {
        let raw = (kind as u8 as u64) | (value.get() << 8);
        Self(NonZeroU64::new(raw).expect("NodeKind tag must be non-zero"))
    }

    #[inline]
    pub(crate) fn index(&self) -> usize {
        (self.0.get() >> 32) as usize
    }

    #[inline]
    pub(crate) fn u24(&self) -> u24 {
        u24(((self.0.get() >> 8) & (u24::MAX.get() as u64)) as u32)
    }

    #[inline]
    pub(crate) fn u56(&self) -> u56 {
        u56(self.0.get() >> 8)
    }
}

/// Conversion trait to/from [`Packed`].
pub trait PackedNode: Copy {
    /// Check if `kind` matches `Self`'s kind.
    fn check_kind(kind: NodeKind) -> bool;

    fn from_packed(v: Packed) -> Self;

    fn into_packed(self) -> Packed;
}

#[derive(Clone, Copy, Debug)]
pub struct NodeCastError;

impl std::fmt::Display for NodeCastError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "invalid cast between node types")
    }
}

impl std::error::Error for NodeCastError {}

pub trait Pack {
    type Node;

    fn pack(self, ast: &mut Ast) -> Self::Node;
}

pub struct Node<'a, T: PackedNode> {
    pub(super) ast: &'a Ast,
    pub(super) node: T,
}

impl<'a, T: PackedNode> Clone for Node<'a, T> {
    fn clone(&self) -> Self {
        Node {
            ast: self.ast,
            node: self.node,
        }
    }
}

impl<'a, T: PackedNode> Copy for Node<'a, T> {}

impl<'a, T: PackedNode> std::ops::Deref for Node<'a, T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.node
    }
}

#[derive(Clone, Copy)]
pub struct ValueNode<'a, T> {
    pub(super) ast: &'a Ast,
    pub(super) value: T,
}

impl<'a, T> std::ops::Deref for ValueNode<'a, T> {
    type Target = T;

    fn deref(&self) -> &Self::Target {
        &self.value
    }
}

pub struct NodeList<'a, T> {
    pub(super) ast: &'a Ast,
    pub(super) first_node_index: usize,
    pub(super) len: usize,
    pub(super) _type: PhantomData<&'a [T]>,
}

impl<'a, T: PackedNode> NodeList<'a, T> {
    #[inline]
    pub fn empty(ast: &'a Ast) -> Self {
        NodeList {
            ast,
            first_node_index: 0,
            len: 0,
            _type: PhantomData,
        }
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.len
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }

    #[inline]
    pub fn get(&self, index: usize) -> Option<Node<'a, T>> {
        if index >= self.len {
            return None;
        }

        Some(Node {
            ast: self.ast,
            node: T::from_packed(self.ast.nodes[self.first_node_index + index]),
        })
    }

    #[inline]
    pub fn get_span(&self, index: usize) -> Option<Span> {
        if index >= self.len {
            return None;
        }

        Some(self.ast.spans[self.first_node_index + index])
    }

    #[inline]
    pub fn slice(&self, range: std::ops::Range<usize>) -> NodeList<'a, T> {
        if range.start >= range.end || range.end > self.len {
            return NodeList::empty(self.ast);
        }

        NodeList {
            ast: self.ast,
            first_node_index: self.first_node_index + range.start,
            len: range.end - range.start,
            _type: PhantomData,
        }
    }

    #[inline]
    pub fn last(&self) -> Option<Node<'a, T>> {
        if self.is_empty() {
            return None;
        }

        self.get(self.len() - 1)
    }

    #[inline]
    pub fn iter(&self) -> NodeListIter<'a, T> {
        NodeListIter {
            list: *self,
            front: 0,
            back: self.len,
        }
    }
}

impl<'a, T: PackedNode> Clone for NodeList<'a, T> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'a, T: PackedNode> Copy for NodeList<'a, T> {}

impl<'a, T: PackedNode> IntoIterator for NodeList<'a, T> {
    type Item = Node<'a, T>;

    type IntoIter = NodeListIter<'a, T>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

pub struct NodeListIter<'a, T> {
    list: NodeList<'a, T>,
    front: usize,
    back: usize,
}

impl<'a, T: PackedNode> Iterator for NodeListIter<'a, T> {
    type Item = Node<'a, T>;

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        if self.front == self.back {
            return None;
        }
        let node = self.list.get(self.front)?;
        self.front += 1;
        Some(node)
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = self.back - self.front;
        (remaining, Some(remaining))
    }
}

impl<'a, T: PackedNode> DoubleEndedIterator for NodeListIter<'a, T> {
    #[inline]
    fn next_back(&mut self) -> Option<Self::Item> {
        if self.front == self.back {
            return None;
        }
        self.back -= 1;
        self.list.get(self.back)
    }
}

impl<'a, T: PackedNode> ExactSizeIterator for NodeListIter<'a, T> {}

impl<'a, T: PackedNode> std::iter::FusedIterator for NodeListIter<'a, T> {}

impl<'a, T: PackedNode> Clone for NodeListIter<'a, T> {
    fn clone(&self) -> Self {
        NodeListIter {
            list: self.list,
            front: self.front,
            back: self.back,
        }
    }
}

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct Opt<T>(Packed, PhantomData<T>);

impl<T: PackedNode> PackedNode for Opt<T> {
    #[inline]
    fn check_kind(kind: NodeKind) -> bool {
        kind == NodeKind::None || T::check_kind(kind)
    }

    #[inline]
    fn from_packed(v: Packed) -> Self {
        debug_assert!(Self::check_kind(v.kind()));
        Self(v, PhantomData)
    }

    #[inline]
    fn into_packed(self) -> Packed {
        self.0
    }
}

impl<T: PackedNode> Opt<T> {
    #[inline]
    pub fn some(v: T) -> Self {
        Self(v.into_packed(), PhantomData)
    }

    #[inline]
    pub fn none() -> Self {
        Self(Packed::kind_only(NodeKind::None), PhantomData)
    }

    #[inline]
    pub fn is_some(&self) -> bool {
        !self.is_none()
    }

    #[inline]
    pub fn is_none(&self) -> bool {
        matches!(self.0.kind(), NodeKind::None)
    }

    #[inline]
    pub fn unwrap(self) -> T {
        if self.is_none() {
            panic!("unwrapped an Opt::None value");
        }
        T::from_packed(self.0)
    }

    #[inline]
    pub fn as_option(self) -> Option<T> {
        self.is_some().then(|| T::from_packed(self.0))
    }
}

impl<'a, T: PackedNode> Node<'a, Opt<T>> {
    #[inline]
    pub fn as_option(&self) -> Option<Node<'a, T>> {
        self.node.as_option().map(|node| Node {
            ast: self.ast,
            node,
        })
    }
}

impl<'a, T: PackedNode> std::fmt::Debug for Node<'a, Opt<T>>
where
    Node<'a, T>: std::fmt::Debug,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&self.as_option(), f)
    }
}

pub(crate) struct DebugIter<T>(pub(crate) T);

impl<T: Clone + Iterator<Item = I>, I: std::fmt::Debug> std::fmt::Debug for DebugIter<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.0.clone()).finish()
    }
}
