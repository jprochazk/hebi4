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

pub struct Node<T> {
    index: u32,
    _type: PhantomData<fn() -> T>,
}

impl<T> Node<T> {
    #[inline]
    pub(crate) fn new(index: u32) -> Self {
        Self {
            index,
            _type: PhantomData,
        }
    }

    #[inline]
    pub fn index(self) -> usize {
        self.index as usize
    }

    #[inline]
    pub fn span(self, ast: &Ast) -> Span {
        ast.spans[self.index as usize]
    }

    #[inline]
    pub fn debug<'a>(self, ast: &'a Ast) -> DebugNodeWrapper<'a, T>
    where
        Node<T>: DebugNode,
    {
        DebugNodeWrapper { ast, node: self }
    }

    #[inline]
    pub(crate) fn packed(self, ast: &Ast) -> Packed {
        ast.nodes[self.index as usize]
    }
}

impl<T> Clone for Node<T> {
    #[inline]
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Copy for Node<T> {}

impl<T> PartialEq for Node<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.index == other.index
    }
}

impl<T> Eq for Node<T> {}

impl<T> PartialOrd for Node<T> {
    #[inline]
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl<T> Ord for Node<T> {
    #[inline]
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.index.cmp(&other.index)
    }
}

impl<T> std::hash::Hash for Node<T> {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.index.hash(state);
    }
}

impl<T> std::fmt::Debug for Node<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Node").field(&self.index).finish()
    }
}

pub struct NodeList<T> {
    pub(super) start: u32,
    pub(super) len: u32,
    pub(super) _type: PhantomData<fn() -> T>,
}

impl<T> NodeList<T> {
    #[inline]
    pub const fn empty() -> Self {
        Self {
            start: 0,
            len: 0,
            _type: PhantomData,
        }
    }

    #[inline]
    pub fn len(self) -> usize {
        self.len as usize
    }

    #[inline]
    pub fn is_empty(self) -> bool {
        self.len == 0
    }

    #[inline]
    pub fn get(self, index: usize) -> Option<Node<T>> {
        if index >= self.len as usize {
            return None;
        }

        Some(Node::new(self.start + index as u32))
    }

    #[inline]
    pub fn slice(self, range: std::ops::Range<usize>) -> NodeList<T> {
        if range.start >= range.end || range.end > self.len as usize {
            return NodeList::empty();
        }

        NodeList {
            start: self.start + range.start as u32,
            len: (range.end - range.start) as u32,
            _type: PhantomData,
        }
    }

    #[inline]
    pub fn last(self) -> Option<Node<T>> {
        if self.is_empty() {
            return None;
        }

        self.get(self.len() - 1)
    }

    #[inline]
    pub fn iter(self) -> NodeListIter<T> {
        NodeListIter {
            front: self.start,
            back: self.start + self.len,
            _type: PhantomData,
        }
    }
}

impl<T> Clone for NodeList<T> {
    #[inline]
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Copy for NodeList<T> {}

impl<T> PartialEq for NodeList<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.start == other.start && self.len == other.len
    }
}

impl<T> Eq for NodeList<T> {}

impl<T> std::hash::Hash for NodeList<T> {
    #[inline]
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.start.hash(state);
        self.len.hash(state);
    }
}

impl<T> IntoIterator for NodeList<T> {
    type Item = Node<T>;
    type IntoIter = NodeListIter<T>;

    #[inline]
    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

pub struct NodeListIter<T> {
    front: u32,
    back: u32,
    _type: PhantomData<fn() -> T>,
}

impl<T> Iterator for NodeListIter<T> {
    type Item = Node<T>;

    #[inline]
    fn next(&mut self) -> Option<Self::Item> {
        if self.front == self.back {
            return None;
        }
        let index = self.front;
        self.front += 1;
        Some(Node::new(index))
    }

    #[inline]
    fn size_hint(&self) -> (usize, Option<usize>) {
        let remaining = (self.back - self.front) as usize;
        (remaining, Some(remaining))
    }
}

impl<T> DoubleEndedIterator for NodeListIter<T> {
    #[inline]
    fn next_back(&mut self) -> Option<Self::Item> {
        if self.front == self.back {
            return None;
        }
        self.back -= 1;
        Some(Node::new(self.back))
    }
}

impl<T> ExactSizeIterator for NodeListIter<T> {}

impl<T> std::iter::FusedIterator for NodeListIter<T> {}

impl<T> Clone for NodeListIter<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self {
            front: self.front,
            back: self.back,
            _type: PhantomData,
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

pub trait DebugNode {
    fn fmt_node(self, ast: &Ast, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result;
}

pub struct DebugNodeWrapper<'a, T> {
    pub(crate) ast: &'a Ast,
    pub(crate) node: Node<T>,
}

impl<T> std::fmt::Debug for DebugNodeWrapper<'_, T>
where
    Node<T>: DebugNode,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.node.fmt_node(self.ast, f)
    }
}

pub(crate) struct DebugOpt<'a, T>(pub(crate) &'a Ast, pub(crate) Option<Node<T>>);

impl<T> std::fmt::Debug for DebugOpt<'_, T>
where
    Node<T>: DebugNode,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.1 {
            Some(node) => f.debug_tuple("Some").field(&node.debug(self.0)).finish(),
            None => write!(f, "None"),
        }
    }
}

pub(crate) struct DebugList<'a, T>(pub(crate) &'a Ast, pub(crate) NodeList<T>);

impl<T> std::fmt::Debug for DebugList<'_, T>
where
    Node<T>: DebugNode,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list()
            .entries(self.1.iter().map(|node| node.debug(self.0)))
            .finish()
    }
}

pub(crate) trait DebugInline {
    fn fmt_inline(self, ast: &Ast, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result;
}

pub(crate) struct DebugInlineWrapper<'a, T>(pub(crate) &'a Ast, pub(crate) T);

impl<T: DebugInline + Copy> std::fmt::Debug for DebugInlineWrapper<'_, T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.1.fmt_inline(self.0, f)
    }
}
