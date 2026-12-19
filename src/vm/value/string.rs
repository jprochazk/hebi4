use std::ops::Deref;

use rustc_hash::FxBuildHasher;

use crate::vm::gc::{AnyId, Heap, Id, Local, LocalSlot, MarkQueue, Scope};

// TODO: intern all strings?
pub struct Str {
    pub(crate) hash: u64,
    pub(crate) inner: String,
}

impl Str {
    pub(crate) fn alloc(heap: &mut Heap, text: impl Into<String>) -> Id<Self> {
        let inner = text.into();
        let hash = heap.string_hasher().hash_str(&inner);
        heap.alloc(Self { hash, inner })
    }

    /// Allocates a [`Str`] rooted in `scope`.
    #[inline]
    pub fn new<'a>(scope: &mut impl Scope<'a>, text: impl Into<String>) -> Local<'a, Self> {
        let id = Self::alloc(scope, text);
        scope.push_handle(AnyId::Str(id));
        Local::from_id(id, scope.id())
    }

    /// Allocates a [`Str`] and writes it directly into `slot`, returning a handle borrowed from `slot`.
    #[inline]
    pub fn new_in<'slot>(
        heap: &mut Heap,
        slot: &'slot mut LocalSlot<'_, Self>,
        text: impl Into<String>,
    ) -> Local<'slot, Self> {
        let inner = text.into();
        let hash = heap.string_hasher().hash_str(&inner);
        slot.write_alloc(heap, Self { hash, inner })
    }

    #[inline]
    pub(crate) fn trace(&self, _queue: &mut MarkQueue<'_>) {}

    #[inline]
    pub fn as_str(&self) -> &str {
        self.inner.as_str()
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.inner.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.inner.is_empty()
    }
}

impl AsRef<str> for Str {
    #[inline]
    fn as_ref(&self) -> &str {
        self.as_str()
    }
}

impl AsRef<std::path::Path> for Str {
    #[inline]
    fn as_ref(&self) -> &std::path::Path {
        self.as_str().as_ref()
    }
}

impl Deref for Str {
    type Target = str;

    #[inline]
    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

impl std::fmt::Display for Str {
    fn fmt(&self, fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Display::fmt(self.as_str(), fmt)
    }
}

impl std::fmt::Debug for Str {
    fn fmt(&self, fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(self.as_str(), fmt)
    }
}

#[derive(Default)]
pub(crate) struct StringHasher(FxBuildHasher);

impl StringHasher {
    pub fn hash_str(&self, key: &str) -> u64 {
        use std::hash::{BuildHasher as _, Hash as _, Hasher as _};

        let mut state = self.0.build_hasher();
        key.hash(&mut state);
        state.finish()
    }
}
