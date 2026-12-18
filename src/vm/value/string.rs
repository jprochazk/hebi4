use std::ops::Deref;

use rustc_hash::FxBuildHasher;

use crate::vm::gc::{Heap, Id, Local, LocalSlot};

// TODO: intern all strings?
pub struct Str {
    pub(crate) hash: u64,
    pub(crate) inner: String,
}

impl Str {
    pub(crate) fn alloc(heap: &mut Heap, text: &str) -> Id<Self> {
        let hash = heap.string_hasher().hash_str(text);
        heap.alloc(Self {
            hash,
            inner: text.to_owned(),
        })
    }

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

impl LocalSlot<'_, Str> {
    /// Allocates a string on `heap`, writes it into this slot, and returns a borrowed [`Local`].
    #[inline]
    pub fn write_str<'slot>(&'slot mut self, heap: &mut Heap, text: &str) -> Local<'slot, Str> {
        let hash = heap.string_hasher().hash_str(text);
        self.write_alloc(
            heap,
            Str {
                hash,
                inner: text.to_owned(),
            },
        )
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
