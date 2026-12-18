use super::{ValueRaw, host_function::Context};
use crate::{
    module::Value,
    vm::gc::{Heap, Id, Local, ValueRef},
};

pub struct List {
    pub(crate) items: Vec<ValueRaw>,
}

impl List {
    pub(crate) fn alloc(heap: &mut Heap, capacity: usize) -> Id<Self> {
        heap.alloc(Self {
            items: Vec::with_capacity(capacity),
        })
    }

    /// Allocates a `List` initialized to `len` `nil` values.
    pub(crate) fn alloc_zeroed(heap: &mut Heap, len: usize) -> Id<Self> {
        heap.alloc(Self {
            items: vec![ValueRaw::Nil; len],
        })
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.items.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.items.is_empty()
    }

    #[inline]
    pub fn capacity(&self) -> usize {
        self.items.capacity()
    }

    #[inline]
    pub fn get<'h>(&self, heap: &'h Heap, index: usize) -> Option<ValueRef<'h>> {
        self.items.get(index).map(|raw| raw.as_ref(heap))
    }

    #[inline]
    pub(crate) fn get_raw(&self, index: usize) -> Option<ValueRaw> {
        self.items.get(index).copied()
    }

    /// Append `value` to the list.
    #[inline]
    pub fn push(&mut self, value: Value<'_>) {
        self.items.push(value.raw());
    }

    #[inline]
    pub(crate) fn push_raw(&mut self, value: ValueRaw) {
        self.items.push(value);
    }

    /// Set `self[index]` to `value`.
    #[inline]
    pub fn set(&mut self, index: usize, value: Value<'_>) -> Result<(), IndexOutOfBounds> {
        let Some(slot) = self.items.get_mut(index) else {
            return Err(IndexOutOfBounds(index));
        };
        *slot = value.raw();
        Ok(())
    }

    #[inline]
    pub(crate) fn set_raw(
        &mut self,
        index: usize,
        value: ValueRaw,
    ) -> Result<(), IndexOutOfBounds> {
        let Some(slot) = self.items.get_mut(index) else {
            return Err(IndexOutOfBounds(index));
        };
        *slot = value;
        Ok(())
    }
}

impl<'scope> Local<'scope, List> {
    #[inline]
    pub fn len(self, heap: &Heap) -> usize {
        self.as_ref(heap).len()
    }

    #[inline]
    pub fn is_empty(self, heap: &Heap) -> bool {
        self.as_ref(heap).is_empty()
    }

    #[inline]
    pub fn push(self, heap: &mut Heap, value: Value<'_>) {
        self.as_mut(heap).push(value);
    }

    #[inline]
    pub fn set(
        self,
        heap: &mut Heap,
        index: usize,
        value: Value<'_>,
    ) -> Result<(), IndexOutOfBounds> {
        self.as_mut(heap).set(index, value)
    }

    /// Reads item `index` and roots it in `cx`'s active handle scope.
    #[inline]
    pub fn get_local<'a>(self, cx: &mut Context<'a>, index: usize) -> Option<Value<'a>> {
        let raw = self.as_ref(cx.heap()).get_raw(index)?;
        Some(cx.root_local(raw))
    }
}

#[derive(Debug, Clone)]
pub struct IndexOutOfBounds(usize);

impl std::error::Error for IndexOutOfBounds {}

impl std::fmt::Display for IndexOutOfBounds {
    fn fmt(&self, fmt: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(fmt, "index out of bounds: {}", self.0)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn list_root_and_collect() {
        let mut heap = Heap::new();
        {
            let list_id = List::alloc(&mut heap, 128);
            let list = heap.root_id(list_id);

            list.as_mut(&mut heap).push_raw(ValueRaw::Int(10));

            // `list` is safe from collection
            assert_eq!(heap.live_objects(), 1);
            heap.collect();
            assert_eq!(heap.live_objects(), 1);

            let list_ref = list.as_ref(&heap);
            assert_eq!(list_ref.len(), 1);
            assert_eq!(list_ref.capacity(), 128);
            assert!(matches!(list_ref.get(&heap, 0), Some(ValueRef::Int(10))));
        }

        // `list` will be deallocated
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
        assert_eq!(heap.stats().collections(), 2);
    }
}
