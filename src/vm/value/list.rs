use super::ValueRaw;
use crate::{
    module::Value,
    vm::gc::{AnyId, Heap, Id, Local, LocalSlot, MarkQueue, Scope, ValueRef},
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

    /// Allocates an empty [`List`] with `capacity`, rooted in `scope`.
    #[inline]
    pub fn new<'a>(scope: &mut impl Scope<'a>, capacity: usize) -> Local<'a, Self> {
        let id = Self::alloc(scope, capacity);
        scope.push_handle(AnyId::List(id));
        Local::from_id(id, scope.id())
    }

    /// Allocates a [`List`] filled with `len` `nil` values, rooted in `scope`.
    #[inline]
    pub fn new_zeroed<'a>(scope: &mut impl Scope<'a>, len: usize) -> Local<'a, Self> {
        let id = Self::alloc_zeroed(scope, len);
        scope.push_handle(AnyId::List(id));
        Local::from_id(id, scope.id())
    }

    /// Allocates an empty [`List`] into `slot`, returning a handle borrowed from `slot`.
    #[inline]
    pub fn new_in<'slot>(
        heap: &mut Heap,
        slot: &'slot mut LocalSlot<'_, Self>,
        capacity: usize,
    ) -> Local<'slot, Self> {
        slot.write_alloc(
            heap,
            Self {
                items: Vec::with_capacity(capacity),
            },
        )
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        for &item in &self.items {
            queue.mark_value(item);
        }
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

    /// Gets item at `index`.
    ///
    /// This borrows the `heap` for the lifetime of the returned value.
    ///
    /// If you want to use the value independently of its list, use [`Local::<List>::get`][`Local::get`].
    #[inline]
    pub fn get<'h>(&self, heap: &'h Heap, index: usize) -> Option<ValueRef<'h>> {
        self.items.get(index).map(|raw| raw.as_ref(heap))
    }

    #[inline]
    pub(crate) fn get_raw(&self, index: usize) -> Option<ValueRaw> {
        self.items.get(index).copied()
    }

    #[inline]
    pub(crate) fn push_raw(&mut self, value: ValueRaw) {
        self.items.push(value);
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

impl Local<'_, List> {
    /// Reads item `index` and roots it in `scope`.
    #[inline]
    pub fn get<'a>(self, scope: &mut impl Scope<'a>, index: usize) -> Option<Value<'a>> {
        let raw = self.as_ref(scope).get_raw(index)?;
        Some(scope.root_local(raw))
    }

    /// Appends `value` to the list.
    #[inline]
    pub fn push(self, heap: &mut Heap, value: Value<'_>) {
        let raw = value.raw(heap);
        self.as_mut(heap).push_raw(raw);
    }

    /// Sets `self[index]` to `value`.
    #[inline]
    pub fn set(
        self,
        heap: &mut Heap,
        index: usize,
        value: Value<'_>,
    ) -> Result<(), IndexOutOfBounds> {
        let raw = value.raw(heap);
        self.as_mut(heap).set_raw(index, raw)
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
        heap.scope(|scope| {
            let list = List::new(scope, 128);
            list.push(scope, Value::Int(10));

            // `list` is safe from collection
            assert_eq!(scope.live_objects(), 1);
            scope.collect();
            assert_eq!(scope.live_objects(), 1);

            let list_ref = list.as_ref(scope);
            assert_eq!(list_ref.len(), 1);
            assert_eq!(list_ref.capacity(), 128);
            assert!(matches!(list_ref.get(scope, 0), Some(ValueRef::Int(10))));
        });

        // `list` will be deallocated
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
        assert_eq!(heap.stats().collections(), 2);
    }
}
