use hashbrown::{HashMap, hash_map::RawEntryMut};

use super::{Str, StringHasher, ValueRaw};
use crate::{
    module::Value,
    vm::gc::{AnyId, Heap, Id, Local, LocalSlot, MarkQueue, Scope, ValueRef},
};

pub(crate) struct Opaque(u32);

pub struct Table {
    pub(crate) map: HashMap<Opaque, (), ()>,
    pub(crate) kv: Vec<(Id<Str>, ValueRaw)>,
    pub(crate) hash: StringHasher,
}

impl Table {
    pub(crate) fn alloc(heap: &mut Heap, capacity: usize) -> Id<Self> {
        heap.alloc(Self {
            map: HashMap::with_capacity_and_hasher(capacity, ()),
            kv: Vec::with_capacity(capacity),
            hash: StringHasher::default(),
        })
    }

    /// Allocates an empty [`Table`] with `capacity`, rooted in `scope`.
    #[inline]
    pub fn new<'a>(scope: &mut impl Scope<'a>, capacity: usize) -> Local<'a, Self> {
        let id = Self::alloc(scope, capacity);
        scope.push_handle(AnyId::Table(id));
        Local::from_id(id, scope.id())
    }

    /// Allocates an empty [`Table`] into `slot`, returning a handle borrowed from `slot`.
    #[inline]
    pub fn new_in<'slot>(
        heap: &mut Heap,
        slot: &'slot mut LocalSlot<'_, Self>,
        capacity: usize,
    ) -> Local<'slot, Self> {
        slot.write_alloc(
            heap,
            Self {
                map: HashMap::with_capacity_and_hasher(capacity, ()),
                kv: Vec::with_capacity(capacity),
                hash: StringHasher::default(),
            },
        )
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        for &(key, value) in &self.kv {
            queue.mark_id(key);
            queue.mark_value(value);
        }
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.kv.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.kv.is_empty()
    }

    #[inline]
    pub fn capacity(&self) -> usize {
        self.kv.capacity()
    }

    // TODO: string interning, pre-hashing
    #[inline]
    pub fn get<'h>(&self, heap: &'h Heap, key: &str) -> Option<ValueRef<'h>> {
        let hash = self.hash.hash_str(key);
        let entry = self.map.raw_entry().from_hash(hash, |&Opaque(index)| {
            let (stored_key, _) = self.kv[index as usize];
            heap.get(stored_key).as_str() == key
        });
        let (&Opaque(index), &()) = entry?;
        let (_, val) = self.kv[index as usize];
        Some(val.as_ref(heap))
    }

    // TODO: string interning
    #[inline]
    pub(crate) fn get_raw(&self, heap: &Heap, key: Id<Str>) -> Option<ValueRaw> {
        let key_obj = heap.get(key);
        let hash = key_obj.hash;
        let key = key_obj.as_str();
        self.entry_raw_str_key_prehashed(heap, key, hash)
            .map(|(_, val)| val)
    }

    #[inline]
    pub(crate) fn entry_raw_str_key_prehashed(
        &self,
        heap: &Heap,
        key: &str,
        hash: u64,
    ) -> Option<(Id<Str>, ValueRaw)> {
        let entry = self.map.raw_entry().from_hash(hash, |&Opaque(index)| {
            let (stored_key, _) = self.kv[index as usize];
            heap.get(stored_key).as_str() == key
        });
        let (&Opaque(index), &()) = entry?;
        Some(self.kv[index as usize])
    }

    pub(crate) fn insert_raw(heap: &mut Heap, table_id: Id<Table>, key: Id<Str>, value: ValueRaw) {
        let (tables, strings) = heap.tables_and_strings_mut();
        let table = tables.get_mut(table_id);
        let key_obj = strings.get(key);
        let hash = key_obj.hash;
        let key_str = key_obj.as_str();

        let entry = table.map.raw_entry_mut().from_hash(hash, |&Opaque(index)| {
            let (stored_key, _) = table.kv[index as usize];
            strings.get(stored_key).as_str() == key_str
        });

        match entry {
            RawEntryMut::Occupied(entry) => {
                let index = entry.key().0 as usize;
                table.kv[index] = (key, value);
            }
            RawEntryMut::Vacant(entry) => {
                let index = table.kv.len() as u32;
                table.kv.push((key, value));
                entry.insert_with_hasher(hash, Opaque(index), (), |&Opaque(idx)| {
                    let (stored_key, _) = table.kv[idx as usize];
                    strings.get(stored_key).hash
                });
            }
        }
    }
}

impl Local<'_, Table> {
    #[inline]
    pub fn insert(self, heap: &mut Heap, key: Local<'_, Str>, value: Value<'_>) {
        let table_id = self.id(heap);
        let key_id = key.id(heap);
        let raw = value.raw(heap);
        Table::insert_raw(heap, table_id, key_id, raw);
    }

    #[inline]
    pub fn get<'a>(self, scope: &mut impl Scope<'a>, key: &str) -> Option<Value<'a>> {
        let hash = self.as_ref(scope).hash.hash_str(key);
        let raw = self
            .as_ref(scope)
            .entry_raw_str_key_prehashed(scope, key, hash)?
            .1;
        Some(scope.root_local(raw))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn table_insert_lookup_and_collect() {
        let mut heap = Heap::new();
        heap.scope(|scope| {
            let table = Table::new(scope, 128);

            let key_a = Str::new(scope, "a");
            table.insert(scope, key_a, Value::Int(10));

            // `table` is safe from collection
            assert_eq!(scope.live_objects(), 2);
            scope.collect();
            assert_eq!(scope.live_objects(), 2);

            assert_eq!(table.as_ref(scope).len(), 1);
            assert!(matches!(
                table.as_ref(scope).get(scope, "a"),
                Some(ValueRef::Int(10))
            ));

            // insert another entry
            let key_b = Str::new(scope, "b");
            table.insert(scope, key_b, Value::Int(20));

            // `table` is safe from collection
            scope.collect();
            assert_eq!(scope.live_objects(), 3);
            assert!(matches!(table.get(scope, "a"), Some(Value::Int(10))));
            assert!(matches!(table.get(scope, "b"), Some(Value::Int(20))));
        });

        // `table` and `string` will be deallocated
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
        assert_eq!(heap.stats().collections(), 3);
    }
}
