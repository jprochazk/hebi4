use hashbrown::{HashMap, hash_map::RawEntryMut};

use super::{Str, StringHasher, ValueRaw};
use crate::{
    module::Value,
    vm::gc::{Heap, Id, Local, ValueRef},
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
        let key_str = key_obj.as_str();
        let entry = self.map.raw_entry().from_hash(hash, |&Opaque(index)| {
            let (stored_key, _) = self.kv[index as usize];
            heap.get(stored_key).as_str() == key_str
        });
        let (&Opaque(index), &()) = entry?;
        Some(self.kv[index as usize].1)
    }

    #[inline]
    pub fn entry<'h>(&self, heap: &'h Heap, index: usize) -> Option<(&'h Str, ValueRef<'h>)> {
        let (key, val) = *self.kv.get(index)?;
        Some((heap.get(key), val.as_ref(heap)))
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

impl<'scope> Local<'scope, Table> {
    #[inline]
    pub fn len(self, heap: &Heap) -> usize {
        self.as_ref(heap).len()
    }

    #[inline]
    pub fn get<'h>(self, heap: &'h Heap, key: &str) -> Option<ValueRef<'h>> {
        self.as_ref(heap).get(heap, key)
    }

    #[inline]
    pub fn insert(self, heap: &mut Heap, key: Local<'_, Str>, value: Value<'_>) {
        Table::insert_raw(heap, self.id(), key.id(), value.raw());
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn table_insert_lookup_and_collect() {
        let mut heap = Heap::new();
        {
            let table_id = Table::alloc(&mut heap, 128);
            let table = heap.root_id(table_id);

            let key_a = Str::alloc(&mut heap, "a");
            Table::insert_raw(&mut heap, table.id(), key_a, ValueRaw::Int(10));

            // `table` is safe from collection
            assert_eq!(heap.live_objects(), 2);
            heap.collect();
            assert_eq!(heap.live_objects(), 2);

            assert_eq!(table.as_ref(&heap).len(), 1);
            assert!(matches!(
                table.as_ref(&heap).get(&heap, "a"),
                Some(ValueRef::Int(10))
            ));

            // insert another entry
            let key_b = Str::alloc(&mut heap, "b");
            Table::insert_raw(&mut heap, table.id(), key_b, ValueRaw::Int(20));

            // `table` is safe from collection
            heap.collect();
            assert_eq!(heap.live_objects(), 3);
            assert!(matches!(
                table.as_ref(&heap).get(&heap, "a"),
                Some(ValueRef::Int(10))
            ));
            assert!(matches!(
                table.as_ref(&heap).get(&heap, "b"),
                Some(ValueRef::Int(20))
            ));
        }

        // `table` and `string` will be deallocated
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
        assert_eq!(heap.stats().collections(), 3);
    }
}
