use std::{
    fmt,
    hash::{Hash, Hasher},
    marker::PhantomData,
    num::NonZeroU32,
};

/// A generational handle to an object stored in a [`Slab<T>`].
pub struct Id<T> {
    index: u32,
    generation: NonZeroU32,
    _type: PhantomData<fn() -> T>,
}

impl<T> Id<T> {
    #[inline]
    pub(crate) const fn index(self) -> u32 {
        self.index
    }

    #[inline]
    pub(crate) const fn generation(self) -> NonZeroU32 {
        self.generation
    }
}

impl<T> Clone for Id<T> {
    #[inline]
    fn clone(&self) -> Self {
        *self
    }
}

impl<T> Copy for Id<T> {}

impl<T> PartialEq for Id<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.index == other.index && self.generation == other.generation
    }
}

impl<T> Eq for Id<T> {}

impl<T> Hash for Id<T> {
    #[inline]
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.index.hash(state);
        self.generation.hash(state);
    }
}

impl<T> fmt::Debug for Id<T> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "Id({}@{})", self.index, self.generation)
    }
}

const _: () = {
    assert!(std::mem::size_of::<Id<()>>() == 8);
    assert!(std::mem::size_of::<Option<Id<()>>>() == 8);
};

enum Slot<T> {
    Occupied {
        generation: NonZeroU32,
        value: T,
    },
    Vacant {
        next_free: Option<u32>,
        generation: NonZeroU32,
    },
    /// Permanently retired slot whose generation reached `u32::MAX`.
    Retired,
}

/// A generational arena for a single managed object type `T`.
pub(crate) struct Slab<T> {
    slots: Vec<Slot<T>>,
    free_head: Option<u32>,
    live: usize,
    marks: Vec<u64>,
}

impl<T> Default for Slab<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T> Slab<T> {
    pub(crate) fn new() -> Self {
        Self {
            slots: Vec::new(),
            free_head: None,
            live: 0,
            marks: Vec::new(),
        }
    }

    /// Allocates `value` in the slab and returns its generational [`Id<T>`].
    pub(crate) fn alloc(&mut self, value: T) -> Id<T> {
        if let Some(index) = self.free_head {
            let slot = &mut self.slots[index as usize];
            let (next_free, generation) = match *slot {
                Slot::Vacant {
                    next_free,
                    generation,
                } => (next_free, generation),
                Slot::Occupied { .. } | Slot::Retired => {
                    unreachable!("free list pointed to a non-vacant slot")
                }
            };
            self.free_head = next_free;
            *slot = Slot::Occupied { generation, value };
            self.live += 1;
            return Id {
                index,
                generation,
                _type: PhantomData,
            };
        }

        let index = u32::try_from(self.slots.len()).expect("slab exceeded u32::MAX objects");
        let generation = NonZeroU32::MIN;
        self.slots.push(Slot::Occupied { generation, value });
        let word_index = (index as usize) / 64;
        if word_index >= self.marks.len() {
            self.marks.push(0);
        }
        self.live += 1;
        Id {
            index,
            generation,
            _type: PhantomData,
        }
    }

    /// Returns a shared reference to the live object identified by `id`.
    ///
    /// Panics if `id` refers to a collected or out-of-bounds slot.
    #[inline]
    pub(crate) fn get(&self, id: Id<T>) -> &T {
        self.try_get(id)
            .unwrap_or_else(|| panic!("stale or invalid handle {id:?}"))
    }

    /// Returns a mutable reference to the live object identified by `id`.
    ///
    /// Panics if `id` refers to a collected or out-of-bounds slot.
    #[inline]
    pub(crate) fn get_mut(&mut self, id: Id<T>) -> &mut T {
        self.try_get_mut(id)
            .unwrap_or_else(|| panic!("stale or invalid handle {id:?}"))
    }

    #[inline]
    pub(crate) fn try_get(&self, id: Id<T>) -> Option<&T> {
        match self.slots.get(id.index as usize)? {
            Slot::Occupied { generation, value } if *generation == id.generation => Some(value),
            _ => None,
        }
    }

    #[inline]
    pub(crate) fn try_get_mut(&mut self, id: Id<T>) -> Option<&mut T> {
        match self.slots.get_mut(id.index as usize)? {
            Slot::Occupied { generation, value } if *generation == id.generation => Some(value),
            _ => None,
        }
    }

    /// Marks the slot identified by `id` if it is occupied and not yet marked.
    ///
    /// Returns `true` if the object transitioned from unmarked to marked.
    #[inline]
    pub(crate) fn mark(&mut self, id: Id<T>) -> bool {
        let idx = id.index as usize;
        match self.slots.get(idx) {
            Some(Slot::Occupied { generation, .. }) if *generation == id.generation => {}
            _ => return false,
        }

        let word = idx / 64;
        let bit = 1u64 << (idx % 64);
        if (self.marks[word] & bit) != 0 {
            return false;
        }
        self.marks[word] |= bit;
        true
    }

    /// Drops every unmarked occupied slot, clears all mark bits, and returns the freed count.
    pub(crate) fn sweep(&mut self) -> usize {
        let mut freed = 0usize;

        for (slot_index, slot) in self.slots.iter_mut().enumerate() {
            let word = slot_index / 64;
            let bit = 1u64 << (slot_index % 64);
            let marked = (self.marks[word] & bit) != 0;

            if marked {
                continue;
            }

            if let Slot::Occupied { generation, .. } = *slot {
                if let Some(next_gen) = generation.checked_add(1) {
                    *slot = Slot::Vacant {
                        next_free: self.free_head,
                        generation: next_gen,
                    };
                    self.free_head = Some(slot_index as u32);
                } else {
                    *slot = Slot::Retired;
                }
                self.live -= 1;
                freed += 1;
            }
        }

        self.marks.fill(0);
        freed
    }

    #[inline]
    pub(crate) fn live_count(&self) -> usize {
        self.live
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn alloc_get_mark_sweep_and_reuse() {
        let mut slab = Slab::new();
        let first = slab.alloc("alpha".to_string());
        let second = slab.alloc("beta".to_string());
        assert_eq!(slab.live_count(), 2);
        assert_eq!(slab.get(first), "alpha");
        assert_eq!(slab.get(second), "beta");

        assert!(slab.mark(first));
        assert!(!slab.mark(first));

        let freed = slab.sweep();
        assert_eq!(freed, 1);
        assert_eq!(slab.live_count(), 1);
        assert_eq!(slab.try_get(first).map(String::as_str), Some("alpha"));
        assert!(slab.try_get(second).is_none());

        let third = slab.alloc("gamma".to_string());
        assert_eq!(third.index(), second.index());
        assert_ne!(third.generation(), second.generation());
        assert!(slab.try_get(second).is_none());
        assert_eq!(slab.get(third), "gamma");
    }

    #[test]
    fn sweep_across_multiple_mark_words() {
        let mut slab = Slab::new();
        let ids: Vec<_> = (0..130).map(|num| slab.alloc(num)).collect();
        for (idx, id) in ids.iter().copied().enumerate() {
            if idx % 2 == 0 {
                assert!(slab.mark(id));
            }
        }

        let freed = slab.sweep();
        assert_eq!(freed, 65);
        assert_eq!(slab.live_count(), 65);

        for (idx, id) in ids.iter().copied().enumerate() {
            if idx % 2 == 0 {
                assert_eq!(*slab.get(id), idx);
            } else {
                assert!(slab.try_get(id).is_none());
            }
        }
    }

    #[test]
    fn retired_slot_never_aliases_after_generation_max() {
        let mut slab = Slab::new();
        let id = slab.alloc(1u32);
        if let Slot::Occupied { generation, .. } = &mut slab.slots[id.index() as usize] {
            *generation = NonZeroU32::MAX;
        }
        let max_id = Id {
            index: id.index(),
            generation: NonZeroU32::MAX,
            _type: PhantomData,
        };
        assert_eq!(*slab.get(max_id), 1);

        let freed = slab.sweep();
        assert_eq!(freed, 1);
        assert!(slab.try_get(max_id).is_none());

        let next_id = slab.alloc(2u32);
        assert_ne!(next_id.index(), max_id.index());
        assert!(slab.try_get(max_id).is_none());
    }
}
