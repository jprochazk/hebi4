pub(crate) mod slab;

use std::{
    fmt,
    marker::PhantomData,
    rc::{Rc, Weak},
    sync::atomic::{AtomicU64, Ordering},
};

pub(crate) use slab::{Id, Slab};

use crate::{
    module::Value,
    vm::value::{
        Closure, ExternAny, Function, List, ModuleProto, Str, StringHasher, Table, ValueRaw,
        closure::ClosureProto,
        host_function::HostFunction,
        module::{ImportBindings, ImportProto, NativeModuleProto},
    },
};

type Invariant<'a> = PhantomData<fn(&'a ()) -> &'a ()>;

const INITIAL_GC_THRESHOLD: usize = 1024;

static NEXT_HEAP_ID: AtomicU64 = AtomicU64::new(1);

pub(crate) mod sealed {
    use super::{AnyId, Heap, Id, Slab};
    use crate::vm::value::ValueRaw;

    pub(crate) trait Sealed: Sized + 'static {
        fn slab(heap: &Heap) -> &Slab<Self>;
        fn slab_mut(heap: &mut Heap) -> &mut Slab<Self>;
        fn into_any_id(id: Id<Self>) -> AnyId;
        fn try_from_any_id(any: AnyId) -> Option<Id<Self>>;
        fn into_value_raw(id: Id<Self>) -> ValueRaw;
        fn try_from_value_raw(value: ValueRaw) -> Option<Id<Self>>;
    }
}

/// Identifies one of the 11 fixed managed object types stored on [`Heap`].
pub trait Managed: sealed::Sealed {
    const TYPE_NAME: &'static str;
}

/// A type-erased generational handle to any managed object on [`Heap`].
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) enum AnyId {
    Str(Id<Str>),
    List(Id<List>),
    Table(Id<Table>),
    Function(Id<Function>),
    ClosureProto(Id<ClosureProto>),
    Closure(Id<Closure>),
    HostFunction(Id<HostFunction>),
    ModuleProto(Id<ModuleProto>),
    NativeModuleProto(Id<NativeModuleProto>),
    ImportProto(Id<ImportProto>),
    Extern(Id<ExternAny>),
}

impl AnyId {
    #[inline]
    pub(crate) fn type_name(self) -> &'static str {
        match self {
            AnyId::Str(_) => Str::TYPE_NAME,
            AnyId::List(_) => List::TYPE_NAME,
            AnyId::Table(_) => Table::TYPE_NAME,
            AnyId::Function(_) => Function::TYPE_NAME,
            AnyId::ClosureProto(_) => ClosureProto::TYPE_NAME,
            AnyId::Closure(_) => Closure::TYPE_NAME,
            AnyId::HostFunction(_) => HostFunction::TYPE_NAME,
            AnyId::ModuleProto(_) => ModuleProto::TYPE_NAME,
            AnyId::NativeModuleProto(_) => NativeModuleProto::TYPE_NAME,
            AnyId::ImportProto(_) => ImportProto::TYPE_NAME,
            AnyId::Extern(_) => ExternAny::TYPE_NAME,
        }
    }

    #[inline]
    pub(crate) fn into_value_raw(self) -> ValueRaw {
        match self {
            AnyId::Str(id) => ValueRaw::Str(id),
            AnyId::List(id) => ValueRaw::List(id),
            AnyId::Table(id) => ValueRaw::Table(id),
            AnyId::Function(id) => ValueRaw::Function(id),
            AnyId::ClosureProto(id) => ValueRaw::ClosureProto(id),
            AnyId::Closure(id) => ValueRaw::Closure(id),
            AnyId::HostFunction(id) => ValueRaw::HostFunction(id),
            AnyId::ModuleProto(id) => ValueRaw::ModuleProto(id),
            AnyId::NativeModuleProto(id) => ValueRaw::NativeModuleProto(id),
            AnyId::ImportProto(id) => ValueRaw::ImportProto(id),
            AnyId::Extern(id) => ValueRaw::Extern(id),
        }
    }
}

macro_rules! impl_managed {
    ($ty:ty, $field:ident, $variant:ident, $name:literal) => {
        impl sealed::Sealed for $ty {
            #[inline]
            fn slab(heap: &Heap) -> &Slab<Self> {
                &heap.$field
            }

            #[inline]
            fn slab_mut(heap: &mut Heap) -> &mut Slab<Self> {
                &mut heap.$field
            }

            #[inline]
            fn into_any_id(id: Id<Self>) -> AnyId {
                AnyId::$variant(id)
            }

            #[inline]
            fn try_from_any_id(any: AnyId) -> Option<Id<Self>> {
                match any {
                    AnyId::$variant(id) => Some(id),
                    _ => None,
                }
            }

            #[inline]
            fn into_value_raw(id: Id<Self>) -> ValueRaw {
                ValueRaw::$variant(id)
            }

            #[inline]
            fn try_from_value_raw(value: ValueRaw) -> Option<Id<Self>> {
                match value {
                    ValueRaw::$variant(id) => Some(id),
                    _ => None,
                }
            }
        }

        impl Managed for $ty {
            const TYPE_NAME: &'static str = $name;
        }
    };
}

impl_managed!(Str, strings, Str, "Str");
impl_managed!(List, lists, List, "List");
impl_managed!(Table, tables, Table, "Table");
impl_managed!(Function, functions, Function, "Function");
impl_managed!(ClosureProto, closure_protos, ClosureProto, "ClosureProto");
impl_managed!(Closure, closures, Closure, "Closure");
impl_managed!(HostFunction, host_functions, HostFunction, "HostFunction");
impl_managed!(ModuleProto, module_protos, ModuleProto, "ModuleProto");
impl_managed!(
    NativeModuleProto,
    native_module_protos,
    NativeModuleProto,
    "NativeModuleProto"
);
impl_managed!(ImportProto, import_protos, ImportProto, "ImportProto");
impl_managed!(ExternAny, externs, Extern, "ExternAny");

/// Statistics tracked by [`Heap`].
#[derive(Debug, Default, Clone, Copy)]
pub struct HeapStats {
    collections: usize,
    total_allocated: usize,
    total_freed: usize,
}

impl HeapStats {
    #[inline]
    pub fn collections(&self) -> usize {
        self.collections
    }

    #[inline]
    pub fn total_allocated(&self) -> usize {
        self.total_allocated
    }

    #[inline]
    pub fn total_freed(&self) -> usize {
        self.total_freed
    }
}

struct PersistentSlot {
    heap_id: u64,
    id: AnyId,
}

/// Garbage-collected heap specialized to Hebi's managed object types.
pub struct Heap {
    heap_id: u64,

    strings: Slab<Str>,
    lists: Slab<List>,
    tables: Slab<Table>,
    functions: Slab<Function>,
    closure_protos: Slab<ClosureProto>,
    closures: Slab<Closure>,
    host_functions: Slab<HostFunction>,
    module_protos: Slab<ModuleProto>,
    native_module_protos: Slab<NativeModuleProto>,
    import_protos: Slab<ImportProto>,
    externs: Slab<ExternAny>,

    worklist: Vec<AnyId>,
    handles: Vec<Option<AnyId>>,
    persistent_roots: Vec<Weak<PersistentSlot>>,

    string_hasher: StringHasher,
    allocs_since_gc: usize,
    gc_threshold: usize,
    stats: HeapStats,
}

impl Default for Heap {
    fn default() -> Self {
        Self::new()
    }
}

impl Heap {
    pub fn new() -> Self {
        Self {
            heap_id: NEXT_HEAP_ID.fetch_add(1, Ordering::Relaxed),
            strings: Slab::new(),
            lists: Slab::new(),
            tables: Slab::new(),
            functions: Slab::new(),
            closure_protos: Slab::new(),
            closures: Slab::new(),
            host_functions: Slab::new(),
            module_protos: Slab::new(),
            native_module_protos: Slab::new(),
            import_protos: Slab::new(),
            externs: Slab::new(),
            worklist: Vec::new(),
            handles: Vec::new(),
            persistent_roots: Vec::new(),
            string_hasher: StringHasher::default(),
            allocs_since_gc: 0,
            gc_threshold: INITIAL_GC_THRESHOLD,
            stats: HeapStats::default(),
        }
    }

    #[inline]
    pub(crate) fn id(&self) -> u64 {
        self.heap_id
    }

    #[inline]
    pub fn stats(&self) -> &HeapStats {
        &self.stats
    }

    #[inline]
    pub fn live_objects(&self) -> usize {
        self.strings.live_count()
            + self.lists.live_count()
            + self.tables.live_count()
            + self.functions.live_count()
            + self.closure_protos.live_count()
            + self.closures.live_count()
            + self.host_functions.live_count()
            + self.module_protos.live_count()
            + self.native_module_protos.live_count()
            + self.import_protos.live_count()
            + self.externs.live_count()
    }

    #[inline]
    pub(crate) fn string_hasher(&self) -> &StringHasher {
        &self.string_hasher
    }

    #[inline]
    pub(crate) fn should_gc(&self) -> bool {
        if cfg!(debug_assertions) && option_env!("STRESS_GC").is_some() {
            return true;
        }
        self.allocs_since_gc >= self.gc_threshold
    }

    #[inline]
    pub(crate) fn alloc<T: Managed>(&mut self, value: T) -> Id<T> {
        self.allocs_since_gc += 1;
        self.stats.total_allocated += 1;
        T::slab_mut(self).alloc(value)
    }

    #[inline]
    pub(crate) fn get<T: Managed>(&self, id: Id<T>) -> &T {
        T::slab(self).get(id)
    }

    #[inline]
    pub(crate) fn get_mut<T: Managed>(&mut self, id: Id<T>) -> &mut T {
        T::slab_mut(self).get_mut(id)
    }

    #[inline]
    pub(crate) fn tables_and_strings_mut(&mut self) -> (&mut Slab<Table>, &Slab<Str>) {
        (&mut self.tables, &self.strings)
    }

    #[inline]
    pub(crate) fn handle_depth(&self) -> usize {
        self.handles.len()
    }

    #[inline]
    pub(crate) fn truncate_handles(&mut self, depth: usize) {
        debug_assert!(depth <= self.handles.len());
        self.handles.truncate(depth);
    }

    #[inline]
    pub(crate) fn push_handle(&mut self, id: AnyId) -> usize {
        let index = self.handles.len();
        self.handles.push(Some(id));
        index
    }

    #[inline]
    pub(crate) fn reserve_handle_slot(&mut self) -> usize {
        let index = self.handles.len();
        self.handles.push(None);
        index
    }

    #[inline]
    pub(crate) fn set_handle_slot(&mut self, slot: usize, id: AnyId) {
        self.handles[slot] = Some(id);
    }

    #[inline]
    pub(crate) fn clear_handle_slot(&mut self, slot: usize) {
        self.handles[slot] = None;
    }

    #[inline]
    pub(crate) fn handle_slot(&self, slot: usize) -> Option<AnyId> {
        self.handles[slot]
    }

    /// Creates a persistent [`Root<T>`] that keeps `id` alive until all clones are dropped.
    pub(crate) fn root_id<T: Managed>(&mut self, id: Id<T>) -> Root<T> {
        let slot = Rc::new(PersistentSlot {
            heap_id: self.heap_id,
            id: T::into_any_id(id),
        });
        self.persistent_roots.push(Rc::downgrade(&slot));
        Root {
            inner: slot,
            _type: PhantomData,
        }
    }

    /// Creates a persistent [`AnyRoot`] that keeps `id` alive until all clones are dropped.
    pub(crate) fn root_any(&mut self, id: AnyId) -> AnyRoot {
        let slot = Rc::new(PersistentSlot {
            heap_id: self.heap_id,
            id,
        });
        self.persistent_roots.push(Rc::downgrade(&slot));
        AnyRoot { inner: slot }
    }

    /// Roots `value` as a persistent [`ValueRoot`].
    pub(crate) fn root_value(&mut self, value: ValueRaw) -> ValueRoot {
        match value {
            ValueRaw::Nil => ValueRoot::Nil,
            ValueRaw::Bool(val) => ValueRoot::Bool(val),
            ValueRaw::Int(val) => ValueRoot::Int(val),
            ValueRaw::Float(val) => ValueRoot::Float(val),
            other => {
                let any = other.as_any_id().expect("non-primitive value has an AnyId");
                ValueRoot::Object(self.root_any(any))
            }
        }
    }

    /// Runs a full mark-and-sweep collection using only internal handle and persistent roots.
    pub fn collect(&mut self) {
        self.collect_with_roots(|_| {});
    }

    /// Runs a full mark-and-sweep collection, seeding external roots through `seed_roots`.
    pub(crate) fn collect_with_roots(&mut self, seed_roots: impl FnOnce(&mut MarkQueue<'_>)) {
        self.stats.collections += 1;

        let mut worklist = std::mem::take(&mut self.worklist);
        worklist.clear();

        {
            let mut queue = MarkQueue {
                worklist: &mut worklist,
            };
            seed_roots(&mut queue);
        }

        for slot in &self.handles {
            if let Some(id) = *slot {
                worklist.push(id);
            }
        }

        self.persistent_roots.retain(|weak| {
            if let Some(slot) = weak.upgrade() {
                worklist.push(slot.id);
                true
            } else {
                false
            }
        });

        while let Some(any_id) = worklist.pop() {
            self.mark_and_trace(any_id, &mut worklist);
        }

        self.worklist = worklist;

        let freed = self.strings.sweep()
            + self.lists.sweep()
            + self.tables.sweep()
            + self.functions.sweep()
            + self.closure_protos.sweep()
            + self.closures.sweep()
            + self.host_functions.sweep()
            + self.module_protos.sweep()
            + self.native_module_protos.sweep()
            + self.import_protos.sweep()
            + self.externs.sweep();

        self.stats.total_freed += freed;
        self.allocs_since_gc = 0;
        self.gc_threshold = (self.live_objects().saturating_mul(2)).max(INITIAL_GC_THRESHOLD);
    }

    fn mark_and_trace(&mut self, any_id: AnyId, worklist: &mut Vec<AnyId>) {
        match any_id {
            AnyId::Str(id) => {
                self.strings.mark(id);
            }
            AnyId::List(id) => {
                if self.lists.mark(id) {
                    let list = self.lists.get(id);
                    for item in &list.items {
                        if let Some(child) = item.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::Table(id) => {
                if self.tables.mark(id) {
                    let table = self.tables.get(id);
                    for (key, value) in &table.kv {
                        worklist.push(AnyId::Str(*key));
                        if let Some(child) = value.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::Function(id) => {
                if self.functions.mark(id) {
                    let func = self.functions.get(id);
                    worklist.push(AnyId::Str(func.name));
                    worklist.push(AnyId::ModuleProto(func.module));
                    for literal in func.literals.iter().copied() {
                        if let Some(child) = literal.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::ClosureProto(id) => {
                if self.closure_protos.mark(id) {
                    let proto = self.closure_protos.get(id);
                    worklist.push(AnyId::Function(proto.func));
                }
            }
            AnyId::Closure(id) => {
                if self.closures.mark(id) {
                    let closure = self.closures.get(id);
                    worklist.push(AnyId::Function(closure.func));
                    for uv in closure.upvalues.iter().copied() {
                        if let Some(child) = uv.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::HostFunction(id) => {
                if self.host_functions.mark(id) {
                    let host_fn = self.host_functions.get(id);
                    worklist.push(AnyId::Str(host_fn.name));
                    for uv in host_fn.upvalues.iter().copied() {
                        if let Some(child) = uv.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::ModuleProto(id) => {
                if self.module_protos.mark(id) {
                    let module = self.module_protos.get(id);
                    worklist.push(AnyId::Str(module.name));
                    for func_id in module.functions.iter().copied() {
                        worklist.push(AnyId::Function(func_id));
                    }
                    for var in module.module_vars.iter().copied() {
                        if let Some(child) = var.as_any_id() {
                            worklist.push(child);
                        }
                    }
                }
            }
            AnyId::NativeModuleProto(id) => {
                if self.native_module_protos.mark(id) {
                    let module = self.native_module_protos.get(id);
                    worklist.push(AnyId::Str(module.name));
                    for func_id in module.functions.iter().copied() {
                        worklist.push(AnyId::HostFunction(func_id));
                    }
                }
            }
            AnyId::ImportProto(id) => {
                if self.import_protos.mark(id) {
                    let import = self.import_protos.get(id);
                    worklist.push(AnyId::Str(import.spec));
                    if let ImportBindings::Named(items) = &import.bindings {
                        for (key, _) in items.iter() {
                            worklist.push(AnyId::Str(*key));
                        }
                    }
                }
            }
            AnyId::Extern(id) => {
                self.externs.mark(id);
            }
        }
    }
}

/// Queue used to register external roots at the start of a collection cycle.
pub(crate) struct MarkQueue<'a> {
    worklist: &'a mut Vec<AnyId>,
}

impl MarkQueue<'_> {
    #[inline]
    pub(crate) fn mark_id<T: Managed>(&mut self, id: Id<T>) {
        self.worklist.push(T::into_any_id(id));
    }

    #[inline]
    pub(crate) fn mark_any(&mut self, id: AnyId) {
        self.worklist.push(id);
    }

    #[inline]
    pub(crate) fn mark_value(&mut self, value: ValueRaw) {
        if let Some(any) = value.as_any_id() {
            self.worklist.push(any);
        }
    }
}

/// A persistent reference-counted root to a managed object of type `T`.
///
/// Cloning and dropping a `Root<T>` do not require access to [`Heap`].
pub struct Root<T: Managed> {
    inner: Rc<PersistentSlot>,
    _type: PhantomData<fn() -> T>,
}

impl<T: Managed> Clone for Root<T> {
    #[inline]
    fn clone(&self) -> Self {
        Self {
            inner: Rc::clone(&self.inner),
            _type: PhantomData,
        }
    }
}

impl<T: Managed> PartialEq for Root<T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.inner.heap_id == other.inner.heap_id && self.inner.id == other.inner.id
    }
}

impl<T: Managed> Eq for Root<T> {}

impl<T: Managed> fmt::Debug for Root<T> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "Root<{}>({:?})", T::TYPE_NAME, self.id())
    }
}

impl<T: Managed> Root<T> {
    #[inline]
    pub(crate) fn id(&self) -> Id<T> {
        T::try_from_any_id(self.inner.id).expect("Root<T> always holds an Id<T>")
    }

    #[inline]
    pub(crate) fn heap_id(&self) -> u64 {
        self.inner.heap_id
    }

    #[inline]
    pub fn as_ref<'h>(&self, heap: &'h Heap) -> &'h T {
        assert_eq!(
            self.inner.heap_id,
            heap.id(),
            "Root used with a different Heap"
        );
        heap.get(self.id())
    }

    #[inline]
    pub fn as_mut<'h>(&self, heap: &'h mut Heap) -> &'h mut T {
        assert_eq!(
            self.inner.heap_id,
            heap.id(),
            "Root used with a different Heap"
        );
        heap.get_mut(self.id())
    }

    #[inline]
    pub fn as_any(&self) -> AnyRoot {
        AnyRoot {
            inner: Rc::clone(&self.inner),
        }
    }

    #[inline]
    pub fn debug<'h>(&self, heap: &'h Heap) -> DebugValue<'h> {
        assert_eq!(
            self.inner.heap_id,
            heap.id(),
            "Root used with a different Heap"
        );
        DebugValue {
            heap,
            value: self.inner.id.into_value_raw(),
        }
    }
}

/// A persistent type-erased root to any managed object.
#[derive(Clone)]
pub struct AnyRoot {
    inner: Rc<PersistentSlot>,
}

impl PartialEq for AnyRoot {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.inner.heap_id == other.inner.heap_id && self.inner.id == other.inner.id
    }
}

impl Eq for AnyRoot {}

impl fmt::Debug for AnyRoot {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(fmt, "AnyRoot({:?})", self.inner.id)
    }
}

impl AnyRoot {
    #[inline]
    pub(crate) fn any_id(&self) -> AnyId {
        self.inner.id
    }

    #[inline]
    pub(crate) fn heap_id(&self) -> u64 {
        self.inner.heap_id
    }

    #[inline]
    pub fn type_name(&self) -> &'static str {
        self.inner.id.type_name()
    }

    #[inline]
    pub fn is<T: Managed>(&self) -> bool {
        T::try_from_any_id(self.inner.id).is_some()
    }

    #[inline]
    pub fn cast<T: Managed>(&self) -> Option<Root<T>> {
        if self.is::<T>() {
            Some(Root {
                inner: Rc::clone(&self.inner),
                _type: PhantomData,
            })
        } else {
            None
        }
    }

    #[inline]
    pub fn as_ref<'h>(&self, heap: &'h Heap) -> AnyRef<'h> {
        assert_eq!(
            self.inner.heap_id,
            heap.id(),
            "AnyRoot used with a different Heap"
        );
        AnyRef {
            heap,
            id: self.inner.id,
        }
    }

    #[inline]
    pub fn debug<'h>(&self, heap: &'h Heap) -> DebugValue<'h> {
        assert_eq!(
            self.inner.heap_id,
            heap.id(),
            "AnyRoot used with a different Heap"
        );
        DebugValue {
            heap,
            value: self.inner.id.into_value_raw(),
        }
    }
}

/// A persistent rooted Hebi value.
#[derive(Default, Clone, Debug)]
pub enum ValueRoot {
    #[default]
    Nil,
    Bool(bool),
    Int(i64),
    Float(f64),
    Object(AnyRoot),
}

impl ValueRoot {
    #[inline]
    pub(crate) fn raw(&self) -> ValueRaw {
        match self {
            ValueRoot::Nil => ValueRaw::Nil,
            ValueRoot::Bool(val) => ValueRaw::Bool(*val),
            ValueRoot::Int(val) => ValueRaw::Int(*val),
            ValueRoot::Float(val) => ValueRaw::Float(*val),
            ValueRoot::Object(root) => root.any_id().into_value_raw(),
        }
    }

    #[inline]
    pub fn type_name(&self) -> &'static str {
        match self {
            ValueRoot::Nil => "Nil",
            ValueRoot::Bool(_) => "Bool",
            ValueRoot::Int(_) => "Int",
            ValueRoot::Float(_) => "Float",
            ValueRoot::Object(root) => root.type_name(),
        }
    }

    #[inline]
    pub fn coerce_bool(&self) -> bool {
        self.raw().coerce_bool()
    }

    #[inline]
    pub fn as_ref<'h>(&self, heap: &'h Heap) -> ValueRef<'h> {
        match self {
            ValueRoot::Nil => ValueRef::Nil,
            ValueRoot::Bool(val) => ValueRef::Bool(*val),
            ValueRoot::Int(val) => ValueRef::Int(*val),
            ValueRoot::Float(val) => ValueRef::Float(*val),
            ValueRoot::Object(root) => ValueRef::Object(root.as_ref(heap)),
        }
    }

    #[inline]
    pub fn debug<'h>(&self, heap: &'h Heap) -> DebugValue<'h> {
        if let ValueRoot::Object(root) = self {
            assert_eq!(
                root.heap_id(),
                heap.id(),
                "ValueRoot used with a different Heap"
            );
        }
        DebugValue {
            heap,
            value: self.raw(),
        }
    }
}

/// A read-only view of any managed object, borrowing `&Heap`.
#[derive(Clone, Copy)]
pub struct AnyRef<'h> {
    heap: &'h Heap,
    id: AnyId,
}

impl<'h> AnyRef<'h> {
    #[inline]
    pub(crate) fn new(heap: &'h Heap, id: AnyId) -> Self {
        Self { heap, id }
    }

    #[inline]
    pub fn type_name(self) -> &'static str {
        self.id.type_name()
    }

    #[inline]
    pub fn is<T: Managed>(self) -> bool {
        T::try_from_any_id(self.id).is_some()
    }

    #[inline]
    pub fn cast<T: Managed>(self) -> Option<&'h T> {
        T::try_from_any_id(self.id).map(|id| self.heap.get(id))
    }

    #[inline]
    pub fn heap(self) -> &'h Heap {
        self.heap
    }
}

impl fmt::Debug for AnyRef<'_> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        DebugValue {
            heap: self.heap,
            value: self.id.into_value_raw(),
        }
        .fmt(fmt)
    }
}

/// A read-only view of a Hebi value, borrowing `&Heap`.
#[derive(Clone, Copy)]
pub enum ValueRef<'h> {
    Nil,
    Bool(bool),
    Int(i64),
    Float(f64),
    Object(AnyRef<'h>),
}

impl<'h> ValueRef<'h> {
    #[inline]
    pub(crate) fn from_raw(heap: &'h Heap, value: ValueRaw) -> Self {
        match value {
            ValueRaw::Nil => ValueRef::Nil,
            ValueRaw::Bool(val) => ValueRef::Bool(val),
            ValueRaw::Int(val) => ValueRef::Int(val),
            ValueRaw::Float(val) => ValueRef::Float(val),
            other => {
                let any = other.as_any_id().expect("non-primitive value has an AnyId");
                ValueRef::Object(AnyRef::new(heap, any))
            }
        }
    }

    #[inline]
    pub fn type_name(self) -> &'static str {
        match self {
            ValueRef::Nil => "Nil",
            ValueRef::Bool(_) => "Bool",
            ValueRef::Int(_) => "Int",
            ValueRef::Float(_) => "Float",
            ValueRef::Object(obj) => obj.type_name(),
        }
    }
}

impl fmt::Debug for ValueRef<'_> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match *self {
            ValueRef::Nil => fmt.write_str("Nil"),
            ValueRef::Bool(val) => fmt.debug_tuple("Bool").field(&val).finish(),
            ValueRef::Int(val) => fmt.debug_tuple("Int").field(&val).finish(),
            ValueRef::Float(val) => fmt.debug_tuple("Float").field(&val).finish(),
            ValueRef::Object(obj) => obj.fmt(fmt),
        }
    }
}

/// A handle to a managed object rooted in the active handle scope `'scope`.
pub struct Local<'scope, T: Managed> {
    id: Id<T>,
    heap_id: u64,
    _lifetime: Invariant<'scope>,
}

impl<'scope, T: Managed> Clone for Local<'scope, T> {
    #[inline]
    fn clone(&self) -> Self {
        *self
    }
}

impl<'scope, T: Managed> Copy for Local<'scope, T> {}

impl<'scope, T: Managed> PartialEq for Local<'scope, T> {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        self.heap_id == other.heap_id && self.id == other.id
    }
}

impl<'scope, T: Managed> Eq for Local<'scope, T> {}

impl<'scope, T: Managed> Local<'scope, T> {
    #[inline]
    pub(crate) fn from_id(id: Id<T>, heap_id: u64) -> Self {
        Self {
            id,
            heap_id,
            _lifetime: PhantomData,
        }
    }

    #[inline]
    pub(crate) fn id(self) -> Id<T> {
        self.id
    }

    #[inline]
    pub(crate) fn heap_id(self) -> u64 {
        self.heap_id
    }

    #[inline]
    pub fn as_ref<'h>(self, heap: &'h Heap) -> &'h T {
        assert_eq!(self.heap_id, heap.id(), "Local used with a different Heap");
        heap.get(self.id)
    }

    #[inline]
    pub fn as_mut<'h>(self, heap: &'h mut Heap) -> &'h mut T {
        assert_eq!(self.heap_id, heap.id(), "Local used with a different Heap");
        heap.get_mut(self.id)
    }

    #[inline]
    pub fn as_any(self) -> AnyLocal<'scope> {
        AnyLocal {
            id: T::into_any_id(self.id),
            heap_id: self.heap_id,
            _lifetime: PhantomData,
        }
    }

    #[inline]
    pub fn root(self, heap: &mut Heap) -> Root<T> {
        assert_eq!(self.heap_id, heap.id(), "Local used with a different Heap");
        heap.root_id(self.id)
    }

    #[inline]
    pub fn debug<'h>(self, heap: &'h Heap) -> DebugValue<'h> {
        assert_eq!(self.heap_id, heap.id(), "Local used with a different Heap");
        DebugValue {
            heap,
            value: T::into_value_raw(self.id),
        }
    }
}

/// A type-erased handle rooted in the active handle scope `'scope`.
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct AnyLocal<'scope> {
    id: AnyId,
    heap_id: u64,
    _lifetime: Invariant<'scope>,
}

impl<'scope> AnyLocal<'scope> {
    #[inline]
    pub(crate) fn from_id(id: AnyId, heap_id: u64) -> Self {
        Self {
            id,
            heap_id,
            _lifetime: PhantomData,
        }
    }

    #[inline]
    pub(crate) fn any_id(self) -> AnyId {
        self.id
    }

    #[inline]
    pub(crate) fn heap_id(self) -> u64 {
        self.heap_id
    }

    #[inline]
    pub fn type_name(self) -> &'static str {
        self.id.type_name()
    }

    #[inline]
    pub fn is<T: Managed>(self) -> bool {
        T::try_from_any_id(self.id).is_some()
    }

    #[inline]
    pub fn cast<T: Managed>(self) -> Option<Local<'scope, T>> {
        T::try_from_any_id(self.id).map(|id| Local::from_id(id, self.heap_id))
    }

    #[inline]
    pub fn as_ref<'h>(self, heap: &'h Heap) -> AnyRef<'h> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "AnyLocal used with a different Heap"
        );
        AnyRef::new(heap, self.id)
    }

    #[inline]
    pub fn root(self, heap: &mut Heap) -> AnyRoot {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "AnyLocal used with a different Heap"
        );
        heap.root_any(self.id)
    }
}

/// A single-use handle slot reserved in an outer scope `'outer` for escaping a value
/// out of a nested [`Context::escapable_scope`](crate::value::host_function::Context::escapable_scope).
pub struct Escaper<'outer> {
    slot_index: usize,
    heap_id: u64,
    _lifetime: Invariant<'outer>,
}

impl<'outer> Escaper<'outer> {
    #[inline]
    pub(crate) fn new(slot_index: usize, heap_id: u64) -> Self {
        Self {
            slot_index,
            heap_id,
            _lifetime: PhantomData,
        }
    }

    /// Writes `local` into the outer scope's reserved slot and returns a handle bound to `'outer`.
    #[inline]
    pub fn escape<T: Managed>(self, heap: &mut Heap, local: Local<'_, T>) -> Local<'outer, T> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "Escaper used with a different Heap"
        );
        assert_eq!(
            local.heap_id(),
            self.heap_id,
            "Local used with a different Heap"
        );
        heap.set_handle_slot(self.slot_index, T::into_any_id(local.id()));
        Local::from_id(local.id(), self.heap_id)
    }

    /// Writes `local` into the outer scope's reserved slot and returns an [`AnyLocal<'outer>`].
    #[inline]
    pub fn escape_any(self, heap: &mut Heap, local: AnyLocal<'_>) -> AnyLocal<'outer> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "Escaper used with a different Heap"
        );
        assert_eq!(
            local.heap_id(),
            self.heap_id,
            "AnyLocal used with a different Heap"
        );
        heap.set_handle_slot(self.slot_index, local.any_id());
        AnyLocal::from_id(local.any_id(), self.heap_id)
    }

    /// Writes `value` into the outer scope's reserved slot if it is an object and returns a [`Value<'outer>`].
    #[inline]
    pub fn escape_value(self, heap: &mut Heap, value: Value<'_>) -> Value<'outer> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "Escaper used with a different Heap"
        );
        match value {
            Value::Nil => Value::Nil,
            Value::Bool(val) => Value::Bool(val),
            Value::Int(val) => Value::Int(val),
            Value::Float(val) => Value::Float(val),
            Value::Object(obj) => Value::Object(self.escape_any(heap, obj)),
        }
    }
}

/// A reusable handle slot in `'scope` that roots at most one object of type `T` at a time.
///
/// Mutating or clearing the slot requires `&mut self`, so Rust's borrow checker ensures
/// no handle borrowed from a previous write remains in use after the slot is overwritten.
pub struct LocalSlot<'scope, T: Managed> {
    slot_index: usize,
    heap_id: u64,
    _type: PhantomData<fn() -> T>,
    _lifetime: Invariant<'scope>,
}

impl<'scope, T: Managed> LocalSlot<'scope, T> {
    #[inline]
    pub(crate) fn new(slot_index: usize, heap_id: u64) -> Self {
        Self {
            slot_index,
            heap_id,
            _type: PhantomData,
            _lifetime: PhantomData,
        }
    }

    /// Overwrites this slot with `local` and returns a handle tied to the borrow of `self`.
    #[inline]
    pub fn set<'slot>(&'slot mut self, heap: &mut Heap, local: Local<'_, T>) -> Local<'slot, T> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "LocalSlot used with a different Heap"
        );
        assert_eq!(
            local.heap_id(),
            self.heap_id,
            "Local used with a different Heap"
        );
        heap.set_handle_slot(self.slot_index, T::into_any_id(local.id()));
        Local::from_id(local.id(), self.heap_id)
    }

    /// Allocates `value` on `heap`, writes it directly into this slot, and returns a handle
    /// tied to the borrow of `self`.
    #[inline]
    pub(crate) fn write_alloc<'slot>(
        &'slot mut self,
        heap: &mut Heap,
        value: T,
    ) -> Local<'slot, T> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "LocalSlot used with a different Heap"
        );
        let id = heap.alloc(value);
        heap.set_handle_slot(self.slot_index, T::into_any_id(id));
        Local::from_id(id, self.heap_id)
    }

    /// Borrows the current object stored in this slot, if any.
    #[inline]
    pub fn get<'slot>(&'slot self, heap: &Heap) -> Option<Local<'slot, T>> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "LocalSlot used with a different Heap"
        );
        let any = heap.handle_slot(self.slot_index)?;
        let id = T::try_from_any_id(any).expect("LocalSlot holds matching type");
        Some(Local::from_id(id, self.heap_id))
    }

    /// Clears this slot so the previously rooted object can be collected.
    #[inline]
    pub fn clear(&mut self, heap: &mut Heap) {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "LocalSlot used with a different Heap"
        );
        heap.clear_handle_slot(self.slot_index);
    }
}

/// A reusable handle slot in `'scope` that stores any Hebi [`Value`], rooting object values.
pub struct ValueSlot<'scope> {
    slot_index: usize,
    heap_id: u64,
    value: ValueRaw,
    _lifetime: Invariant<'scope>,
}

impl<'scope> ValueSlot<'scope> {
    #[inline]
    pub(crate) fn new(slot_index: usize, heap_id: u64) -> Self {
        Self {
            slot_index,
            heap_id,
            value: ValueRaw::Nil,
            _lifetime: PhantomData,
        }
    }

    /// Overwrites this slot with `value` and returns a handle tied to the borrow of `self`.
    #[inline]
    pub fn set<'slot>(&'slot mut self, heap: &mut Heap, value: Value<'_>) -> Value<'slot> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "ValueSlot used with a different Heap"
        );
        let raw = value.raw();
        self.write_raw(heap, raw)
    }

    #[inline]
    pub(crate) fn write_raw<'slot>(
        &'slot mut self,
        heap: &mut Heap,
        raw: ValueRaw,
    ) -> Value<'slot> {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "ValueSlot used with a different Heap"
        );
        self.value = raw;
        if let Some(any) = raw.as_any_id() {
            heap.set_handle_slot(self.slot_index, any);
        } else {
            heap.clear_handle_slot(self.slot_index);
        }
        Value::from_raw(raw, self.heap_id)
    }

    /// Borrows the current value stored in this slot.
    #[inline]
    pub fn get<'slot>(&'slot self) -> Value<'slot> {
        Value::from_raw(self.value, self.heap_id)
    }

    /// Resets this slot to `nil` and releases any rooted object.
    #[inline]
    pub fn clear(&mut self, heap: &mut Heap) {
        assert_eq!(
            self.heap_id,
            heap.id(),
            "ValueSlot used with a different Heap"
        );
        self.value = ValueRaw::Nil;
        heap.clear_handle_slot(self.slot_index);
    }
}

/// Formatter wrapper implementing [`fmt::Debug`] for any managed value on [`Heap`].
#[derive(Clone, Copy)]
pub struct DebugValue<'h> {
    heap: &'h Heap,
    value: ValueRaw,
}

impl<'h> DebugValue<'h> {
    #[inline]
    pub(crate) fn new(heap: &'h Heap, value: ValueRaw) -> Self {
        Self { heap, value }
    }
}

impl fmt::Debug for DebugValue<'_> {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.value {
            ValueRaw::Nil => fmt.write_str("Nil"),
            ValueRaw::Bool(val) => fmt.debug_tuple("Bool").field(&val).finish(),
            ValueRaw::Int(val) => fmt.debug_tuple("Int").field(&val).finish(),
            ValueRaw::Float(val) => fmt.debug_tuple("Float").field(&val).finish(),
            ValueRaw::Str(id) => fmt::Debug::fmt(self.heap.get(id).as_str(), fmt),
            ValueRaw::List(id) => {
                let mut list = fmt.debug_list();
                for item in &self.heap.get(id).items {
                    list.entry(&DebugValue::new(self.heap, *item));
                }
                list.finish()
            }
            ValueRaw::Table(id) => {
                let mut map = fmt.debug_map();
                for (key, value) in &self.heap.get(id).kv {
                    map.entry(
                        &DebugValue::new(self.heap, ValueRaw::Str(*key)),
                        &DebugValue::new(self.heap, *value),
                    );
                }
                map.finish()
            }
            ValueRaw::Function(id) => {
                let func = self.heap.get(id);
                let name = DebugValue::new(self.heap, ValueRaw::Str(func.name));
                let module_name =
                    DebugValue::new(self.heap, ValueRaw::Str(self.heap.get(func.module).name));
                fmt.debug_struct("Function")
                    .field("name", &name)
                    .field("nparams", &func.nparams)
                    .field("nstack", &func.nstack)
                    .field("code", &func.code.len())
                    .field("literals", &func.literals.len())
                    .field("module", &module_name)
                    .finish()
            }
            ValueRaw::ClosureProto(_) => fmt.debug_struct("ClosureProto").finish_non_exhaustive(),
            ValueRaw::Closure(id) => {
                let func = self.heap.get(self.heap.get(id).func);
                let name = DebugValue::new(self.heap, ValueRaw::Str(func.name));
                fmt.debug_struct("Closure")
                    .field("name", &name)
                    .finish_non_exhaustive()
            }
            ValueRaw::HostFunction(id) => {
                let host_fn = self.heap.get(id);
                let name = DebugValue::new(self.heap, ValueRaw::Str(host_fn.name));
                fmt.debug_struct("HostFunction")
                    .field("name", &name)
                    .finish_non_exhaustive()
            }
            ValueRaw::ModuleProto(id) => {
                let module = self.heap.get(id);
                let name = DebugValue::new(self.heap, ValueRaw::Str(module.name));
                fmt.debug_struct("ModuleProto")
                    .field("name", &name)
                    .field("functions", &module.functions.len())
                    .field("module_vars", &module.module_vars.len())
                    .finish()
            }
            ValueRaw::NativeModuleProto(id) => {
                let module = self.heap.get(id);
                let name = DebugValue::new(self.heap, ValueRaw::Str(module.name));
                fmt.debug_struct("NativeModuleProto")
                    .field("name", &name)
                    .finish()
            }
            ValueRaw::ImportProto(id) => {
                let import = self.heap.get(id);
                let spec = DebugValue::new(self.heap, ValueRaw::Str(import.spec));
                fmt.debug_struct("ImportProto")
                    .field("spec", &spec)
                    .finish_non_exhaustive()
            }
            ValueRaw::Extern(id) => fmt
                .debug_tuple("Extern")
                .field(&self.heap.get(id).data)
                .finish(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn persistent_roots_and_collection() {
        let mut heap = Heap::new();
        {
            let list_id = List::alloc(&mut heap, 4);
            let list_root = heap.root_id(list_id);
            let str_id = Str::alloc(&mut heap, "hello");
            list_root
                .as_mut(&mut heap)
                .items
                .push(ValueRaw::Str(str_id));

            let _garbage = Str::alloc(&mut heap, "garbage");
            assert_eq!(heap.live_objects(), 3);

            heap.collect();
            assert_eq!(heap.live_objects(), 2);
            assert_eq!(heap.get(str_id).as_str(), "hello");
        }

        heap.collect();
        assert_eq!(heap.live_objects(), 0);
        assert_eq!(heap.stats().collections(), 2);
    }

    #[test]
    fn cyclic_lists_are_collected() {
        let mut heap = Heap::new();
        {
            let first = List::alloc(&mut heap, 1);
            let second = List::alloc(&mut heap, 1);
            heap.get_mut(first).items.push(ValueRaw::List(second));
            heap.get_mut(second).items.push(ValueRaw::List(first));

            let root = heap.root_id(first);
            heap.collect();
            assert_eq!(heap.live_objects(), 2);
            drop(root);
        }

        heap.collect();
        assert_eq!(heap.live_objects(), 0);
    }

    #[test]
    fn handle_scope_and_escapable_slot() {
        let mut heap = Heap::new();
        let outer_depth = heap.handle_depth();
        let escape_slot = heap.reserve_handle_slot();
        let inner_depth = heap.handle_depth();

        let temp_id = Str::alloc(&mut heap, "temporary");
        heap.push_handle(AnyId::Str(temp_id));
        let escaped_id = Str::alloc(&mut heap, "escaped");
        heap.push_handle(AnyId::Str(escaped_id));

        let heap_id = heap.id();
        let escaper = Escaper::new(escape_slot, heap_id);
        let escaped = escaper.escape(&mut heap, Local::from_id(escaped_id, heap_id));

        heap.truncate_handles(inner_depth);
        heap.collect();

        assert_eq!(heap.live_objects(), 1);
        assert_eq!(escaped.as_ref(&heap).as_str(), "escaped");

        heap.truncate_handles(outer_depth);
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
    }

    #[test]
    fn reusable_local_slot_overwrites_without_growing_handles() {
        let mut heap = Heap::new();
        let base = heap.handle_depth();
        let slot_idx = heap.reserve_handle_slot();
        let mut slot: LocalSlot<'_, Str> = LocalSlot::new(slot_idx, heap.id());

        for idx in 0..50 {
            let text = format!("item-{idx}");
            let local = slot.write_str(&mut heap, &text);
            assert!(local.as_ref(&heap).as_str().starts_with("item-"));
            assert_eq!(heap.handle_depth(), base + 1);
        }

        heap.collect();
        assert_eq!(heap.live_objects(), 1);
        assert_eq!(slot.get(&heap).unwrap().as_ref(&heap).as_str(), "item-49");

        slot.clear(&mut heap);
        heap.collect();
        assert_eq!(heap.live_objects(), 0);
    }
}
