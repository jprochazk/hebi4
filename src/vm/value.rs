use crate::vm::gc::{AnyId, DebugValue, Heap, Id, Managed, ValueRef};

// TODO: string interning

// TODO: impl `Display` for value refs
//       -> each type can customize its own `display`
//       -> for userdata, we just print the type name

#[derive(Default, Clone, Copy)]
#[repr(C, u64)]
pub enum ValueRaw {
    #[default]
    Nil = 0,
    Bool(bool) = 1,
    Int(i64) = 2,
    Float(f64) = 3,
    Str(Id<Str>) = 4,
    List(Id<List>) = 5,
    Table(Id<Table>) = 6,
    Function(Id<Function>) = 7,
    ClosureProto(Id<ClosureProto>) = 8,
    Closure(Id<Closure>) = 9,
    HostFunction(Id<HostFunction>) = 10,
    ModuleProto(Id<ModuleProto>) = 11,
    NativeModuleProto(Id<NativeModuleProto>) = 12,
    ImportProto(Id<ImportProto>) = 13,
    Extern(Id<ExternAny>) = 14,
}

const _: () = {
    assert!(std::mem::size_of::<ValueRaw>() == 16);
};

impl ValueRaw {
    /// Coerces `self` to a boolean.
    ///
    /// - `nil` is `false`.
    /// - Bools are returned as-is.
    /// - Integers are `false` if `0`.
    /// - Floats are `false` if `0.0`.
    /// - Managed objects are always `true`.
    #[inline]
    pub fn coerce_bool(self) -> bool {
        match self {
            ValueRaw::Nil => false,
            ValueRaw::Bool(val) => val,
            ValueRaw::Int(val) => val != 0,
            ValueRaw::Float(val) => val != 0.0,
            ValueRaw::Str(_)
            | ValueRaw::List(_)
            | ValueRaw::Table(_)
            | ValueRaw::Function(_)
            | ValueRaw::ClosureProto(_)
            | ValueRaw::Closure(_)
            | ValueRaw::HostFunction(_)
            | ValueRaw::ModuleProto(_)
            | ValueRaw::NativeModuleProto(_)
            | ValueRaw::ImportProto(_)
            | ValueRaw::Extern(_) => true,
        }
    }

    #[inline]
    pub fn type_name(self) -> &'static str {
        match self {
            ValueRaw::Nil => "Nil",
            ValueRaw::Bool(_) => "Bool",
            ValueRaw::Int(_) => "Int",
            ValueRaw::Float(_) => "Float",
            ValueRaw::Str(_) => Str::TYPE_NAME,
            ValueRaw::List(_) => List::TYPE_NAME,
            ValueRaw::Table(_) => Table::TYPE_NAME,
            ValueRaw::Function(_) => Function::TYPE_NAME,
            ValueRaw::ClosureProto(_) => ClosureProto::TYPE_NAME,
            ValueRaw::Closure(_) => Closure::TYPE_NAME,
            ValueRaw::HostFunction(_) => HostFunction::TYPE_NAME,
            ValueRaw::ModuleProto(_) => ModuleProto::TYPE_NAME,
            ValueRaw::NativeModuleProto(_) => NativeModuleProto::TYPE_NAME,
            ValueRaw::ImportProto(_) => ImportProto::TYPE_NAME,
            ValueRaw::Extern(_) => ExternAny::TYPE_NAME,
        }
    }

    #[inline]
    pub(crate) fn as_any_id(self) -> Option<AnyId> {
        match self {
            ValueRaw::Nil | ValueRaw::Bool(_) | ValueRaw::Int(_) | ValueRaw::Float(_) => None,
            ValueRaw::Str(id) => Some(AnyId::Str(id)),
            ValueRaw::List(id) => Some(AnyId::List(id)),
            ValueRaw::Table(id) => Some(AnyId::Table(id)),
            ValueRaw::Function(id) => Some(AnyId::Function(id)),
            ValueRaw::ClosureProto(id) => Some(AnyId::ClosureProto(id)),
            ValueRaw::Closure(id) => Some(AnyId::Closure(id)),
            ValueRaw::HostFunction(id) => Some(AnyId::HostFunction(id)),
            ValueRaw::ModuleProto(id) => Some(AnyId::ModuleProto(id)),
            ValueRaw::NativeModuleProto(id) => Some(AnyId::NativeModuleProto(id)),
            ValueRaw::ImportProto(id) => Some(AnyId::ImportProto(id)),
            ValueRaw::Extern(id) => Some(AnyId::Extern(id)),
        }
    }

    #[inline]
    pub(crate) fn into_object<T: Managed>(self) -> Option<Id<T>> {
        T::try_from_value_raw(self)
    }

    #[inline]
    pub(crate) fn as_ref<'h>(self, heap: &'h Heap) -> ValueRef<'h> {
        ValueRef::from_raw(heap, self)
    }

    #[inline]
    pub fn eq(self, heap: &Heap, other: ValueRaw) -> Option<bool> {
        values_eq(heap, self, other)
    }

    #[inline]
    pub(crate) fn debug<'h>(self, heap: &'h Heap) -> DebugValue<'h> {
        DebugValue::new(heap, self)
    }
}

pub(crate) const MAX_TRAVERSAL_DEPTH: usize = 64;

/// Compares two raw values according to Hebi equality semantics.
///
/// Returns `None` if structural comparison exceeds the traversal depth limit.
#[inline]
pub fn values_eq(heap: &Heap, lhs: ValueRaw, rhs: ValueRaw) -> Option<bool> {
    values_eq_depth(heap, lhs, rhs, 0)
}

#[inline]
fn values_eq_depth(heap: &Heap, lhs: ValueRaw, rhs: ValueRaw, depth: usize) -> Option<bool> {
    use ValueRaw::*;
    match (lhs, rhs) {
        // primitives
        (Nil, Nil) => Some(true),
        (Bool(lhs), Bool(rhs)) => Some(lhs == rhs),

        // numeric coercion
        (Int(lhs), Int(rhs)) => Some(lhs == rhs),
        (Float(lhs), Float(rhs)) => Some(lhs == rhs),
        (Float(lhs), Int(rhs)) => Some(lhs == (rhs as f64)),
        (Int(lhs), Float(rhs)) => Some((lhs as f64) == rhs),

        // structural eq
        (Str(lhs), Str(rhs)) => Some(heap.get(lhs).as_str() == heap.get(rhs).as_str()),
        (List(lhs), List(rhs)) => values_eq_list(heap, lhs, rhs, depth),
        (Table(lhs), Table(rhs)) => values_eq_table(heap, lhs, rhs, depth),

        // exact type match -> reference eq
        (Function(lhs), Function(rhs)) => Some(lhs == rhs),
        (ClosureProto(lhs), ClosureProto(rhs)) => Some(lhs == rhs),
        (Closure(lhs), Closure(rhs)) => Some(lhs == rhs),
        (HostFunction(lhs), HostFunction(rhs)) => Some(lhs == rhs),
        (ModuleProto(lhs), ModuleProto(rhs)) => Some(lhs == rhs),
        (NativeModuleProto(lhs), NativeModuleProto(rhs)) => Some(lhs == rhs),
        (ImportProto(lhs), ImportProto(rhs)) => Some(lhs == rhs),
        (Extern(lhs), Extern(rhs)) => Some(lhs == rhs),

        // type mismatch -> always false
        _ => Some(false),
    }
}

#[cold]
fn values_eq_list(heap: &Heap, lhs_id: Id<List>, rhs_id: Id<List>, depth: usize) -> Option<bool> {
    if depth >= MAX_TRAVERSAL_DEPTH {
        return None;
    }

    let lhs_items = &heap.get(lhs_id).items;
    let rhs_items = &heap.get(rhs_id).items;
    if lhs_items.len() != rhs_items.len() {
        return Some(false);
    }

    for (&lhs_item, &rhs_item) in lhs_items.iter().zip(rhs_items.iter()) {
        if !values_eq_depth(heap, lhs_item, rhs_item, depth + 1)? {
            return Some(false);
        }
    }

    Some(true)
}

#[cold]
fn values_eq_table(
    heap: &Heap,
    lhs_id: Id<Table>,
    rhs_id: Id<Table>,
    depth: usize,
) -> Option<bool> {
    if depth >= MAX_TRAVERSAL_DEPTH {
        return None;
    }

    let lhs_table = heap.get(lhs_id);
    let rhs_table = heap.get(rhs_id);
    if lhs_table.len() != rhs_table.len() {
        return Some(false);
    }

    for &(key_id, lhs_val) in &lhs_table.kv {
        let Some(rhs_val) = rhs_table.get_raw(heap, key_id) else {
            return Some(false);
        };
        if !values_eq_depth(heap, lhs_val, rhs_val, depth + 1)? {
            return Some(false);
        }
    }

    Some(true)
}

pub mod closure;
pub mod external;
pub mod function;
pub mod host_function;
pub mod list;
pub mod module;
pub mod string;
pub mod table;

#[allow(unused_imports)]
pub use self::{
    closure::Closure,
    external::{ExternAny, extern_data},
    function::Function,
    list::List,
    module::ModuleProto,
    string::Str,
    table::Table,
};
pub(crate) use self::{
    closure::ClosureProto,
    host_function::HostFunction,
    module::{ImportProto, NativeModuleProto},
    string::StringHasher,
};
