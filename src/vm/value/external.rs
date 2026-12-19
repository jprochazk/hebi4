use std::any::Any;

use crate::{
    error::{Result, error},
    vm::gc::{AnyId, Heap, Id, Local, LocalSlot, MarkQueue, Scope},
};

pub trait ExternData: std::fmt::Debug + 'static {
    fn type_name(&self) -> &'static str;
    fn as_any(&self) -> &dyn Any;
    fn as_any_mut(&mut self) -> &mut dyn Any;
}

#[doc(hidden)]
#[macro_export]
macro_rules! __impl_extern_data {
    ($T:ty) => {
        impl $crate::vm::value::external::ExternData for $T {
            fn type_name(&self) -> &'static str {
                $crate::vm::value::external::short_type_name::<Self>()
            }

            fn as_any(&self) -> &dyn ::std::any::Any {
                self
            }

            fn as_any_mut(&mut self) -> &mut dyn ::std::any::Any {
                self
            }
        }
    };
}

pub fn short_type_name<T>() -> &'static str {
    let name = std::any::type_name::<T>();

    // iterators optimize poorly
    //   s.rsplit("::").next().unwrap_or(s)
    let bytes = name.as_bytes();
    let mut index = bytes.len();
    while index >= 2 {
        index -= 1;
        if bytes[index] == b':' && bytes[index - 1] == b':' {
            return &name[index + 1..];
        }
    }

    name
}

/// Marks a Rust type so it can be stored inside an [`ExternAny`] managed object.
pub use crate::__impl_extern_data as extern_data;

pub struct ExternAny {
    pub(crate) data: Box<dyn ExternData>,
}

impl ExternAny {
    pub(crate) fn alloc(heap: &mut Heap, data: impl ExternData + Sized) -> Id<Self> {
        heap.alloc(Self {
            data: Box::new(data),
        })
    }

    /// Allocates an [`ExternAny`] wrapping `data`, rooted in `scope`.
    #[inline]
    pub fn new<'a, T: ExternData>(scope: &mut impl Scope<'a>, data: T) -> Local<'a, Self> {
        let id = Self::alloc(scope, data);
        scope.push_handle(AnyId::Extern(id));
        Local::from_id(id, scope.id())
    }

    /// Allocates an [`ExternAny`] into `slot`, returning a handle borrowed from `slot`.
    #[inline]
    pub fn new_in<'slot, T: ExternData>(
        heap: &mut Heap,
        slot: &'slot mut LocalSlot<'_, Self>,
        data: T,
    ) -> Local<'slot, Self> {
        slot.write_alloc(
            heap,
            Self {
                data: Box::new(data),
            },
        )
    }

    #[inline]
    pub(crate) fn trace(&self, _queue: &mut MarkQueue<'_>) {}

    #[inline]
    pub fn is<T: ExternData + Sized>(&self) -> Result<()> {
        if self.data.as_any().is::<T>() {
            Ok(())
        } else {
            Err(error(format!(
                "type mismatch: expected Extern<{}>, got Extern<{}>",
                short_type_name::<T>(),
                self.data.type_name(),
            )))
        }
    }

    #[inline]
    pub fn cast_ref<T: ExternData + Sized>(&self) -> Result<&T> {
        self.data.as_any().downcast_ref().ok_or_else(|| {
            error(format!(
                "type mismatch: expected Extern<{}>, got Extern<{}>",
                short_type_name::<T>(),
                self.data.type_name(),
            ))
        })
    }

    #[inline]
    pub fn cast_mut<T: ExternData + Sized>(&mut self) -> Result<&mut T> {
        let actual_name = self.data.type_name();
        self.data.as_any_mut().downcast_mut().ok_or_else(|| {
            error(format!(
                "type mismatch: expected Extern<{}>, got Extern<{}>",
                short_type_name::<T>(),
                actual_name,
            ))
        })
    }
}
