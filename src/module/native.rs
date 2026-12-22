use std::{marker::PhantomData, sync::Arc};

use beef::lean::Cow;
use hashbrown::HashMap;
use rustc_hash::FxBuildHasher;

use crate::{
    error::{Error, Result, error},
    value::{ExternAny, List, Str, external::ExternData},
    vm::{
        gc::{AnyLocal, AnyRoot, Heap, Local, Managed, Root, ValueRef, ValueRoot},
        value::{
            ValueRaw,
            host_function::{Context, HostFunctionCallback},
        },
    },
};

#[derive(Clone)]
pub struct NativeModule(Arc<NativeModuleInner>);

impl NativeModule {
    pub fn name(&self) -> &str {
        &self.0.name
    }

    pub fn num_functions(&self) -> usize {
        self.0.functions.len()
    }

    pub fn functions(&self) -> impl Iterator<Item = (&str, &NativeFunction)> {
        self.0
            .functions_by_name
            .iter()
            .map(|(key, &idx)| (key.as_ref(), &self.0.functions[idx]))
    }
}

struct NativeModuleInner {
    name: Cow<'static, str>,
    functions: Vec<NativeFunction>,
    functions_by_name: HashMap<Cow<'static, str>, usize, FxBuildHasher>,
}

impl NativeModule {
    pub fn builder(name: impl Into<Cow<'static, str>>) -> NativeModuleBuilder {
        NativeModuleBuilder {
            inner: NativeModuleInner {
                name: name.into(),
                functions: Vec::new(),
                functions_by_name: Default::default(),
            },
        }
    }
}

pub struct NativeModuleBuilder {
    inner: NativeModuleInner,
}

impl NativeModuleBuilder {
    pub fn function(mut self, func: NativeFunction) -> Self {
        let id = self.inner.functions.len();
        let name = func.name.clone();
        self.inner.functions.push(func);
        self.inner.functions_by_name.insert(name, id);
        self
    }

    pub fn finish(self) -> NativeModule {
        NativeModule(Arc::new(self.inner))
    }
}

#[doc(hidden)]
#[macro_export]
macro_rules! __f {
    (async $name:path) => {
        $crate::module::native::NativeFunction::new(
            $crate::module::native::__function_name($name),
            $crate::module::native::arity_of_async(&$name),
            ::std::rc::Rc::new(
                move |cx: &mut $crate::value::host_function::Context<'_>|
                    -> $crate::error::Result<$crate::value::ValueRaw, ()>
                {
                    let result = ::stackful::wait(
                        $crate::module::native::NativeAsyncFunctionCallback::call(&$name, cx),
                    );

                    match result {
                        Ok(value) => Ok(value),
                        Err(err) => {
                            cx.__write_error(err);
                            Err(())
                        }
                    }
                },
            ),
        )
    };

    (async $name:expr, $callback:expr) => {{
        let callback = $callback;
        $crate::module::native::NativeFunction::new(
            $name,
            $crate::module::native::arity_of_async(&callback),
            ::std::rc::Rc::new(
                move |cx: &mut $crate::value::host_function::Context<'_>|
                    -> $crate::error::Result<$crate::value::ValueRaw, ()>
                {
                    let result = ::stackful::wait(
                        $crate::module::native::NativeAsyncFunctionCallback::call(&callback, cx),
                    );

                    match result {
                        Ok(value) => Ok(value),
                        Err(err) => {
                            cx.__write_error(err);
                            Err(())
                        }
                    }
                },
            ),
        )
    }};

    ($name:path) => {
        $crate::module::native::NativeFunction::new(
            $crate::module::native::__function_name($name),
            $crate::module::native::arity_of(&$name),
            ::std::rc::Rc::new(
                move |cx: &mut $crate::value::host_function::Context<'_>|
                    -> $crate::error::Result<$crate::value::ValueRaw, ()>
                {
                    match $crate::module::native::NativeFunctionCallback::call(&$name, cx) {
                        Ok(value) => Ok(value),
                        Err(err) => {
                            cx.__write_error(err);
                            Err(())
                        }
                    }
                },
            ),
        )
    };

    ($name:expr, $callback:expr) => {{
        let callback = $callback;
        $crate::module::native::NativeFunction::new(
            $name,
            $crate::module::native::arity_of(&callback),
            ::std::rc::Rc::new(
                move |cx: &mut $crate::value::host_function::Context<'_>|
                    -> $crate::error::Result<$crate::value::ValueRaw, ()>
                {
                    match $crate::module::native::NativeFunctionCallback::call(&callback, cx) {
                        Ok(value) => Ok(value),
                        Err(err) => {
                            cx.__write_error(err);
                            Err(())
                        }
                    }
                },
            ),
        )
    }};
}

#[doc(hidden)]
pub fn __function_name<T>(_: T) -> &'static str {
    std::any::type_name::<T>()
        .rsplit("::")
        .find(|&part| part != "f" && part != "{{closure}}")
        .expect("Short function name")
}

pub use crate::__f as f;

pub struct NativeFunction {
    name: Cow<'static, str>,
    arity: u8,
    callback: HostFunctionCallback,
}

impl NativeFunction {
    pub fn new(
        name: impl Into<Cow<'static, str>>,
        arity: u8,
        callback: HostFunctionCallback,
    ) -> Self {
        Self {
            name: name.into(),
            arity,
            callback,
        }
    }

    pub fn name(&self) -> &str {
        self.name.as_ref()
    }

    pub fn arity(&self) -> u8 {
        self.arity
    }

    pub fn callback(&self) -> &HostFunctionCallback {
        &self.callback
    }
}

#[doc(hidden)]
pub fn arity_of<'a, F: NativeFunctionCallback<'a, T>, T>(_: &F) -> u8 {
    F::ARITY
}

#[doc(hidden)]
pub fn arity_of_async<'a, F: NativeAsyncFunctionCallback<'a, T>, T>(_: &F) -> u8 {
    F::ARITY
}

pub(crate) trait Sealed {}

pub trait NativeFunctionCallback<'cx, T> {
    const ARITY: u8;

    #[doc(hidden)]
    fn call(&self, cx: &mut Context<'cx>) -> Result<ValueRaw>;
}

pub trait NativeAsyncFunctionCallback<'cx, T> {
    const ARITY: u8;

    #[doc(hidden)]
    fn call(&self, cx: &mut Context<'cx>) -> impl std::future::Future<Output = Result<ValueRaw>>;
}

pub trait IntoHebiResult: Sealed + Sized {
    #[doc(hidden)]
    fn into_hebi_result(self, cx: &mut Context<'_>) -> Result<ValueRaw>;
}

pub trait TryIntoHebiValue: Sealed + Sized {
    #[doc(hidden)]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw>;
}

pub trait TryIntoHebiArgs: Sealed + Sized {
    const LEN: u8;

    #[doc(hidden)]
    fn try_into_hebi_args(self, cx: &mut Context<'_>) -> Result<()>;
}

pub trait TryFromHebiValue<'a>: Sealed + Sized {
    #[doc(hidden)]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self>;
}

macro_rules! all_the_tuples {
    ($macro:ident) => {
        $macro!(0,);
        $macro!(1, A);
        $macro!(2, A, B);
        $macro!(3, A, B, C);
        $macro!(4, A, B, C, D);
        $macro!(5, A, B, C, D, E);
        $macro!(6, A, B, C, D, E, F);
        $macro!(7, A, B, C, D, E, F, G);
        $macro!(8, A, B, C, D, E, F, G, H);
        $macro!(9, A, B, C, D, E, F, G, H, I);
        $macro!(10, A, B, C, D, E, F, G, H, I, J);
    };
}

pub struct WithContext;

macro_rules! impl_native_function_callback {
    ($count:literal, $($T:ident),*) => {
        #[allow(non_snake_case)]
        impl<'cx, Func, R, $($T,)*> NativeFunctionCallback<'cx, (WithContext, R, $($T,)*)> for Func
        where
            Func: Fn(&mut Context<'cx>, $($T,)*) -> R,
            R: IntoHebiResult + 'cx,
            $($T: TryFromHebiValue<'cx> + 'cx,)*
        {
            const ARITY: u8 = $count;

            fn call(&self, cx: &mut Context<'cx>) -> Result<ValueRaw> {
                let [$($T,)*] = cx.args()?;
                let ($($T,)*) = (
                    $(<$T as TryFromHebiValue>::try_from_hebi_value(cx, $T)?,)*
                );

                let result = (self)(cx, $($T,)*);

                <R as IntoHebiResult>::into_hebi_result(result, cx)
            }
        }

        #[allow(non_snake_case)]
        impl<'cx, Func, R, $($T,)*> NativeFunctionCallback<'cx, (R, $($T,)*)> for Func
        where
            Func: Fn($($T,)*) -> R,
            R: IntoHebiResult + 'cx,
            $($T: TryFromHebiValue<'cx> + 'cx,)*
        {
            const ARITY: u8 = $count;

            fn call(&self, cx: &mut Context<'cx>) -> Result<ValueRaw> {
                let [$($T,)*] = cx.args()?;
                let ($($T,)*) = (
                    $(<$T as TryFromHebiValue>::try_from_hebi_value(cx, $T)?,)*
                );

                let result = (self)($($T,)*);

                <R as IntoHebiResult>::into_hebi_result(result, cx)
            }
        }
    };
}

macro_rules! impl_native_async_function_callback {
    ($count:literal, $($T:ident),*) => {
        #[allow(non_snake_case)]
        impl<'cx, Func, R, $($T,)*> NativeAsyncFunctionCallback<'cx, (WithContext, R, $($T,)*)> for Func
        where
            Func: AsyncFn(&mut Context<'cx>, $($T,)*) -> R,
            R: IntoHebiResult + 'cx,
            $($T: TryFromHebiValue<'cx> + 'cx,)*
        {
            const ARITY: u8 = $count;

            async fn call(&self, cx: &mut Context<'cx>) -> Result<ValueRaw> {
                let [$($T,)*] = cx.args()?;
                let ($($T,)*) = (
                    $(<$T as TryFromHebiValue>::try_from_hebi_value(cx, $T)?,)*
                );

                let result = (self)(cx, $($T,)*).await;

                <R as IntoHebiResult>::into_hebi_result(result, cx)
            }
        }

        #[allow(non_snake_case)]
        impl<'cx, Func, R, $($T,)*> NativeAsyncFunctionCallback<'cx, (R, $($T,)*)> for Func
        where
            Func: AsyncFn($($T,)*) -> R,
            R: IntoHebiResult + 'cx,
            $($T: TryFromHebiValue<'cx> + 'cx,)*
        {
            const ARITY: u8 = $count;

            async fn call(&self, cx: &mut Context<'cx>) -> Result<ValueRaw> {
                let [$($T,)*] = cx.args()?;
                let ($($T,)*) = (
                    $(<$T as TryFromHebiValue>::try_from_hebi_value(cx, $T)?,)*
                );

                let result = (self)($($T,)*).await;

                <R as IntoHebiResult>::into_hebi_result(result, cx)
            }
        }
    };
}

macro_rules! impl_try_into_hebi_args {
    (0,) => {
        impl TryIntoHebiArgs for () {
            const LEN: u8 = 0;

            fn try_into_hebi_args(self, _cx: &mut Context<'_>) -> Result<()> {
                Ok(())
            }
        }
    };
    ($count:literal, $($T:ident),+) => {
        #[allow(non_snake_case)]
        impl<$($T: Sealed),+> Sealed for ($($T,)+) {}

        #[allow(non_snake_case)]
        impl<$($T),+> TryIntoHebiArgs for ($($T,)+)
        where
            $($T: TryIntoHebiValue,)+
        {
            const LEN: u8 = $count;

            fn try_into_hebi_args(self, cx: &mut Context<'_>) -> Result<()> {
                let ($($T,)+) = self;

                #[allow(unused_mut)]
                let mut index = 0u8;
                $(
                    let val = <$T as TryIntoHebiValue>::try_into_hebi_value($T, cx)?;
                    cx.set_arg(index, val);
                    index += 1;
                )+
                let _ = index;

                Ok(())
            }
        }
    };
}

all_the_tuples!(impl_native_function_callback);
all_the_tuples!(impl_native_async_function_callback);
all_the_tuples!(impl_try_into_hebi_args);

impl<T: TryIntoHebiValue> IntoHebiResult for T {
    #[inline]
    fn into_hebi_result(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        self.try_into_hebi_value(cx)
    }
}

impl<T: Sealed> Sealed for Result<T> {}
impl<T: TryIntoHebiValue> IntoHebiResult for Result<T> {
    #[inline]
    fn into_hebi_result(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        self.and_then(|val| val.try_into_hebi_value(cx))
    }
}

impl Sealed for () {}
impl TryIntoHebiValue for () {
    #[inline]
    fn try_into_hebi_value(self, _: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(ValueRaw::Nil)
    }
}

impl Sealed for bool {}
impl TryIntoHebiValue for bool {
    #[inline]
    fn try_into_hebi_value(self, _: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(ValueRaw::Bool(self))
    }
}

impl Sealed for i64 {}
impl TryIntoHebiValue for i64 {
    #[inline]
    fn try_into_hebi_value(self, _: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(ValueRaw::Int(self))
    }
}

impl Sealed for f64 {}
impl TryIntoHebiValue for f64 {
    #[inline]
    fn try_into_hebi_value(self, _: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(ValueRaw::Float(self))
    }
}

impl Sealed for &'static str {}
impl TryIntoHebiValue for &'static str {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        // TODO: string interning
        let local = Str::new(cx, self);
        Ok(ValueRaw::Str(local.id(cx.heap())))
    }
}

impl Sealed for String {}
impl TryIntoHebiValue for String {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        // TODO: string interning
        let local = Str::new(cx, self);
        Ok(ValueRaw::Str(local.id(cx.heap())))
    }
}

impl<T: Sealed> Sealed for Vec<T> {}
impl<T: TryIntoHebiValue> TryIntoHebiValue for Vec<T> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        let list = List::new_zeroed(cx, self.len());
        for (index, item) in self.into_iter().enumerate() {
            let raw = item.try_into_hebi_value(cx)?;
            list.as_mut(cx)
                .set_raw(index, raw)
                .expect("index is within pre-allocated list length");
        }
        Ok(ValueRaw::List(list.id(cx.heap())))
    }
}

impl Sealed for ValueRoot {}
impl TryIntoHebiValue for ValueRoot {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.raw(cx.heap()))
    }
}

impl Sealed for &ValueRoot {}
impl TryIntoHebiValue for &ValueRoot {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.raw(cx.heap()))
    }
}

impl Sealed for AnyRoot {}
impl TryIntoHebiValue for AnyRoot {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.any_id(cx.heap()).into_value_raw())
    }
}

impl Sealed for &AnyRoot {}
impl TryIntoHebiValue for &AnyRoot {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.any_id(cx.heap()).into_value_raw())
    }
}

impl<T: Managed> Sealed for Root<T> {}
impl<T: Managed> TryIntoHebiValue for Root<T> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(T::into_value_raw(self.id(cx.heap())))
    }
}

impl<T: Managed> Sealed for &Root<T> {}
impl<T: Managed> TryIntoHebiValue for &Root<T> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(T::into_value_raw(self.id(cx.heap())))
    }
}

impl<T: Managed> Sealed for Local<'_, T> {}
impl<T: Managed> TryIntoHebiValue for Local<'_, T> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(T::into_value_raw(self.id(cx.heap())))
    }
}

impl<T: ExternData> Sealed for Extern<'_, T> {}
impl<T: ExternData> TryIntoHebiValue for Extern<'_, T> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(ValueRaw::Extern(self.inner.id(cx.heap())))
    }
}

impl Sealed for AnyLocal<'_> {}
impl TryIntoHebiValue for AnyLocal<'_> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.any_id(cx.heap()).into_value_raw())
    }
}

impl Sealed for Value<'_> {}
impl TryIntoHebiValue for Value<'_> {
    #[inline]
    fn try_into_hebi_value(self, cx: &mut Context<'_>) -> Result<ValueRaw> {
        Ok(self.raw(cx.heap()))
    }
}

type Invariant<T> = PhantomData<fn(T) -> T>;

/// A typed handle to an [`ExternAny`] holding `T`, rooted in handle scope `'a`.
pub struct Extern<'a, T: ExternData> {
    inner: Local<'a, ExternAny>,
    _marker: Invariant<T>,
}

impl<'a, T: ExternData> Clone for Extern<'a, T> {
    #[inline]
    fn clone(&self) -> Self {
        *self
    }
}

impl<'a, T: ExternData> Copy for Extern<'a, T> {}

impl<'a, T: ExternData> Extern<'a, T> {
    #[inline]
    pub fn as_local(self) -> Local<'a, ExternAny> {
        self.inner
    }

    #[inline]
    pub fn as_ref<'h>(self, heap: &'h Heap) -> &'h T {
        self.inner
            .as_ref(heap)
            .cast_ref::<T>()
            .expect("Extern<T> type was validated on construction")
    }

    #[inline]
    pub fn as_mut<'h>(self, heap: &'h mut Heap) -> &'h mut T {
        self.inner
            .as_mut(heap)
            .cast_mut::<T>()
            .expect("Extern<T> type was validated on construction")
    }
}

/// A Hebi value rooted in handle scope `'a`.
#[derive(Default, Clone, Copy)]
pub enum Value<'a> {
    #[default]
    Nil,
    Bool(bool),
    Int(i64),
    Float(f64),
    Object(AnyLocal<'a>),
}

impl<'a> Value<'a> {
    #[inline]
    pub(crate) fn from_raw(raw: ValueRaw, heap_id: u64) -> Self {
        match raw {
            ValueRaw::Nil => Value::Nil,
            ValueRaw::Bool(val) => Value::Bool(val),
            ValueRaw::Int(val) => Value::Int(val),
            ValueRaw::Float(val) => Value::Float(val),
            other => {
                let any = other.as_any_id().expect("non-primitive value has an AnyId");
                Value::Object(AnyLocal::from_id(any, heap_id))
            }
        }
    }

    #[inline]
    pub(crate) fn raw(self, heap: &Heap) -> ValueRaw {
        match self {
            Value::Nil => ValueRaw::Nil,
            Value::Bool(val) => ValueRaw::Bool(val),
            Value::Int(val) => ValueRaw::Int(val),
            Value::Float(val) => ValueRaw::Float(val),
            Value::Object(obj) => obj.any_id(heap).into_value_raw(),
        }
    }

    #[inline]
    pub fn as_ref<'h>(self, heap: &'h Heap) -> ValueRef<'h> {
        ValueRef::from_raw(heap, self.raw(heap))
    }

    #[inline]
    pub fn eq(self, heap: &Heap, other: Value<'_>) -> Option<bool> {
        self.raw(heap).eq(heap, other.raw(heap))
    }

    #[inline]
    pub fn coerce_bool(self) -> bool {
        match self {
            Value::Nil => false,
            Value::Bool(val) => val,
            Value::Int(val) => val != 0,
            Value::Float(val) => val != 0.0,
            Value::Object(_) => true,
        }
    }

    #[inline]
    pub fn type_name(self) -> &'static str {
        match self {
            Value::Nil => "Nil",
            Value::Bool(_) => "Bool",
            Value::Int(_) => "Int",
            Value::Float(_) => "Float",
            Value::Object(obj) => obj.type_name(),
        }
    }

    #[inline]
    pub fn into_object<T: Managed>(self) -> Option<Local<'a, T>> {
        match self {
            Value::Object(obj) => obj.cast().ok(),
            _ => None,
        }
    }

    #[inline]
    pub fn root(self, heap: &mut Heap) -> ValueRoot {
        let raw = self.raw(heap);
        heap.root_value(raw)
    }
}

impl<'a, T: Managed> From<Local<'a, T>> for Value<'a> {
    #[inline]
    fn from(local: Local<'a, T>) -> Self {
        Value::Object(local.as_any())
    }
}

impl<'a> From<AnyLocal<'a>> for Value<'a> {
    #[inline]
    fn from(local: AnyLocal<'a>) -> Self {
        Value::Object(local)
    }
}

impl<'a, T: ExternData> From<Extern<'a, T>> for Value<'a> {
    #[inline]
    fn from(ext: Extern<'a, T>) -> Self {
        Value::Object(ext.inner.as_any())
    }
}

impl<'a, T: Managed> TryFromHebiValue<'a> for Local<'a, T> {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        let any = AnyLocal::try_from_hebi_value(cx, value)?;
        let Ok(local) = any.cast::<T>() else {
            return Err(mismatched_type_error(T::TYPE_NAME, value));
        };
        Ok(local)
    }
}

impl<'a, T: ExternData> TryFromHebiValue<'a> for Extern<'a, T> {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        let local = Local::<ExternAny>::try_from_hebi_value(cx, value)?;
        local.as_ref(cx.heap()).is::<T>()?;
        Ok(Self {
            inner: local,
            _marker: PhantomData,
        })
    }
}

impl<'a> TryFromHebiValue<'a> for AnyLocal<'a> {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        let Some(any) = value.as_any_id() else {
            return Err(mismatched_type_error("Object", value));
        };
        Ok(AnyLocal::from_id(any, cx.heap().id()))
    }
}

impl<'a> TryFromHebiValue<'a> for Value<'a> {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        Ok(Value::from_raw(value, cx.heap().id()))
    }
}

#[cold]
fn mismatched_type_error(expected: &'static str, actual: ValueRaw) -> Error {
    error(format!(
        "mismatched type, expected {expected} got {}",
        actual.type_name()
    ))
}

impl<'a> TryFromHebiValue<'a> for () {
    #[inline]
    fn try_from_hebi_value(_: &Context<'a>, value: ValueRaw) -> Result<Self> {
        match value {
            ValueRaw::Nil => Ok(()),
            other => Err(mismatched_type_error("Nil", other)),
        }
    }
}

impl<'a> TryFromHebiValue<'a> for bool {
    #[inline]
    fn try_from_hebi_value(_: &Context<'a>, value: ValueRaw) -> Result<Self> {
        match value {
            ValueRaw::Bool(val) => Ok(val),
            other => Err(mismatched_type_error("Bool", other)),
        }
    }
}

impl<'a> TryFromHebiValue<'a> for i64 {
    #[inline]
    fn try_from_hebi_value(_: &Context<'a>, value: ValueRaw) -> Result<Self> {
        match value {
            ValueRaw::Int(val) => Ok(val),
            ValueRaw::Float(val) => Ok(val as i64),
            other => Err(mismatched_type_error("Int|Float", other)),
        }
    }
}

impl<'a> TryFromHebiValue<'a> for f64 {
    #[inline]
    fn try_from_hebi_value(_: &Context<'a>, value: ValueRaw) -> Result<Self> {
        match value {
            ValueRaw::Float(val) => Ok(val),
            ValueRaw::Int(val) => Ok(val as f64),
            other => Err(mismatched_type_error("Int|Float", other)),
        }
    }
}

impl<'a> TryFromHebiValue<'a> for String {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        let Some(str_id) = value.into_object::<Str>() else {
            return Err(mismatched_type_error("Str", value));
        };
        Ok(cx.heap().get(str_id).as_str().to_owned())
    }
}

impl<'a, T: TryFromHebiValue<'a>> TryFromHebiValue<'a> for Vec<T> {
    #[inline]
    fn try_from_hebi_value(cx: &Context<'a>, value: ValueRaw) -> Result<Self> {
        let Some(list_id) = value.into_object::<List>() else {
            return Err(mismatched_type_error("List", value));
        };

        let items = &cx.heap().get(list_id).items;
        let mut out = Vec::with_capacity(items.len());
        for &item in items {
            out.push(T::try_from_hebi_value(cx, item)?);
        }
        Ok(out)
    }
}
