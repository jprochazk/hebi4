use std::{marker::PhantomData, rc::Rc};

use crate::{
    Error,
    codegen::opcodes::{Reg, Sp, Vm},
    error::{Result, error, error_span},
    module::{Value, native::TryIntoHebiArgs},
    span::Span,
    value::{ExternAny, List, Str, Table, external::ExternData},
    vm::{
        CallFrame, Invariant, Stdio, VmError, dispatch_loop,
        gc::{AnyId, Escaper, Heap, Id, Local, LocalSlot, Managed, ValueSlot},
        maybe_grow_stack, prepare_call, prepare_closure_call,
        value::ValueRaw,
    },
};

pub(crate) struct HandleScopeGuard {
    vm: Vm,
    base_depth: usize,
}

impl HandleScopeGuard {
    #[inline]
    pub(crate) fn enter(vm: Vm) -> Self {
        let base_depth = unsafe { (*vm.heap()).handle_depth() };
        Self { vm, base_depth }
    }
}

impl Drop for HandleScopeGuard {
    #[inline]
    fn drop(&mut self) {
        unsafe {
            (*self.vm.heap()).truncate_handles(self.base_depth);
        }
    }
}

/// Execution context passed to host functions, branded with handle-scope lifetime `'a`.
pub struct Context<'a> {
    vm: Vm,
    stack_base: usize,
    nargs: u8,
    _lifetime: Invariant<'a>,
}

impl<'a> Context<'a> {
    pub(crate) fn new(vm: Vm, stack_base: usize, nargs: u8) -> Self {
        Self {
            vm,
            stack_base,
            nargs,
            _lifetime: PhantomData,
        }
    }

    #[inline]
    pub(crate) fn args<const N: usize>(&self) -> Result<[ValueRaw; N]> {
        if (self.nargs as usize) < N {
            // TODO: span here
            return error_span("invalid number of arguments", Span::empty()).into();
        }

        let mut args = [const { ValueRaw::Nil }; N];
        for (index, slot) in args.iter_mut().enumerate() {
            unsafe {
                *slot = self.arg_unchecked(index as u8);
            }
        }
        Ok(args)
    }

    #[inline]
    pub(crate) unsafe fn arg_unchecked(&self, index: u8) -> ValueRaw {
        self.sp().at(Reg::new_unchecked(index + 1)).read()
    }

    #[inline]
    pub(crate) fn callee_id(&self) -> Id<HostFunction> {
        unsafe {
            self.vm
                .current_frame()
                .callee()
                .into_host()
                .expect("host call always has a host frame")
        }
    }

    #[inline]
    pub(crate) fn sp(&self) -> Sp {
        unsafe { self.vm.stack_at(self.stack_base) }
    }

    #[inline]
    pub(crate) fn set_arg(&mut self, index: u8, value: ValueRaw) {
        unsafe {
            let reg = Reg::new_unchecked(index + 1);
            *self.sp().at(reg) = value;
        }
    }

    /// Roots `raw` in this context's handle scope if it is a managed object.
    #[inline]
    pub(crate) fn root_local(&mut self, raw: ValueRaw) -> Value<'a> {
        let heap = self.heap_mut();
        if let Some(any) = raw.as_any_id() {
            heap.push_handle(any);
        }
        Value::from_raw(raw, heap.id())
    }

    /// Allocates a [`Str`] rooted in the active handle scope `'a`.
    #[inline]
    pub fn new_str(&mut self, text: &str) -> Local<'a, Str> {
        let heap = self.heap_mut();
        let id = Str::alloc(heap, text);
        heap.push_handle(AnyId::Str(id));
        Local::from_id(id, heap.id())
    }

    /// Allocates an empty [`List`] with `capacity`, rooted in the active handle scope `'a`.
    #[inline]
    pub fn new_list(&mut self, capacity: usize) -> Local<'a, List> {
        let heap = self.heap_mut();
        let id = List::alloc(heap, capacity);
        heap.push_handle(AnyId::List(id));
        Local::from_id(id, heap.id())
    }

    /// Allocates a [`List`] filled with `len` `nil` values, rooted in the active handle scope `'a`.
    #[inline]
    pub fn new_list_zeroed(&mut self, len: usize) -> Local<'a, List> {
        let heap = self.heap_mut();
        let id = List::alloc_zeroed(heap, len);
        heap.push_handle(AnyId::List(id));
        Local::from_id(id, heap.id())
    }

    /// Allocates an empty [`Table`] with `capacity`, rooted in the active handle scope `'a`.
    #[inline]
    pub fn new_table(&mut self, capacity: usize) -> Local<'a, Table> {
        let heap = self.heap_mut();
        let id = Table::alloc(heap, capacity);
        heap.push_handle(AnyId::Table(id));
        Local::from_id(id, heap.id())
    }

    /// Allocates an [`ExternAny`] wrapping `data`, rooted in the active handle scope `'a`.
    #[inline]
    pub fn new_extern<T: ExternData>(&mut self, data: T) -> Local<'a, ExternAny> {
        let heap = self.heap_mut();
        let id = ExternAny::alloc(heap, data);
        heap.push_handle(AnyId::Extern(id));
        Local::from_id(id, heap.id())
    }

    /// Reserves a reusable handle slot in `'a` for loops that allocate temporary objects.
    #[inline]
    pub fn new_slot<T: Managed>(&mut self) -> LocalSlot<'a, T> {
        let heap = self.heap_mut();
        let slot = heap.reserve_handle_slot();
        LocalSlot::new(slot, heap.id())
    }

    /// Reserves a reusable value slot in `'a` for loops that hold dynamic [`Value`]s.
    #[inline]
    pub fn new_value_slot(&mut self) -> ValueSlot<'a> {
        let heap = self.heap_mut();
        let slot = heap.reserve_handle_slot();
        ValueSlot::new(slot, heap.id())
    }

    /// Runs `body` inside a nested handle scope, releasing all handles allocated inside `body`
    /// upon return or unwind.
    #[inline]
    pub fn scope<R>(&mut self, body: impl for<'inner> FnOnce(&mut Context<'inner>) -> R) -> R {
        let _guard = HandleScopeGuard::enter(self.vm);
        let mut inner = Context::new(self.vm, self.stack_base, self.nargs);
        body(&mut inner)
    }

    /// Runs `body` inside an escapable handle scope.
    ///
    /// One slot is reserved in `'a` before entering `'inner`; `body` may promote a single
    /// inner handle into `'a` through [`Escaper`]. All other handles created in `'inner` are
    /// released on exit.
    #[inline]
    pub fn escapable_scope<R>(
        &mut self,
        body: impl for<'inner> FnOnce(&mut Context<'inner>, Escaper<'a>) -> R,
    ) -> R {
        let slot_index = self.heap_mut().reserve_handle_slot();
        let heap_id = self.heap().id();
        let _guard = HandleScopeGuard::enter(self.vm);
        let mut inner = Context::new(self.vm, self.stack_base, self.nargs);
        let escaper = Escaper::new(slot_index, heap_id);
        body(&mut inner, escaper)
    }

    /// Calls a Hebi function, closure, or host function and roots the returned value in `'a`.
    #[inline]
    pub fn call<Args: TryIntoHebiArgs>(
        &mut self,
        callee: Value<'_>,
        args: Args,
    ) -> Result<Value<'a>> {
        let vm = self.vm;

        unsafe {
            // 1. allocate stack space for ret and args
            // new call frame will be above the current one, without overlap
            let current_callee = self
                .vm
                .current_frame()
                .callee()
                .into_host()
                .expect("host call always has a host frame");

            // the slot after args:
            //   [prev_frame.ret, a0, a1, .., aN, new_frame.ret]
            //                                    ^^^^^^^^^^^^^
            let ret_reg = Reg::new_unchecked((*vm.heap()).get(current_callee).arity + 1);
            let nargs = Args::LEN;

            // 2. do a generic call
            match callee.raw() {
                ValueRaw::Function(func_id) => {
                    let expected = (*vm.heap()).get(func_id).nparams;
                    if expected != nargs {
                        return error(format!(
                            "invalid number of args, expected {expected} but got {nargs}"
                        ))
                        .into();
                    }

                    let (sp, ip) = prepare_call(func_id, ret_reg, vm, 0);
                    let stack_base = sp.ret().offset_from_unsigned(vm.stack_at(0).ret());

                    let mut call_cx = Context::new(self.vm, stack_base, nargs);
                    args.try_into_hebi_args(&mut call_cx)?;

                    match dispatch_loop(vm, ip, stack_base) {
                        Ok(value) => {
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Ok(self.root_local(value))
                        }
                        Err(err) => {
                            let err = vm.take_error(err);
                            vm.unwind();
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Err(err)
                        }
                    }
                }
                ValueRaw::Closure(closure_id) => {
                    let func_id = (*vm.heap()).get(closure_id).func;
                    let expected = (*vm.heap()).get(func_id).nparams;
                    if expected != nargs {
                        return error(format!(
                            "invalid number of args, expected {expected} but got {nargs}"
                        ))
                        .into();
                    }

                    let (sp, ip) = prepare_closure_call(closure_id, ret_reg, vm, 0);
                    let stack_base = sp.ret().offset_from_unsigned(vm.stack_at(0).ret());

                    let mut call_cx = Context::new(self.vm, stack_base, nargs);
                    args.try_into_hebi_args(&mut call_cx)?;

                    match dispatch_loop(vm, ip, stack_base) {
                        Ok(value) => {
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Ok(self.root_local(value))
                        }
                        Err(err) => {
                            let err = vm.take_error(err);
                            vm.unwind();
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Err(err)
                        }
                    }
                }
                ValueRaw::HostFunction(host_id) => {
                    let expected = (*vm.heap()).get(host_id).arity;
                    if expected != nargs {
                        return error(format!(
                            "invalid number of args, expected {expected} but got {nargs}"
                        ))
                        .into();
                    }

                    maybe_grow_stack(
                        vm,
                        vm.current_frame().stack_base() as usize + ret_reg.zx(),
                        1 + nargs as usize,
                    );

                    let stack_base = vm.current_frame().stack_base() + (ret_reg.get() as u32);
                    let return_addr = 0;
                    debug_assert!(
                        vm.has_enough_stack_space(stack_base as usize, 1 + expected as usize)
                    );
                    vm.push_frame(CallFrame::host(host_id, stack_base, return_addr));

                    let result = {
                        let _guard = HandleScopeGuard::enter(vm);
                        let mut call_cx = Context::new(vm, stack_base as usize, nargs);
                        args.try_into_hebi_args(&mut call_cx)?;
                        let callback = Rc::clone(&(*vm.heap()).get(host_id).f);
                        callback(&mut call_cx)
                    };

                    match result {
                        Ok(value) => {
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == host_id)
                            );
                            vm.pop_frame_unchecked();
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Ok(self.root_local(value))
                        }
                        Err(()) => {
                            vm.unwind();
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == host_id)
                            );
                            vm.pop_frame_unchecked();
                            debug_assert!(
                                vm.current_frame()
                                    .callee()
                                    .into_host()
                                    .is_some_and(|id| id == current_callee)
                            );
                            Err(vm.take_error(VmError::Host))
                        }
                    }
                }
                _ => error("this value cannot be called").into(),
            }
        }
    }

    #[inline]
    pub fn heap_mut(&mut self) -> &mut Heap {
        unsafe { &mut *self.vm.heap() }
    }

    #[inline]
    pub fn heap(&self) -> &Heap {
        unsafe { &*self.vm.heap() }
    }

    #[inline]
    pub fn stdio(&mut self) -> &mut Stdio {
        unsafe { &mut *self.vm.stdio() }
    }

    #[doc(hidden)]
    #[inline]
    pub fn __write_error(&mut self, error: Error) {
        unsafe { self.vm.write_error(error) }
    }
}

impl std::ops::Deref for Context<'_> {
    type Target = Heap;

    #[inline]
    fn deref(&self) -> &Self::Target {
        self.heap()
    }
}

impl std::ops::DerefMut for Context<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.heap_mut()
    }
}

pub(crate) type HostFunctionCallback =
    Rc<dyn for<'a> Fn(&mut Context<'a>) -> Result<ValueRaw, ()> + 'static>;

pub(crate) type HostFunctionCallbackRaw = for<'a> fn(&mut Context<'a>) -> Result<ValueRaw, ()>;

pub struct HostFunction {
    pub(crate) name: Id<Str>,
    pub(crate) arity: u8,
    pub(crate) upvalues: Box<[ValueRaw]>,
    pub(crate) f: HostFunctionCallback,
}

impl HostFunction {
    pub(crate) fn alloc(
        heap: &mut Heap,
        name: Id<Str>,
        arity: u8,
        callback: HostFunctionCallback,
    ) -> Id<Self> {
        heap.alloc(Self {
            name,
            arity,
            upvalues: Box::new([]),
            f: callback,
        })
    }

    // NOTE: `upvalues` are initialized to `nil` by this function,
    // and must be populated by the caller.
    pub(crate) fn alloc_closure(
        heap: &mut Heap,
        name: Id<Str>,
        arity: u8,
        num_upvalues: usize,
        callback: HostFunctionCallback,
    ) -> Id<Self> {
        heap.alloc(Self {
            name,
            arity,
            upvalues: vec![ValueRaw::Nil; num_upvalues].into_boxed_slice(),
            f: callback,
        })
    }
}
