use std::{marker::PhantomData, ptr::NonNull, rc::Rc};

use crate::{
    Error,
    codegen::opcodes::{Reg, Vm},
    error::{Result, error, error_span},
    module::{Value, native::TryIntoHebiArgs},
    span::Span,
    value::Str,
    vm::{
        CallFrame, Invariant, Stdio, VmError, VmState, dispatch_loop,
        gc::{EscapeSlot, Heap, Id, MarkQueue, Scope, ScopeInternal},
        maybe_grow_stack, prepare_call, prepare_closure_call,
        value::ValueRaw,
    },
};

pub(crate) struct HandleScopeGuard<'a> {
    vm: &'a mut VmState,
    base_depth: usize,
}

impl<'a> HandleScopeGuard<'a> {
    #[inline]
    pub(crate) fn enter(vm: &'a mut VmState) -> Self {
        let base_depth = vm.heap.handle_depth();
        Self { vm, base_depth }
    }

    #[inline]
    pub(crate) fn context<'b>(&'b mut self, stack_base: usize, nargs: u8) -> Context<'b> {
        Context::new(self.vm, stack_base, nargs)
    }
}

impl Drop for HandleScopeGuard<'_> {
    #[inline]
    fn drop(&mut self) {
        self.vm.heap.truncate_handles(self.base_depth);
    }
}

/// Execution context passed to host functions.
pub struct Context<'a> {
    vm: &'a mut VmState,
    stack_base: usize,
    nargs: u8,
    _lifetime: Invariant<'a>,
}

impl<'a> Context<'a> {
    pub(crate) fn new(vm: &'a mut VmState, stack_base: usize, nargs: u8) -> Self {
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
                *slot = self.vm.stack.offset(self.stack_base + 1 + index).read();
            }
        }
        Ok(args)
    }

    #[inline]
    pub(crate) fn callee_id(&self) -> Id<HostFunction> {
        let top = self
            .vm
            .frames
            .iter()
            .next_back()
            .expect("host call always has a host frame");
        top.callee
            .into_host()
            .expect("host call always has a host frame")
    }

    #[inline]
    pub(crate) fn set_arg(&mut self, index: u8, value: ValueRaw) {
        unsafe {
            *self.vm.stack.offset(self.stack_base + 1 + index as usize) = value;
        }
    }

    /// Runs `body` inside a new handle scope.
    ///
    /// Releases all handles allocated by `body` before returning.
    #[inline]
    pub fn scope<R>(&mut self, body: impl for<'inner> FnOnce(&mut Context<'inner>) -> R) -> R {
        let mut guard = HandleScopeGuard::enter(self.vm);
        let mut inner = guard.context(self.stack_base, self.nargs);
        body(&mut inner)
    }

    /// Runs `body` inside a new escapable handle scope.
    ///
    /// The `EscapeSlot` passed to `body` may be used to return a local to the outer handle scope.
    ///
    /// Releases all other handles allocated by `body` before returning.
    #[inline]
    pub fn escapable_scope<R>(
        &mut self,
        body: impl for<'inner> FnOnce(&mut Context<'inner>, EscapeSlot<'a>) -> R,
    ) -> R {
        let slot_index = self.vm.heap.reserve_handle_slot();
        let heap_id = self.vm.heap.id();
        let mut guard = HandleScopeGuard::enter(self.vm);
        let mut inner = guard.context(self.stack_base, self.nargs);
        let escape = EscapeSlot::new(slot_index, heap_id);
        body(&mut inner, escape)
    }

    /// Calls a callable value and roots the returned value in this context's handle scope.
    #[inline]
    pub fn call<Args: TryIntoHebiArgs>(
        &mut self,
        callee: Value<'_>,
        args: Args,
    ) -> Result<Value<'a>> {
        let vm = Vm(NonNull::from_mut(self.vm));

        unsafe {
            // 1. allocate stack space for ret and args
            // new call frame will be above the current one, without overlap unlike script->script calls
            let current_callee = vm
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

                    {
                        let mut call_cx = Context::new(&mut *vm.0.as_ptr(), stack_base, nargs);
                        args.try_into_hebi_args(&mut call_cx)?;
                    }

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

                    {
                        let mut call_cx = Context::new(&mut *vm.0.as_ptr(), stack_base, nargs);
                        args.try_into_hebi_args(&mut call_cx)?;
                    }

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
                        let callback = Rc::clone(&(*vm.heap()).get(host_id).f);
                        let mut guard = HandleScopeGuard::enter(&mut *vm.0.as_ptr());
                        let mut call_cx = guard.context(stack_base as usize, nargs);
                        args.try_into_hebi_args(&mut call_cx)?;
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
        &mut self.vm.heap
    }

    #[inline]
    pub fn heap(&self) -> &Heap {
        &self.vm.heap
    }

    #[inline]
    pub fn stdio(&mut self) -> &mut Stdio {
        &mut self.vm.stdio
    }

    #[doc(hidden)]
    #[inline]
    pub fn __write_error(&mut self, error: Error) {
        self.vm.error = Some(error);
    }
}

impl std::ops::Deref for Context<'_> {
    type Target = Heap;

    #[inline]
    fn deref(&self) -> &Self::Target {
        &self.vm.heap
    }
}

impl std::ops::DerefMut for Context<'_> {
    #[inline]
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.vm.heap
    }
}

impl ScopeInternal for Context<'_> {}
impl<'a> Scope<'a> for Context<'a> {}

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

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.name);
        for &uv in self.upvalues.iter() {
            queue.mark_value(uv);
        }
    }
}
