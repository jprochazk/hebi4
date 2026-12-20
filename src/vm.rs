#[cfg(all(feature = "tco", target_arch = "wasm32"))]
compile_error!("the `tco` feature is not supported on wasm32");

pub mod gc;

pub mod value;

use std::{marker::PhantomData, ptr::NonNull, rc::Rc};

use gc::{Heap, Id, Root, ValueRoot};
use value::{List, ModuleProto, Str, Table};

use crate::{
    codegen::opcodes::*,
    core::{RuntimeCoreLib, list::make_list_iter_raw},
    error::{Error, Result, error_span},
    module::{self, ImportBinding},
    span::Span,
    value::module::ImportBindings,
    vm::value::{
        Closure, Function, ValueRaw,
        closure::{ClosureProto, UpvalueDescriptor},
        host_function::{HandleScopeGuard, HostFunction},
        module::{ImportProto, ModuleRegistry},
    },
};

impl Sp {
    #[inline(always)]
    pub(crate) unsafe fn at(self, r: Reg) -> *mut ValueRaw {
        self.0.offset(r.sz()).as_ptr()
    }

    #[inline(always)]
    pub(crate) unsafe fn ret(self) -> *mut ValueRaw {
        self.0.as_ptr()
    }
}

trait LpIdx {
    fn idx(self) -> isize;
}

impl LpIdx for Lit {
    #[inline(always)]
    fn idx(self) -> isize {
        self.sz()
    }
}

impl LpIdx for Lit8 {
    #[inline(always)]
    fn idx(self) -> isize {
        self.sz()
    }
}

impl Lp {
    #[inline(always)]
    unsafe fn _at(self, r: isize) -> *const ValueRaw {
        self.0.offset(r).as_ptr()
    }

    #[inline(always)]
    pub(crate) unsafe fn int_or_float_unchecked(self, r: impl LpIdx) -> ValueRaw {
        let v = *self._at(r.idx());
        debug_assert!(matches!(v, ValueRaw::Int(..) | ValueRaw::Float(..)));
        v
    }

    #[inline(always)]
    pub(crate) unsafe fn int_unchecked(self, r: impl LpIdx) -> i64 {
        match *self._at(r.idx()) {
            ValueRaw::Int(v) => v,
            _ => core::hint::unreachable_unchecked(),
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn float_unchecked(self, r: impl LpIdx) -> f64 {
        match *self._at(r.idx()) {
            ValueRaw::Float(v) => v,
            _ => core::hint::unreachable_unchecked(),
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn str_unchecked(self, r: impl LpIdx) -> Id<Str> {
        match *self._at(r.idx()) {
            ValueRaw::Str(id) => id,
            _ => core::hint::unreachable_unchecked(),
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn closure_unchecked(self, r: impl LpIdx) -> Id<ClosureProto> {
        match *self._at(r.idx()) {
            ValueRaw::ClosureProto(id) => id,
            _ => core::hint::unreachable_unchecked(),
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn import_proto_unchecked(self, r: impl LpIdx) -> Id<ImportProto> {
        match *self._at(r.idx()) {
            ValueRaw::ImportProto(id) => id,
            _ => core::hint::unreachable_unchecked(),
        }
    }
}

#[cfg(feature = "tco")]
impl Jt {
    #[inline(always)]
    pub(crate) unsafe fn at(self, insn: Insn) -> OpaqueHandler {
        self.0.offset(insn.tag()).read()
    }
}

impl Ip {
    #[inline]
    unsafe fn offset_from_unsigned(self, other: Self) -> usize {
        (self.0).offset_from_unsigned(other.0)
    }

    #[inline]
    unsafe fn offset(self, n: isize) -> Self {
        Ip((self.0).offset(n as isize))
    }

    #[inline(always)]
    unsafe fn next(self) -> Self {
        Self(self.0.offset(1))
    }

    #[inline(always)]
    unsafe fn get(self) -> Insn {
        self.0.read()
    }
}

#[derive(Clone, Copy)]
#[repr(transparent)]
struct Upvalues(NonNull<ValueRaw>);

impl Upvalues {
    #[inline(always)]
    pub(crate) unsafe fn at(self, idx: Uv) -> *mut ValueRaw {
        self.0.offset(idx.sz()).as_ptr()
    }
}

#[derive(Clone, Copy, Debug)]
pub(crate) enum Callee {
    Host(Id<HostFunction>),
    Script(Id<Function>),
    Closure(Id<Closure>),
}

impl Callee {
    #[inline]
    pub(crate) fn into_host(self) -> Option<Id<HostFunction>> {
        match self {
            Callee::Host(id) => Some(id),
            _ => None,
        }
    }

    #[inline]
    pub(crate) fn into_script_func(self, heap: &Heap) -> Option<Id<Function>> {
        match self {
            Callee::Script(id) => Some(id),
            Callee::Closure(id) => Some(heap.get(id).func),
            Callee::Host(_) => None,
        }
    }

    #[inline]
    pub(crate) fn into_closure(self) -> Option<Id<Closure>> {
        match self {
            Callee::Closure(id) => Some(id),
            _ => None,
        }
    }

    #[inline]
    pub(crate) fn is_host(self) -> bool {
        matches!(self, Callee::Host(_))
    }

    #[inline]
    pub(crate) fn is_script(self) -> bool {
        matches!(self, Callee::Script(_) | Callee::Closure(_))
    }

    #[inline]
    pub(crate) fn name(self, heap: &Heap) -> Id<Str> {
        match self {
            Callee::Host(id) => heap.get(id).name,
            Callee::Script(id) => heap.get(id).name,
            Callee::Closure(id) => heap.get(heap.get(id).func).name,
        }
    }

    #[inline]
    pub(crate) fn stack_size(self, heap: &Heap) -> u8 {
        match self {
            Callee::Host(id) => 1 + heap.get(id).arity,
            Callee::Script(id) => heap.get(id).nstack,
            Callee::Closure(id) => heap.get(heap.get(id).func).nstack,
        }
    }
}

#[derive(Clone, Copy)]
struct CallFrame {
    callee: Callee,

    /// Stack base of _this_ frame.
    stack_base: u32,

    /// Address of the next instruction to execute
    /// after returning from _this_ call frame.
    ///
    /// Points into the previous call frame's callee,
    /// if there is one.
    return_addr: u32,
}

impl CallFrame {
    #[inline]
    fn host(callee: Id<HostFunction>, stack_base: u32, return_addr: u32) -> Self {
        Self {
            callee: Callee::Host(callee),
            stack_base,
            return_addr,
        }
    }

    #[inline]
    fn script(callee: Id<Function>, stack_base: u32, return_addr: u32) -> Self {
        Self {
            callee: Callee::Script(callee),
            stack_base,
            return_addr,
        }
    }

    #[inline]
    fn closure(callee: Id<Closure>, stack_base: u32, return_addr: u32) -> Self {
        Self {
            callee: Callee::Closure(callee),
            stack_base,
            return_addr,
        }
    }
}

impl VmState {
    #[inline]
    unsafe fn current_frame(&self) -> CallFrame {
        debug_assert!(!self.frames.is_empty());
        *self.frames.last().unwrap_unchecked()
    }

    #[cfg_attr(debug_assertions, track_caller)]
    #[inline]
    fn push_frame(&mut self, frame: CallFrame) {
        self.frames.push(frame);
    }

    #[cfg_attr(debug_assertions, track_caller)]
    #[inline]
    unsafe fn pop_frame_unchecked(&mut self) -> CallFrame {
        debug_assert!(!self.frames.is_empty());
        self.frames.pop().unwrap_unchecked()
    }

    #[inline]
    fn has_enough_stack_space(&self, stack_base: usize, frame_size: usize) -> bool {
        self.stack.len().saturating_sub(stack_base) >= frame_size
    }

    #[inline]
    unsafe fn stack_at(&mut self, stack_base: usize) -> Sp {
        debug_assert!(stack_base < self.stack.len());
        Sp(NonNull::new_unchecked(
            self.stack.as_mut_ptr().add(stack_base),
        ))
    }

    #[inline]
    fn grow_stack(&mut self, stack_base: usize, frame_size: usize) {
        let needed = stack_base + frame_size;
        let new_len = needed
            .next_power_of_two()
            .max(self.stack.len().saturating_mul(2));
        // NOTE: Every slot in `stack` must remain initialized so the GC can trace it.
        self.stack.resize(new_len, ValueRaw::Nil);
    }

    #[inline]
    unsafe fn get_function_in_current_module(&self, id: FnId) -> Id<Function> {
        let module = self.current_module();
        self.heap.get(module).get_function(id)
    }

    #[inline]
    unsafe fn var_in_current_module(&mut self, idx: Mvar) -> *mut ValueRaw {
        let module = self.current_module();
        self.heap
            .get_mut(module)
            .module_vars
            .as_mut_ptr()
            .offset(idx.sz())
    }

    #[inline]
    unsafe fn current_module(&self) -> Id<ModuleProto> {
        debug_assert!(self.current_module.is_some());
        self.current_module.unwrap_unchecked()
    }

    #[inline]
    fn get_host_function(&self, id: HostId) -> Id<HostFunction> {
        self.core.functions[id.zx()]
    }

    #[inline]
    unsafe fn current_upvalues(&self) -> Upvalues {
        debug_assert!(self.current_upvalues.is_some());
        self.current_upvalues.unwrap_unchecked()
    }

    #[inline]
    unsafe fn current_literals(&self) -> Lp {
        debug_assert!(self.current_literals.is_some());
        let ptr = self.current_literals.unwrap_unchecked();

        debug_assert!(
            ptr.0
                == Function::literals_raw(
                    &self.heap,
                    self.current_frame()
                        .callee
                        .into_script_func(&self.heap)
                        .unwrap_unchecked(),
                )
                .0
        );

        ptr
    }

    #[inline]
    fn set_current_module_for(&mut self, func: Id<Function>) {
        self.current_module = Some(self.heap.get(func).module);
    }

    #[inline]
    unsafe fn set_current_upvalues_for(&mut self, closure: Id<Closure>) {
        let upvalues = NonNull::new_unchecked(self.heap.get_mut(closure).upvalues.as_mut_ptr());
        self.current_upvalues = Some(Upvalues(upvalues));
    }

    #[inline]
    unsafe fn set_current_literals_for(&mut self, func: Id<Function>) {
        self.current_literals = Some(Function::literals_raw(&self.heap, func));
    }

    #[inline]
    fn write_error(&mut self, error: Error) {
        self.error = Some(error);
    }

    #[inline]
    unsafe fn take_error(&mut self, err: VmError) -> Error {
        if err.is_host() {
            self.error.take().unwrap().annotate(self)
        } else {
            err.annotate(self)
        }
    }

    // TODO: nicer error with stack trace
    #[inline]
    fn unwind(&mut self) {
        // The VM may have multiple host frames interleaved with
        // script frames. Only unwind script frames, and let the
        // host handle the error and pop its own frame.
        let mut new_len = self.frames.len();
        for frame in self.frames.iter().rev() {
            if frame.callee.is_host() {
                break;
            }
            new_len -= 1;
        }

        // At least the VM start frame should remain.
        debug_assert!(new_len > 0);
        self.frames.truncate(new_len);
    }

    #[inline]
    unsafe fn get_span(&self, ip: Ip) -> Option<Span> {
        let callee = self
            .frames
            .iter()
            .rev()
            .find_map(|frame| frame.callee.into_script_func(&self.heap))?;

        let pc = ip.offset_from_unsigned(Function::code_raw(&self.heap, callee));
        match self.heap.get(callee).dbg() {
            Some(dbg) => dbg.spans.get(pc).copied(),
            None => None,
        }
    }

    #[inline]
    fn set_saved_ip(&mut self, ip: Ip) {
        self.saved_ip = Some(ip);
    }

    #[inline]
    fn saved_ip(&self) -> Option<Ip> {
        self.saved_ip
    }

    #[inline]
    unsafe fn get_span_for_saved_ip(&self) -> Option<Span> {
        let ip = self.saved_ip()?;
        self.get_span(ip)
    }

    #[inline]
    #[cfg_attr(debug_assertions, track_caller)]
    unsafe fn maybe_gc(&mut self) {
        if self.heap.should_gc() {
            self.full_gc();
        }
    }

    #[cold]
    #[cfg_attr(debug_assertions, track_caller)]
    unsafe fn full_gc(&mut self) {
        // NOTE: When adding new state, make sure to trace it as external roots!
        fn _reminder(v: &VmState) {
            let VmState {
                heap,
                registry,
                core,
                stdio,
                stack,
                frames,
                current_module,
                current_upvalues,
                current_literals,
                entrypoint,
                error,
                saved_ip,
            } = todo!();
        }

        let stack_len = self.frames.last().map_or(0, |frame| {
            frame.stack_base as usize + frame.callee.stack_size(&self.heap) as usize
        });

        let frames = &self.frames;
        // raw pointer so we don't clobber any outer `Sp`
        let stack_ptr = self.stack.as_mut_ptr();
        let stack_total_len = self.stack.len();
        let registry = &self.registry;
        let core = &self.core;
        let entrypoint = self.entrypoint;
        let current_module = self.current_module;

        self.heap.collect_with_roots(|queue| {
            // call stack (holds functions)
            for frame in frames.iter() {
                match frame.callee {
                    Callee::Host(id) => queue.mark_id(id),
                    Callee::Script(id) => queue.mark_id(id),
                    Callee::Closure(id) => queue.mark_id(id),
                }
            }

            // value stack (registers)
            for index in 0..stack_len {
                queue.mark_value(stack_ptr.add(index).read());
            }

            queue.mark_id(entrypoint);

            // modules
            registry.trace(queue);
            if let Some(module_id) = current_module {
                queue.mark_id(module_id);
            }

            // core lib
            core.trace(queue);
        });

        if stack_len > 0 {
            for index in stack_len..stack_total_len {
                stack_ptr.add(index).write(ValueRaw::Nil);
            }
        }
    }
}

#[derive(Clone, Copy)]
#[repr(u8)]
pub enum VmError {
    DivisionByZero,
    ArithTypeError,
    UnopInvalidType,
    CmpTypeError,
    NotAList,
    NotAString,
    InvalidArrayIndex,
    IndexOutOfBounds,
    NotATable,
    InvalidTableKey,
    MissingKey,
    NotIndexable,
    ArityMismatch,
    NotCallable,
    ModuleNotFound,
    ModuleItemNotFound,
    NotIterable,

    Host,
}

impl Error {
    unsafe fn annotate(self, vm: &VmState) -> Self {
        let span = vm.get_span_for_saved_ip().unwrap_or_default();
        self.with_span(span)
    }
}

impl VmError {
    // TODO: additional error context, somehow?
    //       for example, try reading the current `ip`, reading the operands,
    //       and checking values and other things. assuming that failures
    //       happen before any writes.
    //       or maybe there's a smarter way to transfer context, without
    //       too much overhead.
    // NOTE: assumes `vm.saved_ip` is set
    unsafe fn annotate(&self, vm: &VmState) -> Error {
        let span = vm.get_span_for_saved_ip().unwrap_or_default();
        match self {
            Self::DivisionByZero => error_span("division by zero", span),
            Self::ArithTypeError => error_span("type mismatch", span),
            Self::UnopInvalidType => error_span("invalid type", span),
            Self::CmpTypeError => error_span("type mismatch", span),
            Self::NotAList => error_span("not a list", span),
            Self::NotAString => error_span("not a string", span),
            Self::InvalidArrayIndex => error_span("value is not a valid array index", span),
            Self::IndexOutOfBounds => error_span("index out of bounds", span),
            Self::NotATable => error_span("not a table", span),
            Self::InvalidTableKey => error_span("value is not a valid table key", span),
            Self::MissingKey => error_span("missing key", span),
            Self::NotIndexable => error_span("this value cannot be indexed", span),
            Self::ArityMismatch => error_span("invalid number of arguments", span),
            Self::NotCallable => error_span("this value cannot be called", span),
            Self::ModuleNotFound => error_span("module with this name does not exist", span),
            Self::ModuleItemNotFound => error_span("module has no such item", span),
            Self::NotIterable => error_span("value is not an iterator or iterable", span),

            Self::Host => error_span("<host error>", span),
        }
    }

    #[inline]
    fn is_host(self) -> bool {
        matches!(self, Self::Host)
    }
}

macro_rules! vm_exit {
    ($vm:ident, $ip:ident, $error:ident) => {{
        $vm.set_saved_ip($ip);
        return Control::error(VmError::$error);
    }};
}

#[cfg(feature = "tco")]
#[derive(Debug, Clone, Copy)]
#[repr(transparent)]
pub(crate) struct Control(u8);

#[cfg(feature = "tco")]
impl Control {
    #[inline]
    fn stop() -> Control {
        Control(0)
    }

    #[inline]
    pub(crate) fn error(code: VmError) -> Control {
        Control(1 | ((code as u8) << 1))
    }

    #[inline]
    fn is_stop(self) -> bool {
        self.0 == 0
    }

    #[inline]
    fn is_error(self) -> bool {
        self.0 & 1 == 1
    }

    #[inline]
    unsafe fn error_code(self) -> VmError {
        core::mem::transmute(self.0 >> 1)
    }
}

#[cfg(not(feature = "tco"))]
#[derive(Clone, Copy)]
#[repr(C)]
pub(crate) enum Control {
    Stop,
    Error(VmError),
    Continue(Sp, Ip),
}

#[cfg(not(feature = "tco"))]
impl Control {
    #[inline]
    fn stop() -> Control {
        Control::Stop
    }

    #[inline]
    pub(crate) fn error(code: VmError) -> Control {
        Control::Error(code)
    }
}

#[cfg(feature = "tco")]
static JT: JumpTable = jump_table_all!();

#[cfg(feature = "tco")]
macro_rules! op_fn {
    ($name:ident($vm:ident, $ip:ident, $args:ident: $ty:ident, $sp:ident) $body:block) => {
        unsafe extern "rust-preserve-none" fn $name(
            $vm: &mut VmState,
            $ip: Ip,
            __raw: Insn,
            $sp: Sp,
        ) -> Control {
            let $args = $ty::from_insn(__raw);
            $body
        }
    };
}

#[cfg(not(feature = "tco"))]
macro_rules! op_fn {
    ($name:ident($vm:ident, $ip:ident, $args:ident: $ty:ident, $sp:ident) $body:block) => {
        #[inline(always)]
        unsafe fn $name($vm: &mut VmState, $ip: Ip, $args: $ty, $sp: Sp) -> Control $body
    };
}

#[cfg(feature = "tco")]
macro_rules! dispatch_current {
    ($vm:expr, $ip:expr, $sp:expr) => {{
        let __ip = $ip;
        let __insn = __ip.get();
        let __op = JT.as_ptr().at(__insn);
        become __op($vm, __ip, __insn, $sp)
    }};
}

#[cfg(not(feature = "tco"))]
macro_rules! dispatch_current {
    ($vm:expr, $ip:expr, $sp:expr) => {{
        let _ = $vm;
        return Control::Continue($sp, $ip);
    }};
}

macro_rules! dispatch_next {
    ($vm:expr, $ip:expr, $sp:expr) => {
        dispatch_current!($vm, $ip.next(), $sp)
    };
}

op_fn!(nop(vm, ip, args: Nop, sp) {
    dispatch_next!(vm, ip, sp)
});

op_fn!(mov(vm, ip, args: Mov, sp) {
    *sp.at(args.dst()) = *sp.at(args.src());

    dispatch_next!(vm, ip, sp)
});

op_fn!(lmvar(vm, ip, args: Lmvar, sp) {
    *sp.at(args.dst()) = *vm.var_in_current_module(args.src());

    dispatch_next!(vm, ip, sp)
});

op_fn!(smvar(vm, ip, args: Smvar, sp) {
    *vm.var_in_current_module(args.dst()) = *sp.at(args.src());

    dispatch_next!(vm, ip, sp)
});

op_fn!(luv(vm, ip, args: Luv, sp) {
    *sp.at(args.dst()) = *vm.current_upvalues().at(args.src());

    dispatch_next!(vm, ip, sp)
});

op_fn!(suv(vm, ip, args: Suv, sp) {
    *vm.current_upvalues().at(args.dst()) = *sp.at(args.src());

    dispatch_next!(vm, ip, sp)
});

op_fn!(lidx(vm, ip, args: Lidx, sp) {
    let dst = sp.at(args.dst());
    let target = *sp.at(args.target());
    let idx = *sp.at(args.idx());

    match target {
        ValueRaw::List(list_id) => {
            let ValueRaw::Int(idx) = idx else {
                return invalid_array_index_error(ip, vm);
            };
            let Some(value) = vm.heap.get(list_id).get_raw(idx as usize) else {
                return index_out_of_bounds_error(ip, vm);
            };
            *dst = value;
        }
        ValueRaw::Table(table_id) => {
            let ValueRaw::Str(key_id) = idx else {
                return invalid_table_key_error(ip, vm);
            };
            // TODO: inline caching
            let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
                return missing_key_error(ip, vm);
            };
            *dst = value;
        }
        _ => return not_indexable_error(ip, vm),
    }

    dispatch_next!(vm, ip, sp)
});

op_fn!(lidxn(vm, ip, args: Lidxn, sp) {
    let dst = sp.at(args.dst());
    let list = *sp.at(args.target());
    let idx = vm.current_literals().int_unchecked(args.idx()) as usize;

    let ValueRaw::List(list_id) = list else {
        return not_a_list_error(ip, vm);
    };

    let Some(value) = vm.heap.get(list_id).get_raw(idx) else {
        return index_out_of_bounds_error(ip, vm);
    };

    *dst = value;

    dispatch_next!(vm, ip, sp)
});

op_fn!(sidx(vm, ip, args: Sidx, sp) {
    let target = *sp.at(args.target());
    let idx = *sp.at(args.idx());
    let src = *sp.at(args.src());

    match target {
        ValueRaw::List(list_id) => {
            let ValueRaw::Int(idx) = idx else {
                return invalid_array_index_error(ip, vm);
            };
            if vm.heap.get_mut(list_id).set_raw(idx as usize, src).is_err() {
                return index_out_of_bounds_error(ip, vm);
            }
        }
        ValueRaw::Table(table_id) => {
            let ValueRaw::Str(key_id) = idx else {
                return invalid_table_key_error(ip, vm);
            };
            // TODO: inline caching
            Table::insert_raw(&mut vm.heap, table_id, key_id, src);
        }
        _ => return not_indexable_error(ip, vm),
    }

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn not_indexable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotIndexable);
}

#[cold]
unsafe fn invalid_array_index_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, InvalidArrayIndex);
}

op_fn!(sidxn(vm, ip, args: Sidxn, sp) {
    let list = *sp.at(args.target());
    let idx = vm.current_literals().int_unchecked(args.idx()) as usize;
    let src = *sp.at(args.src());

    let ValueRaw::List(list_id) = list else {
        return not_a_list_error(ip, vm);
    };

    if vm.heap.get_mut(list_id).set_raw(idx, src).is_err() {
        return index_out_of_bounds_error(ip, vm);
    }

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn not_a_list_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotAList);
}

#[cold]
unsafe fn index_out_of_bounds_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, IndexOutOfBounds);
}

op_fn!(lkey(vm, ip, args: Lkey, sp) {
    let dst = sp.at(args.dst());
    let target = *sp.at(args.target());
    let key = *sp.at(args.key());

    let ValueRaw::Table(table_id) = target else {
        return not_a_table_error(ip, vm);
    };

    let ValueRaw::Str(key_id) = key else {
        return invalid_table_key_error(ip, vm);
    };

    // TODO: inline caching
    let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
        return missing_key_error(ip, vm);
    };

    *dst = value;

    dispatch_next!(vm, ip, sp)
});

op_fn!(lkeyc(vm, ip, args: Lkeyc, sp) {
    let dst = sp.at(args.dst());
    let target = *sp.at(args.target());
    let key_id = vm.current_literals().str_unchecked(args.key());

    let ValueRaw::Table(table_id) = target else {
        return not_a_table_error(ip, vm);
    };

    // TODO: inline caching
    let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
        return missing_key_error(ip, vm);
    };

    *dst = value;

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn missing_key_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, MissingKey);
}

op_fn!(skey(vm, ip, args: Skey, sp) {
    let target = *sp.at(args.target());
    let key = *sp.at(args.key());
    let src = *sp.at(args.src());

    let ValueRaw::Table(table_id) = target else {
        return not_a_table_error(ip, vm);
    };

    let ValueRaw::Str(key_id) = key else {
        return invalid_table_key_error(ip, vm);
    };

    // TODO: inline caching
    Table::insert_raw(&mut vm.heap, table_id, key_id, src);

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn not_a_table_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotATable);
}

#[cold]
unsafe fn invalid_table_key_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, InvalidTableKey);
}

op_fn!(skeyc(vm, ip, args: Skeyc, sp) {
    let target = *sp.at(args.target());
    let key_id = vm.current_literals().str_unchecked(args.key());
    let src = *sp.at(args.src());

    let ValueRaw::Table(table_id) = target else {
        return not_a_table_error(ip, vm);
    };

    // TODO: inline caching
    Table::insert_raw(&mut vm.heap, table_id, key_id, src);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lnil(vm, ip, args: Lnil, sp) {
    *sp.at(args.dst()) = ValueRaw::Nil;

    dispatch_next!(vm, ip, sp)
});

op_fn!(lsmi(vm, ip, args: Lsmi, sp) {
    *sp.at(args.dst()) = ValueRaw::Int(args.v().get() as i64);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lint(vm, ip, args: Lint, sp) {
    *sp.at(args.dst()) = ValueRaw::Int(vm.current_literals().int_unchecked(args.id()));

    dispatch_next!(vm, ip, sp)
});

op_fn!(lnum(vm, ip, args: Lnum, sp) {
    *sp.at(args.dst()) = ValueRaw::Float(vm.current_literals().float_unchecked(args.id()));

    dispatch_next!(vm, ip, sp)
});

op_fn!(lstr(vm, ip, args: Lstr, sp) {
    *sp.at(args.dst()) = ValueRaw::Str(vm.current_literals().str_unchecked(args.id()));

    dispatch_next!(vm, ip, sp)
});

op_fn!(ltrue(vm, ip, args: Ltrue, sp) {
    *sp.at(args.dst()) = ValueRaw::Bool(true);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lfalse(vm, ip, args: Lfalse, sp) {
    *sp.at(args.dst()) = ValueRaw::Bool(false);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lclosure(vm, ip, args: Lclosure, sp) {
    vm.maybe_gc();

    let dst = sp.at(args.dst());
    let proto_id = vm.current_literals().closure_unchecked(args.id());

    let closure_id = Closure::alloc(&mut vm.heap, proto_id);

    let nuv = vm.heap.get(proto_id).upvalues.len();
    for index in 0..nuv {
        let desc = vm.heap.get(proto_id).upvalues[index];
        let value = match desc {
            UpvalueDescriptor::Rec => ValueRaw::Closure(closure_id),
            UpvalueDescriptor::Reg(reg) => *sp.at(reg),
            UpvalueDescriptor::Uv(uv) => *vm.current_upvalues().at(uv),
        };
        vm.heap.get_mut(closure_id).upvalues[index] = value;
    }

    *dst = ValueRaw::Closure(closure_id);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lfunc(vm, ip, args: Lfunc, sp) {
    let dst = sp.at(args.dst());
    let func_id = vm.get_function_in_current_module(args.id());

    *dst = ValueRaw::Function(func_id);

    dispatch_next!(vm, ip, sp)
});

op_fn!(lhost(vm, ip, args: Lhost, sp) {
    let dst = sp.at(args.dst());
    let func_id = vm.get_host_function(args.id());

    *dst = ValueRaw::HostFunction(func_id);

    dispatch_next!(vm, ip, sp)
});

op_fn!(llist(vm, ip, args: Llist, sp) {
    vm.maybe_gc();

    let dst = sp.at(args.dst());
    let len = args.cap().zx();

    let list_id = List::alloc_zeroed(&mut vm.heap, len);

    *dst = ValueRaw::List(list_id);

    dispatch_next!(vm, ip, sp)
});

op_fn!(ltable(vm, ip, args: Ltable, sp) {
    vm.maybe_gc();

    let dst = sp.at(args.dst());
    let len = args.cap().zx();

    let table_id = Table::alloc(&mut vm.heap, len);

    *dst = ValueRaw::Table(table_id);

    dispatch_next!(vm, ip, sp)
});

op_fn!(jmp(vm, ip, args: Jmp, sp) {
    let ip = ip.offset(args.rel().sz());

    dispatch_current!(vm, ip, sp)
});

op_fn!(forloop(vm, ip, args: Forloop, sp) {
    let dst = sp.at(args.dst());

    use ValueRaw::*;
    match *dst {
        Int(v) => *dst = ValueRaw::Int(v.wrapping_add(1)),
        Float(v) => *dst = ValueRaw::Float(v + 1.0),
        _ => {
            vm_exit!(vm, ip, ArithTypeError);
        }
    }

    let ip = ip.offset(args.rel().sz());
    dispatch_current!(vm, ip, sp)
});

op_fn!(isnil(vm, ip, args: Isnil, sp) {
    // isnil v
    // jmp offset

    let v = *sp.at(args.v());
    if matches!(v, ValueRaw::Nil) {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isnotnil(vm, ip, args: Isnotnil, sp) {
    // isnotnil v
    // jmp offset

    let v = *sp.at(args.v());
    if !matches!(v, ValueRaw::Nil) {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(istrue(vm, ip, args: Istrue, sp) {
    // istrue v
    // jmp offset

    let v = *sp.at(args.v());
    if v.coerce_bool() {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isfalse(vm, ip, args: Isfalse, sp) {
    // isfalse v
    // jmp offset

    let v = *sp.at(args.v());
    if !v.coerce_bool() {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(iseqs(vm, ip, args: Iseqs, sp) {
    // iseqs v
    // jmp offset

    // TODO: string interning
    let lhs = *sp.at(args.lhs());
    let rhs_id = vm.current_literals().str_unchecked(args.rhs());

    let ValueRaw::Str(lhs_id) = lhs else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp);
    };

    if vm.heap.get(lhs_id).as_str() == vm.heap.get(rhs_id).as_str() {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isnes(vm, ip, args: Isnes, sp) {
    // isnes v
    // jmp offset

    // TODO: string interning
    let lhs = *sp.at(args.lhs());
    let rhs_id = vm.current_literals().str_unchecked(args.rhs());

    let ValueRaw::Str(lhs_id) = lhs else {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp);
    };

    if vm.heap.get(lhs_id).as_str() != vm.heap.get(rhs_id).as_str() {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(iseqi(vm, ip, args: Iseqi, sp) {
    // iseqi v
    // jmp offset

    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_unchecked(args.rhs());

    let lhs = match lhs {
        ValueRaw::Int(v) => v,
        ValueRaw::Float(v) => v as i64,
        _ => {
            // execute `jmp`
            let ip = ip.offset(1);
            dispatch_current!(vm, ip, sp);
        }
    };

    if lhs == rhs {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isnei(vm, ip, args: Isnei, sp) {
    // isnei v
    // jmp offset

    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_unchecked(args.rhs());

    let lhs = match lhs {
        ValueRaw::Int(v) => v,
        ValueRaw::Float(v) => v as i64,
        _ => {
            // skip `jmp`
            let ip = ip.offset(2);
            dispatch_current!(vm, ip, sp);
        }
    };

    if lhs != rhs {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(iseqf(vm, ip, args: Iseqf, sp) {
    // iseqf v
    // jmp offset

    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().float_unchecked(args.rhs());

    let lhs = match lhs {
        ValueRaw::Int(v) => v as f64,
        ValueRaw::Float(v) => v,
        _ => {
            // execute `jmp`
            let ip = ip.offset(1);
            dispatch_current!(vm, ip, sp);
        }
    };

    if lhs == rhs {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isnef(vm, ip, args: Isnef, sp) {
    // isnef v
    // jmp offset

    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().float_unchecked(args.rhs());

    let lhs = match lhs {
        ValueRaw::Int(v) => v as f64,
        ValueRaw::Float(v) => v,
        _ => {
            // skip `jmp`
            let ip = ip.offset(2);
            dispatch_current!(vm, ip, sp);
        }
    };

    if lhs != rhs {
        // skip `jmp`
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        // execute `jmp`
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

macro_rules! try_compare {
    ($lhs:ident, $rhs:ident, $vm:ident, $ip:ident, $op:tt, fail:$fail:expr) => {{
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Nil, Nil) => () $op (),
            (Bool(lhs), Bool(rhs)) => lhs $op rhs,
            (Int(lhs), Int(rhs)) => lhs $op rhs,
            (Float(lhs), Float(rhs)) => lhs $op rhs,
            (Float(lhs), Int(rhs)) => lhs $op (rhs as f64),
            (Int(lhs), Float(rhs)) => (lhs as f64) $op rhs,
            (Str(lhs), Str(rhs)) => {
                // TODO: string interning
                $vm.heap.get(lhs).as_str() $op $vm.heap.get(rhs).as_str()
            }
            _ => if $fail {
                vm_exit!($vm, $ip, CmpTypeError)
            } else {
                false
            },
        }
    }};
}

op_fn!(islt(vm, ip, args: Islt, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, <, fail:true) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isle(vm, ip, args: Isle, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, <=, fail:true) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isgt(vm, ip, args: Isgt, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, >, fail:true) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isge(vm, ip, args: Isge, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, >=, fail:true) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(iseq(vm, ip, args: Iseq, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, ==, fail:false) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isne(vm, ip, args: Isne, sp) {
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    if try_compare!(lhs, rhs, vm, ip, !=, fail:false) {
        let ip = ip.offset(2);
        dispatch_current!(vm, ip, sp)
    } else {
        let ip = ip.offset(1);
        dispatch_current!(vm, ip, sp)
    }
});

op_fn!(isltv(vm, ip, args: Isltv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, <, fail:true);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

op_fn!(islev(vm, ip, args: Islev, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, <=, fail:true);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

op_fn!(isgtv(vm, ip, args: Isgtv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, >, fail:true);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

op_fn!(isgev(vm, ip, args: Isgev, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, >=, fail:true);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

op_fn!(iseqv(vm, ip, args: Iseqv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, ==, fail:false);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

op_fn!(isnev(vm, ip, args: Isnev, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    let result = try_compare!(lhs, rhs, vm, ip, !=, fail:false);

    *dst = ValueRaw::Bool(result);

    dispatch_next!(vm, ip, sp)
});

macro_rules! try_arith_eval {
    ($dst:ident, $lhs:ident, $rhs:ident, $vm:ident, $ip:ident, $int_op:ident, $float_op:tt) => {
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => {
                *$dst = Int(lhs.$int_op(rhs));
            }
            (Float(lhs), Float(rhs)) => {
                *$dst = Float(lhs $float_op rhs);
            }
            (Float(lhs), Int(rhs)) => {
                *$dst = Float(lhs $float_op (rhs as f64));
            }
            (Int(lhs), Float(rhs)) => {
                *$dst = Float((lhs as f64) $float_op rhs);
            }
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    };
}

op_fn!(addvv(vm, ip, args: Addvv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_add, +);

    dispatch_next!(vm, ip, sp)
});

op_fn!(addvn(vm, ip, args: Addvn, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_or_float_unchecked(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_add, +);

    dispatch_next!(vm, ip, sp)
});

op_fn!(addnv(vm, ip, args: Addnv, sp) {
    let dst = sp.at(args.dst());
    let lhs = vm.current_literals().int_or_float_unchecked(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_add, +);

    dispatch_next!(vm, ip, sp)
});

op_fn!(subvv(vm, ip, args: Subvv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_sub, -);

    dispatch_next!(vm, ip, sp)
});

op_fn!(subvn(vm, ip, args: Subvn, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_or_float_unchecked(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_sub, -);

    dispatch_next!(vm, ip, sp)
});

op_fn!(subnv(vm, ip, args: Subnv, sp) {
    let dst = sp.at(args.dst());
    let lhs = vm.current_literals().int_or_float_unchecked(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_sub, -);

    dispatch_next!(vm, ip, sp)
});

op_fn!(mulvv(vm, ip, args: Mulvv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_mul, *);

    dispatch_next!(vm, ip, sp)
});

op_fn!(mulvn(vm, ip, args: Mulvn, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_or_float_unchecked(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_mul, *);

    dispatch_next!(vm, ip, sp)
});

op_fn!(mulnv(vm, ip, args: Mulnv, sp) {
    let dst = sp.at(args.dst());
    let lhs = vm.current_literals().int_or_float_unchecked(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_arith_eval!(dst, lhs, rhs, vm, ip, wrapping_mul, *);

    dispatch_next!(vm, ip, sp)
});

macro_rules! try_div_eval {
    ($dst:ident, $lhs:ident, $rhs:ident, $vm:ident, $ip:ident) => {
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => {
                if rhs == 0 {
                    vm_exit!($vm, $ip, DivisionByZero)
                }
                *$dst = Int(lhs.wrapping_div(rhs));
            }

            // float div by zero = inf
            (Float(lhs), Float(rhs)) => {
                *$dst = Float(lhs / rhs);
            }
            (Float(lhs), Int(rhs)) => {
                *$dst = Float(lhs / (rhs as f64));
            }
            (Int(lhs), Float(rhs)) => {
                *$dst = Float((lhs as f64) / rhs);
            }
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    };
}

op_fn!(divvv(vm, ip, args: Divvv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_div_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

op_fn!(divvn(vm, ip, args: Divvn, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_or_float_unchecked(args.rhs());

    try_div_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

op_fn!(divnv(vm, ip, args: Divnv, sp) {
    let dst = sp.at(args.dst());
    let lhs = vm.current_literals().int_or_float_unchecked(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_div_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

macro_rules! try_rem_eval {
    ($dst:ident, $lhs:ident, $rhs:ident, $vm:ident, $ip:ident) => {
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => {
                if rhs == 0 {
                    vm_exit!($vm, $ip, DivisionByZero)
                }
                *$dst = Int(lhs.wrapping_rem(rhs));
            }

            // float div by zero = inf
            (Float(lhs), Float(rhs)) => {
                *$dst = Float(lhs % rhs);
            }
            (Float(lhs), Int(rhs)) => {
                *$dst = Float(lhs % (rhs as f64));
            }
            (Int(lhs), Float(rhs)) => {
                *$dst = Float((lhs as f64) % rhs);
            }
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    };
}

op_fn!(remvv(vm, ip, args: Remvv, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_rem_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

op_fn!(remvn(vm, ip, args: Remvn, sp) {
    let dst = sp.at(args.dst());
    let lhs = *sp.at(args.lhs());
    let rhs = vm.current_literals().int_or_float_unchecked(args.rhs());

    try_rem_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

op_fn!(remnv(vm, ip, args: Remnv, sp) {
    let dst = sp.at(args.dst());
    let lhs = vm.current_literals().int_or_float_unchecked(args.lhs());
    let rhs = *sp.at(args.rhs());

    try_rem_eval!(dst, lhs, rhs, vm, ip);

    dispatch_next!(vm, ip, sp)
});

op_fn!(unm(vm, ip, args: Unm, sp) {
    let dst = sp.at(args.dst());
    let rhs = *sp.at(args.rhs());

    use ValueRaw::*;
    match rhs {
        Int(rhs) => {
            *dst = Int(rhs.wrapping_neg());
        }
        ValueRaw::Float(rhs) => {
            *dst = Float(-rhs);
        }
        _ => {
            vm_exit!(vm, ip, ArithTypeError);
        }
    }

    dispatch_next!(vm, ip, sp)
});

op_fn!(not(vm, ip, args: Not, sp) {
    let dst = sp.at(args.dst());
    let rhs = *sp.at(args.rhs());

    *dst = ValueRaw::Bool(!rhs.coerce_bool());

    dispatch_next!(vm, ip, sp)
});

op_fn!(call(vm, ip, args: Call, sp) {
    let ret = args.dst();
    let callee = *sp.at(args.callee());
    let nargs = args.args().get();

    // SAFETY: We're in the middle of executing bytecode, so current call frame is guaranteed
    // to have a script callee.
    let current_function = vm
        .current_frame()
        .callee
        .into_script_func(&vm.heap)
        .unwrap_unchecked();
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + ip.offset_from_unsigned(current_function_start) as u32;

    match callee {
        ValueRaw::Function(func_id) => {
            if vm.heap.get(func_id).nparams != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let (sp, ip) = prepare_call(func_id, ret, vm, return_addr);
            dispatch_current!(vm, ip, sp)
        }
        ValueRaw::Closure(closure_id) => {
            let func_id = vm.heap.get(closure_id).func;
            if vm.heap.get(func_id).nparams != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let (sp, ip) = prepare_closure_call(closure_id, ret, vm, return_addr);
            dispatch_current!(vm, ip, sp)
        }
        ValueRaw::HostFunction(host_id) => {
            if vm.heap.get(host_id).arity != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let Ok((sp, ip)) = do_host_call(vm, host_id, ret, nargs, return_addr) else {
                vm_exit!(vm, ip, Host);
            };

            dispatch_current!(vm, ip, sp)
        }
        _ => not_callable_error(ip, vm),
    }
});

#[cold]
unsafe fn arity_mismatch_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ArityMismatch)
}

#[cold]
unsafe fn not_callable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotCallable)
}

op_fn!(fastcall(vm, ip, args: Fastcall, sp) {
    let ret = args.dst();
    let callee = vm.get_function_in_current_module(args.id());

    // SAFETY: We're in the middle of executing bytecode, so current call frame is guaranteed
    // to have a script callee.
    let current_function = vm
        .current_frame()
        .callee
        .into_script_func(&vm.heap)
        .unwrap_unchecked();
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + ip.offset_from_unsigned(current_function_start) as u32;

    let (sp, ip) = prepare_call(callee, ret, vm, return_addr);

    dispatch_current!(vm, ip, sp)
});

op_fn!(hostcall(vm, ip, args: Hostcall, sp) {
    let ret = args.dst();
    let callee = vm.get_host_function(args.id());

    let nargs = vm.heap.get(callee).arity;

    // SAFETY: We're in the middle of executing bytecode, so current call frame is guaranteed
    // to have a script callee.
    let current_function = vm
        .current_frame()
        .callee
        .into_script_func(&vm.heap)
        .unwrap_unchecked();
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + ip.offset_from_unsigned(current_function_start) as u32;

    let Ok((sp, ip)) = do_host_call(vm, callee, ret, nargs, return_addr) else {
        vm_exit!(vm, ip, Host);
    };

    dispatch_current!(vm, ip, sp)
});

op_fn!(import(vm, ip, args: Import, sp) {
    let info_id = vm.current_literals().import_proto_unchecked(args.id());
    let spec = vm.heap.get(info_id).spec;
    let Some(module_id) = vm.registry.get(&vm.heap, spec) else {
        return module_not_found_error(ip, vm);
    };

    let binding_count = match &vm.heap.get(info_id).bindings {
        ImportBindings::Bare(ImportBinding::Reg(dst)) => {
            // load the whole module object
            *sp.at(*dst) = ValueRaw::NativeModuleProto(module_id);
            dispatch_next!(vm, ip, sp);
        }
        ImportBindings::Bare(ImportBinding::Mvar(dst)) => {
            let dst = *dst;
            *vm.var_in_current_module(dst) = ValueRaw::NativeModuleProto(module_id);
            dispatch_next!(vm, ip, sp);
        }
        ImportBindings::Named(items) => items.len(),
    };

    // load parts of the module
    for index in 0..binding_count {
        let (key, dst) = match &vm.heap.get(info_id).bindings {
            ImportBindings::Named(items) => items[index],
            ImportBindings::Bare(_) => core::hint::unreachable_unchecked(),
        };
        let Some(item_id) = vm.heap.get(module_id).get(vm.heap.get(key).as_str()) else {
            return module_item_not_found_error(ip, vm);
        };
        match dst {
            ImportBinding::Reg(dst) => *sp.at(dst) = ValueRaw::HostFunction(item_id),
            ImportBinding::Mvar(dst) => {
                *vm.var_in_current_module(dst) = ValueRaw::HostFunction(item_id);
            }
        }
    }

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn module_not_found_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ModuleNotFound);
}

#[cold]
unsafe fn module_item_not_found_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ModuleItemNotFound);
}

op_fn!(iter(vm, ip, args: Iter, sp) {
    let dst = sp.at(args.dst());
    let target = *sp.at(args.target());

    match target {
        ValueRaw::List(list_id) => {
            let iterator = make_list_iter_raw(&mut vm.heap, list_id);
            *dst = ValueRaw::HostFunction(iterator);
        }
        ValueRaw::Function(func_id) => {
            if vm.heap.get(func_id).arity() != 0 {
                return not_iterable_error(ip, vm);
            }
            *dst = ValueRaw::Function(func_id);
        }
        ValueRaw::Closure(closure_id) => {
            let func_id = vm.heap.get(closure_id).func;
            if vm.heap.get(func_id).arity() != 0 {
                return not_iterable_error(ip, vm);
            }
            *dst = ValueRaw::Closure(closure_id);
        }
        ValueRaw::HostFunction(host_id) => {
            if vm.heap.get(host_id).arity != 0 {
                return not_iterable_error(ip, vm);
            }
            *dst = ValueRaw::HostFunction(host_id);
        }
        _ => return not_iterable_error(ip, vm),
    }

    dispatch_next!(vm, ip, sp)
});

#[cold]
unsafe fn not_iterable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotIterable);
}

op_fn!(ret(vm, ip, args: Ret, sp) {
    let (sp, ip) = match return_from_call(vm) {
        Some(v) => v,
        None => return Control::stop(),
    };

    dispatch_current!(vm, ip, sp)
});

op_fn!(retv(vm, ip, args: Retv, sp) {
    *sp.ret() = *sp.at(args.src());

    let (sp, ip) = match return_from_call(vm) {
        Some(v) => v,
        None => return Control::stop(),
    };

    dispatch_current!(vm, ip, sp)
});

op_fn!(stop(vm, ip, args: Stop, sp) {
    Control::stop()
});

/// Call procedure:
/// 1. Grow stack if needed
/// 2. Allocate new call frame
/// 3. Update VM state
/// 4. Jump to start of callee
///
/// This function does not check arity.
///
/// New call frame's stack overlaps with the current frame's stack
/// example: assuming 3 args, with ret at r6:
/// ```text,ignore
///   frame N:   [ 0 1 2 3 4 5 6 7 8 9 ]
///   frame N+1:             [ 6 7 8 9 ... ]
///                         ret^ ^args
/// ```
///
/// Therefore `frame[N][6] == frame[N+1][0]`.
#[inline(always)]
unsafe fn prepare_call(
    callee: Id<Function>,
    ret: Reg,
    vm: &mut VmState,
    return_addr: u32,
) -> (Sp, Ip) {
    // See doc comment.
    let stack_base = vm.current_frame().stack_base + (ret.get() as u32);
    let frame_size = vm.heap.get(callee).stack_size();

    let sp: Sp = maybe_grow_stack(vm, stack_base as usize, frame_size);
    let ip: Ip = Function::code_raw(&vm.heap, callee);
    vm.set_current_module_for(callee);
    vm.set_current_literals_for(callee);
    vm.push_frame(CallFrame::script(callee, stack_base, return_addr));

    (sp, ip)
}

/// Exactly like `prepare_call`, but also sets upvalue ptr and pushes a closure frame.
#[inline(always)]
unsafe fn prepare_closure_call(
    callee: Id<Closure>,
    ret: Reg,
    vm: &mut VmState,
    return_addr: u32,
) -> (Sp, Ip) {
    let stack_base = vm.current_frame().stack_base + (ret.get() as u32);
    let func_id = vm.heap.get(callee).func;
    let frame_size = vm.heap.get(func_id).stack_size();

    let sp: Sp = maybe_grow_stack(vm, stack_base as usize, frame_size);
    let ip: Ip = Function::code_raw(&vm.heap, func_id);
    vm.set_current_upvalues_for(callee);
    vm.set_current_module_for(func_id);
    vm.set_current_literals_for(func_id);
    vm.push_frame(CallFrame::closure(callee, stack_base, return_addr));

    (sp, ip)
}

/// Call a host function.
///
/// This uses the native stack for the host function, which it invokes by function ptr.
// DO NOT INLINE THIS FUNCTION
#[inline(never)]
unsafe fn do_host_call(
    vm: &mut VmState,
    callee: Id<HostFunction>,
    ret: Reg,
    nargs: u8,
    return_addr: u32,
) -> Result<(Sp, Ip), ()> {
    let stack_base = vm.current_frame().stack_base + (ret.get() as u32);
    // NOTE: we don't need extra stack space for this call
    debug_assert!(
        vm.has_enough_stack_space(stack_base as usize, 1 + vm.heap.get(callee).arity as usize)
    );
    vm.push_frame(CallFrame::host(callee, stack_base, return_addr));

    let result = {
        let callback = Rc::clone(&vm.heap.get(callee).f);
        let mut guard = HandleScopeGuard::enter(vm);
        let mut context = guard.context(stack_base as usize, nargs);
        callback(&mut context)
    };

    match result {
        Ok(value) => {
            debug_assert!(
                vm.current_frame()
                    .callee
                    .into_host()
                    .is_some_and(|id| id == callee)
            );

            let (sp, ip) = return_from_call(vm).unwrap_unchecked();
            *sp.at(ret) = value;

            // we should be returning to _something_:
            debug_assert!(!vm.frames.is_empty());
            // that something should be a script function:
            debug_assert!(vm.current_frame().callee.is_script());

            Ok((sp, ip))
        }
        Err(()) => {
            debug_assert!(
                vm.current_frame()
                    .callee
                    .into_host()
                    .is_some_and(|id| id == callee)
            );

            vm.pop_frame_unchecked();
            Err(())
        }
    }
}

/// If the stack does not have enough space, grow it.
#[inline(always)]
unsafe fn maybe_grow_stack(vm: &mut VmState, stack_base: usize, frame_size: usize) -> Sp {
    // TODO(?): always grow a fixed 255
    if !vm.has_enough_stack_space(stack_base, frame_size) {
        grow_stack(vm, stack_base, frame_size);
    }

    vm.stack_at(stack_base)
}

#[cold]
fn grow_stack(vm: &mut VmState, stack_base: usize, frame_size: usize) {
    // NOTE: We allocate more than we need here, capacity doubles each time anyway.
    vm.grow_stack(stack_base, frame_size);
}

#[inline(always)]
unsafe fn return_from_call(vm: &mut VmState) -> Option<(Sp, Ip)> {
    // Only called from `ret`, meaning we are guaranteed to have
    // at least the one call frame which is currently being executed.

    let returning_from = vm.pop_frame_unchecked();
    let returning_to = vm.current_frame();

    let callee = returning_to.callee;
    let Some(func_id) = callee.into_script_func(&vm.heap) else {
        // Yield to host
        return None;
    };

    let stack_base = returning_to.stack_base as usize;
    let return_addr = returning_from.return_addr as usize;

    let sp: Sp = vm.stack_at(stack_base);
    let ip: Ip = Function::code_raw(&vm.heap, func_id).offset(return_addr as isize);
    vm.set_current_module_for(func_id);
    vm.set_current_literals_for(func_id);
    if let Some(closure_id) = callee.into_closure() {
        vm.set_current_upvalues_for(closure_id);
    }

    Some((sp, ip))
}

pub trait StdioWrite: std::io::Write + std::any::Any + 'static {
    fn as_any(&self) -> &dyn std::any::Any;
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any;
}
impl<T: std::io::Write + std::any::Any> StdioWrite for T {
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }

    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

pub struct Stdio {
    pub stdout: Box<dyn StdioWrite>,
    pub stderr: Box<dyn StdioWrite>,
}

impl Default for Stdio {
    fn default() -> Self {
        Self {
            stdout: Box::new(std::io::stdout()),
            stderr: Box::new(std::io::stderr()),
        }
    }
}

type Invariant<'a> = PhantomData<fn(&'a ()) -> &'a ()>;

#[repr(C)]
pub struct Hebi {
    /// Boxed to guarantee address stability
    inner: Box<VmState>,
}

pub(crate) struct VmState {
    /// Garbage collected heap
    heap: gc::Heap,

    /// Storage for loaded modules
    registry: ModuleRegistry,

    core: RuntimeCoreLib,

    stdio: Stdio,

    /// VM "registers"
    stack: Vec<ValueRaw>,

    /// Invariant: Should never be empty.
    frames: Vec<CallFrame>,

    /// When executing a function, we store the module it belongs to here,
    /// so that we can `fastcall` other functions from the same module.
    ///
    /// NOTE: This is always `Some` while the VM is executing
    current_module: Option<Id<ModuleProto>>,

    current_upvalues: Option<Upvalues>,
    current_literals: Option<Lp>,

    entrypoint: Id<HostFunction>,

    /// Saved error.
    ///
    /// Used to avoid bloating size of instruction handler return value.
    error: Option<Error>,

    /// Saved instruction pointer.
    ///
    /// Used when the VM encounters an error, can be traced back to its
    /// associated span by the error handler.
    saved_ip: Option<Ip>,
}

impl Hebi {
    pub fn new() -> Self {
        const INITIAL_STACK_SIZE: usize = if cfg!(debug_assertions) {
            1
        } else {
            // 1 MiB
            (1024 * 1024) / std::mem::size_of::<ValueRaw>()
        };

        const STACK_DEPTH: usize = if cfg!(debug_assertions) {
            1
        } else {
            INITIAL_STACK_SIZE / 16
        };

        let mut heap = gc::Heap::new();

        let entrypoint = {
            let name = Str::alloc(&mut heap, "@start");
            HostFunction::alloc(&mut heap, name, 0, Rc::new(|_| unreachable!()))
        };
        let core = RuntimeCoreLib::init(&mut heap);

        Hebi {
            inner: Box::new(VmState {
                registry: ModuleRegistry::new(),
                core,
                stdio: Stdio::default(),
                stack: vec![ValueRaw::Nil; INITIAL_STACK_SIZE],
                frames: Vec::with_capacity(STACK_DEPTH),

                current_module: None,
                current_upvalues: None,
                current_literals: None,

                entrypoint,

                error: None,
                saved_ip: None,

                heap,
            }),
        }
    }

    pub fn with_stdio(mut self, stdio: Stdio) -> Self {
        self.inner.stdio = stdio;
        self
    }

    pub fn with_gc_threshold(mut self, threshold: usize) -> Self {
        self.inner.heap.set_gc_threshold(threshold);
        self
    }

    pub fn heap(&self) -> &Heap {
        &self.inner.heap
    }

    pub fn gc(&mut self) {
        unsafe { self.inner.full_gc() };
    }
}

impl Hebi {
    pub fn stdio(&mut self) -> &mut Stdio {
        &mut self.inner.stdio
    }

    /// Loads a module into the VM's module registry and returns a persistent root to it.
    ///
    /// If you want to load a _native_ module, use [`Self::register`] instead.
    ///
    /// NOTE: Currently, only native modules may be imported by scripts.
    pub fn load(&mut self, module: &module::Module) -> Root<ModuleProto> {
        let vm = &mut self.inner;
        let id = vm.registry.add(&mut vm.heap, module);
        vm.heap.root_id(id)
    }

    /// Registers a native module in the VM's module registry,
    /// allowing it to be imported by scripts.
    pub fn register(&mut self, module: &module::NativeModule) {
        let vm = &mut self.inner;
        vm.registry.add_native(&mut vm.heap, module);
    }

    /// Executes the main entrypoint of `module` to completion and returns its rooted result.
    ///
    /// Note that modules must go through [`Self::load`] first.
    pub fn run(&mut self, module: &Root<ModuleProto>) -> Result<ValueRoot> {
        assert_eq!(
            module.heap_id(),
            self.inner.heap.id(),
            "ModuleProto root belongs to a different Hebi VM"
        );

        let vm = &mut *self.inner;
        let entrypoint = vm.entrypoint;
        vm.push_frame(CallFrame::host(entrypoint, 0, 0));

        let main = vm.heap.get(module.id()).main();
        let value = unsafe {
            let (_sp, ip) = prepare_call(main, Reg::new_unchecked(0), vm, 0);
            dispatch_loop(vm, ip, 0)
        };

        let result = match value {
            Ok(raw) => Ok(vm.heap.root_value(raw)),
            Err(err) => {
                let err = unsafe { vm.take_error(err) };
                vm.unwind();
                Err(err)
            }
        };

        debug_assert!(vm.frames.len() == 1, "len: {}", vm.frames.len());
        debug_assert!(
            vm.frames
                .last()
                .is_some_and(|frame| frame.callee.into_host() == Some(entrypoint))
        );

        let _ = vm.frames.pop();

        result
    }

    #[cfg(feature = "async")]
    pub async fn run_async(&mut self, module: &Root<ModuleProto>) -> Result<ValueRoot> {
        stackful::stackful(|| self.run(module)).await
    }
}

#[inline]
unsafe fn dispatch_loop(vm: &mut VmState, ip: Ip, stack_base: usize) -> Result<ValueRaw, VmError> {
    #[cfg(not(feature = "tco"))]
    {
        let start_ip = ip;
        let mut sp = vm.stack_at(stack_base);
        let mut ip = ip;

        loop {
            let insn = ip.get();
            #[cfg(debug_assertions)]
            if option_env!("DEBUG_PRINT").is_some() {
                eprintln!(
                    "{} ; {}",
                    ip.offset_from_unsigned(start_ip),
                    insn.into_enum()
                );
            }

            match dispatch_match!(insn, vm, ip, sp) {
                Control::Continue(new_sp, new_ip) => {
                    sp = new_sp;
                    ip = new_ip;
                }
                // NOTE: stack may be reallocated; need to read it from `vm` again.
                Control::Stop => return Ok(*vm.stack_at(stack_base).ret()),
                Control::Error(err) => return Err(err),
            }
        }
    }

    #[cfg(feature = "tco")]
    {
        let sp = vm.stack_at(stack_base);
        let insn = ip.get();
        let op = JT.as_ptr().at(insn);
        let ctrl = op(vm, ip, insn, sp);

        if ctrl.is_error() {
            let err = ctrl.error_code();
            return Err(err);
        }

        // NOTE: stack may be reallocated; need to read it from `vm` again.
        Ok(*vm.stack_at(stack_base).ret())
    }
}

#[cfg(test)]
mod tests;
