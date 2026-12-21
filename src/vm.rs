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
    pub(crate) unsafe fn get(self, r: Reg) -> ValueRaw {
        unsafe { self.0.offset(r.sz()).read() }
    }

    #[inline(always)]
    pub(crate) unsafe fn set(self, r: Reg, value: ValueRaw) {
        unsafe { self.0.offset(r.sz()).write(value) }
    }

    #[inline(always)]
    pub(crate) unsafe fn get_ret(self) -> ValueRaw {
        unsafe { self.0.read() }
    }

    #[inline(always)]
    pub(crate) unsafe fn set_ret(self, value: ValueRaw) {
        unsafe { self.0.write(value) }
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
    unsafe fn _read(self, r: isize) -> ValueRaw {
        unsafe { self.0.offset(r).read() }
    }

    #[inline(always)]
    pub(crate) unsafe fn int_or_float_unchecked(self, r: impl LpIdx) -> ValueRaw {
        let v = unsafe { self._read(r.idx()) };
        debug_assert!(matches!(v, ValueRaw::Int(..) | ValueRaw::Float(..)));
        v
    }

    #[inline(always)]
    pub(crate) unsafe fn int_unchecked(self, r: impl LpIdx) -> i64 {
        match unsafe { self._read(r.idx()) } {
            ValueRaw::Int(v) => v,
            _ => unsafe { core::hint::unreachable_unchecked() },
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn float_unchecked(self, r: impl LpIdx) -> f64 {
        match unsafe { self._read(r.idx()) } {
            ValueRaw::Float(v) => v,
            _ => unsafe { core::hint::unreachable_unchecked() },
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn str_unchecked(self, r: impl LpIdx) -> Id<Str> {
        match unsafe { self._read(r.idx()) } {
            ValueRaw::Str(id) => id,
            _ => unsafe { core::hint::unreachable_unchecked() },
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn closure_unchecked(self, r: impl LpIdx) -> Id<ClosureProto> {
        match unsafe { self._read(r.idx()) } {
            ValueRaw::ClosureProto(id) => id,
            _ => unsafe { core::hint::unreachable_unchecked() },
        }
    }

    #[inline(always)]
    pub(crate) unsafe fn import_proto_unchecked(self, r: impl LpIdx) -> Id<ImportProto> {
        match unsafe { self._read(r.idx()) } {
            ValueRaw::ImportProto(id) => id,
            _ => unsafe { core::hint::unreachable_unchecked() },
        }
    }
}

#[cfg(feature = "tco")]
impl Jt {
    #[inline(always)]
    pub(crate) unsafe fn at(self, insn: Insn) -> OpaqueHandler {
        unsafe { self.0.offset(insn.tag()).read() }
    }
}

impl Ip {
    #[inline]
    unsafe fn offset_from_unsigned(self, other: Self) -> usize {
        unsafe { self.0.offset_from_unsigned(other.0) }
    }

    #[inline]
    unsafe fn offset(self, n: isize) -> Self {
        Ip(unsafe { self.0.offset(n) })
    }

    #[inline(always)]
    unsafe fn next(self) -> Self {
        Self(unsafe { self.0.offset(1) })
    }

    #[inline(always)]
    unsafe fn get(self) -> Insn {
        unsafe { self.0.read() }
    }
}

#[derive(Clone, Copy)]
#[repr(transparent)]
struct Upvalues(NonNull<ValueRaw>);

impl Upvalues {
    #[inline(always)]
    pub(crate) unsafe fn get(self, idx: Uv) -> ValueRaw {
        unsafe { self.0.offset(idx.sz()).read() }
    }

    #[inline(always)]
    pub(crate) unsafe fn set(self, idx: Uv, value: ValueRaw) {
        unsafe { self.0.offset(idx.sz()).write(value) }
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
        *unsafe { self.frames.last().unwrap_unchecked() }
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
        unsafe { self.frames.pop().unwrap_unchecked() }
    }

    #[inline]
    fn has_enough_stack_space(&self, stack_base: usize, frame_size: usize) -> bool {
        self.stack.len().saturating_sub(stack_base) >= frame_size
    }

    #[inline]
    unsafe fn stack_at(&mut self, stack_base: usize) -> Sp {
        debug_assert!(stack_base < self.stack.len());
        Sp(unsafe { NonNull::new_unchecked(self.stack.as_mut_ptr().add(stack_base)) })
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
        let module = unsafe { self.current_module() };
        self.heap.get(module).get_function(id)
    }

    #[inline]
    unsafe fn get_module_var(&self, idx: Mvar) -> ValueRaw {
        let module = unsafe { self.current_module() };
        self.heap.get(module).module_vars[idx.zx()]
    }

    #[inline]
    unsafe fn set_module_var(&mut self, idx: Mvar, value: ValueRaw) {
        let module = unsafe { self.current_module() };
        self.heap.get_mut(module).module_vars[idx.zx()] = value;
    }

    #[inline]
    unsafe fn current_module(&self) -> Id<ModuleProto> {
        debug_assert!(self.current_module.is_some());
        unsafe { self.current_module.unwrap_unchecked() }
    }

    #[inline]
    fn get_host_function(&self, id: HostId) -> Id<HostFunction> {
        self.core.functions[id.zx()]
    }

    #[inline]
    fn current_upvalues(&self) -> Upvalues {
        let ptr = self.current_upvalues;

        debug_assert!(
            ptr.0
                == NonNull::from(
                    self.heap
                        .get(
                            self.frames
                                .last()
                                .and_then(|frame| frame.callee.into_closure())
                                .expect("upvalue access always has a closure frame"),
                        )
                        .upvalues
                        .as_ref(),
                )
                .cast()
        );

        ptr
    }

    #[inline]
    fn set_current_module_for(&mut self, func: Id<Function>) {
        self.current_module = Some(self.heap.get(func).module);
    }

    #[inline]
    fn set_current_upvalues_for(&mut self, closure: Id<Closure>) {
        let upvalues = NonNull::from(self.heap.get_mut(closure).upvalues.as_mut()).cast();
        self.current_upvalues = Upvalues(upvalues);
    }

    #[inline]
    fn write_error(&mut self, error: Error) {
        self.error = Some(error);
    }

    #[inline]
    fn take_error(&mut self, err: VmError) -> Error {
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
    fn get_span(&self, ip: Ip) -> Option<Span> {
        let callee = self
            .frames
            .iter()
            .rev()
            .find_map(|frame| frame.callee.into_script_func(&self.heap))?;

        let pc = unsafe { ip.offset_from_unsigned(Function::code_raw(&self.heap, callee)) };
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
    fn get_span_for_saved_ip(&self) -> Option<Span> {
        let ip = self.saved_ip()?;
        self.get_span(ip)
    }

    #[inline]
    #[cfg_attr(debug_assertions, track_caller)]
    fn maybe_gc(&mut self) {
        if self.heap.should_gc() {
            self.full_gc();
        }
    }

    #[cold]
    #[cfg_attr(debug_assertions, track_caller)]
    fn full_gc(&mut self) {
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
                let value = unsafe { stack_ptr.add(index).read() };
                queue.mark_value(value);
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
                unsafe { stack_ptr.add(index).write(ValueRaw::Nil) };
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
    NotATableOrModule,
    InvalidTableKey,
    InvalidModuleKey,
    CannotModifyModule,
    MissingKey,
    NotIndexable,
    ArityMismatch,
    NotCallable,
    ModuleNotFound,
    ModuleItemNotFound,
    NotIterable,
    RecursionLimit,

    Host,
}

impl Error {
    fn annotate(self, vm: &VmState) -> Self {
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
    fn annotate(&self, vm: &VmState) -> Error {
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
            Self::NotATableOrModule => error_span("not a table or module", span),
            Self::InvalidTableKey => error_span("value is not a valid table key", span),
            Self::InvalidModuleKey => error_span("value is not a valid module key", span),
            Self::CannotModifyModule => error_span("cannot modify module", span),
            Self::MissingKey => error_span("missing key", span),
            Self::NotIndexable => error_span("this value cannot be indexed", span),
            Self::ArityMismatch => error_span("invalid number of arguments", span),
            Self::NotCallable => error_span("this value cannot be called", span),
            Self::ModuleNotFound => error_span("module with this name does not exist", span),
            Self::ModuleItemNotFound => error_span("module has no such item", span),
            Self::NotIterable => error_span("value is not an iterator or iterable", span),
            Self::RecursionLimit => error_span("maximum recursion depth exceeded", span),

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
        unsafe { core::mem::transmute(self.0 >> 1) }
    }
}

#[cfg(not(feature = "tco"))]
#[derive(Clone, Copy)]
#[repr(C)]
pub(crate) enum Control {
    Stop,
    Error(VmError),
    Continue(Sp, Ip, Lp),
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

/// Declare an instruction handler.
///
/// All instruction handlers must have the same ABI under `-F tco`.
#[cfg(feature = "tco")]
macro_rules! op_fn {
    ($name:ident($vm:ident, $ip:ident, $args:ident: $ty:ident, $sp:ident, $lp:ident) $body:block) => {
        unsafe extern "rust-preserve-none" fn $name(
            $vm: &mut VmState,
            $ip: Ip,
            __raw: Insn,
            $sp: Sp,
            $lp: Lp,
        ) -> Control {
            let $args = $ty::from_insn(__raw);
            $body
        }
    };
}

/// Declare an instruction handler.
///
/// All instruction handlers must have the same ABI under `-F tco`.
#[cfg(not(feature = "tco"))]
macro_rules! op_fn {
    ($name:ident($vm:ident, $ip:ident, $args:ident: $ty:ident, $sp:ident, $lp:ident) $body:block) => {
        #[inline(always)]
        unsafe fn $name($vm: &mut VmState, $ip: Ip, $args: $ty, $sp: Sp, $lp: Lp) -> Control $body
    };
}

/// Dispatch the instruction at `$ip`.
#[cfg(feature = "tco")]
macro_rules! dispatch {
    ($vm:expr, $ip:expr, $sp:expr, $lp:expr) => {{
        let ip = $ip;
        let insn = unsafe { ip.get() };
        let op = unsafe { JT.as_ptr().at(insn) };
        unsafe { become op($vm, ip, insn, $sp, $lp) }
    }};
}

/// Dispatch the instruction at `$ip`.
#[cfg(not(feature = "tco"))]
macro_rules! dispatch {
    ($vm:expr, $ip:expr, $sp:expr, $lp:expr) => {{
        let _ = $vm;
        return Control::Continue($sp, $ip, $lp);
    }};
}

/// Dispatch the instruction at `$ip + 1`.
macro_rules! dispatch_next {
    ($vm:expr, $ip:expr, $sp:expr, $lp:expr) => {
        dispatch!($vm, unsafe { $ip.next() }, $sp, $lp)
    };
}

/// Helper to dispatch branch instruction pairs.
///
/// For example:
/// ```text,ignore
/// isnil r0
/// jmp L0
/// ```
///
/// If `r0` is nil, the `jmp` instruction is skipped.
/// Otherwise, `isnil` dispatches the unconditional `jmp`.
macro_rules! dispatch_branch {
    ($vm:expr, $ip:expr, $sp:expr, $lp:expr, $cond:expr) => {
        // Keep separate dispatch sites for taken vs. fallthrough,
        // so the branch predictor can track them separately.
        if $cond {
            dispatch!($vm, unsafe { $ip.offset(2) }, $sp, $lp)
        } else {
            dispatch!($vm, unsafe { $ip.offset(1) }, $sp, $lp)
        }
    };
}

op_fn!(nop(vm, ip, args: Nop, sp, lp) {
    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(mov(vm, ip, args: Mov, sp, lp) {
    let value = unsafe { sp.get(args.src()) };
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lmvar(vm, ip, args: Lmvar, sp, lp) {
    let value = unsafe { vm.get_module_var(args.src()) };
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(smvar(vm, ip, args: Smvar, sp, lp) {
    let value = unsafe { sp.get(args.src()) };
    unsafe { vm.set_module_var(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(luv(vm, ip, args: Luv, sp, lp) {
    let value = unsafe { vm.current_upvalues().get(args.src()) };
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(suv(vm, ip, args: Suv, sp, lp) {
    let value = unsafe { sp.get(args.src()) };
    unsafe { vm.current_upvalues().set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lidx(vm, ip, args: Lidx, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let idx = unsafe { sp.get(args.idx()) };

    let value = match target {
        ValueRaw::List(list_id) => {
            let ValueRaw::Int(idx) = idx else {
                return invalid_array_index_error(ip, vm);
            };
            let Some(value) = vm.heap.get(list_id).get_raw(idx as usize) else {
                return index_out_of_bounds_error(ip, vm);
            };
            value
        }
        ValueRaw::Table(table_id) => {
            let ValueRaw::Str(key_id) = idx else {
                return invalid_table_key_error(ip, vm);
            };
            // TODO: inline caching
            let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
                return missing_key_error(ip, vm);
            };
            value
        }
        ValueRaw::NativeModuleProto(module_id) => {
            let ValueRaw::Str(key_id) = idx else {
                return invalid_module_key_error(ip, vm);
            };
            let Some(func_id) = vm.heap.get(module_id).get(vm.heap.get(key_id).as_str()) else {
                return module_item_not_found_error(ip, vm);
            };
            ValueRaw::HostFunction(func_id)
        }
        _ => return not_indexable_error(ip, vm),
    };

    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lidxn(vm, ip, args: Lidxn, sp, lp) {
    let list = unsafe { sp.get(args.target()) };
    let idx = unsafe { lp.int_unchecked(args.idx()) } as usize;

    let ValueRaw::List(list_id) = list else {
        return not_a_list_error(ip, vm);
    };

    let Some(value) = vm.heap.get(list_id).get_raw(idx) else {
        return index_out_of_bounds_error(ip, vm);
    };

    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(sidx(vm, ip, args: Sidx, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let idx = unsafe { sp.get(args.idx()) };
    let src = unsafe { sp.get(args.src()) };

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
        ValueRaw::NativeModuleProto(_) => return cannot_modify_module_error(ip, vm),
        _ => return not_indexable_error(ip, vm),
    }

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn not_indexable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotIndexable);
}

#[cold]
fn invalid_array_index_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, InvalidArrayIndex);
}

op_fn!(sidxn(vm, ip, args: Sidxn, sp, lp) {
    let list = unsafe { sp.get(args.target()) };
    let idx = unsafe { lp.int_unchecked(args.idx()) } as usize;
    let src = unsafe { sp.get(args.src()) };

    let ValueRaw::List(list_id) = list else {
        return not_a_list_error(ip, vm);
    };

    if vm.heap.get_mut(list_id).set_raw(idx, src).is_err() {
        return index_out_of_bounds_error(ip, vm);
    }

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn not_a_list_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotAList);
}

#[cold]
fn index_out_of_bounds_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, IndexOutOfBounds);
}

op_fn!(lkey(vm, ip, args: Lkey, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let key = unsafe { sp.get(args.key()) };

    let value = match target {
        ValueRaw::Table(table_id) => {
            let ValueRaw::Str(key_id) = key else {
                return invalid_table_key_error(ip, vm);
            };
            // TODO: inline caching
            let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
                return missing_key_error(ip, vm);
            };
            value
        }
        ValueRaw::NativeModuleProto(module_id) => {
            let ValueRaw::Str(key_id) = key else {
                return invalid_module_key_error(ip, vm);
            };
            let Some(func_id) = vm.heap.get(module_id).get(vm.heap.get(key_id).as_str()) else {
                return module_item_not_found_error(ip, vm);
            };
            ValueRaw::HostFunction(func_id)
        }
        _ => return not_a_table_or_module_error(ip, vm),
    };

    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lkeyc(vm, ip, args: Lkeyc, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let key_id = unsafe { lp.str_unchecked(args.key()) };

    let value = match target {
        ValueRaw::Table(table_id) => {
            // TODO: inline caching
            let Some(value) = vm.heap.get(table_id).get_raw(&vm.heap, key_id) else {
                return missing_key_error(ip, vm);
            };
            value
        }
        ValueRaw::NativeModuleProto(module_id) => {
            let Some(func_id) = vm.heap.get(module_id).get(vm.heap.get(key_id).as_str()) else {
                return module_item_not_found_error(ip, vm);
            };
            ValueRaw::HostFunction(func_id)
        }
        _ => return not_a_table_or_module_error(ip, vm),
    };

    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn missing_key_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, MissingKey);
}

#[cold]
fn not_a_table_or_module_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotATableOrModule);
}

#[cold]
fn invalid_module_key_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, InvalidModuleKey);
}

#[cold]
fn cannot_modify_module_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, CannotModifyModule);
}

op_fn!(skey(vm, ip, args: Skey, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let key = unsafe { sp.get(args.key()) };
    let src = unsafe { sp.get(args.src()) };

    let table_id = match target {
        ValueRaw::Table(table_id) => table_id,
        ValueRaw::NativeModuleProto(_) => return cannot_modify_module_error(ip, vm),
        _ => return not_a_table_error(ip, vm),
    };

    let ValueRaw::Str(key_id) = key else {
        return invalid_table_key_error(ip, vm);
    };

    // TODO: inline caching
    Table::insert_raw(&mut vm.heap, table_id, key_id, src);

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn not_a_table_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotATable);
}

#[cold]
fn invalid_table_key_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, InvalidTableKey);
}

op_fn!(skeyc(vm, ip, args: Skeyc, sp, lp) {
    let target = unsafe { sp.get(args.target()) };
    let key_id = unsafe { lp.str_unchecked(args.key()) };
    let src = unsafe { sp.get(args.src()) };

    let table_id = match target {
        ValueRaw::Table(table_id) => table_id,
        ValueRaw::NativeModuleProto(_) => return cannot_modify_module_error(ip, vm),
        _ => return not_a_table_error(ip, vm),
    };

    // TODO: inline caching
    Table::insert_raw(&mut vm.heap, table_id, key_id, src);

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lnil(vm, ip, args: Lnil, sp, lp) {
    unsafe { sp.set(args.dst(), ValueRaw::Nil) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lsmi(vm, ip, args: Lsmi, sp, lp) {
    unsafe { sp.set(args.dst(), ValueRaw::Int(args.v().get() as i64)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lint(vm, ip, args: Lint, sp, lp) {
    let value = ValueRaw::Int(unsafe { lp.int_unchecked(args.id()) });
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lnum(vm, ip, args: Lnum, sp, lp) {
    let value = ValueRaw::Float(unsafe { lp.float_unchecked(args.id()) });
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lstr(vm, ip, args: Lstr, sp, lp) {
    let value = ValueRaw::Str(unsafe { lp.str_unchecked(args.id()) });
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(ltrue(vm, ip, args: Ltrue, sp, lp) {
    unsafe { sp.set(args.dst(), ValueRaw::Bool(true)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lfalse(vm, ip, args: Lfalse, sp, lp) {
    unsafe { sp.set(args.dst(), ValueRaw::Bool(false)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lclosure(vm, ip, args: Lclosure, sp, lp) {
    vm.maybe_gc();

    let proto_id = unsafe { lp.closure_unchecked(args.id()) };
    let closure_id = Closure::alloc(&mut vm.heap, proto_id);

    let nuv = vm.heap.get(proto_id).upvalues.len();
    for index in 0..nuv {
        let desc = vm.heap.get(proto_id).upvalues[index];
        let value = match desc {
            UpvalueDescriptor::Rec => ValueRaw::Closure(closure_id),
            UpvalueDescriptor::Reg(reg) => unsafe { sp.get(reg) },
            UpvalueDescriptor::Uv(uv) => unsafe { vm.current_upvalues().get(uv) },
        };
        vm.heap.get_mut(closure_id).upvalues[index] = value;
    }

    unsafe { sp.set(args.dst(), ValueRaw::Closure(closure_id)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lfunc(vm, ip, args: Lfunc, sp, lp) {
    let func_id = unsafe { vm.get_function_in_current_module(args.id()) };

    unsafe { sp.set(args.dst(), ValueRaw::Function(func_id)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(lhost(vm, ip, args: Lhost, sp, lp) {
    let func_id = vm.get_host_function(args.id());

    unsafe { sp.set(args.dst(), ValueRaw::HostFunction(func_id)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(llist(vm, ip, args: Llist, sp, lp) {
    vm.maybe_gc();

    let len = args.cap().zx();
    let list_id = List::alloc_zeroed(&mut vm.heap, len);

    unsafe { sp.set(args.dst(), ValueRaw::List(list_id)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(ltable(vm, ip, args: Ltable, sp, lp) {
    vm.maybe_gc();

    let len = args.cap().zx();
    let table_id = Table::alloc(&mut vm.heap, len);

    unsafe { sp.set(args.dst(), ValueRaw::Table(table_id)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(jmp(vm, ip, args: Jmp, sp, lp) {
    let ip = unsafe { ip.offset(args.rel().sz()) };

    dispatch!(vm, ip, sp, lp)
});

op_fn!(forloop(vm, ip, args: Forloop, sp, lp) {
    let current = unsafe { sp.get(args.dst()) };

    let next = match current {
        ValueRaw::Int(v) => ValueRaw::Int(v.wrapping_add(1)),
        ValueRaw::Float(v) => ValueRaw::Float(v + 1.0),
        _ => {
            vm_exit!(vm, ip, ArithTypeError);
        }
    };
    unsafe { sp.set(args.dst(), next) };

    let ip = unsafe { ip.offset(args.rel().sz()) };
    dispatch!(vm, ip, sp, lp)
});

op_fn!(isnil(vm, ip, args: Isnil, sp, lp) {
    // isnil v
    // jmp offset

    let v = unsafe { sp.get(args.v()) };
    dispatch_branch!(vm, ip, sp, lp, matches!(v, ValueRaw::Nil))
});

op_fn!(isnotnil(vm, ip, args: Isnotnil, sp, lp) {
    // isnotnil v
    // jmp offset

    let v = unsafe { sp.get(args.v()) };
    dispatch_branch!(vm, ip, sp, lp, !matches!(v, ValueRaw::Nil))
});

op_fn!(istrue(vm, ip, args: Istrue, sp, lp) {
    // istrue v
    // jmp offset

    let v = unsafe { sp.get(args.v()) };
    dispatch_branch!(vm, ip, sp, lp, v.coerce_bool())
});

op_fn!(isfalse(vm, ip, args: Isfalse, sp, lp) {
    // isfalse v
    // jmp offset

    let v = unsafe { sp.get(args.v()) };
    dispatch_branch!(vm, ip, sp, lp, !v.coerce_bool())
});

op_fn!(iseqs(vm, ip, args: Iseqs, sp, lp) {
    // iseqs v
    // jmp offset

    // TODO: string interning
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs_id = unsafe { lp.str_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Str(lhs_id) => vm.heap.get(lhs_id).as_str() == vm.heap.get(rhs_id).as_str(),
        _ => false,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(isnes(vm, ip, args: Isnes, sp, lp) {
    // isnes v
    // jmp offset

    // TODO: string interning
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs_id = unsafe { lp.str_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Str(lhs_id) => vm.heap.get(lhs_id).as_str() != vm.heap.get(rhs_id).as_str(),
        _ => true,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(iseqi(vm, ip, args: Iseqi, sp, lp) {
    // iseqi v
    // jmp offset

    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Int(v) => v == rhs,
        ValueRaw::Float(v) => v == (rhs as f64),
        _ => false,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(isnei(vm, ip, args: Isnei, sp, lp) {
    // isnei v
    // jmp offset

    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Int(v) => v != rhs,
        ValueRaw::Float(v) => v != (rhs as f64),
        _ => true,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(iseqf(vm, ip, args: Iseqf, sp, lp) {
    // iseqf v
    // jmp offset

    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.float_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Int(v) => (v as f64) == rhs,
        ValueRaw::Float(v) => v == rhs,
        _ => false,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(isnef(vm, ip, args: Isnef, sp, lp) {
    // isnef v
    // jmp offset

    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.float_unchecked(args.rhs()) };

    let cond = match lhs {
        ValueRaw::Int(v) => (v as f64) != rhs,
        ValueRaw::Float(v) => v != rhs,
        _ => true,
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

pub(crate) const MAX_TRAVERSAL_DEPTH: usize = 64;

#[inline]
pub(crate) fn values_eq(heap: &Heap, lhs: ValueRaw, rhs: ValueRaw) -> Option<bool> {
    values_eq_depth(heap, lhs, rhs, 0)
}

#[inline]
fn values_eq_depth(heap: &Heap, lhs: ValueRaw, rhs: ValueRaw, depth: usize) -> Option<bool> {
    use ValueRaw::*;
    match (lhs, rhs) {
        (Nil, Nil) => Some(true),
        (Bool(lhs), Bool(rhs)) => Some(lhs == rhs),
        (Int(lhs), Int(rhs)) => Some(lhs == rhs),
        (Float(lhs), Float(rhs)) => Some(lhs == rhs),
        (Float(lhs), Int(rhs)) => Some(lhs == (rhs as f64)),
        (Int(lhs), Float(rhs)) => Some((lhs as f64) == rhs),
        (Str(lhs), Str(rhs)) => Some(heap.get(lhs).as_str() == heap.get(rhs).as_str()),
        (List(lhs), List(rhs)) => values_eq_list(heap, lhs, rhs, depth),
        (Table(lhs), Table(rhs)) => values_eq_table(heap, lhs, rhs, depth),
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

#[cold]
fn recursion_limit_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, RecursionLimit);
}

macro_rules! try_compare {
    ($lhs:ident, $rhs:ident, $vm:ident, $ip:ident, $op:tt) => {{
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
            _ => vm_exit!($vm, $ip, CmpTypeError),
        }
    }};
}

op_fn!(islt(vm, ip, args: Islt, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    dispatch_branch!(vm, ip, sp, lp, try_compare!(lhs, rhs, vm, ip, <))
});

op_fn!(isle(vm, ip, args: Isle, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    dispatch_branch!(vm, ip, sp, lp, try_compare!(lhs, rhs, vm, ip, <=))
});

op_fn!(isgt(vm, ip, args: Isgt, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    dispatch_branch!(vm, ip, sp, lp, try_compare!(lhs, rhs, vm, ip, >))
});

op_fn!(isge(vm, ip, args: Isge, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    dispatch_branch!(vm, ip, sp, lp, try_compare!(lhs, rhs, vm, ip, >=))
});

op_fn!(iseq(vm, ip, args: Iseq, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let Some(cond) = values_eq(&vm.heap, lhs, rhs) else {
        return recursion_limit_error(ip, vm);
    };
    dispatch_branch!(vm, ip, sp, lp, cond)
});

op_fn!(isne(vm, ip, args: Isne, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let Some(cond) = values_eq(&vm.heap, lhs, rhs) else {
        return recursion_limit_error(ip, vm);
    };
    dispatch_branch!(vm, ip, sp, lp, !cond)
});

op_fn!(isltv(vm, ip, args: Isltv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_compare!(lhs, rhs, vm, ip, <);
    unsafe { sp.set(args.dst(), ValueRaw::Bool(result)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(islev(vm, ip, args: Islev, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_compare!(lhs, rhs, vm, ip, <=);
    unsafe { sp.set(args.dst(), ValueRaw::Bool(result)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(isgtv(vm, ip, args: Isgtv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_compare!(lhs, rhs, vm, ip, >);
    unsafe { sp.set(args.dst(), ValueRaw::Bool(result)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(isgev(vm, ip, args: Isgev, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_compare!(lhs, rhs, vm, ip, >=);
    unsafe { sp.set(args.dst(), ValueRaw::Bool(result)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(iseqv(vm, ip, args: Iseqv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let Some(result) = values_eq(&vm.heap, lhs, rhs) else {
        return recursion_limit_error(ip, vm);
    };
    unsafe { sp.set(args.dst(), ValueRaw::Bool(result)) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(isnev(vm, ip, args: Isnev, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let Some(result) = values_eq(&vm.heap, lhs, rhs) else {
        return recursion_limit_error(ip, vm);
    };
    unsafe { sp.set(args.dst(), ValueRaw::Bool(!result)) };

    dispatch_next!(vm, ip, sp, lp)
});

macro_rules! try_arith_eval {
    ($lhs:ident, $rhs:ident, $vm:ident, $ip:ident, $int_op:ident, $float_op:tt) => {{
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => Int(lhs.$int_op(rhs)),
            (Float(lhs), Float(rhs)) => Float(lhs $float_op rhs),
            (Float(lhs), Int(rhs)) => Float(lhs $float_op (rhs as f64)),
            (Int(lhs), Float(rhs)) => Float((lhs as f64) $float_op rhs),
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    }};
}

op_fn!(addvv(vm, ip, args: Addvv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_add, +);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(addvn(vm, ip, args: Addvn, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_or_float_unchecked(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_add, +);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(addnv(vm, ip, args: Addnv, sp, lp) {
    let lhs = unsafe { lp.int_or_float_unchecked(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_add, +);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(subvv(vm, ip, args: Subvv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_sub, -);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(subvn(vm, ip, args: Subvn, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_or_float_unchecked(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_sub, -);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(subnv(vm, ip, args: Subnv, sp, lp) {
    let lhs = unsafe { lp.int_or_float_unchecked(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_sub, -);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(mulvv(vm, ip, args: Mulvv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_mul, *);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(mulvn(vm, ip, args: Mulvn, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_or_float_unchecked(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_mul, *);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(mulnv(vm, ip, args: Mulnv, sp, lp) {
    let lhs = unsafe { lp.int_or_float_unchecked(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_arith_eval!(lhs, rhs, vm, ip, wrapping_mul, *);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

macro_rules! try_div_eval {
    ($lhs:ident, $rhs:ident, $vm:ident, $ip:ident) => {{
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => {
                if rhs == 0 {
                    vm_exit!($vm, $ip, DivisionByZero)
                }
                Int(lhs.wrapping_div(rhs))
            }

            // float div by zero = inf
            (Float(lhs), Float(rhs)) => Float(lhs / rhs),
            (Float(lhs), Int(rhs)) => Float(lhs / (rhs as f64)),
            (Int(lhs), Float(rhs)) => Float((lhs as f64) / rhs),
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    }};
}

op_fn!(divvv(vm, ip, args: Divvv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_div_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(divvn(vm, ip, args: Divvn, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_or_float_unchecked(args.rhs()) };

    let result = try_div_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(divnv(vm, ip, args: Divnv, sp, lp) {
    let lhs = unsafe { lp.int_or_float_unchecked(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_div_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

macro_rules! try_rem_eval {
    ($lhs:ident, $rhs:ident, $vm:ident, $ip:ident) => {{
        use ValueRaw::*;
        match ($lhs, $rhs) {
            (Int(lhs), Int(rhs)) => {
                if rhs == 0 {
                    vm_exit!($vm, $ip, DivisionByZero)
                }
                Int(lhs.wrapping_rem(rhs))
            }

            // float div by zero = inf
            (Float(lhs), Float(rhs)) => Float(lhs % rhs),
            (Float(lhs), Int(rhs)) => Float(lhs % (rhs as f64)),
            (Int(lhs), Float(rhs)) => Float((lhs as f64) % rhs),
            _ => {
                vm_exit!($vm, $ip, ArithTypeError);
            }
        }
    }};
}

op_fn!(remvv(vm, ip, args: Remvv, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_rem_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(remvn(vm, ip, args: Remvn, sp, lp) {
    let lhs = unsafe { sp.get(args.lhs()) };
    let rhs = unsafe { lp.int_or_float_unchecked(args.rhs()) };

    let result = try_rem_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(remnv(vm, ip, args: Remnv, sp, lp) {
    let lhs = unsafe { lp.int_or_float_unchecked(args.lhs()) };
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = try_rem_eval!(lhs, rhs, vm, ip);
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(unm(vm, ip, args: Unm, sp, lp) {
    let rhs = unsafe { sp.get(args.rhs()) };

    let result = match rhs {
        ValueRaw::Int(rhs) => ValueRaw::Int(rhs.wrapping_neg()),
        ValueRaw::Float(rhs) => ValueRaw::Float(-rhs),
        _ => {
            vm_exit!(vm, ip, ArithTypeError);
        }
    };
    unsafe { sp.set(args.dst(), result) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(not(vm, ip, args: Not, sp, lp) {
    let rhs = unsafe { sp.get(args.rhs()) };

    unsafe { sp.set(args.dst(), ValueRaw::Bool(!rhs.coerce_bool())) };

    dispatch_next!(vm, ip, sp, lp)
});

op_fn!(call(vm, ip, args: Call, sp, lp) {
    let ret = args.dst();
    let callee = unsafe { sp.get(args.callee()) };
    let nargs = args.args().get();

    let current_function = unsafe {
        vm.current_frame()
            .callee
            .into_script_func(&vm.heap)
            .unwrap_unchecked()
    };
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + unsafe { ip.offset_from_unsigned(current_function_start) } as u32;

    match callee {
        ValueRaw::Function(func_id) => {
            if vm.heap.get(func_id).nparams != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let (sp, ip, lp) = unsafe { prepare_call(func_id, ret, vm, return_addr) };
            dispatch!(vm, ip, sp, lp)
        }
        ValueRaw::Closure(closure_id) => {
            let func_id = vm.heap.get(closure_id).func;
            if vm.heap.get(func_id).nparams != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let (sp, ip, lp) = unsafe { prepare_closure_call(closure_id, ret, vm, return_addr) };
            dispatch!(vm, ip, sp, lp)
        }
        ValueRaw::HostFunction(host_id) => {
            if vm.heap.get(host_id).arity != nargs {
                return arity_mismatch_error(ip, vm);
            }

            let Ok((sp, ip, lp)) = (unsafe { do_host_call(vm, host_id, ret, nargs, return_addr) })
            else {
                vm_exit!(vm, ip, Host);
            };

            dispatch!(vm, ip, sp, lp)
        }
        _ => not_callable_error(ip, vm),
    }
});

#[cold]
fn arity_mismatch_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ArityMismatch)
}

#[cold]
fn not_callable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotCallable)
}

op_fn!(fastcall(vm, ip, args: Fastcall, sp, lp) {
    let ret = args.dst();
    let callee = unsafe { vm.get_function_in_current_module(args.id()) };

    // SAFETY: We're in the middle of executing bytecode, so current call frame is guaranteed
    // to have a script callee.
    let current_function = unsafe {
        vm.current_frame()
            .callee
            .into_script_func(&vm.heap)
            .unwrap_unchecked()
    };
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + unsafe { ip.offset_from_unsigned(current_function_start) } as u32;

    let (sp, ip, lp) = unsafe { prepare_call(callee, ret, vm, return_addr) };

    dispatch!(vm, ip, sp, lp)
});

op_fn!(hostcall(vm, ip, args: Hostcall, sp, lp) {
    let ret = args.dst();
    let callee = vm.get_host_function(args.id());

    let nargs = vm.heap.get(callee).arity;

    // SAFETY: We're in the middle of executing bytecode, so current call frame is guaranteed
    // to have a script callee.
    let current_function = unsafe {
        vm.current_frame()
            .callee
            .into_script_func(&vm.heap)
            .unwrap_unchecked()
    };
    let current_function_start = Function::code_raw(&vm.heap, current_function);
    // Return addr points to the next instruction after the call instruction.
    let return_addr = 1 + unsafe { ip.offset_from_unsigned(current_function_start) } as u32;

    let Ok((sp, ip, lp)) = (unsafe { do_host_call(vm, callee, ret, nargs, return_addr) }) else {
        vm_exit!(vm, ip, Host);
    };

    dispatch!(vm, ip, sp, lp)
});

op_fn!(import(vm, ip, args: Import, sp, lp) {
    let info_id = unsafe { lp.import_proto_unchecked(args.id()) };
    let spec = vm.heap.get(info_id).spec;
    let Some(module_id) = vm.registry.get(&vm.heap, spec) else {
        return module_not_found_error(ip, vm);
    };

    let binding_count = match &vm.heap.get(info_id).bindings {
        ImportBindings::Bare(ImportBinding::Reg(dst)) => {
            // load the whole module object
            let dst = *dst;
            unsafe { sp.set(dst, ValueRaw::NativeModuleProto(module_id)) };
            dispatch_next!(vm, ip, sp, lp);
        }
        ImportBindings::Bare(ImportBinding::Mvar(dst)) => {
            let dst = *dst;
            unsafe { vm.set_module_var(dst, ValueRaw::NativeModuleProto(module_id)) };
            dispatch_next!(vm, ip, sp, lp);
        }
        ImportBindings::Named(items) => items.len(),
    };

    // load parts of the module
    for index in 0..binding_count {
        let ImportBindings::Named(items) = &vm.heap.get(info_id).bindings else {
            unreachable!("bare import returned above");
        };
        let (key, dst) = items[index];
        let Some(item_id) = vm.heap.get(module_id).get(vm.heap.get(key).as_str()) else {
            return module_item_not_found_error(ip, vm);
        };
        match dst {
            ImportBinding::Reg(dst) => unsafe { sp.set(dst, ValueRaw::HostFunction(item_id)) },
            ImportBinding::Mvar(dst) => {
                unsafe { vm.set_module_var(dst, ValueRaw::HostFunction(item_id)) };
            }
        }
    }

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn module_not_found_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ModuleNotFound);
}

#[cold]
fn module_item_not_found_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, ModuleItemNotFound);
}

op_fn!(iter(vm, ip, args: Iter, sp, lp) {
    let target = unsafe { sp.get(args.target()) };

    let value = match target {
        ValueRaw::List(list_id) => {
            let iterator = make_list_iter_raw(&mut vm.heap, list_id);
            ValueRaw::HostFunction(iterator)
        }
        ValueRaw::Function(func_id) => {
            if vm.heap.get(func_id).arity() != 0 {
                return not_iterable_error(ip, vm);
            }
            ValueRaw::Function(func_id)
        }
        ValueRaw::Closure(closure_id) => {
            let func_id = vm.heap.get(closure_id).func;
            if vm.heap.get(func_id).arity() != 0 {
                return not_iterable_error(ip, vm);
            }
            ValueRaw::Closure(closure_id)
        }
        ValueRaw::HostFunction(host_id) => {
            if vm.heap.get(host_id).arity != 0 {
                return not_iterable_error(ip, vm);
            }
            ValueRaw::HostFunction(host_id)
        }
        _ => return not_iterable_error(ip, vm),
    };
    unsafe { sp.set(args.dst(), value) };

    dispatch_next!(vm, ip, sp, lp)
});

#[cold]
fn not_iterable_error(ip: Ip, vm: &mut VmState) -> Control {
    vm_exit!(vm, ip, NotIterable);
}

op_fn!(ret(vm, ip, args: Ret, sp, lp) {
    let (sp, ip, lp) = match unsafe { return_from_call(vm) } {
        Some(v) => v,
        None => return Control::stop(),
    };

    dispatch!(vm, ip, sp, lp)
});

op_fn!(retv(vm, ip, args: Retv, sp, lp) {
    let value = unsafe { sp.get(args.src()) };
    unsafe { sp.set_ret(value) };

    let (sp, ip, lp) = match unsafe { return_from_call(vm) } {
        Some(v) => v,
        None => return Control::stop(),
    };

    dispatch!(vm, ip, sp, lp)
});

op_fn!(stop(vm, ip, args: Stop, sp, lp) {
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
) -> (Sp, Ip, Lp) {
    // See doc comment.
    let stack_base = unsafe { vm.current_frame() }.stack_base + (ret.get() as u32);
    let frame_size = vm.heap.get(callee).stack_size();

    let sp: Sp = unsafe { maybe_grow_stack(vm, stack_base as usize, frame_size) };
    let ip: Ip = Function::code_raw(&vm.heap, callee);
    let lp: Lp = Function::literals_raw(&vm.heap, callee);
    vm.set_current_module_for(callee);
    vm.push_frame(CallFrame::script(callee, stack_base, return_addr));

    (sp, ip, lp)
}

/// Exactly like `prepare_call`, but also sets upvalue ptr and pushes a closure frame.
#[inline(always)]
unsafe fn prepare_closure_call(
    callee: Id<Closure>,
    ret: Reg,
    vm: &mut VmState,
    return_addr: u32,
) -> (Sp, Ip, Lp) {
    let stack_base = unsafe { vm.current_frame() }.stack_base + (ret.get() as u32);
    let func_id = vm.heap.get(callee).func;
    let frame_size = vm.heap.get(func_id).stack_size();

    let sp: Sp = unsafe { maybe_grow_stack(vm, stack_base as usize, frame_size) };
    let ip: Ip = Function::code_raw(&vm.heap, func_id);
    let lp: Lp = Function::literals_raw(&vm.heap, func_id);
    vm.set_current_upvalues_for(callee);
    vm.set_current_module_for(func_id);
    vm.push_frame(CallFrame::closure(callee, stack_base, return_addr));

    (sp, ip, lp)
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
) -> Result<(Sp, Ip, Lp), ()> {
    let stack_base = unsafe { vm.current_frame() }.stack_base + (ret.get() as u32);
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
                unsafe { vm.current_frame() }
                    .callee
                    .into_host()
                    .is_some_and(|id| id == callee)
            );

            let (sp, ip, lp) = unsafe { return_from_call(vm).unwrap_unchecked() };
            unsafe { sp.set(ret, value) };

            // we should be returning to _something_:
            debug_assert!(!vm.frames.is_empty());
            // that something should be a script function:
            debug_assert!(unsafe { vm.current_frame() }.callee.is_script());

            Ok((sp, ip, lp))
        }
        Err(()) => {
            debug_assert!(
                unsafe { vm.current_frame() }
                    .callee
                    .into_host()
                    .is_some_and(|id| id == callee)
            );

            unsafe { vm.pop_frame_unchecked() };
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

    unsafe { vm.stack_at(stack_base) }
}

#[cold]
fn grow_stack(vm: &mut VmState, stack_base: usize, frame_size: usize) {
    // NOTE: We allocate more than we need here, capacity doubles each time anyway.
    vm.grow_stack(stack_base, frame_size);
}

#[inline(always)]
unsafe fn return_from_call(vm: &mut VmState) -> Option<(Sp, Ip, Lp)> {
    // Only called from `ret`, meaning we are guaranteed to have
    // at least the one call frame which is currently being executed.

    let returning_from = unsafe { vm.pop_frame_unchecked() };
    let returning_to = unsafe { vm.current_frame() };

    let callee = returning_to.callee;
    let Some(func_id) = callee.into_script_func(&vm.heap) else {
        // Yield to host
        return None;
    };

    let stack_base = returning_to.stack_base as usize;
    let return_addr = returning_from.return_addr as usize;

    let sp: Sp = unsafe { vm.stack_at(stack_base) };
    let ip: Ip = unsafe { Function::code_raw(&vm.heap, func_id).offset(return_addr as isize) };
    let lp: Lp = Function::literals_raw(&vm.heap, func_id);
    vm.set_current_module_for(func_id);
    if let Some(closure_id) = callee.into_closure() {
        vm.set_current_upvalues_for(closure_id);
    }

    Some((sp, ip, lp))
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

    current_upvalues: Upvalues,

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
                current_upvalues: Upvalues(NonNull::dangling()),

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
        self.inner.full_gc();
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
            let (_sp, ip, lp) = prepare_call(main, Reg::new_unchecked(0), vm, 0);
            dispatch_loop(vm, ip, lp, 0)
        };

        let result = match value {
            Ok(raw) => Ok(vm.heap.root_value(raw)),
            Err(err) => {
                let err = vm.take_error(err);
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
unsafe fn dispatch_loop(
    vm: &mut VmState,
    ip: Ip,
    lp: Lp,
    stack_base: usize,
) -> Result<ValueRaw, VmError> {
    #[cfg(not(feature = "tco"))]
    {
        let start_ip = ip;
        let mut sp = unsafe { vm.stack_at(stack_base) };
        let mut ip = ip;
        let mut lp = lp;

        loop {
            let insn = unsafe { ip.get() };
            #[cfg(debug_assertions)]
            if option_env!("DEBUG_PRINT").is_some() {
                eprintln!(
                    "{} ; {}",
                    unsafe { ip.offset_from_unsigned(start_ip) },
                    insn.into_enum()
                );
            }

            match unsafe { dispatch_match!(insn, vm, ip, sp, lp) } {
                Control::Continue(new_sp, new_ip, new_lp) => {
                    sp = new_sp;
                    ip = new_ip;
                    lp = new_lp;
                }
                // NOTE: stack may be reallocated; need to read it from `vm` again.
                Control::Stop => return Ok(unsafe { vm.stack_at(stack_base).get_ret() }),
                Control::Error(err) => return Err(err),
            }
        }
    }

    #[cfg(feature = "tco")]
    {
        let sp = unsafe { vm.stack_at(stack_base) };
        let (insn, op) = unsafe {
            let insn = ip.get();
            (insn, JT.as_ptr().at(insn))
        };
        let ctrl = unsafe { op(vm, ip, insn, sp, lp) };

        if ctrl.is_error() {
            let err = unsafe { ctrl.error_code() };
            return Err(err);
        }

        // NOTE: stack may be reallocated; need to read it from `vm` again.
        Ok(unsafe { vm.stack_at(stack_base).get_ret() })
    }
}

#[cfg(test)]
mod tests;
