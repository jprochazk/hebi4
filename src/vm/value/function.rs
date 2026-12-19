use std::{ptr::NonNull, sync::Arc};

use super::Str;
use crate::{
    codegen::opcodes::{Insn, Ip, Lp},
    module::FuncDebugInfo,
    vm::{
        gc::{Heap, Id, MarkQueue},
        value::{ModuleProto, ValueRaw},
    },
};

pub struct Function {
    pub(crate) name: Id<Str>,
    pub(crate) nparams: u8,
    pub(crate) nstack: u8,
    pub(crate) code: Box<[Insn]>,
    pub(crate) literals: Box<[ValueRaw]>,
    pub(crate) module: Id<ModuleProto>,
    pub(crate) dbg: Option<Arc<FuncDebugInfo>>,
}

impl Function {
    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.name);
        for &literal in self.literals.iter() {
            queue.mark_value(literal);
        }
        // almost certainly this has already been visited, but just in case:
        queue.mark_id(self.module);
    }

    #[inline]
    pub(crate) fn arity(&self) -> usize {
        self.nparams as usize
    }

    #[inline]
    pub(crate) fn stack_size(&self) -> usize {
        self.nstack as usize
    }

    #[inline]
    pub(crate) fn dbg(&self) -> Option<&FuncDebugInfo> {
        self.dbg.as_deref()
    }

    #[inline]
    pub(crate) unsafe fn code_raw(heap: &Heap, id: Id<Function>) -> Ip {
        let ptr = heap.get(id).code.as_ptr() as *mut Insn;
        Ip(NonNull::new_unchecked(ptr))
    }

    #[inline]
    pub(crate) unsafe fn literals_raw(heap: &Heap, id: Id<Function>) -> Lp {
        let ptr = heap.get(id).literals.as_ptr() as *mut ValueRaw;
        Lp(NonNull::new_unchecked(ptr))
    }
}
