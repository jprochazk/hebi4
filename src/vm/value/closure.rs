pub use crate::module::UpvalueDescriptor;
use crate::{
    module,
    vm::{
        gc::{Heap, Id, MarkQueue},
        value::{Function, ValueRaw},
    },
};

pub struct ClosureProto {
    pub(crate) func: Id<Function>,
    pub(crate) upvalues: Box<[UpvalueDescriptor]>,
}

impl ClosureProto {
    pub(crate) fn alloc(
        heap: &mut Heap,
        func: Id<Function>,
        upvalues: &[module::UpvalueDescriptor],
    ) -> Id<Self> {
        heap.alloc(Self {
            func,
            upvalues: upvalues.into(),
        })
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.func);
    }
}

pub struct Closure {
    pub(crate) func: Id<Function>,
    pub(crate) upvalues: Box<[ValueRaw]>,
}

impl Closure {
    pub(crate) fn alloc(heap: &mut Heap, proto_id: Id<ClosureProto>) -> Id<Self> {
        let proto = heap.get(proto_id);
        let func = proto.func;
        let upvalues = vec![ValueRaw::Nil; proto.upvalues.len()].into_boxed_slice();
        heap.alloc(Self { func, upvalues })
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.func);
        for &uv in self.upvalues.iter() {
            queue.mark_value(uv);
        }
    }
}
