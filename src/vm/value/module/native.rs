use hashbrown::HashMap;
use rustc_hash::FxBuildHasher;

use crate::vm::{
    gc::{Heap, Id},
    value::{Str, host_function::HostFunction},
};

pub struct NativeModuleProto {
    pub(crate) name: Id<Str>,
    pub(crate) functions: Box<[Id<HostFunction>]>,
    pub(crate) functions_by_name: HashMap<String, usize, FxBuildHasher>,
}

impl NativeModuleProto {
    pub(crate) fn get(&self, heap: &Heap, name: Id<Str>) -> Option<Id<HostFunction>> {
        // TODO: string interning
        let idx = self
            .functions_by_name
            .get(heap.get(name).as_str())
            .copied()?;
        Some(self.functions[idx])
    }
}
