use hashbrown::HashMap;
use rustc_hash::FxBuildHasher;

use crate::vm::{
    gc::{Id, MarkQueue},
    value::{Str, host_function::HostFunction},
};

pub struct NativeModuleProto {
    pub(crate) name: Id<Str>,
    pub(crate) functions: Box<[Id<HostFunction>]>,
    pub(crate) functions_by_name: HashMap<String, usize, FxBuildHasher>,
}

impl NativeModuleProto {
    pub(crate) fn get(&self, name: &str) -> Option<Id<HostFunction>> {
        // TODO: string interning
        let idx = self.functions_by_name.get(name).copied()?;
        Some(self.functions[idx])
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.name);
        for &func_id in self.functions.iter() {
            queue.mark_id(func_id);
        }
    }
}
