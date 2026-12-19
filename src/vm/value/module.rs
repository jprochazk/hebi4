mod native;

use hashbrown::HashMap;
use rustc_hash::FxBuildHasher;

pub(crate) use self::native::NativeModuleProto;
use super::{Function, ValueRaw};
use crate::{
    codegen::opcodes::FnId,
    module::{FuncInfo, ImportBinding, Literal, Module, NativeModule},
    vm::{
        gc::{Heap, Id, MarkQueue},
        value::{Str, closure::ClosureProto, host_function::HostFunction},
    },
};

pub struct ModuleProto {
    pub(crate) name: Id<Str>,
    pub(crate) main: FnId,
    pub(crate) functions: Box<[Id<Function>]>,
    pub(crate) module_vars: Box<[ValueRaw]>,
}

impl ModuleProto {
    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.name);
        for &func_id in self.functions.iter() {
            queue.mark_id(func_id);
        }
        for &var in self.module_vars.iter() {
            queue.mark_value(var);
        }
    }

    #[inline]
    pub(crate) fn get_function(&self, id: FnId) -> Id<Function> {
        self.functions[id.zx()]
    }

    #[inline]
    pub(crate) fn main(&self) -> Id<Function> {
        self.functions[self.main.zx()]
    }
}

#[derive(Default)]
pub(crate) struct ModuleRegistry {
    modules: HashMap<String, Id<ModuleProto>, FxBuildHasher>,
    native_modules: HashMap<String, Id<NativeModuleProto>, FxBuildHasher>,
}

impl ModuleRegistry {
    pub(crate) fn new() -> Self {
        Self::default()
    }

    pub(crate) fn add(&mut self, heap: &mut Heap, module: &Module) -> Id<ModuleProto> {
        let name = module.name().to_owned();
        let id = canonicalize(heap, module);
        self.modules.insert(name, id);
        id
    }

    pub(crate) fn add_native(&mut self, heap: &mut Heap, module: &NativeModule) {
        let name = module.name().to_owned();
        let name_id = Str::alloc(heap, name.as_str());

        let mut functions = Vec::with_capacity(module.num_functions());
        let mut functions_by_name = HashMap::default();

        for (index, (func_name, orig_func)) in module.functions().enumerate() {
            let func_name_id = Str::alloc(heap, func_name);
            let func_id = HostFunction::alloc(
                heap,
                func_name_id,
                orig_func.arity(),
                orig_func.callback().clone(),
            );
            functions.push(func_id);
            functions_by_name.insert(orig_func.name().to_owned(), index);
        }

        let proto_id = heap.alloc(NativeModuleProto {
            name: name_id,
            functions: functions.into_boxed_slice(),
            functions_by_name,
        });
        self.native_modules.insert(name, proto_id);
    }

    pub(crate) fn get(&self, heap: &Heap, spec: Id<Str>) -> Option<Id<NativeModuleProto>> {
        // TODO: string interning
        self.native_modules.get(heap.get(spec).as_str()).copied()
    }

    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        for &module_id in self.modules.values() {
            queue.mark_id(module_id);
        }
        for &native_id in self.native_modules.values() {
            queue.mark_id(native_id);
        }
    }
}

pub struct ImportProto {
    pub(crate) spec: Id<Str>,
    pub(crate) bindings: ImportBindings,
}

impl ImportProto {
    pub(crate) fn alloc(heap: &mut Heap, spec: Id<Str>, bindings: ImportBindings) -> Id<Self> {
        heap.alloc(Self { spec, bindings })
    }

    #[inline]
    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        queue.mark_id(self.spec);
        if let ImportBindings::Named(items) = &self.bindings {
            for &(key, _) in items.iter() {
                queue.mark_id(key);
            }
        }
    }
}

pub enum ImportBindings {
    Bare(ImportBinding),
    Named(Box<[(Id<Str>, ImportBinding)]>),
}

fn canonicalize(heap: &mut Heap, info: &Module) -> Id<ModuleProto> {
    let name = Str::alloc(heap, info.name());
    let module_vars = vec![ValueRaw::Nil; info.module_vars()].into_boxed_slice();
    let main = info.main();

    let module_id = heap.alloc(ModuleProto {
        name,
        main,
        functions: Box::new([]),
        module_vars,
    });

    let mut functions = Vec::with_capacity(info.functions().len());
    for func_info in info.functions() {
        functions.push(canonicalize_function(heap, func_info, module_id));
    }
    for (index, func_info) in info.functions().iter().enumerate() {
        let literals = canonicalize_literals(heap, &functions, func_info.literals());
        heap.get_mut(functions[index]).literals = literals;
    }

    heap.get_mut(module_id).functions = functions.into_boxed_slice();
    module_id
}

fn canonicalize_function(
    heap: &mut Heap,
    function: &FuncInfo,
    module: Id<ModuleProto>,
) -> Id<Function> {
    let name = Str::alloc(heap, function.name());
    heap.alloc(Function {
        name,
        nparams: function.arity(),
        nstack: function.stack_size(),
        code: function.code().into(),
        literals: Box::new([]),
        module,
        dbg: function.dbg().cloned(),
    })
}

fn canonicalize_literals(
    heap: &mut Heap,
    functions: &[Id<Function>],
    literals: &[Literal],
) -> Box<[ValueRaw]> {
    let mut out = Vec::with_capacity(literals.len());
    for literal in literals {
        let value = match literal {
            Literal::Nil => ValueRaw::Nil,
            Literal::Bool(val) => ValueRaw::Bool(*val),
            Literal::Int(val) => ValueRaw::Int(*val),
            Literal::Float(val) => ValueRaw::Float(*val),
            Literal::String(val) => ValueRaw::Str(Str::alloc(heap, val.as_str())),
            Literal::ClosureInfo(info) => ValueRaw::ClosureProto(ClosureProto::alloc(
                heap,
                functions[info.func.zx()],
                &info.upvalues,
            )),
            Literal::ImportInfo(info) => match info {
                crate::module::ImportInfo::Bare { spec, dst } => {
                    let spec_id = Str::alloc(heap, spec);
                    let bindings = ImportBindings::Bare(*dst);
                    ValueRaw::ImportProto(ImportProto::alloc(heap, spec_id, bindings))
                }
                crate::module::ImportInfo::Named { spec, bindings } => {
                    let spec_id = Str::alloc(heap, spec);
                    let items: Vec<_> = bindings
                        .iter()
                        .map(|(key, dst)| (Str::alloc(heap, key), *dst))
                        .collect();
                    let bindings = ImportBindings::Named(items.into_boxed_slice());
                    ValueRaw::ImportProto(ImportProto::alloc(heap, spec_id, bindings))
                }
            },
        };
        out.push(value);
    }
    out.into_boxed_slice()
}
