use std::{rc::Rc, sync::LazyLock};

use hashbrown::HashMap;
use rustc_hash::FxBuildHasher;

use crate::{
    codegen::opcodes::HostId,
    value::host_function::HostFunctionCallbackRaw,
    vm::{
        gc::{Heap, Id, MarkQueue},
        value::{host_function::HostFunction, string::Str},
    },
};

#[derive(Clone, Copy)]
struct CoreLibData {
    functions: &'static LazyLock<Box<[CoreFunction]>>,
    by_name: &'static LazyLock<HashMap<&'static str, HostId, FxBuildHasher>>,
}

macro_rules! _optional_name {
    ($module:ident :: $name:ident as $_as:literal) => {
        $_as
    };
    ($module:ident :: $name:ident) => {
        stringify!($name)
    };
}

macro_rules! functions {
    ($($module:ident :: $name:ident $(as $_as:literal)?),* $(,)?) => {{
        static FUNCTIONS: LazyLock<Box<[CoreFunction]>> = LazyLock::new(|| {
            [$(
                CoreFunction {
                    name: _optional_name!($module :: $name $(as $_as)?),
                    arity: $crate::module::native::arity_of(&$crate::core::$module::$name),
                    f: {
                        fn $name(
                            cx: &mut $crate::value::host_function::Context<'_>,
                        ) -> $crate::error::Result<$crate::value::ValueRaw, ()> {
                            let func = $module::$name;
                            match $crate::module::native::NativeFunctionCallback::call(&func, cx) {
                                Ok(value) => Ok(value),
                                Err(err) => {
                                    cx.__write_error(err);
                                    Err(())
                                }
                            }
                        }

                        $name
                    },
                },
            )*].into_iter().collect()
        });

        static BY_NAME: LazyLock<HashMap<&'static str, HostId, FxBuildHasher>> = LazyLock::new(|| {
            let mut map = HashMap::default();

            let mut id = 0u16;
            $(
                map.insert(
                    _optional_name!($module :: $name $(as $_as)?),
                    unsafe { HostId::new_unchecked(id) },
                );
                id += 1;
            )*

            let _ = id;

            map
        });

        CoreLibData {
            functions: &FUNCTIONS,
            by_name: &BY_NAME
        }
    }};
}

pub struct CoreLib {
    functions: &'static [CoreFunction],
    by_name: &'static HashMap<&'static str, HostId, FxBuildHasher>,
}

impl CoreLib {
    pub fn get() -> Self {
        CoreLib {
            functions: &CORE_LIB.functions,
            by_name: &CORE_LIB.by_name,
        }
    }

    pub fn find(&self, name: &str) -> Option<(HostId, &'static CoreFunction)> {
        let id = self.by_name.get(name).copied()?;
        Some((id, &self.functions[id.zx()]))
    }

    pub fn entry(&self, id: HostId) -> &'static CoreFunction {
        &self.functions[id.zx()]
    }

    #[inline]
    pub fn callback_for(&self, id: HostId) -> HostFunctionCallbackRaw {
        self.functions[id.zx()].f
    }
}

pub struct CoreFunction {
    pub name: &'static str,
    pub arity: u8,
    f: HostFunctionCallbackRaw,
}

pub(crate) struct RuntimeCoreLib {
    pub functions: Box<[Id<HostFunction>]>,
}

impl RuntimeCoreLib {
    pub(crate) fn init(heap: &mut Heap) -> Self {
        #[cfg(debug_assertions)]
        if option_env!("NO_CORE").is_some() {
            return Self {
                functions: Box::new([]),
            };
        }

        let functions = CoreLib::get()
            .functions
            .iter()
            .map(|function| {
                // TODO: string interning
                let name = Str::alloc(heap, function.name);
                HostFunction::alloc(heap, name, function.arity, Rc::new(function.f))
            })
            .collect();

        Self { functions }
    }

    pub(crate) fn trace(&self, queue: &mut MarkQueue<'_>) {
        for &func_id in &self.functions {
            queue.mark_id(func_id);
        }
    }
}

pub(crate) mod convert;
pub(crate) mod fmt;
pub(crate) mod list;
pub(crate) mod math;
pub(crate) mod panic;
pub(crate) mod str;

static CORE_LIB: CoreLibData = functions! {
    fmt::print,
    fmt::printf,
    fmt::format,
    list::map,
    list::append,
    list::list_len,
    list::list_iter,
    math::powi,
    math::powf,
    convert::to_str,
    convert::to_int,
    convert::to_float,
    convert::parse_int,
    convert::parse_float,
    convert::to_digit,
    convert::type_name,
    panic::panic,
    panic::assert,
    panic::assert_eq,
    panic::r#try as "try",
    str::strip_prefix,
    str::starts_with,
    str::split_at,
    str::substr,
    str::split,
    str::lines,
    str::str_len,
    str::trim,
    str::byte_at,
    str::bytes,
};
