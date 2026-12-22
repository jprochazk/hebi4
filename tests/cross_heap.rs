use hebi4::prelude::*;

fn eval_with_native(module: NativeModule, source: &str) {
    let mut vm = Hebi::new();
    vm.register(&module);
    let compiled = Module::compile(None, source).expect("test source compiles");
    let loaded = vm.load(&compiled);
    let _ = vm.run(&loaded);
}

#[test]
#[should_panic(expected = "different Heap")]
fn local_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let text = Str::new(scope_a, "hello");
        let _ = text.as_ref(&heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn local_as_mut_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let list = List::new(scope_a, 0);
        let _ = list.as_mut(&mut heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn local_root_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let text = Str::new(scope_a, "hello");
        let _ = text.root(&mut heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn local_debug_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let text = Str::new(scope_a, "hello");
        let _ = format!("{:?}", text.debug(&heap_b));
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn any_local_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let any = Str::new(scope_a, "hello").as_any();
        let _ = any.as_ref(&heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn any_local_root_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let any = Str::new(scope_a, "hello").as_any();
        let _ = any.root(&mut heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn root_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Str::new(scope_a, "hello").root(scope_a));
    let _ = root.as_ref(&heap_b);
}

#[test]
#[should_panic(expected = "different Heap")]
fn root_as_mut_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| List::new(scope_a, 0).root(scope_a));
    let _ = root.as_mut(&mut heap_b);
}

#[test]
#[should_panic(expected = "different Heap")]
fn root_debug_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Str::new(scope_a, "hello").root(scope_a));
    let _ = format!("{:?}", root.debug(&heap_b));
}

#[test]
#[should_panic(expected = "different Heap")]
fn any_root_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Str::new(scope_a, "hello").as_any().root(scope_a));
    let _ = root.as_ref(&heap_b);
}

#[test]
#[should_panic(expected = "different Heap")]
fn any_root_debug_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Str::new(scope_a, "hello").as_any().root(scope_a));
    let _ = format!("{:?}", root.debug(&heap_b));
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_root_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Value::from(Str::new(scope_a, "hello")).root(scope_a));
    let _ = root.as_ref(&heap_b);
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_root_debug_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    let root = heap_a.scope(|scope_a| Value::from(Str::new(scope_a, "hello")).root(scope_a));
    let _ = format!("{:?}", root.debug(&heap_b));
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_as_ref_different_heap() {
    let mut heap_a = Heap::new();
    let heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let value = Value::from(Str::new(scope_a, "hello"));
        let _ = value.as_ref(&heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_eq_lhs_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let value_a = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            let value_b = Value::from(Str::new(scope_b, "hello"));
            let _ = value_a.eq(scope_b, value_b);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_eq_rhs_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let value_a = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            let value_b = Value::from(Str::new(scope_b, "hello"));
            let _ = value_b.eq(scope_b, value_a);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_root_from_value_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let value = Value::from(Str::new(scope_a, "hello"));
        let _ = value.root(&mut heap_b);
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn list_push_foreign_value() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            let list = List::new(scope_b, 1);
            list.push(scope_b, foreign);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn list_push_foreign_list() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign_list = List::new(scope_a, 1);
        heap_b.scope(|scope_b| {
            foreign_list.push(scope_b, Value::Int(1));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn list_set_foreign_value() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            let list = List::new_zeroed(scope_b, 1);
            let _ = list.set(scope_b, 0, foreign);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn list_get_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let list = List::new_zeroed(scope_a, 1);
        heap_b.scope(|scope_b| {
            let _ = list.get(scope_b, 0);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn table_insert_foreign_table() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let table = Table::new(scope_a, 1);
        heap_b.scope(|scope_b| {
            let key = Str::new(scope_b, "k");
            table.insert(scope_b, key, Value::Int(1));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn table_insert_foreign_key() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let key = Str::new(scope_a, "k");
        heap_b.scope(|scope_b| {
            let table = Table::new(scope_b, 1);
            table.insert(scope_b, key, Value::Int(1));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn table_insert_foreign_value() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let value = Value::from(Str::new(scope_a, "v"));
        heap_b.scope(|scope_b| {
            let table = Table::new(scope_b, 1);
            let key = Str::new(scope_b, "k");
            table.insert(scope_b, key, value);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn table_get_different_heap() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let table = Table::new(scope_a, 1);
        heap_b.scope(|scope_b| {
            let _ = table.get(scope_b, "k");
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn escape_slot_foreign_local() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Str::new(scope_a, "hello");
        heap_b.scope(|scope_b| {
            scope_b.escapable_scope(|inner, slot| slot.escape(inner, foreign));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn escape_slot_foreign_any_local() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Str::new(scope_a, "hello").as_any();
        heap_b.scope(|scope_b| {
            scope_b.escapable_scope(|inner, slot| slot.escape_any(inner, foreign));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn escape_slot_foreign_value() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            scope_b.escapable_scope(|inner, slot| slot.escape_value(inner, foreign));
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn local_slot_set_foreign_local() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Str::new(scope_a, "hello");
        heap_b.scope(|scope_b| {
            let mut slot = scope_b.new_slot::<Str>();
            let _ = slot.set(scope_b, foreign);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn value_slot_set_foreign_value() {
    let mut heap_a = Heap::new();
    let mut heap_b = Heap::new();
    heap_a.scope(|scope_a| {
        let foreign = Value::from(Str::new(scope_a, "hello"));
        heap_b.scope(|scope_b| {
            let mut slot = scope_b.new_value_slot();
            let _ = slot.set(scope_b, foreign);
        });
    });
}

#[test]
#[should_panic(expected = "different Heap")]
fn hebi_run_module_from_different_vm() {
    let mut vm_a = Hebi::new();
    let mut vm_b = Hebi::new();
    let compiled = Module::compile(None, "1").expect("compiles");
    let loaded_a = vm_a.load(&compiled);
    let _ = vm_b.run(&loaded_a);
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_return_foreign_value_root() {
    let mut other_vm = Hebi::new();
    let compiled = Module::compile(None, "\"foreign\"").expect("compiles");
    let loaded = other_vm.load(&compiled);
    let foreign_value = other_vm.run(&loaded).expect("runs");

    let native = NativeModule::builder("ext")
        .function(f!("leak", move |_cx: &mut Context| foreign_value.clone()))
        .finish();
    eval_with_native(native, "import {leak} from \"ext\"\nleak()");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_return_foreign_any_root() {
    let mut other_heap = Heap::new();
    let foreign_root = other_heap.scope(|scope| Str::new(scope, "foreign").as_any().root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("leak", move |_cx: &mut Context| foreign_root.clone()))
        .finish();
    eval_with_native(native, "import {leak} from \"ext\"\nleak()");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_return_foreign_typed_root() {
    let mut other_heap = Heap::new();
    let foreign_root = other_heap.scope(|scope| Str::new(scope, "foreign").root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("leak", move |_cx: &mut Context| foreign_root.clone()))
        .finish();
    eval_with_native(native, "import {leak} from \"ext\"\nleak()");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_local_and_value_args() {
    let native = NativeModule::builder("ext")
        .function(f!("invoke", |cx: &mut Context, callee: Value| {
            let mut other_heap = Heap::new();
            other_heap.scope(|other| {
                let foreign = Str::new(other, "foreign");
                let _ = cx.call(callee, (foreign,));
            });
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_any_local_arg() {
    let native = NativeModule::builder("ext")
        .function(f!("invoke", |cx: &mut Context, callee: Value| {
            let mut other_heap = Heap::new();
            other_heap.scope(|other| {
                let foreign = Str::new(other, "foreign").as_any();
                let _ = cx.call(callee, (foreign,));
            });
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_value_arg() {
    let native = NativeModule::builder("ext")
        .function(f!("invoke", |cx: &mut Context, callee: Value| {
            let mut other_heap = Heap::new();
            other_heap.scope(|other| {
                let foreign = Value::from(Str::new(other, "foreign"));
                let _ = cx.call(callee, (foreign,));
            });
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_root_ref_arg() {
    let mut other_heap = Heap::new();
    let foreign_root = other_heap.scope(|scope| Str::new(scope, "foreign").root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("invoke", move |cx: &mut Context, callee: Value| {
            let _ = cx.call(callee, (&foreign_root,));
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_any_root_ref_arg() {
    let mut other_heap = Heap::new();
    let foreign_root = other_heap.scope(|scope| Str::new(scope, "foreign").as_any().root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("invoke", move |cx: &mut Context, callee: Value| {
            let _ = cx.call(callee, (&foreign_root,));
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_with_foreign_value_root_ref_arg() {
    let mut other_heap = Heap::new();
    let foreign_root =
        other_heap.scope(|scope| Value::from(Str::new(scope, "foreign")).root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("invoke", move |cx: &mut Context, callee: Value| {
            let _ = cx.call(callee, (&foreign_root,));
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke(fn(x) { x })");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_call_foreign_callee_value() {
    let native = NativeModule::builder("ext")
        .function(f!("invoke", |cx: &mut Context| {
            let mut other_heap = Heap::new();
            other_heap.scope(|other| {
                let foreign = Value::from(Str::new(other, "not a fn"));
                let _ = cx.call(foreign, ());
            });
        }))
        .finish();
    eval_with_native(native, "import {invoke} from \"ext\"\ninvoke()");
}

#[test]
#[should_panic(expected = "different Heap")]
fn host_return_foreign_extern_in_vec() {
    #[derive(Debug)]
    struct Tag;
    extern_data!(Tag);

    let mut other_heap = Heap::new();
    let foreign = other_heap.scope(|scope| ExternAny::new(scope, Tag).root(scope));

    let native = NativeModule::builder("ext")
        .function(f!("leak", move |_cx: &mut Context| vec![foreign.clone()]))
        .finish();
    eval_with_native(native, "import {leak} from \"ext\"\nleak()");
}
