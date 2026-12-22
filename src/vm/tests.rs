use std::{
    fmt::Write as _,
    fs::read_to_string,
    panic::{AssertUnwindSafe, catch_unwind},
    path::Path,
};

use super::Hebi;
use crate::{
    error::Result,
    gc::{Root, ValueRoot},
    module::{NativeModule, f},
    panic_message,
    value::ModuleProto,
    vm::Stdio,
};

fn module(input: &str) -> crate::module::Module {
    let tokens = crate::token::tokenize(input);
    let ast = match crate::parser::parse(&tokens) {
        Ok(ast) => ast,
        Err(err) => {
            panic!("{}", err.render(input));
        }
    };
    match crate::codegen::emit("test".into(), &ast, Default::default()) {
        Ok(module) => module,
        Err(err) => panic!("{}", err.render(input)),
    }
}

fn take_stdio(vm: &mut Hebi) -> (String, String) {
    let stdout = vm
        .stdio()
        .stdout
        .as_any_mut()
        .downcast_mut::<Vec<u8>>()
        .unwrap();
    let stdout_s = String::from_utf8(stdout.clone()).unwrap();
    stdout.clear();
    let stderr = vm
        .stdio()
        .stderr
        .as_any_mut()
        .downcast_mut::<Vec<u8>>()
        .unwrap();
    let stderr_s = String::from_utf8(stderr.clone()).unwrap();
    stderr.clear();

    (stdout_s, stderr_s)
}

fn snapshot(
    input: &str,
    result: Result<ValueRoot>,
    vm: &mut Hebi,
    module: &crate::module::Module,
    _loaded_module: &Root<ModuleProto>,
) -> (String, bool) {
    match result {
        Ok(value) => {
            let formatted = format!("{:?}", value.debug(vm.heap()));
            let (stdout, stderr) = take_stdio(vm);
            let mut snapshot = format!("SOURCE\n{input}\n\nOK\n{formatted}");
            if !stdout.is_empty() {
                snapshot.write_str("\n\nSTDOUT\n").unwrap();
                snapshot.write_str(&stdout).unwrap();
            }
            if !stderr.is_empty() {
                snapshot.write_str("\n\nSTDERR\n").unwrap();
                snapshot.write_str(&stderr).unwrap();
            }

            (snapshot, false)
        }

        Err(err) => {
            let (stdout, stderr) = take_stdio(vm);
            let mut snapshot = format!(
                "SOURCE\n{input}\n\nERROR\n{}\n\nDISASM:\n\n{}",
                err.render(input),
                module.disasm(input)
            );
            if !stdout.is_empty() {
                snapshot.write_str("\n\nSTDOUT\n").unwrap();
                snapshot.write_str(&stdout).unwrap();
            }
            if !stderr.is_empty() {
                snapshot.write_str("\n\nSTDERR\n").unwrap();
                snapshot.write_str(&stderr).unwrap();
            }

            (snapshot, true)
        }
    }
}

fn native_modules() -> Vec<NativeModule> {
    use crate::prelude::*;

    #[cfg(debug_assertions)]
    if option_env!("NO_CORE").is_some() {
        return vec![];
    }

    vec![
        {
            fn foo(_cx: &mut Context) -> &'static str {
                "hello"
            }

            NativeModule::builder("test")
                .function(self::f!(foo))
                .finish()
        },
        {
            use std::sync::{Arc, Mutex};

            struct State {
                value: i64,
            }

            let state = Arc::new(Mutex::new(State { value: 0 }));

            NativeModule::builder("test2")
                .function(self::f!("reset", {
                    let state = state.clone();
                    move |_cx: &mut Context| {
                        let mut state = state.lock().expect("poisoned");
                        state.value = 0;
                    }
                }))
                .function(self::f!("inc", {
                    let state = state.clone();
                    move |_cx: &mut Context, num: i64| {
                        let mut state = state.lock().expect("poisoned");
                        state.value += num;
                    }
                }))
                .function(self::f!("dec", {
                    let state = state.clone();
                    move |_cx: &mut Context, num: i64| {
                        let mut state = state.lock().expect("poisoned");
                        state.value -= num;
                    }
                }))
                .function(self::f!("get", {
                    let state = state.clone();
                    move |_cx: &mut Context| {
                        let state = state.lock().expect("poisoned");
                        state.value
                    }
                }))
                .finish()
        },
        {
            #[derive(Debug)]
            struct Foo {
                value: i64,
            }
            extern_data!(Foo);

            impl Foo {
                fn new<'a>(cx: &mut Context<'a>, value: i64) -> Local<'a, ExternAny> {
                    ExternAny::new(cx, Foo { value })
                }

                fn value(cx: &mut Context, foo: Extern<Foo>) -> i64 {
                    foo.as_ref(cx).value
                }
            }

            #[derive(Debug)]
            struct Bar {
                value: i64,
            }
            extern_data!(Bar);

            impl Bar {
                fn new<'a>(cx: &mut Context<'a>, value: i64) -> Local<'a, ExternAny> {
                    ExternAny::new(cx, Bar { value })
                }

                fn value(cx: &mut Context, bar: Extern<Bar>) -> i64 {
                    bar.as_ref(cx).value
                }
            }

            NativeModule::builder("test3")
                .function(self::f!("foo_new", Foo::new))
                .function(self::f!("foo_value", Foo::value))
                .function(self::f!("bar_new", Bar::new))
                .function(self::f!("bar_value", Bar::value))
                .finish()
        },
    ]
}

fn vm() -> Hebi {
    Hebi::new().with_stdio(Stdio {
        stdout: Box::new(Vec::new()),
        stderr: Box::new(Vec::new()),
    })
}

#[derive(Default)]
struct Options {
    module_test: bool,
}

fn parse_options(line: &str) -> Options {
    let mut opts = Options::default();
    if line.contains("module") {
        opts.module_test = true;
    }
    opts
}

#[glob_test::glob("../../tests/inputs/run/**/*.hi")]
fn run(path: &Path) {
    let input = read_to_string(path).unwrap();
    let input = input.trim();
    let options = if input.starts_with("//") {
        let first_line = input.lines().next().unwrap().trim_start_matches("//");
        parse_options(first_line)
    } else {
        Default::default()
    };
    let input = if options.module_test {
        input
    } else {
        &format!("do {{\n{input}\n}}")
    };

    let snapshot1 = match catch_unwind(AssertUnwindSafe(|| {
        let module = module(input);
        let native_modules = native_modules();

        let mut vm = vm();
        for module in native_modules {
            vm.register(&module);
        }

        let loaded_module = vm.load(&module);

        // run each code snippet twice using the same VM,
        // ensuring it has the same result.
        let run1 = snapshot(
            input,
            vm.run(&loaded_module),
            &mut vm,
            &module,
            &loaded_module,
        );

        let run2 = if option_env!("NO_RUN_TWICE").is_none() {
            Some(snapshot(
                input,
                vm.run(&loaded_module),
                &mut vm,
                &module,
                &loaded_module,
            ))
        } else {
            None
        };

        (run1, run2)
    })) {
        Ok(((snapshot1, failure1), run2)) => {
            if let Some((snapshot2, failure2)) = run2 {
                assert_eq!(snapshot1, snapshot2);
                assert_eq!(failure1, failure2);
            }
            snapshot1
        }
        Err(payload) => format!("SOURCE\n{input}\n\nPANIC\n{}", panic_message(payload)),
    };

    #[cfg(not(miri))]
    {
        let snapshot = snapshot1;
        crate::snapshot_settings(path).bind(|| insta::assert_snapshot!(snapshot));
    }

    #[cfg(miri)]
    {
        // on miri all we care about is if there's any undefined behavior.
        eprintln!("{snapshot1}");
    }
}

// It should be possible to run two or more different modules
// using the same VM.
#[test]
fn separate_modules() {
    let mod_a = module(r#"fn f(a) { a } f(10)"#);
    let mod_b = module(r#"100 + 200"#);

    let mut vm = vm();
    let loaded_a = vm.load(&mod_a);
    let res_a = vm.run(&loaded_a).unwrap();
    let text_a = format!("{:?}", res_a.debug(vm.heap()));
    let loaded_b = vm.load(&mod_b);
    let res_b = vm.run(&loaded_b).unwrap();
    let text_b = format!("{:?}", res_b.debug(vm.heap()));

    assert_eq!(text_a, "Int(10)");
    assert_eq!(text_b, "Int(300)");
}

#[test]
fn stack_unwinding() {
    let src = "panic()";
    let compiled = module(src);

    let mut vm = vm();
    let loaded = vm.load(&compiled);
    let (s0, f0) = snapshot(src, vm.run(&loaded), &mut vm, &compiled, &loaded);
    let (s1, f1) = snapshot(src, vm.run(&loaded), &mut vm, &compiled, &loaded);

    assert_eq!(s0, s1);
    assert_eq!(f0, f1);
    assert!(vm.inner.frames.is_empty());
}

#[test]
fn nested_enter() {
    fn run_inner() -> i64 {
        let mut inner_vm = vm();
        let compiled = inner_vm.load(&module("20 + 22"));
        match inner_vm.run(&compiled).unwrap() {
            ValueRoot::Int(val) => val,
            other => panic!("expected Int, got {other:?}"),
        }
    }

    let native = NativeModule::builder("nested")
        .function(self::f!(run_inner))
        .finish();
    let mut outer_vm = vm();
    outer_vm.register(&native);
    let loaded = outer_vm.load(&module(
        "
        import {run_inner} from nested
        run_inner()
    ",
    ));
    let result = outer_vm.run(&loaded).unwrap();
    assert_eq!(format!("{:?}", result.debug(outer_vm.heap())), "Int(42)");
}

// NOTE: cannot run this under miri due to `mmap` call
#[cfg(not(miri))]
#[cfg(feature = "async")]
#[test]
fn async_run() {
    let src = r#"
import {sleep} from "eepy"
print("before")
sleep(1)
print("after")
"#;
    let compiled = module(src);

    let native = NativeModule::builder("eepy")
        .function(self::f!(async "sleep", async |ms: i64| {
            smol::Timer::after(std::time::Duration::from_millis(ms as u64)).await;
        }))
        .finish();

    let mut vm = vm();
    vm.register(&native);
    let loaded = vm.load(&compiled);

    let result = smol::block_on(async { vm.run_async(&loaded).await });

    let (snap, _) = snapshot(src, result, &mut vm, &compiled, &loaded);

    #[cfg(not(miri))]
    {
        insta::assert_snapshot!(snap);
    }
}

#[test]
fn gc_host_scopes_slots_and_extern_roots() {
    use crate::prelude::*;

    #[derive(Debug)]
    struct Holder {
        item: Root<Str>,
    }
    extern_data!(Holder);

    fn make_holder<'a>(cx: &mut Context<'a>, text: Local<'a, Str>) -> Local<'a, ExternAny> {
        let root = text.root(cx);
        ExternAny::new(cx, Holder { item: root })
    }

    fn read_holder<'a>(cx: &mut Context<'a>, holder: Extern<'a, Holder>) -> Local<'a, Str> {
        let text = holder.as_ref(cx).item.as_ref(cx).as_str().to_owned();
        Str::new(cx, text)
    }

    fn escape_test<'a>(cx: &mut Context<'a>, callback: Value<'a>) -> HebiResult<Local<'a, Str>> {
        let mut slot = cx.new_value_slot();
        for idx in 0..20 {
            let val = cx.call(callback, (idx as i64,))?;
            let _ = slot.set(cx, val);
        }

        let escaped = cx.escapable_scope(|inner, escape| {
            let _junk = Str::new(inner, "discarded-temp");
            let kept = Str::new(inner, "escaped-ok");
            escape.escape(inner, kept)
        });

        Ok(escaped)
    }

    let native = NativeModule::builder("gc_test")
        .function(self::f!(make_holder))
        .function(self::f!(read_holder))
        .function(self::f!(escape_test))
        .finish();

    let src = r#"
import {make_holder, read_holder, escape_test} from "gc_test"

fn run_closure() {
    let prefix = "held-"
    let alloc_many = fn(n) {
        let list = [prefix, n]
        list
    }
    let escaped = escape_test(alloc_many)
    let holder = make_holder(prefix)
    let i = 0
    while i < 1500 {
        let tmp = [i, i + 1]
        i = i + 1
    }
    [escaped, read_holder(holder)]
}
run_closure()
"#;

    let compiled = module(src);
    let mut vm = vm();
    vm.register(&native);
    let loaded = vm.load(&compiled);

    let result = vm.run(&loaded).unwrap();
    vm.gc();
    let formatted = format!("{:?}", result.debug(vm.heap()));
    assert_eq!(formatted, r#"["escaped-ok", "held-"]"#);
    assert!(vm.heap().stats().collections() >= 2);
}
