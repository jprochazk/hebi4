use crate::{
    gc::{AnyId, Id},
    prelude::*,
    value::{ValueRaw, host_function::HostFunction},
};

pub fn map<'a>(
    cx: &mut Context<'a>,
    list: Local<'a, List>,
    callee: Value<'a>,
) -> HebiResult<Local<'a, List>> {
    let len = list.as_ref(cx).len();
    let new_list = List::new_zeroed(cx, len);

    for index in 0..len {
        cx.scope(|cx| {
            let item = list.get(cx, index).expect("index is within list bounds");
            let ret = cx.call(callee, (item,))?;
            new_list
                .set(cx, index, ret)
                .expect("index is within new_list bounds");

            // NOTE: the old list's size can change because the
            // user may have a reference to it. New list's size
            // can't, because the only reference we have is the
            // one above.
            if list.as_ref(cx).len() != len {
                return error("list size changed during `map`").into();
            }

            Ok(())
        })?;
    }

    Ok(new_list)
}

pub fn append<'a>(
    cx: &mut Context<'a>,
    list: Local<'a, List>,
    value: Value<'a>,
) -> Local<'a, List> {
    list.push(cx, value);
    list
}

pub fn list_len(cx: &mut Context, list: Local<List>) -> i64 {
    list.as_ref(cx).len() as i64
}

pub fn list_iter<'a>(cx: &mut Context<'a>, list: Local<'a, List>) -> Local<'a, HostFunction> {
    let list_id = list.id(cx.heap());
    let iter_id = make_list_iter_raw(cx.heap_mut(), list_id);
    cx.heap_mut().push_handle(AnyId::HostFunction(iter_id));
    Local::from_id(iter_id, cx.heap().id())
}

// exposed like this so it can be directly dispatched by VM
pub(crate) fn make_list_iter_raw(heap: &mut Heap, list_id: Id<List>) -> Id<HostFunction> {
    // TODO: string interning
    let name = Str::alloc(heap, "@list_iter");
    let initial_len = heap.get(list_id).len() as i64;
    let func_id = HostFunction::alloc_closure(
        heap,
        name,
        0,
        3, // (list, initial_len, index)
        crate::__f!(list_iter_step).callback().clone(),
    );

    let upvalues = &mut heap.get_mut(func_id).upvalues;
    upvalues[0] = ValueRaw::List(list_id);
    upvalues[1] = ValueRaw::Int(initial_len);
    upvalues[2] = ValueRaw::Int(0);

    func_id
}

fn list_iter_step<'a>(cx: &mut Context<'a>) -> HebiResult<Value<'a>> {
    let callee_id = cx.callee_id();
    let upvalues = &cx.heap().get(callee_id).upvalues;
    let ValueRaw::List(list_id) = upvalues[0] else {
        unreachable!("list_iter upvalue 0 is always a List");
    };
    let ValueRaw::Int(initial_len) = upvalues[1] else {
        unreachable!("list_iter upvalue 1 is always an Int");
    };
    let ValueRaw::Int(index) = upvalues[2] else {
        unreachable!("list_iter upvalue 2 is always an Int");
    };

    let initial_len = initial_len as usize;
    let index = index as usize;

    // List can be mutated between calls to step, which is illegal.
    // We check this _before_ bounds checking.
    let list_len = cx.heap().get(list_id).len();
    if list_len != initial_len {
        return error("list size changed during iteration").into();
    }

    // Done, signal `nil`.
    if index >= list_len {
        return Ok(Value::Nil);
    }

    // Not done, increment index and return current item.
    let item = cx
        .heap()
        .get(list_id)
        .get_raw(index)
        .expect("index is within list bounds");
    cx.heap_mut().get_mut(callee_id).upvalues[2] = ValueRaw::Int((index + 1) as i64);

    Ok(Value::from_raw(item, cx.heap().id()))
}
