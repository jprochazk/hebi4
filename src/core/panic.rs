use crate::prelude::*;

pub fn panic() -> HebiResult<()> {
    Err(error("explicit panic"))
}

pub fn assert(cond: bool) -> HebiResult<()> {
    if cond {
        Ok(())
    } else {
        Err(error("assertion failed"))
    }
}

pub fn assert_eq(cx: &mut Context, lhs: Value, rhs: Value) -> HebiResult<()> {
    let heap = cx.heap();
    let Some(is_equal) = lhs.eq(heap, rhs) else {
        return Err(error("maximum recursion depth exceeded"));
    };

    if is_equal {
        Ok(())
    } else {
        Err(error(format!(
            "assertion failed: {:?} != {:?}",
            lhs.as_ref(heap),
            rhs.as_ref(heap),
        )))
    }
}

// TODO: return an actual Error object
pub fn r#try<'a>(cx: &mut Context<'a>, func: Value<'a>) -> HebiResult<Value<'a>> {
    match cx.call(func, ()) {
        Ok(val) => Ok(val),
        Err(err) => Ok(Str::new(cx, err.to_string()).into()),
    }
}
