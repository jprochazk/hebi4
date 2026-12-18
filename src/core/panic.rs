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
    macro_rules! test {
        ($lhs:expr, $rhs:expr) => {{
            if $lhs == $rhs {
                Ok(())
            } else {
                Err(error(format!(
                    "assertion failed: {a} != {b}",
                    a = $lhs,
                    b = $rhs,
                )))
            }
        }};
    }

    // TODO: dedup with vm
    match (lhs, rhs) {
        (Value::Nil, Value::Nil) => Ok(()),
        (Value::Bool(lhs), Value::Bool(rhs)) => test!(lhs, rhs),

        (Value::Int(lhs), Value::Int(rhs)) => test!(lhs, rhs),
        (Value::Int(lhs), Value::Float(rhs)) => test!(lhs as f64, rhs),
        (Value::Float(lhs), Value::Float(rhs)) => test!(lhs, rhs),
        (Value::Float(lhs), Value::Int(rhs)) => test!(lhs, rhs as f64),

        (Value::Object(lhs), Value::Object(rhs)) => {
            if let Some(lhs_str) = lhs.cast::<Str>()
                && let Some(rhs_str) = rhs.cast::<Str>()
            {
                test!(lhs_str.as_ref(cx).as_str(), rhs_str.as_ref(cx).as_str())
            } else {
                Err(error(format!(
                    "assertion failed: cannot compare types ({}, {})",
                    lhs.type_name(),
                    rhs.type_name()
                )))
            }
        }
        _ => Err(error("assertion failed: type mismatch")),
    }
}

// TODO: return an actual Error object
pub fn r#try<'a>(cx: &mut Context<'a>, func: Value<'a>) -> HebiResult<Value<'a>> {
    match cx.call(func, ()) {
        Ok(val) => Ok(val),
        Err(err) => Ok(cx.new_str(&err.to_string()).into()),
    }
}
