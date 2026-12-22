use crate::prelude::*;

pub(crate) fn stringify(val: ValueRef<'_>) -> HebiResult<String> {
    let mut out = String::new();
    stringify_into_string(val, &mut out);
    Ok(out)
}

pub(crate) fn stringify_into_string(val: ValueRef<'_>, out: &mut String) {
    use std::fmt::Write as _;

    match val {
        ValueRef::Nil => out.push_str("nil"),
        ValueRef::Bool(val) => {
            let _ = write!(out, "{val}");
        }
        ValueRef::Int(val) => {
            let _ = write!(out, "{val}");
        }
        ValueRef::Float(val) => {
            let _ = write!(out, "{val:?}");
        }
        ValueRef::Object(obj) => {
            // specialize strings
            if let Some(str_val) = obj.cast::<Str>() {
                out.push_str(str_val.as_str());
            } else {
                let _ = write!(out, "{obj:?}");
            }
        }
    }
}

pub fn to_str(cx: &mut Context, val: Value) -> HebiResult<String> {
    stringify(val.as_ref(cx))
}

pub fn parse_int(cx: &mut Context, val: Local<Str>) -> HebiResult<i64> {
    val.as_ref(cx)
        .as_str()
        .parse::<i64>()
        .map_err(|err| error(err.to_string()))
}

pub fn parse_float(cx: &mut Context, val: Local<Str>) -> HebiResult<f64> {
    val.as_ref(cx)
        .as_str()
        .parse::<f64>()
        .map_err(|err| error(err.to_string()))
}

pub fn to_int(val: Value) -> HebiResult<i64> {
    match val {
        Value::Int(val) => Ok(val),
        Value::Float(val) => Ok(val as i64),
        _ => error("cannot convert value to int").into(),
    }
}

pub fn to_float(val: Value) -> HebiResult<f64> {
    match val {
        Value::Int(val) => Ok(val as f64),
        Value::Float(val) => Ok(val),
        _ => error("cannot convert value to float").into(),
    }
}

pub fn type_name(val: Value) -> &'static str {
    // TODO: string interning

    val.type_name()
}

/// Converts an ASCII character byte to a digit in the specified radix.
/// Similar to Rust's `char::to_digit`.
/// Radix must be in range 2-36.
pub fn to_digit(byte: i64, radix: i64) -> HebiResult<i64> {
    if !(2..=36).contains(&radix) {
        return Err(error("radix must be in range 2-36"));
    }

    if !(0..=255).contains(&byte) {
        return Err(error("byte out of range"));
    }

    let ch = byte as u8 as char;
    match ch.to_digit(radix as u32) {
        Some(digit) => Ok(digit as i64),
        None => Err(error("invalid digit for radix")),
    }
}
