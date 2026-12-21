use super::convert::{stringify, stringify_into_string};
use crate::prelude::*;

pub fn print(cx: &mut Context, val: Value) -> HebiResult<()> {
    let text = stringify(val.as_ref(cx))?;

    let stdout = &mut cx.stdio().stdout;
    writeln!(stdout, "{text}").map_err(|err| error(err.to_string()))
}

pub fn printf(cx: &mut Context, template: Local<Str>, args: Local<Table>) -> HebiResult<()> {
    let out = format_into_string(cx, template.as_ref(cx), args.as_ref(cx))?;

    writeln!(&mut cx.stdio().stdout, "{out}").map_err(|err| error(err.to_string()))
}

fn is_identifier_char(byte: u8) -> bool {
    matches!(byte, b'a'..=b'z' | b'A'..=b'Z' | b'_')
}

pub fn format(cx: &mut Context, template: Local<Str>, args: Local<Table>) -> HebiResult<String> {
    format_into_string(cx, template.as_ref(cx), args.as_ref(cx))
}

pub(crate) fn format_into_string(heap: &Heap, template: &Str, args: &Table) -> HebiResult<String> {
    let text = template.as_str();
    let bytes = text.as_bytes();
    let mut out = String::with_capacity(text.len());

    let mut pos = 0;
    while pos < bytes.len() {
        if bytes[pos] == b'{' {
            pos += 1;
            let start = pos;
            loop {
                if pos >= bytes.len() {
                    return Err(error("unclosed argument name"));
                } else if bytes[pos] == b'}' {
                    break;
                } else if !is_identifier_char(bytes[pos]) {
                    // TODO: better error?
                    return Err(error("argument names must be valid identifier"));
                } else {
                    pos += 1;
                }
            }
            let name = &text[start..pos];
            pos += 1; // skip the `}`

            let Some(value) = args.get(heap, name) else {
                // TODO: better error?
                return Err(error(format!("missing argument {name}")));
            };

            stringify_into_string(value, &mut out);
        } else {
            let chunk_start = pos;
            pos += 1;
            while pos < bytes.len() && bytes[pos] != b'{' {
                pos += 1;
            }
            out.push_str(&text[chunk_start..pos]);
        }
    }

    Ok(out)
}
