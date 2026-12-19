use crate::{prelude::*, value::ValueRaw};

/// Normalizes an index by handling negative indexing and checking bounds.
/// If `ALLOW_END` is true, allows index == len.
/// If `ALLOW_END` is false, only allows index < len.
#[inline]
fn normalize_index<const ALLOW_END: bool>(index: i64, len: usize) -> HebiResult<usize> {
    let len_i64 = len as i64;

    // Handle negative indexing
    let normalized = if index < 0 { len_i64 + index } else { index };

    // Check bounds
    let max = if ALLOW_END { len_i64 } else { len_i64 - 1 };
    if normalized < 0 || normalized > max {
        return Err(error("index out of bounds"));
    }

    Ok(normalized as usize)
}

pub fn starts_with(cx: &mut Context, text: Local<Str>, with: Local<Str>) -> bool {
    text.as_ref(cx)
        .as_str()
        .starts_with(with.as_ref(cx).as_str())
}

pub fn strip_prefix<'a>(
    cx: &mut Context<'a>,
    text: Local<'a, Str>,
    with: Local<'a, Str>,
) -> Local<'a, Str> {
    let suffix = match text.as_ref(cx).as_str().find(with.as_ref(cx).as_str()) {
        Some(prefix_start) => {
            let prefix_len = with.as_ref(cx).len();
            text.as_ref(cx).as_str()[prefix_start + prefix_len..].to_owned()
        }
        None => return text,
    };

    Str::new(cx, suffix)
}

pub fn split_at<'a>(
    cx: &mut Context<'a>,
    text: Local<'a, Str>,
    at: i64,
) -> HebiResult<Local<'a, List>> {
    let str_ref = text.as_ref(cx);
    let at = normalize_index::<true>(at, str_ref.len())?;

    let (first, last) = match str_ref.as_str().split_at_checked(at) {
        Some((head, tail)) => (head.to_owned(), tail.to_owned()),
        None => return Err(error("index out of bounds")),
    };

    let first = Str::new(cx, first);
    let last = Str::new(cx, last);
    let out = List::new_zeroed(cx, 2);
    out.as_mut(cx)
        .set(0, first.into())
        .expect("index 0 is within bounds");
    out.as_mut(cx)
        .set(1, last.into())
        .expect("index 1 is within bounds");

    Ok(out)
}

pub fn substr<'a>(
    cx: &mut Context<'a>,
    text: Local<'a, Str>,
    at: i64,
    len: i64,
) -> HebiResult<Local<'a, Str>> {
    let str_ref = text.as_ref(cx);

    if len < 0 {
        return Err(error("length cannot be negative"));
    }

    let start = normalize_index::<true>(at, str_ref.len())?;
    let end = (start + len as usize).min(str_ref.len());
    let substring = str_ref.as_str()[start..end].to_owned();

    Ok(Str::new(cx, substring))
}

pub fn split<'a>(
    cx: &mut Context<'a>,
    text: Local<'a, Str>,
    by: Local<'a, Str>,
) -> Local<'a, List> {
    let out = List::new(cx, 0);

    let len = text.as_ref(cx).len();
    let by_len = by.as_ref(cx).len();

    if by_len == 0 {
        out.as_mut(cx).push(text.into());
        return out;
    }

    let mut seg_slot = cx.new_slot::<Str>();
    let mut start = 0;
    let mut index = 0;

    while index < len {
        let matches = {
            let text_bytes = text.as_ref(cx).as_str().as_bytes();
            let by_bytes = by.as_ref(cx).as_str().as_bytes();
            index + by_len <= len && &text_bytes[index..index + by_len] == by_bytes
        };

        if matches {
            let segment = text.as_ref(cx).as_str()[start..index].to_owned();
            let seg = Str::new_in(cx, &mut seg_slot, segment);
            out.as_mut(cx).push(seg.into());

            start = index + by_len;
            index = start;
        } else {
            index += 1;
        }
    }

    let segment = text.as_ref(cx).as_str()[start..len].to_owned();
    let seg = Str::new_in(cx, &mut seg_slot, segment);
    out.as_mut(cx).push(seg.into());

    out
}

pub fn lines<'a>(cx: &mut Context<'a>, text: Local<'a, Str>) -> Local<'a, List> {
    let out = List::new(cx, 0);
    let mut line_slot = cx.new_slot::<Str>();

    let mut start = 0;
    let mut index = 0;
    let len = text.as_ref(cx).len();

    macro_rules! push_segment {
        () => {{
            let segment = text.as_ref(cx).as_str()[start..index].to_owned();
            let remainder = (len as isize) - (index as isize);
            if segment.is_empty() && remainder <= 0 {
                // don't output final segment
                false
            } else {
                let line = Str::new_in(cx, &mut line_slot, segment);
                out.as_mut(cx).push(line.into());
                start = index + 1;
                index += 1;
                true
            }
        }};
    }

    while index < len {
        let byte = text.as_ref(cx).as_str().as_bytes()[index];
        let next = text.as_ref(cx).as_str().as_bytes().get(index + 1).copied();
        match byte {
            // `\r\n`
            b'\r' if next == Some(b'\n') => {
                // this only skips the `\r`:
                if !push_segment!() {
                    break;
                }
                // also skip the `\n`
                start += 1;
                index += 1;
            }

            // `\n`
            b'\n' => {
                if !push_segment!() {
                    break;
                }
            }

            // other
            _ => {
                index += 1;
            }
        }
    }

    push_segment!();
    let _ = (start, index);

    out
}

pub fn str_len(cx: &mut Context, text: Local<Str>) -> i64 {
    text.as_ref(cx).len() as i64
}

pub fn trim<'a>(cx: &mut Context<'a>, text: Local<'a, Str>) -> Local<'a, Str> {
    let trimmed = text.as_ref(cx).trim().to_owned();
    Str::new(cx, trimmed)
}

pub fn byte_at(cx: &mut Context, text: Local<Str>, at: i64) -> HebiResult<i64> {
    let str_ref = text.as_ref(cx);
    let index = normalize_index::<false>(at, str_ref.len())?;
    Ok(str_ref.as_str().as_bytes()[index] as i64)
}

pub fn bytes<'a>(cx: &mut Context<'a>, text: Local<'a, Str>) -> Local<'a, List> {
    let len = text.as_ref(cx).len();
    let out = List::new(cx, len);

    for index in 0..len {
        let byte = text.as_ref(cx).as_str().as_bytes()[index];
        out.as_mut(cx).push_raw(ValueRaw::Int(byte as i64));
    }

    out
}
