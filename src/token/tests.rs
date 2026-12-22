use std::{
    fs::read_to_string,
    panic::{AssertUnwindSafe, catch_unwind},
    path::Path,
};

use crate::{panic_message, token::tokenize};

#[glob_test::glob("../../tests/inputs/syntax/**/*.hi")]
fn tokenizer(path: &Path) {
    let input = read_to_string(path).unwrap();
    let input = input.trim();
    let emit_snapshot =
        input.starts_with("//") && input.lines().next().unwrap().contains("tokenize");

    let snapshot = match catch_unwind(AssertUnwindSafe(|| tokenize(input))) {
        Ok(tokens) => format!("SOURCE\n{input}\n\nTOKENS\n{tokens:#?}"),
        Err(payload) => format!("SOURCE\n{input}\n\nPANIC\n{}", panic_message(payload)),
    };

    #[cfg(not(miri))]
    if emit_snapshot {
        crate::snapshot_settings(path).bind(|| insta::assert_snapshot!(snapshot));
    }

    #[cfg(miri)]
    {
        let _ = emit_snapshot;
        eprintln!("{snapshot}");
    }
}
