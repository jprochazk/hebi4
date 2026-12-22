use std::{
    fs::read_to_string,
    panic::{AssertUnwindSafe, catch_unwind},
    path::Path,
};

use super::parse;
use crate::{panic_message, token::tokenize};

#[glob_test::glob("../../tests/inputs/syntax/**/*.hi")]
fn parser(path: &Path) {
    let input = read_to_string(path).unwrap();
    let input = input.trim();
    let emit_snapshot = input.starts_with("//") && input.lines().next().unwrap().contains("parse");

    let (snapshot, failure) = match catch_unwind(AssertUnwindSafe(|| {
        let tokens = tokenize(input);
        parse(&tokens)
    })) {
        Ok(Ok(ast)) => (format!("SOURCE\n{input}\n\nOK\n{ast:#?}"), false),
        Ok(Err(err)) => (
            format!("SOURCE\n{input}\n\nERROR\n{}", err.render(input)),
            true,
        ),
        Err(payload) => (
            format!("SOURCE\n{input}\n\nPANIC\n{}", panic_message(payload)),
            true,
        ),
    };

    #[cfg(not(miri))]
    if emit_snapshot {
        crate::snapshot_settings(path).bind(|| insta::assert_snapshot!(snapshot));
        let _ = failure;
    }

    #[cfg(miri)]
    {
        eprintln!("{snapshot}");
    }
}

#[test]
fn invalid_escape_at_start() {
    let src = r#""\q""#;
    let err = parse(&tokenize(src))
        .err()
        .expect("invalid escape should not parse");
    let _ = err.render(src).to_string();

    #[cfg(not(miri))]
    insta::assert_snapshot!(err.message());
}
