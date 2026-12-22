Work-in-progress programming language.

Heavily inspired by other languages in the same category: Lua, Python, and JavaScript.

## Development

Working in this repository only requires a recent version of the Rust compiler and Cargo.

### Local usage

```
# Install `hebi4` cli
cargo install --locked --path ./cli
```

```
hebi4 --help
```

### Testing

Run tests:
```
cargo test
```

Run `just review` to update snapshots with [`cargo-insta`](https://crates.io/crates/cargo-insta) and [`cargo-nextest`](https://nexte.st/).

Add a `.hi` file under [`tests/inputs`](./tests/inputs) in the suite that exercises the change:

- `syntax/`: Start the file with `//tokenize`, `//parse`, or `//tokenize,parse` to select the snapshots.
- `codegen/`: Check the disassembled bytecode or compiler diagnostic.
- `run/`: Check the return value, output, or runtime diagnostic.

Group cases by language feature. Use valid Rust identifiers for directory and file names because the harness generates a Rust test for each file.
For example, `tests/inputs/run/for_in/list/empty.hi` maps to `src/vm/snapshots/for_in/list/empty.snap`.

Keep each file focused on a single behavior. In runtime tests, return the value directly instead of printing it or calling `assert_eq`.
If a compiler change also affects runtime behavior, add a separate case to each suite.

The `codegen` and `run` suites wrap each file in a `do` block unless the first line contains `//module`.
In `codegen`, a leading comment also selects optimizations. Use `//` to disable optimizations or `//dce` to enable dead code elimination.
Without a leading comment, the compiler uses its default optimizations.

To get syntax highlighting in tests, see [tree-sitter-hebi](https://github.com/jprochazk/tree-sitter-hebi).

### Codegen

The implementation heavily relies on code generated from custom DSLs:
- AST is generated from [`nodes.ast`](./src/ast/nodes.ast), using [`astgen`](./astgen)
- Instruction set is generated from [`opcodes.s`](./src/codegen/opcodes.s), using [`asmgen`](./asmgen)

Both code generators have a `runtime.rs` file, which is the place for any helpers and types used by the
generated code. It is concatenated together with the generated code to produce the final result.

<!-- TODO: move most of `runtime` out of astgen/asmgen (why is it there again?)
<!-- TODO: move astgen and asmgen into xtask -->

After changing anything, run

```
cargo x codegen
```

To re-generate code.

### CI

CI is driven by [xtask](./xtask). Run `cargo x ci` to execute the full suite of checks locally.

## License

Licensed under either of

- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE) or <http://www.apache.org/licenses/LICENSE-2.0>)
- MIT license ([LICENSE-MIT](LICENSE-MIT) or <http://opensource.org/licenses/MIT>)

at your option.

## Contribution

Unless you explicitly state otherwise, any contribution intentionally submitted
for inclusion in the work by you, as defined in the Apache-2.0 license, shall be
dual licensed as above, without any additional terms or conditions.
