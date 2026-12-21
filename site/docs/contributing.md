# Contributing

The repo has a Nix dev shell in `flake.nix` and a `justfile` for common tasks.

```sh
nix develop
```

The dev shell wraps `cargo` and `rustc`, so that `cargo +stable` vs `cargo +nightly` works as with rustup.

### Common commands

- `just test`: run tests
- `just test +tco`: run tests on nightly with `-F tco`
- `just review`: run tests and review updated `insta` snapshots
- `just fmt`: format with nightly `rustfmt`
- `just clippy` / `just clippy +tco`: run clippy with warnings denied
- `just codegen`: regenerate `src/ast/nodes.rs` and `src/codegen/opcodes.rs`
- `just miri`: run tests under Miri
- `just check-tco`: verify every release `-F tco` opcode handler compiles to a tail call
- `just bench [+tco | +all]`: benchmark against Lua 5.5
