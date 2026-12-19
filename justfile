rustfmt_cmd := `if rustfmt --version 2>/dev/null | grep -q nightly; then echo "cargo fmt"; else echo "cargo +nightly fmt"; fi`
miri_cmd := `if rustc --version 2>/dev/null | grep -q nightly; then echo "cargo miri"; else echo "cargo +nightly miri"; fi`
fmt_args := "--unstable-features --config imports_granularity=Crate,group_imports=StdExternalCrate"

default:
    @just --list

# Run test suite with nextest (all features and no default features)
test *args:
    cargo nextest run --all-features {{args}}
    cargo nextest run --no-default-features {{args}}

# Run the release hebi4 CLI binary
[positional-arguments]
cli *args:
    cargo run --release --quiet -p hebi4-cli -- "$@"

# Review insta snapshots interactively
review:
    cargo insta test --test-runner nextest --review --unreferenced delete

# Run clippy with all features
clippy:
    cargo clippy --all-targets --all-features -- -D warnings

# Format with nightly rustfmt
fmt:
    {{rustfmt_cmd}} --all -- {{fmt_args}}

# Check formatting with nightly rustfmt
fmt-check:
    {{rustfmt_cmd}} --all -- {{fmt_args}} --check

# Regenerate AST and bytecode modules
codegen:
    cargo run --release -p astgen -- src/ast/nodes.ast src/ast/nodes.rs
    cargo run --release -p asmgen -- src/codegen/opcodes.s src/codegen/opcodes.rs
    just fmt

# Check that generated AST and bytecode modules are up to date
codegen-check:
    just codegen
    git diff --exit-code

# Run tests under miri
miri *args:
    MIRIFLAGS="-Zmiri-disable-isolation" {{miri_cmd}} nextest run {{args}}

# Run cargo-deny checks
deny:
    cargo deny check

# Check for unused dependencies
shear:
    cargo shear

# Disassemble release hebi4 CLI binary
disasm:
    cargo build --release --package=hebi4-cli --bin=hebi4
    @if [ "$(uname -m)" = "x86_64" ]; then \
        objdump -C --no-addresses --no-show-raw-insn -j .text -M intel -d target/release/hebi4; \
    else \
        objdump -C --no-addresses --no-show-raw-insn -j .text -d target/release/hebi4; \
    fi

# Check that VM jump table handlers are tail-call optimized
check-tco:
    python3 scripts/check-tco.py

# Start the playground dev server
playground:
    npm --prefix site run dev
