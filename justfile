nightly_cargo := `if rustc --version 2>/dev/null | grep -q nightly; then echo "cargo"; else echo "cargo +nightly"; fi`
rustfmt_cmd := `if rustfmt --version 2>/dev/null | grep -q nightly; then echo "cargo fmt"; else echo "cargo +nightly fmt"; fi`
miri_cmd := `if rustc --version 2>/dev/null | grep -q nightly; then echo "cargo miri"; else echo "cargo +nightly miri"; fi`
fmt_args := "--unstable-features --config imports_granularity=Crate,group_imports=StdExternalCrate"

default:
    @just --list

# Run test suite with nextest (pass `+tco` first to test nightly TCO dispatch)
[positional-arguments]
test *args:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "${1:-}" = "+tco" ]; then
        shift
        {{nightly_cargo}} nextest run --features tco "$@"
        {{nightly_cargo}} nextest run --no-default-features --features tco "$@"
    else
        cargo nextest run "$@"
        cargo nextest run --no-default-features "$@"
    fi

# Run the release hebi4 CLI binary (pass `+tco` first for nightly TCO dispatch)
[positional-arguments]
cli *args:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "${1:-}" = "+tco" ]; then
        shift
        {{nightly_cargo}} run --release --quiet -p hebi4-cli --features tco -- "$@"
    else
        cargo run --release --quiet -p hebi4-cli -- "$@"
    fi

# Review insta snapshots interactively
review:
    cargo insta test --test-runner nextest --review --unreferenced delete

# Run clippy (pass `+tco` first for nightly TCO dispatch)
[positional-arguments]
clippy *args:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "${1:-}" = "+tco" ]; then
        shift
        {{nightly_cargo}} clippy --all-targets --features tco "$@" -- -D warnings
    else
        cargo clippy --all-targets "$@" -- -D warnings
    fi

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

# Disassemble release hebi4 CLI binary (pass `+tco` first for nightly TCO dispatch)
[positional-arguments]
disasm *args:
    #!/usr/bin/env bash
    set -euo pipefail
    if [ "${1:-}" = "+tco" ]; then
        shift
        {{nightly_cargo}} build --release --package=hebi4-cli --bin=hebi4 --features tco "$@"
    else
        cargo build --release --package=hebi4-cli --bin=hebi4 "$@"
    fi
    if [ "$(uname -m)" = "x86_64" ]; then
        objdump -C --no-addresses --no-show-raw-insn -j .text -M intel -d target/release/hebi4
    else
        objdump -C --no-addresses --no-show-raw-insn -j .text -d target/release/hebi4
    fi

# Check that VM jump table handlers are tail-call optimized
check-tco:
    python3 scripts/check-tco.py

# Run benchmarks against Lua 5.5 (pass `+tco` for nightly TCO, or `+all` for both)
[positional-arguments]
bench *args:
    python3 scripts/bench.py "$@"

# Start the playground dev server
playground:
    npm --prefix site run dev
