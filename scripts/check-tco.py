#!/usr/bin/env python3
"""Verify that VM jump-table handlers compile down to tail calls."""

import platform
import re
import subprocess
import sys
from pathlib import Path

VM_PREFIX = "hebi4::vm::"
TCO_EXCEPTIONS = {"stop"}

X86_64_REGS = {
    "rax", "rbx", "rcx", "rdx", "rsi", "rdi", "rbp", "rsp",
    "r8", "r9", "r10", "r11", "r12", "r13", "r14", "r15",
}
AARCH64_REGS = (
    {f"x{idx}" for idx in range(31)}
    | {f"w{idx}" for idx in range(31)}
    | {"sp", "lr"}
)


def detect_arch() -> str:
    machine = platform.machine().lower()
    if machine in ("x86_64", "amd64"):
        return "x86_64"
    if machine in ("aarch64", "arm64"):
        return "aarch64"
    sys.exit(f"Unsupported architecture: {machine}")


def run(cmd: list[str], capture: bool = False) -> str:
    print(f"> {' '.join(cmd)}", flush=True)
    result = subprocess.run(cmd, check=False, text=True, capture_output=capture)
    if result.returncode != 0:
        if capture and result.stderr:
            print(result.stderr, file=sys.stderr)
        sys.exit(result.returncode)
    return result.stdout if capture else ""


def parse_sections(disasm: str, prefix: str) -> list[tuple[str, list[tuple[str, str]]]]:
    if ".text:" in disasm:
        text = disasm.split(".text:", 1)[1]
    elif "__TEXT,__text:" in disasm:
        text = disasm.split("__TEXT,__text:", 1)[1]
    else:
        sys.exit("Could not find .text or __TEXT,__text section in objdump output")

    sections: list[tuple[str, list[tuple[str, str]]]] = []
    current_name: str | None = None
    current_code: list[tuple[str, str]] = []

    for raw_line in text.splitlines():
        if raw_line.startswith("<") and raw_line.endswith(">:"):
            if current_name is not None:
                sections.append((current_name, current_code))
            name = raw_line[1:-2]
            if name.startswith(prefix):
                current_name = name
                current_code = []
            else:
                current_name = None
            continue

        if current_name is None:
            continue

        stripped = raw_line.strip()
        if not stripped:
            sections.append((current_name, current_code))
            current_name = None
            current_code = []
            continue

        parts = stripped.split(None, 1)
        opcode = parts[0]
        args = parts[1].split("#", 1)[0].strip() if len(parts) > 1 else ""
        current_code.append((opcode, args))

    if current_name is not None:
        sections.append((current_name, current_code))

    return sections


def has_tail_call(code: list[tuple[str, str]], arch: str) -> bool:
    if arch == "x86_64":
        for opcode, args in code:
            if opcode != "jmp" or not args:
                continue
            if "[" not in args and "]" not in args:
                first_arg = args.split()[0]
                if first_arg in X86_64_REGS:
                    return True
            bracket_match = re.search(r"\[([^\]]+)\]", args)
            if bracket_match:
                tokens = re.split(r"[^A-Za-z0-9]+", bracket_match.group(1))
                if any(token in X86_64_REGS for token in tokens):
                    return True
        return False

    for opcode, args in code:
        if opcode == "br" and args:
            first_arg = args.split()[0]
            if first_arg in AARCH64_REGS:
                return True
    return False


def parse_opcodes(path: Path) -> list[str]:
    names: list[str] = []
    for raw_line in path.read_text().splitlines():
        line = raw_line.strip()
        if not line:
            continue
        first = line.split()[0]
        if all(ch.isalnum() or ch == "_" for ch in first):
            names.append(first)
    return names


def nightly_cargo() -> list[str]:
    result = subprocess.run(
        ["rustc", "--version"], check=False, text=True, capture_output=True
    )
    if "nightly" in result.stdout:
        return ["cargo"]
    return ["cargo", "+nightly"]


def main() -> None:
    arch = detect_arch()
    run(
        [
            *nightly_cargo(),
            "build",
            "--release",
            "--package=hebi4-cli",
            "--bin=hebi4",
            "--features",
            "tco",
        ]
    )

    objdump_cmd = ["objdump", "-C", "--no-addresses", "--no-show-raw-insn", "-j", ".text"]
    if arch == "x86_64":
        objdump_cmd += ["-M", "intel"]
    objdump_cmd += ["-d", "target/release/hebi4"]
    disasm = run(objdump_cmd, capture=True)

    print("Parsing sections")
    expected_opcodes = parse_opcodes(Path("src/codegen/opcodes.s"))
    expected_set = set(expected_opcodes)
    jt_names: set[str] = set()
    missing_tco: list[str] = []

    for section_name, code in parse_sections(disasm, VM_PREFIX):
        opcode_name = section_name[len(VM_PREFIX):]
        if opcode_name not in expected_set:
            continue
        jt_names.add(opcode_name)

        if not has_tail_call(code, arch) and opcode_name not in TCO_EXCEPTIONS:
            missing_tco.append(section_name)

    failed = False
    missing_ops = [op for op in expected_opcodes if op not in jt_names]
    if missing_ops:
        print("Missing JT entries for opcodes:", file=sys.stderr)
        for op in missing_ops:
            print(f"  {op!r}", file=sys.stderr)
        failed = True
    else:
        print("All instructions have a jump table entry")

    if missing_tco:
        print("Instructions without tail-call jump to next handler:")
        for name in missing_tco:
            print(f"  {name!r}")
        failed = True
    else:
        print("All instructions are tail-call optimized")

    if failed:
        print("Some checks failed")
        sys.exit(1)
    print("All checks passed")


if __name__ == "__main__":
    main()
