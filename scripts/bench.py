#!/usr/bin/env python3
"""Run Hebi4 vs Lua 5.5 benchmarks with hyperfine and verify matching outputs."""

import argparse
import json
import math
import re
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

BENCH_DIR = Path("bench")
HEBI_OUTPUT_RE = re.compile(r"^(?:Int|Float|Bool)\((.*)\)$")


def nightly_cargo() -> list[str]:
    result = subprocess.run(
        ["rustc", "--version"], check=False, text=True, capture_output=True
    )
    if "nightly" in result.stdout:
        return ["cargo"]
    return ["cargo", "+nightly"]


def find_lua(explicit: str | None) -> str:
    if explicit:
        return explicit

    found = shutil.which("lua")
    if found:
        return found

    nix = shutil.which("nix")
    if nix:
        res = subprocess.run(
            [nix, "path-info", "nixpkgs#lua5_5"],
            check=False,
            text=True,
            capture_output=True,
        )
        if res.returncode == 0:
            candidate = Path(res.stdout.strip()) / "bin" / "lua"
            if candidate.exists():
                return str(candidate)

    sys.exit("Could not find `lua` in PATH (pass --lua <path> or enter `nix develop`)")


def run_checked(cmd: list[str], capture: bool = False) -> str:
    if not capture:
        print(f"> {' '.join(cmd)}", flush=True)
    res = subprocess.run(cmd, check=False, text=True, capture_output=capture)
    if res.returncode != 0:
        if capture:
            if res.stdout:
                print(res.stdout, file=sys.stderr)
            if res.stderr:
                print(res.stderr, file=sys.stderr)
        sys.exit(res.returncode)
    return res.stdout if capture else ""


def build_hebi(tco: bool, dest: Path) -> Path:
    cmd = nightly_cargo() if tco else ["cargo"]
    cmd += ["build", "--release", "--package=hebi4-cli", "--bin=hebi4"]
    if tco:
        cmd += ["--features", "tco"]
    run_checked(cmd)
    shutil.copy2("target/release/hebi4", dest)
    return dest


def normalize_output(text: str) -> str:
    line = text.strip()
    match = HEBI_OUTPUT_RE.match(line)
    if match:
        return match.group(1)
    return line


def discover_benchmarks(filters: list[str]) -> list[str]:
    names = sorted(p.stem for p in BENCH_DIR.glob("*.hi"))
    missing_lua = [n for n in names if not (BENCH_DIR / f"{n}.lua").exists()]
    if missing_lua:
        sys.exit(f"Missing paired .lua benchmark(s): {', '.join(missing_lua)}")

    if filters:
        selected = [n for n in names if any(f in n for f in filters)]
        if not selected:
            sys.exit(f"No benchmarks matched filters: {', '.join(filters)}")
        return selected
    return names


def verify_outputs(
    names: list[str], targets: list[tuple[str, str, str]]
) -> None:
    print("Verifying benchmark outputs...", flush=True)
    for name in names:
        expected: str | None = None
        expected_label = ""
        for label, binary, ext in targets:
            path = BENCH_DIR / f"{name}.{ext}"
            out = normalize_output(run_checked([binary, str(path)], capture=True))
            if expected is None:
                expected = out
                expected_label = label
            elif out != expected:
                sys.exit(
                    f"Output mismatch on {name}: "
                    f"{expected_label}={expected!r} vs {label}={out!r}"
                )
        print(f"  {name}: {expected}", flush=True)


def run_benchmarks(
    names: list[str],
    targets: list[tuple[str, str, str]],
    warmup: int,
    runs: int,
    tmp_dir: Path,
) -> dict[str, dict[str, tuple[float, float]]]:
    results: dict[str, dict[str, tuple[float, float]]] = {}
    for name in names:
        print(f"\n=== {name} ===", flush=True)
        json_path = tmp_dir / f"{name}.json"
        cmd = [
            "hyperfine",
            "--warmup",
            str(warmup),
            "--runs",
            str(runs),
            "--style",
            "basic",
            "--export-json",
            str(json_path),
        ]
        for label, binary, ext in targets:
            path = BENCH_DIR / f"{name}.{ext}"
            cmd += ["-n", label, f"{binary} {path}"]
        run_checked(cmd)

        data = json.loads(json_path.read_text())
        results[name] = {}
        for (label, _, _), entry in zip(targets, data["results"], strict=True):
            wall = entry["summary"]["time_wall_clock"]
            results[name][label] = (
                wall["mean"] * 1000.0,
                wall["stddev"] * 1000.0,
            )
    return results


def print_summary(
    names: list[str],
    targets: list[tuple[str, str, str]],
    results: dict[str, dict[str, tuple[float, float]]],
) -> None:
    labels = [label for label, _, _ in targets]
    lua_label = labels[-1]
    hebi_labels = labels[:-1]

    headers = ["benchmark"] + [f"{lbl} (ms)" for lbl in labels] + [
        f"{lbl}/lua" for lbl in hebi_labels
    ]
    rows: list[list[str]] = []
    ratios: dict[str, list[float]] = {lbl: [] for lbl in hebi_labels}

    for name in names:
        bench_res = results[name]
        lua_mean, _ = bench_res[lua_label]
        row = [name]
        for lbl in labels:
            mean, std = bench_res[lbl]
            row.append(f"{mean:6.1f} ± {std:4.1f}")
        for lbl in hebi_labels:
            mean, _ = bench_res[lbl]
            ratio = mean / lua_mean
            ratios[lbl].append(ratio)
            row.append(f"{ratio:5.2f}x")
        rows.append(row)

    geomean_row = ["geomean"] + ["" for _ in labels]
    for lbl in hebi_labels:
        gm = math.exp(sum(math.log(r) for r in ratios[lbl]) / len(ratios[lbl]))
        geomean_row.append(f"{gm:5.2f}x")
    rows.append(geomean_row)

    widths = [
        max(len(headers[i]), *(len(r[i]) for r in rows)) for i in range(len(headers))
    ]

    print("\nSummary (lower ratio is better; <1.00x means faster than Lua):")
    header_line = " | ".join(
        headers[i].ljust(widths[i]) if i == 0 else headers[i].rjust(widths[i])
        for i in range(len(headers))
    )
    sep_line = "-+-".join("-" * w for w in widths)
    print(header_line)
    print(sep_line)
    for idx, row in enumerate(rows):
        if idx == len(rows) - 1:
            print(sep_line)
        print(
            " | ".join(
                row[i].ljust(widths[i]) if i == 0 else row[i].rjust(widths[i])
                for i in range(len(row))
            )
        )


def main() -> None:
    raw_args = sys.argv[1:]
    mode = "loop"
    if raw_args and raw_args[0] in ("+tco", "+all"):
        mode = raw_args[0][1:]
        raw_args = raw_args[1:]

    parser = argparse.ArgumentParser(
        description="Benchmark Hebi4 against Lua 5.5."
    )
    parser.add_argument("--warmup", type=int, default=5)
    parser.add_argument("--runs", type=int, default=10)
    parser.add_argument("--lua", type=str, default=None)
    parser.add_argument("filters", nargs="*", help="substring filters for benchmark names")
    args = parser.parse_args(raw_args)

    if not shutil.which("hyperfine"):
        sys.exit("Could not find `hyperfine` in PATH")

    lua_bin = find_lua(args.lua)
    lua_ver = run_checked([lua_bin, "-v"], capture=True).strip()
    print(f"Target Lua: {lua_ver} ({lua_bin})", flush=True)

    names = discover_benchmarks(args.filters)

    with tempfile.TemporaryDirectory(prefix="hebi4-bench-") as tmp:
        tmp_dir = Path(tmp)
        targets: list[tuple[str, str, str]] = []
        if mode in ("loop", "all"):
            bin_loop = build_hebi(tco=False, dest=tmp_dir / "hebi4-loop")
            targets.append(("hebi4(loop)", str(bin_loop), "hi"))
        if mode in ("tco", "all"):
            bin_tco = build_hebi(tco=True, dest=tmp_dir / "hebi4-tco")
            targets.append(("hebi4(tco)", str(bin_tco), "hi"))
        targets.append(("lua5.5", lua_bin, "lua"))

        verify_outputs(names, targets)
        results = run_benchmarks(names, targets, args.warmup, args.runs, tmp_dir)
        print_summary(names, targets, results)


if __name__ == "__main__":
    main()
