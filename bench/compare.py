#!/usr/bin/env python3
"""Compare the two evaluators on the same workloads, interleaved.

``run.py --engine vm|interpreter`` measures one evaluator per invocation, so a
pair of full runs measures the machine at two different moments.  On a laptop
that drifts (turbo, thermal throttling, page cache) that drift is larger than
the effect being measured.  This script runs the same workload alternately on
both engines, one process at a time, and alternates the order between rounds,
so a slow phase of the machine affects both engines alike.

The measured command is the shipped one:

    marran-exe run <program> -- <inputs>            (vm: TROLL, interpreter fallback)
    marran-exe --interpreter run <program> -- ...   (interpreter only)

Every sample must print the expected ``RESULT ...`` line; a mismatch or a
non-zero exit aborts the comparison instead of reporting a number.

Usage:
    stack build            # optimized; --fast numbers are not representative
    python3 bench/compare.py
    python3 bench/compare.py --profile tiny --runs 3
    python3 bench/compare.py --json bench/results/compare.json --markdown bench/results/compare.md
"""

from __future__ import annotations

import argparse
import json
import math
import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

BENCH = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, BENCH)

import run as harness  # noqa: E402  (bench/run.py)

ENGINES = ("vm", "interpreter")


def command(marran: str, engine: str, program: str, data_dir: str,
            workload: str) -> list[str]:
    spec = harness.WORKLOADS[workload]
    args = [os.path.join(data_dir, name) for name in spec["input"]]
    cmd = [marran, "run", program, "--", *args]
    if engine == "interpreter":
        cmd.insert(1, "--interpreter")
    return cmd


def stats(samples: list[dict]) -> dict:
    walls = [sample["wall_s"] for sample in samples]
    cpus = [sample["user_s"] + sample["sys_s"] for sample in samples]
    rss = [sample["rss_kb"] for sample in samples]
    return {
        "runs": len(samples),
        "mean_wall_s": statistics.fmean(walls),
        "median_wall_s": statistics.median(walls),
        "min_wall_s": min(walls),
        "max_wall_s": max(walls),
        "mean_cpu_s": statistics.fmean(cpus),
        "mean_rss_kb": statistics.fmean(rss),
        "max_rss_kb": max(rss),
    }


def compare_workload(
    marran: str,
    workload: str,
    data_dir: str,
    want: str,
    runs: int,
    warmup: int,
    timeout: float,
    mem_limit_kb: int | None,
) -> dict[str, dict]:
    # TROLL reads the tree `build` writes, so the VM run needs a build next to
    # the program.  Both engines run the same private copy, and the build sits
    # outside the measured window.
    workdir = tempfile.mkdtemp(prefix=f"marr-compare-{workload}-")
    program = os.path.join(workdir,
                           os.path.basename(harness.WORKLOADS[workload]["program"]))
    shutil.copyfile(
        os.path.join(harness.PROGRAMS, harness.WORKLOADS[workload]["program"]),
        program,
    )
    built = subprocess.run([marran, "build", program], cwd=workdir,
                           capture_output=True, text=True)
    if built.returncode != 0:
        shutil.rmtree(workdir, ignore_errors=True)
        message = built.stderr.strip() or f"exit {built.returncode}"
        raise SystemExit(f"{workload}: build failed: {message}")

    samples: dict[str, list[dict]] = {engine: [] for engine in ENGINES}
    try:
        for index in range(warmup + runs):
            order = ENGINES if index % 2 == 0 else tuple(reversed(ENGINES))
            for engine in order:
                sample = harness.measure(
                    command(marran, engine, program, data_dir, workload),
                    workdir,
                    timeout,
                    mem_limit_kb,
                )
                if sample["timed_out"] or sample["mem_exceeded"]:
                    raise SystemExit(f"{workload}/{engine}: run {index + 1} hit a resource limit")
                if sample["code"] != 0:
                    message = sample["stderr"].strip() or f"exit {sample['code']}"
                    raise SystemExit(f"{workload}/{engine}: run {index + 1} failed: {message}")
                got = harness.result_line(sample["stdout"])
                if got != want:
                    raise SystemExit(
                        f"{workload}/{engine}: run {index + 1} produced the wrong result\n"
                        f"    expected: {want}\n"
                        f"    actual:   {got or '<no RESULT line>'}"
                    )
                tag = "warm-up" if index < warmup else "run"
                print(
                    f"  {workload}/{engine}: {tag} {index + 1}/{warmup + runs} "
                    f"{sample['wall_s']:.3f}s"
                )
                if index >= warmup:
                    samples[engine].append(sample)
    finally:
        shutil.rmtree(workdir, ignore_errors=True)
    return {engine: stats(values) for engine, values in samples.items()}


def format_table(results: dict[str, dict[str, dict]], geomean: float) -> str:
    lines = [
        "| workload | vm wall | interpreter wall | vm/interpreter | vm CPU | interpreter CPU | vm RSS | interpreter RSS |",
        "|---|---:|---:|---:|---:|---:|---:|---:|",
    ]
    for workload, pair in results.items():
        vm, ip = pair["vm"], pair["interpreter"]
        lines.append(
            f"| {workload} | {vm['mean_wall_s']:.3f}s | {ip['mean_wall_s']:.3f}s | "
            f"{vm['mean_wall_s'] / ip['mean_wall_s']:.2f}x | "
            f"{vm['mean_cpu_s']:.3f}s | {ip['mean_cpu_s']:.3f}s | "
            f"{vm['max_rss_kb'] / 1024:.0f} MiB | {ip['max_rss_kb'] / 1024:.0f} MiB |"
        )
    lines.append(f"| **geomean** | | | **{geomean:.2f}x** | | | | |")
    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--marran", help="path to marran-exe")
    parser.add_argument("--profile", choices=["tiny", "small", "default", "large"], default="tiny")
    parser.add_argument(
        "--data",
        default=None,
        help="input directory (default: bench/data for `default`, bench/data-<profile> otherwise)",
    )
    parser.add_argument("--gen", action="store_true", help="regenerate inputs first")
    parser.add_argument("--workload", action="append", choices=harness.ORDER, help="run only these")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--warmup", type=int, default=1)
    parser.add_argument("--timeout", type=float, default=900.0)
    parser.add_argument(
        "--mem-mib",
        type=float,
        default=4096.0,
        help="kill a run whose resident set exceeds this many MiB (0 disables)",
    )
    parser.add_argument("--label", default="0.2.9.0-gamma")
    parser.add_argument("--json", help="write raw results to this path")
    parser.add_argument("--markdown", help="write a Markdown table to this path")
    args = parser.parse_args()
    if args.runs < 1:
        raise SystemExit("--runs must be at least 1")
    if args.warmup < 0:
        raise SystemExit("--warmup cannot be negative")

    if args.data is None:
        data_dir = harness.DATA if args.profile == "default" else os.path.join(
            harness.BENCH, f"data-{args.profile}"
        )
    else:
        data_dir = args.data
    data_dir = os.path.abspath(data_dir)
    harness.ensure_inputs(args.profile, data_dir, args.gen)
    expected = harness.load_expected(data_dir)

    marran = harness.find_marran(args.marran)
    version = subprocess.run(
        [marran, "--version"], capture_output=True, text=True, check=False
    ).stdout.strip()
    workloads = args.workload or list(harness.ORDER)
    print(f"marran: {version or marran}")
    print(f"profile: {args.profile}, runs: {args.runs}, warm-up: {args.warmup}, "
          f"workloads: {', '.join(workloads)}")

    mem_limit_kb = int(args.mem_mib * 1024) if args.mem_mib > 0 else None
    results: dict[str, dict[str, dict]] = {}
    for workload in workloads:
        want = expected[harness.WORKLOADS[workload]["expected"]]
        results[workload] = compare_workload(
            marran, workload, data_dir, want,
            args.runs, args.warmup, args.timeout, mem_limit_kb,
        )

    ratios = [
        pair["vm"]["mean_wall_s"] / pair["interpreter"]["mean_wall_s"]
        for pair in results.values()
    ]
    geomean = math.exp(statistics.fmean([math.log(ratio) for ratio in ratios]))
    report = format_table(results, geomean)
    print()
    print(report)

    stamp = time.strftime("%Y-%m-%dT%H:%M:%S")
    payload = {
        "label": args.label,
        "marran": version or marran,
        "timestamp": stamp,
        "host": os.uname().nodename,
        "profile": args.profile,
        "runs": args.runs,
        "warmup": args.warmup,
        "geomean": geomean,
        "results": results,
    }
    if args.json:
        os.makedirs(os.path.dirname(os.path.abspath(args.json)), exist_ok=True)
        with open(args.json, "w", encoding="utf-8") as handle:
            json.dump(payload, handle, indent=2, ensure_ascii=False)
            handle.write("\n")
        print(f"wrote {args.json}")
    if args.markdown:
        os.makedirs(os.path.dirname(os.path.abspath(args.markdown)), exist_ok=True)
        with open(args.markdown, "w", encoding="utf-8") as handle:
            handle.write(f"# Engine comparison {args.label}\n\n")
            handle.write(f"- marran: `{version or marran}`\n")
            handle.write(f"- profile: `{args.profile}`, {args.runs} runs, "
                         f"{args.warmup} warm-up\n")
            handle.write(f"- timestamp: `{stamp}`\n\n")
            handle.write(report + "\n")
        print(f"wrote {args.markdown}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
