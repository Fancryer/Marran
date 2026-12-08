#!/usr/bin/env python3
"""Measure TROLL against the interpreter on a program inside the compiled
subset.

The realistic suite under ``bench/programs`` uses effects, handlers and the
standard library, so it falls back to the interpreter entirely.  This probe
does the opposite: it generates a program made only of the constructs the
generator compiles and runs that same file through both engines.

Two shapes are available.  ``chain`` is the beta program: scalar locals,
saturated calls to same-unit functions, ``if``, arithmetic and the
whitelisted string natives, with no recursion -- a chain of dependent
bindings is the only way to make a large beta program.  ``loop`` is the gamma
program: an enumeration built by direct recursion and folded by a tail
``match``, plus a tail-recursive counter, so the measured loop exercises
``TAILCALL``, ``MATCH`` and ``CASEFIELD`` in constant frame space.

The measurement is end-to-end, like ``run.py``: process start-up, the shared
front end and interface writing are all inside the sample.  TROLL also reads
and checks the tree ``build`` wrote; the build itself runs once, outside every
sample.  The two engines share the remaining work, so the difference is the
evaluator plus that check.  The probe prints the full stdout of both engines
and refuses to report numbers if they differ.

Usage:
    stack build            # optimized; --fast numbers are not representative
    python3 bench/vm_probe.py
    python3 bench/vm_probe.py --steps 20000 --runs 3
    python3 bench/vm_probe.py --json bench/results/vm-probe.json

The probe program is written to a temporary directory and removed afterwards,
so it never becomes a committed benchmark input.
"""

from __future__ import annotations

import argparse
import json
import os
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

BENCH = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(BENCH)
sys.path.insert(0, BENCH)

import run as harness  # noqa: E402  (bench/run.py)


def program_text(steps: int, shape: str = "chain") -> str:
    if steps < 1:
        raise SystemExit("--steps must be at least 1")
    if shape == "loop":
        return loop_text(steps)
    if shape == "tail":
        return tail_text(steps)
    return chain_text(steps)


def tail_text(steps: int) -> str:
    lines = [
        "module Main",
        "import @native",
        "",
        "funct count (n Int) (acc Int) : Int =",
        "  match (n) to",
        "  | 0 => acc",
        "  | m => count (pred m) (+ acc 1)",
        "",
        "funct main () : {Output} () =",
        f"  sayn (count {steps} 0);",
        "  sayn 'RESULT ok'",
    ]
    return "\n".join(lines) + "\n"


def loop_text(steps: int) -> str:
    lines = [
        "module Main",
        "import @native",
        "",
        "enum List",
        "  | Nil",
        "  | Cons (val head Int) (val tail List)",
        "",
        "funct build (n Int) : List =",
        "  if ieq n 0 then Nil else Cons n (build (pred n))",
        "",
        "funct total (xs List) (acc Int) : Int =",
        "  match (xs) to",
        "  | #Nil => acc",
        "  | #Cons h t => total t (+ acc h)",
        "",
        "funct count (n Int) (acc Int) : Int =",
        "  match (n) to",
        "  | 0 => acc",
        "  | m => count (pred m) (+ acc 1)",
        "",
        "funct main () : {Output} () =",
        f"  sayn (count {steps} 0);",
        f"  sayn (total (build {steps}) 0);",
        "  sayn 'RESULT ok'",
    ]
    return "\n".join(lines) + "\n"


def chain_text(steps: int) -> str:
    lines = [
        "module Main",
        "import @native",
        "",
        "funct inc (x Int) : Int = + x 1",
        "",
        "funct pair (x Int) : Int = inc (inc x)",
        "",
        "funct choose (c Boolean) (a Int) (b Int) : Int = if c then a else b",
        "",
        "funct main () : {Output} () =",
        "  val v0 = 0;",
    ]
    for index in range(1, steps + 1):
        if index % 3 == 0:
            expression = f"choose true v{index - 1} 0"
        else:
            expression = f"pair v{index - 1}"
        lines.append(f"  val v{index} = {expression};")
    lines.extend([
        "  val text = ++ 'abcdefgh' 'ijklmnop';",
        "  val text2 = ++ text text;",
        f"  sayn v{steps};",
        "  sayn (slen text2);",
        "  sayn (contains text2 'ghij');",
        "  sayn 'RESULT ok'",
    ])
    return "\n".join(lines) + "\n"


def command(marran: str, engine: str, program: str) -> list[str]:
    args = [marran, "run", program, "--"]
    if engine == "interpreter":
        args.insert(1, "--interpreter")
    return args


def run_one(
    marran: str,
    engine: str,
    program: str,
    project: str,
    runs: int,
    warmup: int,
    timeout: float,
    mem_limit_kb: int | None,
) -> tuple[list[dict], str, str]:
    samples: list[dict] = []
    stdout = ""
    stderr = ""
    for index in range(warmup + runs):
        sample = harness.measure(
            command(marran, engine, program), project, timeout, mem_limit_kb
        )
        if sample["timed_out"] or sample["mem_exceeded"]:
            raise SystemExit(f"{engine}: run {index + 1} hit a resource limit")
        if sample["code"] != 0:
            raise SystemExit(
                f"{engine}: run {index + 1} failed: "
                f"{sample['stderr'].strip() or sample['code']}"
            )
        stdout = sample["stdout"]
        stderr = sample["stderr"]
        if index >= warmup:
            samples.append(sample)
        else:
            print(f"  {engine}: warm-up {index + 1}/{warmup} "
                  f"{sample['wall_s']:.3f}s")
    return samples, stdout, stderr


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


def table(results: dict[str, dict], baseline: dict) -> str:
    lines = [
        "| engine | mean wall | median | CPU | peak RSS | vs interpreter |",
        "|---|---:|---:|---:|---:|---:|",
    ]
    for engine in ("vm", "interpreter"):
        item = results[engine]
        ratio = item["mean_wall_s"] / baseline["mean_wall_s"]
        lines.append(
            f"| {engine} | {item['mean_wall_s']:.3f}s | "
            f"{item['median_wall_s']:.3f}s | {item['mean_cpu_s']:.3f}s | "
            f"{item['max_rss_kb'] / 1024:.1f} MiB | {ratio:.2f}x |"
        )
    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--marran", help="path to marran-exe")
    parser.add_argument("--steps", type=int, default=5000,
                        help="bindings (chain) or loop iterations (loop)")
    parser.add_argument("--shape", choices=("chain", "loop", "tail"),
                        default="chain",
                        help="beta chain of bindings, gamma recursive loop, "
                             "or a bare tail-recursive counter")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--warmup", type=int, default=1)
    parser.add_argument("--timeout", type=float, default=300.0)
    parser.add_argument("--mem-mib", type=float, default=4096.0)
    parser.add_argument("--label", default="0.2.9.0-gamma")
    parser.add_argument("--json", help="write raw results to this path")
    parser.add_argument("--markdown", help="write a Markdown table to this path")
    parser.add_argument("--keep-program", action="store_true",
                        help="leave the generated program in place")
    args = parser.parse_args()
    if args.runs < 1:
        raise SystemExit("--runs must be at least 1")
    if args.warmup < 0:
        raise SystemExit("--warmup cannot be negative")

    marran = harness.find_marran(args.marran)
    version = subprocess.run(
        [marran, "--version"], capture_output=True, text=True, check=False
    ).stdout.strip()
    print(f"marran: {version or marran}")
    print(f"steps: {args.steps}, shape: {args.shape}, runs: {args.runs}, "
          f"warm-up: {args.warmup}")

    workdir = tempfile.mkdtemp(prefix="marran-vm-probe-")
    program = os.path.join(workdir, "probe.marr")
    source = program_text(args.steps, args.shape)
    with open(program, "w", encoding="utf-8") as handle:
        handle.write(source)

    # TROLL runs the tree `build` wrote next to the program; the interpreter
    # does not need one.  The build is outside every measured sample.
    built = subprocess.run([marran, "build", program], cwd=workdir,
                           capture_output=True, text=True)
    if built.returncode != 0:
        raise SystemExit(
            f"build failed: {built.stderr.strip() or built.returncode}"
        )

    mem_limit_kb = int(args.mem_mib * 1024) if args.mem_mib > 0 else None
    raw: dict[str, list[dict]] = {}
    outputs: dict[str, str] = {}
    for engine in ("interpreter", "vm"):
        print(f"  {engine}:")
        samples, stdout, stderr = run_one(
            marran, engine, program, workdir, args.runs, args.warmup,
            args.timeout, mem_limit_kb,
        )
        raw[engine] = samples
        outputs[engine] = stdout
        if stderr:
            raise SystemExit(f"{engine}: unexpected stderr:\n{stderr}")
        if harness.result_line(stdout) != "RESULT ok":
            raise SystemExit(f"{engine}: no `RESULT ok` line:\n{stdout}")

    if outputs["vm"] != outputs["interpreter"]:
        raise SystemExit("the engines printed different output")
    if not args.keep_program:
        shutil.rmtree(workdir, ignore_errors=True)

    results = {engine: stats(samples) for engine, samples in raw.items()}
    report = table(results, results["interpreter"])
    print()
    print(report)
    print()
    print(f"program: {len(source)} bytes, {source.count(chr(10))} lines")

    stamp = time.strftime("%Y-%m-%dT%H:%M:%S")
    payload = {
        "label": args.label,
        "marran": version or marran,
        "timestamp": stamp,
        "host": os.uname().nodename,
        "platform": sys.platform,
        "steps": args.steps,
        "shape": args.shape,
        "lines": source.count("\n"),
        "runs": args.runs,
        "warmup": args.warmup,
        "mem_limit_mib": args.mem_mib,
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
            handle.write(f"# VM probe {args.label}\n\n")
            handle.write(f"- marran: `{version or marran}`\n")
            handle.write(f"- steps: {args.steps}\n")
            handle.write(f"- timestamp: `{stamp}`\n\n")
            handle.write(report + "\n")
        print(f"wrote {args.markdown}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
