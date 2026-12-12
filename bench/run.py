#!/usr/bin/env python3
"""Run the standard-library benchmarks.

Each workload is an ordinary Mårran program under ``bench/programs``.  A run
goes through the same ``marran-exe run`` path a user takes: the shipped engine
reads the BAMSE tree ``build`` wrote, while ``--interpreter`` elaborates and
type checks the source; process start-up is inside the measurement in both
cases.  That is deliberate: the point is the end-to-end cost of a realistic
script, not a hand-timed inner loop.

For every measured run the child's own ``wait4`` rusage is used, so wall time,
user and system CPU time and peak resident memory are reported together.  The
program prints one ``RESULT ...`` line; it is compared with the deterministic
expectation from ``gen.py``, so a run that silently does less work fails.

Usage:
    stack build            # optimized; --fast numbers are not representative
    python3 bench/run.py --marran "$(stack path --local-install-root)/bin/marran-exe"
    python3 bench/run.py --profile small --runs 3
    python3 bench/run.py --engine interpreter --profile small --runs 3

``--engine vm`` (the default) runs the shipped path, which is TROLL: the
compiled subset now covers the whole suite.  ``--engine interpreter`` passes
``--interpreter`` to the compiler, so a pair of runs with the two engines
separates the evaluator's cost from the shared front end.

The profile selects its own input directory: `default` uses ``bench/data`` and
any other profile uses ``bench/data-<profile>``.  Pass ``--data`` only for a
custom set of inputs.
"""

from __future__ import annotations

import argparse
import json
import os
import resource
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
BENCH = os.path.join(ROOT, "bench")
PROGRAMS = os.path.join(BENCH, "programs")
DATA = os.path.join(BENCH, "data")
RESULTS = os.path.join(BENCH, "results")

WORKLOADS = {
    "weblog": {
        "program": "weblog.marr",
        "input": ["weblog.log"],
        "expected": "weblog",
    },
    "events": {
        "program": "events.marr",
        "input": ["events.json"],
        "expected": "events",
    },
    "sales": {
        "program": "sales.marr",
        "input": ["sales.csv"],
        "expected": "sales",
    },
    "grep": {
        "program": "grep.marr",
        "input": ["corpus.txt"],
        "expected": "grep",
    },
    "encoding": {
        "program": "utf8.marr",
        "input": ["utf8.txt"],
        "expected": "encoding",
    },
    "walk": {
        "program": "walk.marr",
        "input": ["tree"],
        "expected": "walk",
    },
    "ledger": {
        "program": "ledger.marr",
        "input": ["ledger.csv"],
        "expected": "ledger",
    },
    "snapshot": {
        "program": "snapshot.marr",
        "input": ["snapshot.txt"],
        "expected": "snapshot",
    },
    "pipeline": {
        "program": "pipeline.marr",
        "input": ["pipeline.txt"],
        "expected": "pipeline",
    },
    "typed": {
        "program": "typed.marr",
        "input": ["typed.txt"],
        "expected": "typed",
    },
    "queens": {
        "program": "queens.marr",
        "input": ["queens.txt"],
        "expected": "queens",
    },
}

ORDER = ["weblog", "events", "sales", "grep", "encoding", "walk", "ledger",
         "snapshot", "pipeline", "typed", "queens"]


def find_marran(explicit: str | None) -> str:
    candidate = explicit or os.environ.get("MARRAN_EXE")
    if candidate:
        path = shutil.which(candidate) or candidate
        if not os.path.isfile(path):
            raise SystemExit(f"marran executable not found: {candidate}")
        return os.path.abspath(path)
    found = shutil.which("marran-exe")
    if not found:
        raise SystemExit(
            "marran-exe is not on PATH; build it and pass --marran or MARRAN_EXE"
        )
    return found


def load_expected(data_dir: str) -> dict[str, str]:
    path = os.path.join(data_dir, "expected.json")
    if not os.path.isfile(path):
        raise SystemExit(f"missing {path}; run: python3 bench/gen.py --out {data_dir}")
    with open(path, "r", encoding="utf-8") as handle:
        return json.load(handle)


def ensure_inputs(profile: str, data_dir: str, gen: bool) -> None:
    if gen or not os.path.isfile(os.path.join(data_dir, "expected.json")):
        subprocess.run(
            [sys.executable, os.path.join(BENCH, "gen.py"), "--profile", profile, "--out", data_dir],
            check=True,
        )


def input_bytes(data_dir: str, names: list[str]) -> int:
    total = 0
    for name in names:
        path = os.path.join(data_dir, name)
        if os.path.isfile(path):
            total += os.path.getsize(path)
        elif os.path.isdir(path):
            for base, _dirs, files in os.walk(path):
                for file_name in files:
                    total += os.path.getsize(os.path.join(base, file_name))
        else:
            raise SystemExit(f"missing benchmark input: {path}")
    return total


def read_rss_kb(pid: int) -> int:
    """The current resident size of a process, in KiB (0 if it is gone)."""
    try:
        with open(f"/proc/{pid}/status", "r", encoding="utf-8") as handle:
            for line in handle:
                if line.startswith("VmRSS:"):
                    return int(line.split()[1])
    except (FileNotFoundError, ProcessLookupError, ValueError):
        pass
    return 0


def measure(command: list[str], cwd: str, timeout: float, mem_limit_kb: int | None) -> dict:
    """Run one child and return wall, CPU and peak RSS from wait4.

    The parent polls the child instead of blocking in ``wait4``: a run that
    exceeds the wall budget or the resident-memory budget is killed, so a
    benchmark that regresses into a quadratic loop cannot take the machine
    (or the session) down with it.  ``timeout`` is a wall-clock limit in
    seconds; ``mem_limit_kb`` bounds ``VmRSS`` in KiB.
    """
    out_fd, stdout_path = tempfile.mkstemp(prefix="marr-bench-out-")
    err_fd, stderr_path = tempfile.mkstemp(prefix="marr-bench-err-")
    start = time.monotonic()
    pid = os.fork()
    if pid == 0:  # child
        try:
            os.dup2(out_fd, 1)
            os.dup2(err_fd, 2)
            os.close(out_fd)
            os.close(err_fd)
            os.chdir(cwd)
            os.execv(command[0], command)
        except BaseException as error:  # pragma: no cover - child failure path
            os.write(2, f"could not exec: {error}\n".encode())
            os._exit(127)
    os.close(out_fd)
    os.close(err_fd)
    timed_out = False
    mem_exceeded = False
    deadline = start + timeout
    while True:
        waited_pid, status, usage = os.wait4(pid, os.WNOHANG)
        if waited_pid == pid:
            break
        now = time.monotonic()
        rss = read_rss_kb(pid) if mem_limit_kb is not None else 0
        if now > deadline or (mem_limit_kb is not None and rss > mem_limit_kb):
            timed_out = now > deadline
            mem_exceeded = not timed_out
            try:
                os.kill(pid, 9)
            except ProcessLookupError:
                pass
            waited_pid, status, usage = os.wait4(pid, 0)
            break
        time.sleep(0.05)
    wall = time.monotonic() - start
    if os.WIFSIGNALED(status):
        code = -os.WTERMSIG(status)
    else:
        code = os.WEXITSTATUS(status)
    with open(stdout_path, "r", encoding="utf-8", errors="replace") as handle:
        stdout = handle.read()
    with open(stderr_path, "r", encoding="utf-8", errors="replace") as handle:
        stderr = handle.read()
    os.unlink(stdout_path)
    os.unlink(stderr_path)
    # ru_maxrss is KiB on Linux and bytes on macOS.
    rss_kb = usage.ru_maxrss if sys.platform != "darwin" else usage.ru_maxrss / 1024.0
    return {
        "wall_s": wall,
        "user_s": usage.ru_utime,
        "sys_s": usage.ru_stime,
        "rss_kb": rss_kb,
        "code": code,
        "timed_out": timed_out,
        "mem_exceeded": mem_exceeded,
        "stdout": stdout,
        "stderr": stderr,
    }


def result_line(stdout: str) -> str | None:
    for line in stdout.splitlines():
        if line.startswith("RESULT "):
            return line
    return None


def summarize(name: str, samples: list[dict], expected: str, size: int) -> dict:
    walls = [sample["wall_s"] for sample in samples]
    cpus = [sample["user_s"] + sample["sys_s"] for sample in samples]
    rss = [sample["rss_kb"] for sample in samples]
    mean_wall = statistics.fmean(walls)
    return {
        "workload": name,
        "expected": expected,
        "input_bytes": size,
        "runs": len(samples),
        "mean_wall_s": mean_wall,
        "median_wall_s": statistics.median(walls),
        "min_wall_s": min(walls),
        "max_wall_s": max(walls),
        "mean_cpu_s": statistics.fmean(cpus),
        "mean_rss_kb": statistics.fmean(rss),
        "max_rss_kb": max(rss),
        "throughput_mib_s": (size / (1024 * 1024)) / mean_wall if mean_wall else 0.0,
        "samples": [
            {
                "wall_s": sample["wall_s"],
                "user_s": sample["user_s"],
                "sys_s": sample["sys_s"],
                "rss_kb": sample["rss_kb"],
            }
            for sample in samples
        ],
    }


def run_workload(
    name: str,
    marran: str,
    engine: str,
    data_dir: str,
    expected: dict[str, str],
    runs: int,
    warmup: int,
    timeout: float,
    mem_limit_kb: int | None,
    keep_going: bool,
) -> dict | None:
    spec = WORKLOADS[name]
    program = os.path.join(PROGRAMS, spec["program"])
    if not os.path.isfile(program):
        raise SystemExit(f"missing benchmark program: {program}")
    args = [os.path.join(data_dir, name) for name in spec["input"]]
    size = input_bytes(data_dir, spec["input"])
    want = expected[spec["expected"]]

    # TROLL reads the tree `build` writes next to the program, so a VM run is
    # only possible after a build.  Both engines use a private copy of the
    # program, which keeps the build out of the repository tree and gives the
    # run a stable project root; the build itself is outside the measurement.
    workdir = tempfile.mkdtemp(prefix=f"marr-bench-{name}-")
    local = os.path.join(workdir, os.path.basename(program))
    shutil.copyfile(program, local)
    command = [marran, "run", local, "--", *args]
    if engine == "interpreter":
        command.insert(1, "--interpreter")
    else:
        built = subprocess.run(
            [marran, "build", local], cwd=workdir, capture_output=True, text=True
        )
        if built.returncode != 0:
            shutil.rmtree(workdir, ignore_errors=True)
            message = built.stderr.strip() or f"exit {built.returncode}"
            print(f"  {name}: build failed: {message}", file=sys.stderr)
            return None

    def stop(result: dict | None) -> dict | None:
        shutil.rmtree(workdir, ignore_errors=True)
        return result

    samples: list[dict] = []
    for index in range(warmup + runs):
        sample = measure(command, workdir, timeout, mem_limit_kb)
        if sample["timed_out"]:
            print(
                f"  {name}: run {index + 1} exceeded the {timeout:.0f}s wall limit "
                f"and was killed",
                file=sys.stderr,
            )
            if not keep_going:
                return stop(None)
            continue
        if sample["mem_exceeded"]:
            print(
                f"  {name}: run {index + 1} exceeded the "
                f"{mem_limit_kb / 1024:.0f} MiB resident limit and was killed",
                file=sys.stderr,
            )
            if not keep_going:
                return stop(None)
            continue
        got = result_line(sample["stdout"])
        if sample["code"] != 0:
            message = sample["stderr"].strip() or f"exit {sample['code']}"
            print(f"  {name}: run {index + 1} failed: {message}", file=sys.stderr)
            if not keep_going:
                return stop(None)
            continue
        if got != want:
            print(
                f"  {name}: run {index + 1} produced the wrong result\n"
                f"    expected: {want}\n"
                f"    actual:   {got or '<no RESULT line>'}",
                file=sys.stderr,
            )
            if not keep_going:
                return stop(None)
            continue
        if index >= warmup:
            samples.append(sample)
        else:
            print(f"  {name}: warm-up {index + 1}/{warmup} {sample['wall_s']:.3f}s")
    if not samples:
        return stop(None)
    summary = summarize(name, samples, want, size)
    print(
        f"  {name}: {summary['mean_wall_s']:.3f}s wall, "
        f"{summary['mean_cpu_s']:.3f}s cpu, "
        f"{summary['mean_rss_kb'] / 1024:.1f} MiB rss, "
        f"{summary['throughput_mib_s']:.2f} MiB/s"
    )
    return stop(summary)


def format_table(results: list[dict]) -> str:
    lines = [
        "| workload | mean wall | median | CPU | peak RSS | MiB/s |",
        "|---|---:|---:|---:|---:|---:|",
    ]
    for item in results:
        lines.append(
            f"| {item['workload']} | {item['mean_wall_s']:.3f}s | "
            f"{item['median_wall_s']:.3f}s | {item['mean_cpu_s']:.3f}s | "
            f"{item['max_rss_kb'] / 1024:.1f} MiB | "
            f"{item['throughput_mib_s']:.2f} |"
        )
    return "\n".join(lines)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--marran", help="path to marran-exe")
    parser.add_argument(
        "--engine",
        choices=["vm", "interpreter"],
        default="vm",
        help="evaluator: TROLL with fallback (default) or --interpreter",
    )
    parser.add_argument("--profile", choices=["tiny", "small", "default", "large"], default="default")
    parser.add_argument(
        "--data",
        default=None,
        help="input directory (default: bench/data for `default`, bench/data-<profile> otherwise)",
    )
    parser.add_argument("--gen", action="store_true", help="regenerate inputs first")
    parser.add_argument("--workload", action="append", choices=ORDER, help="run only these")
    parser.add_argument("--list", action="store_true", help="list workloads and exit")
    parser.add_argument("--runs", type=int, default=3)
    parser.add_argument("--warmup", type=int, default=1)
    parser.add_argument("--timeout", type=float, default=900.0)
    parser.add_argument(
        "--mem-mib",
        type=float,
        default=4096.0,
        help="kill a run whose resident set exceeds this many MiB (0 disables)",
    )
    parser.add_argument("--label", default="0.2.8.4")
    parser.add_argument("--json", help="write raw results to this path")
    parser.add_argument("--markdown", help="write a Markdown table to this path")
    parser.add_argument("--keep-going", action="store_true")
    args = parser.parse_args()

    if args.list:
        for name in ORDER:
            print(f"{name:10s} {WORKLOADS[name]['program']}")
        return 0
    if args.runs < 1:
        raise SystemExit("--runs must be at least 1")
    if args.warmup < 0:
        raise SystemExit("--warmup cannot be negative")

    # A profile is a dataset, and the two used to be easy to mix up: `--profile
    # tiny` against an already generated `bench/data` silently measured the
    # default inputs under a "tiny" label.  Each profile therefore has a data
    # directory of its own, and `--data` still overrides it for a custom set.
    if args.data is None:
        data_dir = DATA if args.profile == "default" else os.path.join(
            BENCH, f"data-{args.profile}"
        )
    else:
        data_dir = args.data
    data_dir = os.path.abspath(data_dir)
    ensure_inputs(args.profile, data_dir, args.gen)
    expected = load_expected(data_dir)
    marran = find_marran(args.marran)
    version = subprocess.run(
        [marran, "--version"], capture_output=True, text=True, check=False
    ).stdout.strip()
    print(f"marran: {version or marran}")
    print(f"profile: {args.profile}, engine: {args.engine}, "
          f"runs: {args.runs}, warm-up: {args.warmup}")

    selected = args.workload or ORDER
    mem_limit_kb = int(args.mem_mib * 1024) if args.mem_mib > 0 else None
    results: list[dict] = []
    for name in selected:
        summary = run_workload(
            name,
            marran,
            args.engine,
            data_dir,
            expected,
            args.runs,
            args.warmup,
            args.timeout,
            mem_limit_kb,
            args.keep_going,
        )
        if summary is None:
            if not args.keep_going:
                return 1
            continue
        results.append(summary)

    if not results:
        return 1
    table = format_table(results)
    print()
    print(table)

    stamp = time.strftime("%Y-%m-%dT%H:%M:%S")
    payload = {
        "label": args.label,
        "profile": args.profile,
        "engine": args.engine,
        "marran": version or marran,
        "timestamp": stamp,
        "host": os.uname().nodename,
        "platform": sys.platform,
        "runs": args.runs,
        "warmup": args.warmup,
        "mem_limit_mib": args.mem_mib,
        "results": results,
    }
    json_path = args.json
    markdown_path = args.markdown
    if json_path:
        os.makedirs(os.path.dirname(os.path.abspath(json_path)), exist_ok=True)
        with open(json_path, "w", encoding="utf-8") as handle:
            json.dump(payload, handle, indent=2, ensure_ascii=False)
            handle.write("\n")
        print(f"wrote {json_path}")
    if markdown_path:
        os.makedirs(os.path.dirname(os.path.abspath(markdown_path)), exist_ok=True)
        with open(markdown_path, "w", encoding="utf-8") as handle:
            handle.write(f"# stdlib benchmark {args.label}\n\n")
            handle.write(f"- profile: `{args.profile}`\n")
            handle.write(f"- marran: `{version or marran}`\n")
            handle.write(f"- timestamp: `{stamp}`\n\n")
            handle.write(table + "\n")
        print(f"wrote {markdown_path}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
