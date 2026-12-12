#!/usr/bin/env python3
"""Differential check of the benchmark programs.

Every workload under ``bench/programs`` is run twice on the same inputs: once
through the shipped path (``build`` then TROLL) and once through the
interpreter (``--interpreter``).  The two runs must agree byte for byte in
stdout, stderr and exit code, and the ``EVENTS:`` lines the machine prints under
``MARRAN_CHECK_EVENTS=1`` must agree too.  The ``RESULT`` line is also compared
with the deterministic expectation from ``gen.py``, so a run that silently does
less work fails here as well.

The script also checks what TROLL actually executes.  ``build`` lists every
declaration it leaves to the interpreter (AO1); an entry in that list is
legitimate when the declaration has no Mårran body to compile: it is a name the
unit imports, an ``@native`` import (the native is the implementation), or an
enum constructor.  A function *body* that stays uncompiled is a regression, and
so is a ``main`` that the build does not compile.

Usage:
    python3 bench/diff.py --marran path/to/marran-exe
    python3 bench/diff.py --profile tiny --gen
    python3 bench/diff.py --workload ledger --keep

The differential is about behaviour, not speed; ``bench/run.py`` measures.
"""

from __future__ import annotations

import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile

BENCH = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(BENCH)
sys.path.insert(0, BENCH)
import run as bench  # noqa: E402  (the workload table and helpers live there)


def data_dir_for(profile: str, explicit: str | None) -> str:
    if explicit is not None:
        return os.path.abspath(explicit)
    if profile == "default":
        return bench.DATA
    return os.path.join(BENCH, f"data-{profile}")


PROFILES = ["tiny", "small", "default", "large"]
KEEP = False


# --- reading a dump -------------------------------------------------------

UNIT_RE = re.compile(r"^unit (.+)$", re.M)
SECTION_RE = re.compile(r"^(exports|imports|globals|enums|tuples) ", re.M)
EXPORT_RE = re.compile(r"^  (\w+) (\S+) -> #(\d+)( \(not compiled\))?$", re.M)
IMPORT_RE = re.compile(r"^  (\S+) (\w+) (\S+)$", re.M)
CASE_RE = re.compile(r"^    case (\w+)", re.M)


def section(text: str, name: str) -> str:
    """The body of one table section of a dump."""
    start = text.find(f"\n{name} ")
    if start < 0:
        return ""
    start += 1
    next_header = SECTION_RE.search(text, start + len(name))
    end = next_header.start() if next_header else len(text)
    return text[start:end]


def dump_unit(marran: str, path: str) -> str:
    done = subprocess.run(
        [marran, "dump", "bamse", path], capture_output=True, text=True, check=False
    )
    if done.returncode != 0:
        raise SystemExit(f"dump bamse {path} failed: {done.stderr.strip()}")
    return done.stdout


class Unit:
    def __init__(self, text: str) -> None:
        found = UNIT_RE.search(text)
        self.path = found.group(1) if found else "?"
        self.exports = [
            (kind, name, flag != "")
            for kind, name, _target, flag in EXPORT_RE.findall(section(text, "exports"))
        ]
        self.imports = {
            (unit, kind, name)
            for unit, kind, name in IMPORT_RE.findall(section(text, "imports"))
        }
        self.cases = set(CASE_RE.findall(section(text, "enums")))


def native_names(source: str) -> set[str]:
    """The names an ``import @native`` list brings in.

    ``@native`` declarations have no Mårran body: the native is the whole
    implementation, so ``build`` cannot compile them and must not be expected
    to.
    """
    names: set[str] = set()
    for body in re.findall(r"import\s+@native[^\[]*\[(.*?)\]", source, re.S):
        tokens = [token for token in re.split(r"[\s,]+", body) if token]
        index = 0
        while index < len(tokens):
            if tokens[index] == "as":
                index += 2
                continue
            names.add(tokens[index])
            index += 1
    return names


def imported_names(source: str) -> set[str]:
    """Every local name an ``import`` list brings in, including aliases.

    ``walk`` imports ``set [empty as set_empty]``; the archive's import table
    names the declaration by its canonical name, so the local spelling
    ``set_empty`` only appears in the source.  An export with no compiled body
    and one of these names is the imported declaration, not a fallback.
    """
    names: set[str] = set()
    for match in re.finditer(r"import\s+([^\[]+)\[(.*?)\]", source, re.S):
        if match.group(1).strip().startswith("@native"):
            continue
        tokens = [token for token in re.split(r"[\s,]+", match.group(2)) if token]
        index = 0
        while index < len(tokens):
            if tokens[index] == "as" and index + 1 < len(tokens):
                names.add(tokens[index + 1])
                index += 2
            else:
                names.add(tokens[index])
                index += 1
    return names


def source_of(unit: Unit, workdir: str, local: str) -> str | None:
    if unit.path == os.path.basename(local):
        candidates = [os.path.join(workdir, unit.path)]
    else:
        candidates = [os.path.join(ROOT, unit.path)]
    for path in candidates:
        if os.path.isfile(path):
            with open(path, "r", encoding="utf-8", errors="replace") as handle:
                return handle.read()
    return None


def compile_gate(marran: str, workdir: str, local: str) -> tuple[list[str], int, int]:
    """Return (problems, interpreted, compiled) for one build tree."""
    build_dir = os.path.join(workdir, ".marran", "bamse")
    if not os.path.isdir(build_dir):
        return ([f"no build directory at {build_dir}"], 0, 0)
    problems: list[str] = []
    interpreted = 0
    compiled = 0
    for name in sorted(os.listdir(build_dir)):
        if not name.endswith(".bamse"):
            continue
        unit = Unit(dump_unit(marran, os.path.join(build_dir, name)))
        source = source_of(unit, workdir, local)
        natives = native_names(source) if source is not None else set()
        local_names = imported_names(source) if source is not None else set()
        imported = {name for _unit, _kind, name in unit.imports}
        for kind, export_name, not_compiled in unit.exports:
            if not not_compiled:
                compiled += 1
                continue
            interpreted += 1
            if kind != "code":
                continue  # a type, an enum, an effect or a row has no body
            if export_name in imported or export_name in local_names:
                continue  # a name the unit takes in; the defining unit has the code
            if export_name in natives:
                continue  # the native is the implementation
            if export_name in unit.cases:
                continue  # a constructor allocates, there is no body
            problems.append(
                f"{unit.path}: function `{export_name}` has no compiled body"
            )
        if os.path.basename(unit.path) == os.path.basename(local):
            main = [flag for kind, name, flag in unit.exports
                    if kind == "code" and name == "main"]
            if not main:
                problems.append(f"{unit.path}: the entry unit exports no `main`")
            elif main[0]:
                problems.append(f"{unit.path}: `main` is not compiled")
    return (problems, interpreted, compiled)


# --- the differential -----------------------------------------------------

def events_lines(stdout: str) -> list[str]:
    return [line for line in stdout.splitlines() if line.startswith("EVENTS:")]


def result_line(stdout: str) -> str | None:
    for line in stdout.splitlines():
        if line.startswith("RESULT "):
            return line
    return None


def compare(name: str, marran: str, spec: dict, data_dir: str, want: str,
            timeout: float) -> list[str]:
    program = os.path.join(bench.PROGRAMS, spec["program"])
    if not os.path.isfile(program):
        return [f"{name}: missing program {program}"]
    args = [os.path.join(data_dir, item) for item in spec["input"]]
    workdir = tempfile.mkdtemp(prefix=f"marr-diff-{name}-")
    local = os.path.join(workdir, os.path.basename(program))
    shutil.copyfile(program, local)
    problems: list[str] = []
    try:
        built = subprocess.run(
            [marran, "build", local], cwd=workdir, capture_output=True, text=True,
            timeout=timeout, check=False,
        )
        if built.returncode != 0:
            message = built.stderr.strip() or built.stdout.strip() or f"exit {built.returncode}"
            return [f"{name}: build failed: {message}"]
        gate, interpreted, compiled = compile_gate(marran, workdir, local)
        problems.extend(f"{name}: {item}" for item in gate)
        print(f"  {name}: {interpreted} interpreted, {compiled} compiled")

        env = dict(os.environ)
        env["MARRAN_CHECK_EVENTS"] = "1"
        runs: dict[str, subprocess.CompletedProcess] = {}
        for engine, extra in (("vm", []), ("interp", ["--interpreter"])):
            command = [marran, *extra, "run", local, "--", *args]
            try:
                runs[engine] = subprocess.run(
                    command, cwd=workdir, capture_output=True, text=True,
                    timeout=timeout, env=env, check=False,
                )
            except subprocess.TimeoutExpired:
                return problems + [f"{name}: the {engine} run exceeded {timeout:.0f}s"]
        vm, interp = runs["vm"], runs["interp"]
        if (vm.returncode, vm.stdout, vm.stderr) != (
            interp.returncode, interp.stdout, interp.stderr
        ):
            problems.append(f"{name}: the engines disagree")
            if vm.returncode != interp.returncode:
                problems.append(
                    f"{name}: exit codes {vm.returncode} and {interp.returncode}")
            if vm.stdout != interp.stdout:
                problems.append(f"{name}: stdout differs")
            if vm.stderr != interp.stderr:
                problems.append(f"{name}: stderr differs")
        for engine, done in (("vm", vm), ("interp", interp)):
            got = result_line(done.stdout)
            if done.returncode != 0:
                message = done.stderr.strip() or f"exit {done.returncode}"
                problems.append(f"{name}: the {engine} run failed: {message}")
            elif got != want:
                problems.append(
                    f"{name}: the {engine} RESULT is not the expected one\n"
                    f"    expected: {want}\n"
                    f"    actual:   {got or '<no RESULT line>'}"
                )
        if events_lines(vm.stdout) != events_lines(interp.stdout):
            problems.append(f"{name}: the EVENTS lines differ")
        if not events_lines(vm.stdout):
            problems.append(f"{name}: no EVENTS line under MARRAN_CHECK_EVENTS=1")
    finally:
        if not KEEP:
            shutil.rmtree(workdir, ignore_errors=True)
        else:
            print(f"  {name}: kept {workdir}")
    return problems


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--marran", default=None,
                        help="marran-exe to test (default: $MARRAN_EXE or PATH)")
    parser.add_argument("--profile", default="tiny", choices=PROFILES)
    parser.add_argument("--data", default=None,
                        help="input directory (default: bench/data-<profile>)")
    parser.add_argument("--gen", action="store_true", help="regenerate inputs first")
    parser.add_argument("--workload", action="append", choices=bench.ORDER,
                        help="check only these")
    parser.add_argument("--timeout", type=float, default=900.0)
    parser.add_argument("--keep", action="store_true",
                        help="keep each build tree and print its path")
    args = parser.parse_args()

    global KEEP
    KEEP = args.keep
    marran = bench.find_marran(args.marran)
    data_dir = data_dir_for(args.profile, args.data)
    bench.ensure_inputs(args.profile, data_dir, args.gen)
    expected = bench.load_expected(data_dir)
    selected = args.workload or bench.ORDER
    print(f"marran: {marran}")
    print(f"profile: {args.profile}, workloads: {', '.join(selected)}")

    problems: list[str] = []
    for name in selected:
        spec = bench.WORKLOADS[name]
        problems.extend(
            compare(name, marran, spec, data_dir, expected[spec["expected"]],
                    args.timeout)
        )
    print()
    if problems:
        for problem in problems:
            print(problem, file=sys.stderr)
        print(f"differential: {len(problems)} problem(s)", file=sys.stderr)
        return 1
    print(f"differential: {len(selected)} workload(s), byte-identical")
    return 0


if __name__ == "__main__":
    sys.exit(main())
