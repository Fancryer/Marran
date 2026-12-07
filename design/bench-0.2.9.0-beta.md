# Performance 0.2.9.0-beta — TROLL against the interpreter

Status: **measurements for the beta stage**, 2026-12-07.  The stage ships the
loader and the first TROLL subset; it changes no syntax, no static semantics
and no observable behaviour.  This note measures what the stage costs and what
it buys.

## 0. How the numbers were taken

- The beta binary is a plain `-O2` build of this tree
  (`stack build --force-dirty --ghc-options=-O2 -j2`); `--fast` numbers are not
  representative and are not used.
- The `0.2.8.6` baseline is a clean worktree of tag `v0.2.8.6`, built the same
  way, measured in the same session as the beta binary.
- `bench/compare.py` runs the same workload alternately on the two engines of
  one binary, one process at a time, and reverses the order between rounds, so
  a slow phase of the machine hits both sides.  3 samples and one warm-up;
  wall, CPU and peak RSS come from the child's own `wait4`.
- `bench/vm_probe.py` generates a program made only of constructs the beta
  generator compiles, runs it through both engines and refuses to report if
  the output differs.  The probe is a chain of dependent `val` bindings, which
  is the only way to make a large program in the beta subset: recursion,
  closures, arrays and effects are not compiled yet.
- Every sample must print the expected `RESULT ...` line, so a run that does
  less work fails instead of looking fast.
- **Absolute wall times on this machine drift by tens of percent between
  sessions** (background processes, frequency scaling).  The same beta binary
  measured `grep` at 17.1 s and at 24.0 s within an hour.  Only ratios taken
  alternately in one session are used below; the absolute columns are there
  for scale.

## 1. What the default `run` does in beta

The generator decides per declaration, but execution is still all-or-nothing
per program: TROLL runs the entry unit only when its `main` was compiled, and
otherwise the whole program goes to the interpreter.  Every realistic workload
in `bench/programs` uses records, `match`, arrays or the standard library, so
`main` is not compiled:

| workload | `build` summary |
|---|---|
| weblog | 239 interpreted, 2 compiled |
| events | 255 interpreted, 3 compiled |
| sales | 230 interpreted, 2 compiled |
| grep | 198 interpreted, 3 compiled |
| encoding | 204 interpreted, 3 compiled |
| walk | 249 interpreted, 3 compiled |

In every one of them `main` is in the interpreted set.  So `run` performs the
front end, builds the BAMSE archives in memory, finds that the entry unit has
no compiled `main`, and interprets the program.  The cost of beta on a
realistic program is therefore exactly the cost of that in-memory build.

## 2. Realistic workloads: the price of the fallback

`bench/compare.py --profile tiny --runs 3`, both engines of the beta binary:

| workload | vm wall | interpreter wall | vm/interpreter | vm CPU | interpreter CPU | vm RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 0.690 s | 0.623 s | 1.11x | 1.009 s | 0.957 s | 64 MiB | 65 MiB |
| events | 1.059 s | 0.924 s | 1.15x | 1.547 s | 1.387 s | 74 MiB | 77 MiB |
| sales | 0.806 s | 0.724 s | 1.11x | 1.163 s | 1.102 s | 69 MiB | 76 MiB |
| grep | 17.410 s | 17.092 s | 1.02x | 25.055 s | 24.745 s | 61 MiB | 62 MiB |
| encoding | 2.295 s | 2.278 s | 1.01x | 3.510 s | 3.431 s | 189 MiB | 189 MiB |
| walk | 0.252 s | 0.252 s | 1.00x | 0.377 s | 0.348 s | 47 MiB | 47 MiB |
| **geomean** | | | **1.06x** | | | | |

The overhead is the in-memory build: 20–140 ms depending on the number of
declarations in the program and its imports.  On the small workloads that is
10–15 %, on the larger ones 1–2 %.  Peak RSS is within a few MiB; the archive
tables are not retained after the decision to fall back.

The CPU time of both engines is above wall time because the executable runs
with `-N`; the parallel collector is part of both paths and is not a beta
change.

## 3. The interpreter path did not regress

The same six workloads, `v0.2.8.6` against the beta binary's `--interpreter`
path, alternated per round:

| workload | `v0.2.8.6` | `0.2.9.0-beta` | beta/0.2.8.6 | `v0.2.8.6` CPU | beta CPU | `v0.2.8.6` RSS | beta RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 0.553 s | 0.569 s | 1.03x | 0.817 s | 0.831 s | 64 MiB | 66 MiB |
| events | 0.853 s | 0.819 s | 0.96x | 1.312 s | 1.293 s | 78 MiB | 77 MiB |
| sales | 0.703 s | 0.703 s | 1.00x | 1.062 s | 1.079 s | 74 MiB | 74 MiB |
| grep | 23.900 s | 24.268 s | 1.02x | 33.693 s | 34.091 s | 61 MiB | 62 MiB |
| encoding | 3.694 s | 3.594 s | 0.97x | 5.402 s | 5.265 s | 187 MiB | 188 MiB |
| walk | 0.352 s | 0.352 s | 1.00x | 0.508 s | 0.515 s | 46 MiB | 48 MiB |
| **geomean** | | | **1.00x** | | | | |

Within ±4 % per workload, 1.00x geomean.  This is what the source says as well:
between the two tags the evaluator changed only by extracting `runTop` and
exporting the shared runtime API (AB1); the evaluation rules are the same.

## 4. The subset itself: TROLL against the interpreter

The probe program is a single `main` with a chain of dependent bindings, each
one a call to a two-line helper or to `if`, and a few string natives at the end.
It is compiled completely (`build`: 0 interpreted, 4 compiled), so the two
engines run the same program and the measurement is the evaluator.

| steps | TROLL | interpreter | TROLL/interpreter | TROLL per step | interpreter per step | TROLL RSS | interpreter RSS |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 5 000 | 2.07 s | 5.71 s | 0.36x | 0.41 ms | 1.14 ms | 153 MiB | 154 MiB |
| 10 000 | 2.99 s | 12.86 s | 0.23x | 0.30 ms | 1.29 ms | 279 MiB | 280 MiB |
| 20 000 | 9.41 s | 71.10 s | 0.13x | 0.47 ms | 3.56 ms | 535 MiB | 535 MiB |

Both engines print the same bytes.  TROLL is already 2.8–7.6 times faster on
its subset, and its cost per step stays roughly flat while the interpreter's
grows sharply once the chain passes about ten thousand bindings.  Memory is
linear for both: the source is 600 KB and the environment of a 20 000-binding
program is 535 MiB.

The interpreter's growth is not something beta introduced: the same probe on
the `v0.2.8.6` binary takes 3.6 s, 25.9 s and 163.6 s for 5 000, 10 000 and
20 000 steps (single samples, same machine, not alternated).  The ratio
between the engines is the part to trust here; the absolute numbers are
exposed to the drift described in §0.  A 20 000-step run of the interpreter
also reproduced at 146 s in one session and 71 s in the next, which is why the
table above uses the clean session.

The shape of the probe is deliberately pathological.  A dependency chain
20 000 bindings deep is not what a user writes; in beta it is only what the
compiled subset can express at scale, since recursion is rejected.  The result
therefore says something about the two evaluators, not about typical programs:
where TROLL applies, it is already the faster of the two.

## 5. What this means for the stage ladder

- Beta costs real programs 6 % wall time (geomean) and changes nothing else:
  stdout, stderr, exit code, diagnostics and the final value are the
  interpreter's, because the interpreter runs them.
- The interpreter path itself is unchanged: 1.00x geomean against `v0.2.8.6`.
- TROLL is faster than the interpreter on the subset, but the subset is the
  limit, not the VM.  Gamma (laziness, closures, collections) and delta
  (effects, handlers) widen it.
- Per-declaration fallback (Q30 c, AB8) is the next change that makes the VM
  visible on realistic programs: with it a workload whose `main` is interpreted
  can still run its compiled declarations on TROLL, instead of falling back for
  the whole program.  Until then the six workloads above measure the fallback
  price and nothing about TROLL.
- The interpreter's deep-chain behaviour is worth a separate look; it predates
  the VM and is not a release gate for `0.2.9.0`.
