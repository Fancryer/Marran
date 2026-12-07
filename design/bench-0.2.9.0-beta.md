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
  wall, CPU and peak RSS come from the child's own `wait4`.  A VM run needs the
  tree `build` writes, so the harness builds a private copy of the program
  before the measured window; the interpreter run uses the same copy and no
  artifacts.
- §3 compares two binaries instead of two engines of one binary.  It uses the
  same measurement helper, the same alternating order and the same sample
  counts, with the candidate asked for `--interpreter` and the baseline --
  which predates that flag -- run plainly.
- `bench/vm_probe.py` generates a program made only of constructs the beta
  generator compiles, runs it through both engines and refuses to report if
  the output differs.  The probe is a chain of dependent `val` bindings, which
  is the only way to make a large program in the beta subset: recursion,
  closures, arrays and effects are not compiled yet.  Unlike `compare.py` it
  measures one engine after the other instead of interleaving them, so its
  ratio is the least stable of the ones quoted here; §4 says what that looked
  like across sessions.
- Every sample must print the expected `RESULT ...` line, so a run that does
  less work fails instead of looking fast.
- **Absolute wall times on this machine drift by tens of percent between
  sessions** (background processes, frequency scaling).  The same beta binary
  measured `grep` at 17.1 s, 24.0 s, 28.2 s and 39.7 s in different sessions.
  Only ratios taken alternately in one session are used below; the absolute
  columns are there for scale.

## 1. What the default `run` does in beta

`build` writes one BAMSE unit per checking unit plus the index under
`.marran/bamse`, and a default `run` reads that tree: it parses the index,
checks each unit against the index and its embedded sources, compares the
recorded source hashes with the current sources, and links the units into one
image.  A missing or stale tree is not rebuilt silently; `run` reports `E0024`
and asks for `build` (Q25 b).  The front end still runs first, because the
interpreted declarations the image falls back to live in its module
environments.

The generator decides per declaration, but execution is still all-or-nothing
per program: TROLL runs the linked image only when its entry block is present,
and otherwise the whole program goes to the interpreter.  Every realistic
workload in `bench/programs` uses records, `match`, arrays or the standard
library, so `main` is not compiled:

| workload | `build` summary |
|---|---|
| weblog | 239 interpreted, 2 compiled |
| events | 255 interpreted, 3 compiled |
| sales | 230 interpreted, 2 compiled |
| grep | 198 interpreted, 3 compiled |
| encoding | 204 interpreted, 3 compiled |
| walk | 249 interpreted, 3 compiled |

In every one of them `main` is in the interpreted set, so `run` loads and
checks the tree, finds that the image has no entry block, and interprets the
program.  The cost of beta on a realistic program is therefore the cost of
reading, verifying and linking the tree.

The per-declaration decision is conservative in the other direction too: a
declaration whose eager evaluation would perform an imported call or an
operation earlier than the interpreter does, or force a value that still holds
one, is left interpreted, so a compiled caller cannot reorder effects across
the boundary.

## 2. Realistic workloads: the price of the fallback

`bench/compare.py --profile tiny --runs 3`, both engines of the beta binary:

| workload | vm wall | interpreter wall | vm/interpreter | vm CPU | interpreter CPU | vm RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 2.289 s | 2.237 s | 1.02x | 2.894 s | 2.833 s | 66 MiB | 66 MiB |
| events | 1.398 s | 1.280 s | 1.09x | 2.057 s | 1.899 s | 80 MiB | 76 MiB |
| sales | 1.079 s | 1.061 s | 1.02x | 1.530 s | 1.552 s | 74 MiB | 75 MiB |
| grep | 39.695 s | 38.633 s | 1.03x | 51.861 s | 50.737 s | 63 MiB | 63 MiB |
| encoding | 5.887 s | 5.736 s | 1.03x | 7.902 s | 7.809 s | 187 MiB | 184 MiB |
| walk | 0.489 s | 0.524 s | 0.93x | 0.686 s | 0.726 s | 45 MiB | 47 MiB |
| **geomean** | | | **1.02x** | | | | |

The difference is the artifact path: `run` parses the index, reads and checks
every unit, links the image, and then finds that it has no entry block.  That is
a fixed cost of tens to a hundred milliseconds, which on these programs is a
percent or two of the interpreter's own run.  The per-workload ratios scatter
from 0.93x to 1.09x, more than that fixed cost alone would explain; it is the
session drift of §0 showing through, measured on programs that take from half a
second to forty.  The geomean is 1.02x, and the interpreter is the engine that
actually runs in every case.  Peak RSS is within a few MiB, and the checked tree
is not retained after the decision to fall back.

The CPU time of both engines is above wall time because the executable runs
with `-N`; the parallel collector is part of both paths and is not a beta
change.

## 3. The interpreter path did not regress

The same six workloads, `v0.2.8.6` against the beta binary's `--interpreter`
path, alternated per round:

| workload | `v0.2.8.6` | `0.2.9.0-beta` | beta/0.2.8.6 | `v0.2.8.6` CPU | beta CPU | `v0.2.8.6` RSS | beta RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 2.282 s | 2.367 s | 1.04x | 2.852 s | 3.029 s | 64 MiB | 66 MiB |
| events | 3.641 s | 3.623 s | 0.99x | 4.617 s | 4.622 s | 78 MiB | 77 MiB |
| sales | 2.064 s | 1.727 s | 0.84x | 2.736 s | 2.264 s | 74 MiB | 74 MiB |
| grep | 39.034 s | 39.437 s | 1.01x | 51.091 s | 51.705 s | 62 MiB | 62 MiB |
| encoding | 5.469 s | 5.554 s | 1.02x | 7.463 s | 7.534 s | 187 MiB | 185 MiB |
| walk | 0.385 s | 0.369 s | 0.96x | 0.548 s | 0.521 s | 46 MiB | 48 MiB |
| **geomean** | | | **0.97x** | | | | |

The interpreter is the same engine in both columns: the geomean is 0.97x and
the per-workload ratios scatter from 0.84x to 1.04x, which is less than the
spread of the three samples of `sales` alone (1.0 s to 2.8 s in this session).
An earlier, quieter session measured the same comparison at 1.00x with ±4 % per
workload.  The source says the same: between the two tags the evaluator gained
one `Value` constructor, `VDefer`, which appears only as an extra case in the
chase loop, in `forceValue`, in `freezeCell` and in the immutability check; no
evaluation rule changed.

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

Both engines print the same bytes.  In this session TROLL is 2.8–7.6 times
faster on its subset, and its cost per step stays roughly flat while the
interpreter's grows sharply once the chain passes about ten thousand bindings.
Memory is linear for both: the source is 600 KB and the environment of a
20 000-binding program is 535 MiB.

The size of the advantage is not a constant.  The same 5 000-step probe measured
2.07 s against 5.71 s in this session and 8.30 s against 12.67 s in a later one
where the machine was running at a load average near five (two samples after a
warm-up): 0.36x and 0.66x.  Both engines slow down on a busy machine, and the
probe measures them one after the other rather than interleaved, so the ratio
drifts with the session in a way the ratios of §2 and §3 do not.  What survives
both sessions is the shape: TROLL is faster on its subset, and in the clean
session the gap widens with the depth of the chain, because the interpreter's
cost per binding grows and TROLL's does not.

The interpreter's growth is not something beta introduced: the same probe on
the `v0.2.8.6` binary takes 3.6 s, 25.9 s and 163.6 s for 5 000, 10 000 and
20 000 steps (single samples, same machine, not alternated).  The ratio between
the engines is the more stable part of such a run; the absolute numbers are
exposed to the drift described in §0.  A 20 000-step run of the interpreter also
reproduced at 146 s in one session and 71 s in the next, which is why the table
above uses the clean session.

The shape of the probe is deliberately pathological.  A dependency chain
20 000 bindings deep is not what a user writes; in beta it is only what the
compiled subset can express at scale, since recursion is rejected.  The result
therefore says something about the two evaluators, not about typical programs:
where TROLL applies, it is already the faster of the two.

## 5. What this means for the stage ladder

- Beta costs real programs 2 % wall time (geomean) and changes nothing else:
  stdout, stderr, exit code, diagnostics and the final value are the
  interpreter's, because the interpreter runs them.
- The interpreter path itself is unchanged: 0.97x geomean against `v0.2.8.6`,
  well inside the session's own noise.
- TROLL is faster than the interpreter on the subset, but the subset is the
  limit, not the VM.  Gamma (laziness, closures, collections) and delta
  (effects, handlers) widen it.
- The boundary has one direction in beta: compiled code calls interpreted
  declarations (Q30 c, AB8), so a compiled `main` can leave a whole library to
  the interpreter.  The opposite direction, interpreted code calling a compiled
  declaration, is the next change that makes the VM visible on realistic
  programs: without it a workload whose `main` is interpreted runs entirely on
  the interpreter, and the six workloads above measure the fallback price and
  nothing about TROLL.
- The interpreter's deep-chain behaviour is worth a separate look; it predates
  the VM and is not a release gate for `0.2.9.0`.
