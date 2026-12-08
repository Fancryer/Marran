# Performance 0.2.9.0-gamma — TROLL against the interpreter

Status: **measurements for the gamma stage**, 2026-12-08.  The stage ships
laziness (deferred applications and snapshots), closures and partial
application, arrays, pairs, records, enumerations, `match` and recursion; it
changes no syntax, no static semantics and no observable behaviour.  This note
measures what the stage costs on real programs and what the wider subset buys.

## 0. How the numbers were taken

- The gamma binary is a plain `-O2` build of this tree
  (`stack build --force-dirty --ghc-options=-O2 -j2`); `--fast` numbers are not
  representative and are not used.
- The `0.2.8.6` baseline is a clean worktree of tag `v0.2.8.6`, built the same
  way, measured in the same session as the gamma binary.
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
- `bench/vm_probe.py` generates a program made only of constructs the gamma
  generator compiles, runs it through both engines and refuses to report if
  the output differs.  Three shapes are used: `chain` is the beta program, a
  dependency chain of `val` bindings, which is the only way to make a large
  beta program; `loop` builds an enumeration by direct recursion and folds it
  with a tail `match`; `tail` is the bare tail-recursive counter.  The last two
  exercise `TAILCALL`, `MATCH` and `CASEFIELD`, which beta could not compile.
  Unlike `compare.py` the probe measures one engine after the other instead of
  interleaving them, so its ratio is the least stable of the ones quoted here.
- Every sample must print the expected `RESULT ...` line, so a run that does
  less work fails instead of looking fast.
- **Absolute wall times drift by tens of percent between sessions** (background
  processes, frequency scaling).  Only ratios taken in one session are used
  below; the absolute columns are there for scale.

## 1. What the default `run` does in gamma

`build` decides per declaration, but execution is still all-or-nothing per
program: TROLL runs the linked image only when its entry block is present, and
otherwise the whole program goes to the interpreter.  Every realistic workload
in `bench/programs` uses effects, handlers and the standard library, so no
version of the compiled subset of this stage can compile their `main`:

| workload | `build` summary |
|---|---|
| weblog | 212 interpreted, 29 compiled |
| events | 222 interpreted, 35 compiled |
| sales | 204 interpreted, 28 compiled |
| grep | 172 interpreted, 28 compiled |
| encoding | 179 interpreted, 27 compiled |
| walk | 223 interpreted, 29 compiled |

The counts are the same as in beta: gamma compiles more of a program, but these
mains go through operations and handlers, which stay with the interpreter
until delta, and an interpreted `main` keeps the run entirely interpreted.
The cost of gamma on a realistic program is therefore the cost of reading,
verifying and linking the tree, as it was in beta.

## 2. Realistic workloads: the price of the fallback

`bench/compare.py --profile tiny --runs 3`, both engines of the gamma binary:

| workload | vm wall | interpreter wall | vm/interpreter | vm CPU | interpreter CPU | vm RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 0.572 s | 0.572 s | 1.00x | 0.863 s | 0.832 s | 66 MiB | 65 MiB |
| events | 0.907 s | 0.975 s | 0.93x | 1.349 s | 1.388 s | 79 MiB | 77 MiB |
| sales | 0.739 s | 0.706 s | 1.05x | 1.096 s | 1.071 s | 77 MiB | 76 MiB |
| grep | 25.681 s | 25.769 s | 1.00x | 35.234 s | 35.382 s | 63 MiB | 63 MiB |
| encoding | 3.641 s | 3.641 s | 1.00x | 5.322 s | 5.318 s | 188 MiB | 188 MiB |
| walk | 0.387 s | 0.370 s | 1.05x | 0.589 s | 0.523 s | 48 MiB | 45 MiB |
| **geomean** | | | **1.00x** | | | | |

The difference is the artifact path: `run` parses the index, reads and checks
every unit, links the image, and then finds that it has no entry block.  That
is a fixed cost, and on these programs, which take from a third of a second to
half a minute, it is inside the session's noise.  The per-workload ratios
scatter from 0.93x to 1.05x; the geomean is 1.00x, and the interpreter is the
engine that actually runs in every case.  Peak RSS is within a few MiB.  The
CPU time of both engines is above wall time because the executable runs with
`-N`; the parallel collector is part of both paths and is not a gamma change.

## 3. The interpreter path did not regress

The same six workloads, `v0.2.8.6` against the gamma binary's `--interpreter`
path, alternated per round:

| workload | `v0.2.8.6` | `0.2.9.0-gamma` | gamma/0.2.8.6 | `v0.2.8.6` CPU | gamma CPU | `v0.2.8.6` RSS | gamma RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 0.521 s | 0.554 s | 1.06x | 0.772 s | 0.798 s | 64 MiB | 66 MiB |
| events | 0.840 s | 0.890 s | 1.06x | 1.242 s | 1.316 s | 74 MiB | 77 MiB |
| sales | 0.705 s | 0.705 s | 1.00x | 1.017 s | 1.027 s | 74 MiB | 75 MiB |
| grep | 21.473 s | 22.483 s | 1.05x | 29.947 s | 31.302 s | 61 MiB | 63 MiB |
| encoding | 2.799 s | 2.799 s | 1.00x | 4.135 s | 4.175 s | 181 MiB | 190 MiB |
| walk | 0.302 s | 0.302 s | 1.00x | 0.405 s | 0.421 s | 45 MiB | 46 MiB |
| **geomean** | | | **1.03x** | | | | |

The geomean is 1.03x, and beta measured 0.97x against the same baseline in an
earlier session; both are inside the ±4 % band of the quiet session quoted in
the beta note.  The source says the same: between the two tags the evaluator
gained one `Value` constructor, `VDefer`, which appears only as an extra case
in the chase loop and in `forceValue`, and gamma's `match` increment made
`forceValue` descend into an aggregate that already was a value.  No evaluation
rule changed, and every one of the six workloads prints the same bytes.

## 4. The subset itself: TROLL against the interpreter

### 4.1 The beta chain

The probe from beta, unchanged: a chain of 10 000 dependent `val` bindings,
each a call to a two-line helper or to `if`, and a few string natives at the
end.  It is compiled completely, so the measurement is the evaluator.

| steps | TROLL | interpreter | TROLL/interpreter | TROLL per step | interpreter per step | TROLL RSS | interpreter RSS |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 000 | 12.94 s | 43.14 s | 0.30x | 1.29 ms | 4.31 ms | 286 MiB | 286 MiB |

Both engines print the same bytes, and both hold the whole chain, so memory is
the same and linear; only the evaluator differs.

### 4.2 A bare tail loop

`tail` is a counter that recurses through a `match` and returns the
accumulator, so its only cost is one iteration:

| steps | TROLL | interpreter | TROLL/interpreter | TROLL RSS | interpreter RSS |
|---:|---:|---:|---:|---:|---:|
| 20 000 | 0.118 s | 0.320 s | 0.37x | 34 MiB | 88 MiB |
| 200 000 | 0.722 s | 2.786 s | 0.26x | 52 MiB | 730 MiB |

The 200 000-step loop is a `TAILCALL` in the disassembly, so the machine's frame
stack does not grow; the interpreter trampolines the same call (0.2.8.6), so
neither engine keeps a frame per step.  Peak RSS is the high-water mark of the
collector, not live data: the interpreter allocates far more per iteration, so
its heap grows faster, and the gap widens with the loop.

### 4.3 Recursion through an enumeration

`loop` adds the shapes gamma brought together: `build` recurses directly to
construct a list of `Cons` cells, `count` recurses through a `match` on an
integer, and `total` folds the list with a tail `match`:

| steps | TROLL | interpreter | TROLL/interpreter | TROLL RSS | interpreter RSS |
|---:|---:|---:|---:|---:|---:|
| 2 000 | 0.102 s | 0.152 s | 0.67x | 34 MiB | 38 MiB |
| 20 000 | 0.303 s | 0.622 s | 0.49x | 45 MiB | 101 MiB |
| 200 000 | 2.568 s | 5.825 s | 0.44x | 149 MiB | 669 MiB |

Part of both times is `build`, which is deliberately not a tail call: it
returns a 200 000-cell list.  Memory is linear for both engines because the
list is live until `total` folds it, and both hold one list cell per element;
the difference is the per-iteration cost, not the shape of the data.

## 5. What this means for the stage ladder

- Gamma costs real programs nothing measurable: 1.00x geomean wall time, and
  stdout, stderr, exit code, diagnostics and the final value are the
  interpreter's, because the interpreter runs them.
- The interpreter path itself is unchanged within the session's noise (§3):
  1.03x geomean against `v0.2.8.6`, against beta's 0.97x, and the source adds
  only one `Value` constructor and a descent in `forceValue` on paths these
  workloads take when they print an aggregate.
- TROLL is 1.5 to 3.8 times faster than the interpreter on the gamma subset and
  uses less memory, but the subset is still the limit.  Effects and handlers
  are what stand between the subset and the six workloads: their `main` calls
  operations, and an operation in the body still keeps the declaration with the
  interpreter.  That is the delta increment.
- The boundary still has one direction: compiled code calls interpreted
  declarations (Q30 c, AB8), not the other way round (A3 i).  A realistic
  workload therefore measures the fallback price and nothing about TROLL until
  delta makes its `main` compilable, or until the reverse direction lands.
- The probe is no longer pathological in the way the beta chain was: a
  200 000-step recursive fold is a shape a user can write, and it is the one
  where the machine is most clearly ahead.  Unlike the beta chain, its memory
  does not depend on writing a 600 KB source file to express the work.
