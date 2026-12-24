# Performance 0.2.9.0-zeta — the compiled subset on the whole suite

Status: **measurements for the zeta stage**, 2026-12-12.  Zeta is the last stage
of `0.2.9.0`: delta added effects, handlers and `resume`, epsilon compiled the
whole suite, and zeta is the performance pass and this report.  It changes no
syntax, no static semantics and no evaluated value; the two visible changes
are a diagnostic counter aligned with TROLL's and a loader that prefers a stdlib
file on disk (§1).  The compiled subset only grows.  What this note measures is
what the two engines cost now that TROLL — not the interpreter — is the engine
that runs every benchmark program and every suite program.

## 0. How the numbers were taken

- The binary is a plain `-O2` build of this tree
  (`stack build --ghc-options=-O2 -j2`); `--fast` numbers are not representative
  and are not used.  The numbers were taken while the tree still reported
  `0.2.9.0-epsilon`; the release step that ends the stage sets the banner and
  the artifacts to `0.2.9.0`, and zeta is the last stage of that line, not a new
  suffix.
- `bench/compare.py --profile tiny|small --runs 3` runs the same workload
  alternately on the two engines of one binary, one process at a time, and
  reverses the order between rounds.  There is one warm-up; wall, CPU and peak
  RSS come from the child's own `wait4`.  A TROLL run needs the tree `build`
  writes, so the harness builds a private copy of the program before the
  measured window; the interpreter run uses the same copy.  Every sample must
  print the expected `RESULT ...` line.
- `bench/vm_probe.py` generates a program made only of the constructs the
  generator compiles, builds it once outside the samples, runs both engines and
  refuses to report if their stdout differs.  The deliverable of the probe is
  one loop whose shape is the construct under test.
- The regex numbers come from the interpreter on `bench/programs/grep.marr`
  over `bench/data-tiny/corpus.txt`, with the stdlib's `regex.marr` beside the
  program replaced by the `HEAD` copy and then by the working copy.  A stdlib
  module on disk now wins over the embedded copy, so this measures the file;
  wall is the median of three runs, allocation and residency come from one
  `+RTS -s` run.
- **Absolute wall times drift by tens of percent between sessions.**  Only
  ratios taken in one session are used; absolute columns are there for scale.
  The machine was shared and loaded around 2.5 during the session.

## 1. What zeta changed

The pass has one algorithmic change in the checker, one in the standard
library, one loader rule, one counter alignment, two quadratic passes in the
archive path, one archive parse fewer per run, one dispatch loop in the
evaluator, one cached field order in the record environment, and one fused
integer primitive.  None of them touches a language rule.

- **A literal's elements are inferred in linear time.**  The checker collected
  the typed entries of an array literal with `accEntries <> [entry]` inside the
  fold, so every element copied the prefix: a literal of *n* elements cost
  *n²*.  The entries are now accumulated in reverse and flipped once.  `check`
  of a 10 000-element literal went from 1.43 s to 0.35 s, and the `defer` probe
  below (a literal of 20 000 calls) went from 7.06 s to 1.97 s on the
  interpreter.  The entries keep their source order, so this is a pure change
  of representation.
- **The regex engine reads its program in one slice.**  `Arrays.drop` was not
  used by the engine; it walked the prefix of the program for every opcode,
  every operand and every class range, and `find_all`/`replace` re-dropped the
  string for each match.  The engine now reads an instruction with one
  `drop`, scans a class from the suffix that starts at its ranges, and
  `matches` stops at the first completed thread instead of running the
  leftmost-longest search to the end.  `Regex = #{val source String; val program
  [Int]}`, the program encoding and the public effect rows are unchanged; the
  new names are private helpers (`Instr`, `instr`, `class_ranges_has`,
  `has_match`, `any_match_bool`) and the public operations are the ones they
  were.
- **The loader prefers a stdlib module on disk.**  `Loader.loadAll` used the
  map embedded in the binary first, so an edited `app/stdlib/*.marr` — and a
  benchmark that copies one beside its program — measured the last build
  instead of the tree.  A file that exists now wins; the embedded copy is the
  fallback.  A regression test writes `app/stdlib/ordering.marr` into a
  temporary project and checks that it is the one that is used.
- **`snapshot-read` counts one read per `var` cell.**  The interpreter logged
  `EvSnapRead` per binding occurrence, TROLL per cell of the snapshot, and the
  `snapshot` workload's `EVENTS:` line differed.  `snapshotEnv` now takes a
  `countReads` flag: a snapshot of a binding logs one read per `var` cell it
  copies, memo-aware; a frozen thunk's environment is copied without counting,
  while a frozen closure counts its captures as `freezeCapture` does.  The
  evaluated values were already equal; this aligns the counter with TROLL and
  the line is byte-identical again.
- **Parsing a unit is linear in its size.**  `parseInstructions` checked
  `length ws >= count` for every instruction, where `ws` is *the rest of the
  unit's word stream*; a block with many instructions therefore walked the
  whole stream once per instruction.  The check now looks at the slice
  `splitAt` returned, which is at most three words.  `dump bamse --check` of a
  2.2 MB unit with a 20 000-element literal: 5.7 s → 0.33 s.  A TROLL `run`
  used to parse the unit twice (verification, then linking), so the same
  program's startup fell from 13.0 s to 1.7 s; the second parse is gone as well
  (next bullet), against 1.4 s for the interpreter at that point.
- **A unit's constant table is assembled in linear time.**  `assembleUnit`
  deduplicated the sorted constant list with `nubBy (==)`, which compares every
  constant with every later one, and every `CONST` operand found its entry with
  `lookup` on the same list.  The list is now deduplicated by adjacent equality
  and the operand resolves through a `Map` keyed by the sort key.  `build` of
  the same program: 13.5 s → 3.6 s, and the four sizes 2 500 / 5 000 / 10 000 /
  20 000 now take 184 / 398 / 1 096 / 3 572 ms.  The archive order is
  unchanged — the differential below is byte-identical.
- **A unit is parsed once per run.**  `loadTree` verified every archive with
  `verifyUnitsAt`, which read and parsed each file, and then read and parsed the
  files again to link them.  `readVerifiedUnitsAt` hands the check's own archive
  back, so the link consumes the verified bytes; `dump bamse --check` still
  calls the checking form.
- **The evaluator leaves the monadic tower for simple instructions.**  `exec`
  used to take `codeAt`, `setSpanAt` and the trace hook out of `Interp` — a
  `ContT` over `ExceptT` over `StateT` — before it even looked at the opcode, so
  every instruction paid for several binds and their closures.  The
  instructions that only move values and the program counter — no allocation,
  no raise, no handler or native — now run in a plain recursive loop and
  re-enter `Interp` only when the next instruction needs it: `NOP`, `MATCH`,
  `DUP`, `SWAP`, `JUMP`, `LOADLOCAL`, `STORELOCAL`, `LOADCAP` at depth 0, a
  `CLOSURE` that captures nothing, a `CALL`/`TAILCALL` whose callee is a block
  of exactly the arity with its arguments already addresses, and a `RETURN` to a
  caller or the host.  Every guard is conservative: an operand or a stack
  shape the loop does not understand falls back to the old path, which reports
  it exactly as before.  A traced run takes
  the old path, so `--vm-trace` still lists every instruction, and a slow
  instruction still sets the span before it can fail, so a diagnostic names the
  same source position.
- **A record read indexes the field instead of walking it.**  `FIELDGET` used
  to take `Map.elems env.bindings` and drop the prefix up to the field's index,
  so every read of a record allocated a list of the record's fields.  A scope
  now caches that vector beside the bindings; the first compiled read builds
  it in the map's own name order (`Map.elems`), and `modifyEnv` clears it
  whenever a binding changes.  The read is then a vector index with a bounds
  check, and the map is not walked.  `CASEFIELD` needs no change: an enum's
  fields are already a list in the value and `drop` walks it without
  allocating.
- **A saturated integer call is one instruction.**  `+`, `-`, `*` and the
  integer comparisons are natives, so a compiled call looked the native up in
  the root scope, allocated a `VPartial` for the first argument and only then
  ran the body that forces both operands and allocates the result.  The
  emitter now selects a fused `IADD`/`ISUB`/`IMUL`/`IEQ`/`ILT`/… when the call
  is saturated and not delayed, and the instruction does the body itself: same
  left-to-right forcing through the interpreter's own reader, same shape check
  and message, same fresh result cell.  A partial or delayed call keeps
  `NATIVE`, because its `VPartial` cell and its deferral are values a program
  can see.  §7.1 has the rule, the rejected alternative and the gates.
- **The bench set grew to eleven.**  The six gamma workloads are joined by
  `ledger` (a CSV fold with a mutable book, a nested path write and a closure
  over a `var` binding), `snapshot` (an `imm` copy of a `var` book, forced
  after more updates), `pipeline` (a chain of closures and partial
  applications), `typed` (nested records read through typed fields) and
  `queens` (N-queens by backtracking).  `bench/gen.py` generates every input
  and the expected `RESULT`; `bench/run.py` measures them.
- **A differential runner now guards the whole set.**  `bench/diff.py` runs
  every workload through `build` + TROLL and through `--interpreter` on the
  same input and compares stdout, stderr, exit code and the `EVENTS:` lines
  byte for byte, checks the `RESULT` against `gen.py`, and inspects the
  archive: a function body that stays uncompiled and a `main` that does not
  compile are failures.  Types, enum constructors, `@native` imports and names
  a unit imports are the only legitimate "interpreted" entries.

## 2. Realistic workloads: TROLL against the interpreter

`bench/compare.py --profile tiny --runs 3` (200/100/200 log lines, 100-line
corpus, 8 KB of UTF-8, 40 files, 6 ledger rows, 40 rows for the new data
workloads, N=6 queens):

| workload | TROLL wall | interpreter wall | TROLL/interpreter | TROLL CPU | interpreter CPU | TROLL RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 0.555 s | 0.504 s | 1.10x | 0.773 s | 0.784 s | 57 MiB | 68 MiB |
| events | 0.806 s | 0.823 s | 0.98x | 1.207 s | 1.269 s | 77 MiB | 80 MiB |
| sales | 0.605 s | 0.672 s | 0.90x | 0.941 s | 1.015 s | 70 MiB | 78 MiB |
| grep | 3.791 s | 6.141 s | **0.62x** | 5.238 s | 9.008 s | 63 MiB | 64 MiB |
| encoding | 2.618 s | 3.558 s | **0.74x** | 4.046 s | 5.229 s | 141 MiB | 184 MiB |
| walk | 0.353 s | 0.353 s | 1.00x | 0.542 s | 0.495 s | 57 MiB | 48 MiB |
| ledger | 0.404 s | 0.354 s | 1.14x | 0.573 s | 0.508 s | 59 MiB | 47 MiB |
| snapshot | 0.202 s | 0.203 s | 1.00x | 0.292 s | 0.267 s | 40 MiB | 41 MiB |
| pipeline | 0.202 s | 0.202 s | 1.00x | 0.295 s | 0.266 s | 46 MiB | 41 MiB |
| typed | 0.303 s | 0.303 s | 1.00x | 0.437 s | 0.421 s | 46 MiB | 48 MiB |
| queens | 0.202 s | 0.202 s | 1.00x | 0.307 s | 0.289 s | 46 MiB | 40 MiB |
| **geomean** | | | **0.94x** | | | | |

`--profile small` (2000/1000/2000 lines, 1000-line corpus, 128 KB, 200 files,
2000 ledger rows, 400 rows, N=7 queens) tells the same story with a smaller
start-up share:

| workload | TROLL wall | interpreter wall | TROLL/interpreter | TROLL CPU | interpreter CPU | TROLL RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|---:|
| weblog | 3.425 s | 3.543 s | 0.97x | 4.582 s | 5.166 s | 102 MiB | 233 MiB |
| events | 9.683 s | 8.574 s | 1.13x | 16.185 s | 15.443 s | 297 MiB | 819 MiB |
| sales | 2.481 s | 3.083 s | **0.80x** | 3.785 s | 4.811 s | 215 MiB | 353 MiB |
| grep | 29.651 s | 53.777 s | **0.55x** | 41.813 s | 77.459 s | 108 MiB | 87 MiB |
| encoding | 30.145 s | 43.409 s | **0.69x** | 46.335 s | 64.272 s | 1214 MiB | 2407 MiB |
| walk | 0.353 s | 0.353 s | 1.00x | 0.513 s | 0.485 s | 60 MiB | 55 MiB |
| ledger | 1.778 s | 2.938 s | **0.61x** | 2.767 s | 4.789 s | 166 MiB | 354 MiB |
| snapshot | 0.202 s | 0.202 s | 1.00x | 0.260 s | 0.245 s | 47 MiB | 40 MiB |
| pipeline | 0.269 s | 0.269 s | 1.00x | 0.368 s | 0.373 s | 48 MiB | 46 MiB |
| typed | 0.403 s | 0.370 s | 1.09x | 0.587 s | 0.552 s | 59 MiB | 55 MiB |
| queens | 0.252 s | 0.286 s | 0.88x | 0.336 s | 0.385 s | 45 MiB | 40 MiB |
| **geomean** | | | **0.86x** | | | | |

The tiny rows are quantised to 50 ms and five of them (`walk`, `snapshot`,
`pipeline`, `typed`, `queens`) are dominated by process start-up: the
empty-input run of `weblog` with the full stdlib import set takes about 0.2 s
under either engine, mostly the shared front end and the initial environment.
A ratio of 1.1x on a 0.3 s row is one scheduler tick rather than a measurement
of the machine; two clean runs after the fused-integer change gave 0.93x and
0.94x, with `events` at 0.98x in both and `ledger` between 1.10x and 1.14x, so
the per-row movement is larger than the change in the geomean.  The small
profile is where the rows have signal; two clean runs after the fused-integer
change gave 0.89x and 0.86x, with `events` between 1.06x and 1.13x and the same
ordering of the long rows.  Those overlap the 0.84–0.88x of the binary before
the fused instructions, so that change is inside the between-run drift; §7.1
explains why the instruction mix bounds it to a few percent.  The absolute
times of the last run are higher than the earlier ones (the machine was
busier), which is why the tables are read as ratios and not as seconds across
runs.

- TROLL is ahead on every long row: `grep` 0.53–0.62x, `encoding` 0.69–0.74x,
  `sales` 0.77–0.90x, `ledger` 0.61–0.76x and `weblog` 0.92–0.99x, with
  1.6–2.7x less peak memory on `events`, `sales`, `weblog`, `ledger` and
  `encoding`.
- `events` is level to behind (1.00–1.13x at small across runs; 0.98x at
  tiny).  It runs a handler over every record, and the `HANDLE`/`PERFORM` path
  is still monadic; neither the dispatch loop nor the fused integers reach it.
- The earlier pass left the machine 6–7 % behind and put the blame on
  per-instruction dispatch.  The dispatch loop removed most of that: on the
  probe loops the machine now allocates less than the interpreter for the same
  work (`spin` 40 000: 732 MB against 972 MB; the 24-instruction/iteration
  probe at 20 000: 502 MB against 784 MB), while `weblog`, which is
  `Map`/`format`-heavy, still allocates 1.696 GB against 1.527 GB and wins on
  wall only narrowly.
- The instruction count is unchanged by the loop — `--vm-trace` counts 725 290
  instructions for the 200-line `weblog`, about 3 600 per input line — so what
  moved is the cost of an instruction, not how many the generator emits.  The
  fused integer instructions (§7.1) follow the same rule: a saturated call is
  still one instruction, it just no longer looks the native up or allocates the
  intermediate partial cell.  A peephole over adjacent instructions was the
  other lever, and §6.1 records the attempt: it removed 9–13 % of the
  instructions and did not move the time.

## 3. The regex pass

`bench/programs/grep.marr` over the tiny corpus, interpreter, the stdlib
`regex.marr` taken from `HEAD` and from this tree in turn:

| | `HEAD` | zeta | change |
|---|---:|---:|---:|
| wall, median of 3 | 24.2 s | 6.26 s | **3.9x faster** |
| allocated (`+RTS -s`) | 106.9 GB | 24.3 GB | **4.4x less** |
| maximum residency | 10.7 MB | 11.0 MB | — |

The same three shapes the pass targets, 200 lines of prose, interpreted, one
`+RTS -s` run each:

| probe | `HEAD` allocated | zeta allocated |
|---|---:|---:|
| `find_all '[a-z]+-[a-z]+'`, no match | 97.4 GB | 22.7 GB |
| `find_all '[0-9]'`, no match | 27.9 GB | 12.2 GB |
| `matches '[a-z]+'` on every line | 6.16 GB | 1.51 GB |

The remaining allocation is the interpreter's per-node cost, not a walk of the
program: every `drop` is one O(1) slice, and `matches` stops at the first
completed thread.  The output is byte-identical to `HEAD` on all three probes
and on the suite's regex probes.

## 4. The subset, construct by construct

`bench/vm_probe.py`, `--runs 3`, both engines on the same generated file.  The
probe shapes are the delta and epsilon constructs: `freeze` (`imm` and a frozen
closure), `cells` (a record with `var` fields written in a recursive closure),
`resume` (a handler clause that resumes outside the tail), `typed` (nested
records with a typed layout) and `defer` (an array of deferred calls forced by
a fold).  The first four run 100 000 iterations; `defer` is run at 5 000 and
20 000 because its source is one array literal and grows with the step count.

| probe | steps | TROLL wall | interpreter wall | TROLL/interpreter | TROLL RSS | interpreter RSS |
|---|---:|---:|---:|---:|---:|---:|
| freeze | 100 000 | 0.454 s | 0.605 s | **0.78x** | 50 MiB | 49 MiB |
| cells | 100 000 | 2.266 s | 1.965 s | 1.13x | 510 MiB | 453 MiB |
| resume | 100 000 | 0.604 s | 1.209 s | **0.49x** | 102 MiB | 210 MiB |
| typed | 100 000 | 1.309 s | 2.166 s | **0.60x** | 150 MiB | 379 MiB |
| defer | 5 000 | 0.504 s | 0.454 s | 1.07x | 85 MiB | 74 MiB |
| defer | 20 000 | 2.015 s | 1.864 s | 1.08x | 258 MiB | 191 MiB |

Two shapes show the machine ahead and its memory advantage at once:
`resume` transfers control through a deep continuation (`RESUME` in a clause
that is not a tail) and `typed` walks a nested record through `TYPE`-layouts;
they are about 2x and 1.7x faster and use about half the memory.  `cells` is
13 % behind in this session: `FIELDSET` copies the spine of the record, which
the interpreter also does, and the closure's `var` binding is the same box in
both engines.  `freeze` is ahead here (0.78x) and was 16 % behind in the
previous session; these rows move by tens of percent with the machine, so only
the wide gaps (`resume`, `typed`) are read as real.  `defer` was the outlier in
the first measurement of this pass, at 2.73x and 7.95x; that was not the
evaluator.  The probe's source
is one array literal, so the unit it builds has one block with tens of
thousands of instructions, and the archive parser was quadratic in exactly that
shape (§1).  With the parse linear, the probe scales linearly — 0.504 s at
5 000 steps and 2.015 s at 20 000 — and sits at 1.07x/1.08x.  What remains is
the live literal: 258 MiB against 191 MiB, because every element is a compiled
call with its own `Defer` cell, which the interpreter's thunk graph shares more
cheaply.

## 5. Correctness gates

- **Suite:** `stack test --ghc-options=-O2` — **1005 examples, 0 failures**.
  `Strict.uncompiled` is `Set.empty`: every program the tests run enters a
  compiled `main`, and a listed key that compiles would fail its test.
- **Differential, tiny:** all eleven workloads, `build` + TROLL against
  `--interpreter`, **byte-identical** in stdout, stderr, exit code and
  `EVENTS:`.  The compile gate reports no fallback function body and a
  compiled `main` in every tree; the entries `build` still lists are types,
  enum constructors, `@native` imports and names a unit imports (from 54
  interpreted / 140 compiled in `snapshot` to 87 / 192 in `events`).
- **Differential, small:** all eleven workloads are byte-identical at the
  larger size too, including `grep`, `encoding` and `walk`, which the previous
  pass covered only at tiny.
- **Regex:** the existing regex probes and the new `matches` early-exit cases
  are in `test/StdlibSpec.hs`; `find_all`, `full_match` and `matches` print what
  they printed before the pass.
- **Loader:** the disk-wins rule has its own regression test (a stdlib module
  written into a temporary project is used, not the embedded copy), and the
  suite's "embeds every stdlib source that is on disk" still holds.
- **Fused integer calls:** a probe prints the forcing order of both operands,
  the value, `===` on one binding and on two occurrences, and every fused
  comparison; both engines print the same bytes.  The self-dependent binding
  (`val x : Int = + x 1`) fails with the same blackhole message at the same
  position in both.  `test/BamseGenSpec.hs` checks the emitted shape: a
  saturated `+` and `>` are one `IADD`/`IGT`, a partial `+ 1` stays `NATIVE`,
  and a delayed application keeps its flag.

## 6. What this says about the stage ladder

- The delta and epsilon increments satisfied the gate: every realistic
  workload and every suite program now runs on TROLL, the differential is
  byte-exact, and the machine's win is visible where the interpreter allocates
  most (`events`, `sales`, `weblog`, `ledger`, `encoding`: 1.6–3.3x less peak
  RSS at small).
- The dispatch loop closed the wall-time gap.  The realistic set is now 0.93–
  0.94x at tiny and 0.86–0.89x at small, from 1.07x/1.06x when this pass
  started; the long rows are ahead (`grep` 0.53–0.62x, `encoding` 0.69–0.74x,
  `sales` 0.77–0.90x, `ledger` 0.61–0.76x, `weblog` 0.92–0.99x).  `events` is
  level to behind (1.00–1.13x at small, 0.98x at tiny), and it is the one
  workload whose cost sits in the handler path rather than in dispatch.  On the
  probe loops the
  same change makes the machine allocate less than the interpreter for the
  same work (`spin` 40 000: 732 MB against 972 MB; the
  24-instruction/iteration probe at 20 000: 502 MB against 784 MB), so the gap
  was the tower around each instruction, not the instruction stream.
- The regex pass is a real, reproducible win on a user-facing workload: 3.9x
  wall and 4.4x allocation on `grep`, on the same output.  It matters beyond
  the benchmark because every `find_all`/`replace` in a program takes it.
- Three accidental quadratics were found while measuring, and all three are
  gone: the checker's literal fold (7.06 s → 1.97 s on the interpreter for the
  `defer` probe), the archive parser's `length` of the remaining word stream
  (a 2.2 MB unit: 5.7 s → 0.33 s to parse and verify), and the assembler's
  constant table (`build` of a 20 000-element literal: 13.5 s → 3.6 s).  The
  last two are why the first `defer` numbers looked superlinear: the probe's
  cost was the loader, not the loop.  A fourth start-up cost was not quadratic
  but doubled: every verified unit was parsed a second time to be linked; the
  link now consumes the check's archive.  No language rule was involved; the
  archive order is unchanged.
- `cells` is the one probe where the machine is clearly behind (1.13x): a
  `FIELDSET` copies the spine of the record, which the interpreter also does,
  and the closure's `var` binding is the same box in both engines.  `freeze`
  and `defer` move by tens of percent between sessions and sit near parity in
  the final run (0.78x and 1.07–1.08x); they are evaluation-shape differences,
  not semantics.
- The instruction count did not change: 3 600 per input line of `weblog`.  What
  the loop removed is the per-instruction overhead; the hottest measured
  bigrams (`STORELOCAL`→`LOADLOCAL`, `LOADLOCAL`→`LOADLOCAL`,
  `LOADLOCAL`→`CASE`) are made of instructions it already runs without the
  tower.  §6.1 reports the superinstruction that was built and measured against
  this prediction: it removed 9–13 % of the instructions and bought no
  measurable time, so it was reverted.  `MATCH` is now a single case in the
  loop, so its 6 % share of the stream costs almost nothing.
- The five-point plan the pass was measured against, as it stands:
  1. **A real dispatch loop** — done as described in §1.  A fully mutable frame
     was rejected: `HANDLE` captures a continuation that closes over the frame
     and its stack, so mutating the frame in place would change what a resumed
     clause sees.  The safe half is the loop, and it is the largest win of the
     pass.
  2. **Peephole and superinstructions** — tried, measured and not kept; §6.1 has
     the attempt and its numbers.  No instruction in the archive depends on it.
  3. **Remove the per-field walk inside `FIELDGET`/`CASEFIELD`** — done for
     `FIELDGET`.  A record read used to build `Map.elems env.bindings` and
     drop the prefix up to the field's index, so every read allocated an
     order list proportional to the record's width.  The scope now caches the
     field vector beside the bindings: the first compiled read builds it in
     the map's own order and `modifyEnv` clears it on a binding change, so a
     read is an index and a bounds check.  A probe that read field 25 of a
     26-field record 10 000 times allocated the same as one that read field 0
     (272 MB each); before the change the wide read allocated about 12 MB more
     than the narrow one in the same session.  `CASEFIELD` was left as it is:
     an enum's fields are already a list in the value, and `drop` walks it
     without allocating.
  4. **Strict arithmetic** — done in the fused form described in §7.1.  A
     saturated, non-delayed call of `+`, `-`, `*`, `ieq`, `ineq`, `<`, `>`,
     `<=` or `>=` is one `IADD`/`ISUB`/`IMUL`/`IEQ`/`INEQ`/`ILT`/`IGT`/`ILE`/
     `IGE` instruction: it forces both operands left to right through the
     interpreter's own argument reader, checks the shape, reports the same
     message at the same span and allocates the same fresh result cell.  Only
     the root lookup and the intermediate `VPartial` cell are gone, so no
     language rule and no observable behaviour changed.  A partial or delayed
     application keeps `NATIVE`, whose cell and deferral are values a program
     can see.
  5. **An unboxed `Int` fast path** — explicitly deferred by the owner after
     the analysis in §7.2.  The traces spend their time in slots and delayed
     calls, not in the integer payload, and `Value` is shared with the
     interpreter, so the change would put the guide's arbitrary-precision and
     `===` rules at risk for a small and mostly numeric win.
  Nothing in this note changes a language rule; those stay with the guide and
  with the decisions already recorded.

### 6.1 The superinstruction attempt

The first draft of this note predicted that a superinstruction had little left
to remove.  The prediction was tested rather than assumed.  A pass over each
block's planned instructions, run before the labels are resolved so that a jump
target can never land inside a pair, fused two adjacent reads (`LOADLOCAL` and
`LOADCAP`) into one `LOAD2` and a same-slot `STORELOCAL`/`LOADLOCAL` into one
`STORELOAD`.  The machine did both reads in one iteration with the same guards,
messages and stack result, and the slow path reproduced the pair for a traced
run, so the differential stayed byte-identical.  The executed stream fell by
9–13 %: `weblog` went from 725 290 to 633 745 instructions, with 59 223
`LOAD2` and 32 322 `STORELOAD` in the trace.

The two `-O2` binaries, one with the pass and one without, were then run
against each other on the small profile, alternating the order within a round
so that a drifting machine affects both alike.  Wall and CPU are the child's
own rusage, the median of three samples:

| workload | wall, fused | wall, plain | plain/fused | CPU, fused | CPU, plain | plain/fused |
|---|---:|---:|---:|---:|---:|---:|
| weblog | 1.944 s | 1.945 s | 1.00x | 2.789 s | 2.809 s | 1.01x |
| sales | 2.098 s | 2.019 s | 0.96x | 3.252 s | 3.167 s | 0.97x |
| grep | 24.270 s | 23.885 s | 0.98x | 35.875 s | 35.591 s | 0.99x |
| ledger | 2.153 s | 2.160 s | 1.00x | 3.288 s | 3.313 s | 1.01x |
| typed | 0.436 s | 0.445 s | 1.02x | 0.673 s | 0.700 s | 1.04x |
| queens | 0.272 s | 0.266 s | 0.98x | 0.391 s | 0.386 s | 0.99x |
| encoding | 28.171 s | 28.334 s | 1.01x | 42.277 s | 43.339 s | 1.02x |

`encoding` was re-measured in its own five-round A/B: the first session put it
first, while both variants were about 30 % slower than they were later, so
those samples were warm-up, not a result.

The ratio is flat.  The fused instruction does exactly the two reads the pair
did, so what the pass removes is one dispatch and one frame copy per pair, and
that is small beside a run dominated by allocation, GC and the instructions it
did not touch; the between-session spread is larger still.  The `sales` row
even moves the other way, which is what the wider `LOAD2` case can cost.  Per
the owner's rule — keep it only if the win is outside the drift — the pass was
reverted, together with its two opcodes and their machine cases.  The compiler
writes the archives it wrote before, and the gates in §5 were re-run on the
reverted binary.

## 7. Points 4 and 5: what was decided

Point 4 is implemented; point 5 is explicitly deferred.  The two are different
considerations: point 4 is about *how* a saturated arithmetic call reaches its
result, point 5 about *how* an `Int` is represented.  Point 4 was done in the
form that changes no language rule; the eager form was rejected.  Point 5
stays a representation decision for a later pass, and nothing here changes the
guide's arbitrary precision or the identity `===`.

### 7.1 Strict arithmetic (point 4) — done as the fused form

Today `+`, `-`, `*` and the comparisons are natives (`Numbers`).  A compiled
call is `NATIVE #k n`: the machine looks the native up in the root scope and
applies it one argument at a time.  The first application allocates a
`VPartial` cell; the second runs the body, which forces both arguments left to
right (`withInt name a $ \x -> withInt name b $ \y -> …`) and allocates the
`VInt` result.  In a delayed position `NATIVE` instead stores a deferred
application and forces it later.

Two different changes used to fit the name "strict arithmetic":

1. **Fused, saturated arithmetic — no language change.**  Add machine
   instructions that the emitter selects when the source call is a saturated
   application of one of those natives and the position is not delayed.  The
   instruction pops the same two cells, forces them in the same left-to-right
   order, checks the same `VInt` shape, raises the same error at the same span
   and allocates the same result cell; it only skips the root lookup and the
   intermediate `VPartial` cell.  Nothing a program can observe changes: same
   values, same forcing order, same effects, same `EVENTS:` lines, same
   identity for the result cell.
2. **Eager arithmetic — a language change.**  Make the operators evaluate their
   operands where the application stands, even when the result is not demanded
   (a partial application, an untaken branch, a binding never used).  An effect
   or an error in an operand can then run earlier, or at all, and `EVENTS:`
   lines can change.  This is a change to evaluation order, so it needs a guide
   decision, not an evaluator change.

(1) is what was built, and (2) was rejected.  `BamseGen.fusedIntOp` selects
`IADD`, `ISUB`, `IMUL`, `IEQ`, `INEQ`, `ILT`, `IGT`, `ILE` or `IGE` when the
planned call is saturated and `Now`; `Troll.intPrim` pops the same two cells,
forces them left to right through `forceIntArg` and allocates the same result
cell.  `forceIntArg` is the interpreter's own `withInt` reader lifted to a
shared function, so the forcing order, blackhole detection, failure message and
position cannot drift between the engines.  A partial application
(`analyzePartial`) and a delayed call keep `NATIVE`, whose `VPartial` cell and
deferral are values a program can see; the archive still interns the native for
those cases, so a plan or table shape is unchanged.

The size of the win is bounded by the mix: a traced run spends 2.2 % of its
instructions in plain `NATIVE` on `weblog`, 1.5 % on `typed` and 7.1 % on
`queens`; `NATIVE.delayed` (1–3.3 %, not fusible this way) is separate, and
arithmetic is a subset of the plain calls.  The rows with integer arithmetic in
their inner loop were expected to gain a few percent, and the rest little.  It
grows the instruction set, which the "compiled subset may only grow" rule
allows, and it does not touch the guide.

The end-to-end measurement agrees with that bound rather than resolving it:
two clean runs after the change gave 0.93–0.94x at tiny and 0.86–0.89x at
small, against 0.95–0.96x and 0.84–0.88x for the binary before it.  The ranges
overlap, so the fused instructions are inside the between-run drift on these
eleven workloads; their effect is a little less work per saturated call, which
the mix keeps at a few percent.  They are not offered as a new geomean.

### 7.2 Unboxed `Int` (point 5) — deferred

Deferred by the owner.  The analysis is kept as the record of why, and of the
decision a later pass would have to take if the mix changes.  Nothing in the
tree depends on it.

`Int` is arbitrary precision (guide, chapter 6): `* 999999999999999
999999999999999` is exact.  The runtime value is `VInt Integer`, a cell holding
a boxed `Integer`; a small `Integer` is itself the `S# Int#` constructor, so a
computed small `Int` is two heap objects.  The guide also makes identity
observable: `===` compares cells and is *false* for two separately written
`1`s (chapter 16, and `test/ExamplesSpec.hs`), while the same binding
compares true to itself.

That splits "unboxed" into three options:

1. **Unbox the payload, keep the cell (`VInt !Int` plus a big-integer
   fallback).**  A small value becomes one heap object instead of two; the cell
   is still allocated per occurrence, so `===`, `freeze`, snapshots, arrays,
   records and `show` are unchanged, and arbitrary precision is kept by falling
   back to `Integer` outside the machine word.  This is a representation change
   (every `VInt` site, the constant table, the comparators, the native bodies)
   but not a language change.
2. **Unboxed frame slots.**  Leave the value in a slot as an `Int#` and box it
   only when it escapes to the heap (an array, a record, a closure, `===`).
   This is the real memory win, but `=== x x` on one binding is true today and
   has no cell to compare, and `=== 1 1` on two occurrences is false today and
   would need a synthetic identity.  Either the machine keeps a shadow
   identity per slot — which is most of the box back — or `===` on `Int`
   becomes a value comparison, which contradicts the current guide text and
   tests and is a language decision.
3. **Defer.**  Keep `VInt Integer` and spend the effort where the traces show
   the cost: `LOADLOCAL`/`STORELOCAL`/`LOADCAP` and delayed calls, not the
   integer payload.

The measured share is why the choice matters: `queens` is the
arithmetic-heaviest row and only 10 % of its stream is native calls; `weblog`
and `typed` are at 3–4 %.  A change that touches `Value`, `===` and every
native for a few percent is a large risk for a small, mostly numeric win.
There is also a gate consequence: `Value` is shared by both engines, so
option (1) speeds the interpreter as well and may leave the TROLL/interpreter
ratio where it is.  Point 4's fused instructions exist only in the machine, so
they move the ratio directly.

The decision recorded here is option (3), defer: the payload is not where the
traces spend their time, and the representational options are a language
language decision for a pass that has a measured reason to take it.

## 8. Profiling

The profiling build was broken in the toolchain, not in the program: `gcc` here
is a shim over Zig's `cc`, and the shim renamed only GHC's `.dyn_o` objects to
the `.o` name Zig accepts.  A profiling link hands the same shim `.p_o` and
`.dyn_p_o` objects, Zig rejects the extension, and the link fails.  The shim now
maps every GHC object suffix (`.dyn_p_o`, `.dyn_o`, `.p_o`) to a `.o` symlink in
its object map, so `stack build --profile` links.  This is a development-machine
change, not a change to the compiler; the tree and the archives are untouched.

An RTS flag has to come before the subcommand, because the RTS stops scanning at
the first argument it does not know; `+RTS -p` after `--` reaches the program
instead.  `-N1` keeps the profile on one capability (the executable's
`-with-rtsopts=-N` would otherwise spread ticks).  A time profile of a built
program:

```
marran-exe +RTS -p -N1 -RTS run bench/programs/weblog.marr -- input.log
```

writes `marran-exe.prof` (named after the executable, not the program).  A heap
profile uses `-hT` (or `-hc`) in place of `-p` and writes `marran-exe.hp`.  The
profiled binary runs the same workloads byte-for-byte; only the cost of an
instruction changes.

The first profile, `weblog` on the small profile, puts the machine itself at the
top (flat time): `exec.fast` 13.9 %, `execSlow` and its local worker 12.9 %,
`setSpanAt` 2.2 %, `codeAt` 1.8 %, `popValues` 1.4 %, with the value layer
close behind (`chaseValue` 3.4 %, `readCell` 2.1 %, `whnf` 1.5 %, `getEnv`
1.3 %).  That matches §6: the remaining cost is the dispatch step, the span
bookkeeping each instruction pays, and forcing; not the integer payload.  The
profiles are now available for the follow-up work, and their numbers are
diagnostic only — every benchmark row in this note still comes from the `-O2`
build described in §0.
