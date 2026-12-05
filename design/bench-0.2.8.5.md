# Performance 0.2.8.5 — measurement and fixes (draft)

Status: **draft**, 2026-12-05.  `0.2.8.5` is the measurement release before
`0.2.9.0` (Mörkö).  Nothing here is committed, tagged or released until Alice
says so.

## 0. How the numbers were taken

The earlier revision of this document compared `stack build --fast` (`-O0`)
builds.  That was wrong: the release build uses `-O2`, where the CPS monad's
binds inline, so the `-O0` numbers were **5–20× slower and allocated 5–20×
more** than what a user runs.  Conclusions about what is fast or slow drawn
from them were misleading.  Every number below is from a plain `stack build`
(`-O2`).

- Realistic workloads: `bench/run.py --profile tiny`, 3 runs, one warm-up,
  wall and CPU and peak RSS from the child's own `wait4`.  Inputs are under
  `bench/data-tiny` (8–30 KB each).
- Probes: the same binary with `+RTS -s`, so "allocated" and "maximum
  residency" are the child's own GHC statistics.
- Host: the development machine, single process at a time (benchmarks were
  not run while the test suite was running).
- The baseline is a clean worktree of `v0.2.8.4` (`e6cda08`) built the same
  way.

## 1. What an interpreter step costs

The evaluator is CPS: `Interp = ContT Value (ExceptT InterpError (StateT
InterpState IO))`, and a tail call in Mårran is a Haskell call.  So a loop is
linear in memory, and one unreturned iteration keeps its frame, environment,
cells and continuation alive.

At `-O2` one interpreter step allocates roughly **1 KB**, and:

| operation | allocation per element | time per element |
|---|---:|---:|
| one step of a numeric tail loop | 25 KB | 21–24 µs |
| one step of a tail loop that builds a `List` with `match` | 40 KB | ~26 µs |
| one element through a native `map` with an identity function | 3.3 KB | — |
| one line through `Text.lines` (`strip_cr`) | 36 KB | — |
| one element of `List.to_array` (pure, chunked) | 67 KB | — |

The per-element cost of `to_array` is the `Cons` walk itself, not the copy:
the pure chunked version builds the same list and then calls a native
`concat`, so the interpreter loop dominates.  A result array keeps one
`Address` plus one `IORef Value` per element.

## 2. Fixes in the working tree

| # | Change | File |
|---|---|---|
| 1 | `sForcing` and the thunk chase's visited set are `IntSet`s in `IORef`s, updated in place, so one version is alive at a time. | `src/IntInterpreter.hs` |
| 2 | `sUsedConts` and `sContAddrs` are `IntSet`s. | `src/IntInterpreter.hs` |
| 3 | Chasing a thunk chain is a loop with a bounded write-back (the first 512 cells). | `src/IntInterpreter.hs` |
| 4 | `force` is deep; `forceShallow` (WHNF) is what a native operation asks of its argument.  Printing, `format`, `show` and `==` still force deeply. **(P1)** | `src/IntInterpreter.hs` |
| 5 | `Env`, `Span`, `sNextAddr`, `sNextEnv`, `sNextCont`, `sNextHandler` live in `IORef`s. | `src/IntInterpreter.hs` |
| 6 | Native array loops (`map`, `filter`, `foldl`, `foldr`, `zip`) are hand-written.  `V.mapM`/`V.foldM` build the whole continuation chain before running it, so a native `map` over 100 000 elements held a frame per element. | `src/IntInterpreter.hs` |
| 7 | `List.to_array` stays pure Mårran: it cuts the list into chunks of 64 with native `Arrays.append`, assembles the chunk list with native `Arrays.prepend`, and concatenates once.  The native `list_to_array` was **removed**: a native must not depend on a stdlib type. | `app/stdlib/list.marr` |
| 8 | Native `Arrays.prepend`/`Arrays.append` add one element to the front/back of an array (copying it). | `src/Builtins.hs`, `src/Scope.hs`, `src/IntInterpreter.hs` |
| 9 | Native `Input.read_all_lines` reads the rest of the input in one operation and returns its lines; `Io.read_lines` is a wrapper.  No interpreter frame per line. | `src/Builtins.hs`, `src/Scope.hs`, `src/IntInterpreter.hs`, `app/stdlib/io.marr` |
| 10 | `Regex.search` is a single pass: each NFA thread carries the start position that created it, so the match is found in one scan instead of restarting the NFA at every position.  `find_all`/`replace` advance a suffix cursor instead of re-dropping the text.  The dialect, API and leftmost-longest semantics are unchanged. | `app/stdlib/regex.marr` |
| 11 | `List.length` counts with an accumulator. | `app/stdlib/list.marr` |
| 12 | `Text.lines` splits once and maps `strip_cr` natively instead of consing every later line at every step. | `app/stdlib/text.marr` |
| 13 | `Encoding` encodes and decodes into lists and converts once; `quot` replaces a division wrapped in an `Error` handler; the base64 alphabet is a literal per character. | `app/stdlib/encoding.marr` |
| 14 | `Csv`, `Json`, `Text.repeat`/`fill_to` and `Iter.to_array` stop prepending one element at a time to an immutable array (each prepend copied the whole accumulator, so `n²/2` addresses per file of `n` characters). | `app/stdlib/{csv,json,text,iter}.marr` |

## 3. Measurements

### 3.1 Realistic workloads (`bench/data-tiny`, `-O2`)

`0.2.8.4` is the pristine `HEAD` build; "now" is this tree.  Allocation and
elapsed time are the child's `+RTS -s`; RSS is the bench harness.

| workload | input | 0.2.8.4 | now | peak RSS now |
|---|---:|---|---|---:|
| weblog | 29 KB | 4.22 GB, 5.4 s | 1.53 GB, 0.62 s | 49 MB |
| events | 11 KB | 21.1 GB, 19.2 s | 2.65 GB, 1.02 s | 73 MB |
| sales | 6.7 KB | 7.43 GB, 6.5 s | 2.07 GB, 0.82 s | 74 MB |
| walk | 4 KB | > 600 s (killed) | 0.94 GB, 0.54 s | 43 MB |
| encoding | 8.3 KB | 289.6 GB, 45.3 s | 8.94 GB, 3.93 s | 159 MB |
| grep | 9.6 KB | > 900 s (killed) | 108 GB, 46.3 s | 59 MB |

`walk` before is the exponential re-forcing of a thunk chain, not a slow
program: it did not finish in ten minutes.  `events` before is the deep
forcing of native arguments: every `array_concat` re-forced the whole
accumulated array.  `encoding` before allocates 33× the input file and needs
more than 2 GB of heap for an 8 KB file; `grep` before did not finish in
fifteen minutes on a 9.6 KB corpus.

### 3.2 Reading lines: the OOM report

300 000 lines, 8 MB of input, `+RTS -s`:

| version | allocated | elapsed | max residency | smallest `-M` that passes |
|---|---:|---:|---:|---:|
| `Io.collect` over `read_line_opt` (0.2.8.4) | OOM | — | — | — |
| pure chunked `to_array` in `Io.collect` | 29.0 GB | 39.4 s | 907 MB | dies at 1 GB |
| native `to_array` in `Io.collect` | 16.7 GB | 12.4 s | 649 MB | 512 MB |
| native `Input.read_all_lines` | **0.17 GB** | **0.42 s** | **43 MB** | **256 MB** |

Each line used to keep an interpreter frame; the loop is now in Haskell, the
file is read once and split, and each line is a slice of one `Text`.  It is
still not free: the result is a Mårran array, so one `Address` and one
`IORef Value` per line are live while the program holds the array.

### 3.3 `List.to_array`

`alen (to_array (build n Nil))`, pure chunked version:

| n | allocated | elapsed |
|---|---:|---:|
| 2 000 | 0.28 GB | 0.30 s |
| 50 000 | 3.54 GB | 3.96 s |
| 200 000 | 13.4 GB | 8.3 s |

This is linear in the list length and is dominated by walking `Cons` in the
interpreter (67 KB per element).  The native `list_to_array` was 2.8× cheaper,
but it made `@native Arrays` take a `List#A`, which Alice rejected: the
native modules must not depend on the standard library.  The remaining
option is the VM, not a stdlib rewrite.

### 3.4 `Regex`

`grep.marr` on the 9.6 KB corpus, output
`RESULT lines=100 emails=21 error_lines=8 error_matches=8`:

| version | wall | allocated |
|---|---:|---:|
| restart the NFA at every position (`0.2.8.4`) | > 900 s (killed) | — |
| same engine after the stdlib fixes, before the rewrite | 160.6 s | — |
| one pass, tagged threads | **49.7 s** | 108 GB |

The matching work is now linear in the text, but one input character still
costs ~300 interpreter steps and ~13 MB.  A 5×96-character probe on the same
engine allocates 6.27 GB in 2.5 s.  Closing the rest of the gap needs either
a native engine (a dialect decision Alice declined) or the VM.

### 3.5 Startup

| program | allocated | wall |
|---|---:|---:|
| `sayn 1`, no imports | 4.7 MB | 0.026 s |
| same, plus `text`, `map`, `json` | 331 MB | 0.215 s |

Elaboration and type checking of imported modules cost ~100 MB per large
module.  On the tiny profile that fixed cost is 20–25 % of every workload.

### 3.6 The suite

792 examples, 0 failures, 19.0 s.

## 4. Decisions for Alice

| ID | Question | Consequence |
|---|---|---|
| P1 | Natives force their argument to WHNF, not deeply. | An effect inside an array element or a record field runs when the element is read, not when the array is passed to a native.  Already implemented. |
| P2 | Chasing a thunk chain writes the value into the first 512 cells. | A shared thunk is evaluated once instead of once per reader, so its effects run once.  Already implemented. |
| P3 | `List.to_array` stays pure Mårran, using native `Arrays.prepend`/`Arrays.append`. | Two new names in the native surface: `prepend : A -> [A] -> [A]` and `append : A -> [A] -> [A]`, both copying the array.  The alternative — keeping the native `list_to_array` — makes `@native Arrays` depend on `List#A` and was rejected.  Implemented; the names need confirmation. |
| D1 | The native operation behind `Io.read_lines` is `Input.read_all_lines`. | It cannot be called `read_lines`: `io` exports `read_lines`, and a program that imports the native scope *and* `io` would see the name twice.  `Input.read_lines` is therefore not offered; `Io.read_lines` is the documented spelling.  Implemented; the name needs confirmation. |
| D2 | `Regex` was rewritten, not replaced by a native engine. | Single pass with tagged threads; dialect, API and leftmost-longest semantics unchanged.  160 s → 50 s for 9.6 KB.  Implemented. |

## 5. Still open

- **The evaluator has no tail calls.**  This is the wall behind every
  remaining number: a loop is linear in memory (~40 KB and ~26 µs per
  iteration), so a million steps need gigabytes.  Defunctionalising the
  continuations and driving them in a loop, or an explicit-stack/bytecode
  machine, is the only way past it.  It is a large change and belongs in
  `0.2.9.0`.
- **`Map` and `Set` combinators** (`filter`, `map`, `union`) and `Map.insert`
  on the array-backed map are quadratic; the rewrite is blocked on row
  polymorphism (`E0018`/`E0004`).  On realistic inputs `weblog` is dominated
  by this.
- **The "2× of Haskell" target is not reachable with this evaluator.**  One
  iteration of a trivial tail loop costs ~25 KB and ~22 µs; compiled Haskell
  does the same iteration in a few nanoseconds and a few bytes.  The gap on
  text workloads is three orders of magnitude, and no amount of stdlib tuning
  closes it.  The realistic choices are: a bytecode VM with compact values
  (the only path to the target), native implementations of the hot primitives
  (regex, encoding, Map), or accepting the current order of magnitude and
  documenting it.
