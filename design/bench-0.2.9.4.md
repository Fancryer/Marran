# `0.2.9.4`: the six places of the zeta report, item by item

Status: **released**, 2026-12-16, tag `v0.2.9.4`.  The six places are the ones
`design/bench-0.2.9.0-zeta.md` §6 names as the remaining cost of the machine.
Three are closed without code (1, 3, 5) and three are kept in the tree (2, 4,
6).  Each item gets its own design note and its own measurement; this file
keeps the outcome and the numbers.  The rule for every item is the same:
byte-identical to the interpreter, the suite green, no benchmark row outside
drift, and no change to syntax, typing, effects or an observable value.

| # | item | state | note |
|---|---|---|---|
| 1 | handler bodies on VM frames | closed without code | `design/vm-0.2.9.4-handlers.md` |
| 2 | the per-instruction frame copy | kept, in the tree; 3–6 % on `grep`, `weblog`, `events` | `design/vm-0.2.9.4-frames.md` |
| 3 | `frSlots` as a flat vector | closed without code | `design/vm-0.2.9.4-slots.md` |
| 4 | the `weblog` `Map`/`format` path | kept: `insert` searches, `events` 3.1x, `weblog` 2.5x | `design/vm-0.2.9.4-weblog.md` |
| 5 | the `grep` peak RSS | closed without code; the versions are the live set | §3.3 |
| 6 | start-up | kept: one front end, first-character lexer; `run` 762 → 385 ms, 1387 → 440 MB | §3.4 |

## 1. Handler bodies on VM frames

Closed without code.  An install costs 2–3 µs and `events` (small) installs a
handler for 0.7–1 % of its CPU time, so the benchmark set cannot see the
change.  Nested installs are not a problem either: 100 000 and 1 000 000
levels both run and the machine stays faster than the interpreter.  The
structural point decides it: a clause aborts through `applyValue`, so the body
must run inside the install's `callCC` escape and keeps one nested `exec` per
open handler; the design could only trade `runBlockWith` for `frameFor`.
Reasons to reopen: a benchmark with a hot `handle`/`resume` loop, or an abort
that becomes a transfer for another reason.

## 2. The per-instruction frame copy

Kept.  The executing frame's `frPc` and `frStack` became arguments of the
instruction loop, and a `Frame` writes them only when it is suspended (a call,
a return, a host entry).  On the `spin` probe the allocation fell from 620 B to
584 B per instruction, and two `-O2` binaries measured against each other in
interleaved rounds give `grep` 1.057 (`small`), `weblog` 1.068, `events`
1.053, `sales` 1.020, `encoding` 1.00; on `tiny` `grep` 1.063, `encoding`
1.036, `weblog` 1.034.  The short rows and the I/O rows stay inside drift.  The
trace of the handler probe is identical line for line and `Strict.uncompiled`
stays empty.  Details in `design/vm-0.2.9.4-frames.md`.

## 3. The four items the version opens with

### 3.1 `frSlots` as a flat vector

Slots are 43 % of the `spin` probe's stream: 700 003 `LOADLOCAL` and 200 001
`STORELOCAL` of 2 100 019 instructions.  A load only walks the `IntMap`; a
store copies the frame (56 B, because `frSlots` changes) and allocates the
`IntMap` nodes.  A mutable frame would remove the copy and was already
rejected in `design/bench-0.2.9.0-zeta.md` §6, plan 1: `HANDLE` captures a
continuation that closes over the frame and its stack, so writing in place
would change what a resumed clause sees.  What remains is a flat vector sized
by the block's static slot count with copy-on-write stores: O(1) reads and no
`IntMap` nodes, an estimated 1–2 % of the probe's allocation.  Measure first —
this ceiling is small, and item 1 is the warning that a structural cleanup does
not have to be a win.

This was written and measured, and it is closed without code: allocation falls
by 0.1 % and `MUT` rises 12 %, because slots are 43 % of the instructions but
0.1 % of the allocation, and a copy of a three-to-nine-word vector costs more
than the two or three `IntMap` nodes it replaces.  Detail in
`design/vm-0.2.9.4-slots.md`.

### 3.2 The `weblog` `Map`/`format` path

`weblog.marr` imports `map` and `format` and its time goes there; the workload
is 0.80 s at `tiny` and 3.08 s at `small`.  This is the algorithmic item of the
set rather than a frame micro-optimisation, and the expected win is the
largest.  Start with a profile of `weblog` to separate the `Map` operations
from `format` and from the sort, and only then design.

The profile cannot name a Mårran function (the compiled code runs inside
TROLL), so the stages were separated by removing them: `format` and the sort
are noise, the map is 80 % of the run and `lookup` a further 11 %.  The fix
keeps the sorted array and makes `insert` find its place by halving the
interval, probing with `drop` — which is total and native — instead of `at`,
which would charge an `Error` handler at every step.  `lookup`'s `entry_at`
uses the same trick and loses its handler too.  `weblog` falls from 2.210 s to
0.882 s and from 10.57 GB to 3.99 GB at `small`; `events` falls to 0.32x,
`sales`/`ledger`/`walk`/`typed` stay inside drift, and every row prints the
same bytes.  A tree representation would suit maps in the thousands and waits
for opaque types, as the roadmap orders it.  Detail in
`design/vm-0.2.9.4-weblog.md`.

### 3.3 The `grep` peak RSS

Memory rather than time: `grep` is the longest row (50.41 s CPU at `small`)
and the one whose peak RSS the zeta report calls out.  The regex pass already
took 3.9x off the wall, so the remaining question is what holds the input and
the result set at once.  Measured and closed without code: the input and the
result set are not held, the accumulator's versions are, at ~2 KB each, and
that is a laziness property of a record update (one delayed computation per
field over the base).  The VM already captures only the free names of a
delayed expression; forcing the fields does not help.  The record is in
`design/vm-0.2.9.4-grep.md`.

### 3.4 Start-up

The shared front end, not the machine.  The loader's double parse and the
assembler's constant table were already fixed in zeta §6, so what is left is
the time every process pays before it runs a program — relevant to the `tiny`
rows and to `marran build`, not to the long ones.

Two costs were there, and both were paid before the machine started:

- **The front end ran twice.**  `run` and `check` loaded, elaborated and
  type-checked the program, and then `writeIlyn` called `prepareInterfaces`,
  which ran the same front end again to obtain the elaborated program the
  emitter reads.  On the 12-unit probe (68 k characters) the second front end
  was 165 ms and 680 MB of a 438 ms run; `emitProgram` added 32 ms and 60 MB.
  Both commands now hand the elaborated program they checked to
  `writeIlynFor`: emitting the interfaces is a reader of that program, not a
  second front end.
- **The lexer built an error per alternative per token.**  `token` was a
  `choice` over ~40 `try` alternatives, so megaparsec allocated an error
  object (~1–2 KB) for every alternative that failed on every token; a
  constant source position changed nothing.  On a 20 000-token probe (`names`)
  that was 785 MB and ~0.3 s, and `dump lex` was about 90 % of `dump parse`.
  `token` now dispatches on the first character to the spellings that can
  start there (`tokenGroups`), in the same order the whole choice had; a
  failure re-runs the whole grammar (`tokensFull`), so the diagnostic stays
  the one the old choice printed.  The probe falls to 87 MB; `mixed` 691 →
  121 MB, `kw` 465 → 111 MB, `ats` 92 → 73 MB.

End to end, interleaved 31 samples, medians:

| command | `0.2.9.3` | now | allocation |
|---|---|---|---|
| `--version` | 31.5 ms | 31.6 ms | — |
| `run` empty program | 85.3 ms | 82.8 ms | 49 MB |
| `run` 12-unit probe | 762 ms | 385 ms | 1387 → 440 MB |
| `check` 12-unit probe | 701 ms | 322 ms | 1329 → 381 MB |
| `dump parse` 12-unit probe | 198 ms | 119 ms | 485 → 160 MB |
| `dump lex` (entry file only) | 29.5 ms | 31.5 ms | 2 → 1 MB |

What did not move: elaboration (~9 ms) and inference (~43 ms) on the probe,
and the VM step (~60 ms, the gap between `run` and `check`).  `--version` is
the process floor and the empty program is the floor plus the initial
environment; neither is touched here.

What remains for start-up, by what the numbers say:

1. **A front-end cache.**  The front end is still re-derived in every process.
   `design/frontend-cache.md` proposes a per-unit cache of the elaborated and
   typed program, keyed by compiler version, path, source hash and the
   interface hashes of the imports.  It is a proposal with open questions,
   not a decision, and it is measured before it is built.
2. **The per-process floor.**  `-N16` is baked in (`-with-rtsopts=-N`); the
   idle capabilities are part of the ~31 ms floor and have not been measured.
   Changing the default RTS options is an observable change and is not part of
   this item.
3. **Interface writes.**  `emitProgram` rewrites every `.ilyn` file on every
   `run` and `check` (32 ms, 60 MB on the probe) even when the bytes would not
   change.  Skipping an unchanged unit belongs with the cache work.

Gate: full `stack test --ghc-options=-O2` green (1401 examples), `fmt --check
app` clean, `bench/diff.py --profile tiny` reports 11 workloads byte-identical
with no function body left uncompiled, and the old and new binaries agree on
all 11 workloads byte for byte — `build` and `run` stdout, stderr, exit code,
and every `ilyn` file.  The 210-file syntax-error corpus agrees on `dump lex`
and `dump parse` for every file, and on `check` for every file that fails
before emission; the 10 that only failed on the library rule now check and
write their interfaces, which is the one intended observable difference:
`check` of a library succeeds as `docs/cli.md` and `0.2.9.2` already say,
where the second front end used to re-read the entry as a program and refuse
it.
