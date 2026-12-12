# `0.2.9.4`: the six places of the zeta report, item by item

Status: in progress, opened 2026-12-12.  The six places are the ones
`design/bench-0.2.9.0-zeta.md` §6 names as the remaining cost of the machine.
Each gets its own design note and its own measurement; this file keeps the
outcome and the numbers.  The rule for every item is the same: byte-identical
to the interpreter, the suite green, no benchmark row outside drift, and no
change to syntax, typing, effects or an observable value.

| # | item | outcome | note |
|---|---|---|---|
| 1 | handler bodies on VM frames | closed without code | `design/vm-0.2.9.4-handlers.md` |
| 2 | the per-instruction frame copy | kept, 3–6 % on `grep`, `weblog`, `events` | `design/vm-0.2.9.4-frames.md` |
| 3 | `frSlots` as an `IntMap` | open | |
| 4 | the `weblog` `Map`/`format` path | open | |
| 5 | the `grep` peak RSS | open | |
| 6 | start-up | open | |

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
