# Performance 0.2.8.6 — the trampoline (draft)

Status: **released**, 2026-12-06, tag `v0.2.8.6`.

`0.2.8.6` changes no syntax, no static semantics and no observable behaviour.
It makes a tail call stop growing the Haskell stack, so a tail-recursive loop
runs in constant space.  It also folds `src/IntInterpreter.hs` into
`src/Interpreter.hs` (the module is now just `Interpreter`); that is a source
layout change only.

## 0. How the numbers were taken

- `stack build` (`-O2`); `--fast` (`-O0`) numbers are not representative and
  are not used here.
- `bench/run.py --profile tiny`, 3 runs and one warm-up, wall and CPU and peak
  RSS from the child's own `wait4`; probes use `+RTS -s` for allocation and
  maximum residency.
- Both versions were built and measured **on the same idle machine, one
  process at a time**, on 2026-12-06.  The `0.2.8.5` numbers in
  `design/bench-0.2.8.5.md` were taken while the machine was busy (that note
  reports grep at 46.3 s; the same build re-measured here takes 17.0 s), so
  this note re-measures `v0.2.8.5` from a clean worktree instead of comparing
  against that table.
- `bench/run.py` now picks `bench/data-<profile>` for a non-default profile.
  Previously `--profile tiny` reused `bench/data` whenever that directory
  already had inputs, and silently measured the default dataset under a tiny
  label; that mistake is what first looked like a workload regression here.

## 1. What the trampoline does

A function body in tail position no longer applies the next function inside
the current Haskell frame.  `evalBlockTail`/`evalExprTail` return a transient
`VTailCall` cell, and `chaseValue` is a driver loop in the underlying monad:
it applies the call, drops the previous continuation chain, and continues.  A
tail loop therefore holds one activation, not one per iteration.

A call made from ordinary code — a non-tail application, or a native such as
`map` — goes through `resolveTail`, which follows **only** `VTailCall` cells.
It deliberately does not force a plain thunk: an `if` branch must stay
delayed, and forcing it would make applications strict.

The cells of the chain that reached a call are pointed at the cell the call
returned (a `VIndirect` forwarding cell, followed by `readCell`).  That
memoises the chain, so a shared accumulator read through a record field is not
re-walked, and releases the chain immediately, so the list of live cells does
not grow with the loop.  A call that would close a forwarding loop is a value
that needs itself (`val a : Int = f a` with `f x = x`); it is reported with the
existing `E0020` blackhole diagnostic instead of spinning.

## 2. Tail calls: constant space

`loop n = if n < 1 then 0 else loop (n - 1)`, `+RTS -s`:

| steps | allocated | maximum residency | elapsed |
|---:|---:|---:|---:|
| 200 000 | 2.94 GB | **0.39 MB** | 0.43 s |
| 400 000 | 5.88 GB | **0.39 MB** | 0.85 s |
| 800 000 | 11.75 GB | **0.39 MB** | 1.68 s |
| 1 600 000 | 23.50 GB | **0.39 MB** | 3.32 s |

Residency is flat; time and allocation are linear in the step count
(~14.7 KB and ~2.1 µs per step).  `0.2.8.5` on the same probe:

| steps | allocated | maximum residency | elapsed |
|---:|---:|---:|---:|
| 200 000 | 3.03 GB | 56 MB | 0.71 s |
| 1 600 000 | 24.25 GB | 427 MB | 4.89 s |

So the trampoline is slightly *cheaper* per step and removes the linear growth:
`0.2.8.5` keeps one continuation frame per iteration, `0.2.8.6` keeps one
activation.  This is the change that makes `Io.read_lines` over a large file
stay bounded (see the 300 000-line OOM in `design/bench-0.2.8.5.md`).

## 3. Realistic workloads (`bench/data-tiny`, `-O2`)

Medians of 3 runs; allocation and residency from the child's `+RTS -s`.

| workload | `0.2.8.5` wall | `0.2.8.6` wall | `0.2.8.5` alloc | `0.2.8.6` alloc | `0.2.8.5` RSS | `0.2.8.6` RSS |
|---|---:|---:|---:|---:|---:|---:|
| weblog | 0.352 s | 0.352 s | 1.534 GB | 1.547 GB | 49 MB | 54 MB |
| events | 0.553 s | 0.553 s | 2.646 GB | 2.701 GB | 73 MB | 77 MB |
| sales | 0.453 s | 0.453 s | 2.066 GB | 2.073 GB | 74 MB | 74 MB |
| grep | 17.01 s | 17.56 s | 108.0 GB | 109.1 GB | 59 MB | 61 MB |
| encoding | 1.81 s | 2.31 s | 8.94 GB | 11.47 GB | 169 MB | 186 MB |
| walk | 0.252 s | 0.252 s | 0.944 GB | 0.944 GB | 46 MB | 44 MB |

Five of the six are unchanged within run-to-run noise (allocation differs by
0.02–2%, wall by at most one run's jitter).  Peak RSS moves by a few MB even
between identical runs because it is sampled from the process; the child's
maximum residency, the live figure, is unchanged (for `encoding`, 57 MB in
both versions).  `encoding` is the exception: **+28% allocation and about +30%
wall time**.

The reason is that `encoding` is the workload built almost entirely from many
small calls (one or two characters at a time).  Every function body is now
evaluated in tail position so that a loop inside it is trampolined, which means
a body that ends in a call yields one `VTailCall` cell and one forwarding
write; when the call is not itself in tail position, `resolveTail` consumes
that cell immediately.  `0.2.8.5` applied the same call without the cell.  The
cost is inherent to running *every* body in tail mode, which is what keeps
tail recursion constant-space even when the recursion is entered from a
non-tail expression.

The forwarding cells are not optional: without them `grep` did not finish in
300 s on this input, because every read of a shared accumulator re-walked the
same chain.  With them, `grep` is within 3% of `0.2.8.5`.

`walk` is slightly smaller in RSS because the trampoline releases the frames
of its recursive directory walk; its allocation is identical.

## 4. Correctness and surface

- Full suite: **793 examples, 0 failures**.
- No syntax, typing, effect-row or runtime-observable change.  `if` and block
  branches remain thunks; a non-tail application still does not force its
  result; natives still receive shallowly forced arguments.
- `val a : Int = f a` now reports `E0020` ("the value of this binding depends
  on itself") instead of hanging.  This is the same diagnostic the interpreter
  already gave for other blackhole shapes (`withForcing`); a term with no value
  is not given one by the trampoline.

## 5. What this release leaves open

- The module merge (`IntInterpreter.hs` → `Interpreter.hs`) is part of the same
  release and has no API change.
- The `encoding` cost was accepted for `0.2.8.6`.  Making the non-tail boundary
  cheaper (for example, avoiding the transient cell when the callee's body is
  known not to call) is a new design decision, not a bug fix, so it is left for
  `0.2.9.0`/TROLL unless taken up separately.
