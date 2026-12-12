# Item 1 of `0.2.9.4`: handler bodies on VM frames — measured, not profitable

Status: **closed, no code change**, 2026-12-12.  TROLL and the interpreter are
untouched; this note keeps the measurement and the reason so the item is not
reopened on the same assumption.

This was the first of the six places listed in `design/bench-0.2.9.0-zeta.md`
§6.  The plan was variant A: run a handler's body on the VM frame list instead
of a nested `exec`, return through a third `Ret` constructor, and keep the
install's `callCC` as the abort escape.  The expected gains were (a) less work
per install, (b) no Haskell stack growth per nesting level, (c) handler frames
addressable by the machine.  The first two turned out to be wrong.

## 1. What one install costs

A probe that does nothing but `under E to n handle | op x => 0 | then v => v`
inside a 100 000-step loop, the same `-O2` binary, five interleaved rounds, the
child's own CPU time:

| session | guarded, CPU | plain, CPU | per install |
|---|---:|---:|---:|
| zeta profiling session | 1.823 s | 1.624 s | 1.95 µs |
| this session | 1.563 s | 1.278 s | 2.86 µs |

The spread between sessions is large because the probe is a small program and
the machine drifts; the fair statement is **2–3 µs per install**.  `events`
(small) installs a handler 64 593 times, so the whole handler path is
**0.13–0.19 s of 17.8 s CPU, 0.7–1 %**, and the `events` time profile has no
handler centre above 0.4 % (`callEffect`, `makeResumeCont`, `runHandler`,
`HandlerFrame`, `OpHandle` are all flat).

## 2. Nesting is not a problem either

A handler installed per recursion level — `under E to (f (n-1)) handle` — was
the second argument for A.  The probe builds exactly that shape:

| nested installs | TROLL | interpreter |
|---:|---|---|
| 100 000 | ok, 171 MiB peak RSS | ok |
| 1 000 000 | 10.7 s, 1.7 GiB | 17.8 s, 2.7 GiB |

GHC's stack grows to fit, the machine never overflows, and it stays faster than
the interpreter.  There is nothing to fix here.

## 3. Why A cannot deliver even that

The abort path decides the shape.  A clause that does not resume runs
`finishWithThen`, and `runClause` is reached from `callEffect` through
`applyValue` — deep inside the interpreter, with the body's frames a pure list
in the VM loop.  The only thing that leaves `applyValue` from there is the
`ContT` escape captured at install.  Therefore the body has to run **inside the
dynamic extent of that escape**, i.e. as a sub-computation, and the handler
keeps one nested `exec` per open handler.  Variant A replaces `runBlockWith`
(two `length` checks, `IntMap.fromList` of the captures, the `ExecHost`
wrapper) with `frameFor` and an explicit frame — a fraction of the 2–3 µs, not
the nesting.

Getting handler frames that the machine can address means the abort must stop
being an escape and become a transfer the interpreter carries as a value
(`Transfer`/flag through `applyValue`, `runBlockWith` and the drivers).  That is
a much larger item with real risk for abort, `then` and `resume` semantics, and
it is not justified by a path that costs 1 % of one workload.

## 4. Decision

The item is closed without code.  The numbers and the structural reason are
recorded here; `design/bench-0.2.9.4.md` will only reference this note.

It is worth reopening if either of these changes:

- a benchmark program with a hot `handle`/`resume` loop enters the set (none
  today: `events` and the stdlib use one-shot guards, and the `resume` probe
  already runs at 0.49x);
- the abort becomes a transfer through the interpreter for another reason.

The next item is the per-instruction frame copy and the operand-stack
allocation, which the profile does show: `exec.fast` 15.7 %, `execSlow.\` 9.6 %
and `execSlow` 7.5 % of the `events` run, with the same three centres taking
about a third of the allocation.
