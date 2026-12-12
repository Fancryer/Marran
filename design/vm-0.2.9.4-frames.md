# Item 2 of `0.2.9.4`: the running frame in the loop

Status: **implemented and kept**, 2026-12-12.  TROLL only.  No syntax, typing,
effect or observable value changes: the instruction set, the operands, the
spans and the trace are the same; only where the machine keeps two fields of
the frame it is executing changes.  The outcome is in §5.

## 0. What the profile says

A loop that is nothing but VM work — 100 000 steps of a compiled `spin`, no
handlers, `-O2` — executes 2 100 019 instructions and allocates 1.30 GB, i.e.
**620 B per instruction**, and spends **0.383 s in MUT against 0.588 s in GC**.
The allocation profile of that run: `execSlow` 18.0 % + `execSlow.\` 13.2 %,
`exec.fast` 5.7 % + `pushItem` 4.6 %, `chaseValue` 8.4 %, `whnf` 4.1 %.

Every instruction, fast or slow, rebuilds the frame it is running:

```haskell
next fr' = fr' { frPc = pc + 1 }                 -- a 6-field Frame, 56 B
fast (next fr { frStack = item : frStack fr } : rest)  -- + cons 16 B + cons 16 B
```

So a value-moving instruction costs 88 B of machine allocation before it
touches a value, and the loop pays it once per instruction.  `events` (small)
runs ~2 million instructions and allocates 2.74 GB of which 26 % of the time is
GC, so this is the one place in the report where time and allocation point the
same way.

## 1. Design

The executing frame's program counter and operand stack leave the `Frame` and
become arguments of the loop:

```haskell
exec     :: Runtime -> [Frame] -> Interp Outcome            -- entry, unchanged
execAt   :: Runtime -> Int -> Frame -> [Item] -> [Frame] -> Interp Outcome
execSlow :: Runtime -> Int -> Frame -> [Item] -> [Frame] -> Interp Outcome
```

`exec rt frames` unpacks the head frame and hands it to `execAt`; every internal
continuation calls `execAt` with the next `pc`, the frame (unchanged unless its
slots, block, frozen bit or return changed) and the next operand stack:

```haskell
advance fr' stack'   = execAt rt (pc + 1) fr' stack' rest
advanceTo target fr' stack' = execAt rt target fr' stack' rest
```

A `Frame` still carries `frPc` and `frStack`, but a frame that is *running* has
neither field read; they describe a frame that is suspended, and every point
that suspends a frame writes them.

### 1.1 Where a frame is suspended

- **A call.**  `CALL`/`TAILCALL` push the caller with
  `frPc = cont` (or the current pc for a tail call, which needs none) and
  `frStack = stackAfterArguments`; the callee's block, slots and return become
  the new `execAt` arguments, so the callee costs no frame copy either.
- **A return.**  `retire` resumes `caller` from `rest`, whose `frPc` is the
  continuation and whose `frStack` is the caller's own stack; it pushes the
  result onto that stack and continues.
- **`HANDLE`.**  The installing frame is resumed at `cont` with the handler's
  value on its stack: `execAt rt cont fr (IValue result : stack) rest`.
- **A host call.**  `runBlock`/`runBlockWith` build a frame with `frPc =
  blockCodeOffset`, `frStack = []`, and enter through `exec`.  The outer frame
  answers `RetHost` and leaves the loop.

### 1.2 Helpers

`popItem`, `popValue` and `popValues` take the frame only to read `frStack` (and
the frozen bit).  They gain stack-passing forms that return the rest of the
stack instead of an updated frame:

```haskell
popItemAt   :: [Item] -> Interp (Item, [Item])
popValueAt  :: Runtime -> Frame -> [Item] -> Interp (Address, [Item])
popValuesAt :: Runtime -> Int -> Frame -> [Item] -> Interp ([Address], [Item])
```

A branch that pops and pushes keeps the same frame, so it allocates nothing for
it:

```haskell
OpConst -> constantAt rt (op 0) >>= \v -> advance fr (IValue v : stack)
OpStoreLocal -> do
  (a, stack') <- popValueAt rt fr stack
  advance fr { frSlots = IntMap.insert (fromIntegral (op 0)) a (frSlots fr) } stack'
```

The branches that already build a frame (`CONSTRUCT`, `FRESHVAR`,
`SELFCLOSURE`, `FREEZE`) keep doing so; they change their slots or their frozen
bit.

## 2. Invariants

1. A `Frame` that sits in `rest` has `frPc` and `frStack` equal to the state it
   stopped in.  The running frame's two fields are never read; the code that
   resumes a frame from `rest` (`retire`) reads exactly those fields.
2. `pc` and `stack` always describe the same frame as the `fr` argument: `pc`
   indexes `rtCode`, and `frBlock`/`frSlots`/`frFrozen` belong to it.
3. Every span is set from the executing `pc` before an instruction can fail;
   the trace line and the diagnostic position do not move.
4. `--vm-trace` emits the same lines: the fast loop still defers to the slow
   path for a traced run, and the slow path receives the same pc.
5. The instruction stream, the archive and the operands are untouched.
6. The value of an instruction is pushed onto the same stack in the same order,
   and every error message is raised from the same place.

## 3. What this does not do

- `frSlots` stays an `IntMap` (item 3): a slot write still copies the frame.
- The operand stack stays a list of `Item`, so a push still allocates a cons.
- `execSlow`'s monadic plumbing stays; this item only removes the frame copy
  that the plumbing and the fast loop share.

## 4. Gates

Run on the `-O2` tree:

- 1005 examples, 0 failures, and `test/Strict.hs` keeps `uncompiled =
  Set.empty`, so nothing that used to compile fell back to the interpreter;
- `bench/diff.py --profile tiny` and `bench/diff.py --profile small`: every
  workload byte-identical in stdout, stderr, exit code and `EVENTS:` lines;
- `--vm-trace` on the handler probe: 2 100 019 lines, identical to the trace
  the pre-change binary wrote, so the instruction stream and the spans did not
  move;
- the build counts are the same as before the item (`events` 87 interpreted /
  192 compiled, `snapshot` 54 / 140), i.e. the compiler output is untouched.

## 5. Measured outcome

Two `-O2` binaries of the same family, interleaved, the child's own CPU time,
medians over five rounds (`tiny`) and three (`small`).  A is the tree before
this item (`ec26ac2`), B is this item; a ratio above 1 means B is faster.

| workload | profile | A, s | B, s | A/B |
|---|---|---:|---:|---:|
| grep | tiny | 5.62 | 5.29 | 1.063 |
| encoding | tiny | 4.39 | 4.24 | 1.036 |
| weblog | tiny | 0.80 | 0.77 | 1.034 |
| events | tiny | 1.28 | 1.31 | 0.98 |
| sales | tiny | 0.98 | 0.98 | 1.00 |
| walk | tiny | 0.56 | 0.59 | 0.95 |
| ledger, snapshot, pipeline, typed, queens | tiny | — | — | 0.98–1.00 |

| workload | profile | A, s | B, s | A/B |
|---|---|---:|---:|---:|
| weblog | small | 3.29 | 3.08 | 1.068 |
| grep | small | 53.28 | 50.41 | 1.057 |
| events | small | 13.22 | 12.55 | 1.053 |
| sales | small | 3.74 | 3.67 | 1.020 |
| encoding | small | 63.95 | 64.14 | 1.00 |

The allocation line of §0, same probe, same input: 1 299 288 712 B before and
1 225 687 224 B after — 584 B per instruction instead of 620 B, **−5.7 %**.

The gain lands where the machine's own allocation is the bill: `grep` and
`weblog` on both profiles, `events` on `small`.  `encoding` gains about 3.5 %
on `tiny` and nothing on `small`, and the short rows and the I/O rows move
inside the drift in both directions, which is what the harness's own note says
to expect below ~0.35 s.  Nothing regressed outside that band, so the item is
kept.

