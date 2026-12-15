# Item 3 of `0.2.9.4`: the frame's slots as a flat vector

Status: **in progress**, 2026-12-15.  TROLL only.  No syntax, typing, effect or
observable value changes intended: the instruction stream, the operands, the
spans and the trace stay the same, and a frame still holds every value an
instruction can name.  The outcome and the numbers go to §4.

## 0. What the profile says

Slots are 43 % of the `spin` probe's stream: 700 003 `LOADLOCAL` and 200 001
`STORELOCAL` of 2 100 019 instructions
(`design/bench-0.2.9.4.md` §3.1).  Today a frame holds them in
`Data.IntMap.Strict`:

```haskell
data Frame = Frame { ..., frSlots :: IntMap Address, ... }

OpLoadLocal  -> IntMap.lookup (fromIntegral slot) (frSlots fr)        -- O(log n)
OpStoreLocal -> fr { frSlots = IntMap.insert i a (frSlots fr) }        -- copy
```

A load walks the tree; a store copies the frame record (56 B, because
`frSlots` changes) and allocates the path it rewrites.  A mutable frame would
remove the copy and was already rejected in `design/bench-0.2.9.0-zeta.md` §6,
plan 1: `HANDLE` captures a continuation that closes over the frame and its
stack, so writing in place would change what a resumed clause sees.

## 1. Design

`frSlots` becomes one flat vector, sized by the block's own static count:

```haskell
, frSlots :: V.Vector Address
```

`Block` already carries `blockFrameSlots`: the generator's `cgNext` after the
block is generated, which is the high-water mark of every slot the block names
(parameters, captures and its own bindings).  No schema change and no new field
are needed.  A frame is built by

```haskell
freshSlots unset n args caps = V.fromListN n (args <> caps <> repeat unset)
```

one allocation, arguments first, then captures, then the slots the block will
write, which is the layout `LOADCAP` already addresses.

- **A read** is `slots V.! i`, O(1) with a bounds check, plus one comparison
  against the marker.
- **A store** copies the vector: `slots V.// [(i, a)]`.  This is what keeps
  the captured-continuation semantics the mutable frame would break; the copy
  is one small allocation (`n + 2` words) instead of the nodes an `IntMap`
  insert builds, and nothing is copied when a block never stores.
- **A slot nothing wrote** holds `rtUnset`, one address the run allocates
  before the first frame, so the "no value" diagnostic survives without a
  second structure.  `slotAt` is the single place that decides, and every
  reader keeps its own message (`LOADLOCAL read a slot that has no value`,
  `a handler capture names a slot that has no value`, …).

The block slot counts in a real unit are small — weblog's 31 blocks are 1 slot
(10), 2 (10), 3 (5), 4, 5, 6 (2), 11 and 18 — so a copy is a handful of words
and the O(1) read replaces a tree walk on the hottest instruction of the
probe.

## 2. What changes in `Troll.hs`

- `Frame.frSlots` and `Runtime.rtUnset`; `freshSlots`, `slotAt`.
- The five frame constructors (`runArchiveWith`, `runBlockWith`, `newFrame`,
  `frameFor`) build the vector once.
- The fast `LOADLOCAL` / `STORELOCAL` / `LOADCAP` and their slow twins read
  through `slotAt`; a store past the block's own count is now reported as
  `STORELOCAL wrote a slot outside the frame` rather than growing a map.
- `bindingBox`, `captureBox` and `captureOf` take the runtime for the marker.

## 3. How it is judged

`design/bench-0.2.9.4.md` asks for allocation and instruction count first,
wall time second, because 1–2 % is below this machine's between-block drift
(§4).  So:

1. the suite stays green, and `Strict.uncompiled` stays empty;
2. `bench/vm_probe.py` agrees between the engines on every shape;
3. `+RTS -s` on the `cells` probe (`--steps 100000`) falls;
4. an interleaved A/B against the released binary shows no row outside drift.

If 3 does not fall, the item is closed without code, as item 1 was.

## 4. Outcome: closed without code

The change was written, built with the `-O2` recipe and measured.  It does what
it says — reads are O(1), the `IntMap` nodes are gone, allocation falls by a
tenth of a percent — and it is slower, so the tree keeps the `IntMap`.

The `cells` probe (`--steps 1000000`, one run each, `+RTS -s`):

| | release `0.2.9.3` (`IntMap`) | the vector | |
|---|---:|---:|---|
| bytes allocated | 41 138 136 976 | 41 082 018 512 | −0.1 % |
| bytes copied during GC | 10 625 763 080 | 11 374 508 288 | +7.0 % |
| maximum residency | 1 761 818 856 | 2 120 230 648 | +20 % |
| MUT | 10.913 s | 12.234 s | +12 % |
| GC | 13.976 s | 14.617 s | +4.6 % |
| total | 25.141 s | 27.147 s | +8 % |

Interleaved A/B, three rounds, alternating order: wall 19.75 s → 24.96 s
(1.26x), allocation 41.14 → 41.08 GB (−0.1 %).  Both binaries print the same
lines.  The 100 000-step probes (`tail`, `loop`, `spin`) move allocation by
−0.8 … −1.1 % and their wall time by 0.84–0.89x, but they finish in 0.03–0.05 s
and are all floor, so only the `cells` row means anything.

**Why the instruction share misled.** Slots are 43 % of the probe's
instructions but 0.1 % of its allocation: the cells program allocates 41 KB per
iteration in the record writes and the thunks behind them, so the slot layer is
invisible against it.  What remains visible is the cost the design adds.  The
blocks here hold 1, 3, 4, 5 and 7 slots (`weblog`'s hold 1–18), so the copy is
three to nine words — of the same order as the two or three `IntMap` nodes an
insert allocates — while a load on a map that small is a couple of shifts and a
bitmap test, not a tree walk.  `V.//` also retains more: the run copies 7 % more
during GC and peaks 20 % higher, which is where the extra GC time comes from.
A store copies the frame record either way, so the flat vector removed the
cheaper half of the store and kept the dearer one.

The mutable alternative stays rejected for the reason §3.1 gives: `HANDLE`
captures the frame, and copy-on-capture would spread an allocation over every
frame of every captured continuation to win back what the copy costs today.

**When to reopen.** A block that loads far more than it stores, with enough
bindings that the map deepens — or a machine whose instruction loop stops
allocating a cell per binding, so that the slot layer becomes the cost it looks
like in the instruction count.  Neither is true of `0.2.9.4`.
