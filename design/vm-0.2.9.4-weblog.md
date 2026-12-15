# Item 4 of `0.2.9.4`: the `weblog` `Map` path

Status: **kept**, 2026-12-15.  `app/stdlib/map.marr` only; no syntax, typing,
effect or observable value changes.  The map still holds a sorted array of
pairs, `show`/`equal`/`to_array` return exactly what they returned, and the
gate is green.  A tree would be the right representation for large maps and
waits for opaque types (§4).

## 0. Why a profile is not enough

The compiled code runs inside TROLL, so no Haskell cost centre can name a
Mårran function.  `+RTS -p` on `weblog` at `small` puts the machine at the top
(`execAt.fast` 17.5 %, `execSlow` 7.7 %, `setSpanAt` 2.3 %, `readCell` 2.2 %,
`chaseValue` 4.1 %, `codeAt` 1.1 %) and the stdlib nowhere: `insert` and
`format` both live inside the same two centres.

The number that matters is the total: **10.6 GB allocated for 2000 lines**,
5.3 MB per line, and at the machine's ~584 B per instruction (item 2) that is
~9 million instructions per line.  Almost all of it is *Mårran-level steps*,
not element copies: a native `concat`/`drop`/`take` is one instruction however
many words it moves, while every level of a Mårran recursion costs tens of
instructions.  That is the economy the whole item turns on.

## 1. Which stage pays

The profile cannot split the program, so each stage is removed in a copy and
the difference measured (`small`, 2000 lines, medians of three, `-O2`):

| copy | wall | of full | alloc | of full |
|---|---:|---:|---:|---:|
| full | 2.160 s | 1.00 | 10.57 GB | — |
| no map (`bump` dropped) | 0.434 s | 0.20 | 1.71 GB | −83.8 % |
| `insert` kept, `lookup` dropped | 1.917 s | 0.89 | 9.51 GB | −10.1 % |
| no line parser (`words`, `field`, `int_or`) | 0.418 s | 0.19 | 1.62 GB | −84.7 % |
| no `format` | 2.179 s | 1.01 | 10.42 GB | −1.5 % |
| no sort | 2.183 s | 1.01 | 10.52 GB | −0.5 % |

`format` and the sort are noise; the map is 80 % and `lookup` alone is 11 % of
it.  The `nomap` and `noparse` rows are confounded — each removes the *other*
stage's work as well (`nomap` leaves the map empty, `noparse` leaves one key) —
so they say "the two together are 96 %", not "each is 80 %".  The clean pair is
`full` against `nolookup`, which keeps every insert.

## 2. The first attempt: no record per level

`insert` rebuilt the `Map` record (`#{r | val m = xs}`) and `concat`ed the
result at every level of its recursion, so one insert at the far end copied the
tail ~n²/2 times element-wise.  The obvious repair — walk once, keep the pairs
in a reversed `List`, copy the prefix once — was written and measured:

| | wall | alloc |
|---|---:|---:|
| old | 3.112 s | 10.57 GB |
| reversed accumulator | 3.097 s (0.995x) | 11.27 GB (+6.6 %) |

**No win, and more allocation.**  The saving (a record per level) is smaller
than the cost of `list.reverse` and `list.to_array`, which are *Mårran-level*
loops of n levels each, while the `concat` it replaced is one native
instruction.  The attempt was dropped: in this machine, trading a native copy
for a Mårran loop is a loss whatever the element count.

## 3. What won: search instead of walk, `drop` instead of `at`

`lookup` already halved the interval, and the array's order is exactly what
that relies on, so `insert` can find its position the same way and pay one
copy: `take i a ++ [(k, v)] ++ drop i a` (three natives, one `concat`).

The probe cannot be `at`: `at` carries `Error`, and every call needs a handler.
A handler install measured out at ~17 µs in the `lookup` row above (0.24 s over
2000 × 7 steps), which is more than the entire search.  `drop` is total and
native, so the probe is `match drop mid a to | [] => … | [e; _] => …` — one
native instruction and a bracket, no handler.  `entry_at` uses the same trick,
which takes the handler out of `lookup` too.

```
insert k v r = #{r | val m = place r@cmp k v r@m (lower r@cmp k v r@m 0 (size-1))}
lower  …: the first pair that does not compare greater than k, log n steps
place  …: take/lower-drop, one concat; `EQ` replaces the pair it found
```

`cmp` is a pure value (`K -> K -> Ordering`, no row), so halving the interval
cannot skip an effect; a map whose `cmp` is not a consistent order was already
broken by `lookup`'s binary search.

### Numbers

The same `weblog`, `small`, both trees built by the same `-O2` binary, five
interleaved rounds, one stdlib per side:

| | wall | alloc |
|---|---:|---:|
| before | 2.210 s (2.168–2.293) | 10.57 GB |
| after | 0.882 s (0.867–0.984) | 3.99 GB |
| | **0.40x** | **−62 %** |

The output line is byte-identical to `bench/data-small/expected.json`.

Every other benchmark that imports `map`, same protocol, three rounds, output
compared before and after (`small`):

| program | before | after | ratio | alloc |
|---|---:|---:|---:|---:|
| `weblog` | 3.413 s | 1.126 s | 0.33 | −62 % |
| `events` | 12.159 s | 3.850 s | 0.32 | −55 % |
| `sales` | 2.953 s | 2.716 s | 0.92 | −9 % |
| `walk` | 0.410 s | 0.396 s | 0.97 | +2 % |
| `ledger` | 2.462 s | 2.350 s | 0.95 | −0 % |
| `typed` | 0.483 s | 0.461 s | 0.95 | +2 % |

`sales` read 1.09x in the three-round pass and 0.92x over five rounds: on this
host a row at ~3 s moves between 2.4 s and 4.0 s inside one block, so only the
two long rows mean much.  `walk` and `typed` trade 2 % of allocation for the
halved interval — a map of one or two keys has nothing to search, and the three
copies are more than the one or two levels it used to walk.  Wall stays inside
drift, and special-casing small maps would buy back noise.

## 4. What is left

- `insert` is still O(n) per call in *copies*: an immutable sorted array cannot
  avoid rewriting the array, and `lower` probes with `drop`, which copies the
  tail at each of its log n steps (~n·log n/2 words per insert).  At 89 keys
  that is 2.5 KB; at 10 000 it is 560 KB, where a tree's log n node records
  cost ~1.4 KB.  **A tree is the right representation for maps in the
  thousands, and it waits for opaque types**: `Map`'s `m` is a public field
  today, so swapping the array for a tree would change `show`, `equal`,
  `to_array` and every direct `@m` in the wild.  The roadmap already has the
  order — opacity at `0.3.0`, `Map`/`Set` opaque at `0.3.2`, the representation
  free to change after that — and the decision here is to take it there and not
  before.  The array has to survive `0.2.9.x`, which is what this item makes it
  do.
- `delete_in` still rebuilds the record and re-`concat`s at every level; it is
  not on any benchmark's hot path, so it stays as it is until something
  measures it.
- The `under Error` in `field`/`int_or` (5 installs per line) is the next
  candidate; it needs a total parser, which is an API question and not taken
  here.

## 5. Gate

`stack test --ghc-options=-O2`: **1401 examples, 0 failures** — including the
stdlib and VM suites that exercise `map`.  `fmt --check app` reports nothing.
`Strict.uncompiled` stays empty.  The six benchmark rows above print the same
bytes before and after, so the change is invisible to a program except in time
and allocation.

