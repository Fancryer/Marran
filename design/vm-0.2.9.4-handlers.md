# TROLL handlers on VM frames — item 1 of `0.2.9.4`

Status: **design, not implemented**, 2026-12-12. TROLL only; the interpreter is
untouched and stays the reference. No syntax, no typing, no effect row and no
evaluated value changes.

This is the first of the six places listed in `design/bench-0.2.9.0-zeta.md` §6.
The other five are not part of this note.

## 0. Why this item exists at all

The zeta measurements say handlers are not a suite cost:

- `events` (small) installs a handler 64 593 times, and one install costs
  1.95 µs in TROLL (2.23 µs in the interpreter, measured with a probe that does
  nothing but 100 000 `under Error to … handle` forms).  That is ~0.13 s of
  17.8 s CPU, **0.7 %**.
- The `events` time profile has no handler centre above 0.4 %:
  `callEffect`, `makeResumeCont`, `runHandler`, `HandlerFrame` and `OpHandle`
  are all flat.
- No benchmark program exercises a hot handler loop: `events` and the stdlib
  use one-shot guards (`under Error to (ord c) handle | error e => 0 | then n => n`),
  and the `resume` probe is the only place that resumes at all — it already
  runs at 0.49x.

So this item cannot move the suite. It is done for what it changes in the
machine, not in the numbers:

1. The body of a handler stops being a nested `exec` call.  Every `HANDLE`
   currently adds one Haskell stack frame and one fresh frame list; with the
   body on the VM frame list, a body that tail-calls keeps no `exec` frame.
2. A handler installed per recursion level — `under E to (f (n-1)) handle`
   inside `f` — grows the VM frame list, not the Haskell stack.  The flat loop
   is the one property the VM is supposed to have, and today handlers are the
   exception.
3. Handler frames become ordinary VM frames, which is the prerequisite for
   anything that later wants to name them (point 5, a future `resume` on
   frames).

Everything below is written so that a measured gain, if any appears, is a bonus
and never the acceptance criterion.

## 1. Today

`OpHandle` (`src/Troll.hs`, the `OpHandle` branch of `execSlow`):

1. reads the `HAND` entry, decodes the effect name and the clause names;
2. `captureOf` each capture of the installing frame, `clauseOf` each clause;
3. builds `opsEnv` — a fresh environment whose parent is the installer's, with
   one curried operation closure per clause name — and makes it current;
4. `callCC`s, builds `HandlerFrame { hId, hEffect, hClauses, hArities, hThen }`
   where every clause is a Haskell closure `runClause …` and `hThen` is
   `finishWithThen`;
5. pushes the handler on `sKstack` and runs the body with
   `runBlockWith rt handlerFrozen bodyBlk [] cs` — that is a **new `exec` with
   a one-element frame list**;
6. on a normal return, forces the body's value (`whnfAddr`), runs `then` with a
   second `runBlockWith`, then `finish`es the `callCC` — an escape to the point
   after step 4;
7. on an abort (a clause that does not resume), `runClause` calls
   `finishWithThen`, which does the same as step 6 with the clause's value.  The
   escape is what drops the body's Haskell frames, and that is what makes an
   abort work today.

`Ret` (`src/Troll.hs` §"Where a returning frame goes") has two cases:
`RetFrame Int` for a caller frame and `RetHost` for a frame entered by
`runBlock` from the interpreter.

## 2. Design

### 2.1 `Ret` gains a handler exit

```haskell
data Ret
  = RetFrame Int
  | RetHost
  | RetHandler (Address -> Interp Outcome)
```

The third case is not a frame index: it is the action that leaves the body.
`Ret` loses its `deriving (Eq, Show)` and gets a manual `Show`
(`RetHandler` printed as such); nothing compares a `Ret`, and `Frame` has no
`Eq`/`Show` either, so no caller is affected.

### 2.2 `OpHandle`

Steps 1–4 stay as they are, including `opsEnv` and the clause maps, because a
clause body still needs its lexical operation bindings and `resume` still needs
`makeResumeCont`.  Step 5 through 7 become:

```haskell
callCC $ \finish -> do
  let exit a = do
        a' <- whnfAddr a
        setHandlerStack kstack0
        setCurrentEnv outer
        addr  <- runBlockWith rt handlerFrozen thenBlk [a'] cs
        addr' <- whnfAddr addr
        finish addr'                       -- polymorphic in the result type
  setHandlerStack (handler : kstack0)
  setCurrentEnv opsEnv
  case bodyFrame (RetHandler exit) of
    Just bodyFr -> exec rt (bodyFr : fr { frPc = cont } : rest)
    Nothing     -> do                      -- the old nested path, same message
      addr  <- runBlockWith rt handlerFrozen bodyBlk [] cs
      addr' <- whnfAddr addr
      exit addr'
```

`bodyFrame` builds the frame the old `runBlockWith` built: `frSlots` is the
captures after slot 0, `frStack` empty, `frFrozen = handlerFrozen`,
`frPc = blockCodeOffset body`.  It is `frameFor handlerFrozen bodyBlk caps []
(Just ret)`, so the arity and capture-count checks are the same checks; when it
refuses, the fallback runs `runBlockWith` and raises the historical
"a thunk does not match the block's arity" / "…does not match the block's
captures".

The installer's frame is pushed under the body already at `cont`, exactly where
the old code put it (`fr { frPc = cont }` before pushing the result).

### 2.3 `RETURN`

The fast path has no `RetHandler` case and falls to `execSlow`; the slow path
already ends in `retire rt rest result (frRet fr)`, which gains:

```haskell
retire _ _ result (Just (RetHandler exit)) = whnfAddr result >>= exit
```

It deliberately ignores the return-time frame list: the installer frame and the
frames below it are the ones captured at install, and the exit jumps there.
`RetHost` and `RetFrame` are unchanged.

### 2.4 What does not change

- `sKstack` — the same `HandlerFrame`, the same order, the same
  `findStackOperation` and `callEffect` lookups.
- `OpPerform` — still `operationAt` by table entry, still `applyValue`.
- Clause execution — the same `runClause`, the same `opsEnv`, the same
  environment restore to the operation's call site.
- `resume` — `makeResumeCont`, `sUsedConts`, `sContAddrs`, `finishResume` and
  the one-shot checks are untouched; a resuming clause keeps the `k` that
  `callEffect`'s own `callCC` hands it, which has nothing to do with the
  install.
- `then` — still runs with the handler popped and the installer's environment
  current, still after the body's value is forced.
- The instruction stream — `HANDLE` remains one instruction with the same
  operands, so `--vm-trace` output is identical.

## 3. Why `callCC` stays

An abort runs inside the interpreter: a clause is a `HandlerFrame` clause that
`callEffect` reaches through `applyValue`, and the body's frames are a pure list
in the VM loop, not a monadic continuation.  The only thing that can leave
`applyValue` from inside a clause is a `ContT` escape, and `callCC` at install
is that escape.  Two alternatives were considered and rejected:

- **A Haskell exception caught at the loop.**  The catch runs outside
  `StateT InterpState`, so the unwound state is either lost or restored from an
  install-time snapshot.  That state is not a cache: `sForcing` holds the cells
  currently being forced and `sFreezeMemo` the freeze table, both are `IORef`s
  the heap depends on, and undoing a clause's allocations would also undo the
  fresh addresses it created.  A clause that aborts while a thunk is being
  forced would leave the cell marked or unmark it too early, turning a cycle
  report into a hang or a double evaluation.
- **An `InterpError` constructor for the transfer.**  That would make an
  internal control transfer a value the diagnostics, the tests and the CLI can
  see, and every existing handler of `InterpError` would have to learn that one
  constructor is not an error.

`callCC` costs one continuation per install, threads the state as it is, and is
already what the abort path is built on.  The item is therefore not "handlers
without `callCC`"; it is "handler bodies on VM frames, abort still by the
install's escape".

## 4. Which installs take the new path

- `not delayed`, and `frameFor` accepts the body block: VM frames.
- `delayed` (a deferred install and its frozen copy): the old nested path.  The
  install happens when the `Defer` is forced, its host is the forcer, and the
  body's frames would belong to a frame list the installer does not own.
- `frameFor` refuses: `runBlockWith`, so the diagnostic is word for word what it
  is today.
- `frFrozen = handlerFrozen` for the body, the clauses and `then`, as today; a
  frozen handler still runs frozen rules.

## 5. Invariants the implementation must keep

1. `then` runs with the handler popped and the installer's environment current,
   on a normal return and on an abort alike.
2. The body's value is brought to WHNF while the handler is still installed,
   before `then`; an escaping thunk therefore cannot perform after the handler
   is gone.
3. A tail call at the end of the body returns to `then`, not to the installer.
4. `resume` is byte-for-byte the same path: the same continuation identity, the
   same one-shot refusal, the same environment after the clause returns.
5. An abort drops exactly the body's frames and everything installed inside it;
   an outer handler's frames and its `sKstack` entry survive.
6. A handler installed inside a clause or inside `then` runs against the current
   loop's frames, and its own `then` returns to that install's `cont`.
7. `HANDLE` stays one instruction with the same operands; `--vm-trace` output is
   identical.
8. Error spans are unchanged: forcing the body's value and running `then` sit
   under the same span handling as today.

## 6. Tests

- **Suite**: 1005 examples, `ViaTrollRequired` with the explicit skip list,
  0 failures, `Strict.uncompiled` empty; the list only shrinks.
- **Differential**: every program in `bench/programs/` on tiny and small input,
  byte-for-byte stdout, stderr, exit code and `EVENTS:` lines
  (`bench/diff.py`).
- **Probes** (`bench/vm_probe.py` shapes plus new ones):
  - `guard` — 100 000 `under Error to … handle`, normal return;
  - `abort` — a clause without `resume` aborts from inside a nested call;
  - `nested` — an inner handler aborts, an outer one survives and its `then`
    still runs;
  - `tail` — the body ends in a tail call (the result must reach `then`);
  - `resume` — unchanged path, checked for identity;
  - `deferred` — a `freeze`d handler install (the old nested path);
  - `span` — a VM error raised inside the body and inside `then`;
  - `deep` — 100 000 nested installs, to show the Haskell stack no longer
    grows per level.
- **Generator**: no change is expected; `test/BamseGenSpec.hs` stays as it is.

## 7. Measurement and the acceptance rule

An `-O2` build, one binary, both engines, interleaved rounds in one session
(`bench/compare.py` for the suite; the probes run through the same harness),
`+RTS -N1`, medians, and the `/tmp/opencode/marran-prof` profile only as a
diagnostic.

The expected size: 10–25 % of one install, i.e. **0.2–0.4 % of `events`** and a
few percent on the `guard` probe, which is inside the between-run drift of the
suite.  The rule for this item is therefore:

- **keep** if the differential is byte-identical, the suite is green, and no
  row of the suite is slower outside drift;
- **report** any measured gain on the probes, but do not claim a suite speedup;
- **drop** the item if it costs a single byte of difference or a green test.

## 8. Non-goals

- Changing how `OpPerform` resolves an operation name — the interpreter's
  lexical resolution and the machine's stack search differ under operation-name
  collisions, and that is a semantics decision, not an optimization.
- Unboxed `Int`, `frSlots :: IntMap` or the per-instruction frame copy — these
  are items 2, 3 and 5.
- `resume` as a first-class VM continuation (a `VCont` holding a frame-list
  snapshot) — that is a later item and a much larger one.

## 9. Files

- `src/Troll.hs` — `Ret`, `OpHandle`, `OpReturn`, `retire`, `frameFor`.
- `src/Interpreter.hs` — unchanged: `callEffect`, `HandlerFrame`,
  `finishResume`, `makeResumeCont` stay the reference.
- `bench/vm_probe.py` — the new probe shapes.
- `design/bench-0.2.9.4.md` — the measurements, once there are any.
