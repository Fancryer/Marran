# BAMSE and TROLL: the engine ABI

Status: **design record**, 2026-12-06.  This record fixes the ABI between the
interpreter and TROLL that Q35 (ii) and Q48 (H2) require, on top of Q1–Q53 in
`design/vm-bamse-round2.md`.  AB1–AB9 record the ABI; AO1–AO3 are settled.  It
does not change the language or the observable behaviour: stdout, stderr, the
exit code, the final value and every diagnostic stay those of the interpreter
(Q24 a).  The archive format is `design/bamse-schema.md`; the pipeline is
`design/vm-0.2.9.md`.

The two engines are **I** (the interpreter, `src/Interpreter.hs`) and **V**
(TROLL).

## 1. One runtime, two evaluators (AB1)

Q48 chose H2: a shared dynamic runtime and two evaluators.  The shared part is
not a library both engines call; it is one piece of state and one scheduler.

Shared state:

| State | Today | In the ABI |
|---|---|---|
| store | `Address`/`Value` cells | shared; V never owns a second store for a value I can reach (Q52 i) |
| forcing set | `sForcing` | shared, so a cycle that spans engines is one blackhole |
| handler stack | `sKstack :: [HandlerFrame]` | one stack, engine-tagged frames (AB5) |
| one-shot continuations | `sUsedConts` | one set (AB6) |
| effect and operation ids | names | one table, F4 (Q16 d) |
| native ids | `Builtins` names | one table, I4 (Q19 d) |
| diagnostics | `InterpError`, `Span` | one record and one renderer (Q40 iii) |
| mutation events | `sEvents`, `sVarCtors` | shared counters; V logs the same events (AB4) |
| command line, network handles | `sCmdArgs`, `sNetHandles` | shared |

The scheduler lives in the interpreter's `ContT` monad.  TROLL is a stepper:
it runs instructions until it needs something that only the scheduler can do,
then yields a request.  The interpreter may run nested inside a V request and V
may run nested inside an I clause; there is still one handler stack and one
one-shot set.

Consequence: a tail-call chain that crosses engines grows the Haskell stack
(Q53 i).  Constant stack is guaranteed inside one engine only, and the
limitation is documented rather than hidden.  H3 (both engines as full
steppers) stays in the backlog.

## 2. Boundary values (AB2)

**Every value that crosses the boundary is an `Address`.**  Requests carry
addresses, not `VmValue`s.  This keeps the interpreter's interface
(`Address -> Interp Address`) unchanged and gives the converter exactly one
place to run (Q9 c).

The store splits in two:

- **Shared cells.**  A `var` binding, a field cell of a record or enum, an array
  element and any cell that has already crossed are `Address` cells holding
  `Value`.  Their identity and their mutation are observable from both engines,
  so they are the interpreter's objects (Q52 i).
- **V-local objects.**  A thunk, closure, record, enum, array or partial that
  has not crossed lives in V's own object space and may use `VmValue` with the
  typed layout of Q13 (b).  It becomes a shared cell only when V stores it for
  I or passes it across.

A scalar (`VInt`, `VFloat`, `VBoolean`, `VNil`) crosses by allocating a cell; a
string or a byte string crosses the same way.  V keeps scalars unboxed inside
its own frames, and the allocation is the price of one uniform boundary.

A record crossing from V becomes `VRecord EnvId`: an environment whose bindings
are the same names and mutabilities, whose field cells are the shared `Address`
cells, and whose parent is `Nothing`, exactly as `TERecord` builds it.  The
`with` operation, printing and field access therefore keep the interpreter's
rules.  An enum becomes `VEnum`, an array `VArray` and a pair `VPair` with the
same element addresses.

A value that is still an open thunk, closure or continuation when it crosses is
`VEngineRef engine payload` (A1 a).  It is internal plumbing like `VTailCall`
and `VIndirect`: never program data, and `freeze` does not see through it.
`forceValue`, `applyValue` and `pretty` delegate to V and produce the underlying
value.

## 3. Identity (AB3)

`===` is physical equality, and the interpreter defines it on `addrId` after
`whnf` on both sides.  The converter must therefore preserve object identity in
both directions:

- one V object maps to exactly one shared `Address`;
- one shared `Address` maps to exactly one V object;
- a conversion never creates a second cell for an object that already has one,
  and never rebuilds a V object that already has an identity.

The converter keeps a per-run memo table keyed by V object id and by `Address`
id.  `VBottom`, `VType` and `VTypeApp` have no engine-specific payload, but the
same table still gives them identity, so a crossed `VBottom` is `===` itself.

A `VEngineRef` lives in a shared `Address` cell, and that cell is its identity:
forcing updates or forwards the cell instead of handing back a fresh object, so
`===` agrees before and after forcing.  `===` in V compares the shared address
when the object has one, and the V object id otherwise.

The table is also what keeps `sFreezeMemo` correct: `freeze` sees one graph, not
one graph per representation.

## 4. Cells and mutation events (AB4)

A `var` cell is always shared: V reads it through `readCell`, converts the
`Value` to `VmValue`, and writes back through `writeCell`.  A rebind from I and
a rebind from V must hit the same `Address`, which is the cell-identity
argument of Q12 (b) restated at the boundary.

The mutation-event check is part of the observable behaviour of the test suite:
`EvRead`, `EvRebind`, `EvCreate` and `EvSnapRead` are counted in `sEvents`, and
a program that reads a `var` without the corresponding effect fails the check.
V's `var` instructions must call the same logging functions as the interpreter's
record-creation, field-read, assignment and snapshot paths.  A V-specific
counter would make the two engines disagree on a program both accept.

`sForcing` is shared for the same reason: forcing a V thunk that reads an I
thunk that reads the V thunk is one cycle and must be reported once, as the
interpreter reports it today.

Every cell that holds a continuation is registered in `sContAddrs`, including a
continuation created by V.  `freezeCell` uses that set to refuse a snapshot of
`resume`; V must not create a continuation cell outside it.

## 5. Handlers (AB5)

`HandlerFrame` becomes the shared `RtHandler`.  `EffId` and `OpId` are the dense
load-time ids of F4; the name tables stay for diagnostics and for
`findStackOperation`.

```haskell
data RtHandler = RtHandler
  { rhId      :: Int              -- the role of hId
  , rhEffect  :: EffId            -- F4
  , rhClauses :: Map OpId RtClause
  , rhArities :: Map OpId Int
  , rhThen    :: RtThen
  , rhEngine  :: Engine           -- I or V
  }

data RtClause
  = IClause Clause                          -- the interpreter's Clause
  | VClause CodePtr EnvPtr

data RtThen
  = IThen (Address -> Interp Address)
  | VThen CodePtr EnvPtr
```

The rules do not move: `callEffect` searches the stack innermost first, selects
the clause by operation, and reports the same two errors (no handler, and a
handler that does not handle the operation).  `findStackOperation`, which
resolves an operation name that is not lexically bound, searches the same stack
with the same ambiguity check.

A clause is invoked through one shared protocol, because the interpreter's
`makeClause` has behaviour the VM must not lose:

- the clause runs in the handler's lexical environment, not the caller's;
- `resume` is bound in the clause's environment and is one-shot;
- a clause declared without `resume` finishes with `then`;
- a clause declared with `resume` either resumes (and must not return
  afterwards) or returns, and the return is the one resumption;
- `then` runs with the handler already popped, and its effects are handled by
  the enclosing handler.

For a `VClause`, the shared dispatcher drives the same protocol: V returns either
"resumed" or "returned a value", and the dispatcher applies the rules above.
The `then` of a V handler runs in V's environment; the `then` of an I handler
runs in I's.  A `then` never runs in the other engine's environment.

`Error` is an ordinary effect through this path.  `InterpError` is not (AB7).

## 6. Continuations and `resume` (AB6)

A continuation is a shared object:

```haskell
data RtCont = RtCont
  { rcId      :: Int          -- the key in sUsedConts
  , rcHandler :: Int          -- the handler that created it
  , rcEngine  :: Engine
  , rcEnv     :: RtEnv        -- the environment of the operation call site
  , rcPayload :: ContPayload  -- an I continuation or a V code+env+frame
  }

data RtEnv
  = IEnv EnvId
  | VEnv EnvPtr
```

`resume` checks, in the interpreter's order:

1. the owning handler is still on the stack, else the "called after its handler
   returned" error;
2. the id is not in `sUsedConts`, else the "more than once" error;
3. insert the id, restore `rcEnv`, and transfer control to `rcEngine`.

Steps 1 and 2 are the same for both engines; the third is the crossing.  A V
continuation is reified (Q4 a, K1), so resuming it means setting V's code,
environment and frame from `rcPayload` and continuing the loop.  An I
continuation is the interpreter's `k`.

`rcEnv` matters: the interpreter restores the environment of the operation call
site before invoking `k`, so a `store` clause resumes under the fresh handler it
installed.  A V continuation carries its own environment; when the resumption
enters interpreted code, the adapter of AB8 reconstructs the `EnvId` chain.  The
scope order is the same either way.

A continuation dies with its handler and cannot be resumed twice.  Multi-shot
resume is not planned (Q17 a); if it ever is, `rcPayload` and `sUsedConts` both
change shape.

## 7. Errors (AB7)

The two channels stay distinct:

- `Error` is an effect.  `callError` performs `Error@error`; a program handler
  may catch it, and `try` handles it without resuming.  The bottom handler in
  `globalHandlers` turns an uncaught `Error` into `InterpError` with code
  `E0020` through `programError`.
- `InterpError` is the interpreter's own abort, carried by `ExceptT` under
  `ContT`.  It is never catchable by a Mårran handler and never resumable.

The ABI request for the second is `Raise InterpError`; the dispatcher unwinds
both engines and the shared renderer prints it.  V must not route a `Raise`
through the handler stack, and an I clause must not see it as a value.

The `error` operation itself stays an `Error` perform, including when V
performs it; the difference between the channels is where the abort happens,
not the wording.  The bottom conversion happens in one place, so an uncaught
`Error` reads the same from either engine.

## 8. Environments, fallback and `imm` (AB8)

Q30 (c) falls back per function or declaration, so interpreted code can be
called with a V caller and V code with an I caller.  The boundary environment
adapter is therefore part of the ABI:

- a V environment that crosses is reconstructed as an `EnvId` chain with the
  same bindings, mutabilities and shared `Address` cells, in the same parent
  order; the reconstruction is memoised so that `var` identity is stable;
- the VM's per-frame name table (already required by Q11 b for diagnostics and
  by the linker) is what makes the reconstruction possible; a frame without it
  cannot be crossed and the declaration escalates;
- an I closure crossing to V is an opaque `Address`; V calls it through the
  boundary, one argument at a time, and lets `applyValue` handle partials, type
  arguments and arity.

The same rule gives the `var` identity of Q12 (b): interpreted and compiled
code must reach the same cell, whether the name is resolved by `TextMap` or by
`(depth, index)`.

`imm` is whole-run escalation in `0.2.9.0` (A3 i): if a snapshot meets a
`VEngineRef`, the run continues on the interpreter.  The fallback is silent in
a normal run, so the byte-identical comparison holds; `build` lists the
declarations it did not compile and `--vm-trace` reports a runtime escalation
(AO1).  The Q31 (ii) code-identity snapshot stays the later implementation.

A call the generator cannot see -- one to a declaration of another unit -- is
the one place where compiled code has to keep the interpreter's delay.  The
callee's body may perform an effect, and the interpreter does not run a call in
a binding's right-hand side until the binding is forced, so performing it
eagerly would reorder effects.  The delayed form of `CALL` (§4.8 of the schema)
therefore pushes a `VDefer` cell that holds the interpreter action instead of
calling: resolving the closure and applying the arguments, one argument at a
time through `applyValue`.  Forcing the cell runs the action in the shared
runtime and memoises the result through the ordinary chain writeback, so the
action runs once and later readers see the same `Address`.  The `VDefer` is not
immutable and a snapshot cannot copy it; a snapshot that meets one is the A3
escalation, not a structural copy, and says so as an internal error because the
beta subset rejects `imm` before that point.

The delayed form is only correct where the interpreter itself would postpone
the call: a binding's right-hand side, an argument of a call the interpreter
performs, a branch of a delayed `if`.  Inside such a region compiled code still
evaluates some sub-expressions eagerly -- the condition of a delayed `if`, a
statement of a delayed block, the arguments of a native or local call it
performs now -- and a call in one of those positions has no form that would
keep its time.  The generator rejects the declaration and leaves it to the
interpreter: `val a = noisy ()` may be compiled, because the binding can hold
the deferred cell unforced, while `val a = + (noisy ()) 1` stays interpreted,
because computing the sum at binding time would run `noisy` too early.  An
operation in a delayed position falls under the same rule.

A local call stays eager even in a delayed position.  The beta subset excludes
recursion and requires the callee, and every argument the compiled code
evaluates for it, to be free of effects and of imported calls, so evaluating it
early produces the value the force would have produced, in the same order with
respect to every effect that can be observed.

The deferred cell may be stored but not read early.  `val x = noisy ()` compiles
because keeping the cell costs nothing, and `sayn x` compiles because the
operation forces the cell at the point the interpreter performs it.  A binding
whose right-hand side *consumes* `x`, however, would force it where the
interpreter would not: `val y = + x 1` computes the sum at binding time, so it
would print `noisy` before `before`, while the interpreter prints it when `y` is
forced.  The generator therefore records which locals may hold a deferred cell
-- the result of an imported call in a delayed position, and any local that
merely copies one through an alias, a branch of an `if` or the value of a block
-- and refuses a declaration that reads one from a position it evaluates eagerly.
The whole declaration then stays with the interpreter, exactly as it does for
the calls above; `build` lists it and nothing about the run surface changes.

## 9. Natives and type representations (AB9)

Natives are the only place where either engine touches the standard library or
the operating system.  The table follows Q19 (d) and Q34 (iii):

- the archive stores module and name; the loader resolves them to a table index
  and patches the instruction (I4);
- a known native call is a direct call (I3);
- every native has an uncurried entry and a curried entry; `apply`, `curry` and
  `uncurry` use the curried one when they receive a native;
- a partial native is the shared `VPartial`, with its arguments kept as
  addresses, so `freeze` can copy them exactly as it does today;
- after Q47 no native calls back into an evaluator.  The only native-to-V path
  is forcing a `VEngineRef`, which is a boundary force, not a callback.

Type representations are interned in the archive (Q14 b).  At the boundary they
are the existing `IR.TypeRep`; conversion is a table lookup, not a re-parse, so
`with`, `parse` and printing see the same representation in both engines.

The structural operations are natives over the shared view (Q54 i):
`show`, `==` and `parse` receive `Address`es, force through `forceValue` and walk
the `Value` graph, so the structural code behind the `Conv` natives is the
single implementation and V carries no second traversal.  `===` forces to WHNF
and compares the shared identity of AB3.

## 10. Invariants

These are the properties the differential runner has to check; each one is a
place where a boundary bug would be silent otherwise.

1. stdout, stderr, exit code, final value and diagnostics are byte-identical to
   the interpreter (Q24 a).
2. `===` agrees across the boundary, including an object that crossed and came
   back (AB3).
3. a `var` written in one engine is read in the other, and the mutation events
   match (AB4).
4. `resume` is one-shot across engines, dies with its handler, and restores the
   call-site environment (AB6).
5. `then` runs after the handler is popped, in the handler's engine and
   environment (AB5).
6. `Error` is catchable and `InterpError` is not (AB7).
7. a tail-recursive chain inside one engine runs in constant memory (Q53 i).
8. an unsupported declaration falls back without changing the program's output
   (AB8), and the fallback set is the per-alpha skip list of Q3 (a).
9. a malformed archive is a diagnostic, never an exception (Q24 a).

## 11. Resolved questions (2026-12-06)

**AO1. The fallback notice.**  **Answer: (i).**  A normal run stays silent;
`build` lists the declarations it did not compile and `--vm-trace` reports a
runtime escalation.  stdout and stderr therefore keep the interpreter's bytes
(Q24 a), and "visible" means visible to the tooling rather than to a program's
output.

**AO2. Q54, the structural traversal.**  **Answer: (i).**  One shared traversal
over the shared value view; V materialises at the boundary (AB2), so the
interpreter's `Conv` code is the single implementation.  The decision and its
reasoning are recorded in `design/vm-bamse-round2.md` §10.6.

**AO3. The reach of Q52 (i).**  **Answer: confirmed.**  Q52 (i) governs shared
cells: every `var` binding and every object that has crossed.  V-local objects
stay in `VmValue` and keep the typed layout of Q13 (b).  The alternative reading
is not adopted.
