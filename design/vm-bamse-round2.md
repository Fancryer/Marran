# TROLL and BAMSE — architecture and bytecode

Status: **design record**, 2026-12-06.  V1–V6, Q1–Q54 and the two boundary
decisions A1/A3 are settled.  §1 states what the decisions force; §2–§8 set out
the architecture and bytecode points with the consequences of each option;
§9 records round 2; §10 records round 3.

The reference implementation is still `src/Interpreter.hs`.  The VM must
produce the same stdout, stderr, exit code, diagnostics and final value.

## 0. Decisions (2026-12-06)

| ID | Topic | Decision |
|---|---|---|
| V1 | First instruction set | **(a)** a small, closed instruction set; the archive is not a serialized `TypedIR` |
| V2 | Scope | **whole program**: compile everything, not a per-function selective compiler |
| V3 | `imm` | **interpreter fallback** for now; try a `freeze` primitive in a later release if it turns out to be the bottleneck |
| V4 | Default engine | **TROLL is the default** in `0.2.9.0`; the interpreter stays selectable |
| V5 | `Value` representation | **as-is** in `0.2.9.0`; unboxing/flat arrays are `0.3.x` |
| V6 | Archive location | **`marr.ilyn`-style sidecar** |

Release naming: the series runs through the Greek letters,
**`0.2.9.0-alpha`**, **`-beta`**, **`-gamma`**, … up to **`-omega`** if
necessary; `0.2.9.0` without a suffix is the final release.

### 0.1 A version-number constraint

`Marran.cabal` / `package.yaml` versions are numeric: Cabal's `Version` is a
list of non-negative integers (`0.2.9.0`), not a string, and `-alpha` cannot be
written there.  `marran-exe --version` currently prints
`Paths_Marran.version`, i.e. the Cabal version.

**Decision (Q1 a).**  The package stays at `0.2.9.0` for the whole series.
The tag and the version banner carry the Greek suffix (`v0.2.9.0-alpha`,
`v0.2.9.0-beta`, …), and the banner value lives next to the Cabal version in
the executable rather than in `package.yaml`.  The final release is
`v0.2.9.0` with no suffix.

### 0.2 Round 2 decisions

| ID | Topic | Decision |
|---|---|---|
| Q1 | Alpha version representation | **(a)** package stays `0.2.9.0`; tags and banner use the Greek series `-alpha`, `-beta`, …, `-omega`; final `0.2.9.0` |
| Q2 | Alpha content | **(a)** BAMSE schema, writer, reader and disassembler first; no execution |
| Q3 | Acceptance per alpha | **(a)** full suite for the supported subset plus the interpreter for the rest, with an explicit, shrinking skip list |
| Q4 | Control model | **(a)** E-A: CPS bytecode with defunctionalized continuations |
| Q5 | Instruction dispatch | **(d)** threaded code |
| Q5.1 | Threaded-code realisation | **(ii)** an array of Haskell closures per instruction/block, built at load |
| Q6 | Operand location | **(a)** operand stack |
| Q7 | Tail-call guarantee | **(c)** every syntactic tail position, including handler clauses and `resume` |
| Q8 | Thunk forcing | **(b)** dynamic update continuation (revised by Q33 iii) |
| Q9 | `Value` sharing | **(c)** R3: separate `VmValue` and a converter at the engine boundary |
| Q10 | Heap | **(a)** GHC heap / `IORef` cells; own heap + GC stays in the backlog |
| Q11 | Environment and closures | **(b)** E2 closure conversion |
| Q12 | Variable resolution and rebinding | **(b)** compile-time `(depth, index)` |
| Q13 | Records | **(b)** C2 typed layout |
| Q14 | Type representations | **(b)** Y2 interned table |
| Q15 | Pattern matching | **(c)** P1 decision tree + pattern id |
| Q16 | Effect dispatch | **(d)** F4: names at rest, ids at load |
| Q17 | `resume` | **(a)** K1 capture `k`; one-shot only, multi-shot not planned |
| Q18 | Native re-entrancy | **(b)** N2, revised by Q47 to **(c)**: collection loops move to bytecode; the request shape survives only at the engine boundary |
| Q19 | Native identity | **(d)** I4 names at rest, native id at load; **(c)** I3 direct known calls |
| Q20 | Native calling convention | **(c)** uncurried by default with explicit partial construction |
| Q21 | Native/non-native split | **(b)** world/OS + primitives, revised by Q47: collection loops move to bytecode |
| Q22 | Container format | **(c)** B3: binary payload + text index |
| Q23 | Layout and source data | **(a)** L-a per-unit sidecar; **(S-c)** embedded source |
| Q24 | Diagnostic fidelity | **(a)** byte-identical |
| Q25 | Staleness | **(b)** `run` refuses and asks for `build` |
| Q26 | Archive granularity | **(b)** per-unit archives linked at load |
| Q27 | Performance acceptance | **(a)** at least as fast as the interpreter on all six; each workload ≥ 1.0× of the same commit, geomean reported |
| Q28 | Optimisation before parity | **(b)** static known-global calls, static tail calls, constant folding |
| Q29 | Pipeline layers | **(a)** `TypedIR → ANF → CPS → BAMSE`; the two layers themselves land in `0.3.x`, and `0.2.9.0` plans `TypedIR` straight into BAMSE |
| Q30 | `imm` fallback granularity | **(c)** per function/declaration |
| Q31 | Later `freeze` primitive | **(ii)** code identity + captured environment |
| Q32 | CLI surface | `build`, `run`, `--interpreter`, `dump bamse`, `--vm-trace`; TROLL default from the first alpha |
| Q33 | Update frame under CPS | **(iii)** dynamic update continuation; revises Q8 to (b) |
| Q34 | `apply`/`curry`/`uncurry` with natives | **(iii)** two entry points per native |
| Q35 | Cross-engine ABI | **(ii)** request protocol; reopened as Q48 to settle the handler/continuation/cell representation |
| Q36 | Per-unit linking | **(i)** symbolic qualified names; `var` symbols point at the declaring cell |
| Q37 | Source text location | **(i)** in each unit's binary payload |
| Q38 | Alpha and the default | **(i)** tooling-only alpha; TROLL default from the first executing stage |
| Q39 | Performance gate | **(iii)** wall time per workload plus geomean, same commit |
| Q40 | Diagnostic renderer | **(iii)** shared `Diagnostic` record, one renderer |
| Q41 | What stays native | **(ii)** world/OS + number/string/byte and evaluation primitives; non-cycle arrays, `Pairs`, `Functions` and collection loops become bytecode |
| Q42 | Reading of Q41 | **(A)** `@native` names stay; the compiler lowers them to intrinsics |
| Q43 | Cross-unit `var` initialization | **(i)** same order as the interpreter: units in order, declarations then imports |
| Q44 | Q39 gate detail | **(i)** each workload ≥ 1.0×; geomean only reported |
| Q45 | `Diagnostic` refactor timing | **(ii)** inside alpha |
| Q46 | Early-alpha fallback scope | **(i)** scheduler and ABI from beta; all unsupported declarations fall back |
| Q47 | Collection loops | **(a)** runtime-provided bytecode blocks in a read-only runtime unit |
| Q48 | Cross-engine ABI | **H2** shared dynamic runtime, two evaluators; **H3** full stepper is in the backlog |
| Q49 | Artifact consistency | **(i)** derived index; `run` asks for `build` when the index is missing |
| Q50 | "Whole-program" and incrementality | **(W1 + W3)** per-unit back end by default; `--whole-program` later, after `0.2.9.0` |
| Q51 | VM forcing and structural traversal | **(i)** `VmValue`-aware natives with a VM loop hook; the shared-traversal sub-point is Q54 |
| Q52 | Mutable cells across engines | **(i)** VM cells use the interpreter's `Address`/`Value` |
| Q53 | Cross-engine tail calls | **(i)** constant stack inside one engine; **(iii)** escalation is in the backlog |
| A1 | Lazy values at the engine boundary | **(a)** an internal `VEngineRef` in `Value`, covering a VM thunk, closure or continuation |
| A3 | `imm` over VM code | **(i)** whole-run interpreter fallback in `0.2.9.0`; Q31 (ii) later |
| Q54 | Structural traversal in the VM | **(i)** one shared traversal over the shared value view; two implementations rejected |


## 1. What the decisions force

These are not objections to the decisions; they are the places where two
decisions meet and one of them has to be made more precise.

1. **Whole program + `imm` fallback.**  A whole-program VM compiles the program
   before it runs.  `imm` is currently implemented by rewriting the *typed
   AST* (`freezeBlock` / `freezeLambda`) and deep-copying the captured cells,
   and a BAMSE archive deliberately does not keep `TypedIR`.  The decision
   makes the interpreter take over per function/declaration (Q30 c), so the
   two engines run inside one program and the boundary ABI is part of the
   design, not an afterthought.
2. **Default + separate value representation + speed.**  The VM owns a
   `VmValue` (Q9 c) that mirrors the interpreter's shape at the boundary but
   can differ inside: closure conversion (Q11 b), compile-time `(depth,
   index)` (Q12 b) and typed record layouts (Q13 b) are where the speed comes
   from.  The converter sits on every engine crossing, so the acceptance bar
   has to be written down (Q27).
3. **Sidecar + diagnostics.**  A sidecar archive is useful only if a runtime
   error still prints the file, line, column, message and code the interpreter
   prints.  That requires spans and names in the archive; the decision embeds
   the source text as well (Q23 S-c), so a future Mörkö package can run
   without the `.marr` files, and diagnostics are byte-identical (Q24 a).
4. **`Value` as-is + closures and thunks.**  `VClosure` contains a Haskell
   function `Address -> Interp Address`, `VThunk` contains a `TypedExpr`, and
   `Code` contains a `TypedIR.Block`.  A VM closure must name a *code address*
   and a VM environment instead.  "As-is" therefore means the shape of the
   data (`VInt`, `VArray`, `VRecord`, …), not necessarily the module that
   defines it (Q9).
5. **Natives that call back.**  `Arrays.map`, `filter`, `foldl`, `foldr` and
   `zip` are native (`src/Builtins.hs`) and apply a Mårran function from
   Haskell.  The VM lets a native return a call request to the driver instead
   of re-entering it (Q18 b), so the table must keep each looping native's
   state across requests without breaking tail calls, handlers or the one-shot
   `resume` rule.

## 2. Execution model

The interpreter is CPS over `callCC` with a handler stack in `InterpState`.
The VM has to choose how control is represented *in the archive*, not only in
Haskell.

### 2.1 Variants

**E-A — CPS bytecode with defunctionalized continuations.**  Every call
instruction names its continuation: a static label for a direct call, or a
`k` slot for a call whose continuation is computed.  `RETURN v` applies `k`.
A tail call is a call whose `k` is the caller's own `k`.  `resume` captures the
current `k` (a code address plus an environment), which is exactly what
`0.2.8.6` already does with `VTailCall`/`VIndirect`, but as data.  A handler is
installed by an instruction that binds the effect to clause code and a success
continuation.

**E-B — Direct-style stack VM.**  A call pushes a return frame; `RET` pops it.
Handlers are frames on a separate handler stack; performing an operation
unwinds to the handler.  This is the conventional bytecode shape and makes
ordinary calls cheap, but `resume` must capture the unwound part of the value
stack.  The continuation is one-shot (`sUsedConts`), so a segment can be moved
rather than copied, but it is the most delicate part of the VM.

**E-C — Hybrid.**  Direct-style bytecode, with an explicit continuation object
only where an effect handler is in scope.  The static effect row can prove that
some calls cannot perform an effect, but a call inside any handler may still
need to be captured, so the boundary has to be conservative.  Less uniform than
E-A, less delicate than E-B.

**E-D — Basic-block graph, no operand stack.**  ANF produces basic blocks; each
block ends in a call or a return; temporaries live in frame slots.  This is
CPS-shaped like E-A but does not keep a separate operand stack.  It can be
combined with E-A (a CPS block graph) or with E-B (a direct block graph).

The same tiny program in the three shapes (temporaries named for clarity):

```marr
funct add (a Int) (b Int) : Int = + a b

funct main () : {Output} () =
  val s = add 1 2;
  sayn (show s)
```

```text
stack:   main:  CONST 1; CONST 2; CALL add 2; CALL show 1; CALL sayn 1; RET ()
         add:   LOADARG 0; LOADARG 1; ADD; RET

slots:   main:  r0 = 1; r1 = 2; r2 = CALL add(r0, r1); r3 = CALL show(r2)
                CALL sayn(r3); RET ()
         add:   r0 = ARG 0; r1 = ARG 1; r2 = ADD(r0, r1); RET r2

CPS:     main(k0): r0 = 1; r1 = 2; CALL add(k1, r0, r1)
         k1(v):   r2 = CALL show(k2, v)
         k2(v):   CALL sayn(k0, v)

         add(k, a, b): CALL k(ADD(a, b))
```

The CPS form shows the cost and the benefit: every call carries a `k`, but a
tail call is just `CALL k(...)`, `resume` is a `k` value, and the driver never
needs a Haskell stack.

### 2.2 Design points

**Q4. Which control model?**
- (a) E-A CPS bytecode — `resume` and handlers are uniform, a tail call is a call with the caller's `k`; cost: every call carries a `k`, and CPS-converting blocks/`match` is the largest compiler job.
- (b) E-B direct stack — ordinary calls are cheaper and conventional; `resume` must capture and move a stack segment, the most delicate code in the VM, and a bug there breaks effects.
- (c) E-C hybrid — direct style for ordinary calls; the "where is a `k` needed" boundary is conservative, the VM has two control models, and both must be tested.
- (d) E-D block graph — no operand stack and a natural fit for ANF; it is not a separate control model, so it still has to be CPS-shaped or direct (a refinement of (a)/(b), not a replacement).
- **Decision: (a).**

**Q5. How are instructions dispatched?**
- (a) flat opcode array — serializable, simple, one `case`; dispatch is slower than threaded code, and one huge `case` is awkward to extend.
- (b) boxed instruction records — easiest to extend and to print in a dump; more memory and indirection, visibly slower than (a).
- (c) Haskell closures per basic block — fastest under GHC; cannot be serialized, so the loader needs a decode-to-closures layer and there are two representations of code.
- (d) threaded code — an opcode array whose entries carry the next handler (direct threading) or a table of code pointers; dispatch is the fastest of the four, but the threaded form is a load-time product, so BAMSE stores opcodes and the loader builds the threading table.  **Decision: (d).**

**Q6. Where do operands live?**
- (a) operand stack — compact and conventional; many push/pop pairs and shuffles, and code generation is harder.
- (b) frame slots / three-address ANF — no shuffles, matches the ANF step; needs a slot allocator and a frame that is often larger than a stack would be.
- (c) accumulator + stack — fewer instructions for binary operations; the asymmetry complicates multi-argument calls and CPS.
- (d) no temporaries (tree in the instruction) — the archive becomes a serialized AST, directly against V1(a), and the runtime walks a tree again.
- **Decision: (a).**

**Q7. What is the tail-call guarantee?**
- (a) self tail calls only — simplest; mutual recursion and calls through a helper grow, a visible regression against `0.2.8.6`.
- (b) every syntactic tail position — parity with the interpreter on ordinary tails; needs a tail-position analysis of `if`, blocks, `match` and guards.
- (c) (b) plus handler clauses and `resume` — full parity; hardest, because a tail position inside a handler still has to preserve that handler's stack.
- **Decision: (c).**

**Q8. How is a thunk forced?**
- (a) update frame on the VM stack — the classic scheme, the cell is written on return; needs a frame kind and a blackhole state, but is easier to trace.
- (b) update continuation — natural under CPS and needs no separate frame kind; every thunk entry carries a `k`, and tracing is less obvious.
- (c) nested driver loop inside `force` — least code; a chain of thunks grows the Haskell stack again, which is the `0.2.8.5` behaviour `0.2.8.6` removed.
- Write-back: a direct `cell := v` is simpler and smaller, and sharing is preserved as long as everyone holds the same cell; `VIndirect` is only needed to memoise chain forwarding as the interpreter does, and a VM without `imm` may not need it at all.
- **Decision: (b), revised by Q33 (iii).**  Under CPS the update frame becomes a dynamic update continuation; the operand-stack frame of (a) is not used.

## 3. Values, store, environments

`src/Interpreter.hs` has:

```haskell
data Address = Address { addrId :: !Int, addrCell :: IORef Value }
data Env     = Env { bindings :: TextMap (Mutability, Address)
                   , parent   :: Maybe EnvId }
data Value   = … | VArray (Vector Address) | VPair Address Address
             | VRecord EnvId | VEnum Text [(Mutability, Address)]
             | VClosure EnvId (Maybe (IntMap Address)) (Maybe Code)
                        (Address -> Interp Address)
             | VThunk TypedExpr EnvId | VPartial EnvId Text [Address] Int …
             | VType TypeRep | VTypeApp Address [TypeRep] | VBottom
```

The `IORef` store is deliberate: GHC's GC traces it precisely, keeps cycles and
keeps whatever a captured continuation still points at.  A hand-written heap
would have to scan Haskell stack frames for addresses, which is why the
interpreter does not have one.

### 3.1 Variants

**R1 — one `Value`, one store.**  TROLL reuses `Value`, `Address` and (perhaps)
`Env`; `Code` gains a VM variant (or `VClosure` gains a VM code address).  All
natives keep working unchanged because they already speak `Value`.  The
Haskell-function field of a VM closure points at the VM driver, so applying it
is a normal function call from the interpreter's point of view.

**R2 — one `Value`, VM-owned closures and envs.**  Values are shared (natives
and printing are unchanged), but a VM closure is a new `Value` constructor
holding a BAMSE code address and a VM environment; the interpreter's `applyTo`
knows what to do with it (or only the VM does).

**R3 — two value worlds.**  `VmValue` / `VmCell` are separate; the native
bridge converts at every call.  Cleanest separation, largest amount of
conversion code, two heaps and two notions of sharing to keep in step.

**E1 — linked environments.**  `Env` frames with `TextMap`, as the interpreter:
name lookup walks the parent chain; `:=` writes the cell where the name was
declared.  Semantics-faithful, slow.

**E2 — closure conversion.**  Every lambda stores a flat vector of exactly its
free variables; locals live in frame slots; a variable is `(depth, index)`
resolved at compile time.  This is the main reason a VM is faster than the
interpreter, and it is observable only if a diagnostic prints a variable name
(keep the name table).  Rebinding `x := …` must write the same cell, so a
captured `var` is still a cell, not a copied value.

**E3 — hybrid.**  Locals in frame slots, captured variables in a flat vector,
module-level names in a global slot table.  Least risk of a full rewrite.

**C1 — records stay `VRecord EnvId`.**  Field access by name, record extension
builds a child environment.  Exactly the interpreter's semantics; a name lookup
per access.

**C2 — records get a layout.**  The compiler knows the record type at each
access, so a field is a slot; `with`/extension builds a new layout; a name table
is kept for printing and for `stringify`.  This changes the value shape, which
V5 may or may not allow.

**Y1 — type representations are structural constants.**  `with [Int]` serializes
`TypeRep` as a tree (shape, enum cases, field names) in the constant pool.

**Y2 — type representations are interned.**  The archive has a type table;
`VType` holds an id; structural equality/printing uses the table.

**P1 — patterns compile to a decision tree.**  Tests (constructor id, integer,
pair, field presence) and jumps; no pattern data in the archive.  Errors at a
`match` need synthetic spans/messages if the interpreter's wording is to match.

**P2 — a `MATCH` instruction carries serialized patterns.**  The runtime matches
the way the interpreter does; the archive is larger, the compiler simpler, and
the existing diagnostics are easy to preserve.

### 3.2 Design points

**Q9. How much of `Value` does TROLL share?**
- (a) R1 (one `Value`, one store, VM code variant) — natives and printing work unchanged, one heap and one GC; VM code leaks into `Value`/`Code`, the two engines are coupled, and a VM closure cannot be frozen for `imm` (fine if fallback is whole-program).
- (b) R2 (shared `Value`, VM closures/envs) — natives and printing stay free while environments are VM-owned; the interpreter's `applyTo` must understand VM closures or never meet them, so mixed execution is limited.
- (c) R3 (separate `VmValue` + converter) — clean boundary and a representation that can evolve; a converter on every native call, two heaps/GCs, and a risk that printing, `VBottom` or sharing diverge.
- If (a)/(b): an internal VM constructor is invisible only if `pretty`/`stringify`/pattern matching reject it the way `VTailCall` is rejected today, and `freeze` must never see it.
- **Decision: (c).**  Because Q30 is (c), the converter sits at every engine crossing, not only at native calls; it has to preserve identity for `VBottom`, `VType`, records, arrays and open thunks, or sharing and effects diverge.

**Q10. Heap.**
- (a) GHC heap / `IORef` cells, as now — GHC's GC, cycles and captured continuations work; boxing and pointer indirection cap speed.
- (b) VM heap array with its own GC — compact and fast; the GC must find addresses in Haskell stack frames and continuations, which is a `0.3.x`-scale project (`design/vm-0.2.9.md` §5.1).
- (c) hybrid — optimise only hot values; two ownership models and a harder correctness argument.
- **Decision: (a).**  (b) is deferred: a VM heap with its own GC stays in the backlog as the `0.3.x`-scale item it already is.

**Q11. Environment and closures.**
- (a) E1 linked frames — 1:1 with the interpreter, quickest to build; every access is a `TextMap` lookup, so speed stays close to the interpreter.
- (b) E2 closure conversion — the main speed win; harder codegen, and `rebind`/imported names must still write the same cells, plus a name table for diagnostics.
- (c) E3 hybrid — middle ground; three access cases (local slot, capture vector, global slot), more code but less semantic risk.
- **Decision: (b).**

**Q12. Variable resolution and rebinding.**
- (a) run-time name map — exactly the interpreter's behaviour, including rebind and imported aliases; strings in the hot path.
- (b) compile-time `(depth, index)` — fast; requires an argument that lexical nesting plus rebinding and imported `var` aliases still target the same cell.
- (c) global slots + local indices — fast top level and locals; needs a global slot table and a rule for imported aliases, and the same cell-identity argument.
- This is a semantic constraint, not a free choice: whichever option is picked, an assignment must reach the cell the interpreter would reach, or behaviour changes silently.
- **Decision: (b).**  The cell-identity argument has to cover Q30 c as well: an interpreted declaration and a VM declaration must address the same `var` cell at the boundary.

**Q13. Records.**
- (a) C1 exactly as the interpreter — exact semantics, `with`/extension and `freeze` behave as now; a name lookup per field access.
- (b) C2 typed layout — fast access; changes the `VmValue` shape (V5 constrains the interpreter's `Value`, not `VmValue`), needs layouts for row-polymorphic record types and a new story for `with`, printing and `freeze`.
- (c) C1 now, C2 later — low risk in the alphas; two record implementations eventually, and code compiled for one has to be revisited.
- **Decision: (b).**  With Q9 c this changes only `VmValue`; the converter must rebuild `VRecord EnvId` for the interpreter, including the `with` and printing behaviour.

**Q14. Type representations.**
- (a) Y1 structural constants — simple and deterministic; duplicate representations in the pool, a slightly larger archive.
- (b) Y2 interned table — compact, equality by id; needs a canonical ordering and a rebuild step at load.
- (c) dedicated writer over `TypedIR.TypeRep` — reuses existing printing and equality; pulls `TypedIR`/`Types` into the VM and makes the archive depend on AST modules, against the "archive is not an AST" spirit of V1(a).
- **Decision: (b).**

**Q15. Pattern matching.**
- (a) P1 decision tree — fast runtime, no pattern data in the archive; match/field failures must be synthesised, so exact wording and spans are harder.
- (b) P2 `MATCH` with patterns — exact diagnostics and a simpler compiler; patterns in the archive, a slower runtime, and a pattern serializer to design.
- (c) P1 + pattern id — (a) speed with (b)-like diagnostics; two sources of truth that must be kept in sync.
- **Decision: (c).**

## 4. Effects and handlers

The interpreter keeps `[HandlerFrame]` in `InterpState`; a frame has an effect
identity, clauses by operation name, arities, and a success continuation.
`resume` is one-shot (`sUsedConts`), and `Error` is a separate abort channel
below `ContT`, not a resumable handler.

### 4.1 Variants

**F1 — names.**  Handler frames and operations are keyed by effect name and
operation name, as now.  Exact behaviour, string comparisons at every perform.

**F2 — numeric ids.**  The compiler assigns an id to every effect and operation
in the whole program; handler frames and `PERFORM` use ids.  A name table keeps
diagnostics readable.  Stable only within one archive, which is fine for a
whole-program VM.

**F3 — pre-resolved call sites.**  Each `PERFORM` names an operation id; the
handler search is still dynamic (the same operation may be handled by different
handlers at different times), but the name lookup disappears.

**F4 — names at rest, ids at load.**  The archive stores qualified effect and
operation names; the loader or linker builds a global table and patches every
`PERFORM` and handler installation to a dense runtime id.  Deterministic and
friendly to per-unit archives, with fast run-time comparison; the price is a
shared table that both engines must use at the fallback boundary.

**K1 — `resume` captures `k`.**  Natural under E-A: the handler clause receives
the continuation as a first-class value; the one-shot flag lives in the
continuation object.  Under E-B this becomes a stack-segment capture.

**K2 — `resume` copies a stack segment.**  Natural under E-B; one-shot means
the segment can be moved to the continuation and freed after the resume.

**K3 — no `resume` in the first alphas.**  A program that uses `resume` falls
back to the interpreter (whole-program) until the feature lands.  This is a
scope decision, not an architecture one.

### 4.2 Design points

**Q16. Effect dispatch.**
- (a) F1 names — exactly the interpreter's behaviour and no extra table; a string comparison for every `PERFORM`, and a typo is a run-time "no handler" rather than a load error.
- (b) F2 numeric ids — fast dispatch and a compact archive; ids are stable only within one archive, need a name table for diagnostics, and two builds of one source can differ byte-for-byte.
- (c) F3 pre-resolved operation ids — removes the name lookup at the call site; the handler search is still dynamic, so the handler stack must still be scanned, and the same table/naming cost as (b) remains.
- (d) F4 names at rest, ids at load — deterministic, per-unit-friendly archives and fast run-time comparison; the loader/linker builds the table, and the interpreter fallback must use the same ids at the boundary.
- If (b)/(c): effect ids are assigned by the whole-program compiler, so the archive is not byte-identical between builds unless ids are derived from the source order deterministically.
- **Decision: (d) F4.**

**Q17. `resume`.**
- (a) K1 capture `k` — natural under CPS, one continuation object, the one-shot flag is local; does not work if the control model is direct-style.
- (b) K2 stack segment — works under direct-style; capturing/moving the segment is the most delicate code in the VM, and a bug silently changes effect behaviour.
- (c) K3 no `resume` in early alphas — smaller scope and a safer first release; every program that uses `resume` runs on the interpreter, so the VM suite is incomplete until the feature lands.
- Confirm one-shot is the only requirement; if multi-shot is ever wanted, K1/K2 both change shape and `imm`/`freeze` already rejects capturing `resume`.
- **Decision: (a).**  One-shot is the rule; multi-shot continuations are not planned.

## 5. Natives

`Arrays.map` etc. are native Haskell that apply a Mårran function through
`applyTo`.  `VPartial` keeps already-received arguments as addresses so a
snapshot can see them.  The interpreter applies natives one argument at a
time; the VM takes the uncurried path by default (Q20 c) and builds an explicit
partial where a native is used as a value.

### 5.1 Variants

**N1 — native callback re-enters the driver.**  The native receives a Haskell
callback that runs a nested dispatch loop on the current VM state.  Simple for
`map`/`filter`/`fold` (each element call returns before the next), but the
nested loop must share the handler stack, the heap and the tail-call state, and
must not capture a continuation across the boundary.

**N2 — native returns a request to the driver.**  `NATIVE` either returns a
value or a `Call(f, arg, k)` request; the driver performs the call and resumes
the native with a continuation.  Collection loops become explicit state
machines; no nested loop, no hidden re-entry, but every looping native is
rewritten.

**N3 — move the loops to bytecode.**  `map`/`filter`/`fold`/`zip` become
compiled Mårran (or a bytecode loop) that calls the function; natives remain
only for primitives and the outside world.  No re-entrancy in the hot path, but
the standard library changes internally and its performance profile must be
re-measured.

**I1 — natives are named in the archive.**  A native instruction stores the
module and name; the loader resolves it against `Builtins`; unknown name is a
load error.

**I2 — natives are numbered.**  The compiler assigns a stable id; the loader
checks a builtin-table version.  Smaller and faster, but a compiler/archive
coupling to police.

**I3 — direct calls for known natives, generic `APPLY` otherwise.**  Saturating
a known native at compile time avoids the partial-application machinery.

**I4 — names at rest, native id at load.**  The archive stores the module and
name; the loader resolves them against `Builtins` and rewrites the instruction
to a table index.  Portable and per-unit-friendly, with no per-call string
comparison; the loader is the only place that knows the builtin table.

### 5.2 Design points

**Q18. Native re-entrancy.**
- (a) N1 callback re-enters the driver — least change to the native table; the nested loop must share the handler stack, the heap and the tail-call state, and a mistake breaks constant space or continuation identity.
- (b) N2 request to the driver — no nested loop, tail calls and the handler stack stay under the driver's control; every looping native becomes a state machine, a large rewrite across the collection functions.
- (c) N3 loops move to bytecode — no re-entrancy in the hot path and a simpler VM; the standard library changes internally, and order/laziness/effects and the benchmark baseline must be re-proved.
- **Decision: (b), revised 2026-12-06 by Q47 to (c).**  The collection loops move to bytecode, so no standard-library native needs to call back into the evaluator.  The request shape survives only at the engine boundary (Q48).

**Q19. Native identity.**
- (a) I1 names in the archive — stable, readable and portable; a name lookup at load and possibly per call, and a typo becomes a load error instead of a compile error.
- (b) I2 numeric ids — compact and fast; coupled to the order of `Builtins`, needs a version check, and reordering the table invalidates archives.
- (c) I3 direct known calls + generic `APPLY` — fast for hot natives; two call paths to maintain, and first-class/partial natives still need the generic path.
- (d) I4 names at rest, native id at load — deterministic and per-unit-friendly, no per-call string comparison; the loader resolves against `Builtins`.
- **Decision: (d) I4, with (c) I3 for direct known calls.**  The `apply`/`curry`/`uncurry` path follows Q34 (iii).

**Q20. Native calling convention.**
- (a) unary only — 1:1 with the language and the interpreter, partial application and printing are trivial; `f a b` costs two calls and two frames.
- (b) saturated fast path with curried fallback — fewer frames and faster hot calls; needs arity analysis plus a correct fallback for `apply`, partials and `with`, and printing must still say `<partial: name>`.
- (c) uncurried by default with explicit partial construction — fastest; the partial/currying semantics and printing become part of the VM rather than the surface rule, and `apply` must bridge both forms.
- **Decision: (c).**

**Q21. Which operations stay native?**
- (a) only world/OS and arithmetic — minimal re-entrancy and a simpler VM; `map`/`filter`/`fold` must exist in bytecode or Mårran, and the performance baseline changes.
- (b) world + current collection loops — the standard library stays as it is; the re-entrancy issue of Q18 remains and the native loops keep their current performance.
- (c) exactly the current `Builtins` list — no behaviour or performance movement; every current native (including exotic ones) stays on the re-entrancy boundary.
- **Decision: (b), revised 2026-12-06 by Q47.**  World/OS and the number/string/byte primitives stay native; the collection loops move to bytecode, so the re-entrancy issue of Q18 no longer applies to them.

## 6. BAMSE container, spans, tooling

`ilyn` is a deterministic text format (`.marran/ilyn/*.ilyn`, `marr.ilyn`
index/bundle, `compilerVersion` in every document).  A sidecar can follow the
same conventions or be a binary blob.

### 6.1 Variants

**B1 — text BAMSE.**  An `ilyn`-style document: constants, code arrays, metadata
and spans as text.  Inspectable, diffable, deterministic, no binary decoder to
get wrong; larger and slower to parse.  At this program size the parse cost is
unlikely to matter.

**B2 — binary BAMSE.**  Magic, version, tables, fixed-width instructions.
Compact and fast; needs a careful encoder/decoder and makes a hex dump the
debugger.

**B3 — binary payload + text metadata.**  The code and constants are binary; a
sidecar `marr.bamse` index is text.  More moving parts, but Mörkö and the LSP
can read the metadata without decoding code.

**L-a — per-unit sidecar.**  `.marran/bamse/<unit>.bamse`, mirroring
`.marran/ilyn/<unit>.ilyn`, plus `marr.bamse` as the index.  Matches the
existing unit model, but the VM is whole-program, so the loader links units at
start-up.

**L-b — one whole-program archive.**  `.marran/bamse/marr.bamse` contains every
unit; any edit recompiles it.  Simplest whole-program artifact.

**L-c — next to the source.**  `Foo.marr.bamse` next to `Foo.marr`; visible and
easy to ship, but it is a build artifact and would need ignoring by git.

**L-d — inside the `ilyn` bundle.**  A `bamse` section in `marr.ilyn`; one file
per project, but the interface format grows a second purpose.

**S-a — full spans.**  A span table and a span index on every instruction; file
table; no source text.

**S-b — spans only where an instruction can fail.**  Smaller archive, coarser
errors (the instruction's nearest span is not always the expression the
interpreter points at).

**S-c — spans + embedded source.**  The archive can render a diagnostic without
the `.marr` files; needed if a Mörkö package is distributed as bytecode only.

### 6.2 Design points

**Q22. Container format.**
- (a) B1 text — inspectable, diffable and deterministic, no binary decoder to get wrong; larger, a parse cost at load, and committing to text as the final format if (a) is final rather than a prototype.
- (b) B2 binary — compact and fast to load; an encoder/decoder to maintain, hex-dump debugging, and format changes are expensive.
- (c) B3 binary + text index — metadata readable by tools while code stays compact; two files and two formats to keep in sync.
- **Decision: (c).**

**Q23. Layout and name.**
- (a) L-a per-unit sidecar — mirrors `.marran/ilyn` and allows incremental compilation; the whole-program VM needs a linker and a symbol table, and there are more artifacts.
- (b) L-b one whole-program archive — simplest artifact and the best base for whole-program optimisation; any edit recompiles everything.
- (c) L-c next to the source — visible and easy to ship; it is a build artifact in the tree, needs ignoring, and stale copies are easy to run.
- (d) L-d inside the `ilyn` bundle — one file per project; the interface format takes on a second role, and the LSP/Mörkö must parse more.
- Source data: S-c embedded text — self-contained diagnostics, larger archive; S-a paths — smaller, but the sources must exist at run time; S-b spans only — smallest, no source quotes and coarser errors.
- **Decision: (a) L-a with (S-c) embedded source.**

**Q24. Span/name fidelity.**
- (a) byte-identical diagnostics — the suite and guide pass unchanged and the archive keeps the most name/span data; the VM is coupled to the interpreter's wording, and every later diagnostic edit must touch both engines.
- (b) same code and span, wording free — less data and less coupling; substring assertions may fail and the documentation must allow different messages.
- (c) same category — least data; the suite and guide have to be weakened and users see different messages from the two engines.
- **Decision: (a).**  The rule is the performing call: the application that
  divided or performed `error`, never the callee's declaration and never the
  statement around it.  A tail call keeps its position too.  The interpreter
  follows it for every expression node, and the machine records the same span
  on the instruction, so both engines print the same position for every
  `E0020` case.

**Q25. Staleness.**
- (a) `run` silently recompiles — always correct; hidden work and latency, and the sidecar is only a cache.
- (b) `run` refuses and asks for `build` — predictable artifacts; the user must build, and a stale archive is a hard error.
- (c) trust the archive — fastest path; a stale archive runs code that no longer matches the source, unsafe once archives are distributed.
- **Decision: (b).**

**Q26. Archive granularity for a whole-program VM.**
- (a) one archive (L-b) — simple and best for whole-program optimisation; no incrementality, every edit recompiles all units.
- (b) per-unit archives linked at load (L-a) — incremental and mirrors the unit model; a linker, symbol resolution and cross-unit version checks are new code.
- **Decision: (b).**

**Q27. Performance acceptance for `0.2.9.0`.**
- (a) at least as fast as the interpreter on all six workloads — the strongest user story; ambitious with V5 as-is and may force optimisations that conflict with V5.
- (b) no worse than 2×, faster on tail-heavy/loop workloads — realistic for a boxed VM; some workloads stay slower and the report must say so.
- (c) correctness only in `0.2.9.0`, speed in `0.3.x` — the shortest path to a working VM; users may not see a win, and speed work is deferred.
- **Decision: (a).**

**Q28. Optimisation before parity.**
- (a) none — fewest bugs and parity first; a slow baseline that is later reworked.
- (b) static calls to known globals, static tail calls, constant folding — a modest win with limited risk; still needs tail/global analysis and tests.
- (c) full closure conversion/unboxing before the first release — maximum speed; conflicts with V5, adds much new semantics, and delays parity.
- **Decision: (b).**

**Q29. Pipeline layers.**
- (a) `TypedIR → ANF → CPS → BAMSE` — each layer can be dumped and tested; the most code and the most chances to disagree with the reference.
- (b) `TypedIR → CPS → BAMSE` — less code; ANF is implicit inside the CPS conversion, so it is harder to inspect.
- (c) `TypedIR → BAMSE` directly — least code; control and values are mixed in one step, the hardest to debug.
- **Decision: (a).**

**Schedule (2026-12-10).**  (a) stands as the shape the pipeline should reach,
but the two layers move to `0.3.x`: `0.2.9.0` plans `TypedIR` straight into
BAMSE, which is what `src/BamseGen.hs` has been doing through the whole Greek
series.  The archive's control model is already the one Q4 (a) and Q33 (iii)
chose -- a call names its continuation, `resume` captures a computed `k`, and a
thunk is forced by an update continuation -- so what is missing is the separate
`ANF.Chunk` and `CPS.Chunk` with their own dumps, not the CPS shape of the
bytecode.  The layers are wanted where they pay: the `0.3.x` runtime, the
compact values and the input of an optimizing backend (NC11).

## 7. `imm` and the interpreter boundary

The interpreter implements `imm` by rewriting the typed AST of the captured
code (`freezeBlock`, `freezeLambda`, `freezeCell`), so the frozen closure runs
different code over copied cells.  A BAMSE archive has no typed AST.  The
decisions take interpreter fallback, which needs a granularity.

**Q30. `imm` fallback granularity.**
- (a) whole program — the VM stays a pure whole-program engine and no values cross an engine boundary; any program that mentions `imm` loses the VM entirely, so the fallback needs a visible notice.
- (b) per module — more programs use the VM; the two engines must share values, closures, thunks and the handler stack, and one program is compiled by two paths.
- (c) per function/declaration — the most VM coverage; the hardest interop, effectively two runtimes in one program, and the highest risk that sharing or effects diverge.
- If (b)/(c), Q9 and Q17 change accordingly, because a value or continuation can cross the boundary.
- **Decision: (c).**  With Q9 (c) and Q4 (a), a value crosses as `VmValue ↔ Value` through the converter and an interpreted declaration can be called from VM code and vice versa; `resume` across the boundary must still be one-shot (Q17).

**Q31. A later `freeze` primitive.**
- (i) keep `TypedIR` for declarations that can be frozen — exact `freeze` semantics; the archive carries `TypedIR` for part of the code, contrary to V1(a) for that part.
- (ii) represent freezable code in BAMSE with a code identity and a captured environment — the semantics moves into the VM; BAMSE needs a code+capture form and a freeze operation, a larger format.
- (iii) implement `freeze` by deep-copying the value graph and leaving code shared — simple; freezing must isolate the captured `var` cells and every read of them, so sharing code alone is not enough and the risk of changing semantics is real.
- **Decision: (ii).**

## 8. Alpha slicing and process

A possible ladder (not a proposal, just the shape of one).  The stages are
ordered, and each is tagged with the next Greek letter (`v0.2.9.0-alpha`,
`v0.2.9.0-beta`, …), and the final release is `v0.2.9.0`.

| stage | deliverable | gate |
|---|---|---|
| alpha | BAMSE schema, writer, reader, disassembler, symbol-only `build`; shared `Diagnostic` record refactor; no execution | deterministic bytes, malformed archive diagnostics |
| beta | loader + core TROLL: constants, locals, calls, tail calls, arithmetic, `sayn`; shared scheduler and fallback for unsupported declarations | straight-line programs equal the interpreter |
| gamma | laziness (thunks/update), closures, currying/partials, arrays/pairs/enums/records, `match`, recursion | the subset of the suite that uses no effects |
| delta | effects/handlers/`resume`, `Error`, `with`/type reps, natives | effect examples equal the interpreter |
| epsilon | whole stdlib + whole suite + differential runner; the §11 constructs compiled | the whole suite (1004 examples) green on TROLL with `Strict.uncompiled` empty; both differential runners green |
| zeta | performance pass and report | final `0.2.9.0` |

**Deferred applications (gamma).**  The beta generator refuses a declaration
that would consume a deferred value in a position it evaluates eagerly, because
the only delayed form it emits is a call to an imported declaration.  Gamma
lifts that refusal by deferring the application itself: an operand that may hold
a deferred cell makes the enclosing native application or local call carry the
`delayed` flag, so the cell holds the application and the evaluator performs it
when the value is forced.  Both forms already exist in the VM -- `NATIVE` and
`PERFORM` with the flag allocate a `VDefer` of the application, and `CALL` with
the flag defers a compiled block through `runBlock` -- so the change is in the
generator's analysis and in the flags it emits, not in the instruction set.
Since a deferred cell can now survive in a binding and be handed around, the
runtime treats it as the thunk it replaces: a snapshot copies it (freezing the
callee and the arguments) and a statement forces its value before `POP` drops
it, so the `imm` copy and the S-Expr rule of statements stay the interpreter's.

**Closures and partial application (gamma).**  A lambda becomes an anonymous
block of the unit.  The generator numbers the lambdas of each declaration,
plans the body in a forced position, and records the free variables that are
runtime locals as captures; the frame of the block is its parameter followed by
those cells, and `LOADCAP` reads them.  The creation site pushes the captured
cells and emits `CLOSURE`, so capture is by reference and a closure shares the
binding with the block that made it.

A compiled block stays an operand while a call enters it directly.  When it
leaves the operand stack it is boxed as `VBlockClosure`, which carries the
block, a partial application's argument prefix and the captured cells and is
applied through `applyValue`, one argument at a time.  That is the same shape
as the interpreter's own partials, so a closure crosses the boundary in either
direction; a snapshot copies it by freezing the prefix and the captures and
running the same immutable block.  `CALL` and `TAILCALL` now accept fewer
arguments (a partial), exactly the block's arity (a direct entry) and more (the
block's result applied to the rest), and `freeVars` is no longer always zero.

**Arrays and pairs (gamma).**  A literal builds the interpreter's aggregate,
not a second shape: `ARRAY n` and `PAIR` store the cells the operand stack
carried, exactly as the interpreter's literal stores the thunks it allocated
for each element and each component.  Either engine therefore reads the other's
aggregate with `alen`, `at`, `fst` and `snd`.  An element and the two
components of a pair are thunks in the interpreter, so the generator plans them
in a delayed position whatever position the literal stands in: a pure call
stays eager, an impure one takes the deferred form and runs when something
forces the aggregate -- `sayn` descends into it, `alen` does not.  A parameter
or a result may be `[T]` or `(A, B)` as long as its components are supported
types, because the machine keeps an aggregate as one address and never looks
inside on its own.

**Records (gamma).**  A record is an environment of cells, which the machine
already has.  `CONSTRUCT` opens the environment from the field cells the stack
carries, with the names and mutabilities of the constant's `TYPE` entry, and
`FIELDGET` forces the receiver and hands on one field's cell without forcing
it.  The field order is the canonical sorted order in both engines -- the
`TYPE` entry sorts the fields, the generator emits the pushes in that order,
and the interpreter's `Env` is a `Map` keyed by the same names -- so a record
built by either engine is read by the other.  A field is a thunk in the
interpreter, so it is planned as a delayed position: a pure call stays eager,
an impure one takes the deferred form and runs when the field is forced, and
reading one field does not run another or force the record's other fields.

The table the constructor needs is filled in the same increment.  A `CCtor`
names the canonical `ilyn` text of its record type; the builder deduplicates
the texts of a unit, the linker merges the units into one sorted `TYPE` table
and rewrites every constructor's index, and the loader decodes an entry once
into the existing `IR.TypeRep` instead of a second type grammar.  A record
update is the same constructor: the checker expands it to the base's full field
list, with each inherited field a read through the base.  Records with a `var`
or `imm` field stay with the interpreter for now.

A declaration used as a value is the binding the interpreter already made, so
every mention is the same address: the schema's `CLOSURE.value` pushes an
imported declaration's own closure, `NATIVEVAL` pushes a native's root binding,
and a declaration of the same unit is reached by a self-import that the loader
resolves by name without exporting it.  A call in a forced position to a
declaration the unit left to the interpreter uses the same self-import, so a
caller is not dropped merely because its callee is; the call reaches the
interpreter's binding and runs exactly where the interpreter would run it.
`===` therefore sees one address in both engines, for a private helper as for
an exported declaration.  A `val`
binding is its own cell (`FRESH`), which keeps `===` on bindings faithful as
well.  Lambdas, local closures, calls through a value and partial applications
of local, imported and native functions are compiled; handlers remain the next
gamma increment.

**Enums (gamma).**  A constructor is the machine's one `CONSTRUCT`.  Its
`CCtor` constant names the case and the mutability of each field, and the
instruction builds exactly the interpreter's `VEnum` -- the case name and one
cell per field -- so a value built by either engine prints, compares and
crosses the boundary the same way.  A nullary constructor is a value in the
interpreter, so a bare `None` becomes a `CONSTRUCT` with no fields; a case with
fields is a function, so `Some 5` becomes a `CONSTRUCT` with the fields on the
stack.  A field is a thunk in the interpreter and is planned as a delayed
position, so an impure field runs when the value is shown, not when it is
built, and a `var` or `imm` field allocates the cell the interpreter would.

The `ENUM` table is filled in the same increment.  Each unit publishes the
declarations its compiled constructors name.  A field type is rendered on its
own, so the declaration's parameters are seeded first: otherwise every field
would number its variables from `a0` and two parameters would collapse into
one name.  The builder interns each rendered field type in the unit's `TYPE`
table, the linker rebases the entry's string and type indices beside the
constants, and the merged archive carries one entry per declaration it
compiles.  A type that names an enumeration is now supported in a signature as
well: the machine keeps one address and never looks inside, so `Maybe#[Int]`
passes a parameter and a result as any other value does.

A constructor of an enumeration declared in another unit has no compiled
constant here, so it stays an import and the caller reaches it through the AB8
boundary.  The interpreter's declaration is the value itself when the case is
nullary and a function otherwise, so `Some 5` calls the import with its field
and a bare `None` calls it with none.  The call keeps the interpreter's
call-by-need order like any other imported call.

**`match` (gamma).**  A match is a chain of tests and jumps; the decision tree
is in the code, not in the archive (Q15 c).  The subject is evaluated once,
forced with `FORCE` where the match stands -- the same normalisation the
interpreter does before it looks at a clause -- and parked in a slot of the
frame, so every test reloads it and the operand stack is empty between a test
and the branch it guards.  A clause's written alternatives bind the same names,
so the clause allocates one slot per name before any of them is generated; each
alternative is a sequence of tests that jump to a failure label, the accepted
one jumps into the clause body, and a failing clause falls through to the next
one.  The checker proves the clause set total, so the fall-through of the last
clause is unreachable and compiled code has no "no clause matched" path.

Four instructions cover the supported patterns: `CASE` compares the case name
and the arity, `CASEFIELD` hands on the cell of one field, `TESTCONST` compares
an integer, float, string, Boolean or unit literal by the constant's own kind,
and `PAIRGET` hands on a component of a pair.  A name binds the cell itself, so
the body reads what the interpreter's clause environment holds, and a field is
a cell a nested pattern descends into without forcing it.  A guard is an
ordinary condition after the pattern, so `JUMPIFNOT` to the clause's failure
label is enough; `as` binds the whole value before the tests of the pattern it
wraps; a nested `match` is an ordinary expression of its clause.

A pattern the machine cannot test stays with the interpreter: `val e` compares
with `==`, an array pattern slices the subject's buffer, a cast pattern is a
type-directed step, and `|->`/`<-|` take a subject apart by structure.  The
refusal is per declaration, so the rest of the unit still compiles.

The `PAT` table is filled in the same increment.  Each entry carries the kind
and the canonical text the shared pretty-printer writes; the builder
deduplicates and sorts them so two builds of a unit agree, the linker
concatenates the tables of the linked units and rewrites every `MATCH` operand,
and the operand of a `MATCH` indexes the alternative whose tests follow it.

**Recursion (gamma).**  A call in a forced position is always admitted: the
machine runs it where the interpreter would, and may leave the callee to the
interpreter through the unit's self-import.  A call the compiled code would run
*early* -- an eager call in a delayed or strict position -- is admitted only
when its callee is pure, because the interpreter would have postponed it and
running it now would reorder effects.  Admission is a fixed point over that
rule: every declaration is a candidate, and a declaration whose early callee is
not admitted is refused.  A refused declaration therefore no longer drags its
forced callers with it; only the declarations that must run early are refused.
Purity is the opposite concern.  A function is pure when nothing it
calls can be observed *and* when it is sure to produce a value, so a cyclic
declaration is never pure and the exclusion cascades to everything that calls
it.  That is what keeps call-by-need intact: `val never = spin 0` compiles, and
`spin` runs only when the binding is forced, because a call to a cyclic callee
in a delayed position takes the deferred form.  A partial application of a
recursive function is the exception that proves the rule: it only builds a
closure, so its plan records a forced position and the callee has to be a block
the closure can name, not a pure function.

A call in a syntactic tail position replaces the frame.  The positions are the
result of a function, an `if` branch, a block and the accepting clause of a
`match`; each is generated as a tail block whose last expression is a tail
expression, so a call there becomes `TAILCALL` and the callee takes the
caller's return slot.  A loop of 300000 steps and mutual recursion keep the
frame stack flat, as the interpreter's own tail calls do (Q7 c, Q53 i); a
recursive call in any other position is an ordinary `CALL` and stacks a frame,
which is what the interpreter's own continuation does.  A match in tail
position ends its unreachable clause fall-through in a `RETURN`, so a failure
that the checker rules out cannot run into the next block.

**Effects and handlers (delta, first part).**  An operation of a declared
effect is compiled to `PERFORM`, carrying its position in the flattened
operation table and its declared arity.  The machine does not resolve the
name against the root environment, because a user operation is not a lexical
binding; it asks the shared handler stack, innermost handler first, and builds
the same curried closure `findBindingEnv` builds for an unbound operation.
The delayed form resolves the closure before it defers the application,
because the interpreter's closure searches the stack again when it is applied.
A name declared by two effects is refused at the call site; the interpreter
would report the same ambiguity.

`under … handle` becomes one `HANDLE`.  The body has no parameters, a clause
has the operation's, and `then` has one; all three are blocks of the unit, and
they share one capture vector.  `HANDLE` builds that vector from the cells of
the installing frame and records it in a `HAND` entry with the effect, the two
component blocks and the operation's position inside the effect.  The loader
concatenates the units' handler tables and rebases those indices.

`HANDLE` carries the delayed flag.  In a position the interpreter evaluates at
once it installs the handler where it stands; in a delayed position -- a call
argument, the right-hand side of a `val` -- it allocates a `VDefer` cell whose
run installs the handler, executes the body and applies `then` when the cell is
forced, with the handler stack read at that moment.  A snapshot freezes the
captures and gives the copy its own handler installation.  A strict position,
which compiled code evaluates before the interpreter would, is refused: nothing
observable may run there.

A clause that aborts (no `resume`) is the whole result of the handler: the
machine restores the handler stack as it was at installation and escapes the
body's `callCC`, so the rest of the body and the handlers installed inside it
are dropped.  `then` is applied to the clause's value exactly as it is to a
normal return.  The body is forced to weak head normal form while the handler
is still installed.

A clause that mentions `resume` takes the operation's continuation as a hidden
last parameter, and `HAND` flag bit 0 records that.  The machine passes the
same one-shot continuation the interpreter binds: `makeResumeCont` is shared,
so the liveness check, the id in `sUsedConts`, the restored call-site
environment and the final jump to `k` are one implementation for both engines.
Returning from such a clause without having resumed is itself the one
resumption, exactly as in `makeClause`.

The compiler accepts a resuming clause only when the `resume` is the clause's
own tail, which is the position the interpreter evaluates at once.  Under an
`if` branch, in an argument, or behind a call the interpreter hands the caller
a lazy value: the clause returns first, its return spends the continuation,
and the later forcing of the branch reports "called more than once".  Compiled
code has no such boundary, so it would produce a result where the interpreter reports an
error; such a clause keeps its declaration with the interpreter.  The
continuation's argument is analysed in a strict position: the interpreter
evaluates it before the jump, and its effect must not move to the continuation.

Inside a handled body or a clause the interpreter binds the clause's operations
in a fresh environment around the handler's, so an operation shadows a
function, an import or a native of the same name; `then` runs in the handler's
own environment and sees no such binding.  The generator keeps that map while
it plans those blocks, so `under E to min 1 2 handle | min a b => resume …`
performs the operation even though `min` is a native, while the same call
outside the handler stays the native.

`error` is an operation of the built-in `Error` effect, so it compiles as
`PERFORM` like any declared operation.  `try`, `/`, `%` and `assert` report
through the same effect; the generator treats them as impure natives (and
`error` as an effect native), so a delayed position allocates a deferred cell
and a strict position keeps the declaration with the interpreter.  A unit that
only calls an import performing `Error` still carries the effect in its own
table, because the linker merges the two entries.

**Diagnostic positions (delta).**  Every instruction carries the span of the
source expression or statement that produced it; a call instruction carries the
application's span, not the callee's name.  The machine moves the diagnostic
position to `SPAN[i]` before executing instruction `i`, and an instruction with
no span leaves the position where it was, which is the innermost call still in
progress, as in the interpreter.  A deferred call remembers the span of the
call that allocated it and runs its forcing under that span, so a failure
raised by a forced cell names the call, not the instruction that forced it.  The
interpreter applies the same rule: an application is evaluated under its own
span, a tail call carries the span on its `VTailCall` cell, and a `resume`
argument is evaluated under the application's.  The merged image keeps `FILE`
and `SPAN` beside the code, with each span's file index rebased by the unit's
file offset, because the machine cannot render a position without them.

**Type arguments (delta).**  `with` on a type-directed native is compiled, and
with it `parse`.  A type argument is already a `TypeRep` in the typed program;
the assembler writes each one as its canonical `ilyn` text, interns the texts
in the `TYPE` table and names an argument tuple for each `with`.  `TYPEAPP`
takes a tuple index and builds the `VTypeApp` the interpreter builds, so the
machine pushes the native, feeds it the type values and then the real argument
through the same `applyValue` path.  `parse` is an impure native like `/` and
`assert`: a delayed position defers the call, a strict position keeps the
declaration with the interpreter, and a caught failure prints the message the
interpreter prints.  The declarations a type argument names join `ENUM` even
when the code never constructs a case, because `parse` builds the value from
its text; a type argument that reaches an enumeration of another unit cannot be
written into this unit's table, so the declaration stays interpreted.

A type-directed function the program declares compiles like a native one.  The
checker already passes the hidden parameters as arguments, so the compiler puts
them before the value parameters and gives each a leading frame slot that holds
the `VType` the interpreter would bind.  A literal `with [T]` boxes one
representation in `TYPEAPP`; forwarding the caller's own hidden parameter
passes its cell on.  The machine applies the arguments one at a time, so a
partial application that stops inside the hidden parameters is a closure like
any other.

The loader decodes an `ENUM` entry with the declaration's parameters seeded as
`a0`, `a1`, … and attaches the decoded declarations to every type it reads from
`TYPE`.  A field type is a `Typ` with the parameter's own `Taste`, so the
substitution a value construction performs finds the variable instead of
treating it as free.  The loader merges the units' tuples and rebases the type
indices they hold, and the assembler's `TYPEAPP` operand names the merged
tuple.

**Natives (delta).**  Every name the native modules offer belongs to the
compiled subset, in one of three groups.  A *pure* native cannot be observed:
it forces only flat data (a number, a string, a boolean, a byte string) or
measures an array without looking inside, reports no `Error`, terminates,
never applies a program function and never hands an unforced cell to its
caller.  Such a call may run where the compiled code stands, because no effect
happens and the value is the same either way.

An *observable* native reaches further: it reports `Error` or a diagnostic
(`/`, `%`, `quot`, `rem`, `to_int`, `floor`, `ceil`, `round`, `trunc`, `ord`,
`chr`, `head`, `tail`, `at`, `bytes_at`, `bytes_of_array`, `parse`,
`assert`), applies a function the program passed (`map`, `filter`, `any`,
`all`, `foldl`, `foldr`, `apply`, `curry`, `uncurry`, `flip`, `compose`),
forces a value it was given (`force`, `whnf`, `show`, `==`, `bytes_concat`,
`join`), or hands on a cell it did not force (`fst`, `snd`, `take`, `drop`,
`prepend`, `append`, `concat`, `zip`).  A delayed position defers the whole
application and a strict position refuses it, so the observation happens when
the interpreter makes it.

An *operation* of a built-in effect compiles as `PERFORM` like one a unit
declares: the machine asks the shared handler stack, whose bottom frames are
the built-in effects, so `Output`, `Input`, `Random`, `Time`, `Env`, `File`,
`Process`, `Net`, `System` and `Error` need no native table entry.
`pureNatives`, `impureNatives` and `effectNatives` are derived from
`Builtins`, and a test fails when a new name is in none of them.

The argument rule follows the interpreter's thunks.  A call in a forced
position reads exactly the arguments its callee forces at the point of the
call; a native that may ignore an argument (`id`, `const`, the second operand
of `||`, `&&`, `and`, and the function of `map`, `filter`, `any`, `all`,
`foldl` or `foldr`, which an empty array never applies) receives a cell
instead.  A parameter is a thunk like any
local: the body records every parameter as possibly holding a deferred call,
so reading one in a strict position is refused and a call over one takes the
delayed form.  That is what keeps `funct f (p (Int, Int)) = (fst p, 2)` from
forcing `f (noisy ())` before the interpreter does.

**`let` and local recursion (epsilon).**  A `let` binds the cell its
right-hand side left, exactly as the interpreter's binding does: the name is not
a fresh cell, so `let x = y in === x y` evaluates to `true`, and the right-hand side
is evaluated where the `let` stands.  A pair pattern takes the subject apart
with `PAIRGET`: the subject is forced once, each component is bound as the cell
the pair holds, so a component stays as lazy as it was, and `_` drops its cell
without forcing it.  A `let` in a delayed position becomes a block of its own,
because compiled code would otherwise evaluate the right-hand side before the
thunk that holds it.

A recursive binding appears as an annotated `let`, or as a `val` whose
right-hand side reads the name it binds.  The interpreter's thunk closes over
the environment the binding is written into afterwards, so the cell is its own
by construction; `SELFCLOSURE` does the same, allocating the binding's cell and
building the closure with that cell where the self-name belongs.  A call
through the binding and a self-call therefore read one cell, which is what
`===` reports.  Such a binding stores the machine's cell directly instead of
wrapping it in `FRESH`, while a plain `val` keeps the fresh cell.  An annotated
`let` that does not name itself is refused: the interpreter still makes it a
thunk cell, so compiling it as a plain alias would change `===`.

**The suite gate (epsilon).**  Every spec that runs a program asks the
machine first.  The helpers of `test/Strict.hs` wrap the suite's own, but pass
`ViaTrollRequired`, so a program whose entry unit has no compiled `main` is a
failure instead of a silent interpreted run; the test fails with the key of the
program and points at the list.  `Strict.uncompiled` is that list, and only it
is allowed to fall back: a listed key that the machine now compiles fails its
test with "remove the entry", so an entry cannot outlive the refusal it records.
The keys are the test's own: `program quote` for a bundled example and
`source path/to/file.marr` for a source a test keeps beside its assertion.  A
fixture helper writes its program into a fresh temporary directory, whose name
carries a counter; its key names the helper's family and appends a fingerprint
of the program text, so the entry still names that one program and the
staleness check applies to it as well.

The gate is the whole suite, both halves of it: the program runs of
`ExamplesSpec`, the guide, the standard library and the import and qualified
tests, and the VM probes of `TrollSpec` and `StdlibVmSpec`.  At the end of
epsilon that is 1004 examples and no failures; the list is empty, and every
program run of the suite enters a compiled `main`.  An `imm` binding is
compiled: `FREEZE` freezes the cells the right-hand side closes over and
defers the block, or copies the value the right-hand side built, and the
frozen frame evaluates stores and drops them, which is the interpreter's
`freeze`.  A `resume` captured by a snapshot is refused at the freeze, as the
interpreter refuses it.  A type-directed lambda takes its type parameters as
leading hidden slots, so a `with [Int]` on the name that holds it is the
ordinary `TYPEAPP`.  A `var` binding and a plain assignment to it are
compiled: the frame slot keeps a box naming the cell that holds the binding's
value, so a closure or a delayed block that captured the box reads the binding
again when it runs, as the interpreter's shared environment gives it.  The
machine logs `EvCreate`, `EvRead` and `EvRebind` for the three
operations and leaves a replaced cell to whoever already holds it, as the
interpreter's environment rebinding does.  A refusal is per declaration
(AO1), so a compiled caller of such a declaration still runs on the machine and
reaches it through the fallback; only a program whose own `main` is refused is
on the list.  The differential runner stays the second half of the gate: the same
examples through both engines, byte for byte, 50 runs and no differences.

**Q1. How is the alpha series represented?**
- (a) package stays `0.2.9.0`, tag/banner carry a Greek suffix (`-alpha`, `-beta`, …) — one package version for the whole series; `--version` needs a second source of truth, and two different binaries can report the same package version.
- (b) numeric alphas `0.2.9.0.1`, `0.2.9.0.2`, … — Cabal-valid and correctly ordered among themselves; Cabal orders them *after* the final `0.2.9.0`, so they must never be published, and the name is not literally `-alpha`.
- (c) alphas on `0.2.8.7`, `0.2.8.8`, … — correct ordering with the final `0.2.9.0`; the series name lives only in tags, so `--version` does not show `alpha` unless added separately.
- (d) something else — say what it buys over (a)–(c).
- **Decision: (a)**, with tags `v0.2.9.0-alpha`, `v0.2.9.0-beta`, … up to `v0.2.9.0-omega` if needed; the final tag is `v0.2.9.0`.

**Q2. What does alpha contain?**
- (a) archive + tooling first — the format is stable before execution; longer until anything runs, and the format may not survive contact with the runtime.
- (b) vertical slice that runs `sayn` end-to-end — early end-to-end signal and a format tested by real programs; format churn, and early archives break.
- (c) defunctionalized-CPS runner first — control semantics are validated before serialization; it is not BAMSE yet, so the code is serialized or rewritten later.
- **Decision: (a).**

**Q3. Acceptance per alpha.**
- (a) full suite for the supported subset + interpreter for the rest, with an explicit skip list — regressions are caught immediately; more infrastructure and a skip list to maintain.
- (b) smaller per-alpha gates, full suite only at epsilon — faster alphas; full-suite problems may surface late.
- (c) internal builds with no release gate — least process; no guarantee an alpha does not regress.
- **Decision: (a).**

**Q32. CLI surface.**  Which of these exist in the alpha series?
- `build` — explicit artifacts and a clear sidecar; the user must remember to run it.
- `run` auto-compiling when stale — convenient; hidden compilation latency and a cache policy to define.
- `--interpreter` — reversibility and a debugging path; two engines to test.
- `dump bamse` — disassembly for debugging; one more output format to keep stable.
- `--vm-trace` — instruction tracing; slowdown and large output.
- TROLL default from alpha — the VM is exercised by every run; alpha users see breakage early.
- TROLL default from epsilon — safer alphas; the default path is not exercised until late.
- **Decision:** `build`, `run`, `--interpreter`, `dump bamse`, `--vm-trace`; TROLL is the default from the first alpha.

## 9. Follow-up decisions (2026-12-06, round 2)

**Q33. Where does the update frame live under CPS?**
- (i) a static update continuation plus the cell address on the operand stack;
- (ii) a heap-allocated update-frame object;
- (iii) a dynamic update continuation (the Q8 b shape).
- **Decision: (iii).**  This revises Q8: the thunk entry carries a computed `k` that writes the cell on return, so no separate update frame is reserved.
- The consequence to test: a continuation captured inside a forced thunk must not resurrect a used update continuation; the one-shot rule (Q17) applies.

**Q34. `apply`, `curry`, `uncurry` with uncurried natives.**
- (i) `apply` builds a `VmPartial` on under-saturation;
- (ii) `apply` only works on closures, and the compiler wraps a native used as a value;
- (iii) two entry points per native: uncurried for direct calls, curried for `apply`/first-class.
- **Decision: (iii) for all three functions.**  The native table therefore exposes both an uncurried entry and a curried entry; `apply` uses the latter when it receives a native.

**Q35. Cross-engine ABI.**
- (i) nested driver;
- (ii) request protocol through a shared scheduler;
- (iii) pure first-order stub only.
- **Decision: (ii).**  Every declaration the VM cannot handle falls back to the interpreter, not only those that mention `imm`.  The fallback set is therefore the per-alpha skip list of Q3.

**Q36. Per-unit linking.**
- (i) symbolic qualified names resolved by the linker;
- (ii) local indices plus relocation;
- (iii) whole-program recompile.
- **Decision: (i).**  The linker's symbol table needs entries for code and for `var` cells.  With Q10 a the natural entry is the cell object (`Address`), so an imported alias points at the same cell; a global cell index is only needed if the VM later moves cells into a global array.  Cross-unit initialization order is Q43.

**Q37. Source text location.**
- (i) in each unit's binary payload;
- (ii) in the text index;
- (iii) both.
- **Decision: (i).**  Each unit archive is self-contained; the text index only points at units.

**Q38. TROLL default from the first alpha.**
- (i) alpha is tooling-only and `run` uses the interpreter; TROLL is default from the first executing stage;
- (ii) alpha gets a minimal executor;
- (iii) alpha requires `--interpreter` for `run`.
- **Decision: (i).**

**Q39. Performance gate.**
- (i) wall time only;
- (ii) wall time plus RSS/allocation;
- (iii) wall time per workload plus geomean.
- **Decision: (iii)**, against the interpreter of the same commit, not against `0.2.8.6`; Q44 (i) fixes the gate as every workload ≥ 1.0×, with the geomean reported.

**Q40. Diagnostic renderer.**
- (i) reuse the interpreter's renderer;
- (ii) reimplement with golden tests;
- (iii) a shared `Diagnostic` record with one renderer.
- **Decision: (iii).**

**Q41. What stays native under Q21 b?**
- (i) everything except the callback cycles;
- (ii) world + cycles + primitives over numbers/strings/bytes; `Functions`, `Pairs` and non-cycle `Arrays` move to bytecode;
- (iii) another list.
- **Decision: (ii), with reading A (Q42), revised 2026-12-06 by Q47.**  World/OS, the number/string/byte primitives and the value-evaluation primitives (`show`, `==`, `force`, `whnf`) stay native; the collection cycles move to bytecode instead of staying native.  See §9.1 for what this does to the standard library.

### 9.1 Q41 in detail

| Module | Disposition |
|---|---|
| `Numbers`, `Strings`, `Booleans`, `Bytes` | stay native Haskell: primitive arithmetic, comparison, text and byte operations |
| `Conv`, `Memory` | stay native, but the VM implementation is `VmValue`-aware and forces through the VM loop (Q51) |
| `Output`, `Input`, `File`, `Env`, `Process`, `Net`, `Time`, `Random` | stay native: the world/OS boundary |
| `Arrays` cycles: `map`, `filter`, `any`, `all`, `foldl`, `foldr`, `zip` | move to runtime-provided bytecode blocks (Q47) |
| `Arrays` non-cycle: `alen`, `empty`, `head`, `tail`, `at`, `take`, `drop`, `prepend`, `append`, `concat` | move to bytecode intrinsics |
| `Pairs`: `fst`, `snd` | move to a bytecode intrinsic |
| `Functions`: `id`, `const`, `flip`, `compose`, `apply`, `curry`, `uncurry` | move to bytecode intrinsics |

Two readings of "move to bytecode":

- **A — surface-preserving intrinsics (chosen).**  `app/stdlib/*.marr` keeps
  importing `@native Arrays`, `@native Pairs` and `@native Functions`; the
  compiler lowers those names to VM instructions instead of Haskell calls.
  `@native` then means "provided by the runtime", not "implemented in
  Haskell".  No stdlib source changes, the guide's module table stays valid,
  and `Arrays.prepend`/`append` stay fast (important for `List.to_array`,
  which `0.2.8.5` fixed by making them copy-once natives).  The guide needs a
  caveat when TROLL actually lowers these names; until then the interpreter
  still provides them as Haskell natives, so the current text stays true.
- **B — rewrite in the standard library (rejected).**  The native imports are
  removed and the functions become Mårran definitions.  `array.marr` changes
  for the non-cycle operations, and `args.marr`, `process.marr` and `net.marr`
  change for `Pairs`; the guide's native-module table loses those names.
  `Functions` is not imported by the standard library, so only the guide and
  user code are affected there.

### 9.2 Follow-up decisions (closed)

- **Q42. Reading of Q41 (ii): A or B?**  **Decision: A.**  `@native` names stay
  and are lowered to intrinsics; `app/stdlib` is untouched.
- **Q43. Cross-unit `var` initialization order.**  **Decision: (i).**  The linker
  reproduces the interpreter: `progUnits` order, own declarations first, then
  imports, with cycles handled inside a unit.
- **Q44. The Q39 gate.**  **Decision: (i).**  Each of the six workloads must be at
  least 1.0× the interpreter of the same commit; the geomean is reported as a
  summary, not as the gate.
- **Q45. When the shared `Diagnostic` refactor lands.**  **Decision: (ii).**
  Inside alpha, together with the archive and tooling, before any
  execution.
- **Q46. Fallback scope in early alphas.**  **Decision: (i).**  Beta already has
  the shared scheduler and falls back for laziness, effects and unsupported
  standard-library declarations; the ABI is built from the first executing
  alpha.

## 10. Round 3 (2026-12-06)

### 10.1 Q47. Collection loops move to bytecode

**Decision: (c) N3.**  `Arrays.map`, `filter`, `any`, `all`, `foldl`, `foldr`
and `zip` stop being Haskell natives and become runtime-provided BAMSE
blocks.  This revises the Q18 decision to (c), the Q21 decision to "world/OS +
primitives" and the Q41 decision to "world/OS + primitives + evaluation
primitives".  It also removes the main client of N2: no standard-library
native needs to call back into the evaluator.

**What the loops must preserve.**  The interpreter's implementations in
`src/Interpreter.hs` fix the order exactly:

| Function | Order | Stopping rule |
|---|---|---|
| `map`, `filter` | left to right | every element |
| `any`, `all` | left to right | first decisive element; the predicate is not called after it |
| `foldl` | left to right | `f acc`, then the element, then the next step |
| `foldr` | right to left | `f x`, then the accumulator, then the next step; it is strict in each step |
| `zip` | left to right | `min` of the two lengths |

The array argument is forced to WHNF; its elements are passed to the function
unforced.  A bytecode block that keeps these rules produces the same effects,
the same sharing and the same diagnostics as the interpreter.

**Where the blocks live.**  Three placements are possible:

- (a) a read-only runtime unit, linked symbolically as `Arrays.map` etc.; one
  copy per compiler build, versioned with the VM, and `@native Arrays`
  resolves to its exports.  Deterministic for the project, and it reuses Q36
  (i) unchanged.
- (b) a hidden `.marr` prelude compiled at project build time; the archive is
  self-contained and needs no runtime-unit ABI, at the cost of compiling the
  prelude for every project and either embedding it in every unit or adding a
  generated unit.
- (c) generated into each archive that imports `Arrays`; no extra unit, but
  duplicated code and a larger archive.

Placement (a) is the natural one: it matches `@native` = runtime-provided
(Q42 A), keeps the project archive free of hidden code and gives the linker a
single symbol table.  The cost is a runtime-unit version that the loader must
check.

**What stays native.**  The value-evaluation primitives do not disappear:
`show`, `==`, `===`, `parse`, `force`, `whnf`, `say`, `format` and the rest of
`Output`/`Conv`/`Memory` force values, and forcing can run a thunk and
therefore perform effects.  The checker charges the pending row of a `val`
binding at each mention (T-Var), so a call to `show` can sit in an effectful
context even though `show` itself has no row.  These natives must therefore
force through the evaluating engine's own loop and handler stack.  In the VM
that means a `VmValue`-aware native with a hook into the VM loop (the N1 shape
from Q18, but inside one engine and bounded by the value depth, not by an
array length).  This is Q51.

**Consequences.**

- No per-element `VmValue ↔ Value` conversion; Q9 c's converter is only at
  engine crossings.
- No native state machines for the collection loops; N2 is retired as a
  standard-library mechanism.
- The loops are ordinary VM code, so a user function called from `map` can
  perform effects, use handlers and capture `resume` exactly as it can from
  any other call.
- `at`, `head`, `last`, `take`, `drop`, `concat`, `prepend`, `append` and
  `alen` stay intrinsics with the call span, so their diagnostics are
  unchanged (Q24 a).
- The six benchmarks are not exposed to a regression here: only `weblog`
  uses a collection loop (`map` over five entries); the hot loops in
  `events`, `sales`, `walk`, `grep` and `utf8` are user recursion.  The gamma
  performance spike still measures the VM's per-call cost against `applyTo`.
- If a future workload is hot in a collection loop, the solution is a
  specialised instruction (for example an integer-array fast path), not a
  return to native callbacks.

**Decision: (a).**  A read-only runtime unit, linked symbolically as `Arrays.map`
etc.; one copy per compiler build, versioned with the VM, and `@native Arrays`
resolves to its exports.  Deterministic for the project, and it reuses Q36 (i)
unchanged.  The runtime-unit version is part of the loader's version check.

### 10.2 Q48. Cross-engine ABI

Q35 (ii) chose the request shape but left the runtime representation open.
The boundary is not a pure function call in general, for five reasons:

1. **Thunks.**  A value that crosses may be a thunk.  Forcing it can perform
   effects, and the pending row is charged at the mention site, so the
   crossing call may be effectful even when the callee's type looks pure.
2. **Dynamic handlers.**  The engine that performs an operation may not be the
   engine that installed the handler.
3. **`resume`.**  A continuation is a first-class value; it may be stored and
   invoked later, possibly in the other engine.
4. **`Error`.**  `InterpError` is an abort that no handler may resume from;
   the `Error` effect is an ordinary, aborting effect.  The two channels must
   stay distinct.
5. **Cells and closures.**  A `var` cell must stay shared; a copy breaks `:=`
   and `imm`.  A closure that crosses is applied later, which is another
   crossing.

Three shapes are possible.

**H1 — pure-boundary cut.**  Cross only where the instantiated effect row at
the crossing is empty; otherwise escalate the enclosing declaration (and its
callers) to the interpreter for the whole run.  The interpreter stays
untouched and runs nested; no handler or continuation crosses.  Exact and
simple, but coarse: an effectful fallback (an `imm` declaration, an early
unsupported feature) can drag a large component, or the whole program, back to
the interpreter.  The analysis has to be conservative around stored closures
and higher-order values.  Cross-engine tail calls are not constant-stack.

**H2 — shared dynamic runtime, two evaluators.**  The shared part is the
effect-id table (F4), the handler stack with engine-tagged clauses and
`then`, a one-shot continuation registry, and the `Error` abort.  The driver
lives in the interpreter's `ContT` monad and the VM yields `Call`/`Return`/
`Perform`/`Resume` requests to it; the interpreter runs nested but its
`callEffect` accepts an externally supplied continuation and can invoke a VM
clause, and a VM `Perform` goes through the same search.  `resume` invokes an
engine-tagged continuation; `sUsedConts` becomes the shared one-shot set.  The
interpreter's `HandlerFrame`/`Clause` gain an engine tag (or move to a shared
`RtHandler`).  No CPS rewrite: the interpreter's `ContT` evaluator stays the
reference.  Exact mixing, effectful `imm` and higher-order fallback work.  The
cost is a moderate refactor of the interpreter's handler code, and
cross-engine tail calls still grow the Haskell stack unless the scheduler is a
full stepper.

**H3 — full scheduler, both steppers.**  Both engines yield `Call`, `Return`,
`Perform`, `Resume` and `Raise` to one loop.  This is uniform and gives
constant stack across engines, but it requires defunctionalising the
interpreter (or writing a second interpreter), which is the largest risk to
the reference implementation and weakens differential testing.  Not
recommended for beta.

**Decision: H2.**  H2 is the only shape that keeps effectful `imm` and
higher-order fallback exact without rewriting the reference interpreter.  H3
is a separate later project in the backlog; H1 is not needed now.

**Sub-point Q51 — forcing primitives.**  (i) `VmValue`-aware natives with
a hook into the VM loop; (ii) bytecode `FORCE`/`SHOW`/`EQ` state machines;
(iii) keep `Value` natives and convert (rejected: per-element conversion).
(i) is the smallest correct change; (ii) is a later optimisation if `say` or
`show` shows up in a profile.  The same point covers `show`, `==`, `===`
and `parse`, which traverse a value structurally: either a shared traversal
parameterised over the value representation (one algorithm, both engines) or
two implementations with differential and golden tests.  A shared traversal
reuses the structural code behind the `Conv` natives; two implementations are
cheaper now but can drift.  **Decision: (i) for the forcing hook.**  The
shared-traversal part is Q54 (i) in §10.6.

**Sub-point Q52 — mutable cells across engines.**  (i) VM cells use the
interpreter's `Address`/`Value`, converting on read and write; simple and
sound, slower `var`; (ii) proxy cells that convert on access and preserve
identity; more machinery; (iii) forbid a crossing that carries `Cell` in the
row and escalate instead.  **Decision: (i)**, with a profile before optimising.

**Sub-point Q53 — cross-engine tail calls.**  (i) the constant-stack
guarantee holds inside one engine only; a mixed tail call is documented as a
mixed-mode limitation until coverage is complete; (ii) require H3; (iii)
escalate so that a tail call never crosses.  **Decision: (i)**; (iii) is in the
backlog.

### 10.3 Q49. Artifact consistency

B3 (Q22 c) gives a binary unit payload and a text index.  With per-unit
archives (Q26 b) and embedded source (Q37 i) there are three artifacts to keep
consistent: the unit binaries, the index and the source copies.  The `ilyn`
model already handles most of this: a unit file is self-describing, the
working index is readable metadata, and a distribution bundle may embed the
units.

Variants:

- (i) **Derived index.**  The index is a pure function of the unit headers;
  `build` writes units atomically (temporary file + rename) and regenerates
  the index last.  The index is a cache, never a source of truth; tools can
  rebuild it by scanning the unit directory, while `run` asks for `build`
  when it is missing (Q25 b).
- (ii) **Authoritative index.**  The index is the manifest and the units are
  content-addressed; `build` updates the manifest transactionally.  Faster
  startup, but two writers and crash-consistency work.
- (iii) **No index.**  `run` scans the directory; simplest, but slower and
  worse for tools and for distributed bundles.

**Decision: (i).**  A per-unit header carries format version, compiler version,
unit id, source path, source hash, interface hash, flags and the offsets of the
span table and the embedded source.  The loader checks the version and the
hashes; a mismatch is a diagnostic in the interpreter's wording (Q24 a), not a
crash.  A missing index is not rebuilt silently: `run` asks for `build`, the
same way it refuses a stale unit (Q25 b).  A lock file serialises concurrent
builds; a
crash leaves at most an unreferenced unit and a rebuildable index.
`dump bamse --check` validates the units and the index; the index stores only
hashes of the embedded source, not a second copy.

### 10.4 Q50. "Whole-program" and incrementality

The front end is already whole-program: `Loader` groups modules into units,
`Infer.inferProgram` checks the program and `ilyn` records the settled
interfaces.  The open point is the back end.

- **W1 — per-unit back end.**  Each unit is compiled against versioned
  interfaces; there is no cross-unit optimisation.  Incremental, and the
  three Q28 b optimisations survive in reduced form: static known-global
  calls through symbolic direct calls plus interface arity/row, static tail
  calls and constant folding inside a unit.  Cross-unit inlining and
  constant folding are lost.
- **W2 — whole-program back end, sliced into per-unit archives.**  Best
  optimisation, no incrementality: any edit recompiles every unit.  This
  contradicts the incrementality requirement.
- **W3 — per-unit default, opt-in whole-program pass.**  `build` is
  incremental; a later flag (name to be chosen) re-runs code generation over
  all units together and emits a combined archive.  The default stays fast to
  rebuild, the opt-in path gets the whole-program result, and the pass must
  not change observable behaviour or diagnostics.
- **W4 — per-unit plus cross-unit summaries.**  Interfaces carry small
  summaries (arity, row, a body for inlining); incremental and better than
  W1, but implementation leaks into the interface and determinism needs care.

**Decision: W1 now, W3 later.**  `build` is incremental and compiles units
against versioned interfaces; a later CLI flag re-runs code generation over
the whole program and emits a combined archive.  The default stays fast to
rebuild, the opt-in path gets the whole-program result, and the pass must not
change observable behaviour or diagnostics.  W2 is rejected because it loses
incrementality; W4 is a possible later refinement if a profile shows a
cross-unit hot path.  Invalidation is by source hash, interface hash (types,
rows, arity), compiler version and flags; `run` refuses a stale unit and asks
for `build` (Q25 b).  The combined archive of W3 is a separate artifact so the
per-unit caches stay valid.  This resolves the Q26 b/Q28 b tension: the front
end sees the whole program, the default back end is per-unit, and
whole-program optimisation is an explicit second pass.  The flag is
`--whole-program`; it lands after `0.2.9.0`, not in the VM release.

### 10.5 Boundary decisions (2026-12-06)

**A1. Lazy values across the engine boundary — (a) an internal `VEngineRef`.**
`Value` gains one internal constructor carrying an engine tag and an opaque
payload for a VM thunk, closure or continuation.  It is runtime plumbing, like
`VTailCall`/`VIndirect`: never program data; `forceValue`, `applyTo` and `pretty`
delegate to the VM, and `freeze` does not see through it (A3).  The
user-visible value shape (V5) does not change.  Forcing at the boundary (b)
would run effects early, (c) would turn every mixed program into a whole-program
fallback, and (d) a side table would hide state that copying and snapshots must
see.

**A3. `imm` over VM code — (i) now, (ii) later.**
In `0.2.9.0`, an `imm` that meets a `VEngineRef` escalates the whole run to the
interpreter, with the usual visible notice.  The Q31 (ii) code-identity snapshot
remains the later implementation.

### 10.6 Q54 and next

**Q54. Structural traversal.**  `show`, `==` and `parse` walk a value; `===`
forces to WHNF and compares identity.  The options are (i) one traversal
parameterised over the value representation, shared by both engines, and (ii)
two implementations with differential and golden tests.  **Decision: (i).**  With
AB2 in `design/bamse-abi.md` every value that reaches a native is a shared
`Address` whose `Value` view is materialised at the boundary, so the ABI already
supplies the uniform representation the traversal needs; the structural code
behind the `Conv` natives stays the single implementation.  Option (ii) would
mirror float formatting, escaping, record and enum order, array handling and
the `parse` grammar, and the differential runner would catch a drift only on
covered programs.  If `show` or `==` later shows up in a V profile, the fast
path is an instance of the same traversal, checked against it, not a second set
of rules.

Q48 and Q49 are settled.  The ABI is recorded in `design/bamse-abi.md`
(handler stack, continuations, `Error`, closure adapters, cells, tail calls);
the archive format is in `design/bamse-schema.md` (unit header, tables,
instruction encoding, index).  The first stage, alpha, is the writer, reader and
disassembler plus the shared `Diagnostic` refactor.

## 11. Round 4 (2026-12-10): the remaining refusals

Epsilon leaves 27 program runs whose entry unit is refused.  Each is a
construct the compiled subset does not cover yet.  E4 fixes the meaning of a
non-tail `resume`, so it is a language decision as well as an engine change;
the other groups only grow the compiled subset.  E1 revises V3: the freeze
primitive is part of `0.2.9.0`, not a later release.

| ID | Construct | Decision |
|---|---|---|
| E1 | `imm` | **(a) `FREEZE` with a run-time frozen bit.**  The opcode copies the captured graph with a memo.  A copied `var` field becomes `val`; a copied closure, thunk or frame carries the bit; a frame with the bit evaluates a store's right-hand side and drops the store; a record literal with a `var` field allocates `val` fields; a snapshot that reaches `resume` is refused.  One code path per block; no build-time block twins. |
| E2 | `var` record fields and `r@a := e` | **(a) full support.**  A literal may carry `var` fields.  `FIELDSET` (`13`) copies the spine from the outside in, pins the right-hand side to the environment before the write, and replaces the binding in the record's environment.  A write through a `val` record is allowed: the mutability of the name and of the field are different things.  A non-`var` field keeps the interpreter's "not `var`" message, and `FIELDGET` logs `EvRead` for a `var` field. |
| E3 | record pattern in `let` | **(a) compile.**  Force the subject once, bind each name to the field's cell with `FIELDGET` by canonical index, keep the field's mutability, and recurse into nested patterns. |
| E4 | `resume` outside a clause tail | **(a) control transfer.**  Evaluating `resume e` in any position, including the force of a lazy value, passes control to the operation's continuation and continues the handled computation with `e`; the rest of the clause does not run.  A clause return is a resumption only if the clause did not resume, and the clause's value is computed before its return becomes a resumption.  The interpreter forces the clause value before `finishResume`; the VM's `RESUME` replaces the continuation; the tail restriction is removed.  `resume_gone` compiles and stays an error: "after its handler returned". |
| E5 | over-application | **(a) allow.**  `CALL`/`TAILCALL` and `deferBlockCall` already apply the extra arguments to the result; only the generator's `argc > arity` refusal goes. |
| E6/E7 | operation as a value; ambiguous operation | **(b) resolve by the handler stack at run time.**  A name is read where it stands as a value (`OPVALUE`) and the call that applies it is a `CALL`, so the interpreter's two positions keep their own spans: a lookup failure names the name, and a failure inside the operation names the call.  `PERFORM` carries the name and the search reports "provided by more than one effect" where the interpreter does. |
| E8 | recursive non-lambda `val` | **(a) deferred self cell.**  Allocate the binding's cell, build a delayed call with that cell in its captures, and fill it; forcing hits the blackhole and reports the interpreter's `E0020`.  This is the general form of `SELFCLOSURE` and also serves `rec` in `0.3.x` (`design/rec-0.3.md`). |
| E9 | type-directed lambda | **(a) leading hidden slots.**  A `[T]` lambda receives its type parameters as leading hidden parameters, as a declared function does, so its block's arity is the parameters plus the value argument.  A `with [Int]` on a name that holds such a closure is the ordinary `TYPEAPP`, whose `VTypeApp` feeds the representations one at a time before the value argument; a `with [T]` that names an enclosing hidden parameter passes that cell instead of a canonical text, exactly as the name form already did.  The fixture also needs E1.  The checker never writes `with` on a lambda literal: a type-directed lambda's type does not quantify its parameters, so only a name can carry the `with`. |

Consequences:

- the epsilon list shrinks from 27 keys to none; a listed key that now compiles
  fails with "Remove the entry" until the list is updated;
- E1 adds one opcode, `FREEZE`, and E6/E7 add `OPVALUE`; E2 implements
  `FIELDSET`, which the schema already numbers `13`; no other opcode is added;
- E4 changes the reference interpreter and the guide (`docs/guide/15-handlers.md`
  §5) and the `handler-resume-branch` expectation; the other groups leave the
  interpreter untouched and change only the generator or the VM;
- `design/bamse-schema.md` gains `FREEZE` and `OPVALUE`, and the full
  `FIELDSET` behaviour, and the epsilon paragraph above is updated as each
  group lands.

Implementation status: E1--E9 are in TROLL and the generator.  The strict list
is empty; the plain and event differential runners report 50 runs and no
differences, and `build` leaves no stdlib declaration to the interpreter.  A
`let` record pattern keeps its live `var` box inside a frozen frame, which is
why a frozen read of one still counts, as the interpreter's `freeze` leaves the
pattern's binding alone.


