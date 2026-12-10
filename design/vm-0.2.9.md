# TROLL and BAMSE — the VM for 0.2.9.0 (draft)

Status: **draft**, 2026-12-05.  This is the design record for the line that
starts after `0.2.8.6`, not a language decision.  V1–V6 are decided
(2026-12-06), and the architecture and bytecode questions Q1–Q54, with the
boundary decisions A1/A3, are settled in `design/vm-bamse-round2.md`.  The
engine ABI is in `design/bamse-abi.md`; the archive format is in
`design/bamse-schema.md`.

## 1. Names

| Name | Expansion | What it is |
|---|---|---|
| **TROLL** | *Trampoline Runtime Of Lifted Lambdas* | the virtual machine: it loads a module, dispatches instructions and drives a trampoline |
| **BAMSE** | *Bytecode Archive for Mårran Stack Evaluation* | the compiled module: code, constants, metadata and spans |
| **Mörkö** | — | the package manager; it distributes BAMSE archives, it does not execute them |

The sentence the names are designed to make true:

> Mörkö delivers a BAMSE archive; TROLL executes it.

The interpreter is the reference implementation of TROLL.  A program is
accepted on TROLL only when the interpreter and TROLL produce the same result,
the same output and the same observable effects.

## 2. Where this sits

| release | change | surface |
|---|---|---|
| `0.2.8.5` | measured performance: native WHNF, native array loops, `Input.read_all_lines`, one-pass `Regex` | native operations only |
| `0.2.8.6` | defunctionalized continuations and a driver loop inside the interpreter | none |
| `0.2.9.0` | `TypedIR` → BAMSE → TROLL (the ANF and CPS layers are `0.3.x`, see §3) | none |
| `0.2.9.1` | Mörkö distributes packages and their BAMSE archives | none |

The `0.2.9.0` line is developed through the Greek series: the sub-releases are
tagged and shown in the version banner as `v0.2.9.0-alpha`, `v0.2.9.0-beta`,
`v0.2.9.0-gamma`, … up to `v0.2.9.0-omega` if needed, and the final
`v0.2.9.0` drops the suffix.  A Cabal package version is numeric, so the
package version itself stays at `0.2.9.0` and the banner comes from the
executable; the policy is in `design/vm-bamse-round2.md` Q1.

`0.2.8.6` is deliberately a separate release.  It proves that a tail call can
run in constant memory without changing the evaluator's observable behaviour,
and it gives the VM a reference for the continuation representation.  If the
trampoline work exposes a semantic bug, it is found and fixed before a second
implementation exists.

## 3. Pipeline

```
source
  → Lexer/Parser  → Types.Chunk
  → Elaborator    → Types.Chunk (qualified, desugared)
  → Infer         → TypedIR.Chunk
  → BAMSE         → BAMSE.Module
  → TROLL         → Value
```

`0.2.9.0` goes from `TypedIR` straight into BAMSE.  The separate ANF and CPS
layers are `0.3.x`: `TypedIR → ANF → CPS → BAMSE` stays the shape the pipeline
should reach (Q29 a), but the Greek series does not build it.  The archive is
already CPS-shaped -- a call names its continuation, a computed continuation
may sit in a slot, and `CPS`'s job of making control explicit is what Q4 (a)
and Q33 (iii) put into the instruction set -- so the layers are wanted for the
`0.3.x` runtime and for an optimizing backend (NC11), not for parity.

* **TypedIR is the input.**  Types, effects and rows are already checked; the
  VM does not re-check them.
* **ANF** (`0.3.x`) names every intermediate result, so a BAMSE instruction has
  an explicit destination and an explicit list of operands.  No expression tree
  survives into the archive.
* **CPS** (`0.3.x`) makes control flow explicit: every call has a continuation,
  every handler has a failure continuation.  This is the shape the current
  interpreter already has; the difference is that the continuation becomes
  data, not a Haskell closure.  BAMSE already carries that shape (Q4 a), which
  is why the layer is an inspection and optimization step, not a prerequisite
  of the archive.
* **BAMSE** is the serialized form.  It can be written by the compiler and read
  back without the typed AST, which is what lets Mörkö ship it and what lets
  the LSP and the interpreter keep working from source when they need spans.
* **TROLL** is a loop over BAMSE instructions.  It owns the value
  representation, the environment, the stack and the native-operation table.

The pipeline is a plan: `0.2.9.0` may ship a subset (for example, compile only
the bodies that the profiler says matter and fall back to the interpreter for
the rest), provided the fallback is explicit and tested.

## 4. BAMSE

An archive is a versioned container, not a Haskell `Show` of an AST:

```
magic "BAMSE" | version | module name
constants:   ints, floats, strings, bytes, constructors, type reps
code:        one block per lifted lambda and per top-level function
metadata:    arity, free variables, spans, effect/handler table
exports:     name → code address + type/interface reference
```

Design constraints:

1. **No stdlib types in the encoding.**  A BAMSE archive may mention only
   language primitives; `List`, `Array`, `Map` and every other stdlib type are
   source-level values.  This is the same rule that removed native
   `list_to_array` in `0.2.8.5`.
2. **Spans are data.**  A runtime error must still point at the source
   expression, so every instruction that can fail carries a span index, not a
   Haskell `Span`.
3. **Versioned and checked.**  The loader rejects an unknown version before it
   runs anything; a truncated archive is an error, not a crash.
4. **Deterministic.**  The same TypedIR and the same compiler version produce
   the same bytes.  This makes caching and differential testing meaningful.
5. **No closures in the archive.**  A lifted lambda names its free variables;
   the runtime builds the environment.  This is the "lifted" in TROLL.

*Open:* the exact instruction set and encoding are implementation choices, but
the first instruction set should be small and closed: constants, local
read/write, closure creation, call, tail call, constructor, field read/write,
match/dispatch, raise, handle, and the native-operation call.

## 5. TROLL

### 5.1 Values

The first VM keeps the interpreter's `Value` *shape*, but not its module: the
VM owns a separate `VmValue`, and a converter sits at every boundary between
the two engines (Q9 c).  The shape is:

```
VInt | VFloat | VBoolean | VString | VBytes | VNil
VArray | VPair | VRecord | VEnum
VClosure | VPartial | VType | VTypeApp | VBottom
```

The difference is ownership: a closure holds an environment and a BAMSE code
address, not a Haskell `Address -> Interp Address` function.  Native functions
remain Haskell functions behind a table, because they are the boundary to the
outside world and to the existing standard library.

The VM stays on the GHC heap and `IORef` cells (Q10 a).  A VM heap array with
its own GC is **backlog** for `0.3.x`, together with unboxed integers and flat
arrays; the GC would have to find addresses in Haskell stack frames and
continuations.  The `0.2.9.0` release must not promise that target.

### 5.2 Frames and the trampoline

A call does not call Haskell.  It pushes a frame and returns an instruction to
the driver:

```haskell
data Step
  = Continue Frame
  | Return Value
  | TailCall Code Env [Value]
  | Raise InterpError
```

The driver is a loop:

```haskell
run = go
  where
    go = do
      step <- dispatch
      case step of
        Continue f -> go
        Return v   -> unwind v
        TailCall c e as -> setCode c >> setEnv e >> setArgs as >> go
        Raise e    -> unwindError e
```

A tail call replaces the current frame instead of pushing a new one, so a
tail-recursive Mårran loop runs in constant stack.  This is the same property
`0.2.8.6` gives the interpreter, expressed as data.

### 5.3 Effects and handlers

The interpreter's handlers are `HandlerFrame`s on `sKstack`.  TROLL keeps the
same model: a handler is a frame with an effect identity, clauses, arities and
a success continuation.  `resume` captures the current continuation as a
first-class value; the VM must be able to reify that continuation, which is
why the CPS step comes before the VM.

`Error` stays an `ExceptT` channel under `ContT` (see the interpreter
comment): a runtime error aborts the whole evaluation and is not something a
handler clause may resume from.  TROLL must preserve that distinction, not
unify the two channels.

### 5.4 Natives

A BAMSE instruction for a native names the operation and its arity.  The VM
looks it up in a table and calls the Haskell implementation.  The native
receives values, not VM frames, and may return a thunk or force one according
to the existing `forceShallow`/`force` rules.  The native table is the only
place where the VM touches the standard library or the operating system.

### 5.5 `imm` and freezing

`imm` depends on the environment at the point of capture.  The VM either
implements it as a `freeze(env)` primitive that copies the reachable cells, or
falls back to the interpreter for the declaration that uses it.  The first
option is preferable; the fallback is acceptable if it is explicit, tested and
does not silently change sharing or effects.

**Implemented in `0.2.9.0` as `FREEZE`** (round 4, E1; see
`design/vm-bamse-round2.md` §11 and `design/bamse-schema.md` §4.8).  The
instruction copies the captured cells with a memo and hands out a deferred call
that runs in a frozen frame; stores and creations in that frame are dropped or
turned into plain cells, exactly as the interpreter's `freeze` rewrites them.
The eager form copies a value the right-hand side built, for the constructor
case the checker admits.  A snapshot that reaches `resume` is refused.

## 6. Acceptance

`0.2.9.0` is accepted when all of these hold:

1. The full suite (793 examples at `0.2.8.6`) is green on TROLL.
2. A differential runner executes the same program on the interpreter and on
   TROLL and compares stdout, stderr, exit code and the final value.
3. The conformance suite and the guide examples are part of that runner.
4. A tail-recursive loop runs in constant memory on TROLL; the same program on
   the interpreter is the documented baseline.
5. `fib`, `sort`, `weblog`, `events`, `utf8` and `grep` from `bench/` are
   measured at `-O2` with `+RTS -s`; the report records allocation, wall time
   and peak RSS against `0.2.8.5`.
6. A malformed or truncated BAMSE archive reports a diagnostic, never a
   Haskell exception.
7. The interpreter remains selectable as the reference implementation.

## 7. Decisions (2026-12-06)

| ID | Question | Options and consequences | Decision |
|---|---|---|---|
| V1 | What is the first BAMSE instruction set? | (a) a small closed set listed in §4; (b) a direct encoding of TypedIR nodes.  (a) is more work in the compiler but gives a stable format; (b) is faster to ship but makes the archive a serialized AST. | **(a)** |
| V2 | Is `0.2.9.0` a whole-program VM or a selective one? | Whole-program is cleaner; selective keeps the interpreter for unsupported constructs and ships sooner.  The fallback must be visible in the report. | **whole-program** |
| V3 | How is `imm` handled? | `freeze(env)` primitive, or interpreter fallback for declarations that use `imm`. | **`FREEZE`** primitive; revised 2026-12-10 by round 4 E1 (`design/vm-bamse-round2.md` §11).  The earlier "interpreter fallback now" is superseded |
| V4 | Does TROLL become the default in `0.2.9.0`, or is it behind a flag while the interpreter stays default? | Default is the honest test; a flag is safer for users and keeps the release reversible. | **TROLL default** in `0.2.9.0` |
| V5 | How much of the `Value` representation changes in `0.2.9.0`? | Keeping it as-is is the lowest-risk path; unboxing integers and flattening arrays is where the speed is, but it is also where the differential bugs live. | **as-is** |
| V6 | Where does the BAMSE archive live in the build? | `marr.ilyn`-style sidecar, or a section inside the existing interface bundle.  This affects Mörkö and the LSP cache. | **`marr.ilyn`-style sidecar** |

The open architecture and bytecode questions (execution model, bytecode shape,
`Value` sharing, effects, natives, archive format, `imm` boundary, alpha
slicing) are in `design/vm-bamse-round2.md`.

