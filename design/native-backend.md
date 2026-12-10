# The native backend: C, standalone, own runtime

Status: **design record**, 2026-12-06.  N1–N9 are settled; NC4–NC8 and NC11
remain open and are listed in §5.  NC1–NC3, NC9 and NC10 were resolved in the
first review and are recorded in §6.

This record fixes the destination of `0.6.0–0.7.0` and the shape it forces.
It does not design the runtime in detail: the value representation, the
numbers, the text encoding and the C dialect are still open, and the release
that builds them is `0.3.x`.

## 1. Decisions

| # | Decision | Consequence |
|---|---|---|
| N1 | The goal is a **standalone native** artifact. | The output is an executable and a C-ABI library.  It does not need GHC at run time. |
| N2 | The target language is **C** (generated C plus a handwritten C runtime). | The compiler emits C and calls `cc`/`clang`; the runtime is ordinary C, not Haskell and not C++. |
| N3 | The runtime and the GC are **ours**. | No GHC heap, no GHC RTS, no `Value` from `src/Interpreter.hs` in the artifact.  The heap, stack, thunks, closures, handlers and numbers are part of the runtime. |
| N4 | Reach is **later**: WASM/JS after `1.0`; Haxe is only a future cross-target layer. | `0.6–0.7` has one backend, C.  LLVM is not in the release: it can replace the C code generator later, once the runtime ABI is stable. |
| N5 | TROLL stays on the **GHC heap**; the C runtime belongs to the compiler.  A port of the VM is revisited after `1.0`. | The VM and the compiler share BAMSE, not a `Value`; compact values are the runtime's, not the VM's. |
| N6 | The first collector is a precise **non-moving mark-sweep**; `0.7.0` adds a nursery; full generational is backlog. | Stable addresses for handles and `imm`; stack maps are required; write barriers arrive with the nursery. |
| N7 | The evaluator uses an **explicit Mårran stack**. | Portable tail calls, GC-friendly roots and continuations as stack segments; the C stack serves runtime calls only. |
| N8 | The native runtime implements **`imm` as a graph copy**; the `0.6.0` artifact supports it. | No interpreter fallback and no hole in the language in a standalone program. |
| N9 | The formal semantics is a **small-step operational semantics** of the interpreter, stated in prose in `0.3.x`. | One reference for the runtime and for the Lean development; no second calculus. |

The choices that follow directly:

- The native backend is an **alternative executor of the same program**, not a
  replacement for TROLL in `0.6–0.7`.  TROLL keeps executing BAMSE and stays
  the reference; the compiler produces a native artifact from the same
  pipeline.  Whether it consumes BAMSE directly or a richer ANF/CPS IR is
  NC11.
- Haskell stays the implementation language of the interpreter and of the
  same-build embedding API (H-A in `design/ffi-interop.md`).  It is not a
  backend.
- Haxe stays what `design/ffi-interop.md` says it is: per-target bindings
  (C++/HashLink, JNI, P/Invoke, WASM/N-API), not one ABI and not a code
  generator.
- The C ABI remains the only universal hub (H-B).  A native artifact exports
  it, and a foreign library is called through it.

## 2. Where it sits

| Release | Change | Artifact |
|---|---|---|
| `0.2.9.0` | TROLL executes BAMSE; the interpreter stays the reference | bytecode archive, GHC heap |
| `0.3.x` | small-step semantics; the standalone C runtime, its GC and compact values; the separate ANF and CPS layers of the pipeline | a runtime prototype, not yet a compiler |
| `0.4.x` | the Lean prover: mechanized metatheory | a Lean 4 development; no runtime artifact |
| `0.5.0` | first-class patterns and the row solver | new surface, same runtime |
| `0.6.0` | BAMSE → C compiler MVP | a native executable and a C-ABI library |
| `0.7.0` | optimizing pass and the performance target | the same artifact, faster |
| after `1.0` | WASM/JS, then a Haxe layer if it is still wanted | more targets |

The `0.4.x` prover is the semantic reference for the runtime and the compiler;
it does not produce the artifact.  The `0.3.x` runtime is what `0.6.0` links.

The pipeline is the one in `design/vm-0.2.9.md`, with one more edge:

```
source → … → TypedIR → BAMSE → TROLL
                            └──→ C + runtime → cc → executable/lib
```

The `ANF` and `CPS` layers of `design/vm-0.2.9.md` are `0.3.x`, not part of the
`0.2.9.0` line: BAMSE is planned straight from `TypedIR`, and its control model
is already the continuation-passing one of Q4 (a).  BAMSE is the working
assumption for the compiler because the VM already defines its meaning and the
differential tests already compare an execution of it with the interpreter.
Whether the optimizing compiler consumes BAMSE directly or introduces a richer
ANF/CPS IR between BAMSE and C is NC11: that is a different question from the
front-end layers, an implementation detail and not a second surface.

## 3. What must not change

The native artifact must match the interpreter and TROLL on everything
observable:

- stdout, stderr, the exit code, diagnostics and the final value;
- laziness and the order of effects, including a thunk that performs an
  effect when it is forced (rows are charged at the mention site);
- one-shot `resume`, `then`, abortive operations and the handler stack;
- `imm` snapshot semantics and the handle identity of M-1;
- structural `show`, `==`, `===` and `parse`;
- tail calls in every syntactic tail position, in constant space;
- the native collection loops of Q47: `map`/`filter` left to right,
  `any`/`all` short-circuit, `foldl` left to right, `foldr` right to left,
  `zip` at the shorter length;
- the FFI rules of `design/ffi-interop.md`: the C ABI, opaque handles,
  pure callbacks in `0.3.0`, `release`/`with`, foreign thread attach/detach;
- the benchmark policy: every number is `-O2`.

## 4. What the runtime has to provide

These are the parts the decisions in §1 force.  The shape is fixed where N5–N9
speak; the rest is the scope of `0.3.x`, not a decision.

### 4.1 Heap and collector

The first collector is a precise **non-moving mark-sweep**: stable addresses,
no write barriers, a free-list allocator and stack maps for the roots.  `0.7.0`
adds a copying nursery in front of it (a young generation and old-to-young
write barriers); full generational collection stays in the backlog.  The
collector must see the roots in globals, in the Mårran stack and in any native
frame that holds a value, and it must cooperate with `imm` copies and with the
finalizers of opaque handles.

### 4.2 Stack and continuations

`resume` is one-shot, so a continuation can be moved or copied once.  The
evaluator uses an **explicit Mårran stack**: a contiguous array of frames and
values that the collector scans, with tail calls as a loop and continuations as
stack segments.  The native C stack serves runtime calls, not Mårran
evaluation, so `musttail` is not required and Windows/MSVC stays viable.  The
uncurried convention of Q20 and the two native entry points of Q34 sit on top
of this stack.

### 4.3 Values

A tagged representation, with unboxed scalars where the type is known:
`Int` as a machine word where it fits and a bignum otherwise, `Bool`,
`Float` as the exact decimal plus the IEEE specials, `Text`, `Bytes`,
records with a typed layout, enums, arrays, closures, thunks and handles.

### 4.4 Thunks and closures

A code pointer plus an environment, an in-place update (or a blackhole) when
a thunk is forced, partial application, the uncurried convention of Q20 and
the two entry points per native of Q34.

### 4.5 Effects

Handler frames on the Mårran stack, one-shot `resume`, `then`, abort, and the
`Error` abort kept separate from ordinary operations, as in the interpreter.
Forcing a thunk may perform an effect, so the evaluator and the handler stack
cannot be separated.

### 4.6 `imm`

The native artifact has no interpreter to fall back to, so the runtime
implements the snapshot itself: `imm` copies the reachable graph, preserves
identity and keeps M-1 handles as references.  `0.6.0` supports `imm`; A3's
interpreter fallback is a `0.2.9.0` arrangement, not a native one.

### 4.7 Natives

C functions in the runtime, with the world/OS and primitive split of Q21/Q41.
The collection loops are compiled from BAMSE (Q47), not hand-written C that
re-enters the evaluator.

### 4.8 FFI

The runtime exports the C ABI of `design/ffi-interop.md`: strings as UTF-8
with a length and no terminating NUL, `Bytes` copied, records and enums as
opaque handles with accessors, pure callbacks, and finalizers as a safety net
beside explicit `release`/`with`.

### 4.9 Numbers and text

`Integer` needs arbitrary precision; `Float` is the exact decimal with IEEE
specials.  Both can come from a C library or from an implementation in the
runtime; the choice affects licensing, cross-compilation and the ability to
match the interpreter bit for bit.  `Text` needs one internal encoding, and
the FFI trap fixes only the boundary (UTF-8 + length).

### 4.10 Build and distribution

The generated C is compiled with `-O2` by `cc`/`clang`.  The runtime is
linked statically or dynamically; Windows has MSVC and MinGW, which differ on
computed goto and inline assembly; cross-compilation is a Mörkö concern as much
as a compiler one.  A source package needs a C compiler on the user's machine
unless Mörkö ships prebuilt binaries per platform.

### 4.11 Diagnostics and debugging

Byte-identical messages, spans carried into the generated C (`#line`),
symbols that survive `-O2`, a stack trace that names Mårran frames, and the
`--vm-trace` equivalent for the native path.

## 5. Open questions

**NC4. Value representation.**  Tagged pointers, NaN boxing or plain structs?
Which scalars are unboxed, and in which positions?  `Integer`/`Scientific`
from GMP, mpdecimal or an own implementation?

**NC5. Text and arrays.**  UTF-8 internally (matches the FFI trap) or UTF-16
(matches GHC `Text`)?  Arrays as flat tagged values, or unboxed primitive
arrays with a boxed fallback?

**NC6. Toolchain.**  Require a C compiler on the user's machine, or ship
prebuilt binaries through Mörkö?  Static or dynamic runtime?  Which platforms
are first-class: Linux, Windows, macOS?

**NC7. C dialect.**  C11 only, or extensions such as computed goto when the
compiler supports them?  Is MSVC a supported compiler or only MinGW/clang?

**NC8. Compiler scope.**  Does V2 whole-program still hold when the output is
C, or does the compiler work per unit and link?  A whole-program C file is
simple to optimize and slow to compile.

**NC11. Compiler input.**  Does the optimizing compiler consume BAMSE
directly, or does it lower to a richer ANF/CPS IR first?  BAMSE is small and
already has a reference executor, but it is a closed instruction set designed
for the VM, not for optimization.

## 6. Resolved questions (2026-12-06)

| # | Question | Answer | Effect |
|---|---|---|---|
| NC1 | VM and runtime | (c) TROLL stays on the GHC heap; a port of the VM is revisited after `1.0`. | The VM and the compiler share BAMSE, not a `Value`; compact values belong to the runtime. |
| NC2 | Collector | (a) precise non-moving mark-sweep; `0.7.0` adds a nursery; full generational is backlog. | §4.1; stable addresses, stack maps, write barriers only with the nursery. |
| NC3 | Stack | (a) an explicit Mårran stack. | §4.2; portable tail calls and continuations, no `musttail` requirement. |
| NC9 | `imm` in the native runtime | Implement the graph copy; `0.6.0` supports `imm`. | §4.6; no hole in the standalone artifact. |
| NC10 | Formal semantics | A small-step operational semantics of the interpreter. | N9; the runtime and the Lean development share one reference. |

## 7. What this document does not do

- It does not choose the tagging, the encodings, the toolchain or the C
  dialect; those are NC4–NC8 and NC11.
- It does not move WASM/JS or Haxe into `0.6–0.7`; N4 keeps them after `1.0`.
- It does not change the language, the VM's instruction set or the FFI record.
- It does not promise that the C backend reaches the “2× Haskell” target on
  its own; `0.3.x` must deliver the runtime and compact values first.
