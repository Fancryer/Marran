# The native backend: C, standalone, own runtime

Status: **design record**, 2026-12-06.  N1–N4 are settled.  NC1–NC11 are
open and are listed in §5; none of them is decided by this document.

This record fixes the destination of `0.5.0–0.6.0` and the shape it forces.
It does not design the runtime in detail: the collector, the value
representation, the stack and the C dialect are separate decisions, and the
release that builds them is `0.3.x`.

## 1. Decisions

| # | Decision | Consequence |
|---|---|---|
| N1 | The goal is a **standalone native** artifact. | The output is an executable and a C-ABI library.  It does not need GHC at run time. |
| N2 | The target language is **C** (generated C plus a handwritten C runtime). | The compiler emits C and calls `cc`/`clang`; the runtime is ordinary C, not Haskell and not C++. |
| N3 | The runtime and the GC are **ours**. | No GHC heap, no GHC RTS, no `Value` from `src/Interpreter.hs` in the artifact.  The heap, stack, thunks, closures, handlers and numbers are part of the runtime. |
| N4 | Reach is **later**: WASM/JS after `1.0`; Haxe is only a future cross-target layer. | `0.5–0.6` has one backend, C.  LLVM is not in the release: it can replace the C code generator later, once the runtime ABI is stable. |

The choices that follow directly:

- The native backend is an **alternative executor of the same program**, not a
  replacement for TROLL in `0.5–0.6`.  TROLL keeps executing BAMSE and stays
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
| `0.3.x` | formal semantics; the standalone C runtime, its GC and compact values | a runtime prototype, not yet a compiler |
| `0.5.0` | BAMSE → C compiler MVP | a native executable and a C-ABI library |
| `0.6.0` | optimizing pass and the performance target | the same artifact, faster |
| after `1.0` | WASM/JS, then a Haxe layer if it is still wanted | more targets |

The pipeline is the one in `design/vm-0.2.9.md`, with one more edge:

```
source → … → TypedIR → ANF → CPS → BAMSE → TROLL
                                      └──→ C + runtime → cc → executable/lib
```

BAMSE is the working assumption because the VM already defines its meaning
and the differential tests already compare an execution of it with the
interpreter.  Whether the optimizing compiler consumes BAMSE directly or
introduces a richer ANF/CPS IR between BAMSE and C is NC11: it is an
implementation detail, not a second surface.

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

These are the parts the four decisions force.  Their design is open; the
list is the scope of `0.3.x`, not a decision.

### 4.1 Heap and collector

An own heap with an own collector.  The compiler knows the layout of every
object, so a precise tracing collector is possible; a conservative collector
is only a prototype option.  The collector must see the roots in globals, in
the Mårran stack and in any native frame that holds a value, and it must
cooperate with `imm` copies and with the finalizers of opaque handles.

### 4.2 Stack and continuations

`resume` is one-shot, so a continuation can be moved or copied once.  The two
shapes are an explicit Mårran stack (portable, easy to scan, tail calls are
loops) and the native C stack with a trampoline or `musttail` (faster calls,
harder roots and continuations).  The choice fixes the calling convention and
cannot be changed cheaply later.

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

The native artifact has no interpreter to fall back to, so the runtime must
implement the snapshot itself: copy the reachable graph, preserve identity,
and keep M-1 handles as references.  A3's interpreter fallback is a
`0.2.9.0` arrangement, not a native one.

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
`musttail` and computed goto; cross-compilation is a Mörkö concern as much as
a compiler one.  A source package needs a C compiler on the user's machine
unless Mörkö ships prebuilt binaries per platform.

### 4.11 Diagnostics and debugging

Byte-identical messages, spans carried into the generated C (`#line`),
symbols that survive `-O2`, a stack trace that names Mårran frames, and the
`--vm-trace` equivalent for the native path.

## 5. Open questions

**NC1. VM and runtime.**  Does TROLL move to the C runtime in `0.3.x`, or
does it stay on the GHC heap while the C runtime serves only the compiler?
The choice decides whether “compact values” is a VM change, a runtime change
or both, and whether the VM and the compiler share a `Value` or only BAMSE.

**NC2. Collector.**  Precise tracing for the first version, or a conservative
collector as a prototype?  Moving, generational or incremental later?  This
determines how much of the compiler must emit stack maps and write barriers
in `0.5.0`.

**NC3. Stack.**  An explicit Mårran stack or the native C stack?  If the
native stack, `musttail` (Clang) or a trampoline?  One-shot `resume` permits
copying, but the strategy must be fixed before the runtime ABI.

**NC4. Value representation.**  Tagged pointers, NaN boxing or plain structs?
Which scalars are unboxed, and in which positions?  `Integer`/`Scientific`
from GMP, mpdecimal or an own implementation?

**NC5. Text and arrays.**  UTF-8 internally (matches the FFI trap) or UTF-16
(matches GHC `Text`)?  Arrays as flat tagged values, or unboxed primitive
arrays with a boxed fallback?

**NC6. Toolchain.**  Require a C compiler on the user's machine, or ship
prebuilt binaries through Mörkö?  Static or dynamic runtime?  Which platforms
are first-class: Linux, Windows, macOS?

**NC7. C dialect.**  C11 only, or extensions such as `musttail` and computed
goto when the compiler supports them?  Is MSVC a supported compiler or only
MinGW/clang?

**NC8. Compiler scope.**  Does V2 whole-program still hold when the output is
C, or does the compiler work per unit and link?  A whole-program C file is
simple to optimize and slow to compile.

**NC9. `imm` in the native runtime.**  Implement the graph copy in `0.5.0`,
or keep the native backend from running a program that uses `imm` until the
copy exists?  There is no interpreter fallback in a standalone artifact.

**NC10. Formal semantics.**  Which operational semantics is the reference
that the runtime encodes: the interpreter's small-step behaviour, a
calculus with explicit thunks and handler frames, or both with a proved
correspondence?  It has to fix effect order, thunk forcing and `resume`
before the C code fixes them by accident.

**NC11. Compiler input.**  Does the optimizing compiler consume BAMSE
directly, or does it lower to a richer ANF/CPS IR first?  BAMSE is small and
already has a reference executor, but it is a closed instruction set designed
for the VM, not for optimization.

## 6. What this document does not do

- It does not choose the collector, the stack, the tagging, the encodings or
  the C dialect; those are NC1–NC10.
- It does not move WASM/JS or Haxe into `0.5–0.6`; N4 keeps them after `1.0`.
- It does not change the language, the VM's instruction set or the FFI record.
- It does not promise that the C backend reaches the “2× Haskell” target on
  its own; `0.3.x` must deliver the runtime and compact values first.
