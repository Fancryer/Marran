# FFI and interop: the boundary design

Status: **design record and decisions**, 2026-12-06.  FFI and opaque types
are both planned for `0.3.0`, because a handle must be opaque from the first
release that exposes one (F12).  F1–F13 are settled; this document scopes what
"interop" can mean, separates the levels that are easy from the ones that are
not, and records the ABI decisions.  It does not change the `0.2` surface.

## 1. Four levels of interop

"Interop" is used for four different things, and they have different costs:

1. **Value-level** — pass data across the boundary: integers, floats, strings,
   bytes, handles to runtime objects.
2. **Function-level** — Mårran calls a foreign function, and a foreign host
   calls a Mårran function.
3. **Runtime embedding** — a foreign program owns the process and drives the
   Mårran runtime (start, build, run, inspect).
4. **Process-level** — two processes talk over a pipe or socket with a
   serialized protocol.

A design can support 1 and 2 through one stable ABI, 3 through a library
entry point, and 4 through serialization.  It cannot make all four
zero-cost, and it should say which ones are first-class.

## 2. Why Mårran is not C-shaped

The runtime values are not C values:

| Mårran | Representation | C consequence |
|---|---|---|
| `Int` | arbitrary-precision `Integer` | `int64_t` is a checked conversion, not a cast |
| `Float` | `Scientific` (exact decimal) plus `Infinity`/`-Infinity`/`NaN` | IEEE `double` is lossy; conversion policy is a semantic choice |
| `String` | `Text` | UTF-8 bytes plus length at the boundary; copying |
| `Bytes` | immutable strict `ByteString` | C buffers are mutable; copy or borrow with a lifetime |
| `[A]` | `Vector Address` | elements are heap cells, not a flat array |
| record | `VRecord EnvId` (a name map) | no C layout without a decision |
| enum | constructor name plus fields | tag/layout needs a decision |
| closure | environment plus code plus latent effects | cannot be a C function pointer without a trampoline |
| thunk | expression plus environment; forcing may perform effects | forcing at the boundary is a semantic decision |
| handler/continuation | first-class, one-shot | cannot cross a foreign boundary |

So an **FFI-safe subset** is unavoidable.  Everything outside it is either an
opaque handle or is not allowed across the boundary.

## 3. Value model

**F1 — flat C types only.**  `Int` as checked `int64_t`, `Float` as `double`,
`Boolean` as `uint8_t`, `String` as UTF-8 pointer + length, `Bytes` as
pointer + length, arrays of flat types.  Smallest and safest; no records,
enums, closures or mutable cells; the most marshalling.

**F2 — flat types plus `repr(C)` records and enums.**  Fixed layout, no name
map; `var` fields, row polymorphism and opaque types complicate it; more
ergonomic, but layout and versioning become part of the ABI.

**F3 — opaque handles beyond primitives.**  A `Handle` is an index into a
runtime table with a generation counter and accessors.  Safe with a moving
GC, no raw pointers, explicit lifetime; more calls and less ergonomic.

**F4 — raw pointers / universal `Value` handle.**  Fast and flexible, but it
shares the runtime heap with foreign code, makes GC and lifetime the foreign
programmer's problem, and freezes the internal representation.  Confine it to
a trusted in-process API, not to the public FFI.

The accepted combination is **F1 + F3**: flat C types for data, opaque handles
for everything the runtime owns.  `repr(C)` records and enums (F2) are not
adopted at all: ordinary records keep their name-map meaning, and a C layout
would freeze the target and conflict with row polymorphism and `var`.  F4 raw
pointers stay out of the public FFI.

### 3.1 Decided value traps

These are settled; they settle F3–F6:

| Mårran value | Boundary representation | Consequence |
|---|---|---|
| `Int` | bignum handle | exact; arithmetic in C needs an explicit `CInt*` |
| `Float` | decimal handle | exact decimal; IEEE needs an explicit `CFloat`/`CDouble` |
| `String` | UTF-8 pointer + byte length | never NUL-terminated; an embedded NUL is fine |
| `Bytes` | pointer + length, copied in | the C buffer may be mutated afterwards |
| record, enum | opaque handle + generated accessors | no layout, no forging, no `repr(C)` promise |
| thread | attach/detach onto the runtime | calls from a foreign thread are `safe` and serialized |

A handle is an index into a runtime table with a generation counter, not a raw
pointer.  `Int` and `Float` cross as handles so the boundary is exact by
default; loss happens only through an explicit `CInt64`/`CDouble` conversion.
Nothing the runtime owns crosses as a raw pointer.

### 3.2 The `repr(C)` subset (rejected)

A `repr(C)` declaration would say: this record or enum has a layout that C can
read and write directly.  It is worth being precise about what that can mean,
because ordinary Mårran records are name maps with row polymorphism, `var`
fields and identity, and none of that survives a C layout.

Two shapes are possible:

**R-A — an attribute on an ordinary record.**  `repr(C) record Point = ...`;
the record keeps its field names and pattern matching, but the compiler fixes
the order and offsets and forbids row extension, `var` fields, function fields
and recursive-by-value fields.  Consequence: the same type is sometimes a
layout and sometimes a Mårran record, and users will expect row polymorphism
to work; the restriction has to be checked and documented, and a later change
to the layout is an ABI break.

**R-B — a separate foreign struct.**  `foreign struct Point = ...` is a type
of its own: field access, by-value or by-pointer passing, no row
polymorphism, no `var`, no name map, conversion to and from an ordinary
record is explicit.  Consequence: more types and conversions, but no change
to the meaning of `record`, and the ABI commitment is local to the foreign
type.

In either shape the fields are limited to what C can represent:

- fixed-width integers (`CInt8`…`CInt64`, `CSize`), `CFloat`/`CDouble`,
  `Boolean` as `uint8_t`;
- opaque `Handle`s, not raw pointers, in the safe subset;
- inline arrays with an explicit length; nested `repr(C)` structs;
- no `Int` (bignum) and no `Float` (decimal) as raw fields: those cross as
  handles or through an explicit conversion to a C scalar;
- no closures, thunks, records with row variables, or `var` fields.

Enums are the hard part.  A C enum is a tag with no payload; a tagged union
with payloads has no single C-standard layout (C++ and Rust differ).  The
options are a tag-only enum, a tag plus a separate payload struct, or a
generated header with explicit offsets and `static_assert`s.  A Rust-style
tagged union is possible only if the header defines it and every consumer
agrees.

The benefits are real: zero-copy structs for SDL, audio buffers, `stat`,
`timespec` and similar; arrays of structs; no accessor call per field.  The
costs are equally real: the layout is frozen per target (alignment, `long`,
`size_t`, endianness), the type cannot be row-polymorphic or mutable, and
`show`/`==`/`imm` need rules.  The decision is that `repr(C)` does not enter the
language, neither as an attribute on `record` (R-A) nor as a `foreign struct`
(R-B).  Flat data crosses as `CInt*`/`CFloat`/`CDouble` values and arrays of
them; a struct is either a handle or is converted field by field.  A zero-copy
struct API is therefore not part of the FFI promise, and ordinary records never
become `repr(C)`.

## 4. Direction, effects, callbacks

**Import (Mårran → foreign).**  A synchronous call is the simplest: push
arguments, call, read the result, map the error.  It is an effect: it can
fail, block, read the world or mutate it.  The effect row must say so.

**Export (foreign → Mårran).**  The foreign host calls an entry point with
arguments and gets a result.  The runtime must know which instance and which
handler stack the call belongs to; a process has one runtime, but a host may
embed several.

**Callbacks (foreign → Mårran closure).**  C needs a function pointer plus
`void *userdata`; the runtime must keep the closure alive, build a trampoline,
and decide what happens when the callback performs an effect.  Four options:

- (a) no callbacks;
- (b) pure callbacks only (the checker enforces an empty row);
- (c) callbacks may perform effects, with a documented re-entrancy protocol
  built on the Q48 H2 scheduler;
- (d) the callback returns a request and the foreign side drives it.

Decided: (b) for `0.3.0`; (c) and (d) are backlog.  Handlers and continuations
never cross the boundary in any option.

## 5. Effects and errors

An FFI call is effectful.  The surface options are a built-in `FFI` effect
with an operation per foreign function, a per-library effect, explicit rows on
foreign declarations, or an `IO`-style token.  This is a language-surface
decision and cannot land inside `0.2`.  Decided: a library declares its own
effect with one operation per foreign function (E-2), and a native handler
implements the operations; see F8.

Blocking is the second decision: a synchronous C call blocks the runtime
thread.  For a CLI that is fine; for a JS event loop or a JVM request thread
it is not.  The options are synchronous only, an async wrapper around a worker
thread, or process isolation.  Decided: synchronous only in `0.3.0`; the async
worker bridge is backlog.

Errors need a mapping.  A C return code or `errno` becomes a Mårran `Error`
effect with a message; a C++/Rust panic or a foreign exception must not unwind
through the runtime (undefined behaviour), so it is caught at the boundary and
mapped to an abort or a diagnostic.  The `Error` effect is an ordinary
effect; `InterpError` remains the uncatchable abort channel.

## 6. Memory and lifetimes

The open points are ownership, mutation and GC:

- who allocates and who frees a returned buffer;
- copy-in/copy-out versus a borrowed slice with a lifetime;
- `Bytes` is immutable and shared, so a C buffer is copied in or exposed
  read-only;
- a handle needs a finalizer or an explicit `free`, a generation counter
  against use-after-free, and a GC root while the foreign side holds it;
- `imm` must not duplicate an underlying resource: a snapshot of a handle is
  either shared, rejected, or defined as a new owner;
- a foreign thread entering the runtime needs thread-local state, an
  attach/detach path, and a rule for concurrent calls.

If the VM later gets its own moving GC (Q10 b), raw pointers into the heap
stop being valid; opaque handles are the representation that survives that
change.

### 6.1 `imm` and handles

`imm` is a snapshot: it copies the value, or the closure and the state that
closure captured, and the copy does not share the original cell
(`docs/guide/09-blocks.md`).  A foreign resource has no general copy: a file
descriptor, a window, a socket or a C-owned buffer cannot be duplicated by the
compiler, and duplicating a descriptor is a fallible, effectful operation.

Four rules are possible:

**M-1 — a handle is a reference.**  `imm` copies the handle; both handles name
the same table entry and the same resource.  The snapshot freezes the binding,
not the foreign object: a later write through the original is visible through
the snapshot when the object is mutable.  This is already how an immutable
native value behaves (`Bytes` shares its buffer), and it needs no new surface.
It must be documented that `imm` on a handle is not a deep copy.

**M-2 — reject `imm`.**  `imm` on a handle type is a type error unless the
defining module exports a snapshot operation.  Honest about the resource, but it
breaks generic code that snapshots an arbitrary value and makes a closure that
captures a handle impossible to freeze.

**M-3 — a `dup` operation.**  An opaque type may export `dup : T -> {FFI} T`,
and `imm` uses it.  Then `imm` becomes effectful for those types: today it
costs `Read`/`Cell`, not `FFI`, and a failing `dup` would add `Error`.  That is
a language-surface change and needs its own decision.

**M-4 — move ownership.**  The snapshot takes the resource and the original
becomes unusable.  This needs linear or affine types, which the language does
not have.

**Decided: M-1.**  M-2 and M-3 stay as possible opt-outs per type but are not
the default, and M-4 is unavailable without linear types.  M-1 keeps `imm` pure
and total.  The identity rules are: `==` on two handles compares table entry and
generation (identity, not contents), `show` prints `<handle lib::type #n>`
without dereferencing, and a snapshot preserves identity.  A mutable foreign
object is then visibly shared, which is the truth about a resource; a user who
wants a copy calls the library's own clone function.

The table owns the resource: the last handle to an entry releases it (a GC
finalizer or a reference count), a generation counter turns use-after-free into
a diagnostic instead of a crash, and a C-owned resource registers a release
callback when it enters the table.

## 7. Haskell interop

There are three different "Haskell interop" stories:

**H-A — link `marran` as a Haskell library.**  The host is compiled with the
same GHC, the same RTS and a compatible dependency set; it calls
`interpretProgram` / the BAMSE runner directly and can use `Value`/`VmValue`.
Fast, no marshalling, full access; not a stable ABI, exposes internals, and
two Haskell runtimes cannot be linked into one process.  Good for the
compiler, the test suite and a same-build embedder.

**H-B — the C ABI.**  A `libmarran` with a versioned C header; Haskell uses
`foreign import ccall`, the host uses any language.  Stable across GHC
versions, marshalling at the boundary, opaque handles.  This is the portable
contract.

**H-C — IPC.**  A subprocess or a socket with a serialized protocol; safest
and language-agnostic, with latency and a schema to maintain.

Mårran calling Haskell has the mirror image: link the Haskell function into
the runtime (H-A), or `foreign export ccall` it and call it through H-B.  A
GHC-heap value must not cross the C boundary except through a `StablePtr` or
an opaque handle.  GHC's Haskell ABI is not stable across versions; a
"cross-GHC Haskell plugin" is not a promise the compiler can make.

If the host is Haskell and wants callbacks, the same re-entrancy rules as
section 4 apply, plus RTS rules: `-threaded`, bound threads, `safe` foreign
calls, and no unwinding through C.

## 8. Managed runtimes and other languages

**JVM.**  JNI over `libmarran`: primitives, strings, byte arrays, opaque
handles; upcalls for callbacks; `AttachCurrentThread` for foreign threads;
exceptions checked and mapped; no panics across JNI.  Realistic, but each
platform needs its own native library and a binding layer.

**.NET.**  P/Invoke over `libmarran`: blittable primitives, delegates as
callbacks, `GCHandle` pinning, exception mapping, NativeAOT or unmanaged
exports.  Realistic, with the same handle and thread rules.

**JavaScript.**  Three paths:

- **WASM** — portable across browsers and Node; values cross through linear
  memory; strings and arrays are copied; callbacks go through a function
  table; async effects need a Promise/worker bridge.  The most promising
  portable path, but the Haskell-to-WASM toolchain is a project of its own.
- **N-API addon** — Node only; native performance; async work and the event
  loop need care; not the browser.
- **IPC** — works everywhere; JSON or CBOR; no sharing; latency.

**Haxe.**  There is no single Haxe ABI.  Interop is per target: C++/HashLink
through the C ABI, JVM through JNI, .NET through P/Invoke, JS through WASM or
N-API.  "Haxe interop" is a set of bindings, not one contract.

**Other languages.**  The C ABI is the hub: Python `ctypes`/`cffi`, Rust FFI,
Go `cgo`, Ruby, Lua, and so on.  Everything else is a binding or IPC.

## 9. Security and capabilities

FFI is native code in the same process.  A `foreign` declaration loads a shared
library, and loading it runs its constructors; after that the code can read
files, open sockets, inspect memory or abort the process.  No in-process sandbox
can contain that, and a declared effect row is a promise made by the Mårran
side, not a fence around the C side.  A segmentation fault or a C++ exception
cannot be caught by `Error`.

The realistic controls are:

**S-1 — an import manifest and an allowlist.**  A built unit records every
library it imports.  `run` refuses to load a library the unit does not name, so
a downloaded, stale or swapped unit cannot silently pull in a new one.  A
project file or `--allow-foreign=NAME` grants the names.  Deterministic and
auditable; it does not stop an already allowed library from doing anything.

**S-2 — an `unsafe` boundary.**  A `foreign` declaration is `unsafe` at the
declaration or the call site; pure code cannot call it and the row cannot be
hidden.  It makes the trust decision explicit, but it is a typing rule, not a
protection.

**S-3 — process isolation or a sandbox.**  Untrusted plugins run in a separate
process or as WASM with a restricted import table, and the host talks over IPC.
The only real containment; it costs latency and a protocol.

**S-4 — ambient authority.**  Any `foreign` declaration loads whatever the
dynamic linker finds.  Simplest, and unacceptable for downloaded code.

**Decided:** S-1 by default plus S-2 at the declaration, with S-3 for untrusted
plugins and no user-controlled `dlopen` paths; S-4 is rejected.  The loader
checks the target triple, the ABI version and the library version, and
`dump bamse` lists every import.  Surface note (2026-12-22): no separate
`unsafe` keyword is introduced; the `foreign effect` declaration is the
trust boundary marker.

## 10. Impact on BAMSE and TROLL

FFI can arrive in `0.3.0` without breaking `0.2.9.0` if the VM reserves the
shape now:

- a foreign call is a native handler for an operation of a library-declared
  effect; the operation carries the symbolic `library` + `symbol` name (the I4
  rule), resolved by the loader, not a numeric id;
- the loader checks the target triple, the library version and the ABI
  version; `dump bamse` lists the imports; a BAMSE unit with FFI is
  platform-specific;
- the value model needs an opaque-handle case in both `Value` and `VmValue`,
  plus converter, `show`/`==`, `imm` and `Cell` rules;
- an FFI call is an effect, so the handler stack and the Q48 H2 request
  protocol apply; a callback re-enters the VM and inherits the Q53 tail-call
  limitation;
- FFI is external and nondeterministic: it stays out of the deterministic
  suite, with separate FFI tests, mock libraries, ASan/valgrind and GC stress;
- the native table should reserve a `foreign` kind and a symbolic namespace
  in `0.2.9.0`, even though no foreign call is executable until `0.3.0`.

## 11. Settled points

**F1. Scope.**  Which levels are first-class for `0.3.0`: value-level only,
function-level both ways, runtime embedding, process-level IPC?

**Decision:** value-level and function-level, in both directions.  Embedding
and IPC are not first-class in `0.3.0`.

**F2. Value model.**  F1 flat only, F1 + F3 handles (recommended), F2
`repr(C)` records, or F4 raw pointers?

**Decision:** F1 + F3.

**F3. `Float`.**  Mårran `Float` is exact decimal plus IEEE specials.  Does
the boundary convert to IEEE `double` (lossy), carry a decimal string, reject
non-representable values, or expose a bignum handle?

**Decision:** a decimal handle; IEEE only through an explicit `CFloat`/`CDouble`.

**F4. `Int`.**  Checked `int64_t`, a bignum handle, or both?

**Decision:** a bignum handle; C scalars only through an explicit `CInt*`.

**F5. Strings and bytes.**  UTF-8 pointer + length; copy or borrow; who owns
the buffer?

**Decision:** UTF-8 pointer plus byte length, never NUL-terminated; a C buffer
is copied into an immutable `Bytes`.

**F6. Records and enums.**  Opaque handles only, `repr(C)` only, or both?

**Decision:** opaque handle plus generated accessors; `repr(C)` is not adopted.

**F7. Callbacks.**  None, pure only, effectful with re-entrancy, or a request
protocol?

**Decision:** pure callbacks only in `0.3.0` (b): the checker enforces an empty
row.  Effectful callbacks (c) and the request protocol (d) are backlog;
handlers and continuations never cross the boundary.

**F8. Effects and blocking.**  A built-in `FFI` effect, per-library effects,
explicit rows, or a token; synchronous only or an async bridge?

**Decision:** E-2, a library declares its own effect with one operation per
foreign function, and the native handler implements the operations.  B-1,
synchronous only; the async worker bridge (B-2) is backlog.

**F9. Memory.**  Copy-in/copy-out, borrowed slices with lifetimes, or handles
with finalizers; who frees; what does `imm` do to a handle?

**Decision:** `String` and `Bytes` are copied in and out in `0.3.0`; borrowed
slices wait for a region or lifetime mechanism.  A handle uses explicit
`release`/`with` plus a finalizer as a safety net.  `imm` follows M-1.

**F10. Haskell.**  Is the supported path the same-GHC library API, the C ABI,
or both?  (A cross-GHC Haskell plugin ABI is not promised.)

**Decision:** H-A for the same build (compiler, tests, embedding) and H-B as
the public stable contract; no cross-GHC ABI; H-C for isolation.

**F11. Managed runtimes.**  Which are first-class bindings (JNI, P/Invoke,
WASM, N-API) and which are community or IPC?

**Decision:** JVM and .NET first through JNI and P/Invoke; JS/WASM, N-API and
Haxe later or community.

**F12. Opaque types.**  FFI is `0.3.0` and opaque types were planned for
`0.3.1`.  Does `0.3.0` stay at primitives and bytes, with handles arriving in
`0.3.1`, or do opaque types move into `0.3.0` so that handles are protected
from the start?

**Decision:** opaque types move into `0.3.0`; a handle is opaque from the first
release that exposes one.

**F13. Security.**  Which controls are mandatory: the import manifest and
allowlist (S-1), the `unsafe` boundary (S-2), process isolation (S-3), or
ambient authority (S-4)?

**Decision:** S-1 by default plus S-2 at the declaration; S-3 for untrusted
plugins; S-4 rejected.

## 12. What is realistic

**Yes, with work:**

- primitives, UTF-8 strings, byte buffers and opaque handles across a
  versioned C ABI;
- synchronous calls in both directions;
- callbacks under a restricted, documented re-entrancy protocol;
- JVM and .NET through JNI and P/Invoke over the C ABI;
- JS through WASM (portable) or N-API (Node) or IPC;
- Haxe through per-target bindings;
- a same-build Haskell library API for fast embedding.

**No, or not promised:**

- sharing lazy thunks, closures, handlers or continuations across runtimes;
- cross-runtime GC references without handles;
- a universal object model that all hosts share;
- zero-cost interop;
- arbitrary effects across an async boundary without a scheduler bridge;
- a stable Haskell ABI across GHC versions.

The C ABI is the only credible universal hub.  Haskell is the easiest
same-build interop because the runtime is Haskell, but the stable contract is
still the C ABI.

## 13. Settled implementation details for `0.3.0`

These details were settled 2026-12-23 and complete the surface fixed in
`design/release-0.3.0.md` §3.1.

- **C scalar conversions are Error-charged built-ins.**  `Int` and `Float`
  cross the boundary as handles, so converting to or from C scalars is an
  explicit call: `cint32_of_int : Int -> {Error} CInt32`,
  `int_of_cint32 : CInt32 -> Int`, `cdouble_of_float : Float -> {Error}
  CDouble`, `float_of_cdouble : CDouble -> Float`, with the analogous names
  for every C scalar type.  A value outside the target C range, and `NaN` for
  an integer target, raises `Error`.  These conversion built-ins belong to a
  separate native module `FFI`.
- **Foreign operation signatures have a fixed allowlist.**  In `0.3.0` an
  operation argument or result may be a C scalar, `Boolean`, `String`,
  `Bytes`, a foreign handle or an opaque alias whose representation is one of
  these, or a pure callback `A -> B` whose effect row is empty.  `Int`,
  `Float`, records, enums and effectful callbacks are rejected with a type
  error.  Pure callbacks cross as libffi closures that live for the duration
  of the call.
- **The boundary ABI is struct-by-value for `String` and `Bytes`.**
  `String` and `Bytes` cross as an anonymous two-field struct
  `{ const uint8_t *ptr; size_t len; }` passed and returned by value through
  libffi, with a boundary copy in each direction; a returned buffer is valid
  only during the call.  `Boolean` is `uint8_t`, each C scalar is its
  corresponding C type, and a foreign handle crosses as a `uint64_t` raw
  resource token owned by the C side.  The Mårran handle value carries its
  library, type, table entry and generation; the table entry stores the raw
  token and generation, and passing a handle to C sends the stored token.  A
  token returned by C is matched against a live entry of the same library and
  type and reuses its identity, or becomes a fresh entry with a fresh
  generation.  A stale or mismatched handle is rejected before the C call.
- **The allowlist and manifest live in `marr.av`.**  The section is

  ```av
  foreign {
    allow ["sqlite"]
    libs {
      sqlite {
        file "libsqlite3.so"
        abi 1
      }
    }
  }
  ```

  `file` is relative to `marr.av`, and `abi` is compared with the compiler's
  static FFI ABI constant.  `--allow-foreign=NAME` adds a logical name to the
  allowlist but never supplies a `libs` entry: the manifest mapping remains
  mandatory.  No exported symbol is required from the shared library; any
  ordinary C library can be loaded.
- **`close` validation and pure callbacks.**  A `foreign 'lib' type Name
  close` release operation must be an operation of a `foreign effect` of the
  same logical library with exactly one parameter of type `Name` and any
  boundary result type; if several visible foreign effects of that library
  provide a matching operation, checking fails as an ambiguous release
  operation instead of choosing one.  `using` calls it on every exit, and the
  finalizer is only a safety net.
