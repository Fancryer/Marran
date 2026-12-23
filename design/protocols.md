# Protocols — design proposal

Status: proposal, not accepted.  Written 2026-12-03.  Section 2 records the
decisions that are settled and the proposals that remain open; everything else
is a proposal.  No syntax in this document is fixed:
`docs/syntax.md` freezes the surface at `0.2.3.2` and allows new forms only
from `0.3.0`.  Nothing here is implemented, and `app/stdlib/` is not touched.

## 1. The problem

### 1.1 What `Map` and `Set` expose today

`0.2.6` chose a transparent record for both containers (design
`stdlib-0.2.6.md`, D3 and D13):

```marr
type Map[K V] = #{val cmp K -> K -> Ordering; val m [K, V]}
type Set[T]   = #{val cmp T -> T -> Ordering; val ts [T]}
```

The array inside is sorted and has no duplicate keys; the comparator is
stored in the value.  Because the record has a function field, structural
`show` and `==` no longer say anything useful: `show` would print the
function and `==` would compare closures.  The modules therefore export
`map::show`/`map::equal` and `set::show`/`set::equal`, which look only at the
array.  Two consequences follow:

- a user can still forge the record, or build the array by hand, so the type
  system cannot enforce the sorted invariant;
- the exported `show`/`equal` ignore the comparator, so two containers with
  the same entries compare equal even when they were built with different
  comparators.

A balanced tree or a hash table behind the same signatures would make both
problems worse: the representation would leak through the transparent fields,
and `equal` would depend on its shape.  The design note says this explicitly:
the representation can change only if `Map` becomes opaque.

### 1.2 Opaque types open a hole in `show` and `==`

Opaque types are already planned (`docs/todo.md`, "Opaque types").  An opaque
type hides its representation outside the module that declares it, so a
consumer cannot pattern-match it or read its fields.  That solves the
invariant problem, but it collides with the two native functions that promise
to work on *every* value:

```text
show : A -> String
==   : A -> A -> Boolean
```

A function that promises to print any `A` must know something about every
representation it receives.  If it refuses opaque types, it is no longer
`A -> String`.  If it prints the representation anyway, opacity is a lie.
There is no third structural answer:

1. **Weak opacity.**  Keep `show` and `==` unrestricted and structural.
   Opaque types are hidden from the checker and from patterns, but `show`
   still reveals the representation and `==` still compares it.  This is only
   useful if opacity exists solely to forbid patterns.
2. **Strong opacity plus module functions.**  `show` and `==` are refused on
   opaque types; the defining module exports `map::show`, `map::equal`,
   `set::show`, `set::equal`.  This is honest and small, but generic code
   cannot use it: a function over `[A]` cannot call `show` on `A`.
3. **Protocols.**  `show` and `==` become operations that a type opts into,
   and the compiler passes the implementation as a dictionary.  Opaque types
   implement the protocol in their own module; outside, only the protocol
   members are visible.

This document is about option 3.  Opaque types themselves are option 2's
prerequisite and are scheduled first.

### 1.3 Why not just records of functions?

Mårran can already write a record of functions:

```marr
type Show[A] = #{val show A -> String}
```

and pass it explicitly.  That is the runtime model of a protocol, and the
proposal keeps it: a dictionary is a record of capabilities.  Protocols add
the parts the record does not have:

- **static resolution**: the caller does not name the dictionary;
- **constraints**: a function says which capabilities it needs, and the
  checker verifies that every call supplies them;
- **coherence**: one implementation per type, so `show` means one thing;
- **abstraction**: the dictionary type is nominal and its representation is
  hidden, so a consumer cannot forge an implementation or inspect one.

The runtime therefore needs no new concept, only a desugaring pass and a
constraint solver.

## 2. Decisions

The decisions below were settled on 2026-12-03.  The table separates accepted
decisions from open proposals.

| # | Decision | Status |
|---|---|---|
| D1 | A protocol is a **dictionary type**.  A constraint is an implicit dictionary parameter, not a predicate that may be attached to an arbitrary type. | Accepted |
| D2 | Constraints appear **only on type parameters** of declarations and implementations.  There is no `base <: proto` in arbitrary type positions (`[A <: Show]`, not `[A] <: Show`, not `val x : A <: Show`). | Accepted; follows D1 |
| D3 | The **orphan rule is Rust-style**: an implementation is legal only if the protocol or the head of the implemented type belongs to the current unit.  Rust's unit is the crate; Mårran's unit is the **package** (today the whole project in `marr.ilyn`, later the Mörkö package).  See §6.2. | Accepted (package-level, 2026-12-03) |
| D4 | `x.show` is rejected (the dot is a name character, so `x.show` would be one name, and field access is `@`); `Show::show` is rejected (`::` is module qualification).  The call form is either bare `show x`, as in Haskell, or a new spelling that does not collide with either. | Constraint accepted; spelling settled 2026-12-22: `#show x`, `Show#show x`, and backticked infix names `#foo`, `Foo#foo`, `m::d`, `p::m::d` |
| D5 | MVP members are `funct` and `val`. | Accepted |
| D6 | `var` and `imm` members are a later extension, not MVP. | Accepted |
| D7 | An implementation contains exactly the protocol's members.  "Any binding" (inherent implementations) is a separate, later feature. | Accepted direction |
| D8 | Protocol extension, `permits`, generic members and higher-kinded protocol parameters are much later.  HKT is under a large question mark: soundness and decidability must be shown first. | Accepted |
| D9 | The first native protocols are `Show`, `Eq` and `Ord`.  The existing native `show`, `==`, `!=`, `===` and `!==` stay until a separate migration. | Accepted |
| D10 | Opaque types come first (`0.3.0`, with FFI); `Map`/`Set` become opaque at `0.3.2`; protocols follow at `0.3.4`.  `map::show`/`map::equal` and `set::show`/`set::equal` already exist in `0.2.6` with the stored comparator, so `0.3.2` only hides the record. | Accepted (2026-12-03); release numbers revised (2026-12-06): container opacity and protocols each moved one release later |
| D11 | Coherence: at most one implementation per `(protocol, type head)` in the program; overlapping implementations are rejected. | Proposed |
| D12 | MVP member types have no member-level type or effect parameters.  A member may have a concrete latent effect row; effect-polymorphic members are later. | Proposed |
| D13 | Implementations are top-level and are not names.  Their visibility follows the unit chosen for D3 (import closure, package evidence, or whole program); interfaces record them. | Proposed |
| D14 | A `val` member is pure and immutable.  A `funct` member may be effectful through its declared latent row. | Proposed |
| D15 | An implementation head must be nominal.  Aliases are not implementation heads and are expanded before orphan and overlap checks. | Proposed |
| D16 | Built-in types do not count as local for the orphan rule.  An implementation of a foreign protocol for a built-in type is an orphan; the standard library provides the standard instances.  A local protocol may still be implemented for a built-in type, because the protocol side is local. | Proposed |
| D17 | The orphan rule stays strict in MVP.  A capability protocol (`Logger`-like) is not implemented for a foreign type by a third unit: neither `permits impl` nor Scala-style local instances are in MVP.  The replacements are a local wrapper, an effect, or an explicit dictionary parameter.  See §6.2.1. | Accepted |

D4 is the blocking decision.  Without a call spelling the rest cannot be
implemented, because the spelling determines name resolution, imports,
errors, the LSP and the grammar.

## 3. The model

### 3.1 A protocol is a dictionary type

A protocol declaration introduces a type former and a set of members:

```marr
proto Show[A]
  funct show (x A) : String
end
```

Semantically, `Show#[A]` is the type of a dictionary that stores one
capability per member.  The type is **nominal**: its representation is a
record, but the record is not the protocol.  `Show#[Int]` and a record with
the same field are different types, and only an `impl` may produce a
dictionary.
This is what makes coherence enforceable and what lets an opaque type hide
its representation while still exposing capabilities.

The runtime representation can be an ordinary record with `val` fields, one
per member:

```text
Show#[Int] ≈ #{val show : Int -> String}
```

but that is an implementation detail, not a surface type.

### 3.2 A constraint is an implicit parameter

`A <: Show` means: the declaration receives an implicit dictionary of type
`Show#[A]`.  It does not mean that `A` is a member of a set, and it does not
change the type `A`.

```marr
funct render [A <: Show] (x A) : String = show x
```

elaborates to something like

```text
funct render [A] (d_show : Show#[A]) (x A) : String = d_show@show x
```

The dictionary parameter is not written in source and cannot be named in MVP.
It is passed by the caller and captured by closures that need it.

### 3.3 What follows from D1 and D2

- **Dictionaries are first-class values in the model; constraints are
  second-class.**  A dictionary can be stored in a record, returned, or
  passed through an ordinary argument, but a constraint can only sit on a
  type parameter.  The surface does not have to expose dictionary values in
  MVP; it only has to preserve the model.
- **No constrained data types.**  `enum Box[A <: Show]` and
  `type T[A <: Show]` are not allowed: a value of `Box[A]` does not carry the
  dictionary it was built with.  The function that builds or consumes the box
  carries the constraint.
- **No impredicative constrained functions.**  A function type cannot say
  "for every showable `A`"; only a declaration's parameter list can.  If a
  closure needs `show`, it closes over the dictionary of its enclosing
  declaration.
- **No runtime type information.**  Resolution is static.  A dictionary is a
  value passed at run time, not a tag inspected at run time.
- **No dynamic dispatch.**  A call to a member is a field read and an
  application on a statically chosen dictionary.

## 4. Constraints

### 4.1 Spelling (open)

The accepted shape is one constraint per parameter.  The remaining question
is how to write it next to the existing whitespace-separated parameter list.

Candidates:

```marr
funct f [A <: Show] (x A) : String
funct f [A <: Show; B <: Eq] (x A) (y B) : String
funct f [A <: Show B <: Eq] (x A) (y B) : String
funct f [A B] (x A) (y B) : String where A <: Show, B <: Eq
```

- `[A <: Show]` is the smallest form.  For a one-parameter protocol it is
  sugar for `Show#[A]`.  For a multi-parameter protocol the arguments must be
  written: `A <: Convert#[A; String]`.
- Multiple constraints need a separator or a greedy parse.  `[A <: Show B <:
  Eq]` parses because a protocol type is a name and the next parameter starts
  with a name, but the result is hard to read and to recover from.  Semicolons
  are already the separator inside type applications and records; allowing
  them in the parameter list is consistent.
- A trailing `where` clause is the clearest but adds a keyword.  A second
  `{...}` group would collide with effect parameters (`funct map[T]{E | R}`).

This document uses `[A <: Show]` and `[A <: Show; B <: Eq]` as the running
sketch.  The choice is the maintainer's.

Two related spellings are also open:

- **sugar for a one-parameter protocol**: `A <: Show` means `Show#[A]`.
  Without sugar the user writes `A <: Show#[A]`, which is explicit but
  verbose.  Sugar only for arity one is unambiguous.
- **multiple constraints on one parameter**: `A <: Show; A <: Eq` is
  repetitive.  `A <: Show <: Eq` reads as a chain and needs a defined
  meaning (both constraints, not a superclass relation); this is easy to
  misread as D8's protocol extension, so it should probably not be used.

### 4.2 Where a constraint may appear

Allowed:

- type parameters of a `funct` declaration;
- type parameters of an `impl`;
- type parameters of an `funct` member inside a protocol, if member-level
  parameters are ever added (not MVP).

Not allowed in MVP:

- a value annotation, a parameter type, a field type or a return type;
- a protocol's own type parameters (an implementation supplies the
  dictionaries it needs);
- a `forall` type, unless first-class constrained polymorphism is added
  later.

The last restriction has a visible cost:

```marr
// not expressible in MVP: a value that is showable for every A
val render_all : forall [A <: Show] ==> [A] -> [String] = ...
```

A top-level `funct` with a constraint expresses the same thing; a value
cannot.  This is the same predicative, first-order boundary the language
already keeps elsewhere.

### 4.3 Solving

A use of a member creates a constraint obligation.  The checker solves it in
this order:

1. **The type is concrete.**  The head is known (`Int`, `String`, `Color`,
   `[Int]`, a record type, an opaque type).  Look up the implementation for
   that head.  If there is none, report a missing instance at the use.
2. **The type is a type variable with a constraint in scope.**  The variable
   is one of the declaration's parameters and the parameter carries the
   matching constraint.  Pass the implicit dictionary.
3. **The type is a metavariable.**  Defer the obligation.  When the
   metavariable is solved, retry.  This is the same shape as the deferred
   conditional `Read` obligation described in `docs/guide/09-blocks.md`: an
   obligation is collected, carried, and flushed at the end of the
   declaration.
4. **The declaration ends with an unsolved obligation.**  If the variable is
   an explicit type parameter of the declaration, report "the constraint
   `A <: Show` is missing" at the use: the signature is the contract, and the
   checker does not silently add a constraint to it.  If the variable is an
   inferred variable of a local binding and constrained local bindings are
   enabled (§4.6), the obligation becomes part of the inferred scheme; in MVP
   they are not enabled, so this is also an error.  If the type itself is
   still unknown, report "cannot infer an implementation".

A constraint is **ambiguous** when two protocols in scope provide the same
member name and the type does not select one:

```marr
proto Pretty[A]
  funct show (x A) : String
end

funct f [A <: Show; A <: Pretty] (x A) : String = show x
// error: `show` is ambiguous between Show and Pretty
```

Ambiguity is an error, not a default.  The fix is to qualify the member (if
the chosen call syntax allows it) or to use a different member name.

Resolution of parametric implementations must terminate.  The checker builds
evidence by following the type structure:

```text
Show#[[Int]]  ←  impl [A <: Show] Show#[[A]]  ←  Show#[Int]
```

A cycle in the evidence (`impl Show#[T]` that needs `Show#[T]` itself) is an
error; the occurs check for evidence is separate from the type occurs check.

### 4.4 Constraints and conditional `Read`

The deferred-`Read` work already introduced the pattern this feature needs:
a requirement is created at a use, may remain unsolved while types are
inferred, and is flushed at the end of the declaration.  Protocols should
reuse that machinery rather than invent a second obligation store.  The two
are not the same thing (`Read` is an effect label, a protocol constraint is a
dictionary parameter), but both are "solve now or carry to the boundary".

This reuse is also a risk: the existing flush must not silently turn an
unsolved dictionary obligation into a polymorphic assumption where the
declaration cannot carry one.  A `val` local, for example, cannot acquire an
implicit dictionary parameter in MVP (see §4.6).

### 4.5 Constraints and effects

Constraints and effect rows are orthogonal:

- a dictionary is a pure value: building one performs no effect;
- a member's function type may have a latent row, and calling the member
  charges that row;
- a constraint does not hide an effect.

```marr
import @native Input

proto Loader[A]
  funct load () : {Input} A
end

funct load_all [A <: Loader] (n Int) : {Input} [A] = ...
```

`load_all` must declare `Input` because it calls `load`; the constraint only
says where `load` comes from.

Effect-polymorphic members (`map` with a callback row, for example) need
member-level effect parameters and a polymorphic dictionary field.  That is
D12's deferred part.

### 4.6 Constrained local bindings (open)

`val` is a binding, not a declaration with a parameter list, so it has
nowhere to put a constraint.  Two policies are possible:

- **MVP: only `funct` declarations carry constraints.**  A local `val` whose
  type is a metavariable must have its obligations solved by the enclosing
  declaration's constraints or by concrete types.  `val f = {x = show x}`
  inside a generic function is an error; the user writes a local `funct` or
  passes a function in.
- **Later: generalizing `val`.**  A local `val` may infer a constrained
  scheme, desugared to a function from dictionaries to the closure.  This
  needs constrained schemes in `val` types, a decision about annotation
  syntax, and a runtime shape for a "closure that takes a dictionary".

The first policy is smaller and matches the fact that Mårran has no
top-level `val`; the second is more uniform but touches inference, closures
and the core.  The choice is open.

## 5. Members

### 5.1 `funct`

A `funct` member is a function value.  Its declaration mirrors a top-level
`funct` without a body:

```marr
proto Eq[A]
  funct eq (a A) (b A) : Boolean
end
```

An implementation provides the same argument list and result type, with the
protocol parameters substituted:

```marr
impl Eq#[Int]
  funct eq (a Int) (b Int) : Boolean = == a b
end
```

MVP rules:

- the implementation's type must match the protocol's type exactly, up to
  renaming of the protocol parameters and of the bound variables;
- no member-level type parameters and no member-level effect parameters;
- a concrete latent row is allowed and is part of the type;
- the implementation may be recursive and may use names from its module.

### 5.2 `val`

A `val` member is a constant:

```marr
proto Zero[A]
  val zero : A
end

impl Zero#[Int]
  val zero = 0
end
```

MVP rules:

- the defining expression must be pure (an empty row) and must not capture a
  mutable binding (no `Cell`).  Otherwise a dictionary would perform an
  effect at an arbitrary call site, and dictionary construction is supposed
  to be pure;
- the value is immutable and shared for the lifetime of the dictionary;
- because dictionaries are lazy records, a `val` field is a thunk until it is
  read; `force` and `whnf` work on it like on any other record field.

Why `var` and `imm` are deferred: a `var` member would be a cell inside the
dictionary, so building the dictionary would allocate state and charge
`Cell`; an `imm` member would be a snapshot of a mutable location.  Both have
sensible semantics eventually, but they need decisions about sharing,
initialization and whether a dictionary is a value or a reference.  D6 keeps
them out of MVP.

### 5.3 What an implementation may contain

In MVP, exactly the protocol's members, each once.  An implementation is not
a namespace for arbitrary helpers: a helper that is not a member is not
reachable through the constraint, and a helper that shadows a member is
confusing.  Extra bindings are an error with a message that points at the
inherent-implementation extension.

Inherent implementations (`impl T { ... }`, "any binding for a type") are a
separate feature.  They need their own name-resolution rule: how is an
inherent binding called, is it visible outside the module, and how does it
interact with a protocol member of the same name?  D7 keeps this out of the
protocol MVP so that `impl` has one meaning.

### 5.4 Names, exports and imports

A protocol member is a value name.  If the chosen call syntax is bare
`show x`, the name has to be imported and exported like any other value:

```marr
module Show [
  proto Show
  funct show
]

proto Show[A]
  funct show (x A) : String
end
```

`import show [Show show]` brings both the protocol and the member.  The
existing import rule — two imports that bring the same name are an error —
then covers the clash with a native `show` or with another protocol's
member; `as` renames the imported name and keeps its protocol identity.

If the chosen syntax gives members their own namespace (a dedicated token or
keyword), the export list does not need the member, and `as` on a protocol
name can cover the whole bundle.  That is one of the trade-offs in §9.

A protocol whose members are not exported is unusable outside its module: a
constraint can be satisfied, but no member can be called.  The design should
either require members to travel with the protocol or say explicitly that a
protocol may be exported abstractly.  The former is simpler.

## 6. Implementations

### 6.1 Shape

An implementation is a top-level declaration in a module of the unit that
owns the protocol or the type.  It names the protocol application and
provides the members:

```marr
impl Show#[Int]
  funct show (x Int) : String = ...
end
```

With type parameters and constraints:

```marr
impl [A <: Show] Show#[[A]]
  funct show (xs [A]) : String = ...
end
```

The second form is a **dictionary function**: given `Show#[A]`, it builds
`Show#[[A]]`.

Implementations are not expressions in MVP.  There is no value-level
"dictionary literal" that a user can forge, store or pass; the compiler
builds and passes dictionaries.  First-class dictionaries are a later
extension and depend on D1's model, not on the MVP surface.

### 6.2 Orphan rule

An implementation is legal when at least one of these holds:

- the protocol belongs to the current unit;
- the head of the implemented type belongs to the current unit.

Otherwise the implementation is an orphan and is rejected.  The rule is
two-sided on purpose: a local protocol may be implemented for a foreign type
(`impl MyPretty#[Map#[K; V]]` in a module that declares `MyPretty`), and a
local type may implement a foreign protocol (`impl Show#[Color]` in the module
that declares `Color`).  A foreign protocol for a foreign type is the classic
orphan case and is rejected everywhere:

```marr
// module User, neither Show nor Int is local
impl Show#[Int]
  ...
end
// error: orphan implementation
```

Rust's unit is the crate; a Mårran module is one file, so "Rust-style" does
not by itself say module.  The accepted unit is the **package** (§15 item 9);
the table below keeps the three readings side by side, and the module and
program rows are recorded as the rejected alternatives:

| Protocol | Type head | Module | Package | Program |
|---|---|---|---|---|
| this module | any | yes | yes | yes |
| same package, another module | this module | yes | yes | yes |
| same package, another module | same package, another module | **no** | yes | yes |
| this module | another package | yes | yes | yes |
| another package | this module | yes | yes | yes |
| another package | same package, another module | **no** | yes | yes |
| another package | another package | **no** | **no** | yes |

- **Module-level** is the strict reading.  It forbids a separate
  `instances.marr` even when both the type and the protocol are yours, and it
  forbids adding an instance in a sibling module.  The workarounds are to put
  every instance in the type's module, or to wrap a foreign type in a local
  enum or record and implement for the wrapper.  This is explainable and
  easy to check, but it is stricter than Rust and does not scale to a library
  with many instances.
- **Package-level** is the accepted reading (2026-12-03).  The unit is the
  project (all modules in `marr.ilyn`) now, and the Mörkö package later.  An
  `instances.marr` can implement `Show#[Color]` because `Color` belongs to the
  package; a downstream package still cannot implement stdlib `Show` for
  stdlib `Map`, because neither belongs to it; and a package can implement
  its own protocol for a foreign type, because the protocol side is local.
- **Program-level** takes the whole program as the unit.  Within one program
  there is effectively no orphan restriction: any module can implement
  anything, and coherence alone rejects duplicates.  This is simple for the
  interpreter but bad for reusable packages: a library cannot promise its
  instances, and importing a new module can change a type's behavior.  It is
  a possible temporary rule before Mörkö, not the long-term one.

Package-level has two costs that must be stated:

- **Coherence is global.**  Package B can implement its own protocol `P` for
  package A's type `T`, and package A can also implement `P` for `T`; both are
  legal under the two-sided rule.  The program is rejected when the
  interfaces are combined.  Adding an implementation is therefore a
  semver-breaking change, as it is in Rust.
- **A package owns its type's instances.**  If a library does not provide an
  instance, a downstream package cannot add one; it must wrap the type in a
  local nominal type, or the library must provide a parameterized or explicit
  instance.  This is the guarantee that makes a dependency's behavior stable.

A later escape hatch is possible: the owner of a type or protocol could mark
it as open for instances in named modules (a kind of `permits` for
implementations).  That is not MVP; the two-sided rule plus wrappers is
enough.  §6.2.1 explains why, and what replaces it.

Built-in types (`Int`, `Float`, `Boolean`, `String`, `()`, `[A]`, pairs and
structural records) do not count as local for any unit.  A user enum is owned
by the unit that declares it.  A user module cannot write an instance of a
protocol it does not own for a built-in type: `impl Show#[Int]` for the
standard `Show` is an orphan; the standard library's native-instance module
provides it.  A user protocol may still be implemented for `Int`, because the
protocol side is local.  This is D16.

### 6.2.1 Foreign protocols for foreign types

The motivating case is `proto Logger[T]` declared by one library and a value
of a type from another library.  The third unit, the application, owns
neither side, so `impl Logger#[TheirType]` is an orphan (D17).

This is deliberate.  An implementation is global evidence: it changes how
`Logger#[TheirType]` resolves everywhere in the program.  Three failures
follow from allowing it:

- the code works until an unrelated package adds the same implementation,
  and the resulting error is reported to the application author, who cannot
  fix it without forking one of the two packages;
- two dependencies that each "just added a convenient instance" are
  incompatible with each other, the same reason Rust puts
  `Serialize for chrono::DateTime` in `chrono` and not in the application;
- the formatting or logging policy is fixed in someone else's package, and
  coherence forbids the application from overriding it.

The replacements, in order of preference:

1. **An effect.**  Logging, metrics, tracing and similar capabilities are
   effects: the operation is written where it is used and the handler picks
   the interpretation at the call site.  The type of the logged value does
   not matter, and a foreign type needs no instance.  This is the right
   default for `Logger`-like protocols.
2. **A local wrapper.**  A local `enum` or record around the foreign type
   with `impl Logger#[MyWrapper]` and explicit conversions at the boundary.
   This is coherent and has no linking surprises.  The cost is that wrappers
   appear in signatures, and generic code over `Logger#[T]` sees the wrapper,
   not the original type.
3. **An explicit dictionary parameter.**  `funct with_logger [T]
   (d Logger#[T]) (body () -> a) : a`, with `d` built at the call site.
   This is the honest form: no global evidence at all.  It waits for
   first-class dictionaries, which are not MVP, so in MVP it is unavailable
   and the wrapper or the effect is used instead.

Two mechanisms are rejected for MVP:

- **`permits impl`** (an owner opts into downstream implementations).  It
  keeps coherence global, so two units that independently implement
  `Logger#[TheirType]` still conflict at link time.  It is a real option
  later for protocols whose instances are intentionally non-canonical, but
  it is a contract with semver consequences and belongs with the extension
  release (D8), not with the first protocol release.
- **Local instances** (visible only in the declaring module, shadowing the
  global set).  They look ergonomic, but the same generic function would
  resolve differently depending on where it is instantiated, and a local
  instance must not be baked into an exported polymorphic definition.  That
  rule is hard to state, hard to enforce and hard to explain; the wrapper
  achieves the same effect with no new resolution rule.

**Design guidance.**  A protocol is for behaviour that is canonical for a
type: `Eq`, `Ord`, `Show`, and later things like `Hash` or `Default`.  When
the implementation is a policy of the calling application rather than a
property of the type, it is a capability, and a capability is an effect or an
explicit parameter, not a protocol.  A protocol whose intended instances are
"whatever each application decides" is a sign that the protocol is the wrong
tool.

### 6.3 Coherence and overlap

At most one implementation per `(protocol, type head)` in the program.  Two
implementations overlap when their heads unify after aliases are expanded;
MVP has no negative constraints, so it treats any unifiable heads as
overlapping:

```marr
impl Show#[[A]]        // arrays of anything showable
impl Show#[[Int]]      // overlaps: A := Int
```

The second is rejected unless specialization is introduced.  Specialization
is not MVP.

A **blanket** implementation whose head is a bare type variable:

```marr
impl [A] Show#[A]
```

is rejected in MVP.  It overlaps every other implementation, and it would
make every type showable by a single fallback, which is exactly what a
protocol is supposed to prevent.  A **parametric** implementation whose head
is a type former applied to variables (`Show#[[A]]`, `Show#[Maybe#[A]]`) is
allowed in the unit that owns the protocol or the type former.

The checker compares heads modulo type parameters and expands aliases before
comparing.  This is why D15 rejects alias heads: `Show#[PairOf#[Int]]` where
`type PairOf[T] = (T, T)` is really `Show#[(Int, Int)]`, which may overlap a
pair instance, and the user did not write the type that the rule is about.

### 6.4 Parametric implementations are necessary

Without them the standard library could not express `Show#[[A]]`,
`Eq#[[A]]` or `Ord#[(A, B)]`; every container would need a separate instance
per element type.  Parametric implementations are therefore part of MVP, not
an extension.  Their constraints are the same constraints as on functions, and
their dictionaries are dictionary functions.

The combination "parametric implementations + coherence + orphan rule" is
the Rust combination, and it has the same limits: a user cannot implement a
foreign protocol for a foreign container of a local type
(`impl Show#[[MyType]]`), because neither `Show` nor the array type former is
local, even though `MyType` is.  That is acceptable; the standard library owns
its containers.

### 6.5 Visibility and interfaces

Implementations are not names and are not in an export list.  Their
visibility follows the unit chosen in §6.2:

- **Module-level:** importing a module brings the implementations it
  declares.  A separate `instances.marr` must be imported explicitly; if it
  is not, the consumer has a type without its instance.
- **Package-level:** importing any module of a package must make the
  package's implementations visible, not only the ones in the imported
  module.  Otherwise a separate `instances.marr` is useless, because the
  consumer imports `types` and never sees the instance declared next door.
  This is the "instances travel with the package" rule.  Instance visibility
  is not the same as name visibility: the protocol member still has to be
  imported by name, so the explicit-import rule for names is unchanged.
- **Program-level:** all implementations in the program are visible.

Package-level visibility follows from the accepted package-level orphan rule.
An instance is evidence, not a declaration a user calls by name; making it
package-wide is what lets a library guarantee that its type behaves the same
in every consumer.

For `ilyn`, a unit records:

- the protocols it declares, with their members and member types;
- the constraints in the schemes it exports;
- the implementations it declares, with their heads and member bindings;
- the implementations it re-exports through its imports, or a reference that
  lets the consumer load them.

At package-level, the interface of a package records the package's whole
implementation set, not a per-module slice.  The last point is the interface
cost of coherence.  The interpreter can collect implementations from the
whole program; a separately compiled consumer cannot, so the interface has to
carry them.  If two units declare overlapping implementations, the program is
rejected when the interface is loaded, not when the second unit is compiled.

### 6.6 Protocols and the module system

- `proto` is a declaration and a name in the type namespace.  The export
  grammar gains a `proto` kind, or the protocol is exported as a type.
- An implementation is not exported by name; it is part of the unit's
  evidence.
- A module may export a protocol without any implementation.
- A module may declare implementations for a protocol declared elsewhere
  only if the orphan rule allows it; the implementation is then part of the
  unit's evidence.
- Protocol members are value names and follow the value import rules.

## 7. A worked example

```marr
module Main
import @native
import show [Show show]

enum Color
  | Red
  | Green

impl Show#[Color]
  funct show (c Color) : String =
    match c to
    | Red => 'red'
    | Green => 'green'
end

funct render [A <: Show] (x A) : String = show x

funct main () : {Output} () =
  sayn (render Red)
```

`render Red` instantiates `A := Color`; the checker finds `Show#[Color]` and
passes its dictionary.  `render` itself only sees the dictionary parameter.
`Color` is a nominal enum, so the instance is legal in `Main` (the type is
local).

The same program with the constraint removed:

```marr
funct render [A] (x A) : String = show x
// error: `A` must satisfy `Show` to call `show`
```

The error points at `show`, not at the call to `render`: the obligation is
created where the member is used, and the declaration is where the missing
constraint belongs.

## 8. Opaque types

### 8.1 What opacity changes

An opaque type is a nominal type whose representation is visible only in its
defining module.  Outside:

- constructors and structural patterns are unavailable;
- field access is unavailable;
- `show`, `==`, `say`, `sayn`, `trace` and `parse` must not fall back to the
  representation;
- an implementation of a protocol for the type, declared where the orphan
  rule allows, travels with the module; it is the only observation besides
  the module's exported functions.

Inside the defining module, implementations use the representation freely.
This is why the orphan rule matters: the instance for an opaque type lives
in the module that can see the representation.

### 8.2 `Map` and `Set`

The path agreed in D10:

1. **Opaque `Map`/`Set`.**  Replace the alias with an opaque type and keep
   the API in `map`/`set`.  The representation can then become a tree or a
   hash table without changing the type.
2. **Explicit local functions.**  `map::show`, `map::equal`, `set::show`,
   `set::equal`.  Generic code cannot use them, but a program that knows it
   has a map can.  Arrays and pairs do not need `array::show`/`array::equal`:
   they are not opaque, native `show`/`==` already cover them, and a
   parametric protocol instance can cover them later.  Only the opaque
   containers need module-level functions.
3. **Protocols.**  `impl Show#[Map#[K; V]]` and `impl Eq#[Map#[K; V]]` in
   the `map` module replace the explicit functions; `map::show` may stay as
   an alias for compatibility.

Step 3 needs parametric implementations and constrained instances
(`[K <: Show; V <: Show]`), which is why §6.4 puts them in MVP.

### 8.3 Native `show`, `say`, `trace`, `parse` and `==`

These are the leaks.  A type checker that hides the representation but lets
`sayn` print it has not achieved opacity.  The options are:

- **Placeholder.**  The renderer prints `<Map>` (or `<opaque Type>`) and does
  not descend.  `say` and `sayn` keep their unrestricted type.  `==` on two
  opaque values is a type error, or compares identity if the language wants
  an answer.  This is honest and cheap; it makes opaque values printable
  only as a tag, which is usually enough for debugging and never leaks the
  representation.
- **Constraint migration.**  `show`, `say` and `trace` become `Show`
  constrained, and `==` becomes `Eq` constrained.  This is the final state,
  but it is a breaking change for every program and needs the protocol
  migration before opacity can be enforced strictly.
- **Weak opacity.**  Keep the structural functions and document the leak.
  This is option 1 of §1.2 and is not recommended if opacity is meant to
  protect an invariant.

The placeholder is the stopgap between opacity and protocols.  `parse with
[T]` is type-directed and has the same problem: it can build only types whose
representation is known, so an opaque `T` needs a parser supplied by its
module (a later `Parse` protocol) or a type error.

### 8.4 `==` and patterns

Structural patterns on an opaque type are already forbidden outside its
module, so `==` in a pattern does not add a new restriction for opaque
values: a literal pattern only mentions built-in types, and a constructor or
record pattern cannot name an opaque representation.  The `Eq` requirement
matters for explicit `==`, not for pattern matching.

## 9. Call syntax (the blocking decision)

D4 rules out `x.show` and `Show::show`.  The remaining candidates differ in
how much new syntax they add and how they behave under shadowing and
ambiguity.

### 9.1 Bare member names

```marr
show x
x `eq` y
```

The member is an ordinary value name, imported and exported like any other
name.  `show x` is type-directed: the checker resolves `show` to `Show`'s
member and solves `Show#[T]`, where `T` is the type of `x`.

Advantages:

- no new token, keyword or grammar production;
- fits the existing prefix application and backtick infix;
- import/export, `as`, shadowing and the LSP reuse ordinary name resolution;
- error messages can say "add `A <: Show`".

Costs:

- the checker gains type-directed name resolution for member names, a new
  mechanism (the language already has type-directed `parse with [T]`, but not
  overloading by name);
- a local `val show = ...` shadows the member, and there is no qualified
  spelling to reach it (unless one of the forms below is added for
  disambiguation);
- two protocols with the same member name require the type to select one;
  otherwise the use is ambiguous and the user must rename.

This is the form the maintainer named as acceptable ("just `show x`, as in
Haskell").

### 9.2 A dedicated member token

```marr
#show x
Show#show x
```

`#` is not a name character, so it does not merge with the member name.
`#show x` is short; `Show#show x` names the protocol and disambiguates two
protocols with the same member.  `#` is already used for type application
(`#[...]`) and record types (`#{...}`), so a lone `#` before a name is a new
meaning and has to be checked against the lexer's maximal munch.

Advantages:

- no type-directed overloading: the member is explicit;
- shadowing and same-name protocols are easy to handle;
- operators can be spelled `Show#==` or `#==`.

Costs:

- new syntax and a new token meaning;
- `#` already means "type-level" in this language, so `#show x` may read as
  a type operation;
- longer than bare names in the common case.

### 9.3 A keyword

```marr
show of x
show by x
show using x
```

A new keyword (`of`, `by`, `using`) makes the member explicit without
overloading the type.  It reads well for one argument and awkwardly for
several (`show of x` for `show x`; `eq of a b`).  Operators use the existing
backtick infix form (``a `eq` b``), so they do not need the keyword.  The cost
is a keyword, which is the most expensive kind of surface addition and has to
be reserved before it can be used as a name.

### 9.4 Implicit dictionary names and `@`

If a constraint binds an implicit value named after the protocol, then the
existing field access spells the member:

```marr
funct f [A <: Show] (x A) : String = Show@show x
```

`Show` is the implicit dictionary, `@show` is its field, and the application
is ordinary.  This adds no syntax at all, uses D1's model directly, and
disambiguates protocols and shadowing.

Costs:

- the implicit binder needs a name, and two constraints on the same protocol
  (`A <: Show; B <: Show`) collide; explicit binder names
  (`A <: Show as dA`) are a new syntax;
- a protocol name becomes a value name as well as a type name, and can
  collide with a user's `val Show`;
- it exposes dictionary values in the surface, which the MVP otherwise keeps
  implicit.

This is the most "dictionary type" answer, but it is also the one that
commits the most to first-class dictionaries.  It is worth keeping as a
fallback if bare names prove too ambiguous.

### 9.5 Recommendation

Start with **bare names** (9.1): it adds no surface, uses the existing import
and shadowing rules, and is the form the maintainer accepted.  Keep 9.2 as
the escape hatch if type-directed overloading or shadowing turns out to be a
problem in practice.  Do not choose 9.3 or 9.4 for MVP.

Bare names have one known cost that a dedicated token avoids: the native
`show`/`==` and the protocol members collide at the import, and a local
binding can shadow a member with no qualified spelling to reach it (see
§11.3).  That cost belongs to the migration decision, not to this section; if
the import clash is judged unacceptable, choose 9.2 instead.

Whatever the choice, the decision must be made before the parser and the name
resolver are touched.

## 10. Syntax sketch (illustrative, not accepted)

The following is one way to fit D1–D16 into the existing grammar.  It is a
sketch for discussion, not a frozen surface.

### 10.1 Protocol

```marr-ebnf
proto-def ::= 'proto' name [ type-params ] proto-member* 'end'
proto-member ::= 'funct' name proto-arg { proto-arg } ':' [ effect-row ] type
               | 'val' name ':' type
proto-arg ::= '(' ')' | '(' name [ ':' ] type ')'
```

The `funct` member reuses the existing argument and result grammar, minus
the body.  The `val` member reuses the existing qualifier as a keyword.  A
member has no type or effect parameters in MVP (D12).

```marr
proto Show[A]
  funct show (x A) : String
end
```

An alternative closer to the original proposal is a bare
`Name : type` member with a qualifier; it is shorter for `val` and less clear
for functions, because the argument names disappear from the documentation.
This is a spelling question, not a semantic one.

### 10.2 Implementation

```marr-ebnf
impl-def ::= 'impl' [ type-params ] proto-app impl-member* 'end'
proto-app ::= qualified-name [ type-apps ]
impl-member ::= 'funct' name impl-arg { impl-arg } ':' [ effect-row ] type
                  '=' block
              | 'val' name [ ':' type ] '=' expr
```

The head is a protocol application, not a `for` clause:

```marr
impl Show#[Int]
  funct show (x Int) : String = ...
end
```

`impl Show#[Int]` reads as "implement the dictionary type `Show#[Int]`", which
is exactly D1's model.  A Rust-like `impl Show for Int` would add the keyword
`for`, which is currently a name and is also wanted by other features; it is
not necessary.

### 10.3 Constraints

```marr-ebnf
type-param ::= name [ '<:' proto-app ]
```

with the separator question from §4.1 still open.

### 10.4 Examples

```marr
proto Eq[A]
  funct eq (a A) (b A) : Boolean
end

impl Eq#[Int]
  funct eq (a Int) (b Int) : Boolean = == a b
end

enum Color
  | Red
  | Green

impl Show#[Color]
  funct show (c Color) : String =
    match c to
    | Red => 'red'
    | Green => 'green'
end

impl [A <: Show] Show#[[A]]
  funct show (xs [A]) : String = ...
end

funct render_all [A <: Show] (xs [A]) : [String] =
  Arrays::map {x = show x} xs
```

The array implementation is legal only in the module that owns `Show` or the
array type former; under D16 that is the standard library.

### 10.5 Keywords

`proto` and `impl` are currently ordinary names.  Making them keywords is a
breaking change, allowed from `0.3.0` by the freeze; it should be announced
with a deprecation or a migration note.  `permits` and any call-syntax
keyword (`of`, `by`, `using`, `for`) are not reserved and would have to be
added at the same time.

## 11. Native protocols and migration

### 11.1 `Show`, `Eq`, `Ord`

D9 fixes the first three protocols:

```marr
proto Show[A]
  funct show (x A) : String
end

proto Eq[A]
  funct eq (a A) (b A) : Boolean
end

proto Ord[A]
  funct compare (a A) (b A) : Ordering
end
```

`Ord` needs the stdlib `Ordering` (the sketch omits the
`import ordering [Ordering]` line).  Without protocol extension (D8), `Ord`
does not require `Eq`; a function that needs both writes two constraints.  A
later `proto Ord[A] <: Eq` would remove that repetition, at the cost of
superclass dictionaries, diamond resolution and a larger coherence story.

`Ord` for `Float` inherits the `0.2.6` decision that NaN is unsupported in
ordered containers; the instance should not promise a total order on NaN.

### 11.2 Structural instances

The hard case is automatic instances for structural types.  Arrays and pairs
can have parametric implementations (`Show#[[A]]`, `Show#[(A, B)]`).  An
enum is nominal, so a module can write an explicit instance for it (as `Color`
does in §7), but there is no way to write one instance that covers every
record or every enum: a record's field set is part of its type, and the
protocol has no way to iterate it.  A record also has no declaring module, so
under D16 there is no local side that could own an instance for it.

Options:

- **Structural instances are compiler-derived.**  The checker generates
  `Show`/`Eq` for a record or enum on demand, like the native `show`/`==`
  already do at run time.  This needs a `deriving`-like rule and a decision
  about fields whose types are not showable.
- **Structural instances are native.**  The native layer keeps `show`/`==`
  for structural types, and protocols cover nominal types.  Then generic
  code over `A <: Show` cannot be called at a record type, and `show` is not
  a protocol member for records.
- **No automatic structural instances in MVP.**  `Show`/`Eq` cover built-ins
  (with parametric instances for arrays and pairs) and nominal types (with
  explicit instances for enums); records keep native `show`/`==`.  This is
  the smallest step and is compatible with the placeholder policy in §8.3.

This document recommends the third option for MVP and leaves compiler-derived
instances for the extensions release.  It keeps the first protocol release
honest: a type either has an instance or it does not, and the native
structural functions remain available for the types where opacity is not at
stake.

### 11.3 The `show`/`==` name clash

At the moment `show`, `==`, `!=`, `===` and `!==` are native, unrestricted
functions.  A protocol member named `show` or `==` collides with them:

- under bare-name calls, importing `Show` and `Conv` brings two `show`s, and
  the existing import rule rejects the import; the user picks one with `as`
  or imports only one;
- under a dedicated token, there is no clash: `#show` is not `show`.

This is an argument for a dedicated token and against bare names.  If bare
names are chosen, the migration must decide which name wins, and the native
one should probably be removed only when the protocol can cover every type
the native one covered.

### 11.4 Migration options

- **Big bang.**  `show` and `==` become protocol members; native structural
  versions are removed or restricted to built-ins; every program that shows a
  record or enum needs an instance or a deriving rule.  Honest but breaking.
- **Parallel names.**  Protocols use `to_text`, `equal` and `compare`;
  native `show`/`==` stay forever for structural types.  No break, but
  generic code uses the new names and the old names remain a trap for
  opaque types.
- **Shadowing by import.**  `show` is one name; the native module and the
  protocol module both export it, and the program chooses by importing one.
  This preserves the name and makes the choice explicit, but two imports of
  the same name are already an error, so a program cannot have both without
  `as`.

The choice depends on D4 and on §11.2.  It is a separate release's theme, not
part of the MVP.

## 12. Roadmap

### 12.1 Accepted placement (2026-12-03, revised 2026-12-06)

`ROADMAP.md` after `0.2.9.9`:

| Release | Theme |
|---|---|
| 0.3.0 | FFI and the opaque declaration form; a handle is opaque from the first release that exposes one |
| 0.3.1 | graphics on FFI |
| 0.3.2 | `Map`/`Set` become opaque and keep the comparator in the value; `map::show`, `map::equal`, `set::show`, `set::equal` |
| 0.3.3 | contracts |
| 0.3.4 | protocols MVP: `proto`/`impl`, constraints, dictionary passing, `Show`/`Eq`/`Ord`, native instances, coherence, package-level orphan rule |
| 0.3.x | concurrency if it slipped, the small-step semantics, the standalone runtime and GC, compact values, performance |
| 0.4.x | the Lean prover (mechanized metatheory) |
| 0.5.0 | first-class patterns |
| 0.6.0–0.7.0 | the compiler (BAMSE → C + runtime) |

Opaque types were previously unscheduled.  The decision of 2026-12-03 placed
them at `0.3.1`, directly after FFI, because an external handle is the
canonical opaque value and because `Map`/`Set` need the representation change
to store the comparator.  On 2026-12-06 they moved into `0.3.0` together with
FFI.  The rebalancing of the same day keeps the declaration form in `0.3.0`
but moves the container migration to `0.3.2` and protocols to `0.3.4`, so
`0.3.0` carries one breaking change rather than two and the two heavy language
releases are not adjacent.

### 12.2 Why this order

- Opacity decides what `show`/`==` mean for a container, and it lets the
  comparator move from the parameter list into the value.  Protocols then
  dispatch over an opaque `Map[K; V]`, not over a structural alias whose
  representation is part of its public type.
- `Ord` at `0.3.4` can supply the default dictionary (`empty_ord`), while the
  stored comparator remains available for a second ordering of the same key
  type — the reason `Map` keeps the field instead of relying on the constraint
  alone.
- The explicit `map::show`/`map::equal` of `0.3.2` are the migration target
  for the protocol-backed `show`/`==`: the containers get a name and a
  behaviour before generic dispatch exists.

### 12.3 Why before the compiler

Protocols change the core elaboration: a constrained function takes an extra
dictionary parameter, a call site builds evidence, and a parametric
implementation is a function from dictionaries to a dictionary.  If the
compiler is built first, its TypedIR, ANF, CPS and backend all have to be
retrofitted with dictionary passing and evidence construction.  If protocols
land first, the compiler is built for the language it will compile.

The cost is that the compiler slips by roughly one theme.  The alternative is
to keep the compiler at `0.6–0.7` and put protocols after it:

| Release | Theme |
|---|---|
| 0.6.0–0.7.0 | the compiler, as planned |
| 0.8.0 | protocols MVP |
| 0.8.1 | extensions |
| 0.8.2 | migration |

That leaves opaque containers with `map::show`/`map::equal` for much longer
and still forces the compiler to be retrofitted.  The accepted schedule keeps
protocols at `0.3.4`, before the compiler; the choice was the maintainer's.

### 12.4 Why `0.3.4` and not later

`0.3.x` already carries FFI, graphics, container opacity, contracts,
concurrency, formal semantics and a VM prototype.  Protocols touch the parser,
AST, scope, elaborator, inference, unification, core, interpreter, interface
format, LSP, documentation and the standard library; they are not a patch
milestone.  Placing them at `0.3.4`, after the opaque containers they depend
on, keeps them in the line where the containers are fresh and leaves the
compiler at `0.6–0.7`.

## 13. Risks

- **The call syntax is unresolved.**  It is the first blocker; nothing can be
  parsed or resolved before it is chosen.
- **Type-directed name resolution is new.**  Overloading by member name
  changes name resolution, error messages, hover and completion.  The
  conditional-`Read` machinery helps with obligations, not with names.
- **Coherence across units.**  The interpreter can see the whole program; a
  separately compiled consumer cannot.  `ilyn` must carry implementations,
  and overlapping units must be rejected at load time.
- **Orphan rule granularity.**  The unit is the package (accepted 2026-12-03),
  which matches Rust's crate better than the module reading.  Instances are
  package-wide, so a separate `instances.marr` is useful without being
  imported directly; a downstream package still cannot implement stdlib
  `Show` for stdlib `Map`.
- **Structural instances.**  Records (and enums without an explicit
  instance) need deriving or a native fallback; without one, protocols cannot
  replace `show`/`==` for them.
- **Opacity leaks.**  `say`, `sayn`, `trace`, `show` and `parse` are
  unrestricted today.  The placeholder policy must be decided with the
  opaque-types release, not after it.
- **Migration is breaking.**  `show`/`==` are used in the guide, the stdlib
  and user code; a big-bang migration needs a deprecation window and a
  compatibility story for `===`/`!==`.
- **Effect-polymorphic members** are deferred, but a `map`-like protocol
  without them is weak.  The protocol release must be clear about what it
  cannot express.
- **HKT is not designed.**  `Mappable[F]` needs kinds, higher-kinded
  unification and a decidability argument; it stays out until then.
- **Scope creep.**  Parents, `permits`, generic members, deriving,
  first-class dictionaries and inherent implementations are all tempting and
  all separate.

## 14. Implementation order

1. **Opaque types** (`0.3.0`, with FFI): nominal types, hidden
   representation, placeholder printing, `parse` restriction.  No protocols.
   `Map`/`Set` keep the transparent record until the next step.
2. **`Map`/`Set`** (`0.3.2`): opaque containers plus `map::show`/`map::equal`
   and `set::show`/`set::equal`; the comparator moves into the value.  This is
   the fallback if protocols slip.
3. **Parser, AST, scope**: `proto`, `impl`, constraints, exports, imports,
   name resolution.  The call syntax must be fixed before this step.
4. **Checker**: obligation collection, deferred solving, scheme constraints,
   coherence, orphan rule, overlap, ambiguity, evidence construction.
5. **Core and interpreter**: desugar a constrained function to a dictionary
   parameter; desugar a member use to a field read and an application;
   desugar an implementation to a record or a dictionary function.  The
   existing `VRecord` and closures should carry the MVP; no new runtime
   value is expected.
6. **Standard library**: `Show`, `Eq`, `Ord`, native instances, parametric
   instances for arrays and pairs, tests and documentation.
7. **LSP and interfaces**: hover, definition, completion, references, rename,
   `ilyn` records for protocols and implementations.
8. **Migration**: native `show`/`==`/`!=`/`===`/`!==` and the guide
   examples.

Each step ships with conformance rules (new `SYN-`/`SEM-` numbers), guide
examples checked by tests, and `docs/errors.md` entries for the new
diagnostics.  The diagnostics are: missing instance, missing constraint,
ambiguous member, overlapping implementations, orphan implementation,
implementation for an alias, missing member, extra member, member type
mismatch, and cyclic evidence.  Codes are assigned when the feature is
implemented.

## 15. Open questions

Blocking the MVP:

1. **Call syntax** (§9): bare names, a dedicated token, a keyword, or
   implicit dictionary names.
2. **Constraint spelling** (§4.1): separator, sugar for one-parameter
   protocols, multiple constraints on one parameter.
3. **Implementation head** (§10.2): `impl Show#[Int]` or a `for` clause.
4. **Constrained local `val`s** (§4.6): reject them in MVP or generalize
   them.
5. **Structural instances** (§11.2): derive, keep native, or leave out of
   MVP.
6. **Migration** (§11.4): big bang, parallel names, or import shadowing.
7. **Native type ownership** (D16): confirm that a foreign protocol cannot be
   implemented for a built-in type, so `Show#[Int]` comes only from the
   standard library.
8. **Impl visibility** (§6.5): package-wide evidence versus import closure,
   and the `ilyn` representation.
9. **Orphan unit** (§6.2): accepted as package-level (2026-12-03); the
   module-level reading is recorded as the strict fallback if package-level
   proves hard to check.

Later, not blocking:

10. `var` and `imm` members.
11. Parent protocols and superclass dictionaries.
12. `permits` and sealed protocols.  This is the deliberate escape hatch for
    `Logger`-like capability protocols (§6.2.1), not a forgotten hole; it
    waits until the orphan rule and coherence have real use.
13. Generic members.
14. Higher-kinded protocol parameters.
15. Effect-polymorphic members.
16. Default member bodies.  Backlog after MVP; the first motivating case is a
    default `!=` body in `Eq` derived from `==` (0.3.4 uses a separate
    ordinary constrained `!=` function instead).
17. Deriving for records and enums.
18. First-class dictionaries and `impl` expressions.
19. Inherent implementations ("any binding for a type").
20. Operators as protocol members and their fixity.
21. Whether a protocol may be exported without its members.
22. Whether a protocol may have zero members.

## 16. What this document does not do

- It does not change the surface.  `docs/syntax.md` remains frozen until
  `0.3.0`, and `proto`/`impl` are not reserved.
- Its §12 schedule is reflected in `ROADMAP.md`; release numbers are planning
  and may move without changing the language.
- It does not implement anything, and it does not touch `app/stdlib/`.
- It does not decide any syntax or semantics marked "open".  Those are the
  maintainer's decisions.
