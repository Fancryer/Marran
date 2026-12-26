# 11. Diagnostics

Status: normative for release `0.3.0`.

Every error the front end reports is rendered in the style of Rust's
diagnostics: a header line with a stable code, the location, the offending
line with a caret run under the region the error is about, and the chain of
expressions the checker passed through as notes.

```text
error[E0003]: cannot unify the type `Boolean` with the type `Int`
 --> app/marr/x.marr:2:9
  |
2 |   sayn (+ true 1)
  |         ^^^^^^^
  |
  = + true
  = + true 1
  = (+ true 1) at app/marr/x.marr:2:8
  = sayn (+ true 1) at app/marr/x.marr:2:3
```

Notes are the innermost frames first, adjacent duplicates are collapsed, and
a stack longer than six frames ends with `... N more`.  The location of the
frame that is already shown as the primary label is omitted from its note.
A note that is a message rather than a frame (a `did you mean` hint, see
below) is never capped, never merged with its neighbours, and comes after the
trace.

Positions are attached by the parser and carried through every stage: the
declarations, the AST, the IR and the typed IR all record the region of source
they came from.  A declaration, node or statement that loses its span is a
defect in the implementation; it is not a permitted diagnostic without a
location.

## 11.1. Syntax errors

The lexer and the grammar report failures through Megaparsec.  The first error
of a bundle becomes the same diagnostic value the checker uses: the reported
offset is turned into a line and column, and the rendering of the offending
token gives the caret run its width, so a three-letter token gets three
carets rather than one.

```text
error[E0013]: unexpected `sayn`
 --> app/marr/bad.marr:2:3
  |
2 |   sayn 1
  |   ^^^^
  |
```

At the end of a line the message names what the grammar would have accepted
there, capped at four alternatives so that a parser with many branches does
not produce a wall of text.  End of input is reported as such instead of as an
empty token.

A file has to open with its `module` header, so a file that was written before
the header became mandatory fails on its first token.  The message names the
fix rather than the token it tripped over:

```text
error[E0013]: a file must start with a module header: `module Main` for a program, `module Name` for a module
 --> scratch/program.marr:1:1
  |
1 | funct main () : {Output} () =
  | ^
  |
```

The removed `#` import selector is a syntax error with the bracket spelling in
its message, not a bare `E0013`:

```text
error[E0013]: `#` is no longer accepted in an import; write `import Base [map]`
```

The same help rewrites `import Base#map as transform` to
`import Base [map as transform]` and `import Base#funct map` to
`import Base [funct map]`.  A wildcard that is mixed with names, kinded, or
written after a scope alone is rejected with the form it should take.

## 11.2. Modules and imports

Imports are resolved before the type checker runs, so a mistake about a file is
reported by the loader: there is no code, and the position is the `import` line
(or the export name) that is wrong.  The renderer quotes the file the import is
in, and the notes say what to do next.

```text
error: cannot find the module `numders`
 --> scratch/main.marr:3:1
  |
3 | import numders
  | ^^^^^^^^^^^^^^
  |
  = looked for: scratch/numders.marr, ./numders.marr, app/marr/numders.marr, app/numders.marr
  = also checked the standard library compiled into this executable
  = did you mean `numbers`?
```

The suggestion is computed from the modules that are actually on disk, not
from the paths that were tried: a path list repeats the spelling that failed.
The standard-library note is the built-in note above when the whole standard
library is available; with a `morko.lock` it instead says that the lock pins no
standard-library package, or names the versions the lock pins.

The cases the loader reports:

| Situation | Message |
|-----------|---------|
| a module is not on disk | ``cannot find the module `a` ``, with the list of paths tried and the standard-library or lock note |
| a name the export list names is unknown | ``` `f` is not declared or imported here, so it cannot be exported ```, with the names the module does have |
| a name the import list names is unknown | `` `f` is not offered by the module `a.marr` ``, with the names the source does offer |
| an import list names the wrong kind | ``` `f` is a function in a.marr, not a type ```, with the advice to write the kind it is |
| an export list names the wrong kind | ``` `f` is a function here, not a type ```, with the advice to write the kind it is or drop the kind and rename it with `as` |
| an import names a native module that is not there | ``there is no native module `Nosuch` ``, with the list of native modules |
| two imports bring one name | ``two imports bring `f`: a.marr (a function) and b.marr (a function)``, with the advice to rename one |
| a file that is run is not `module Main` | ``` `Lib` is a library, not a program: a file that is run must say `module Main` ``` |
| a package name contains a slash | ``` a package name cannot contain `/`: write `import @tui 'widgets/' [Widgets]` ``` |
| the old package path prefix is used | ``` `tui/Tui` is not a local module; package modules use `@package` ```, with the `import @tui Tui` hint |
| a package module is missing | ``` cannot find the module `Tui` in package `tui` ```, with the path tried |
| two packages provide one module name | ``` `Widgets` names more than one imported module ```, naming the package-qualified alternatives |

A name an import list writes is a claim about another file, so the loader checks
it at the line that makes it.  Waiting for the checker to say the name is not in
scope would report the symptom three functions later; the loader knows which
file the list is about, and it reports the mistake where a reader can fix it:

```text
error: `nosuch` is not offered by the module `numbers.marr`
 --> main.marr:3:13
  |
3 | import numbers [funct nosuch]
  |             ^^^^^^^^^^^^
  |
  = it offers: one
```

Two imports of *different* namespaces do not clash: a function and a type may
share a name, exactly as two declarations of one file may.  Only two values, or
two types, of one name are an error, and `as` is the way out.  A table entry is
therefore a list: one spelling, one declaration per namespace.

The kind a list writes chooses the namespace.  A bare name brings every
declaration of that spelling, and `[type f]` or `[funct f]` asks for one of
them.  A kind that the source does not have there is a mistake about the kind,
not about the spelling, and the note says which one the source has:

```text
error: `cell` is not offered by the module `func.marr`
 --> main.marr:3:11
  |
3 | import func [type cell]
  |           ^^^^^^^^^
  |
  = `cell` is a function in func.marr, not a type
```

Shadowing follows the same rule: a file's own `funct f` wins over an imported
`funct f`, but an imported `type f` still arrives, because a use tells the two
apart by position.

An enumeration carries its constructors.  Naming `enum Colour` in an export or
import list names `Red` and `Green` too.  Repeating a constructor in the list
is the same declaration twice, not a clash.  `as` renames the type only —
`enum Colour as Shade` makes `Shade` the spelling in signatures while `Red`
keeps its declared name — and two enums that both have a `Red` clash unless
one of them spells the constructor out and renames it:
`[enum Shade funct Red as Crimson]`.

A rename reaches the body of the declaration, not only its table entry: the
types a declaration mentions are written in the vocabulary of the module that
declares it, so an importer that writes `Shade` must not receive a constructor
or an operation that still says `Colour`.  Function and constructor schemes,
enum fields, the signatures and rows of an effect's operations, and a type or
row alias' body all take the local spelling.

A private name is not offered to an importer: a module's table holds only what
it exports.  An import that names it is told so at the import line — `` `f` is
not offered by the module `a.marr` ``, with the note `` `f` is declared in
a.marr but not exported: a module offers the names its export list names ``.
A use of a name that never came through any import says the same thing, and
does not suggest the private spelling:

```text
error[E0007]: `hidden` is not in scope
  |
  = `hidden` is declared in `Numbers` but not exported
```

A file without an export list offers its own declarations only; there are no
implicit re-exports.  A module that wants an importer to see a name it
imported, native or not, names it in an export list.

The entry point is the only `main` that runs.  A library may declare one; the
interpreter calls the `main` of the module named on the command line.

## 11.3. Suggestions

An unknown name is often a typo, so the checker looks for a name that is close
to the one it could not resolve and appends a note when it finds one:

```text
error[E0007]: `coutner` is not in scope
 --> app/marr/x.marr:3:8
  |
3 |   sayn coutner
  |        ^^^^^^^
  |
  = coutner
  = sayn coutner at app/marr/x.marr:3:3
  = did you mean `counter`?
```

The distance is the optimal string alignment distance: insertions, deletions,
substitutions and transpositions of adjacent characters, where a transposition
counts as one edit (`lenght` → `length` is one, not two).  A candidate is
offered when its distance is at most `max 1 (length / 3)`, so a typo in a long
identifier may be further away than one in a short one.  At most three
candidates are collected, nearest first.

The note is deliberately quiet:

- nothing is suggested when the nearest candidate is beyond the threshold;
- nothing is suggested when two candidates are equally close, because picking
  one of them by the order of a `Map` would teach the wrong name;
- the name itself is never suggested.

Suggestions are produced for these kinds of mistake:

| Where | Candidates |
|-------|------------|
| a value (`E0007`) | every binding visible from the current scope, walking the parent scope, and the operations of the effects in scope |
| a constructor (`E0001`) | every constructor of an enumeration in scope |
| an effect named by a handler (`E0016`) | every declared effect and every native effect |
| a record field (`E0015`) | the fields of the record being projected |
| a type alias name | the declared aliases plus the built-in type names |
| a row alias name | the declared rows |

A value name that an aliased import renamed is not a typo, and a did-you-mean
would point at the wrong thing.  The import brought the declaration under the
local spelling, and the module-qualified spelling still reaches it, so the note
names that spelling instead:

```text
error[E0007]: `identify` is not in scope
  |
  = write `Lib::identify`: the import renames it
```

A name that the file imported only into the qualified table is not a typo
either.  The note names one qualified spelling and the two ways to bring the
name into the unqualified scope:

```text
error[E0007]: `one` is not in scope
  |
  = `one` is imported qualified only: write `Numbers::one`, add it to an import list, or use `[_]`
```

The note is offered only for a name the file actually imports; a name that
never came through any import gets the ordinary did-you-mean, if one is close.

The first four keep the name and add a note.  The last two cannot: an unknown
type or row name has no sensible meaning, so it is rejected at elaboration,
with the hint in the message itself:

```text
error: unknown type 'Prise'; did you mean `Price`?
error: Unknown row alias: Mutatoin; did you mean `Mutation`?
```

An unknown type name uses a stricter rule, because a program may legitimately
name a type that it does not declare (an opaque type).  A type suggestion is
reported only when the name is at least four characters long, exactly one edit
from a known name, and that name is the unique candidate at that distance;
`Prise` next to `Price` is a typo, while `Foo` next to `Food` is left alone and
stays opaque.  A type name that is not close to anything also stays opaque and
fails later at unification.  A row alias name does not have that excuse: it
uses the ordinary suggestion threshold and tie rule above (`Mutatoin` next to
`Mutation` is offered by the same `max 1 (length / 3)` test and tie
suppression), and the hint becomes part of the elaboration error.

## 11.4. Runtime diagnostics

A program that type-checks can still fail while it runs, and those failures go
through the same renderer: a code, a position and a caret run.  The position is
the innermost expression being evaluated when the failure is raised: the call
that divided or performed `error`, not the statement around it and not the
callee's declaration.  A tail call keeps its position too, so a function whose
whole body divides by zero still names the division.  The interpreter and the
compiled TROLL program report the same position and the same diagnostic bytes.

Two codes are expected of a well-typed program:

- `E0020` — the program itself failed.  An uncaught failure through the effect
  `Error`: `error`, a failed `assert`, a zero divisor of `/` or `%`, `head` or
  `tail` of an empty array, an invalid `chr` or failed `parse`, or a `File`,
  `Net` or `System` failure reported through `Error`; a failure outside any
  handler: a zero divisor of the pure `quot` or `rem`, a non-finite `Float`
  passed to `to_int`, `floor`, `ceil`, `round` or `trunc`, or reversed bounds
  of the native `random_int`; or a value or constant that needs itself (including an initialization cycle):
  `val y = + x 1; x := + y 1` makes the two cells wait for each other.  The
  interpreter reports the cycle at the delayed expression instead of spinning
  forever ([chapter 9](09-evaluation.md)).
- `E0019` — the program exhausted memory: the Haskell heap or the stack.  The
  position is the body of `main`, since the exhaustion is not tied to a node.

The `Input` operations are an expected source of uncoded runtime diagnostics:
`read_string`, `read_int`, `read_float` and `read_boolean` report end of input
or an input failure without a code, the three parsing readers report a line
that does not parse without a code, and `read_all_lines` reports an input
failure without a code.  Any other uncoded runtime diagnostic is a defect in
the implementation: a value of the wrong shape reached a primitive, a handler
went missing, a native signature arrived as a value.

## 11.5. Diagnostic codes

| Code  | Phase | Meaning |
|-------|-------|---------|
| `E0001` | checker | an internal type error; reaching the user means a defect in the implementation |
| `E0002` | checker | a type-argument error |
| `E0003` | checker | two types cannot be unified |
| `E0004` | checker | two type arguments cannot be unified |
| `E0005` | checker | two effect rows cannot be unified, or the body performs effects the signature does not declare |
| `E0006` | checker | two effects cannot be unified |
| `E0007` | checker | a name is not in scope |
| `E0008` | checker | assignment to a `val` or `imm` binding |
| `E0009` | checker | a binding shadows another binding in the same scope |
| `E0010` | checker | a handler-related effect error, such as `resume` outside a handler clause |
| `E0011` | checker | a handler clause resumes more than once |
| `E0012` | checker | an unimplemented construct reached the checker |
| `E0013` | lexer, parser | a syntax error |
| `E0014` | checker | a duplicate definition (a function, an effect, or a handler clause) |
| `E0015` | checker | a record error (an unknown field, a non-record base, a field whose mutability changes) |
| `E0016` | checker | a handler error (an operation the effect does not declare, a missing or repeated clause, a marker effect such as `Var` that has no operations, a foreign effect that only the runtime handler provides, or an effect declared with no operations) |
| `E0017` | checker | an application or arity error (`with` arguments, an effect parameter list, a non-function head) |
| `E0018` | checker | an inference limitation (an occurs check, an escaping rigid variable, a failed instantiation, a forbidden effect in a constrained row, an operation name provided by two effects in the same row), `rec` on a `var` or `imm`, the one-release migration diagnostic for an annotated self-mention without `rec`, or a `module val` type that is not first-order data |
| `E0019` | runtime | the program exhausted memory (the heap or the stack), reported at the body of `main` |
| `E0020` | runtime | the program itself failed: an uncaught failure through the effect `Error` (including `error`, a failed `assert`, a zero divisor in `/` or `%`, `head`/`tail` of an empty array, an invalid `chr` or failed `parse`, a `File`/`Net`/`System` failure, a C scalar integer conversion out of range, or a runtime `using` close failure on normal exit), a zero divisor in `quot`/`rem`, a non-finite `Float` converted to `Int`, reversed bounds of the native `random_int`, or a value or constant that needs itself (including an initialization cycle) |
| `E0021` | checker | a `match` does not cover every value of its subject's type |
| `E0022` | configuration, CLI | a configuration file is invalid (it cannot be read, is not valid Av, has an unknown or duplicate key, a `foreign` section in the user layer, a duplicate or malformed `foreign.allow`/`foreign.libs` entry, or a value has the wrong type), or the command line names an unknown warning group or malformed `--allow-foreign` |
| `E0023` | artifacts | an interface file is invalid or stale: it cannot be read, its `formatVersion` is not supported, or it does not match the source |
| `E0024` | artifacts, VM | a BAMSE archive is invalid or stale: it cannot be read, its `formatVersion` is not supported, its sections or tables are inconsistent, or it does not match the source or the compiler |

Codes are stable identifiers for the `0.3.0` line: a code keeps its meaning
across releases, and a new condition receives a new code rather than reusing
an existing one.

### Foreign and FFI diagnostics

A `foreign` declaration is checked statically against the project allowlist
and manifest.  The static messages name the logical library: it is denied by
`foreign.allow` and the command line, missing from `foreign.libs`, or declares
an ABI different from the compiler's FFI ABI version (1 in `0.3.0`).  A
foreign operation with a type outside the boundary allowlist (for example
`Int`, `Float`, a record, an enum, a pair outside the tuple argument or an
effectful callback) is rejected with a checker type error; `Int`/`Float`
messages point at the explicit `FFI` conversion.  A `close` that is not an
operation of a foreign effect of the same library, does not take exactly one
parameter of the handle type, or matches more than one visible foreign effect
of that library, is rejected at the declaration (the last as an ambiguous
release operation).

Run-time FFI failures are diagnostics with the call position: a missing file,
a load failure, a missing C symbol, a stale or mismatched handle, invalid
UTF-8 returned as `String`, a null buffer with non-zero length, or a callback
boundary error.  They are not catchable through the `Error` effect; the one
exception is a runtime failure of a `using` close on a normal exit, which is
raised as an ordinary `Error` so a handler can catch it, while a body error
wins over a close failure and remaining closes still run first.  A non-zero
value returned by the close operation is discarded, not treated as failure.

## 11.6. Warnings and uncoded errors

Warnings are not in the code table: the opt-in unused-binding warnings
configured under `warnings.unused` (or with `--warn` / `--no-warn`) carry no
code, print `warning: ...` to standard error, and never fail a check, run,
test or build.  The ten warning groups and their scope are specified in
[chapter 12](12-cli.md) §12.5.

Errors raised by the elaborator (the phase between the parser and the type
checker) carry a message but no code: they are about the shape of the program
rather than about types.  They still go through the same renderer, and their
`Show` instance prints the user-facing message instead of a constructor.

The loader's module and import errors and the package tool's `morko` errors
also carry no code ([chapter 12](12-cli.md), [chapter 13](13-artifacts.md)
§13.6); their position, quoted line and notes are the actionable part.  A
configuration, interface or archive error carries `E0022`, `E0023` or `E0024`
respectively.

## 11.7. Example

The following complete program is rejected at compile time with `E0003`; the
error code and message are checked in CI from
`app/marr/reference/11-diagnostics.err`.

```marr
module Main
import @native Numbers [+]
import @native Output [sayn]

//| `+` needs two `Int`s; `'one'` is a `String`.
funct main () : {Output} () = sayn (+ 1 'one')
```
