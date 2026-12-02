# The standard library

The standard library is a set of native modules.  A module is imported by name
and gives a program the names listed below; an unimported name is not in scope,
including the arithmetic and the output operations.

```marr
module Main
import @native             //| every module
import @native Numbers     //| or one at a time
import @native Output
```

The names are checked against `src/Builtins.hs`; a name added to the
interpreter and forgotten in the type table, or the other way around, is a
build error rather than a surprise for a reader.  This page documents the
interface of release `0.2.5`.

## Reading a signature

A signature is written as a curried type.  The last arrow's result may carry
an effect row.

```text
+       : Int -> Int -> Int
at      : [A] -> Int -> {Error} A
map     : (A -> B) -> [A] -> [B]
```

`Int`, `Float`, `String`, `Boolean` and `()` are the base types.  `[A]` is an
array of `A`, `(A, B)` is a pair, and `A -> B` is a function.  A capital letter
is a metavariable in this reference, not literal source; the same letter in two
positions is the same type, and the signatures omit their binder lists for
brevity.  In a program, a type variable with no binder is written with a
backtick (`` `A ``), and an effect or row variable is backticked in a row.  A
row in braces is the set of effects the call may perform.

An operation of an effect is a function whose result row names the effect:
`sayn : A -> {Output} ()`.  A caller names `Output` in its own row, or handles
it with `under Output to ... handle ...`.  The exception is the bottom handler
of `Error`, which turns an uncaught failure into a diagnostic.

## Numbers

Integer arithmetic:

```text
pred  : Int -> Int
+     : Int -> Int -> Int
-     : Int -> Int -> Int
*     : Int -> Int -> Int
/     : Int -> Int -> {Error} Int
%     : Int -> Int -> Int
neg   : Int -> Int
abs   : Int -> Int
max   : Int -> Int -> Int
min   : Int -> Int -> Int
ieq   : Int -> Int -> Boolean
ineq  : Int -> Int -> Boolean
>     : Int -> Int -> Boolean
<     : Int -> Int -> Boolean
<=    : Int -> Int -> Boolean
>=    : Int -> Int -> Boolean
```

`Int` is arbitrary precision; it does not wrap.  `pred n` is `n - 1`.  `/`
truncates toward zero (`quot`), so `-7 / 2` is `-3`, and `%` is the matching
remainder (`rem`), so `-7 % 2` is `-1`.  A zero divisor of `/` performs `Error`
and can be caught; a zero divisor of `%` is `E0020`, because `%` is declared
pure and must not turn a program mistake into a catchable effect.

Float arithmetic:

```text
+.    : Float -> Float -> Float
-.    : Float -> Float -> Float
*.    : Float -> Float -> Float
/.    : Float -> Float -> Float
%.    : Float -> Float -> Float
fneg  : Float -> Float
fabs  : Float -> Float
fmax  : Float -> Float -> Float
fmin  : Float -> Float -> Float
feq   : Float -> Float -> Boolean
fneq  : Float -> Float -> Boolean
<.    : Float -> Float -> Boolean
>.    : Float -> Float -> Boolean
<=.   : Float -> Float -> Boolean
>=.   : Float -> Float -> Boolean
to_int   : Float -> Int
to_float : Int -> Float
```

A `Float` is a decimal value, not binary IEEE 754: `+. 0.1 0.2` prints `0.3`.
`/.` rounds its quotient to fifteen decimal places.  `%.` is the truncated
remainder `x - y * truncate (x / y)`.  A zero divisor of `%.` is `E0020`; `/.`
currently returns `0.0` for a zero divisor, which a program should not rely on.
`to_int` truncates toward zero (`3.9` becomes `3`, `-3.9` becomes `-3`).
There is no implicit conversion: use `to_int` or `to_float`.

## Strings

```text
++       : String -> String -> String
slen     : String -> Int
sub      : Int -> Int -> String -> String
split    : String -> String -> [String]
join     : String -> [String] -> String
trim     : String -> String
upper    : String -> String
lower    : String -> String
contains : String -> String -> Boolean
replace  : String -> String -> String -> String
seq      : String -> String -> Boolean
sneq     : String -> String -> Boolean
compare  : String -> String -> Int
```

`++` concatenates.  `slen` counts characters.  `sub start length s` drops
`start` characters and takes at most `length`; both numbers are clamped at
zero and a slice past either end is shorter rather than a failure.

`split separator s` splits on a literal separator; an empty separator returns
`[s]` rather than splitting into characters.  `join separator parts` is the
inverse.  `trim` removes leading and trailing whitespace.  `upper` and `lower`
are Unicode case mappings.

`contains needle haystack` tests for a substring.  `replace from to s`
replaces every occurrence; an empty `from` returns `s` unchanged.  `seq` and
`sneq` compare text; `==` and `!=` from `Conv` also work on strings.

`compare a b` is the three-way order: `-1` when `a` sorts before `b`, `0` when
they are equal, `1` when `a` sorts after `b`.  The order is by Unicode code
point and case-sensitive; no normalisation is applied, so a composed accent and
a combining accent are different strings.  `Ordering.compare_string` wraps this
primitive.

## Booleans

```text
not  : Boolean -> Boolean
||   : Boolean -> Boolean -> Boolean
&&   : Boolean -> Boolean -> Boolean
and  : Boolean -> Boolean -> Boolean
^    : Boolean -> Boolean -> Boolean
nor  : Boolean -> Boolean -> Boolean
nand : Boolean -> Boolean -> Boolean
```

`||` and `&&` short-circuit: the second argument is not forced when the first
decides the result.  `and` is the same operation as `&&` under the spelling
used by the paper's examples.  `^` is exclusive or, and `nor`/`nand` are the
negated connectives.  `nor` and `nand` are not short-circuiting.

## Functions

```text
id      : A -> A
const   : A -> B -> A
flip    : (A -> B -> C) -> B -> A -> C
compose : (B -> C) -> (A -> B) -> A -> C
apply   : (A -> B) -> A -> B
curry   : ((A, B) -> C) -> A -> B -> C
uncurry : (A -> B -> C) -> (A, B) -> C
```

`id x` is `x`; `const a b` is `a` and does not force `b`.  `flip f b a` is
`f a b`.  `compose g f x` is `g (f x)`.  `apply f x` is `f x`, which is useful
when a function is a value in a pipeline.  `curry` turns a pair-taking
function into two arguments and `uncurry` does the reverse.

All of these preserve the effect row of the function they are given: a
function that prints stays effectful when passed to `flip` or `apply`, and a
pure function stays pure.

## Arrays

```text
head   : [A] -> A
tail   : [A] -> [A]
empty  : [A] -> Boolean
alen   : [A] -> Int
map    : (A -> B) -> [A] -> [B]
filter : (A -> Boolean) -> [A] -> [A]
any    : (A -> Boolean) -> [A] -> Boolean
all    : (A -> Boolean) -> [A] -> Boolean
foldl  : (B -> A -> B) -> B -> [A] -> B
foldr  : (A -> B -> B) -> B -> [A] -> B
concat : [[A]] -> [A]
zip    : [A] -> [B] -> [(A, B)]
at     : [A] -> Int -> {Error} A
take   : Int -> [A] -> [A]
drop   : Int -> [A] -> [A]
```

`head` and `tail` are partial on an empty array, and because they are declared
pure the failure is the diagnostic `E0020`, not a catchable `Error`.  Test
with `empty` or match on `[]` when the array may be empty.

`map` preserves order and applies the function eagerly.  `filter` keeps the
elements for which the predicate is `true`.  `any` is `false` and `all` is
`true` on an empty array; both still apply the predicate to every element in
this release.  `foldl f z xs` is `f (... (f z x1) x2) ...`; `foldr` associates
from the right.  `concat` flattens one level.  `zip` stops at the shorter
array.

`at xs i` is zero-based.  An index outside the array performs `Error` with
the message `` `at`: index I is out of range for an array of N element(s) ``.
`take n` and `drop n` clamp a negative count to zero and a count past the end
to the array's length.

An array is a value: these functions return new arrays and never change the
argument.  There is no in-place append or update.

## Pairs

```text
fst : (A, B) -> A
snd : (A, B) -> B
```

A pair is written `(a, b)` and its type `(A, B)`.  A tuple pattern in `match`
or `let` destructures it; `fst` and `snd` are the function forms.

## Conversions and comparisons

```text
show  : A -> String
parse : String -> {Error} A          //| requires `with [A]`
==    : A -> A -> Boolean
!=    : A -> A -> Boolean
===   : A -> A -> Boolean
!==   : A -> A -> Boolean
```

`show` returns the text `say`/`sayn` would print for the value.  A string is
shown without quotes, so `show 'abc'` is `abc`; an array is `[1, 2]`, a pair
is `(1, one)`, a record is `#{val x = 1; val y = 2}`, and an enumeration is
`Some 5`.

`parse with [T] text` builds a `T` from text.  The type argument is mandatory;
without it the checker does not know what to build.  The supported types are
`Int`, `Float`, `Boolean`, `String`, `()`, arrays, pairs, records and
enumerations.  Text at the top level is read as a value literal:

```marr
parse with [Int] '42'                 //| 42
parse with [Float] '2.5'              //| 2.5
parse with [Boolean] 'true'           //| true
parse with [[Int]] '[1, 2]'           //| [1, 2]
parse with [(Int, String)] '(1, "one")'  //| (1, one)
parse with [P] '#{x = 1; y = "one"}'  //| a record
parse with [Maybe#[Int]] 'Some 5'     //| Some 5
```

A top-level `String` is special: unquoted text is trimmed and returned as the
string, so `parse with [String] '  hello  '` is `hello`.  Inside an aggregate a
string is quoted.  A record accepts both `x = 1` and `val x = 1`; its field
set must match the type exactly, and a missing or extra field is `Error`.  An
enumeration writes its constructor without `#`: `Some 5`, `None`.  Malformed
text, an unknown constructor, the wrong number of fields and a type variable
whose representation is unavailable all perform `Error` (`E0020` when
uncaught).

`==` compares structure: two separately built `Some 5` values are equal, and
two records with equal fields are equal.  `===` compares the values themselves,
so `=== 1 1` is `false`: the two `1` literals are two values even though they
are equal.  `!=` and `!==` are the corresponding negations.  Use `==` unless
identity is really what the program means.

## Memory

```text
force : A -> A
whnf  : A -> A
```

Mårran evaluates arguments lazily.  `force` follows a value to its complete
value, including the components of arrays, pairs, records and enumerations.
`whnf` follows only the outermost thunk, leaving the components lazy.  Both
return the same value they were given; a program needs them only when it must
control when a computation happens.

## Output

These are operations of the effect `Output`:

```text
say   : A -> {Output} ()
sayn  : A -> {Output} ()
trace : String -> A -> {Output} A
```

`say` writes the value and `sayn` writes it followed by a newline.  Both use
the same renderer as `show`: a string is written without quotes, an array as
`[1, 2]`, a pair as `(1, one)`, and an enumeration as `Some 5`.

`trace label value` writes `label: value` and returns `value` unchanged.  It
is a debugging aid; the label is ordinary text and the printed value is the
forced value, not a thunk.

A program that prints names `Output` in its row.  `main` is no exception.

## Input

These are operations of the effect `Input`:

```text
read_string  : () -> {Input} String
read_int     : () -> {Input} Int
read_float   : () -> {Input} Float
read_boolean : () -> {Input} Boolean
```

Each operation consumes one line of standard input.  `read_string` returns the
line as text, without interpreting quotes; `read_int`, `read_float` and
`read_boolean` parse the line as the corresponding literal and report a
malformed line as a run-time diagnostic.  Reading past the end of the input is
also a diagnostic (`E0020` at the program level), not an empty value.

## Random

These are operations of the effect `Random`:

```text
random_int     : Int -> Int -> {Random} Int
random_float   : () -> {Random} Float
random_boolean : () -> {Random} Boolean
random_string  : Int -> {Random} String
```

`random_int low high` is inclusive of both bounds.  `random_float` is in
`[0, 1]`.  `random_string n` returns `n` printable ASCII characters (codes 32
to 126); a non-positive length returns `""`.  The values are not reproducible
across runs; a program that needs a fixed sequence should carry its own state.

## Time

These are operations of the effect `Time`:

```text
time_ms : () -> {Time} Int
sleep   : Int -> {Time} ()
```

`time_ms` returns CPU time in milliseconds, not wall-clock time.  `sleep n`
pauses for `n` microseconds.

## Environment

These are operations of the effect `Env`:

```text
get_env : String -> {Env} String
set_env : String -> String -> {Env} ()
```

`get_env name` returns the process environment variable, or the empty string
when it is not set.  `set_env name value` changes the process environment for
the rest of the run.

## Files

These are operations of the effect `File`:

```text
read_file      : String -> {File; Error} String
write_file     : String -> String -> {File; Error} ()
append_file    : String -> String -> {File; Error} ()
file_exists    : String -> {File} Boolean
delete_file    : String -> {File; Error} ()
list_directory : String -> {File; Error} [String]
```

Paths are ordinary `String`s and are resolved by the host against the current
working directory.  `read_file` returns the whole file as text; `write_file`
replaces it; `append_file` adds to the end.  `file_exists` is total and returns
`false` for a path the system cannot inspect.  `delete_file` removes a file,
and `list_directory` returns its entries in the order the host reports.

Every operation that can fail performs `Error` as well as `File`, so a program
can catch a missing file with `try` or `under Error`.  `file_exists` and
`File` itself stay in the row even when the operation succeeds.

## System

These are operations of the effect `System`:

```text
args     : () -> {System} [String]
hostname : () -> {System} String
system   : String -> {System} Int
exit     : Int -> {System} A
```

`args ()` returns the program arguments after `--`, as an array; it is an
operation, not a constant, because reading the command line is something the
program does.  `hostname ()` returns the host name reported by the platform.

`system command` runs the command through the host shell and returns its exit
code (`0` for success).  Its standard output and standard error are captured
and discarded; only the code comes back, so use it for a command whose effect
is on the filesystem rather than for one whose text the program needs.

`exit n` ends the process immediately with code `n`.  It never returns; the
result type is the bottom type and stands for any expected result.  Code `0`
is success, and any other code is a failure as far as a shell is concerned.

## Error

```text
error  : String -> {Error} A
assert : Boolean -> String -> {Error} ()
try    : (() -> {Error | R} A) -> (String -> R A) -> R A
```

`error message` abandons the computation and performs `Error`.  Its result can
stand for any type, because it never returns.  `assert condition message`
returns `()` when the condition is true and performs `error message` when it is
false; the type charges `Error` even on the success path, because the checker
does not know the condition's value.

`try body on_error` installs a handler for `Error` around `body`.  `body` is a
function of unit returning `A`; `on_error` is a function from the message to
`A`.  A normal result comes back unchanged, and an `error` goes to `on_error`.
The `Error` label is removed from the result's row; the rest of `body`'s row
is charged to `on_error` and to the caller.  A named function of one unit
argument is the convenient body:

```marr
funct risky () : {Error} Int = / 1 0

val answer = try risky {msg = slen msg};
```

A program that writes a handler with `under Error to ... handle | error msg =>
...` gets the same effect, with the operation syntax of chapter 15.

`Error` is the only built-in effect with a bottom handler: an uncaught `error`
becomes diagnostic `E0020` and stops the program.  A program may declare its
own `effect Error`, which shadows the built-in declaration for its scope.

## Effects and modules at a glance

| Module | Values or operations | Effect |
|---|---|---|
| `Numbers` | arithmetic, comparisons, conversions | `/` may perform `Error` |
| `Strings` | text operations | none |
| `Booleans` | connectives | none |
| `Functions` | combinators | row-polymorphic |
| `Arrays` | collection functions | `at` may perform `Error` |
| `Pairs` | `fst`, `snd` | none |
| `Conv` | `show`, `parse`, comparisons | `parse` may perform `Error` |
| `Memory` | `force`, `whnf` | none |
| `Output` | `say`, `sayn`, `trace` | `Output` |
| `Input` | `read_*` | `Input` |
| `Random` | `random_*` | `Random` |
| `Time` | `time_ms`, `sleep` | `Time` |
| `Env` | `get_env`, `set_env` | `Env` |
| `File` | file operations | `File`, failures also `Error` |
| `System` | `args`, `hostname`, `system`, `exit` | `System` |
| `Error` | `error`, `assert`, `try` | `Error` |

Importing a module of operations brings its effect name and its operations
together.  Importing a value module brings only names.  A selective
`import @native Numbers` is the whole module; `import @native` is every module,
which is convenient in a small program and hides the interface in a large one.

## Implementation note

`src/Builtins.hs` is the single list of names and modules.  `src/Scope.hs`
turns it into the type scheme a file sees, and `src/IntInterpreter.hs` gives
the same names their values and effect operations.  `Scope.nativeScope`
filters the list by the modules a file imported, so a name that was not
imported is simply not in scope for the checker; the interpreter's native
bindings sit below the program's environment and are not reachable without the
checker's permission.
