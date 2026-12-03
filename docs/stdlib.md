# The standard library

The standard library has two layers.  **Native modules** are compiled into the
interpreter.  A module is imported by name and gives a program the names listed
below; an unimported name is not in scope, including the arithmetic and the
output operations.

```marr
module Main
import @native             //| every native module
import @native Numbers     //| or one at a time
import @native Output
import maybe [Maybe Some]  //| a Mårran module, by file name
```

The names of the native modules are checked against `src/Builtins.hs`; a name
added to the interpreter and forgotten in the type table, or the other way
around, is a build error rather than a surprise for a reader.  **Mårran
modules** are ordinary source files under `app/stdlib`; their sources are
embedded in the executable and imported by file name, so a downloaded binary
carries the library with it.  This page documents the interface of release
`0.2.6`.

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

An applied type in source is written `Maybe#[A]`, `Map#[K; V]` or
`List#[A]`: the brackets take the declaration's type arguments in order, and
a semicolon separates them.  A comma inside the brackets is part of a pair, as
in `Iter#[A, B]`.  For readability the signatures below write `Maybe[A]` and
`Map[K; V]`; a program adds the `#`.  The reference writes `R` or `E` for the
effect row of a callback.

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

## The Mårran modules

The modules below are source files, not part of the interpreter.  They are
imported by file name, without `@native`, and the header spells the module
with a capital:

```marr
import list                    //| list.marr declares `module List`
import iter [of_array as iter_of_array]
import prelude                 //| the types and small eliminators
```

A file next to the importer wins over the bundled copy, so a project can
replace a module without renaming it.  A selective import with `as` is the way
to keep two names that collide; the loader reports the collision rather than
choosing one.

### Ordering

```marr
import ordering [Ordering compare_int compare_float compare_string]
```

```text
compare_int    : Int -> Int -> Ordering
compare_float  : Float -> Float -> Ordering
compare_string : String -> String -> Ordering

is_lt : Ordering -> Boolean
is_eq : Ordering -> Boolean
is_gt : Ordering -> Boolean

chain   : Ordering -> Ordering -> Ordering
reverse : Ordering -> Ordering
```

`Ordering` is the enum `LT`, `EQ`, `GT`, and the constructors come with the
type.  `compare_int` and `compare_float` use the native comparisons;
`compare_string` uses `Strings.compare`, which orders by Unicode code point,
case-sensitively and without normalisation, so the result does not depend on
the locale.  `compare_float` is not total on `NaN`: a `NaN` key has no useful
order, and an ordered container with a `NaN` key is unsupported in this
release.  `chain a b` is `a` unless `a` is `EQ`, in which case it is `b`; it
orders by several fields in turn.  `reverse` swaps `LT` and `GT` and leaves
`EQ`.

`show` and `==` are structural: they print and compare `LT`, `EQ` and `GT`.

### Maybe

```marr
import maybe [Maybe Some None is_some map as map_maybe unwrap]
```

```marr
enum Maybe[T]
| None
| Some (val value T)
```

```text
is_none : Maybe[A] -> Boolean
is_some : Maybe[A] -> Boolean

map         : (A -> {R} B) -> Maybe[A] -> {R} Maybe[B]
map_or      : B -> (A -> {R} B) -> Maybe[A] -> {R} B
map_or_else : (() -> {R} B) -> (A -> {R} B) -> Maybe[A] -> {R} B

and_then : (A -> {R} Maybe[B]) -> Maybe[A] -> {R} Maybe[B]
or_else  : (() -> {R} Maybe[A]) -> Maybe[A] -> {R} Maybe[A]
flatten  : Maybe[Maybe[A]] -> Maybe[A]
filter   : (A -> {R} Boolean) -> Maybe[A] -> {R} Maybe[A]

unwrap         : Maybe[A] -> {Error} A
expect         : String -> Maybe[A] -> {Error} A
unwrap_or      : A -> Maybe[A] -> A
unwrap_or_else : (() -> {R} A) -> Maybe[A] -> {R} A

to_array : Maybe[A] -> [A]
```

`map` applies `f` to `Some x` and does not call it on `None`; the field is
lazy, so `f x` is forced only when the result is demanded.  `map_or default f`
returns the default on `None` without calling `f`; `map_or_else` takes the
default as a thunk and is the form to use when the default itself performs
effects.  `and_then` sequences a fallible step, `or_else` supplies a
replacement for `None`, `flatten` removes one layer of `Maybe`, and `filter`
turns `Some x` into `None` when the predicate is false.

`unwrap` and `expect` perform `Error`; `expect msg` uses `msg` as the message
and `unwrap` uses `cannot unwrap None`.  `unwrap_or` and `unwrap_or_else` do
not perform `Error`, because they have a default.  `to_array` is `[x]` or
`[]`.

The constructor field is named `value`; ordinary code matches with `#Some x`
and `#None`.  `show` and `==` are structural: they print and compare `Some 5`
and `None`.

### Either

```marr
import either [Either Left Right is_left is_right either map as map_either]
```

```marr
enum Either[L R]
| Left  (val value L)
| Right (val value R)
```

```text
is_left  : Either[L; R] -> Boolean
is_right : Either[L; R] -> Boolean

map          : (R -> {E} C) -> Either[L; R] -> {E} Either[L; C]
map_left     : (L -> {E} C) -> Either[L; R] -> {E} Either[C; R]
map_right    : (R -> {E} C) -> Either[L; R] -> {E} Either[L; C]
map_left_or  : C -> (L -> {E} C) -> Either[L; R] -> {E} C
map_right_or : C -> (R -> {E} C) -> Either[L; R] -> {E} C

and_then : (R -> {E} Either[L; C]) -> Either[L; R] -> {E} Either[L; C]
or_else  : (L -> {E} Either[C; R]) -> Either[L; R] -> {E} Either[C; R]
flatten  : Either[L; Either[L; R]] -> Either[L; R]

either : (L -> {E} C) -> (R -> {E} C) -> Either[L; R] -> {E} C
bimap  : (L -> {E} C) -> (R -> {E} D) -> Either[L; R] -> {E} Either[C; D]
swap   : Either[L; R] -> Either[R; L]

unwrap_left     : Either[L; R] -> {Error} L
unwrap_right    : Either[L; R] -> {Error} R
expect_left     : String -> Either[L; R] -> {Error} L
expect_right    : String -> Either[L; R] -> {Error} R
unwrap_left_or  : L -> Either[L; R] -> L
unwrap_right_or : R -> Either[L; R] -> R

to_maybe      : Either[L; R] -> Maybe[R]
to_maybe_left : Either[L; R] -> Maybe[L]
from_maybe    : L -> Maybe[R] -> Either[L; R]
```

`Either` is right-biased: `map` is `map_right`, and `and_then` continues only
on `Right`.  `map_left` and `map_right` stay available when the bias should
not be hidden.  `either on_left on_right` is the eliminator, `bimap` maps both
sides and `swap` exchanges them.  `or_else` continues on `Left`, and
`flatten` collapses `Either[L; Either[L; R]]`, which requires both error
types to be the same.

`to_maybe` keeps the right value and `to_maybe_left` the left one;
`from_maybe err` turns `None` into `Left err`.  `unwrap_*` and `expect_*`
perform `Error`; the `_or` variants return a default without effects.  The
fixed texts are `cannot unwrap Right as Left` and `cannot unwrap Left as
Right`.

The field is named `value`; `show` and `==` are structural and print `Left x`
or `Right y`.

### Prelude

```marr
import prelude
```

`prelude` re-exports the types, their constructors and the small unambiguous
eliminators in one import:

- `Maybe`, `Some`, `None`, `is_none`, `is_some`;
- `Either`, `Left`, `Right`, `is_left`, `is_right`, `either`;
- `Ordering`, `LT`, `EQ`, `GT`, `compare_int`, `compare_float`,
  `compare_string`, `is_lt`, `is_eq`, `is_gt`.

It deliberately omits `map`, `filter`, `unwrap`, `expect`, `and_then`,
`or_else` and `flatten`, because those names mean different things in `Maybe`,
`Either`, `List`, `Iter` and `Arrays`.  Import the module that owns the
meaning, with `as` when two of them meet.

### Array

```marr
import array [last find find_index index_of]
```

`array` is a facade over the native `Arrays` module.  It re-exports `alen`,
`empty`, `head`, `tail`, `map`, `filter`, `any`, `all`, `foldl`, `foldr`,
`concat`, `zip`, `at`, `take` and `drop` with their native signatures and
behaviour, and adds:

```text
last       : [A] -> {Error} A
find       : (A -> {R} Boolean) -> [A] -> {R} Maybe[A]
find_index : (A -> {R} Boolean) -> [A] -> {R} Maybe[Int]
index_of   : A -> [A] -> Maybe[Int]
```

`last xs` is `at xs (alen xs - 1)`, so an empty array performs `Error`.
`find` returns the first element that satisfies the predicate and stops
there; `find_index` returns its index; `index_of x xs` uses structural `==`.
The predicate's row is the row of the call, and a match stops the walk, so a
predicate that performs an effect pays only for the elements it visited.

Importing both `@native Arrays` (or `@native`) and `array` brings `map`,
`filter`, `foldl` and the rest twice; keep one spelling, or alias the module
whose names you do not mean.  The same applies to `list` and `iter`, which
also define `map` and `filter`.

### List

```marr
import list [List Nil Cons of_array to_array map as list_map]
```

```marr
enum List[T]
| Nil
| Cons (val x T) (val l List#[T])
```

```text
is_empty  : List[A] -> Boolean
cons      : A -> List[A] -> List[A]
singleton : A -> List[A]

head   : List[A] -> Maybe[A]
tail   : List[A] -> Maybe[List[A]]
length : List[A] -> Int

map    : (A -> {R} B) -> List[A] -> {R} List[B]
filter : (A -> {R} Boolean) -> List[A] -> {R} List[A]
foldl  : (B -> A -> {R} B) -> B -> List[A] -> {R} B
foldr  : (A -> B -> {R} B) -> B -> List[A] -> {R} B

append  : List[A] -> List[A] -> List[A]
concat  : List[List[A]] -> List[A]
reverse : List[A] -> List[A]

take : Int -> List[A] -> List[A]
drop : Int -> List[A] -> List[A]
zip  : List[A] -> List[B] -> List[(A, B)]

any  : (A -> {R} Boolean) -> List[A] -> {R} Boolean
all  : (A -> {R} Boolean) -> List[A] -> {R} Boolean
find : (A -> {R} Boolean) -> List[A] -> {R} Maybe[A]
elem : A -> List[A] -> Boolean

to_array : List[A] -> [A]
of_array : [A] -> List[A]
```

`head` and `tail` are total and return `Maybe`, so an empty list is not an
error.  `map`, `filter`, `take`, `drop` and `zip` are productive: they do not
need the whole spine.  `length`, `append`, `concat`, `reverse`, `to_array`
and `foldl` are strict in the whole spine.

`take n` with `n <= 0` is `Nil`, and `drop n` with `n <= 0` is the original
list; `iter` follows the same convention.  `zip` stops at the shorter list.
`elem` compares with structural `==`; use `set` when membership should follow
a comparator.

`filter` visits the elements from left to right, so the effects of the
predicate happen in that order.  `foldl` associates to the left and `foldr` to
the right; both carry the row of the function, and `foldr` can stop early when
the function short-circuits.  `of_array` walks the array and builds the list.
`to_array` walks the list and rebuilds the array; in this release it copies at
every step, so its cost is quadratic, not linear.

`show` and `==` are structural, so `of_array [1, 2]` prints as
`Cons 1 Cons 2 Nil` and compares element by element.

### Iter

```marr
import iter [Iter of_array repeat take to_array]
```

```marr
enum Iter[T]
| Done
| Yield (val item T) (val rest Iter#[T])
```

```text
of_array : [A] -> Iter[A]
repeat   : A -> Iter[A]

map    : (A -> {R} B) -> Iter[A] -> {R} Iter[B]
filter : (A -> {R} Boolean) -> Iter[A] -> {R} Iter[A]
take   : Int -> Iter[A] -> Iter[A]
drop   : Int -> Iter[A] -> Iter[A]
zip    : Iter[A] -> Iter[B] -> Iter[(A, B)]

to_array : Iter[A] -> [A]
foldl    : (B -> A -> {R} B) -> B -> Iter[A] -> {R} B
any      : (A -> {R} Boolean) -> Iter[A] -> {R} Boolean
all      : (A -> {R} Boolean) -> Iter[A] -> {R} Boolean
find     : (A -> {R} Boolean) -> Iter[A] -> {R} Maybe[A]
```

`Iter` is a lazy stream: `Yield x rest` carries one element and the rest of
the stream, and `Done` ends it.  `repeat x` is infinite, so it is useful only
through the productive operations; `take 3 (repeat 7)` terminates.

`map`, `filter`, `take`, `drop` and `zip` are productive.  `take n` with
`n <= 0` is `Done`, and `drop n` with `n <= 0` is the original stream; `drop`
is strict in `n` and lazy in the stream.  `zip` stops at the shorter stream.

`to_array` and `foldl` need the whole stream and diverge on an infinite one.
`any` stops at the first `true`, `all` at the first `false`, and `find` at the
first match, because `||` and `&&` short-circuit; on an infinite stream those
three terminate only when they find their answer.  A predicate's effects are
paid only for the elements the walk reaches.

`show` and `==` are structural, so a finite stream prints as
`Yield 1 Yield 2 Done`; do not use them on an infinite one.

### Map

```marr
import ordering [compare_int]
import map [Map empty singleton of_array to_array lookup insert]
```

```marr
type Map[K V] = #{
  val cmp K -> K -> Ordering;
  val m [K, V]
}
```

The value is a sorted array of pairs with no duplicate keys, plus the key
comparator.  The record is transparent in `0.2.6`: its fields are visible, and
`0.3.1` makes it opaque.  A function field has no structural `show` or `==`,
so the module exports `show` and `equal`; `show` prints the sorted array of
pairs, and `equal` compares the arrays and ignores the comparator functions.

```text
empty     : (K -> K -> Ordering) -> Map[K; V]
singleton : (K -> K -> Ordering) -> K -> V -> Map[K; V]

insert : K -> V -> Map[K; V] -> Map[K; V]
lookup : K -> Map[K; V] -> Maybe[V]
member : K -> Map[K; V] -> Boolean
delete : K -> Map[K; V] -> Map[K; V]

size   : Map[K; V] -> Int
keys   : Map[K; V] -> [K]
values : Map[K; V] -> [V]

to_array : Map[K; V] -> [(K, V)]
of_array : (K -> K -> Ordering) -> [(K, V)] -> Map[K; V]

map    : (K -> V -> {R} W) -> Map[K; V] -> {R} Map[K; W]
filter : (K -> V -> {R} Boolean) -> Map[K; V] -> {R} Map[K; V]
fold   : (B -> K -> V -> {R} B) -> B -> Map[K; V] -> {R} B

union : Map[K; V] -> Map[K; V] -> Map[K; V]

show  : Map[K; V] -> String
equal : Map[K; V] -> Map[K; V] -> Boolean
```

`empty`, `singleton` and `of_array` take the comparator; the other operations
read it from the value.  `insert` replaces the value of an existing key and
keeps the array sorted; `lookup` returns `Some v` or `None`, and `member` is
`is_some (lookup k m)`.  `delete` is a no-op for a missing key.  `keys`,
`values`, `to_array` and `fold` visit entries in ascending key order.

`of_array cmp pairs` inserts every pair, so the last duplicate wins.
`map f m` applies `f` to every value and keeps the key order; `filter p` keeps
the pairs whose predicate is true.  Both build the result through `insert`,
because the pairs must stay sorted, and the row of `f` or `p` is paid at the
call.  `fold` folds in ascending key order.

`union a b` starts from `b` and inserts the pairs of `a` that are not already
present, so `b` wins on a duplicate key and the result keeps `b`'s comparator.
When the two maps use different comparators, the result is ordered by `b`'s.

`show m` is the native `show` of the array, for example `[(1, a), (2, b)]`.
`equal a b` compares those arrays element by element, so two maps built with
different comparators are equal when their arrays happen to match.  Do not use
the native `show` or `==` on a `Map`: `show` includes the comparator field
(`#{val cmp = compare_int; val m = [(1, a)]}`) and `==` compares the function
values, so two maps with the same entries are not equal.  Use `map::show` and
`map::equal` instead; a file that imports `@native Conv` must alias them
(`import map [show as map_show, equal as map_equal]`).

The costs follow the sorted array: `empty`, `singleton`, `size` and `to_array`
are O(1); `lookup`, `member`, `insert` and `delete` are O(n); `of_array`,
`union`, `map` and `filter` are O(n²); `keys`, `values`, `fold`, `show` and
`equal` are O(n).

### Set

```marr
import ordering [compare_int]
import set [Set empty singleton of_array to_array member insert]
```

```marr
type Set[T] = #{
  val cmp T -> T -> Ordering;
  val ts [T]
}
```

`Set` is the key-only counterpart of `Map`: a sorted array of distinct values
plus the comparator.  The same transparency and the same `show`/`equal`
functions apply.

```text
empty     : (T -> T -> Ordering) -> Set[T]
singleton : (T -> T -> Ordering) -> T -> Set[T]

insert : T -> Set[T] -> Set[T]
member : T -> Set[T] -> Boolean
delete : T -> Set[T] -> Set[T]

size     : Set[T] -> Int
to_array : Set[T] -> [T]
of_array : (T -> T -> Ordering) -> [T] -> Set[T]

union        : Set[T] -> Set[T] -> Set[T]
intersection : Set[T] -> Set[T] -> Set[T]
difference   : Set[T] -> Set[T] -> Set[T]
subset       : Set[T] -> Set[T] -> Boolean

map    : (U -> U -> Ordering) -> (T -> {R} U) -> Set[T] -> {R} Set[U]
filter : (T -> {R} Boolean) -> Set[T] -> {R} Set[T]
fold   : (B -> T -> {R} B) -> B -> Set[T] -> {R} B

show  : Set[T] -> String
equal : Set[T] -> Set[T] -> Boolean
```

`insert` ignores a value that is already present, and `of_array` collapses
duplicates.  `union a b` starts from `a` and inserts every element of `b`, so
the result keeps `a`'s comparator.  `intersection a b` and `difference a b`
walk `a` and test membership in `b` with `b`'s comparator, while the result
keeps `a`'s comparator; `subset a b` checks every element of `a` against `b`
in the same way.  That is what makes the operations meaningful when the two
sets were built with different comparators.

`map cmpU f s` needs the comparator for the result type, because two distinct
inputs may map to the same value and the result must stay sorted; the
duplicate collapses.  `filter p` keeps the elements whose predicate is true,
and `fold` visits in ascending order.  Both carry the row of the function and
pay it at the call.

`show s` prints the sorted array, for example `[1, 2, 3]`.  `equal a b`
compares the arrays and ignores the comparators.  As with `Map`, the native
`show` includes the comparator field and the native `==` compares the function
values, so use `set::show` and `set::equal` when the native names are in
scope.

The costs match `Map`: O(1) for the constructors, `size` and `to_array`; O(n)
for `insert`, `member`, `delete`, `fold`, `show` and `equal`; O(n²) for
`of_array`, the set operations, `map` and `filter`.

## Effects and modules at a glance

Native modules:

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

Mårran modules:

| Module | Values or operations | Effect |
|---|---|---|
| `ordering` | `Ordering`, the three comparators, the predicates, `chain`, `reverse` | none |
| `maybe` | `Maybe`, maps, chaining, the unwraps, `to_array` | `unwrap`/`expect` perform `Error` |
| `either` | `Either`, both-side maps, chaining, `either`, `bimap`, `swap`, the unwraps, the `Maybe` conversions | `unwrap_*`/`expect_*` perform `Error` |
| `prelude` | the three types, their constructors and the unambiguous eliminators | none of its own |
| `array` | the native `Arrays` names plus `last`, `find`, `find_index`, `index_of` | `last` and `at` may perform `Error`; `find*` carry the predicate's row |
| `list` | `List`, its constructors, folds, conversions and the usual operations | callbacks carry their row |
| `iter` | `Iter`, `of_array`, `repeat` and the productive stream operations | callbacks carry their row |
| `map` | `Map` with the key comparator stored in the value | `map`/`filter`/`fold` carry the callback's row |
| `set` | `Set` with the comparator stored in the value | `map`/`filter`/`fold` carry the callback's row |

Importing a module of operations brings its effect name and its operations
together.  Importing a value module brings only names.  A selective
`import @native Numbers` is the whole module; `import @native` is every module,
which is convenient in a small program and hides the interface in a large one.
A Mårran module is a file: `import map` reads `map.marr`, and `as` keeps a name
that would otherwise collide with a native or with another module.

## Implementation note

`src/Builtins.hs` is the single list of names and modules.  `src/Scope.hs`
turns it into the type scheme a file sees, and `src/IntInterpreter.hs` gives
the same names their values and effect operations.  `Scope.nativeScope`
filters the list by the modules a file imported, so a name that was not
imported is simply not in scope for the checker; the interpreter's native
bindings sit below the program's environment and are not reachable without the
checker's permission.

The Mårran modules are the files under `app/stdlib`.  `src/StdlibSources.hs`
reads them at compile time and embeds the map in the executable;
`src/Loader.hs` consults that map only after the search on disk finds nothing,
so a project can override a module with its own file.
