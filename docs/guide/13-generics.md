# Generics and row polymorphism

A function or type does not have to be tied to one element type.  A type
parameter makes it work for every type, and a row parameter does the same for
an effect row.  This chapter writes generic functions and an enumeration, then
looks at the one built-in that needs its type argument at run time.

## 1. Type parameters

A declaration lists its type parameters in brackets:

```marr
funct identity[T] (x T) : T = x
```

`T` is a type variable.  The checker makes it rigid inside the body: `identity`
may return `x`, but it may not add one to it, because `T` might be `String`.
Each use instantiates the variable with the type of the argument:

```marr
identity 5        //| Int
identity 'text'   //| String
```

The same bracket form works on an enumeration and a type alias:

```marr
enum Box[a]
  | Empty
  | Full (val value a)

type Pair_of[T] = (T, T)
```

`Box#[Int]` and `Pair_of#[String]` supply the arguments.  Type arguments inside
`#[...]` are separated by `;`, not by commas: `Map#[Int; String]`.

## 2. The example

```marr
--8<-- "app/marr/guide/13-generics/generics.marr"
```

```text
--8<-- "app/marr/guide/13-generics/generics.out"
```

`identity` and `pair_of` are parametric: the checker knows nothing about `T`
and the interpreter keeps no type information at run time.  `pair_of true`
returns `(true, true)` because the only use of the argument is to put it in
both components.

`Box#[Int]` fixes the field type.  `Full 7` is a `Box#[Int]` because
`unwrap_or` asks for one; `Empty` is the same type by context.  The match
takes the field out with `#Full x`.

## 3. Row polymorphism

A function can also be polymorphic in its effect row.  `apply` is the smallest
example:

```marr
funct apply (f `A -> `R `B) (x `A) : `R `B = f x
```

The backtick marks a type variable, and `` `R `` is a row variable.  Reading
the signature from left to right: `f` is a function from `A` to `B` that may
perform the effects in row `R`; `apply` applies it and therefore performs `R`
as well.  When `f` is pure, `R` is empty; when `f` prints, `R` contains
`Output`.  The same function serves both:

```marr
sayn (apply {x = + x 1} 41);          //| 42
sayn (apply {x = sayn x} 1);          //| prints 1, returns ()
```

The second call is legal in a context whose row includes `Output`.  A row
variable is what lets a higher-order function pass an effect through without
naming every effect in advance.

## 4. Type arguments at a call

A normal polymorphic call infers its arguments and needs no `with`.  A built-in
that must know the type at run time is the exception: `parse` is
*type-directed*, and the type argument is written explicitly:

```marr
parse with [Int] '42'       //| 42
parse with [Float] '2.5'    //| 2.5
parse with [String] 'hello' //| hello
```

`parse` without `with` is an error: the checker cannot choose a type for the
result, and the interpreter would have nothing to build.  The type argument is
an ordinary type, so `parse with [[Int]] '[1, 2]'` and
`parse with [(Int, String)] '(1, "one")'` work as well.

`with` is also how an effect parameter is supplied to a function that declares
one.  The syntax is `f with [T] {E} ...`, where `{E}` supplies an effect
argument (not a row variable); the guide's examples use it only for
the type-directed parsers (`parse` and its `parse_text`/`parse_or` wrappers),
because every other polymorphic name infers its arguments.

## 5. `forall`

The type grammar also has an explicit `forall` form:

```marr
type Endo = forall [T] ==> T -> T
type Logger = forall [T] {E | R} ==> T -> {`E | `R} T
```

It states that a value is polymorphic in the variables it binds.  The binder
lists are plain; in the body a type parameter stays plain, while an effect or
row variable is backticked, because a bare name in a row is an effect or a row
alias.

The 0.2.5 checker binds all three groups and accepts the form in a type, but it
does not yet use such a type to type a higher-rank value; a `val` whose
annotation is `forall` cannot be inferred from an ordinary lambda.  The guide
therefore writes parametric functions and row-polymorphic functions, which are
fully supported, and treats `forall` as a declaration form for later work
rather than as a tool in this chapter.

## 6. Next

Chapter 14, *Effects and handlers*, gives effects their own declarations and
shows the first handler.
