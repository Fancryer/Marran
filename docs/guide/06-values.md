# Values, literals and types

A Mårran program is made of values, and every value has a type.  This chapter
reads the literals the language spells directly and shows the type of each
one.  Declarations, functions and the larger aggregates follow in the next
chapters.

## 1. The base types

| Type | Values | Literal |
|---|---|---|
| `Int` | whole numbers, without a bound | `5`, `1_000`, `0xCAFEBABE`, `-1`, `-0x10` |
| `Float` | decimal floating-point numbers | `5.324`, `3512e-7`, `-3.5` |
| `String` | text | `'hello'`, `'tab:\there'` |
| `Boolean` | truth values | `true`, `false` |
| `()` | the single unit value | `()` |
| `(A, B)` | a pair | `(1, 2)` |

An `Int` is arbitrary precision.  It is not a machine word: the compiler does
not wrap at 64 bits, and `* 999999999999999 999999999999999` prints
`999999999998000000000000001` exactly.  A negative literal spells the sign as
part of the literal: `-1`, `-3.5` and `-0x10` have no space after the minus.  A
minus
followed by a space, as in `- 1`, is the ordinary `-` operation partially
applied to `1`.

A `Float` is a decimal floating-point number.  Finite values are exact
decimals, not binary IEEE 754: `+. 0.1 0.2` prints `0.3`, not
`0.30000000000000004`.  Dividing by a finite non-zero value keeps fifteen
decimal places; a zero divisor follows IEEE division and gives `Infinity` or
`NaN`, both of which are ordinary values that print by name.  There is no
implicit conversion between `Int` and `Float`; `+` is integer addition and
`+.` is float addition.

`String` literals use single quotes.  The escapes are `\n`, `\t`, `\r`, `\\`
and `\'`; a backslash before any other character stays two characters.  A
`Boolean` has the aliases `⊤` and `⊥`, but the guide uses `true` and `false`.

### 1.1 C scalar types

The foreign boundary has eleven distinct scalar types: the signed integers
`CInt8`, `CInt16`, `CInt32`, `CInt64`, the unsigned integers `CUInt8`,
`CUInt16`, `CUInt32`, `CUInt64`, `CSize`, and the IEEE floats `CFloat` and
`CDouble`.  They are not `Int` or `Float`: convert explicitly with the `FFI`
module, for example `cint32_of_int : Int -> {Error} CInt32` and
`int_of_cint32 : CInt32 -> Int`, `cdouble_of_float : Float -> {Error}
CDouble` and `float_of_cdouble : CDouble -> Float`, with the analogous names
for every scalar.  An integer conversion outside the target range performs
`Error`; float conversions accept every `Float` value and round to the chosen
IEEE type.  A `foreign` effect uses these types directly at the C boundary;
`Int` and `Float` cannot cross it without a conversion.

## 2. The literals in a program

The example prints one value of each base type:

```marr
--8<-- "app/marr/guide/06-values/literals.marr"
```

Run it:

```marr-sh
marran-exe run literals.marr
```

```text
--8<-- "app/marr/guide/06-values/literals.out"
```

The underscores in `1_000` are separators and do not change the value.  The
hexadecimal literal is an `Int` as well; `0xCAFEBABE` is `3405691582` in
decimal.  `3512e-7` is the float `3.512e-4`: an exponent without a decimal
point still makes a `Float`.  The tab in the string is a real tab, and the
escaped quote is a quote rather than the end of the literal.

A pair is written with parentheses and a comma.  `(1, 2)` has type
`(Int, Int)`; the two components do not have to share a type.

## 3. Annotations

Most of the time the checker infers the type.  An annotation states it
explicitly:

```marr
val n : Int = 5;
val f = 2.5 : Float;
```

The first form annotates the binding; the second annotates the expression.
The colon before the type is optional in a binding (`val n Int = 5` is the
same), and the annotation is checked against the inferred type rather than
trusted.  A mismatch is a type error, not a silent conversion.

Annotations matter most at the boundary of a function: the parameter and
result types are part of its interface, and the checker uses them to type
callers before it sees the body.  Chapter 8 covers function signatures.

## 4. Values are immutable

`val` introduces a name for a value and never changes it.  `var` introduces a
mutable binding and is covered in chapter 9.  Even an array or a record is a
value: the collection functions return a new array rather than modifying the
argument in place.

`show` turns any value into text, using the same rendering as `sayn`:

```marr
sayn (show [1, 2, 3]);   //| [1, 2, 3]
sayn (show true);        //| true
```

The exact rendering of aggregates is the one chapter 10 and chapter 12 use
for records and arrays.  A function prints as `<lambda>`; a value that has not
been read yet is not something a program should print.

## 5. Next

Chapter 7, *Bindings, scope and blocks*, gives names to values and explains
where those names are visible.
