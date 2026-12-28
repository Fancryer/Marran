# A worked program

The previous chapters introduced one feature at a time.  This chapter reads a
small expression evaluator that uses an enumeration, records, arrays,
recursion, higher-order functions and the `Error` effect in one place.

## 1. The program

```marr
--8<-- "app/marr/guide/18-capstone/calculator.marr"
```

```text
--8<-- "app/marr/guide/18-capstone/calculator.out"
```

## 2. The data type

`Expr` is an enumeration with four constructors.  `Lit` holds one `Int`; `Add`,
`Mul` and `Div` hold two `Expr` values.  The type is recursive: a field of a
constructor names the enumeration itself.  A value of `Expr` is therefore a
tree, and its depth is limited only by memory.

The `#` in `#Lit n` is the constructor pattern; the constructor expression is
plain `Lit n`.  This is the same distinction chapter 11 introduced.

## 3. Rendering and evaluation

`render` walks the tree and builds a string.  The two recursive calls appear
inside parentheses so that the result keeps the structure of the input:
`Add (Lit 2) (Mul (Lit 3) (Lit 4))` becomes `(2 + (3 * 4))`.  `show` turns an
`Int` into text; the backtick pair writes `++` infix.

`eval` walks the same tree and computes the value:

```marr
match (e) to
| #Lit n => n
| #Add l r => + (eval l) (eval r)
| #Mul l r => * (eval l) (eval r)
| #Div l r => / (eval l) (eval r)
```

Division may perform `Error`, so `eval` has the row `{Error} Int`.  Its
recursive calls do not add another effect; they repeat the one already in the
row.  A literal returns its `n`, and the arithmetic constructors combine the
results of their children.

## 4. Turning a failure into a report

`eval_text` adapts `eval` to `try`:

```marr
funct eval_text (e Expr) () : {Error} String = show (eval e)
```

It takes an extra unit argument so that it has the shape `() -> {Error} String`
that `try` expects.  `report` builds a record:

```marr
#{val source = render e;
  val result = try (eval_text e) {msg = 'error: ' `++` msg}}
```

`source` is always the rendered expression.  `result` is either the value or
the text `error: ...`; both branches are `String`, so the record has one shape
whether evaluation succeeds or fails.  This is the record's purpose: a report
is a value, and an array of reports is easy to print.

## 5. Working with the array

`exprs` is an array of three expressions.  The second divides `10 + 5` by `3`,
which is `5` because `/` truncates.  The third divides by zero, so `try`
catches the `Error` and the report says `error: division by zero`.

`map report exprs` applies the function to every element and returns an array
of records.  The next `map` prints each one:

```marr
map {r = sayn (r@source `++` ' = ' `++` r@result)} reports
```

`map` returns an array of unit values, whose elements are discarded because
the statement ends with `;`.  The final `sayn` prints the count, so the program
shows that it processed the whole input.

## 6. What to try next

Change the input array and run the program again:

```marr
val exprs = [
  Mul (Add (Lit 1) (Lit 2)) (Lit 10),
  Div (Lit 7) (Lit 2)
];
```

The output follows the same rules.  Add a `Sub` constructor, or a `Neg`, and
extend `render`, `eval` and the matching; the checker will point at every place
that needs the new constructor because the `match` must stay exhaustive.

A larger program can read the expressions from a file or from standard input,
but then the rows grow: `File` or `Input` join `Output` and `Error`, and the
`try` still removes only `Error`.  That is the intended shape: the row lists
what the program can do, and a handler removes exactly the effect it handles.

## 7. Where to go from here

- [The grammar](../reference-manual/03-grammar.md) and [lexical structure](../reference-manual/02-lexical.md) are the complete frozen surface.
- [The standard library chapter](../reference-manual/10-standard-library.md) lists every native name and
  signature.
- [Diagnostics](../reference-manual/11-diagnostics.md) explains every code, including the loader errors
  that have no code.
- [Command line and configuration](../reference-manual/12-cli.md) covers `run`, `check`, `dump`,
  the configuration file and the exit codes.
- [The editor](../guide/04-editor.md) connects the language server to VS Code.

The guide ends here, but the repository's `app/marr` directory has further
examples, and the test suite runs them all.  Reading a program and running it
is the fastest way to see how a feature behaves in this release.
