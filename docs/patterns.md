# First-class patterns

Status: design for `0.5`; the grammar and the reading below are settled unless
they appear under "Still open".  `pattern_def` may appear at the top level and
the anonymous form is a literal `${...}`.

## Grammar

```marr-ebnf
environment:
  '{' (int | float | string | Name)* '}' ;   // strict environment

pattern_literal:
  '${'
    type_params?
    (
      Name ':' type
      (
        ';'           // environment type (E)
        ('=>' type)?  // extracted type (R)
      )?
      '='
    )?
    (pattern | primitive_clause)
    ('if' exp)?
    (
      '=>' environment  // environment value
      ('then' exp)?     // extracted value
    )?
  '}' ;

pattern:
  ...
  | pattern '<-' (Name | path_expr)               // extract_pattern
  | (Name | path_expr) '{' (Name* | '_') '}'      // declared_pattern
  ... ;

pattern_def:
  'pattern'
  Name
  type_params?
  ':' type      // input (I)
  ('as' Name)?  // the original value
  (
    ';' type      // environment type (E)
    ('=>' type)?  // extracted type (R)
  )?
  '='
  (pattern | primitive_clause) ('|' (pattern | primitive_clause))*
  ('if' exp)?
  (
    '=>' environment
    ('then' exp)?
  )?
  'end' ;
```

`primitive_clause` is the literal alternative of the match grammar:
`'|' (int+ | float+ | string+)`.  A literal has exactly one alternative; only
`pattern_def` has the `|` list.  In a literal the inner `pattern` may itself
use `|->` and `<-|`.

A pattern uses the same three parameter groups as every other declaration:
`[T1 ... Tn]` for types and `{E1 ... En | R1 ... Rn}` for effects and rows.
In the `ilyn` schema these are `vars: {types, effects, rows}`; the 0.2.5.0
schema has no pattern declarations yet, while a value scheme may already bind
effects and rows.  The forms are

```text
${[T1 ... Tn] {E1 ... En | R1 ... Rn} a : T; E => R = ...}
pattern Pat [T1 ... Tn] {E1 ... En | R1 ... Rn} : T as a; E => R = ... end
```

Here `E1 ... En` are effect variables and `R1 ... Rn` row variables; the bare
`E` after the semicolon is the environment type, a different name.

## The type

A pattern's type is the nominal former

```text
${I; E; R}@rho
```

- `I` is the input type (`: type`);
- `E` is the environment type the pattern binds (`; type`);
- `R` is the extracted type of the `then` branch (`=> type`);
- `rho` is a pending effect row, written with `@` exactly like `[T]@R`.

The former has its own positions, so it is written directly and never as a
generic application `${...}#[...]`.  `rho` is a row, not a type argument; the
former itself does not use a general `Arg`.  User declarations use the grouped
`vars` described below.

There is no separate `View` type.  The erased public interface is the ordinary
function type

```text
I -> rho Maybe#[R]
```

with `rho` a row variable, produced by a stdlib function:

```text
view : ${I; E; R}@rho -> I -> rho Maybe#[R]
```

`view` is an ordinary stdlib name, not a keyword.  `E` is hidden in the closure
that `view` returns, so the erased type never mentions it and no existentials
are needed.  Even though the view discards `E`, applying it still forces the
environment: the environment is strict, and its effects are already part of
`rho`.  Dispatch over heterogeneous patterns uses an array of
`I -> rho Maybe#[R]`.

`TypeArg` gains the row fields that `Typ` already has, so it is `Typ` minus
`forall`.  This is not a new sort: it is needed because `Maybe#[R]` must accept
an `R` that carries a pending row (for example `then xs` where
`xs : [Int]@Read`).  `forall` stays forbidden in `TypeArg`, so the predicative
HRP rules are unchanged.  A pattern whose `R` contains a `forall` therefore has
no `view`; that is consistent with the general rule that a type containing a
`forall` cannot be a type argument.

The parameter groups are the same `vars` as in a scheme: `types`, `effects`,
`rows`.  A user type may be parameterized by an effect or a row
(`type Box[T] {E | r} = ...`), and a use supplies the groups in that order:
`Box#[Int]{State | rho}`.  The parameter is an effect or a row because of its
group, not because of a general `Arg`; full application only.

## Reading

- `${...}` is a type in type position and a literal pattern in term position;
  the parser picks by position, as with `[T]` and `[e]`.  The type is
  `${I; E; R}@rho`; a literal starts
  `${ [type_params] [a : I; E => R =] ... }`.
- A pattern matches `I`.  On success it binds its environment to a value of
  type `E` and, if it has a `then` branch, yields a value of type `R`.
- `R = Nothing` when there is no `then`; `E` defaults to the full environment
  of the pattern, that is, the tuple of every name the pattern binds.
- `=> { x y }` is a strict projection of the whole environment onto the
  selected bound names: the values of `x` and `y`, forced into a tuple whose
  type is the declared `E`.  Arity above two nests pairs.  `{ _ }` (and `_`
  in a declared pattern) ignores the whole environment.
- `then e` is the extracted branch; it runs after the environment is forced.
- In a `pattern_def`, `as a` names the original matched value inside the
  pattern.  In a literal, the leading `Name : type` is the same binder; `type`
  is `I`.
- `p <- name` runs the named pattern `name`, takes its `then` value and matches
  `p` against that value.  The right side is a `Name` or `path_expr`, never an
  arbitrary literal.
- `name { x y }` applies the named pattern and binds its environment
  positionally to `x` and `y`; the arity must match `E`.  `name { _ }` ignores
  the environment.
- `primitive_clause` is the literal alternative, as in `match`: `| 1`,
  `| 'ok'`, and so on.  It behaves like the corresponding literal pattern.
- Alternatives of a `pattern_def` must bind the same names.  If exhaustiveness
  cannot be proven statically, a syntactic catch-all is mandatory.
- A named pattern is a normal value: when its type is `forall`-free it can be
  stored, passed, put in data and used wherever `${I; E; R}@rho` is expected.
  `pattern_def` is the top-level declaration form; `${...}` is the anonymous
  value form.
- Patterns take the same three parameter groups (`vars`): types, effects and
  rows.  The surface is `[T] {E | r}`.

## Still open

- whether a literal or a definition may annotate `rho` explicitly, or it is
  always inferred from the body;
- what an `int`, `float` or `string` entry means in an `environment` value,
  which is otherwise a projection of names;
- the exact layout of an `E` above two components (right-nested pairs is the
  current reading);
- whether the single trailing `if exp` guards the whole `pattern_def` or each
  alternative;
- the exact surface form of the effect and row argument groups in a use
  (`T#[...]{E | rho}`, `T{E | rho}`, `T{| rho}`);
- the eliminator of a pattern value that `view`, `<-` and `name { ... }` use:
  application of the pattern itself or a primitive `match`;
- the precise exhaustiveness algorithm and its interaction with
  `primitive_clause` and guards.
