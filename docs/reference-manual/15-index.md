# 15. Index

Status: normative for release `0.3.0`.

This index is maintained from the chapters of the reference manual.  A term or
syntax form links to the chapter that defines it; a diagnostic code links to
[chapter 11](11-diagnostics.md) §11.5.

## 15.1. Diagnostic-code index

| Code | Subject | Chapter |
|---|---|---|
| `E0001` | internal type error / constructor suggestion | [11](11-diagnostics.md) §11.3, §11.5 |
| `E0002` | type-argument error | [11](11-diagnostics.md) §11.5 |
| `E0003` | types cannot be unified | [11](11-diagnostics.md) §11.5 |
| `E0004` | type arguments cannot be unified | [11](11-diagnostics.md) §11.5 |
| `E0005` | effect rows cannot be unified / undeclared effect | [8](08-effects.md) §8.6, [11](11-diagnostics.md) §11.5 |
| `E0006` | effects cannot be unified | [8](08-effects.md) §8.6, [11](11-diagnostics.md) §11.5 |
| `E0007` | name not in scope / value suggestion | [4](04-names.md) §4.4, [11](11-diagnostics.md) §11.3 |
| `E0008` | assignment to `val` or `imm` | [4](04-names.md) §4.5, [6](06-expressions.md) §6.3 |
| `E0009` | same-scope shadowing | [4](04-names.md) §4.4 |
| `E0010` | handler-related effect error | [8](08-effects.md) §8.3 |
| `E0011` | handler clause resumes more than once | [8](08-effects.md) §8.3 |
| `E0012` | unimplemented construct | [11](11-diagnostics.md) §11.5 |
| `E0013` | syntax error | [2](02-lexical.md), [3](03-grammar.md), [11](11-diagnostics.md) §11.1 |
| `E0014` | duplicate definition or handler clause | [7](07-declarations.md) §7.1, [8](08-effects.md) §8.3 |
| `E0015` | record error / field suggestion | [5](05-types.md) §5.6, [6](06-expressions.md) §6.2, [11](11-diagnostics.md) §11.3 |
| `E0016` | handler error / effect suggestion | [8](08-effects.md) §8.3, [11](11-diagnostics.md) §11.3 |
| `E0017` | application, arity or `with` error | [5](05-types.md) §5.7, [6](06-expressions.md) §6.1 |
| `E0018` | inference limitation | [4](04-names.md) §4.6, [5](05-types.md) §5.8 |
| `E0019` | memory exhaustion | [9](09-evaluation.md) §9.9, [11](11-diagnostics.md) §11.4 |
| `E0020` | program failure / cycle | [9](09-evaluation.md) §9.5, §9.9, [11](11-diagnostics.md) §11.4 |
| `E0021` | non-exhaustive `match` | [6](06-expressions.md) §6.6, [11](11-diagnostics.md) §11.5 |
| `E0022` | invalid configuration or warning group | [12](12-cli.md) §12.4, §12.5 |
| `E0023` | invalid or stale `ilyn` interface | [13](13-artifacts.md) §13.2 |
| `E0024` | invalid, stale or unsupported BAMSE archive | [13](13-artifacts.md) §13.3 |

Loader, `morko` and elaborator errors carry no code; see
[11](11-diagnostics.md) §11.2, §11.6 and [13](13-artifacts.md) §13.6.

## 15.2. Syntax index

| Form | Where | Grammar or rule |
|---|---|---|
| `module Name` and export list | [4](04-names.md) §4.3, [7](07-declarations.md) §7.1 | [3](03-grammar.md) §3.1 |
| `import name [...]`, `as` and `[_]` | [4](04-names.md) §4.3 | [3](03-grammar.md) §3.1 |
| `import @native` | [4](04-names.md) §4.3, [10](10-standard-library.md) | [3](03-grammar.md) §3.1 |
| `import @package Module` and `import @package` | [4](04-names.md) §4.3, [13](13-artifacts.md) §13.5 | [3](03-grammar.md) §3.1 |
| `Module::Name` and `package::Module::Name` qualified names | [2](02-lexical.md) §2.2, [4](04-names.md) §4.2 | [3](03-grammar.md) |
| Line comment `//|`, block comment `/| ... |\` | [2](02-lexical.md) §2.1 | [3](03-grammar.md) §3.1 |
| Integer, float, string literals | [2](02-lexical.md) §2.4 | [3](03-grammar.md) §3.4 |
| Keywords and reserved tokens | [2](02-lexical.md) §2.3 | — |
| `type Name [params] = type` | [7](07-declarations.md) §7.2 | [3](03-grammar.md) §3.2 |
| `opaque type Name [params] = type` | [5](05-types.md) §5.2, [7](07-declarations.md) §7.7 | [3](03-grammar.md) §3.2 |
| `foreign 'lib' effect E ... end` | [7](07-declarations.md) §7.8, [8](08-effects.md) §8.2 | [3](03-grammar.md) §3.2 |
| `foreign 'lib' type Name close` | [5](05-types.md) §5.2.1, [7](07-declarations.md) §7.8 | [3](03-grammar.md) §3.2 |
| `using name = acquire in body` | [6](06-expressions.md) §6.7, [9](09-evaluation.md) §9.11 | [3](03-grammar.md) §3.4 |
| C scalar types `CInt8`..`CDouble` | [5](05-types.md) §5.1, [10](10-standard-library.md) §10.2.19 | [3](03-grammar.md) §3.3 |
| `enum Name [params] | Case ...` | [7](07-declarations.md) §7.3 | [3](03-grammar.md) §3.2 |
| `effect Name ... end` | [7](07-declarations.md) §7.4, [8](08-effects.md) §8.2 | [3](03-grammar.md) §3.2 |
| `row Name [params] = effect-row` | [7](07-declarations.md) §7.5 | [3](03-grammar.md) §3.2 |
| `funct name [T] {| R} (...) : ... = block` | [7](07-declarations.md) §7.6 | [3](03-grammar.md) §3.2 |
| `module val name : T = expr` | [7](07-declarations.md) §7.9 | [3](03-grammar.md) §3.2 |
| Type application `Name#[...]` | [5](05-types.md) §5.3 | [3](03-grammar.md) §3.3 |
| Function type `A -> B`, `A -> {E} B`, ``A -> `R B`` | [5](05-types.md) §5.4 | [3](03-grammar.md) §3.3 |
| Pending row `@` on an aggregate | [5](05-types.md) §5.5 | [3](03-grammar.md) §3.3 |
| Record type `#{val x : T}` | [5](05-types.md) §5.6 | [3](03-grammar.md) §3.3 |
| Array type `[T]`, pair type `(A, B)`, unit `()` | [5](05-types.md) §5.1 | [3](03-grammar.md) §3.3 |
| `forall` in an annotation | [5](05-types.md) §5.7 | [3](03-grammar.md) §3.3 |
| `with` type/effect arguments | [5](05-types.md) §5.7 | [3](03-grammar.md) §3.4 |
| Application, operator precedence, backticks | [6](06-expressions.md) §6.1 | [3](03-grammar.md) §3.4 |
| Array and pair expressions | [6](06-expressions.md) §6.2 | [3](03-grammar.md) §3.4 |
| Record literal and update | [6](06-expressions.md) §6.2 | [3](03-grammar.md) §3.4 |
| Record projection `r@x` and path `r@a@b` | [6](06-expressions.md) §6.2, [4](04-names.md) §4.2 | [3](03-grammar.md) §3.4 |
| Lambda `{ params [: T] = block }` | [6](06-expressions.md) §6.3 | [3](03-grammar.md) §3.4 |
| Block `( stat ; ... )`, `val`, `var`, `imm`, `let` | [4](04-names.md) §4.5, [6](06-expressions.md) §6.3 | [3](03-grammar.md) §3.6 |
| Assignment `x := e` and path assignment `r@a := e` | [4](04-names.md) §4.5, [9](09-evaluation.md) §9.4 | [3](03-grammar.md) §3.6 |
| `if ... then ... else ...` | [6](06-expressions.md) §6.4 | [3](03-grammar.md) §3.4 |
| `let ... in ...` | [6](06-expressions.md) §6.4 | [3](03-grammar.md) §3.6 |
| `match ... to | pattern => ...` | [6](06-expressions.md) §6.4, §6.5 | [3](03-grammar.md) §3.5 |
| Patterns: wildcard, variable, literal, constructor, tuple, array, record, `as`, cast, `val`, starts/ends | [6](06-expressions.md) §6.5 | [3](03-grammar.md) §3.5 |
| `under ... to ... handle ...` and `then` | [8](08-effects.md) §8.3, §8.4 | [3](03-grammar.md) §3.4 |
| Assignment operator `<-` | [2](02-lexical.md) §2.3 (reserved only) | [3](03-grammar.md) §3.1 |
| `|->`, `<-|` patterns | [2](02-lexical.md) §2.5, [6](06-expressions.md) §6.5 | [3](03-grammar.md) §3.5 |

## 15.3. Term index

| Term | Chapter or section |
|---|---|
| alias, type | [5](05-types.md) §5.2, [7](07-declarations.md) §7.2 |
| application | [6](06-expressions.md) §6.1 |
| array | [5](05-types.md) §5.1, [6](06-expressions.md) §6.2 |
| assignment, path | [9](09-evaluation.md) §9.4 |
| binding | [4](04-names.md) §4.5 |
| BAMSE archive | [13](13-artifacts.md) §13.3 |
| block | [6](06-expressions.md) §6.3, [9](09-evaluation.md) §9.3 |
| call-by-need | [9](09-evaluation.md) §9.1 |
| cell, `var` | [4](04-names.md) §4.5, [9](09-evaluation.md) §9.4 |
| conformance suite | [1](01-scope.md) §1.4 |
| constructor | [6](06-expressions.md) §6.5, [7](07-declarations.md) §7.3 |
| declaration order | [7](07-declarations.md) §7.1 |
| deprecation | [14](14-compatibility.md) §14.3 |
| diagnostic | [11](11-diagnostics.md) |
| effect | [8](08-effects.md) §8.1, §8.2 |
| effect row | [5](05-types.md) §5.4, [8](08-effects.md) §8.1 |
| enumeration | [7](07-declarations.md) §7.3 |
| exhaustiveness | [6](06-expressions.md) §6.6 |
| export | [4](04-names.md) §4.3 |
| expression | [6](06-expressions.md) |
| field mutability | [5](05-types.md) §5.6 |
| `force` | [9](09-evaluation.md) §9.7 |
| function | [7](07-declarations.md) §7.6 |
| generalization | [5](05-types.md) §5.7 |
| handler | [8](08-effects.md) §8.3, §8.4 |
| `ilyn` interface | [13](13-artifacts.md) §13.2 |
| `imm` snapshot | [4](04-names.md) §4.5, [9](09-evaluation.md) §9.6 |
| import | [4](04-names.md) §4.3 |
| keyword | [2](02-lexical.md) §2.3 |
| lambda | [6](06-expressions.md) §6.3 |
| literal | [2](02-lexical.md) §2.4 |
| `marr.av` | [12](12-cli.md) §12.4, [13](13-artifacts.md) §13.1 |
| `morko.av`, `morko.lock` | [13](13-artifacts.md) §13.4 |
| `match` | [6](06-expressions.md) §6.4, §6.6 |
| module | [4](04-names.md) §4.3, [7](07-declarations.md) §7.1 |
| name, qualified | [2](02-lexical.md) §2.2, [4](04-names.md) §4.2 |
| namespace | [4](04-names.md) §4.1 |
| native module | [4](04-names.md) §4.7, [10](10-standard-library.md) |
| package | [13](13-artifacts.md) §13.4, §13.5 |
| pair | [5](05-types.md) §5.1, [6](06-expressions.md) §6.2 |
| pattern | [6](06-expressions.md) §6.5 |
| pending row | [5](05-types.md) §5.5 |
| polymorphism | [5](05-types.md) §5.4, §5.7 |
| record | [5](05-types.md) §5.6, [6](06-expressions.md) §6.2 |
| recursion | [4](04-names.md) §4.6 |
| reserved token | [2](02-lexical.md) §2.3 |
| `resume` | [8](08-effects.md) §8.3, §8.4 |
| foreign handle | [5](05-types.md) §5.2.1, [9](09-evaluation.md) §9.11 |
| FFI conversions | [10](10-standard-library.md) §10.2.19 |
| `using` lifetime | [6](06-expressions.md) §6.7, [9](09-evaluation.md) §9.11 |
| row alias | [7](07-declarations.md) §7.5 |
| shadowing | [4](04-names.md) §4.4 |
| snapshot, `imm` | [9](09-evaluation.md) §9.6 |
| standard library | [10](10-standard-library.md) |
| `then` clause | [8](08-effects.md) §8.3 |
| type | [5](05-types.md) |
| type argument, `with` | [5](05-types.md) §5.7 |
| unification | [5](05-types.md) §5.8 |
| `val` | [4](04-names.md) §4.5 |
| `var` | [4](04-names.md) §4.5, [9](09-evaluation.md) §9.4 |
| `whnf` | [9](09-evaluation.md) §9.7 |
| warning, unused | [12](12-cli.md) §12.5 |
