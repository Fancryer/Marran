<div class="manual-hero" markdown>
![Mårran](assets/logo/marran-wordmark-light.svg){ .manual-wordmark .manual-wordmark--light }
![Mårran](assets/logo/marran-wordmark.svg){ .manual-wordmark .manual-wordmark--dark }

<p class="manual-hero__kicker">Reference manual · Release 0.2.9.9</p>
</div>

# The Mårran reference manual

Status: normative for release `0.2.9.9`.

This manual specifies the Mårran language, its standard library, its tools and
its file formats for release `0.2.9.9`.  Where the manual and a guide
disagree, the manual wins.  The design records under `design/` explain why a
rule exists, but they are not the specification.

The manual is implementation-bound: every `required` rule holds in the
`0.2.9.9` reference implementation.  Known limitations are documented as
limitations or current discipline, not as future promises.  The only status
labels are `required` and `recommended`; the language has no `undefined` or
implementation-defined behaviour.  See [chapter 1](reference-manual/01-scope.md)
for the conformance model and the scope of the conformance suite.

## Chapters

1. [Scope and conformance](reference-manual/01-scope.md) — what the manual
   specifies, the status labels, releases covered, what a conforming
   implementation must do, and the conformance suite.
2. [Lexical structure](reference-manual/02-lexical.md) — source encoding,
   whitespace, comments, names, keywords and reserved tokens, literals and
   punctuation.  Character literals do not exist and are not planned.
3. [Grammar](reference-manual/03-grammar.md) — the complete concrete grammar:
   modules, imports, declarations, types, expressions, patterns, blocks and
   handler forms.
4. [Names, bindings and modules](reference-manual/04-names.md) — namespaces,
   qualification, scopes, shadowing, `val`/`var`/`imm`, modules, exports,
   imports and recursion.
5. [Types](reference-manual/05-types.md) — base types, arrays, pairs,
   functions, records, enumerations, applied types, transparency, rows,
   binders, generalization and `with`.
6. [Expressions and patterns](reference-manual/06-expressions.md) — values,
   application, aggregates, lambdas, blocks, `if`, `let`, `match`, patterns
   and exact exhaustiveness checking.
7. [Declarations](reference-manual/07-declarations.md) — module header and
   declaration order, aliases, enumerations, effects, row aliases, functions
   and the declaration summary.
8. [Effects and handlers](reference-manual/08-effects.md) — effect identities
   and rows, declarations and operations, handlers, `resume` and `then`,
   marker effects and effect checking.
9. [Evaluation dynamics](reference-manual/09-evaluation.md) — call-by-need,
   sharing, forcing, statement order, mutable cells, cycles, `imm` snapshots,
   `force` and `whnf`, effect observation and run-time failures.
10. [The standard library](reference-manual/10-standard-library.md) — the
    normative interface of every native and Mårran module.
11. [Diagnostics](reference-manual/11-diagnostics.md) — the error format,
    spans, suggestions, runtime diagnostics, the diagnostic-code table,
    warnings and uncoded errors.
12. [Configuration and the command line](reference-manual/12-cli.md) —
    commands, options, `marr.av`, layers, warnings, exit codes, `fmt`, `build`,
    `dump` and the language server.
13. [Artifacts and formats](reference-manual/13-artifacts.md) — Av profiles,
    the `ilyn` interface schema, BAMSE archives and index, and the `morko`
    package formats, caches and containment.
14. [Compatibility and versioning](reference-manual/14-compatibility.md) —
    the freeze, language versus library changes, deprecation, the support
    window, the fixed `0.3.0` plan and format-version compatibility.
15. [Index](reference-manual/15-index.md) — diagnostic-code, syntax and term
    indexes.

## Related reference pages

The descriptive pages linked below describe the same surface from a different
angle and remain useful for orientation; the corresponding chapters of this
manual are normative.

- [Syntax](syntax.md)
- [Names](names.md)
- [Standard library](stdlib.md)
- [Diagnostics](errors.md)
- [Command line](cli.md)
- [Av profile](av-profile.md)
- [Packages and `morko`](morko.md)
- [Package formats](morko-formats.md)
- [`ilyn` schema](ilyn-schema.md)
- [Known limitations and deprecations](limitations.md)
