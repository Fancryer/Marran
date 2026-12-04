# The Mårran reference manual (draft)

This page is the structure of the reference manual for release `0.2.8.3`.  It
lists the chapters and what each one will contain; the normative text is not
here yet.  The full text lands in `0.2.9.9`, and until then the chapters link
to the documents that already describe the same surface from a different
angle.

The manual is normative once complete: where it and a guide disagree, the
manual wins.  The design records under `design/` explain why a rule exists, but
they are not the specification.

## 1. Scope and conformance

What the manual specifies, which releases are covered, what a conforming
implementation must do, and how the manual treats the standard library and the
command line.  The status labels (`required`, `recommended`, `undefined`) and
the meaning of a diagnostic code will be defined here.

## 2. Lexical structure

Source encoding, line endings, whitespace, comments (`//|`), identifiers and
qualified names, keywords, literals (integer, float, string, character), and
the token rules that are not obvious from the grammar.

## 3. Grammar

The complete concrete grammar in one place: modules, imports, declarations,
types, expressions, patterns, blocks and the handler forms.  The existing
[`syntax.md`](syntax.md) is the current prose description; the manual chapter
will make the grammar normative and complete.

## 4. Names, bindings and modules

Scopes, shadowing, `val`/`var`/`imm`, the `@` path, qualified names, import
lists and `as`, native versus source modules, and the rules for recursive and
mutually recursive declarations.  [`names.md`](names.md) is the current note.

## 5. Types

Base types, arrays, pairs, functions, records, enumerations, applied types,
type variables and binders, rows, and the notation used in signatures.  The
chapter will state which types are transparent and which are opaque, and when
a type argument is written with `with`.

## 6. Expressions and patterns

Application, operators and their precedence, `if`, `match`, `let`, blocks,
record construction and update, array and pair syntax, and the pattern forms
with their coverage rules.  This is the chapter a reader will consult for
"what does this parse as".

## 7. Declarations

Functions, `funct` parameters and result types, records and their fields,
enumerations and constructors, type aliases, effect declarations, handlers,
and the module header.

## 8. Effects and handlers

Effect rows, latent rows, the built-in effects (`Input`, `Output`, `Error`,
`File`, `Env`, `Random`, `Time`, `System`, `Process`, `Net`), `under ... to ...
handle`, the `error`/`then` clauses, and the typing rules for `try`.  The
[effects chapter](guide/14-effects.md) remains the tutorial.

## 9. Evaluation dynamics

Call-by-need evaluation, sharing, `force` and `whnf`, the order in which
effects are performed, `var` cells and their events, and the meaning of a
program that does not terminate.  This chapter will also state which
observations a program may make about evaluation order.

## 10. The standard library interface

The normative interface of every native and Mårran module: names, signatures,
effects, failure convention and the stability promise.  The current
[`stdlib.md`](stdlib.md) is the descriptive version; the manual chapter will
freeze the signatures and separate stable from provisional names.

## 11. Diagnostics

The error format, source spans, the code space, the meaning of each code, and
which failures are compile-time errors rather than runtime diagnostics.
[`errors.md`](errors.md) is the current list.

## 12. Configuration and the command line

`marr.av`'s schema, the keys, their defaults and validation, and the command
line's options, exit codes and file discovery.  [`av-profile.md`](av-profile.md)
and [`cli.md`](cli.md) are the current references.

## 13. Artifacts and the Ilyn schema

The compiler's intermediate representation, the artifact layout, versioning and
the schema that tools read.  [`ilyn-schema.md`](ilyn-schema.md) is the current
description.

## 14. Compatibility and versioning

What a release may change, how deprecations work, the difference between a
language change and a library change, and the support window for the `0.2`
line.

## 15. Index

A term index, a syntax index and a diagnostic-code index, generated from the
chapters above.
