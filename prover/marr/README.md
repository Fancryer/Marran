# marr

A Lean 4 development that accompanies the paper *Environment Snapshots in
Mårran: Taming Mutation under Non-Strict Evaluation*.

## Scope

The development defines the term, statement and block syntax of the core, the
mutation markers `val` / `var` / `imm`, the rewrite `freeze` on terms,
statements and blocks, the predicates that a term (statement, block) is frozen,
the bound and free names, and it **proves**:

| Theorem | Statement |
| --- | --- |
| `frozen_freeze`, `frozen_freezeTerms`, `frozen_freezeFields`, `frozen_freezeStmt`, `frozen_freezeStmts`, `frozen_freezeBlock` | `freeze` always yields a frozen object |
| `frozen_freeze_id` (and the variants for terms, fields, statements, blocks) | `freeze` is the identity on frozen objects, hence idempotent |
| `bindingsOf_freezeStmt` | freezing preserves the set of bound names |
| `frozen_fv_subset` (via `frozen_fv_aux` and its variants) | `fv (freeze t) ⊆ fv t` |

These are exactly the syntactic facts used by the paper's freeze-typing and
snapshot lemmas.

## What is *not* here

The isolation theorem, preservation, effect soundness, the consistency
invariant, the operational lemmas and referential transparency are proved on
paper (Appendix A of the paper) and are **not** mechanised. Nothing in this
development models the interpreter or the dynamic behaviour of a snapshot.

## The 0.4 prover

This development is the syntactic `freeze` fragment.  The metatheory of the
language — the small-step semantics, preservation, effect soundness,
isolation, referential transparency, the consistency invariant and the row
algebra — is the goal of the `0.4.x` Lean prover.  The scope, the open
questions and the release criteria are in `design/prover-0.4.md`.  This
README describes what is checked today, not the target.

## Building

```
lake build
```

The build was checked with `leanprover/lean4:v4.36.0-rc2` (see
`lean-toolchain`); the only axiom used by the checked facts is `propext`.
