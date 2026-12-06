# The Lean prover: mechanized metatheory at 0.4

Status: **design record**, 2026-12-06.  P1–P5 are settled; PR1–PR7 are open
and are listed in §5.  This record places the prover in the release line and
fixes what it is and what it is not.  It does not design the calculus: the
calculus is the language as documented in `docs/guide/`, and the prover must
not invent rules to make a theorem true.

## 1. Decisions

| # | Decision | Consequence |
|---|---|---|
| P1 | The object is the **metatheory of the language**, not a program verifier. | The prover proves theorems about the language; it does not check Mårran programs against contracts. |
| P2 | The tool is a **prover**: a Lean 4 proof development. | The artifact is a `lake build` target in `prover/`, not a user-facing command. |
| P3 | It is a new **0.4.x** line, starting at `0.4.0`.  First-class patterns move to `0.5.0`; the native backend moves to `0.6.0–0.7.0`; WASM/JS and Haxe stay after `1.0`. | Every release from `0.4` onward shifts by one slot. |
| P4 | It consumes the **small-step operational semantics** of `0.3.x` (N9 in `design/native-backend.md`). | One reference for the runtime and the proofs; no second calculus. |
| P5 | A failed proof or an ambiguity is a **language decision**, reported to the language owner. | The prover never changes a typing rule, an effect order or a snapshot rule to make a theorem true. |

## 2. What the prover covers

The priority is the core language as it stands after `0.3.x`:

- the declarative typing, effect and row judgments, including the row algebra
  (`welds` as the union, `lacks` as the negative primitive, ACUI rows);
- the small-step semantics: evaluation order, thunk forcing, handlers,
  one-shot `resume`, `then`, abort and the separate `Error` abort;
- `val`/`var`/`imm`, `freeze`, and the snapshot rules of
  `docs/guide/09-blocks.md`;
- the paper's Appendix A: the isolation theorem, preservation, effect
  soundness, the consistency invariant, the operational lemmas and referential
  transparency;
- type safety: preservation and progress wherever the effect discipline makes
  the statement meaningful;
- the syntactic `freeze` lemmas already checked in `prover/marr` are the base,
  not the whole.

The prover is a reference, not an implementation.  The interpreter stays the
executable reference; a disagreement between the interpreter and a theorem is
a bug or a language question, never a proof shortcut.

## 3. What it is not

- **Not a program verifier.**  `demands`/`ensures`/`unwinds` stay the runtime
  checks of `0.3.3`; the prover does not turn them into static obligations and
  does not ship a VC generator.  That was the rejected reading of “verifier”.
- **Not a verified compiler.**  `0.6.0–0.7.0` is a plain C backend; a proof
  that it preserves the semantics is translation validation, and it is later.
- **Not an extracted interpreter.**  The reference implementation remains
  Haskell (`src/Interpreter.hs`); the prover does not replace it.
- **Not a model of C, the FFI or the collector.**  Those are outside the
  calculus; where a boundary is needed it is an explicit axiom, not a silent
  assumption (PR5).
- **No user-facing command, no new syntax, no changed semantics.**  The
  artifact is a Lean development and its documentation.

## 4. Where it sits

| Release | Change |
|---|---|
| `0.3.x` | the small-step semantics, the standalone runtime and GC, compact values |
| `0.4.x` | the Lean prover: the semantics is mechanized and the metatheory is proved |
| `0.5.0` | first-class patterns and the row solver |
| `0.6.0–0.7.0` | the native backend: `0.6.0` MVP, `0.7.0` optimizing pass |
| after `1.0` | WASM/JS, then a Haxe layer if it is still wanted |

The dependencies are one-way:

- the prover needs the `0.3.x` semantics; if that semantics slips, the prover
  slips;
- the `0.5.0` row solver implements the row algebra the prover formalizes, so
  the prover can inform it and, later, the solver can be proved a refinement;
- the native backend needs the runtime from `0.3.x`, not the prover, but the
  prover is the semantic reference it is tested against;
- patterns do not depend on the prover, but the chosen order puts the prover
  first so that the language does not grow two implementations before its
  metatheory is fixed.

## 5. Open questions

**PR1. The size of the calculus.**  Core only, or the full surface after
`0.3.x`?  Records, enums, arrays, protocols and opaque handles each add
modelling work.  The likely first cut is the core plus a boundary for the
features that are not yet modelled.

**PR2. How much of the checker.**  The declarative judgments only, or also the
algorithmic matcher and the row solver?  The declarative system is the
metatheory; the algorithmic refinement is a separate theorem and may belong to
`0.5.0`.

**PR3. Where the semantics lives.**  Is the small-step semantics written in
Lean already in `0.3.x`, or only in prose, with `0.4.x` mechanizing it?  The
first is less duplicated work; the second keeps `0.3.x` smaller.

**PR4. Axiom policy.**  Today the development uses only `propext`.  Does the
metatheory need classical choice, quotients or functional extensionality, and
which of them are acceptable in the trusted base?

**PR5. The FFI and handle boundary.**  Are foreign calls, opaque handles and
the collector modelled abstractly, or excluded from the calculus with an
explicit boundary axiom?  Either way, the prover must not claim a theorem
about C.

**PR6. A failed theorem.**  Which outcome is it: a bug in the interpreter, a
gap in the prose, or a language change?  The process has to name the owner of
that decision before the first failure, not after it.

**PR7. The definition of done.**  Is `0.4.x` done when the Appendix A list is
checked, or when a fixed list of theorems and their dependencies is?  The
release criterion needs a concrete list.

## 6. Milestones

1. **M0 — the calculus.**  Terms, statements, blocks, values, `val`/`var`/
   `imm`, and the declarative type/effect/row judgments.
2. **M1 — the small-step semantics.**  Evaluation order, thunk forcing and
   the handler stack.
3. **M2 — type safety.**  Preservation and progress for the core.
4. **M3 — effects.**  Effect soundness, one-shot `resume`, `then`, abort and
   `Error`.
5. **M4 — snapshots.**  Isolation, the consistency invariant, referential
   transparency and the connection to the existing `freeze` lemmas.
6. **M5 — rows.**  The row algebra and the soundness of row join.
7. **M6 — the release.**  `lake build` in CI, an axiom audit, and the
   documentation of what is and is not mechanized.

## 7. The existing development

`prover/marr` is the starting point: 394 lines that define the term,
statement and block syntax, the `val`/`var`/`imm` markers, `freeze`, frozenness,
bound and free names, and prove the syntactic `freeze` lemmas.  Its README
says explicitly that isolation, preservation, effect soundness, the
consistency invariant, the operational lemmas and referential transparency are
proved on paper and are not mechanised.  The `0.4.x` prover is where they
become machine-checked.

The development builds with `lake build` and the toolchain in
`prover/marr/lean-toolchain`; the only axiom used by the checked facts today
is `propext`.

## 8. What this document does not do

- It does not claim that any of the Appendix A theorems is already proved.
- It does not change the language, the VM, the FFI record or the native
  backend plan.
- It does not turn contracts into static guarantees; `0.3.3` stays runtime
  checks.
- It does not promise a date.  The prover is research work with an uncertain
  duration, and the chosen order makes it a gate for patterns and the native
  backend.
