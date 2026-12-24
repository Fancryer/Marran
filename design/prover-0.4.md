# The Lean prover: mechanized metatheory at 0.4

Status: **design record**, 2026-12-06.  P1–P5 and PR1–PR7 are settled; the
records are in §5.  This record places the prover in the release line and
fixes what it is, what it is not and what it must cover.  It does not design
the calculus: the calculus is the language as documented in `docs/guide/`, and
the prover must not invent rules to make a theorem true.

## 1. Decisions

| # | Decision | Consequence |
|---|---|---|
| P1 | The object is the **metatheory of the language**, not a program verifier. | The prover proves theorems about the language; it does not check Mårran programs against contracts. |
| P2 | The tool is a **prover**: a Lean 4 proof development. | The artifact is a `lake build` target in `prover/`, not a user-facing command. |
| P3 | It is a new **0.4.x** line, starting at `0.4.0`.  First-class patterns move to `0.5.0`; the native backend moves to `0.6.0–0.7.0`; WASM/JS and Haxe stay after `1.0`. | Every release from `0.4` onward shifts by one slot. |
| P4 | It consumes the **small-step operational semantics** that `0.3.x` states in prose (PR3, N9 in `design/native-backend.md`). | One reference for the runtime and the proofs; no second calculus. |
| P5 | A failed proof is first a **bug**; if the semantics itself is wrong, it is a **language change** reported to the language owner (PR6). | The prover never changes a typing rule, an effect order or a snapshot rule to make a theorem true. |

## 2. What the prover covers

The object is the **full language surface after `0.3.x`** (PR1), not a core
fragment:

- the declarative typing, effect and row judgments, including the row algebra
  (`welds` as the union, `lacks` as the negative primitive, ACUI rows);
- the core values, records, enums, arrays, functions and blocks;
- opaque declarations and the FFI boundary (PR5);
- contracts (`demands`/`ensures`/`unwinds`) and protocols;
- the concurrency effects of the `0.3.x` packages;
- the small-step semantics: evaluation order, thunk forcing, handlers,
  one-shot `resume`, `then`, abort, the separate `Error` abort, foreign calls
  and the concurrency effects;
- `val`/`var`/`imm`, `freeze`, and the snapshot rules of
  `docs/guide/09-blocks.md`;
- the paper's Appendix A: the isolation theorem, preservation, effect
  soundness, the consistency invariant, the operational lemmas and referential
  transparency;
- type safety: preservation and progress wherever the effect discipline makes
  the statement meaningful;
- the syntactic `freeze` lemmas already checked in `prover/marr` are the base,
  not the whole.

Only the **declarative system** is mechanized (PR2).  The algorithmic matcher,
the row solver and elaboration are not; a refinement theorem for the row
solver is a separate, later result.

The prover is a reference, not an implementation.  The interpreter stays the
executable reference; a disagreement between the interpreter and a theorem is
a bug or a language issue, never a proof shortcut.

## 3. What it is not

- **Not a program verifier.**  `demands`/`ensures`/`unwinds` stay the runtime
  checks of `0.3.3`; the prover does not turn them into static obligations and
  does not ship a VC generator.  That was the rejected reading of “verifier”.
- **Not a verified compiler.**  `0.6.0–0.7.0` is a plain C backend; a proof
  that it preserves the semantics is translation validation, and it is later.
- **Not an extracted interpreter.**  The reference implementation remains
  Haskell (`src/Interpreter.hs`); the prover does not replace it.
- **Not a proof about C.**  The FFI boundary and opaque handles are modelled
  (PR5), but the C implementation, the OS and the collector are outside the
  trusted base; no theorem is claimed about them.
- **No user-facing command, no new syntax, no changed semantics.**  The
  artifact is a Lean development and its documentation.

## 4. Where it sits

| Release | Change |
|---|---|
| `0.3.x` | the small-step semantics in prose, the standalone runtime and GC, compact values |
| `0.4.x` | the Lean prover: the semantics is mechanized and the metatheory is proved |
| `0.5.0` | first-class patterns and the row solver |
| `0.6.0–0.7.0` | the native backend: `0.6.0` MVP, `0.7.0` optimizing pass |
| after `1.0` | WASM/JS, then a Haxe layer if it is still wanted |

The `0.3.x` semantics is prose only (PR3); `0.4.x` is where it becomes Lean.
The risk is a prose/Lean mismatch, which the differential tests and the bridge
lemmas are meant to catch.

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

## 5. Resolved points (2026-12-06)

| # | Topic | Decision | Effect |
|---|---|---|---|
| PR1 | The size of the calculus | **Full** language surface after `0.3.x`: the core, opaque declarations, FFI boundaries, contracts, protocols and the concurrency effects.  Libraries such as graphics are not language features and are outside the calculus. | M0 covers the full surface; no language feature is left as an unmodelled hole. |
| PR2 | How much of the checker | **Declarative system only.**  The algorithmic matcher, the row solver and elaboration are not mechanized. | The metatheory is the declarative semantics; a solver refinement is a later theorem, not part of `0.4.x`. |
| PR3 | Where the semantics lives | **Prose in `0.3.x`; mechanized in `0.4.x`.** | `0.3.x` stays small; the prose/Lean bridge is part of the `0.4.x` work. |
| PR4 | Axiom policy | **`propext` only.**  No classical choice, quotients or functional extensionality unless a later decision adds them. | The trusted base stays small; some proofs may need reformulation. |
| PR5 | The FFI and handle boundary | **Modelled.**  The calculus has an abstract foreign-call relation, handle identities and the boundary rules; C, the OS and the collector are not verified. | The FFI and opaque rules are proved about the model, not about C. |
| PR6 | A failed theorem | **A bug**, and in the worst case a **semantic change**.  First a bug in the interpreter or the prose; if the semantics itself is wrong, a language decision reported to the language owner. | P5; no silent patch. |
| PR7 | The definition of done | **The full Appendix A.**  Every Appendix A theorem is mechanized, on top of the syntactic `freeze` lemmas already present. | A fixed, checkable release criterion. |

The remaining details are design work, not open language decisions:

- the exact abstract FFI machine and the representation of handles (M0–M1); if
  a detail changes the language, it requires a language decision, not a free choice;
- which parts of the `0.3.x` concurrency scheduler are in the calculus and which
  are boundary assumptions; the effects are in, the scheduler is modelled only
  as far as the prose fixes it;
- the model of contracts: the surface `demands`/`ensures`/`unwinds` or their
  `assert`/`try` desugaring; the observable behaviour must match either way;
- the declarative treatment of protocols: constraint semantics, not the
  dictionary-passing elaboration (PR2).

## 6. Milestones

1. **M0 — the full calculus.**  The full surface after `0.3.x`: terms,
   statements, blocks, values, `val`/`var`/`imm`, records, enums, arrays,
   opaque declarations, FFI boundaries, contracts, protocols, the concurrency
   effects, and the declarative type/effect/row judgments.
2. **M1 — the small-step semantics.**  Evaluation order, thunk forcing, the
   handler stack, foreign calls and the concurrency effects, as fixed by the
   `0.3.x` prose.
3. **M2 — type safety.**  Preservation and progress.
4. **M3 — effects.**  Effect soundness, one-shot `resume`, `then`, abort and
   `Error`.
5. **M4 — snapshots.**  Isolation, the consistency invariant, referential
   transparency and the connection to the existing `freeze` lemmas.
6. **M5 — rows.**  The row algebra and the soundness of row join.
7. **M6 — the full Appendix A.**  Every Appendix A theorem, `lake build` in
   CI, an axiom audit (`propext` only), and the documentation of what is and
   is not mechanized.

## 7. The existing development

`prover/marr` is the starting point: 394 lines that define the term,
statement and block syntax, the `val`/`var`/`imm` markers, `freeze`, frozenness,
bound and free names, and prove the syntactic `freeze` lemmas.  Its README
says explicitly that isolation, preservation, effect soundness, the
consistency invariant, the operational lemmas and referential transparency are
proved on paper and are not mechanised.  The `0.4.x` prover is where they
become machine-checked, on the full surface of §2, not only on the syntactic
fragment.

The development builds with `lake build` and the toolchain in
`prover/marr/lean-toolchain`; the only axiom used by the checked facts today
is `propext`.

## 8. What this document does not do

- It does not claim that any of the Appendix A theorems is already proved.
- It does not verify the C implementation, the OS or the collector; it models
  the FFI boundary and the handle rules that the language observes.
- It does not change the language; a semantic change found by the prover is
  reported, not patched.
- It does not turn contracts into static guarantees; `0.3.3` stays runtime
  checks.
- It does not promise a date.  The prover is research work with an uncertain
  duration, and the chosen order makes it a gate for patterns and the native
  backend.
