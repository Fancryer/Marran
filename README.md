<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/assets/logo/marran-wordmark.svg">
    <img src="docs/assets/logo/marran-wordmark-light.svg" alt="Mårran" width="320">
  </picture>
</p>

# Mårran

Mårran is an experimental statically typed programming language exploring the interaction between non-strict evaluation, controlled mutation, and algebraic effects.

Instead of restricting aliasing through ownership or linear types, Mårran introduces environment snapshot semantics via the imm binding qualifier. Mutation affects bindings rather than values, while lazy evaluation remains explicit and effect-aware.

The language combines:

- demand-driven evaluation with explicit forcing
- environment-based mutation semantics
- row-polymorphic algebraic effects
- higher-rank polymorphism
- elaboration into a typed intermediate representation

Mårran investigates whether environment freezing can serve as a semantic alternative to ownership systems in non-strict functional languages.

The current line is `0.3`: the compiler includes the native backend (TROLL and
BAMSE), FFI and opaque types, the package manager `morko`, and the
qualified-only import surface of `0.3.0.2`, the module constants of
`0.3.0.3` and the native naming cleanup of `0.3.0.4`, followed by the `0.3.0.5`
index-check patch in `morko`, the `0.3.0.6` collection constructors and
literals (`init`/`make`, array comprehensions with multiple generators, range
literals and functions, and array spread), the `0.3.0.7` structured hover and
declaration documentation comments (`morko doc`, `morko docs` and site
documentation), the `0.3.0.8` record patterns in `match` and qualified
backticked infix names, and the `0.3.0.9` release candidate with versioned
documentation, formatted hover signatures with interactive VS Code alias
expansion, and the small standard-library refresh.  The compiler version is
declared in `package.yaml` and `Marran.cabal`; the release history is in
`CHANGELOG.md`.

## Documentation

The guide and the reference are published at
**<https://fancryer.github.io/Marran/>**.  Start with the
[guide](https://fancryer.github.io/Marran/guide/01-installation/); the
[syntax reference](https://fancryer.github.io/Marran/syntax/) describes the
current surface, the
[standard library](https://fancryer.github.io/Marran/stdlib/) and
[diagnostics](https://fancryer.github.io/Marran/errors/) pages are the
reference, and the [reference manual](https://fancryer.github.io/Marran/reference-manual/)
is the normative chapter-by-chapter description.  The sources are in `docs/`,
and `mkdocs.yml` builds the site.

## Building and testing

The project is a Stack project and needs GHC 9.12.4 (see `stack.yaml`).

```
stack build          # library, marran and morko
stack test           # the Hspec suites, the example programs and conformance
```

`tools/marran` runs the executable of the most recent `stack build`, so
`marran` in `PATH` never lags behind the sources.  Link it once:

```
ln -s "$PWD/tools/marran" ~/.local/bin/marran
```

`stack test` runs the Hspec suites for unification, generalisation, freezing,
source spans, diagnostics, syntax errors, suggestions, builtins, imports,
qualified names, FFI, the BAMSE and TROLL backends, the standard library, the
package manager, the language server, the benchmark graphs, the QuickCheck
properties of the unifier and of `freeze`, and every example program under
`app/marr`.  The programs are elaborated, type-checked and interpreted with the
mutation event check enabled; each one is compared against its expected output,
and `app/marr/imm_needs_read.marr` must be rejected by the type checker.  A
failure fails the test suite.

The executable runs the same examples by hand:

```
tools/marran                         # run the examples
tools/marran -- run NAME             # run one program
tools/marran -- check NAME           # check without interpreting
tools/marran -- build NAME           # write the ILYN and BAMSE artifacts
tools/marran -- dump infer --format sexp NAME
                                     # print one phase
tools/marran -- fmt --check FILE     # check canonical layout
tools/marran -- --bench --csv bench.csv
                                     # the benchmark graphs
tools/marran -- --bench-edges --csv bench_edges.csv
                                     # the wider edge sweep
```

`--config FILE` and `--input-file FILE` (`-i`) select the configuration and
the source; the full CLI contract is in `docs/reference-manual/12-cli.md`.  A successful `run`,
`check` or `build` also writes the compiler interfaces to `.marran/ilyn`, and
`build` writes the BAMSE tree used by the native runner.

The package manager is the `morko-exe` executable component built by the same
project (release assets install it as `morko`):

```
stack exec morko-exe -- --help       # project, registry and lock commands
stack exec morko-exe -- build        # resolve morko.av, write morko.lock, build
stack exec morko-exe -- add NAME     # add a dependency
```

Packages are imported with the `@package` marker (`import @tui Widgets [draw]`
or `import @tui` for on-demand package qualifiers); the manifest and lock
formats are in `docs/morko.md`.

## Editor support

The `Fancryer.marr` extension for VS Code is published on the [Visual Studio
Marketplace](https://marketplace.visualstudio.com/items?itemName=Fancryer.marr).
It provides syntax highlighting for `.marr` files and a client for
`marran lsp`; the extension source is in [`editors/vscode`](editors/vscode).
The extension downloads and updates the matching server from the GitHub
releases, and `marr.serverExecutable` overrides that when you build your own.

The `Fancryer.marr-av` extension highlights the Av profiles used by Mårran:
configuration `.av` files, strict `.ilyn` interfaces, `morko.lock`, and
`marr.bamse` indexes.  It has no language server; the source is in
[`editors/av`](editors/av).

## Layout

- `src/` — the implementation: lexer, parser, elaborator, type-and-effect
  inference (`Infer`, `Unify`, `Scope`, `Types`, `TypedIR`), the interpreter
  (`Interpreter`), the BAMSE/TROLL native backend, the loader, the language
  server, the package manager (`Morko.*`), the benchmark harness and the test
  driver (`Suite`).
- `app/` — the executable (`Main.hs`) and the example programs (`app/marr`).
  `app/marr/handle_while.marr` (effect handlers with an explicit polymorphic
  type argument) is a complete `while` loop: `break` returns the loop's result
  and `continue` starts the next iteration.  It is covered by `stack test` with
  a fixed standard input.
- `packages/std.*/src/` — the eight standard-library packages (`std.core`,
  `std.containers`, `std.text`, `std.regex`, `std.math`, `std.system`,
  `std.test`, `std.net`); their sources are embedded in the executable and
  their manifests are in `packages/std.*/morko.av`.
- `test/` — the Hspec suites. `SpanSpec` checks that every syntax node carries
  a source position, `DiagnosticSpec` pins the shape of rendered diagnostics,
  and `SuggestSpec` pins when a "did you mean" hint is offered and, more
  importantly, when it is not.  The conformance suite and its manifest are
  under `test/conformance/`.
- `docs/` — the guide, reference manual, standard-library reference, syntax
  and name references, CLI contract and package-manager documentation; the
  published pages are built from here by `mkdocs.yml`.
- `editors/` — the VS Code syntax/LSP extension (`editors/vscode`) and the Av
  highlighting extension (`editors/av`).
- `prover/marr/` — a Lean 4 development that checks the syntactic facts about
  `freeze` (that `freeze` yields frozen terms, is the identity on them,
  preserves bound names and does not add free variables).  It corresponds to
  the design that `0.1` documented and is outside the `0.3` compiler line; the
  planned Lean prover is described in `design/prover-0.4.md`.
