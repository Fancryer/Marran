# Tuutikki: compiler toolchains and project compiler selection

Status: **draft design**, 2026-12-31; not implemented.  Target release:
`0.3.1.1`, after `0.3.1` graphics.  The name is **Tuutikki**, with the
executable `tuutikki`.

## 1. The problem

Today a project does not select a compiler version explicitly:

- `morko.lock` deliberately does not record the compiler version (D6 in
  `design/morko-0.2.9.1.md`);
- the resolver does not read `marr` ranges; the compiler rejects a package
  only later, at build time;
- `std.*` packages are built into the compiler and their versions are tied to
  the compiler release;
- `morko` and `marran` are released as a pair, and `morko` embeds the
  standard-library snapshot of its own release;
- the editor extension chooses its compiler by `marr.serverChannel` or
  `marr.serverExecutable`, not by a project pin.

Changing compilers therefore means hand-editing dependency ranges, removing
and re-adding packages, and rebuilding the lock.  There is also no convenient
way to list, install, select or remove compiler versions.

## 2. Responsibilities

### 2.1 Tuutikki — toolchain manager

Tuutikki is the GHCup/rustup-like layer.  It owns:

- listing available and installed compiler releases;
- installing, verifying, uninstalling and selecting releases;
- a global default and per-project selection;
- stable and nightly channels (using the release manifest/assets and their
  checksums);
- storing complete toolchain releases.  A release is a pair
  `(marran, morko)` of the same version, because Mörkö's resolver and builtin
  `std.*` snapshot are tied to its release.

It does not resolve package dependencies and does not read or write
`morko.lock`.

### 2.2 Mörkö — package resolution for the selected compiler

Mörkö reads the project's compiler pin (or the default selected toolchain),
runs the matching `marran`, and passes the selected compiler version to the
resolver.  Resolution must:

- filter registry candidates by each version's `marr` range against the
  selected compiler version;
- treat `std.*` builtin packages according to the selected compiler's
  version;
- re-resolve or report a stale lock when the selected compiler changes;
- keep the lock free of the compiler version (D6).

### 2.3 Editor

The VS Code extension uses the same project pin/toolchain resolution as the
CLI, so `marran lsp` matches the compiler that `morko build` would run.
`marr.serverExecutable` and `marr.serverChannel` remain overrides/fallbacks
when no project pin applies.

## 3. Project compiler pin

The pin must be shared by Tuutikki, Mörkö and the editor.  Candidate forms:

- a dedicated file, for example `tuutikki.av` or `.marran-toolchain`, read by
  all three;
- a field in `morko.av`;
- a field in `marr.av`.

The choice is open.  A dedicated file keeps the compiler selection out of the
package manifest and out of the lock, works for projects without `morko.av`,
and gives the editor and toolchain manager one place to read.  Precedence and
environment overrides (`TUUTIKKI_TOOLCHAIN`?) also need a decision.

## 4. Commands (proposal)

```text
tuutikki list [--installed|--available]
tuutikki install <version>
tuutikki uninstall <version>
tuutikki default <version>
tuutikki use <version>          # write the project pin
tuutikki current
tuutikki channel stable|nightly
tuutikki run [<version>] -- marran ...
```

Package-side commands need their own spelling; candidates:

```text
morko update --compiler <version>
morko sync-compiler
```

`morko update` already forgets the lock preference for packages; a
compiler-aware update must be explicit about whether it also rewrites `std.*`
ranges in `morko.av` or only re-resolves within the existing ranges.

## 5. Package selection and `std.*`

The resolver currently ignores `marr` by design.  Tuutikki integration makes
the selected compiler version an input to resolution:

- a candidate version is eligible only when its `marr` range admits the
  selected compiler and it satisfies the merged dependency ranges;
- the locked version is preferred only while it remains eligible;
- switching the selected compiler must not silently leave a lock whose
  `std.*` entries or package versions do not match the new compiler;
- `--locked` refuses resolution; `--offline` uses only cached metadata and
  installed toolchains.

Open questions:

- Should changing the compiler automatically run resolution, or require an
  explicit `morko update --compiler`?
- Should the command rewrite `std.*` dependency ranges in `morko.av` (for
  example `^0.2.9.5` to `^0.3.0`) or only report and resolve within existing
  ranges?
- How does a project without a pin choose between the running compiler and
  Tuutikki's default?

## 6. Storage, downloads and security

- Toolchains live in a user cache/data directory with an atomic install and
  clear per-version directories; exact path and Windows behaviour are open.
- Releases come from the same release manifest/assets as the editor and
  release smoke test: HTTPS, platform target, SHA-256 verification, and a
  stable/nightly channel selection.
- Nightly toolchains may be replaced or named by commit/build; the retention
  and pruning policy is open.
- No package resolution or code execution happens during download; binaries
  are verified before becoming selectable.

## 7. Open decisions

1. **Separate executable vs `morko` subcommand.**  Tuutikki is a separate
   tool by name; whether `morko toolchain` should be a facade is open.
2. **Pin file name/format and precedence.**
3. **Whether toolchain management installs and dispatches `morko` as well as
   `marran` (pair management), and how shims/PATH work.**
4. **Resolver and command semantics** for compiler changes, `std.*` range
   updates, `--locked`/`--offline`, and projects without a pin.
5. **Editor integration** with the project pin and existing channel/executable
   settings.
