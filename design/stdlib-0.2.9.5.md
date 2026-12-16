# Packages — design for 0.2.9.5

Status: **decided**, 2026-12-16.  The standard library becomes eight packages,
the compiler carries the same eight as its built-in set, and two commands learn
to write a project.  Nothing here changes the syntax, the static semantics or
the layout of a `.marr` file: imports stay flat, so an existing program
compiles unchanged.

The release is also the first real test of Mörkö: the library the compiler
ships is the library the registry serves, byte for byte, and the compiler
builds a project through the package path rather than through a map of files
baked into it.

## 0. What changes, and what does not

Changes:

- `app/stdlib/*.marr` becomes `packages/<package>/src/*.marr`, one directory
  per package, each with its own `morko.av` and a `marr.av` declaring
  `modules "src"`;
- `marr.av` gains the optional `modules` key, and `morko.lock` records it, so a
  package can keep its modules anywhere while the loader still reads no package
  configuration;
- the eight packages are published in the index at the compiler's own version,
  so `morko add std.text` works and a lock can name them;
- the built-in copy is no longer a flat module map: it is the same eight
  packages, and the loader resolves a standard-library import through a package
  root like any other module;
- `marran new` and `morko init` exist.

Does not change:

- the surface: `import list`, `import text [lines]`, `import @native`.  D5
  exempts the standard-library packages from the package-name prefix, so their
  modules keep flat names and no program is edited;
- the effect `Error` and the absence of a typed abortive channel
  (`design/error-0.2.9.5.md`);
- the layout, the lexer, the type system, the VM.

The one visible difference is the path a standard-library module is reported
under: `packages/std.containers/src/list.marr` instead of
`app/stdlib/list.marr`, in diagnostics and in the `.ilyn` files a program
writes.  That is a path in an interface, not a change to a value.

## 1. The eight packages

| Package | Modules | Lines | Depends on |
|---|---|---|---|
| `std.core` | prelude, maybe, either, ordering | 232 | — |
| `std.containers` | array, list, map, set, iter, sort | 696 | `std.core` |
| `std.text` | text, bytes, encoding, parse, format, json, csv | 1381 | `std.core`, `std.containers` |
| `std.regex` | regex | 943 | `std.core`, `std.containers`, `std.text` |
| `std.math` | math, random | 127 | `std.core`, `std.containers` |
| `std.system` | io, file, path, args, env, process, time, log | 751 | `std.core`, `std.text` |
| `std.test` | test | 93 | `std.core` |
| `std.net` | net, http | 1035 | `std.core`, `std.text` |

The graph is a DAG: every package depends on `std.core` directly, `std.text`
and `std.math` add `std.containers`, `std.regex`, `std.net` and `std.system`
add `std.text`, and `std.test` sits directly on `std.core`.

Three placements deserve a reason:

- **`sort` belongs to `std.containers`.**  `map` and `set` import `sort`, while
  `sort` and `random` import `list`, which made the earlier seven-group sketch
  circular (`containers ↔ math`).  Sorting a list or an array is a container
  operation, and moving it there removes the only cycle.  `std.math` keeps
  `math` and `random` and depends on `std.containers` through `random`.
- **`regex` is `std.regex`, not part of `std.text`.**  It is the largest module
  in the library, it is expected to grow, and the planned rework ("powerful and
  fast, like Perl's") will add modules rather than extend one.  It depends on
  `std.text`, so the direction of the edge is already right.
- **`log` belongs to `std.system`, not to `std.test`.**  `log` imports `env` and
  `text`, so keeping it beside `test` would make every project that runs its
  tests fetch `std.text`, `std.containers` and `std.system`: five packages and
  104 KB instead of two and 12 KB.  Logging to standard error with a level read
  from the environment is a system facility, and `std.test` is then `test`
  alone, depending on nothing but `std.core`.

One name, one version (D2): a project that needs two incompatible versions of
one std package gets a resolution error naming both dependents, not two copies.

## 2. The tree

```text
packages/std.core/morko.av
packages/std.core/marr.av
packages/std.core/src/prelude.marr
packages/std.core/src/maybe.marr
...
packages/std.net/src/http.marr
```

`app/stdlib` is removed.  `packages/` is the source of truth; the release
tarballs and the built-in set are both produced from it.

A standard-library package has no `tests.marr` of its own: its tests are the
compiler's suite, `test/StdlibSpec.hs` and `test/StdlibVmSpec.hs`, which read
the package sources directly.  Duplicating them as Mårran programs would test
the same code through a weaker harness.

### 2.1 Where a package's modules live

The loader has one rule for a package's modules: `<root>/<module>.marr`
(`docs/morko.md` §7).  A `src` directory needs a place to say so, and that place
is the compiler's own configuration:

```av
; packages/std.core/marr.av
modules "src"
```

- `modules` is optional.  It is the directory, relative to the file that
  declares it, whose `*.marr` files are the package's modules:
  `import std.text/format` is `<root>/src/format.marr` for a package that
  declares `"src"`.  Absent means `"."`, so every package written before this
  release keeps its meaning and the published `range` keeps working.
- The compiler reads it for the project it is building: the directory joins the
  bare-name search, which is what lets `tests.marr` at the project root import
  a module from `src/` with a flat name instead of writing a path.  For a
  dependency the compiler reads the lock, because it reads no package's
  configuration.
- `morko` fills that lock field from the dependency's `marr.av` when it
  resolves.  The directory is a property of the package, not of a resolution, so
  a `morko build` picks up an edit by rewriting the lock, and `--locked`
  refuses to.
- The path resolves against the `marr.av` that declares it, like `inputFile`, so
  a package installed under `.marran/packages/<name>/` gets the right directory
  without knowing where it was installed.
- Containment (D18) is still checked against the package root, not the module
  directory.  A module under `src/` that imports `../shared` stays inside the
  package and keeps working; making the module directory the root would refuse
  it for no gain.
- The installed tree is the published tree, unchanged: `morko publish` archives
  the working directory as it is, and the lock carries the directory rather
  than the tree being flattened.  A module's path is therefore the same in a
  checkout, in a tarball and in a consumer's `.marran/packages`.

## 3. Resolution

### 3.1 The built-in set

`src/StdlibSources.hs` keeps reading the sources at compile time
(`addDependentFile`, so editing a std module rebuilds the compiler), but the
key of each entry becomes the path from the repository root,
`packages/std.core/src/maybe.marr`, and the map is grouped by package.  The
module also exposes `modulePaths :: Map Text FilePath`, the same data keyed by
module name, which is what a bare import needs.  The compile-time block reads
each package's `marr.av` for its module directory, so there is no second
constant to keep in step with the manifests.

A bare import is resolved in this order: the importer's directory, the working
directory, `app/marr` and `app` (the guide's examples and their own modules),
the module directories of the standard-library packages — from the lock, or
from the built-in map when the lock is satisfied by the snapshot — and then the
built-in map itself.  `app/stdlib` leaves the `bundled` list; the built-in set
replaces it.

A prefixed import (`import tui/widgets`) is unchanged, and standard-library
packages are not in that map: they are flat only.  Otherwise `import
std.core/maybe` would be accepted exactly when a lock names a standard-library
version other than the snapshot, and the surface would depend on the lock.
Preferring the prefixed spelling is a syntax change and waits for it (§11).

The path is the same on disk and in the binary, so a downloaded compiler and a
checkout report a std module under the same name.  The eight package roots are
*not* added to the disk search for third-party packages: the built-in map is
compiled from the same files, so a stale map cannot outlive an edit — the
rebuild is what refreshes it, and it is already wired.

### 3.2 A lock that names standard-library packages

The built-in set and a `morko.lock` can disagree about the version of the
library.  The rule is **snapshot or lock, never a mix**:

- the built-in set is one snapshot at the compiler's version, and `morko
  --version` prints that version;
- a lock whose standard-library packages are all exactly that version records
  them as `kind "builtin"` with a name and a version and nothing else: the
  binary is the source.  `materialise` creates no tree for such an entry,
  `missingTrees` does not report it, and `resolve` synthesises the candidate
  without the network — which is what lets `morko check` and `morko init` work
  offline;
- a lock that names any standard-library package at another version turns the
  built-in set off *for the whole library*; every standard-library import then
  comes from the lock's trees, and a module the lock does not carry is the
  ordinary "cannot find the module" error, with the locked version named in the
  note.  Such entries are ordinary `registry` entries with a URL and a digest,
  because those trees have to be downloaded;
- an entry is `builtin` because *this* compiler carries that version, not
  because the version exists nowhere else.  A `0.2.9.6` compiler reading a
  `0.2.9.5` lock does not carry `0.2.9.5`, so it materialises the entry from the
  index like any registry package and turns the built-in set off; the fetched
  tarball is verified against the index entry's digest, since the lock carries
  none.  A lock therefore keeps the library version it pinned across a compiler
  upgrade, and `morko update` is what moves it;
- the built-in set is never a silent second answer.

`morko.lock` becomes `formatVersion 2`: an entry gains `modules` (§2.1) and the
source gains `kind "builtin"`.  Version 1 is still read — absent `modules` is
`"."`, and no source is built in — while a `morko` from `0.2.9.4` says it reads
version 1 instead of failing on a key it does not know.

Two simpler rules were rejected:

- **Per-module fallback** — the built-in set is always the last root, so a
  locked `std.core 0.2.9.6` can sit next to a built-in `std.text 0.2.9.5` and
  one program mixes two versions of the library with no diagnostic.
- **All or nothing** — any standard-library package in the lock disables the
  built-in set, which is coherent but makes an offline `morko init` impossible:
  the seeded `std.core` would have to be downloaded before the template could
  build.

The rule does not change a program, only which file a name resolves to.

### 3.3 What a downloaded compiler can still do

A lone `hello.marr` in an empty directory with `import list` keeps working,
offline, with no manifest and no lock — the property the flat map provided.
This is the reason the built-in set is a set of packages rather than nothing at
all: without it, the first standard-library import of a new user would need a
project and a download.

## 4. Versions and ranges

All eight carry the compiler's version, `0.2.9.5`, and each `morko.av` declares

```av
marr ">=0.2.9.5 <0.3"
```

Internal dependencies are pinned exactly, `std.core "=0.2.9.5"`.  The eight are
published together and tested together, so a range that allowed `std.core
0.2.9.6` with `std.text 0.2.9.5` would promise a compatibility nobody
verified.  A project that wants a fix in one package moves all of them, which
is what the common version already says.

A project is not one of the eight, so its template uses `^0.2.9.5`: an exact
pin in a consumer would make the whole library follow the oldest dependent, and
a project created on `0.2.9.5` would refuse to build on `0.2.9.6` without an
edit.  The exact pins are an internal claim among the eight; outside them the
caret is the right range.

Each package's manifest carries `description`, `license "BSD-3-Clause"` and
`repository "https://github.com/Fancryer/Marran"` — `morko publish` refuses a
package without the first two, and the repository is where the tarball is
uploaded.

## 5. Publishing

The compiler release `v0.2.9.5` is created by the release workflow with the
`marran-exe` and `morko-exe` assets.  Each standard-library package is published
with `morko publish` from its directory, which

- builds `std.core-0.2.9.5.tar.gz` from the package root,
- finds the existing release `v0.2.9.5` (`ensureRelease` looks it up before
  creating one) and uploads the tarball,
- opens one pull request against `fancryer/marran-index` adding
  `entries/std.core/0.2.9.5.av`.

Order matters: the index's own CI runs `morko index --build`, which resolves
each package against the registry.  The pull requests are therefore merged in
dependency order — `core`, `containers`, `text`, `math`, `regex`, `net`,
`system`, `test` — and each merged entry makes the next buildable.  Publishing
by hand, once per package, is the plan for this release; a CI job that does it
would need a token with write access to two repositories and is not part of
`0.2.9.5`.

The eight are published even though every compiler carries them, because the
snapshot answers exactly one case — a project that pins the compiler's own
version — and the registry answers the rest:

- a third-party package that depends on `std.text` publishes an entry naming
  `std.text`, and the index gate resolves that entry against the registry, so
  without the eight nothing that uses the standard library could be published
  at all;
- `morko add std.text` and any manifest range over a std name need an entry to
  resolve against;
- a lock that pins a version other than the compiler's materialises it from the
  registry (§3.2);
- the release is the first real test of Mörkö, and a library that lives in the
  registry is what makes the test real: the built-in map was the thing this
  release removes.

`std.*` is published by the compiler's repository and by no other.  The name
space is what makes `std.core` mean "the library this compiler carries", so
`morko publish` refuses a `std.*` name whose `repository` is not the official
one, and `morko index check` refuses such an entry.  The check belongs to the
index gate rather than to entry parsing, so a local registry in the suite can
still serve `std.*` fixtures; the resolver trusts the registry it was told to
read, and a mirror is not validated on the client.

## 6. `marran new`

`marran new NAME` writes a bare project: a directory with a program and the
configuration that points at it.  Nothing package-related: no `morko.av`, no
lock, no `.marran/packages`.

```text
NAME/
  marr.av      inputFile "main.marr"
  main.marr    module Main, import @native Output [sayn], main
  .gitignore   .marran/
```

- The program is the quickstart's: it uses a native operation and needs no
  package, so a new project builds and runs before anything is fetched.
- `NAME` is required and the directory must not exist, or must exist and be
  empty.  The command writes no other file and does not run the compiler.
- The current directory is not a target; `marran new .` is refused with the
  suggestion to name the project.
- `marran new` moves here from `0.2.9.6`, where it was a source file rather than
  a project.

## 7. `morko init`

`morko init [NAME]` writes a package project — what `morko publish` expects and
what `morko add` extends:

```text
NAME/
  morko.av     name "<directory name>", version "0.1.0",
               marr ">=0.2.9.5 <0.3", description,
               license "BSD-3-Clause",
               deps { registry { std.core "^0.2.9.5" std.test "^0.2.9.5" } }
  marr.av      inputFile "src/main.marr", modules "src"
  src/main.marr
  tests.marr   main calls test.run_main
  .gitignore   .marran/
```

- The lock, once resolution writes one, is committed: a build server checks out
  a project together with its lock (`docs/morko.md`).
- The package name is the directory name, validated by the naming rules of D11
  (`std.*`, `native`, `marran`, `morko`, `marr` and the keywords are refused,
  and the message says why).
- The version is `0.1.0` because a package's first version is its author's
  decision, not a copy of the compiler's.
- `modules "src"` is what makes `import <name>/<module>` find
  `src/<module>.marr`, and it is also why `tests.marr` at the root can import a
  module from `src/` with a flat name.  `inputFile` points into the same
  directory: one place for the package's own sources.
- `std.core` and `std.test` are seeded: `tests.marr` calls `run_main`, which
  lives in the `test` module, so a template without `std.test` would not build
  its own tests.  With `log` in `std.system` (§1) those two packages are the
  whole cost — two directories, 12 KB — and the template tests itself out of
  the box.
- The ranges are `^0.2.9.5` (§4), not exact pins.
- `morko init` resolves once and writes the lock without the network under
  §3.2: both entries are `kind "builtin"` at the compiler's version.
- `morko init NAME` creates the directory; `morko init` with no argument uses
  the current directory and refuses a non-empty one.
- After it succeeds, `morko check` and `marran build` must pass in the new
  directory on the same compiler, offline.

## 8. What else moves

- `package.yaml`: `extra-source-files` lists `packages/*/src/*.marr`,
  `packages/*/morko.av` and `packages/*/marr.av` instead of
  `app/stdlib/*.marr`; the manifests are read by the suite and by `morko
  publish`, the configs by the compiler's own build.
- `src/Config.hs` gains `modules` (`cfgModules`, default `"."`), resolved
  against the file that declares it like `inputFile` and accepted only in the
  project layer, the way `registry` is accepted only in the user layer.
- `src/StdlibSources.hs` exposes `sources` and `modulePaths` from one
  `TemplateHaskell` block that reads `packages/*/marr.av` for the module
  directory (§3.1).
- `test/StdlibSpec.hs` walks `packages/*/src` and asserts that every module of
  the eight packages is covered by a test; `test/StdlibVmSpec.hs` maps module
  names to the new paths.
- `docs/stdlib.md` says where the sources live, and the chapter's "the modules
  are the files under `app/stdlib`" sentence changes with it.
- `docs/morko.md`: §7 becomes `<root>/<modules>/<module>.marr` with containment
  still against the package root; the lock section gains `modules`,
  `kind "builtin"` and `formatVersion 2`; §8 gains the `std.*` ownership rule.
  `docs/cli.md` documents `modules` next to `inputFile` and gains `new`; the
  installation chapter gains nothing, because a bare program still needs no
  project.
- `ROADMAP.md`: the "seven groups" bullet becomes the eight packages with the
  module lists of §1, D11 (`design/morko-0.2.9.1.md`) says eight from this note
  on, and the roadmap image's chip for the release reads `8 pkgs`.
- The eight manifests' descriptions, one line each:

  | Package | `description` |
  |---|---|
  | `std.core` | The prelude types: Maybe, Either, Ordering. |
  | `std.containers` | Arrays, lists, maps, sets, iterators and sorting. |
  | `std.text` | Text, bytes, encodings, parsing, formatting, JSON and CSV. |
  | `std.regex` | Regular expressions. |
  | `std.math` | Numeric helpers and random numbers. |
  | `std.system` | Files, paths, arguments, environment, processes, time and logging. |
  | `std.test` | The test harness: cases, assertions and run_main. |
  | `std.net` | Sockets and HTTP. |

- `bench/` and the guide examples are unchanged: they import flat names, and the
  built-in set answers them.

## 9. The gate

- `stack test --ghc-options=-O2` green and `fmt --check app packages` clean —
  the library is outside `app/` now, so the formatter gate has to name it.
- the eight package directories build with the compiler, and a test asserts that
  no module name occurs in two packages.
- a program run from an empty directory with `import list` still works, offline,
  with no manifest (the embedded-set test that exists today, moved to the new
  key).
- the loader takes the built-in set as an argument (the snapshot or an empty
  one) instead of reaching for a module-level constant, so a test can turn it
  off without an environment variable.  `test/StdlibPackagesSpec.hs` then
  proves what the index gate cannot:
  - `packages/std.text` copied into `<tmp>/.marran/packages/std.text`, a lock
    entry with `modules "src"`, an empty built-in set: a program with
    `import text [lines]` builds, and the node path is the one under `<tmp>`;
  - a lock naming `std.core` at another version (a path fixture) turns the
    snapshot off for the whole library: `import text` from the fixture builds,
    and `import list` is "cannot find the module" rather than the snapshot;
  - `materialise` creates no tree for a `builtin` entry and `missingTrees` does
    not report one;
  - a `builtin` entry at a version the compiler does not carry is fetched from
    a local registry and verified against that entry's digest.
- a project with `modules "src"` builds `import widgets` from a `tests.marr` at
  its root, and an absent `marr.av` means the package root; `modules` in the
  user configuration is refused with the same kind of message as `registry`.
- each of the eight archives carries `morko.av` at its root, every module under
  `src/`, and the module count of §1.
- `morko index check` accepts a `std.core` entry whose repository is the
  compiler's and refuses one whose repository is not, naming the owner.
- a `morko init` project builds and passes `marran test` offline on the same
  compiler, and creates no `.marran/packages`.
- `morko index --build` over the eight published packages, against a local
  registry, builds every one.  This proves resolution and digests; the module
  lookup through a materialised tree is the spec above, because the scratch
  manifest pins the snapshot's own version.
- differentials on the eleven workloads: stderr, exit code, the program's
  stdout and `EVENTS:` byte-identical; `.ilyn` files identical except the
  source path of a std module, which is the documented rename (P18).  The
  `interpreted UNIT KIND NAME` lines of `build` name UNIT, so the rename also
  moves them and their order follows the new import graph; after replacing a
  std path with its module name the lines are the same multiset, and a hash
  that is derived from a unit key moves with the key.
- no version number in a commit that is not a `release:` commit.

## 10. Decisions

| # | Decision | Date |
|---|---|---|
| P1 | The standard library becomes eight packages: `core`, `containers`, `text`, `regex`, `math`, `system`, `test`, `net`. | 2026-12-16 |
| P2 | `sort` is a container module; `regex` is its own package. | 2026-12-16 |
| P3 | Sources move to `packages/<name>/src`, one directory per package; `app/stdlib` is removed. | 2026-12-16 |
| P4 | The built-in copy is the same eight packages, not a flat map; a downloaded compiler still runs a standard-library import with no project. | 2026-12-16 |
| P5 | All eight carry the compiler's version and are pinned to each other exactly. | 2026-12-16 |
| P6 | The eight tarballs are attached to the compiler's own release, and the index entries are opened as pull requests in dependency order. | 2026-12-16 |
| P7 | `marran new` writes a bare project and moves from `0.2.9.6` to this release. | 2026-12-16 |
| P8 | `morko init` writes a package project at `0.1.0` seeded with `std.core` and `std.test`, so its `tests.marr` builds and runs as written. | 2026-12-16 |
| P9 | A lock is satisfied by the built-in set only when it names the compiler's exact version; otherwise the whole standard library comes from the lock (§3.2). | 2026-12-16 |
| P10 | `log` is a `std.system` module, which is what keeps `std.test` on `std.core` alone. | 2026-12-16 |
| P11 | A package declares its module directory with `modules` in `marr.av`, defaulting to `.`; `morko` records it in the lock and the loader reads it there, so the loader still reads no package configuration. | 2026-12-16 |
| P12 | Standard-library packages are flat only; the prefixed spelling waits for the syntax change (§11). | 2026-12-16 |
| P13 | `morko.lock` becomes `formatVersion 2` with `modules` and `kind "builtin"`; version 1 stays readable. | 2026-12-16 |
| P14 | `std.*` may only be published from the compiler's repository, enforced by `morko publish` and `morko index check`. | 2026-12-16 |
| P15 | The `morko init` template seeds `^0.2.9.5`; the exact pins are internal to the eight. | 2026-12-16 |
| P16 | The eight are published in the index even though the compiler carries them, because nothing that depends on the standard library could be published otherwise (§5). | 2026-12-16 |
| P17 | A `builtin` entry at a version the compiler does not carry is materialised from the index, and the whole library then comes from the lock (§3.2). | 2026-12-16 |
| P18 | The std path rename is the only differential difference: it appears in diagnostics and in `.ilyn`, the `interpreted` notice lines name the new paths and follow the new graph order, and a hash derived from a unit key moves with it. | 2026-12-16 |

## 11. Not in this release

- **Test-only dependencies.**  A package's `morko.av` has one dependency list,
  so a package that uses `std.test` in `tests.marr` declares it to every
  consumer as well.  A `dev` list — resolved when the package is the root,
  dropped when it is a dependency, and left out of the published entry — is the
  fix, and it is a change to a published format.  With `log` in `std.system`
  the template pays only two packages, so the release does not need it.
  `design/dev-dependencies.md` is the backlog note for `0.2.9.7`.
- **A prefixed spelling for the standard library.**  The modules stay flat
  until imports grow the package marker, `import @std.maybe maybe [Maybe
  map_or expect]`.  That is the syntax change D5 already schedules for the
  prefix in general, and it is what will let a program say which package a
  name belongs to instead of relying on the flat names being unique.
