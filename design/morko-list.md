# `morko list` (backlog)

Status: **proposal, backlog for `0.2.9.6`**, 2026-12-16.  Nothing here is
decided beyond the shape of the output.  The command reads; it never resolves,
fetches or writes.

## 1. The three questions it answers

- what does this project depend on, and at which versions;
- is what it depends on on disk;
- what is in the registry, and which versions of one package exist.

Today the first two are answered by opening `morko.lock` by hand, and the third
by building the index site or reading `index.av`.  A package manager needs the
first two in a terminal and the third before adding a dependency.

## 2. The command

```text
morko list                 the project's packages, from morko.lock
morko list --registry      the registry catalog
morko list <name>          the versions of one package (implies --registry)
morko list --local <name>  one row of the project's list
      [--format av] [--offline] [--manifest FILE]
```

- **The project is the default.**  `check`, `fetch`, `build`, `add` and
  `update` are project commands, and "what do I depend on" is the question a
  person asks at a prompt.  `--registry` says that the command will go to the
  network.
- A name argument means versions, so it reads the registry; with `--local` it
  filters the project's rows instead.
- `--offline` with `--registry` fails immediately with the registry address and
  the reason, instead of reading a stale page.
- `--format av` prints a document instead of a table; the two forms are
  described below.

## 3. The project's list

```
NAME             VERSION  SOURCE            STATE
std.core         0.2.9.5  builtin           —
std.containers   0.2.9.5  builtin           —
std.text         0.2.9.5  builtin           —
std.test         0.2.9.5  builtin           —
range            0.1.2    registry          present
shared           1.2.0    git 9a3c1f2      missing
local            0.0.0    path ../local     in place
```

- `SOURCE` is the lock's source: `builtin` for a package the compiler carries,
  `registry`, `git <short commit>`, `path <directory>`.  The registry URL is not
  in the table — it is in the lock and in the `av` form — because it is longer
  than everything else and rarely the question.
- `STATE` is what `missingTrees` already computes: `present` (a tree under
  `.marran/packages/<name>`), `missing` (`morko fetch` will create it), `in
  place` (a path dependency, nothing to copy), `—` (builtin, no tree by
  design).
- The order is the lock's, which is sorted by name.
- The rows are the lock's, not a resolution: `list` never touches the network
  and never rewrites the lock.  A project without a lock is told so, with
  `morko build` as the next step: `build` is what writes the lock, `check`
  only reads it.
- `--local <name>` that the lock does not know is not an error: the header is
  printed and the table stays empty.  Naming a package that is absent is a
  question with the answer "nothing", not a failure of the command.

## 4. The registry catalog

```
NAME             VERSION  DESCRIPTION
range            0.1.2    Intervals and ranges.
std.containers   0.2.9.5  Arrays, lists, maps, sets, iterators and sorting.
std.core         0.2.9.5  The prelude types: Maybe, Either, Ordering.
std.net          0.2.9.5  Sockets and HTTP.
std.regex        0.2.9.5  Regular expressions.
std.system       0.2.9.5  Files, paths, arguments, environment, processes, time and logging.
std.test         0.2.9.5  Cases, assertions and run_main.
std.text         0.2.9.5  Text, bytes, encodings, parsing, formatting, JSON and CSV.
```

This is the catalog page the index already renders (`index.av`), newest version
per name.  It is also the one place where a downloaded compiler shows which
version of the standard library it carries.

## 5. The versions of one package

```
std.core
  VERSION  MARR              YANKED
  0.2.9.5  >=0.2.9.5 <0.3    no
  0.2.8.0  >=0.2.8 <0.3      no
  0.1.0    >=0.2.6 <0.3      yes
```

`MARR` is the compiler range of the entry, so "does this version work with my
`marran`" is answered without resolving.  `YANKED` is shown because `yank`
exists and "why is 0.1.0 not chosen" should be visible here rather than in a
resolver error.  Newest first.

## 6. `--format av`

For the registry the machine form is the fetched page itself: `index.av` for the
catalog, `index/<name>.av` for one package.  `morko index check` already
compares those bytes, so the client prints a document that is tested and
versioned by the registry, and adds no second schema.

For the project the form is one document whose field names come from the lock, so
the same parser reads both:

```av
list {
  format "morko-list"
  formatVersion 1
  packages [
    { name "std.core" version "0.2.9.5" source { kind "builtin" } state "builtin" }
    { name "range" version "0.1.2" source { kind "registry" url "https://github.com/Fancryer/marran-range/releases/download/v0.1.2/range-0.1.2.tar.gz" sha256 "sha256:…" } state "present" }
    { name "shared" version "1.2.0" source { kind "git" url "https://github.com/Fancryer/shared" rev "v1.2" commit "9a3c…" } state "missing" }
    { name "local" version "0.0.0" source { kind "path" path "../local" } state "in-place" }
  ]
}
```

`state` is the only field the lock does not have, and it is the answer to "is
this on disk".

## 7. What it does not do

- it does not resolve, fetch, update or write anything, including the lock;
- it does not report outdated packages: that needs the registry and belongs to
  `morko update --dry-run` or a flag of its own;
- it does not print a dependency tree; `--tree` is a later question;
- it does not print colour in this release (colour is the compiler's diagnostic
  topic, `0.2.9.6`, and a table is not a diagnostic);
- it does not add `--format json`; Av is the project's format and the index's,
  and a second encoding can wait for a consumer.

## 8. Where the data comes from

- the project's list: `morko.lock` (`Morko.Lock`), `missingTrees`
  (`Morko.Project`) for `STATE`;
- the registry: `fetchPage` (`Morko.Fetch`) for `index.av` and
  `index/<name>.av`, parsed by `Morko.Index`, with the same
  `MORKO_REGISTRY`/built-in address the resolver uses;
- no new cache: a page is small, and `morko list` is not on a build's path.

## 9. Exit codes

- `0` when the list was printed, including an empty one (a lock with no
  packages);
- `1` when there is no `morko.lock` in a project command, when the registry
  cannot be read, or when `--offline` forbids a registry read; the message goes
  to stderr and names what to run next.

## 10. Exit criteria

- `morko list` in a `morko init` project prints the lock's packages, marks all
  of them `—`, and works offline;
- after `morko fetch` a registry package is `present`, and after deleting its
  tree it is `missing`;
- `morko list --registry` prints every name in `entries/` once, with the newest
  version and its description;
- `morko list <name>` prints every version of that name, marks the yanked ones
  and shows each entry's `marr` range;
- `--format av` output for the registry is byte-identical to the fetched page,
  and the project's document parses with the lock's field names;
- when `0.2.9.7` adds test-only dependencies, a `dev` row is marked as such
  instead of being hidden.
