# Test-only dependencies (backlog)

Status: **proposal, backlog for `0.2.9.7`**, 2026-12-16.  Nothing here is
decided; it records the problem found while designing `0.2.9.5`
(`design/stdlib-0.2.9.5.md` §11) and the shape that would solve it.

## 1. The problem

`morko.av` has one dependency list, and two audiences read it: the people who
build the package, and its author when the tests run.  A package whose
`src/` needs `std.core` and whose `tests.marr` needs `std.test` must declare
both:

```av
deps { registry { std.core "=0.2.9.5" std.test "=0.2.9.5" } }
```

That declaration is read as "to use this package you need `std.test`", which is
false: `std.test` is needed by a file the consumer never builds.  Four costs
follow:

1. **A consumer fetches what it does not use.**  Every project that depends on
   the package resolves and materialises the test harness and its closure.
2. **Test requirements join everyone's resolution.**  With one version per name
   (D2), a range on a test-only package can empty the intersection of a project
   that never runs those tests, and the error names a dependent the consumer
   cannot act on.
3. **The manifest misstates the API.**  "Why does this package need `std.net`?"
   — because a test started a local server.  Nothing in the manifest says so,
   and a review of dependencies stops meaning anything.
4. **Mutual tests are impossible.**  A's tests use B and B's tests use A is a
   cycle in one graph and a resolution error; with test edges outside the
   consumer graph it is not.

## 2. The shape

A second key beside `deps`, with the same three sources:

```av
deps { registry { std.core "=0.2.9.5" } }
dev  { registry { std.test "=0.2.9.5" } }
```

`dev` means: resolved and materialised when this package is the root of a
resolution, and ignored when this package arrives as a dependency.

## 3. How the resolver would read it

- **Root.**  `resolve` builds `rootWants` from the root manifest; it would add
  `dev` there.  Nothing else in the search changes: the algorithm already
  treats every requirement the same, so a dev package can constrain a normal
  one and be constrained by it.
- **Dependency.**  A path or git candidate carries `candidateDeps` built from
  the manifest's `deps` only, so a dependency's `dev` never enters the graph.
  Registry entries carry no `dev` at all: `morko publish` writes
  `registryDeps manifest`, which reads `deps`.
- **Transitivity is never dev.**  A dev package's own dependencies are ordinary
  requirements: `std.test`'s `std.core` is a real dependency of the graph, not
  a dev one.  A dev package cannot itself contribute dev edges.
- **The lock keeps its format.**  Dev packages are ordinary entries in the lock
  of the project that declared them; a consumer's lock never contains them.
  `morko fetch` therefore materialises exactly what the checkout needs, and
  `marran test` needs no flag.
- **`morko index --build` already works.**  `compileIn` makes the published
  package the root of a scratch project, so its `dev` resolves and
  `tests.marr` builds.  A consumer that materialises the tarball gets
  `tests.marr` on disk and never compiles it.

## 4. Compatibility

`knownKeys` (`src/Morko/Manifest.hs`) rejects an unknown key, so a `morko` from
before this change reads a manifest with `dev` as "expected one of name,
version, …" — a message about the wrong thing.  Two ways out, to choose
between:

- check `marr` before the key set, so an older tool says "this package needs a
  newer compiler"; or
- let an unknown `dev` be ignored with a warning, which makes the manifest
  forward-compatible but silently drops the tests' dependencies.

The first is honest and is the smaller change; it also needs a test that an
old manifest still parses.

## 5. Questions to settle before code

1. `dev` as its own key, or a `dev` flag on one entry inside `deps`?  A flag
   keeps a single list but makes every dependency's spelling heavier; a key
   splits one concept into two lists.
2. Does a package name have to be unique across `deps` and `dev`?  It should:
   the same package in both is a manifest error, not a precedence rule.
3. What does `morko remove --dev` do when the name is also in `deps`?  Refuse
   and name both, or remove the dev entry only.
4. Does `morko add --dev` write a `dev` entry for a path or git dependency?  It
   should, since the resolver does not care where a requirement comes from.
5. Is a package allowed to publish a `dev` dependency that only exists in a
   path or git source?  Publishing already requires every dependency to come
   from the registry, and a dev entry that is not published is invisible to the
   index — the tarball's manifest would still carry it, so the rule has to say
   whether `publish` checks the dev list too.
6. `morko update` updates dev packages with everything else; is there a reason
   to keep them apart?

## 6. Why not `0.2.9.5`

With `log` in `std.system`, the template's two seeded packages are `std.core`
and `std.test`, and the whole cost of not having the scope is five kilobytes.
The release already carries eight packages, their publication, the loader
change and two new commands, and this is a change to a published format.
`0.2.9.7` is the first free slot after the UX release.

## 7. Exit criteria

- a package whose `tests.marr` uses `std.test` publishes an index entry without
  it, and a consumer's lock has no `std.test`;
- `morko init` drops `std.test` from `deps` and adds it to `dev`;
- an older manifest (no `dev`) parses unchanged;
- the suite covers root-versus-dependency asymmetry with a path package;
- `docs/morko.md` states the rule in one paragraph.
