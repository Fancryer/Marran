# Programs, modules and imports

Every file starts with a module header.  A program is the module `Main`; every
other module is a library that `Main` imports, directly or through another
module.  This chapter splits one program into two files.

## 1. A module and its program

The module lives in `greeting.marr`:

```marr
--8<-- "app/marr/guide/05-modules/greeting.marr"
```

The header has three parts:

| Part | Meaning |
|---|---|
| `module Greeting` | the module's name.  It is what qualified references use, and it does not have to match the file name. |
| `[greet]` | the export list: only `greet` is visible to importers.  Everything else in the file is private. |
| `import @native` | the module's own imports.  They are not re-exported. |

The export list is whitespace-separated.  A name can carry its namespace, as
in `[funct greet type Point]`, and a missing namespace means "the name in
whichever namespace it lives".  A module without brackets exports everything.

The program lives in `main.marr`:

```marr
--8<-- "app/marr/guide/05-modules/main.marr"
```

`import greeting` names the file, without the `.marr` suffix.  The imported
names can be used unqualified (`greet 'Ada'`) or qualified
(`Greeting::greet 'Ada'`).  Qualifying with the file name (`greeting::greet`)
resolves as well, because the loader registers both names; the header name is
the one a reader should use.

Run the program:

```sh
marran-exe run main.marr
```

```text
Greetings, Ada
(done)
```

Only `Main` is run.  `greeting.marr` is a helper: it has no `main`, and that is
fine.  The language server is less strict and will check any module you open,
which is what a multi-file project needs.

## 2. How an import finds its file

`import greeting` looks for `greeting.marr` next to the importing file, then
in the bundled example directories.  A module under another directory is
imported in the directory form:

```marr
import 'lib/' [Base Util]
```

That imports `lib/Base.marr` and `lib/Util.marr` relative to the importing
file.  A path is not a package name: there is no search path to configure, so
the file name is part of the interface between modules.

The header name and the file name are separate.  A file `foo.marr` may open
with `module Bar`; `import foo` loads it, and both `Bar::f` and `foo::f` name
its exports.  Keeping the two names equal avoids confusing the next reader.

Imports belong to the header: they come after `module` and before the first
declaration.  An import that appears later is a syntax error.

## 3. Importing less

An import can take one name, or a list with renames:

```marr
import Base              //| everything Base exports
import Base#map          //| only map
import Base [map filter as keep]
```

`import Base#map` brings `map` into scope unqualified.  The bracketed form
takes the same export items as a module header, so `filter as keep` is
available under the new name.  A rename is local to the importing module.

A selective import limits the module for both spellings: after
`import Base#map`, an unqualified `filter` is out of scope and `Base::filter`
is refused with a message that names the import list.  The whole-module form
is what brings everything.

## 4. The native scope

`import @native` imports the whole native library.  It can also name one
native module:

```marr
import @native Numbers
```

That is how a program gets `sayn` and `Output` (module `Output`), `args`
(`System`), `read_int` (`Input`), the arithmetic helpers and the collections.
Native names resolve like declared names: `Output::sayn` is the qualified
spelling, and a local `val` can shadow one.  Chapter 16 lists the modules.

## 5. Next

Chapter 6, *Values, literals and types*, describes what those names and
literals denote.
