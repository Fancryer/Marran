# Command line and configuration

Status: reference for `0.2.9.8`.  The Av profile itself is described in
[`av-profile.md`](av-profile.md); this page is the user-facing reference.

The executable is `marran-exe`.  It accepts an optional configuration, one
command, and (for `run`) the program's own arguments.

```text
marran-exe [--config FILE] [--input-file FILE | -i FILE]
           [--interpreter] [--vm-trace] [--color auto|always|never]
           [--warn unused.<group>] [--no-warn unused.<group>]
           COMMAND ...
marran-exe --help | -h
marran-exe --version | -V
```

## 1. Commands

| Command | Meaning |
|---|---|
| *(no command)* | run the bundled example suite |
| `run [FILE] [-- ARGS...]` | elaborate, type-check and run a program |
| `--run [FILE] [-- ARGS...]` | the long spelling of `run` |
| `test [FILE] [-- ARGS...]` | run a test program, defaulting to `tests.marr` |
| `check [FILE]` | elaborate and type-check without running; the file may be a library |
| `build [FILE]` | write the `ilyn` and BAMSE artifacts of a program |
| `new NAME` | write a project: `marr.av`, `main.marr` and `.gitignore` |
| `fmt [--check] PATH...` | rewrite sources in the canonical layout, or report the files that are not |
| `dump PHASE [--format FORMAT] [FILE]` | stop after one phase and print the result |
| `dump bamse [--check] [FILE\|DIR]` | disassemble a BAMSE unit or tree, or validate it silently |
| `lsp` | run the language server on stdin/stdout |
| `completions SHELL` | write a completion script to standard output |
| `--help`, `-h` | print the usage and exit 0 |
| `--version`, `-V` | print the compiler version and exit |
| `bench [CRITERION_ARGS...]` | run the Criterion benchmark executable |
| `--bench [CRITERION_ARGS...]` | the long spelling of `bench` |
| `--bench-edges [CRITERION_ARGS...]` | run the edge-sweep benchmarks |

`completions` takes `bash`, `zsh`, `fish` or `pwsh` and writes one static
script to standard output; it writes no file and reads neither the project nor
the registry.  A typical installation is

```sh
marran-exe completions bash > ~/.local/share/bash-completion/completions/marran
marran-exe completions zsh  > ~/.zfunc/_marran
marran-exe completions fish > ~/.config/fish/completions/marran.fish
```

The script completes the commands, the flags, their fixed values (the phases of
`dump`, the two formats, the three colour modes) and file paths; the shell's own
completion directory is up to the user.  `--help` lists the same commands and
flags, generated from the same table.

The target is `FILE` when given, otherwise the configured `inputFile`, and
otherwise `main.marr`.  A bare name is tried as written and then under the
bundled example directories (`app/marr`, `../app/marr`, `../../app/marr`); a
name that contains a path separator is used exactly as written.  The `.marr`
suffix is added when the target omits it.

`test` is the exception: its target is `FILE` when given, otherwise
`--input-file`, otherwise `tests.marr`.  The configured `inputFile` names the
program that `run` executes, not the test suite, so `test` does not consult it.
The test file is an ordinary program whose `main` calls `test.run_main`; there
is no discovery and no separate effect, and the per-case lines and the summary
go to standard output.  `test` exits with 0 when every case passed and 1 when
one failed.

`--` ends option parsing.  Everything after it is passed to the interpreted
program as `System.args`; it overrides the configured `args` for this run.

`check` reads a module, not only a program: the file may be a library such as
`module List`, and the check covers that file and every module it imports.  A
file that is executed still has to be a program: `run`, `test` and `dump
interpret` require `module Main`, while `dump lex`, `parse`, `elaborate` and
`infer` read the file the way `check` does.

### `new`

`new NAME` writes a project into `NAME/`: `marr.av` with `inputFile
"main.marr"` and all ten `warnings.unused` groups listed as `false`, the
quickstart program and a `.gitignore` for `.marran/`.
Nothing package-related is written — no `morko.av`, no lock — and the compiler
is not run.  The name is required (the current directory is not a target) and
the directory must not exist, or must be empty.

### `dump` phases

| Phase | Stops after |
|---|---|
| `lex` | tokenisation |
| `parse` | parsing |
| `elaborate` | name resolution and elaboration |
| `infer` | type checking |
| `interpret` | parsing, checking and interpretation (the same as `run`, without program arguments) |
| `bamse` | reading and validating a BAMSE archive (the target is a `.bamse` unit, the `marr.bamse` index, or a project directory) |

`--format` selects `pretty` (the default) or `sexp` for the source phases.
`bamse` has one format: the disassembly of `design/bamse-schema.md`; with
`--check` it prints nothing and only reports the first problem as `E0024`.  Both writers are the
ones the compiler uses internally; a dump is meant for debugging and for
tests, not as a stable machine format.

### `build`

`build [FILE]` elaborates, type-checks and writes two artifact trees under
`.marran/`: `ilyn/` with the interface sidecars and `marr.ilyn`, and `bamse/`
with one `.bamse` unit per checking unit and the `marr.bamse` index.  It
writes the same files that `check` and `run` refresh, so a build is not a
separate compilation mode.

The code generator compiles a total, scalar subset that never performs an
effect earlier than the interpreter; everything else is interpreted.  A call
in a postponed position keeps its time through the delayed form, so an
operation or an effectful callee bound to a `val` runs when the binding is
forced.  A compiled unit carries its blocks and instruction stream, and the
entry unit whose `main` was
compiled gets the executable flag and an entry block.  `build` prints one
`interpreted UNIT KIND NAME` line for each declaration that stays with the
interpreter, then a summary line `declarations: N interpreted, M compiled`
(AO1).  A normal `run` is silent about the split, so stdout, stderr and the
exit code stay those of the interpreter.

`dump bamse` with no target, or with a directory target, reads the tree in
`.marran/bamse/`.  Without `--check` it prints every unit's disassembly with a
`== unit (file) ==` header; with `--check` it validates the index, every unit
and the hashes that tie them together, printing nothing on success.  An
invalid, stale or unsupported archive is `E0024`.

### `fmt`

`marran-exe fmt PATH...` rewrites sources in place and says nothing when it
succeeds.  A path is a `.marr` file or a directory, whose `.marr` files are
walked in name order; `fmt -` reads standard input and writes the canonical
text to standard output instead.  `--check` writes nothing: it names every file
that is not canonical, one per line, and exits 1.

The layout is the one `design/fmt-0.2.9.3.md` specifies at width 90.  Every
construct that fits is one line, however the author split it; a construct that
does not fit breaks where its rule says, with the body at `base+2`, and
`if`/`else`, the arms of `match` and `handle`, blocks, lambdas and `let ... in`
have a fixed shape.  Two files with the same abstract syntax have the same
canonical form.  A comment and a blank line stay where the author put them.  A
literal is copied from the source, so `0x20` stays hexadecimal and `'\t'`
keeps its escape.  The sequence of tokens does not change, and neither does the
program.  The form is not configurable in this release.

Every file is parsed before the first one is written, so a parse failure leaves
the tree alone and exits 3 with the diagnostic.  A file that cannot be read, or
that is not valid UTF-8, is reported the same way and also writes nothing: the
formatter works on text and does not guess at bytes.  The written file has no
trailing whitespace, ends at its last character with no final newline, and
uses LF on every platform: a file with CRLF is rewritten with LF.

The editor gets the same layout through `textDocument/formatting`; whether a
save formats is the editor's setting, not the server's.

### `lsp`

`marran-exe lsp` speaks the Language Server Protocol over stdin/stdout.  It
takes no arguments and is meant to be started by an editor, not by hand; the
process reads JSON-RPC frames from stdin and must not print anything else
there.  Diagnostics and log messages reach the editor through the protocol,
and the server's own tracing goes to stderr.

The workspace folder sent in `initialize` is the project root: the server
changes to that directory, so bundled modules and `marr.av` are found the same
way as for `run` and `check`.  Every change rechecks the whole program after a
short delay; a newer change cancels a pending check, and a check that is
already running is not published if the document has moved on.

This release provides:

- diagnostics for open documents and the files they import;
- hover with the inferred type, with the exact name token as its range;
- go to definition for names the elaborator resolved;
- completion for declarations and builtins;
- document symbols for top-level declarations, with the name token as the
  selection range;
- references to a top-level or local name, with and without the declaration;
- rename of a top-level or local value or type, and prepare-rename, which
  refuses a built-in.  Only the name token is edited; in an import that renames
  the name with `as`, the imported spelling is renamed and the local alias is
  left alone;
- code actions for `E0007`: the did-you-mean replacement the diagnostic carries
  and an `import` of a name another module in the checked program declares.
  A module reached under another directory is not suggested, because its import
  needs the directory form;
- formatting of the whole document in the canonical layout of `fmt`, which is
  what an editor's `format on save` asks for.  A document that does not parse
  is answered with null, so the editor leaves the text alone.

The server reads warning settings from `marr.av` and publishes enabled
unused-binding warnings as diagnostics with severity Warning, tag Unnecessary
(`DiagnosticTag.Unnecessary`) and source `marran`.  They have no error code
and do not stop the analysis.

The server opens any module, not only `module Main`: like `check`, it reads
the file and the imports it reaches, which is what a multi-file project needs.
`run` and `test` still require a `Main` module, because that is a rule about
running a file rather than about reading it.

Hover uses the value scope, so a parameter, `val`, `let`, match pattern or
handler argument describes itself and not a built-in of the same spelling.  A
top-level name shows its declared scheme rather than the type instantiated at
that use; a binder that no expression uses takes its type from the bound
expression.  Hover and go to definition only answer on a lexer name token, so a
word inside a comment or a string is not mistaken for a name.  A parse failure
is reported at the token that caused it, not at the start of the parse.

Names are resolved from the parsed syntax and the loader's tables.  Value
scopes are precise: a parameter, a `val`, a match pattern or a handler argument
shadows a top-level name of the same spelling, and a rename does not touch the
shadowed declaration.  Type and effect parameters are local binders too, so
they do not resolve to a top-level type of the same spelling.

The server keeps a bounded cache of whole-program analyses.  A hit requires the
document text and every imported file to be unchanged, so the cache cannot
serve a stale program; it avoids checking the same text twice after a save or a
reopen.  It does not make a change cheaper: the checker rechecks the whole
program.  Measured in-process with an optimised build, a change takes about
0.10–0.12 s on a 1,000-line file and about 0.28–0.32 s on a 2,000-line file, so
the 300 ms target is met at one thousand lines and reached at two.  Interfaces
are not cached and modules are not rebuilt incrementally, because the measured
latency did not call for it.

A minimal VS Code client lives in
[`editors/vscode`](https://github.com/Fancryer/Marran/tree/0.2/editors/vscode) and is
published as `Fancryer.marr` on the Visual Studio Marketplace.

## 2. Interfaces written by `run` and `check`

When `run` or `check` accepts a file, the compiler writes its interfaces to
`.marran/ilyn` relative to the working directory:

- one file per compilation unit, usually one module;
- `marr.ilyn`, the project index.

A library writes the same interfaces as a program: they describe the unit, not
a run.  The directory is generated and is not committed.  `dump` and the
bundled example suite do not write interfaces.  A write failure is reported as
`E0023`; the file format and hashing rules are in
[`av-profile.md`](av-profile.md) §3 and [`ilyn-schema.md`](ilyn-schema.md).

## 3. Options

| Option | Meaning |
|---|---|
| `--config FILE` | use `FILE` as the project configuration |
| `--input-file FILE`, `-i FILE` | set the source file when the command names no target |
| `--interpreter` | run `run` and `test` with the interpreter instead of TROLL |
| `--vm-trace` | write every TROLL instruction to standard error |
| `--color auto\|always\|never` | whether diagnostics on standard error carry colour |
| `--warn unused.<group>` | enable an unused-warning group; `--warn=unused.<group>` is also accepted |
| `--no-warn unused.<group>` | disable an unused-warning group; `--no-warn=unused.<group>` is also accepted |
| `--help`, `-h` | print the usage and exit 0 |

Options are global: they may appear before the command.  A command may appear
only once.  An unknown option, an unknown dump phase or a missing option
argument is a usage error.  An unknown warning group is `E0022`, and a
`--warn` / `--no-warn` flag overrides the configuration files.

`--color` defaults to `auto`: a diagnostic is painted when standard error is a
terminal and `TERM` is not `dumb`.  `NO_COLOR` (set to anything) and `CLICOLOR=0`
turn colour off, `CLICOLOR_FORCE` (set to anything but `0`) turns it on, and the
flag wins over the three variables in either direction.  On Windows `auto` paints
only where the console reads escape sequences already, which is a Windows
Terminal session (`WT_SESSION`) or a `TERM` inherited from a POSIX layer;
`--color=always` prints them anyway.  The language server and a pipe are plain,
so a redirected diagnostic is byte-for-byte what earlier releases wrote.

`run` and `test` reach for TROLL when the code generator compiled the entry
unit's `main`, and fall back to the interpreter otherwise.  TROLL reads the tree
`build` wrote under `.marran/bamse` and checks it against the current sources;
a missing or stale tree is `E0024` with a request to run `build`, not a silent
rebuild.  `--interpreter` deselects TROLL and needs no artifacts; `--vm-trace`
adds an instruction trace on standard error for a run that TROLL performs, and
reports a fallback there.  Neither flag changes standard output, which is what
keeps a differential run against the interpreter byte-identical (Q24 a).

## 4. Configuration: `marr.av`

### 4.1. Schema

A configuration file is an Av document with bare entries at the top level, or
one map:

```av
; Mårran project
inputFile "src/Main.marr"
args ["--verbose", "input.dat"]
```

The colon and the comma between entries are optional.  A value is one atom,
string, integer, list or map; there is no application.

| Key | Type | Default | Meaning |
|---|---|---|---|
| `inputFile` | string | `main.marr` | the source file a command starts from |
| `modules` | string | `.` | the directory whose `*.marr` files are this project's modules |
| `args` | list of strings | `[]` | arguments passed to the interpreted program |
| `log` | map | unset | the `log.level` used by the command line |
| `warnings` | map | all off | opt-in unused-binding warnings under `warnings.unused` |

`log` has one key, `level`, which is `debug`, `info`, `warn` or `error` in any
case.  When it is set, the command line exports it as `MARR_LOG_LEVEL` before
it runs the program, so `log.default` picks it up; when it is absent, the
caller's `MARR_LOG_LEVEL` is left alone.  The command line only sets the
variable for `run` and `test`, not for `check`, `dump` or `lsp`.

`inputFile` must not be empty.  `modules` names the directory, relative to the
file that declares it, whose `*.marr` files join the search for a bare import;
it is what lets a `tests.marr` at the root import a module from `src/` by its
flat name, and `morko` records it in the lock for a dependency because the
loader reads no package's configuration.  It is a project key: the user
configuration may not set it, and doing so is an error.  Unknown keys,
duplicate keys and values of the wrong type are configuration errors
(`E0022`).

`warnings` has one key, `unused`, a map from a warning group to `true` or
`false`:

```av
warnings {
  unused {
    bindings true
    parameters true
    patterns true
    declarations true
    effectOperations true
    effects true
    imports true
    typeVariables true
    constructors true
    fields true
  }
}
```

Every warning leaf defaults to false, so absent leaves are false unless a
lower layer enables them.  Layers merge per warning leaf, and the command line
overrides the files.  Unknown keys or groups and non-boolean leaves are
configuration errors (`E0022`).

Relative paths in a configuration file are resolved against the directory of
that file, not against the working directory.  A path on the command line is
resolved against the working directory.

### 4.2. Search order

The project configuration is the first of:

1. `--config FILE`, when given;
2. `./marr.av`;
3. `marr.av` in the directory of the target, then in each parent directory.

If none exists, there is no project layer.

The user configuration is always loaded on its own:

| Platform | Location |
|---|---|
| Unix | `$XDG_CONFIG_HOME/marr/marr.av`, or `~/.config/marr/marr.av` |
| Windows | `%APPDATA%\marr\marr.av` when `XDG_CONFIG_HOME` is unset |

### 4.3. Layers

From weakest to strongest:

1. built-in defaults;
2. the user configuration;
3. the project configuration;
4. the file named by `MARR_CONFIG`;
5. the command line.

A layer only states the fields it changes.  Within `warnings.unused`, each
warning leaf merges independently: an absent leaf leaves the lower layer's
value in place, and the command line's `--warn` / `--no-warn` flags override
the files.  `MARR_CONFIG` names one extra file; it is the only environment
variable that affects the configuration.

### 4.4. Errors

A configuration problem is reported with the ordinary diagnostic renderer and
exit code `2`.  It never aborts through a Haskell exception.

### 4.5. Unused warnings

Unused-binding warnings are opt-in and off by default.  A group can be enabled
or disabled in `marr.av` under `warnings.unused` (§4.1) or with
`--warn unused.<group>` and `--no-warn unused.<group>`; the command line wins
over every configuration layer.  An unknown group is `E0022`.

| Group | Warns about |
|---|---|
| `bindings` | local `val`, `var` and `imm` and `let` bindings, except record-pattern bindings (`fields`) |
| `parameters` | function, lambda and handler parameters, and the `then`-binding |
| `patterns` | names bound in `match` patterns and `as` patterns |
| `declarations` | types, functions, enums, rows and effects |
| `effectOperations` | operations declared in effects and unused by the file |
| `effects` | concrete effect names in declared signature rows that the function body does not perform; row variables and `main` are skipped, and exported functions are still checked |
| `imports` | imported names and modules unused by the file |
| `typeVariables` | unused type, effect and row parameters |
| `constructors` | unused enum constructors |
| `fields` | named fields in record types and literals unused by access, update or destructuring, and record-pattern bindings in `let #{val x} = r` whose bound name is never used |

Visibility follows the module's exports: a declaration named in an explicit
export list is considered used, and so is every declaration in a library
module without an export list.  In `module Main` without an export list, only
declarations reachable from `main` are considered used.

With a group enabled, `check`, `run`, `test` and `build` print `warning: ...`
lines to standard error.  Standard output and exit codes are unchanged, and
warnings carry no error code and do not fail a command.  `dump` is untouched
and prints no warnings.  The language server reads the same settings from
`marr.av` and publishes warnings as diagnostics with severity Warning, tag
Unnecessary and source `marran`.

## 5. Exit codes

| Code | Meaning |
|---|---|
| `0` | success |
| `1` | the interpreted program failed, or `fmt --check` found a file that is not canonical |
| `2` | a usage or configuration error |
| `3` | a lexer, parser, elaboration or type error, or `fmt` cannot read or decode a source |

## 6. Examples

Run the configured program with its configured arguments:

```sh
marran-exe run
```

Check a single file, ignoring the configured `inputFile`:

```sh
marran-exe check src/Main.marr
```

Print the typed program:

```sh
marran-exe dump infer --format pretty src/Main.marr
```

Pass arguments to the program:

```sh
marran-exe run src/Main.marr -- --verbose input.dat
```

Use a project configuration explicitly:

```sh
marran-exe --config tools/marr.av check src/Main.marr
```

Start the language server over stdio (normally done by an editor):

```sh
marran-exe lsp
```
