# Command line and configuration

The quickstart used one command and one file.  This chapter passes arguments
and standard input to a program, then stores the defaults in a project
configuration.  The complete reference is
[Command line and configuration](../reference-manual/12-cli.md).

## 1. Two programs

The argument example prints what it received:

```marr
--8<-- "app/marr/guide/03-cli/echo_args.marr"
```

`System` in the effect row is what provides `args`: `args ()` returns the
program's own arguments as `[String]` and `length` returns the length of an
array.  `$` applies a function to everything on its right, so
`sayn $ length $ args ()` is `sayn (length (args ()))`.

Run it with two arguments.  Everything after `--` goes to the program and not
to the compiler:

```marr-sh
marran run echo_args.marr -- alpha beta
```

```text
[alpha, beta]
2
(done)
```

The standard-input example reads one integer and doubles it:

```marr
--8<-- "app/marr/guide/03-cli/read_int.marr"
```

`Input` is the effect behind `read_int`.  The program does not open a file;
it reads the process's standard input, so the usual shell redirection works:

```marr-sh
printf '21\n' | marran run read_int.marr
```

```text
42
(done)
```

A backtick pair turns a function into an infix operator: `` `*` `` is
multiplication.  Chapter 8 covers `$` and operators in more detail.

## 2. Choosing the file

A command takes one target.  The `.marr` suffix is optional, and with no
target the compiler runs the configured `inputFile`, which defaults to
`main.marr`:

```marr-sh
marran run hello          # the same as hello.marr
marran run                # inputFile, normally main.marr
marran                    # with no command, the same as marran run
marran check hello.marr   # type-check only
```

A target that contains a path separator is used exactly as written.  A bare
name is also looked up in the bundled example directories (`app/marr` and its
neighbours); that is how the compiler's own examples run, and a project
normally uses explicit file names.

The other commands are listed in the reference: `dump` stops after one phase,
`build` writes the `ilyn` and BAMSE artifacts, `lsp` starts the language server
for an editor, `doc` and `docs` print structured declaration documentation,
`completions` writes a script for bash, zsh, fish or PowerShell, `--help`
prints the usage and `--version` prints the compiler version.  `run` and `test` use TROLL unless `--interpreter` is given, and
`--vm-trace` prints the instructions it executes.

## 3. Project configuration

A file named `marr.av` in the project directory supplies defaults:

```av
; marr.av
inputFile "echo_args.marr"
args ["alpha", "beta"]
```

With that file in the current directory, `marran run` prints the same two
lines as the explicit command.  Relative paths inside a configuration are
resolved against the configuration file's directory, so a project that keeps
its sources in `src/` writes:

```av
inputFile "src/Main.marr"
args ["--verbose", "input.dat"]
```

The configuration is merged in layers, weakest first: built-in defaults, the
user configuration in `~/.config/marr/marr.av`, the project `marr.av`, the
file named by the `MARR_CONFIG` environment variable, and the command line.
A layer only states the fields it changes.  `--config FILE` reads a specific
project file and `--input-file FILE` (or `-i`) overrides the target:

```marr-sh
marran --config ci.marr.av run
marran -i src/Other.marr check
```

Unknown keys, duplicate keys and values of the wrong type are configuration
errors (`E0022`), reported like any other diagnostic.

### Unused-binding warnings

Unused-binding warnings are off by default.  A project can opt into groups in
`marr.av`; absent groups stay false:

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

Each group covers one kind of unused name, such as `bindings` for local
bindings or `imports` for imported names and modules.  Layers merge warning
leaves independently, so a lower layer's leaf is kept unless a higher layer
names the same leaf.  The command line can override any leaf with
`--warn unused.<group>` or `--no-warn unused.<group>`.  When a group is
enabled, `check`, `run`, `test` and `build` print `warning:` lines to standard
error without changing standard output or exit codes; warnings have no error
code and never fail a command.
An unknown group is `E0022`.  The reference lists
[all groups and their exact rules](../reference-manual/12-cli.md#125-unused-warnings).

## 4. Exit codes

| Code | Meaning |
|---|---|
| `0` | success |
| `1` | the interpreted program failed |
| `2` | a usage or configuration error |
| `3` | a lexer, parser, elaboration or type error |

The exit code is what a script or a continuous-integration job sees; the
diagnostics on stderr are for the person reading the log.

## 5. Next

Chapter 6, *Values, literals and types*, starts the language proper.
