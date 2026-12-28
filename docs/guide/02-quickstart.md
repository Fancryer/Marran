# Quickstart

This chapter writes the smallest complete program and runs it.  Nothing but
an empty directory and the compiler from
[Installation](01-installation.md) is needed.

## 1. Write the program

Create `hello.marr`:

```marr
--8<-- "app/marr/guide/02-quickstart/hello.marr"
```

The four lines carry the whole program:

| Part | Meaning |
|---|---|
| `module Main` | names the module.  `run` requires the entry module to be called `Main`. |
| `import @native Output [sayn]` | imports the `Output` module and adds its operation `sayn` to the unqualified scope.  Without this line `sayn` is out of scope. |
| `funct main () : {Output} () = ...` | declares `main`: no parameters, the effect row `{Output}`, and the result type `()` (unit).  `run` needs a `main` of exactly this shape. |
| `sayn 'Hello, world!'` | writes the text and a newline and returns `()`.  Text literals use single quotes. |

The spaces around the colons and the equals sign are the conventional
formatting; the layout of the body is what matters.  A declaration ends at the
next declaration, not at a semicolon.

## 2. Run it

```marr-sh
marran run hello.marr
```

```text
Hello, world!
(done)
```

`(done)` is printed by `marran run` after a successful run; it marks the
end of the command, not of the program's output.  The guide's examples are
checked against the program's own lines only.

To type-check without running, and to print the version:

```marr-sh
marran check hello.marr
marran --version
```

`check` is silent when the program is accepted, and `--version` prints
`marran 0.3.0.5`.

## 3. What the compiler did

`run` sends the file through the same front end as every other command:

1. the lexer and the parser build the syntax tree;
2. elaboration resolves every name and checks the module header and imports;
3. type inference checks the program against the declared effect row and
   result type;
4. the program runs: `main` is evaluated by TROLL when the code generator
   compiled it, and by the interpreter otherwise.

An accepted program also has its interfaces written to `.marran/ilyn` in the
working directory.  That directory is generated: make sure your version
control ignores it.

## 4. When something is wrong

Delete the `import @native Output [sayn]` line and run the program again.
The compiler reports the first name it cannot resolve:

```text
error[E0007]: `sayn` is not in scope
 --> hello.marr:4:3
  |
4 |   sayn 'Hello, world!'
  |   ^^^^
  |
  = sayn
  = sayn 'Hello, world!'
  = funct main
```

The header carries a stable code (`E0007`), the location and the offending
line; the `=` lines are the expression chain the checker passed through.
Chapter 17 explains the codes.  The process exit code is `3` for a program
the front end rejects and `1` for a program that fails while running; both are
listed in [the command line reference](../reference-manual/12-cli.md#126-exit-codes).

## 5. Next

[Command line and configuration](03-cli.md) runs the same program with
arguments and standard input, and gives a project its defaults.
