"""Pygments lexers for Mårran command synopses and short shell examples.

The guide and reference show two related things in fenced blocks: command
synopses such as ``morko check|fetch|build [name]`` and shell examples such as
``marran-exe run hello.marr``.  Bash highlighting colours strings, variables
and comments but leaves commands, flags and paths uncoloured, while a synopsis
is not shell syntax at all.

Both lexers are deliberately presentational.  The synopsis lexer highlights
commands, subcommands, flags, metavariables and alternation; the shell lexer
highlights commands, pipelines, flags, strings, comments and variables.  They
are not parsers; a complex shell script should keep the ordinary ``sh`` lexer.
"""

import re

from pygments.lexer import RegexLexer, bygroups
from pygments.token import (
    Comment,
    Generic,
    Name,
    Operator,
    Punctuation,
    String,
    Text,
    Whitespace,
)

__all__ = ["MarranCliLexer", "MarranShLexer"]

_TOOLS = r"(?:\./)?(?:marran-exe|morko)"


class MarranCliLexer(RegexLexer):
    """Lexer for command synopses such as ``morko check|fetch [name]``."""

    name = "Mårran command synopsis"
    aliases = ["cli", "marr-cli"]
    filenames = []
    mimetypes = []

    flags = re.MULTILINE

    tokens = {
        "root": [
            (r"[ \t\r\n]+", Whitespace),
            (r"(?<!\S)#[^\n]*", Comment.Single),
            # The project tools followed by a subcommand at line start.
            (
                r"^([ \t]*)(" + _TOOLS + r")([ \t]+)([a-z][A-Za-z0-9-]*)",
                bygroups(Whitespace, Name.Function, Whitespace, Name.Function),
            ),
            (
                r"^([ \t]*)(" + _TOOLS + r")(?![\w.-])",
                bygroups(Whitespace, Name.Function),
            ),
            # Metavariables in caps before the generic line-start command so
            # that `COMMAND ...` and `ARGS...` in a synopsis are not commands.
            (r"\b[A-Z][A-Z0-9_-]*\b", Name.Variable),
            # A command at line start.
            (
                r"^([ \t]*)([A-Za-z_][A-Za-z0-9_./-]*)",
                bygroups(Whitespace, Name.Function),
            ),
            # Flags.
            (r"(?<![\w./-])--[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            (r"(?<![\w./-])-[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            # Metavariables.
            (r"<[A-Za-z][A-Za-z0-9_-]*>", Name.Variable),
            (
                r"(\[)([a-z][A-Za-z0-9_-]*)(\])",
                bygroups(Punctuation, Name.Variable, Punctuation),
            ),
            (r"\[", Punctuation, "optional"),
            # Operators and punctuation.
            (r"\|", Operator),
            (r"\.\.\.", Punctuation),
            (r"\]|,|@", Punctuation),
            # A bare word outside brackets names a command or subcommand.
            (r"[A-Za-z_][A-Za-z0-9_.-]*", Name.Function),
            (r".", Text),
        ],
        "optional": [
            (r"[ \t\r\n]+", Whitespace),
            (r"(?<!\S)#[^\n]*", Comment.Single),
            (r"\]", Punctuation, "#pop"),
            (r"\b[A-Z][A-Z0-9_-]*\b", Name.Variable),
            (r"<[A-Za-z][A-Za-z0-9_-]*>", Name.Variable),
            (r"(?<![\w./-])--[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            (r"(?<![\w./-])-[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            (r"\|", Operator),
            (r"\.\.\.", Punctuation),
            (r"\[|,|@", Punctuation),
            # Inside an optional group a bare word is usually a value.
            (r"[A-Za-z_][A-Za-z0-9_.-]*", Name),
            (r".", Text),
        ],
    }


class MarranShLexer(RegexLexer):
    """Lexer for the short shell examples in the Mårran documentation."""

    name = "Mårran shell example"
    aliases = ["marr-sh", "marran-sh"]
    filenames = []
    mimetypes = []

    flags = re.MULTILINE

    tokens = {
        "root": [
            (r"[ \t\r\n]+", Whitespace),
            (r"(?<!\S)#[^\n]*", Comment.Single),
            (r"'(?:\\.|[^'\\])*'", String.Single),
            (r"'(?:\\.|[^'\\])*", String.Single),
            (r'"(?:\\.|[^"\\])*"', String.Double),
            (r'"(?:\\.|[^"\\])*', String.Double),
            # A prompt and the command that follows it.
            (
                r"^(\$ )(" + _TOOLS + r")([ \t]+)([a-z][A-Za-z0-9-]*)",
                bygroups(Generic.Prompt, Name.Function, Whitespace, Name.Function),
            ),
            (
                r"^(\$ )([A-Za-z_][A-Za-z0-9_./-]*)",
                bygroups(Generic.Prompt, Name.Function),
            ),
            # The project tools followed by a subcommand at line start.
            (
                r"^([ \t]*)(" + _TOOLS + r")([ \t]+)([a-z][A-Za-z0-9-]*)",
                bygroups(Whitespace, Name.Function, Whitespace, Name.Function),
            ),
            (
                r"^([ \t]*)(" + _TOOLS + r")(?![\w.-])",
                bygroups(Whitespace, Name.Function),
            ),
            # A shell variable assignment at line start.
            (
                r"^([ \t]*)([A-Za-z_][A-Za-z0-9_]*)(=)",
                bygroups(Whitespace, Name.Variable, Operator),
            ),
            # A command at line start.
            (
                r"^([ \t]*)([A-Za-z_][A-Za-z0-9_./-]*)",
                bygroups(Whitespace, Name.Function),
            ),
            # A command after a pipe, &&, || or command substitution.
            (
                r"(\|\||&&|\|)([ \t]*)([A-Za-z_][A-Za-z0-9_./-]*)",
                bygroups(Operator, Whitespace, Name.Function),
            ),
            (
                r"(\$\()([ \t]*)([A-Za-z_][A-Za-z0-9_./-]*)",
                bygroups(Operator, Whitespace, Name.Function),
            ),
            # Long and short flags.
            (r"(?<![\w./-])--[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            (r"(?<![\w./-])-[A-Za-z][A-Za-z0-9-]*", Name.Attribute),
            (r"\$[A-Za-z_][A-Za-z0-9_]*", Name.Variable),
            # Operators and punctuation.
            (r"\|\||&&|>>|\||>|<|;|=|\(|\)", Operator),
            (r"\.\.\.", Punctuation),
            (r"\[|\]|,|@", Punctuation),
            # Ordinary arguments, paths and URLs.
            (r"[^\s|&;<>()'\"#\[\],@]+", Name),
            (r".", Text),
        ]
    }
