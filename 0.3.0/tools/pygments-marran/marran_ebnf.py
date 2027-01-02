"""A Pygments lexer for the EBNF notation used in the Mårran documents.

Pygments' built-in EbnfLexer expects `=` in a production and treats `::=` as
an error.  The reference uses `::=`, and `docs/patterns.md` uses a line form
with `:` and `//` comments, so this lexer covers both.  It is documentation
tooling, not a grammar parser.
"""

import re

from pygments.lexer import RegexLexer, bygroups
from pygments.token import (
    Comment,
    Name,
    Operator,
    Punctuation,
    String,
    Text,
    Whitespace,
)

__all__ = ["MarranEbnfLexer"]


class MarranEbnfLexer(RegexLexer):
    """Lexer for the grammar notation in the Mårran reference."""

    name = "Mårran EBNF"
    aliases = ["marr-ebnf"]
    filenames = []
    mimetypes = ["text/x-ebnf"]

    flags = re.MULTILINE

    tokens = {
        "root": [
            (r"\s+", Whitespace),
            (r"//[^\n]*", Comment.Single),
            (r"/\|", Comment.Multiline, "block-comment"),
            # A production begins at the start of a line: `name ::= ...` in
            # the reference, or `name:` in the pattern-layer note.
            (
                r"^([A-Za-z_][A-Za-z0-9_-]*)(\s*)(::=|:)",
                bygroups(Name.Function, Whitespace, Operator),
            ),
            # Terminals are quoted; the reference uses both spellings.  A
            # single-quoted terminal contains no quote, and `"\'"` is the
            # escape sequence written with double quotes.
            (r"'[^'\n]*'", String),
            (r'"[^"\n]*"', String),
            (r"::=|\|->|<-|=>|->|\.\.\.", Operator),
            (r"[|?:*+]", Operator),
            (r"[()\[\]{};]", Punctuation),
            (r"[A-Z][A-Za-z0-9_-]*", Name.Class),
            (r"[A-Za-z_][A-Za-z0-9_-]*", Name),
            (r"\.", Operator),
            (r".", Text),
        ],
        "block-comment": [
            (r"\|\\", Comment.Multiline, "#pop"),
            (r"[^|]+", Comment.Multiline),
            (r"\|", Comment.Multiline),
        ],
    }
