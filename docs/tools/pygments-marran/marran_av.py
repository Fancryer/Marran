"""A Pygments lexer for the two Av profiles of Mårran.

Both profiles share the data core in ``docs/reference-manual/13-artifacts.md`` §13.1: maps, lists,
strings, integers, atoms and ``;`` comments.  The profiles differ in whether
the colon is required and whether the document is one map, but those are parser
rules; lexically they are the same language.  This lexer is presentation only.
"""

import re

from pygments.lexer import RegexLexer
from pygments.token import (
    Comment,
    Keyword,
    Name,
    Number,
    Punctuation,
    String,
    Text,
    Whitespace,
)

__all__ = ["MarranAvLexer"]

_STRING = r'"(?:\\[\s\S]|[^"\\\n])*"'
_STRING_OPEN = r'"(?:\\[\s\S]|[^"\\\n])*'

_COMMON = [
    (r"[ \t\r\n]+", Whitespace),
    (r";[^\n]*", Comment.Single),
]

_KEY = [
    (r"[ \t\r\n]+", Whitespace),
    (r";[^\n]*", Comment.Single),
    (r":", Punctuation),
    (_STRING, String.Double, "#pop"),
    (_STRING_OPEN, String.Double, "#pop"),
    (r"-?\d+", Number.Integer, "#pop"),
    (r"(?:true|false)\b", Keyword.Constant, "#pop"),
    (r"[A-Za-z_][A-Za-z0-9_]*", Name, "#pop"),
    (r"\[", Punctuation, ("#pop", "list")),
    (r"\{", Punctuation, ("#pop", "map")),
    # Placeholders such as `?` in the schema examples are plain text.
    (r".", Text),
]

_MAP = _COMMON + [
    (r"\}", Punctuation, "#pop"),
    (r",", Punctuation),
    (r"[A-Za-z_][A-Za-z0-9_]*", Name.Label, "key"),
    (_STRING, String.Double, "key"),
    (r".", Text),
]

_LIST = _COMMON + [
    (r"\]", Punctuation, "#pop"),
    (r",", Punctuation),
    (r"\[", Punctuation, "list"),
    (r"\{", Punctuation, "map"),
    (_STRING, String.Double),
    (_STRING_OPEN, String.Double),
    (r"-?\d+", Number.Integer),
    (r"(?:true|false)\b", Keyword.Constant),
    (r"[A-Za-z_][A-Za-z0-9_]*", Name),
    (r".", Text),
]

_ROOT = _COMMON + [
    (r"\{", Punctuation, "map"),
    (r"\[", Punctuation, "list"),
    (r",", Punctuation),
    (r"[A-Za-z_][A-Za-z0-9_]*", Name.Label, "key"),
    (_STRING, String.Double, "key"),
    (r"}", Punctuation),
    (r"\]", Punctuation),
    (r":", Punctuation),
    (r".", Text),
]


class MarranAvLexer(RegexLexer):
    """Lexer for ``marr.av``, ``morko.av`` and ``ilyn`` documents."""

    name = "Av (Mårran profile)"
    aliases = ["av", "ilyn"]
    filenames = ["*.av", "*.ilyn"]
    mimetypes = ["text/x-av"]

    flags = re.MULTILINE

    tokens = {
        "root": _ROOT,
        "key": _KEY,
        "map": _MAP,
        "list": _LIST,
    }
