import unittest

from pygments import lex
from pygments.lexers import get_lexer_by_name
from pygments.token import (
    Comment,
    Keyword,
    Name,
    Number,
    Operator,
    Punctuation,
    String,
)

from marran_lexer import MarranLexer


def tokens(source):
    return [(token, value) for token, value in lex(source, MarranLexer()) if value.strip()]


class MarranLexerTest(unittest.TestCase):
    def test_pygments_finds_the_lexer_by_alias(self):
        self.assertIsInstance(get_lexer_by_name("marr"), MarranLexer)
        self.assertIsInstance(get_lexer_by_name("marran"), MarranLexer)

    def test_declaration_and_types(self):
        kinds = {token for token, _ in tokens("funct f (x Int) : Int = x")}
        self.assertIn(Keyword.Declaration, kinds)
        self.assertIn(Name.Class, kinds)

    def test_operators_and_numbers(self):
        self.assertIn((Operator, "+"), tokens("x + 1"))
        self.assertIn((Number.Integer, "1"), tokens("x + 1"))
        self.assertIn((Number.Float, "1e3"), tokens("1e3"))
        self.assertIn((Number.Hex, "0xFF"), tokens("0xFF"))

    def test_strings_follow_single_quotes_and_escapes(self):
        self.assertIn((String, "'a\\nb'"), tokens("'a\\nb'"))
        self.assertIn((String, "'it\\'s'"), tokens("'it\\'s'"))

    def test_line_comment(self):
        self.assertIn((Comment.Single, "//| note"), tokens("x //| note"))

    def test_plain_slashes_are_not_a_comment(self):
        kinds = [token for token, _ in tokens("// not a comment")]
        self.assertNotIn(Comment.Single, kinds)

    def test_block_comment(self):
        source = "/| a | b\n|\\ x"
        parts = tokens(source)
        comment = "".join(value for token, value in parts if token is Comment.Multiline)
        self.assertEqual("/| a | b\n|\\", comment)
        self.assertIn((Name, "x"), parts)

    def test_constructor_pattern(self):
        self.assertEqual(
            [(Punctuation, "#"), (Name.Class, "Some")],
            [
                (token, value)
                for token, value in tokens("#Some x")
                if token is not Name
            ],
        )

    def test_type_variable(self):
        self.assertIn((Name.Variable, "`R"), tokens("funct f () : `R Int"))

    def test_infix_name(self):
        self.assertIn((Name.Function, "`++`"), tokens("'a' `++` 'b'"))

    def test_qualified_name(self):
        self.assertEqual(
            [(Name.Namespace, "Maybe"), (Operator, "::"), (Name, "map")],
            [
                (token, value)
                for token, value in tokens("Maybe::map")
                if value.strip() and token is not Name.Class
            ],
        )
        self.assertEqual(
            [
                (Name.Namespace, "p"),
                (Operator, "::"),
                (Name.Namespace, "M"),
                (Operator, "::"),
                (Name, "op"),
            ],
            [
                (token, value)
                for token, value in tokens("p::M::op")
                if value.strip() and token is not Name.Class
            ],
        )

    def test_current_keywords(self):
        for word in ("foreign", "opaque"):
            self.assertIn((Keyword.Declaration, word), tokens(word))
        for word in ("rec", "using", "end"):
            self.assertIn((Keyword, word), tokens(word))
        for word in ("pattern", "demands", "ensures", "unwinds"):
            self.assertIn((Keyword.Reserved, word), tokens(word))

    def test_signed_literals(self):
        self.assertIn((Number.Integer, "-1"), tokens("-1"))
        self.assertIn((Number.Float, "-3.5"), tokens("-3.5"))
        self.assertIn((Number.Hex, "-0x10"), tokens("-0x10"))
        self.assertEqual(
            [(Operator, "-"), (Number.Integer, "1")], tokens("- 1")
        )


if __name__ == "__main__":
    unittest.main()
