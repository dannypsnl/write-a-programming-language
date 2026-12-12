import unittest

from expression import (
    ParseError,
    Tokens,
    parse_expr,
    parse_expr_left_recursive,
    parse_expr_right_recursive,
    parse_expression,
)


class ExpressionTest(unittest.TestCase):
    def test_left_recursion_never_ends(self):
        with self.assertRaises(RecursionError):
            parse_expr_left_recursive(Tokens("1 + 2"))

    def test_right_recursion_ignores_precedence(self):
        self.assertEqual(parse_expr_right_recursive(Tokens("1 * 2 + 3")), ("*", 1, ("+", 2, 3)))

    def test_right_recursion_reports_error_on_right_hand_side(self):
        with self.assertRaises(ParseError):
            parse_expr_right_recursive(Tokens("1 + *"))

    def test_grammar_with_precedence(self):
        self.assertEqual(parse_expr(Tokens("1 * 2 + 3")), ("+", ("*", 1, 2), 3))
        self.assertEqual(parse_expr(Tokens("1 + 2 * 3")), ("+", 1, ("*", 2, 3)))

    def test_precedence_climbing(self):
        self.assertEqual(parse_expression(Tokens("1 + 2 * 3")), ("+", 1, ("*", 2, 3)))
        self.assertEqual(parse_expression(Tokens("8 - 2 - 1")), ("-", ("-", 8, 2), 1))
        self.assertEqual(parse_expression(Tokens("2 ^ 3 ^ 2")), ("^", 2, ("^", 3, 2)))
        self.assertEqual(parse_expression(Tokens("1 * 2 + 3 * 4")), ("+", ("*", 1, 2), ("*", 3, 4)))


if __name__ == "__main__":
    unittest.main()
