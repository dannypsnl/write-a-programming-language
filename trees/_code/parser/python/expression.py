import re


class ParseError(Exception):
    pass


class Tokens:
    def __init__(self, text):
        self.items = re.findall(r"\d+|\S", text)
        self.position = 0

    def peek(self):
        return self.items[self.position] if self.position < len(self.items) else None

    def advance(self):
        token = self.peek()
        self.position += 1
        return token


def parse_integer(tokens):
    token = tokens.peek()
    if token is None or not token.isdigit():
        raise ParseError(f"expected integer, got {token}")
    return int(tokens.advance())


def expect_oneof(tokens, *operators):
    if tokens.peek() not in operators:
        raise ParseError(f"expected one of {operators}, got {tokens.peek()}")
    return tokens.advance()


def try_oneof(tokens, *operators):
    return tokens.advance() if tokens.peek() in operators else None


def parse_expr_left_recursive(tokens):
    left_expr = parse_expr_left_recursive(tokens)
    op = expect_oneof(tokens, "*", "+")
    right_expr = parse_expr_left_recursive(tokens)
    return (op, left_expr, right_expr)


def parse_expr_right_recursive(tokens):
    left_expr = parse_integer(tokens)
    op = try_oneof(tokens, "*", "+")
    if op is None:
        return left_expr
    right_expr = parse_expr_right_recursive(tokens)
    return (op, left_expr, right_expr)


def parse_expr(tokens):
    left_expr = parse_term(tokens)
    if try_oneof(tokens, "+") is None:
        return left_expr
    return ("+", left_expr, parse_expr(tokens))


def parse_term(tokens):
    left_expr = parse_integer(tokens)
    if try_oneof(tokens, "*") is None:
        return left_expr
    return ("*", left_expr, parse_term(tokens))


PRECEDENCE = {"+": 1, "-": 1, "*": 2, "/": 2, "^": 3}
RIGHT_ASSOCIATIVE = {"^"}


def parse_expression(tokens):
    return parse_expression_1(tokens, parse_integer(tokens), 0)


def parse_expression_1(tokens, lhs, min_precedence):
    lookahead = tokens.peek()
    while lookahead in PRECEDENCE and PRECEDENCE[lookahead] >= min_precedence:
        op = lookahead
        tokens.advance()
        rhs = parse_integer(tokens)
        lookahead = tokens.peek()
        while lookahead in PRECEDENCE and (
            PRECEDENCE[lookahead] > PRECEDENCE[op]
            or (lookahead in RIGHT_ASSOCIATIVE and PRECEDENCE[lookahead] == PRECEDENCE[op])
        ):
            rhs = parse_expression_1(tokens, rhs, PRECEDENCE[lookahead])
            lookahead = tokens.peek()
        lhs = (op, lhs, rhs)
    return lhs
