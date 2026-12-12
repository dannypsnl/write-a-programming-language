#import "../../../_lib/source.typ": snippet, python-def

A manual parser is powerful, but on the other hand it takes a lot of effort. Before you jump into writing a manual parser and never go back again, ensure that parser generator cannot handle your case.

Write a manual parser didn't need many parsing background knowledge, surprising, but heavy repetitive work. Because simply porting *LL* syntax can handle about 90% job. For example, an assignment syntax `<type> <name> = <expr>;` can use the following parser:

```py
typ = parse_type()
name = parse_identifier()
expect_symbol('=')
expr = parse_expr()
expect_symbol(';')
return Assign(typ=typ, name=name, expr=expr)
```

However, there has an annoying case: *expression parsing*. How this became the big problem for newbies? If we follow *LL* strict conversion from syntax as below:

```bnf
expr ::=
  expr "*" expr
  | expr "+" expr
  | // ignore others
```

the conversion is:

#python-def("parser/python/expression.py", "parse_expr_left_recursive")

This is *left recursive*, `parse_expr_left_recursive` would keep calling itself and never end(or stack overflow, depend on which language you're using).

Clever as you, might thought out how to fix this quickly:

```bnf
expr ::=
  integer "*" expr
  | integer "+" expr
  | integer
```

here is conversion:

#python-def("parser/python/expression.py", "parse_expr_right_recursive")

Here `try_oneof` returns `None` instead of failing when the next token is not an operator, so a missing operator means the expression ends, while an error on the right hand side still goes up to the caller.

It would work, until you have to handle *operator precedence*. For example, `*` would usually be applied before `+`. As clever as you, get the solution quickly again:

```bnf
expr ::=
  term "+" expr
  | term
term ::=
  integer "*" term
  | integer
```

#python-def("parser/python/expression.py", "parse_expr", "parse_term")

`*` is in the lower level `term`, so it binds tighter than `+`. However, every new precedence level needs a new rule and a new function, the implementation work becomes quite heavy when operators grow. These rules are also right recursive, so if we add `-` to `expr`, `8 - 2 - 1` would be parsed as `8 - (2 - 1)`.

To solve all problem in once, we need a better way to handle this, and that is operator precedence parser, below is the pseudo code from #link("https://en.wikipedia.org/wiki/Operator-precedence_parser")[Wikipedia] written in Python:

#snippet("parser/python/expression.py", "py", from: "^PRECEDENCE", to: "^RIGHT_ASSOCIATIVE")

#python-def("parser/python/expression.py", "parse_expression", "parse_expression_1")

The outer loop handles operators whose precedence is at least `min_precedence`, the inner loop lets an operator with higher precedence (or a right associative operator with the same precedence) take `rhs` first. Thus `1 + 2 * 3` gets `1 + (2 * 3)`, `8 - 2 - 1` gets `(8 - 2) - 1`, and `2 ^ 3 ^ 2` gets `2 ^ (3 ^ 2)`.
