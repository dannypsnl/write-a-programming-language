#import "../../../_lib/source.typ": snippet, python-def

In this section we would use #link("https://docs.raku.org/language/grammars")[grammar] of #link("https://raku.org")[Raku] (formerly Perl 6) to build a parser. Can a parser be generated? Sure, though I do not recommend it in production, but for simple stuff that was fine.

Here we were going to talk about natural number arithmetic syntax which supprts plus: `+`, times(multiple): `*`, minus: `-` and divide: `/`.

#snippet("parser/raku/calculator.raku", "perl", from: "^grammar", to: "^}")

Just like regex, `\d+` is at least one digit.

This is a very short syntax, even C lanugage syntax has 954 lines: https://github.com/antlr/grammars-v4/blob/master/c/C.g4 , cpp even has 1940 lines: https://github.com/antlr/grammars-v4/blob/master/cpp/CPP14.g4 in Antlr4(another parser generator).

Forget about that, at here code generator was really useful, we can quickly generate the Parser for our purpose. Then we can create an interpreter based on it:

#snippet("parser/raku/calculator.raku", "perl", from: "^class", to: "^}")

Each method is named after the grammar rule it handles, for example `calc-op:sym<mult>` handles the rule with the same name. Then we can use it:

#snippet("parser/raku/calculator.raku", "perl", from: "^say")

This one basically not good enough, it can't handle parentheses, can't handle `2*2+3`, as the last line shows. But anyway shows how interpreter work.

Now consider a manual parser, how would it looks like? It actually easy to build up. Consider the following Java program, it parses an addition of two numbers:

#snippet("parser/java/ManualParser.java", "java", from: "^    static BinaryExpression parseAddition", to: "^    }$")

This is of course too exaggerated, but can show why handling input stream is not a good idea. That's why we introduce Lexer layer.
