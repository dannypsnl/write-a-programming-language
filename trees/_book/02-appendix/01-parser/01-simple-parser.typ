In this section we would use Perl6 to build a parser. Can a parser be generated? Sure, though I do not recommend it in production, but for simple stuff that was fine.

Here we were going to talk about natural number arithmetic syntax which supprts plus: `+`, times(multiple): `*`, minus: `-` and divide: `/`.

```perl
grammar Calculator {
    token TOP { <calc-op> }

    proto rule calc-op          {*}
          rule calc-op:sym<mult> { <num> '*' <num> }
          rule calc-op:sym<div> { <num> '/' <num> }
          rule calc-op:sym<add> { <num> '+' <num> }
          rule calc-op:sym<sub> { <num> '-' <num> }
    # just like regex, \d+ is at least one digit
    token num { \d+ }
}
```

This is a very short syntax, even C lanugage syntax has 954 lines: https://github.com/antlr/grammars-v4/blob/master/c/C.g4 , cpp even has 1940 lines: https://github.com/antlr/grammars-v4/blob/master/cpp/CPP14.g4 in Antlr4(another parser generator).

Forget about that, at here code generator was really useful, we can quickly generate the Parser for our purpose. Then we can create an interpreter based on it:

```perl
class Calculations {
    method TOP              ($/) { make $<calc-op>.made; }
    # if you are not familiar with Perl just like me, notice that `calc-op` mapping to each grammar
    method calc-op:sym<mult> ($/) { make [*] $<num> }
    method calc-op:sym<div> ($/) { make [/] $<num> }
    method calc-op:sym<add> ($/) { make [+] $<num>; }
    method calc-op:sym<sub> ($/) { make [-] $<num>; }
}

say '2+2 = ' ~ Calculator.parse('2+2', actions => Calculations).made;
say '2*3 = ' ~ Calculator.parse('2*3', actions => Calculations).made;
```

This one basically not good enough, it can't handle parentheses, can't handle `2 * 2 + 3`. But anyway shows how interpreter work.

Now consider a manual parser, how would it looks like? It actually easy to build up. Consider the following Java program:

```java
Scanner s = new Scanner(input);
StringBuilder number = new StringBuilder("");
char c = s.next().charAt(0);
while (Character.isDigit(c)) {
    number.append(c);
    c = s.next().charAt(0);
}
// now c must not a digit
while (Character.isSpace(c)) {
    c = s.next().charAt(0); // skip whitespace
}
if (c === '+') {
    c = s.next().charAt(0);
} else {
    throw new SyntaxException("allow + operator only");
}
while (Character.isSpace(c)) {
    c = s.next().charAt(0); // skip whitespace
}
StringBuilder number2 = new StringBuilder("");
char c = s.next().charAt(0);
while (Character.isDigit(c)) {
    number2.append(c);
    c = s.next().charAt(0);
}
return new BinaryExpression(number, number2, Operator("+"));
```

This is of course too exaggerated, but can show why handling input stream is not a good idea. That's why we introduce Lexer layer.
