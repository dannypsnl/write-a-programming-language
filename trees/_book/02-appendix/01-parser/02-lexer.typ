#import "../../../_lib/source.typ": snippet, python-def

Lexer is an optional, the correct way to describe it was a helper component, we would need it when the token was trying to reduce the concept we have to consider. If we don't use lexer, when we parsing

```cpp
class Foo {}
```

we could write down:

```py
identifier = take_char_until_one_of([' ', '\n'])
if identifier == "class":
    name_of_class = take_char_until_one_of([' ', '\n'])
    require('{')
    require('}')
else:
    # parse different rule
```

Which was very low-level program, we have to handle each space and newline and remember when we don't need them. For many language we can extract out lexer/tokenizer to do these. The idea was we don't have to directly work with string, but with token, a token could contain `location`, `content`, `type` these information to help parser keep doing the parsing. A lexer can directly skip whitespace and newline, update location information and normalize the content of token(for example we can parse int or parse float before the token sent to parser).

Here, I show a naive Lexer written in Rust. A `Location` records where a token is: `line` and `column` are for users and point to the start of the token, `start` and `end` are offsets, for example `let` at 0 has start 0 and end 3. A token has location, type and value. The lexer moves between states, each state is a function that consumes some input and returns the next state, tokenizing completes when it reaches `EOF`. In the end `lex` emits an `EOF` token to help parser report EOF problem, this is optional, no more tokens can also be treated as EOF.

#snippet("parser/rust-lexer/src/lib.rs", "rust")
