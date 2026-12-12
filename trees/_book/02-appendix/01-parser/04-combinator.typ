#import "../../../_lib/source.typ": snippet, python-def

Finally, my favourite technology is combinator, here is the reason:

#snippet("parser/racket/struct.rkt", "rkt", from: "^\\(define lexeme/p")

This just show how to parse a C structure definition using #link("https://racket-lang.org")[Racket] combinator lib: #link("https://docs.racket-lang.org/megaparsack/")[`megaparsack`] (install by `raco pkg install megaparsack`). `lexeme/p` takes any spaces, `try/p` lets `or/p` try the next choice even after `keyword/p` consumed some input, for example a type named `stuff` shares `st` with `struct`. Basically just as BNF definition, but with action easier and still using original language is the point.

Quickly the problem would be how to make operator precedence parsing, because combinator doesn't good at loop directly, however, combinator good at recursive:

#snippet("parser/racket/table.rkt", "rkt", from: "^\\(define lexeme/p")

`binary/p` parses a `high-level/p` unit, then repeatedly an operator in `op-list` followed by another unit, for example `* 1`, and stops when the next character is not one of `op-list`. For `1 - 2 - 3` it gets `1` and `((- 2) (- 3))`, folding them from left gives `(1 - 2) - 3`, while an operator like `^` needs folding from right: `2 ^ 3 ^ 2` is `2 ^ (3 ^ 2)`. Thus each level of the table also records its associativity. The code shows how to define table parser, and it even more simple to extend, all we need to do is just add new operator list into the table.
