#import "../../../_lib/source.typ": racket-define

Finally, my favourite technology is combinator, here is the reason:

This shows how to parse a C structure definition using #link("https://racket-lang.org")[Racket] combinator lib: #link("https://docs.racket-lang.org/megaparsack/")[`megaparsack`] (install by `raco pkg install megaparsack`). First, some small parsers:

#racket-define("parser/racket/struct.rkt", "lexeme/p", "keyword/p", "identifier/p")

`lexeme/p` takes any spaces, so `keyword/p` and `identifier/p` can drop spaces after what they parse.

#racket-define("parser/racket/struct.rkt", "type/p")

A type is an identifier, maybe with `struct` before it. `try/p` lets `or/p` try the next choice even after `keyword/p` consumed some input, for example a type named `stuff` shares `st` with `struct`.

#racket-define("parser/racket/struct.rkt", "CStructDef", "struct-field/p", "struct-def/p")

Basically just as BNF definition, but with action easier and still using original language is the point.

Quickly the problem would be how to make operator precedence parsing, because combinator doesn't good at loop directly, however, combinator good at recursive. The base unit is an integer:

#racket-define("parser/racket/table.rkt", "lexeme/p", "factor/p")

For `1 - 2 - 3`, we will get the first unit `1` and the rest `((- 2) (- 3))`. Folding them from left gives `(1 - 2) - 3`, while an operator like `^` needs folding from right: `2 ^ 3 ^ 2` is `2 ^ (3 ^ 2)`.

#racket-define("parser/racket/table.rkt", "fold-left-associative", "fold-right-associative")

`binary/p` parses a `high-level/p` unit, then repeatedly an operator in `op-list` followed by another unit, for example `* 1`, and stops when the next character is not one of `op-list`. Then it folds by the associativity.

#racket-define("parser/racket/table.rkt", "binary/p")

What if the expression is just `1`? `binary/p` gets `1`, then `many/p` tries `(one-of/p op-list)`, which fails at the end of input without consuming anything. `many/p` treats a failure without consuming input as "no more repetition", so `es` is `'()` and both folds give `1`. Thus "no operator after this" is exactly zero repetitions of `many/p`, we don't need to make operator optional. Making it optional by `(or/p (one-of/p op-list) void/p)` would instead accept `1 2` as an expression with an empty operator.

This protection only holds when the failure consumes nothing. `one-of/p` reads a single character, so it is fine here, but consider operators `<=` and `<` parsed by `(or/p (string/p "<=") (string/p "<"))`. On `< 2`, `(string/p "<=")` consumes `<` then fails at the space, and since some input is consumed, `or/p` won't try `(string/p "<")`, the whole parse fails. The same happens to `many/p`. We need `(try/p (string/p "<="))` to rewind the input when it fails. For the same reason, #link("https://repo.dannypsnl.me/dannypsnl/parsec-extra")[parsec-extra] in Lean parses each operator with `tryP`.

Finally, a table is a list of levels, each level has an associativity and its operators. The first level binds tightest, each level uses the previous level as its unit:

#racket-define("parser/racket/table.rkt", "table/p", "expr/p")

Thus `1 + 2 * 3 ^ 2` gets `1 + (2 * (3 ^ 2))`. It is even more simple to extend, all we need to do is just add new level into the table.
