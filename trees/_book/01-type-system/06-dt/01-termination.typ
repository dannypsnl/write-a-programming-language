#import "../../../_lib/source.typ": agda-def

The examples below are #link("https://agda.readthedocs.io")[Agda], you can find them in #link("https://github.com/dannypsnl/write-a-programming-language/tree/develop/trees/_code/termination")[`trees/_code/termination`]. The simplest solution was ensuring program could be converted to eliminator, the only weak point was this approach couldn't solve more complicated case but only primitive pattern(only expand one level for all constructors of an inductive type). For example

#agda-def("termination/Termination.agda", "_+_")

In `suc n + m`, the recursive call `n + m` uses `n`, which is exactly what the pattern `suc n` peels off.

Another approach is ensuring no greater construction in expression of pattern by syntax checking(I remember this one is the first showed approach). For example, Agda rejects `grow`, since the recursive call takes `suc (suc n)`, which is greater than the pattern `suc n`:

#agda-def("termination/rejected/Grow.agda", "grow")

The syntax check is too strict sometimes. `div` below does terminate, because `minus n m` is never greater than `n`, but the checker only sees `minus n m` is not a part of `suc n`, so it is rejected too:

#agda-def("termination/rejected/Div.agda", "minus", "div")

A more recently solution was #link("https://www.cse.chalmers.se/~abela/miniagda/")[MiniAgda]'s sized type, this is associating a constructor with a number and some arithmetic rules to judge which is greater construction. Agda supports it with #link("https://agda.readthedocs.io/en/latest/language/sized-types.html")[`--sized-types`]: `SizedNat i` is a natural number with size at most `i`, and `suc` turns size `i` into `↑ i`.

#agda-def("termination/Termination.agda", "SizedNat", "minus", "div")

The type of `minus` says its result is no bigger than its first argument. Thus in `div (suc n) m`, `suc n` has size `↑ i`, `n` has size `i`, so `minus n m` has size `i`, smaller than `↑ i`, and the recursive call is accepted. This approach can even handle cross function tracing: the size information of `minus` is used to check `div`.
