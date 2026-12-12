#import "../../../_lib/source.typ": agda-def
#import "../../../_lib/mention.typ": mention

Agda rejects `endless` in #mention("01-type-system/05-dt"), but how does a checker know which recursion stops? The examples below are #link("https://agda.readthedocs.io")[Agda], you can find them in #link("https://github.com/dannypsnl/write-a-programming-language/tree/develop/trees/_code/termination")[`trees/_code/termination`]. The simplest solution was ensuring program could be converted to eliminator, the only weak point was this approach couldn't solve more complicated case but only primitive pattern(only expand one level for all constructors of an inductive type). For example

#agda-def("termination/Termination.agda", "_+_")

Another approach is ensuring no greater construction in expression of pattern by syntax checking(I remember this one is the first showed approach). For example, `grow` below would get rejected, since `suc (suc n)` is greater than the pattern `suc n`.

#agda-def("termination/rejected/Grow.agda", "grow")

A more recently solution was Mini-Agda's sized type, this is associating a constructor with a number and some arithmetic rules to judge which is greater construction. For example, if `suc n` has size `k`(a number), then `n` has size `k-1`, therefore, `suc (suc n)` has `k+1` is greater than origin pattern. This approach can even handle cross function tracing.
