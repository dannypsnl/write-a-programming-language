#import "../../../_lib/source.typ": agda-def
#import "../../../_lib/mention.typ": mention

So far, types and terms live in separate worlds: a term has a type, but a type never mentions a term. Dependent type breaks the wall. The examples below are #link("https://agda.readthedocs.io")[Agda], you can find them in #link("https://github.com/dannypsnl/write-a-programming-language/tree/develop/trees/_code/dependent-type")[`trees/_code/dependent-type`]. Consider a vector that records its length in its type.

#agda-def("dependent-type/DependentType.agda", "Vec")

`Vec A n` is a list of `A` with exactly `n` elements. `n : ℕ` is a term, but it occurs in a type. With it, `head` can ask for a non-empty vector.

#agda-def("dependent-type/DependentType.agda", "head")

There is no clause for `[]`, and Agda accepts that: `[]` has type `Vec A zero`, and `zero` is never `suc n`. `head []` is not a runtime error anymore, it is a type error.

Once types can mention terms, types can also be computed by functions.

#agda-def("dependent-type/DependentType.agda", "A-or-B")

Obviously,

- `A-or-B true ℕ Bool` computes to `ℕ`
- `A-or-B false ℕ Bool` computes to `Bool`

Thus, we can have definitions

#agda-def("dependent-type/DependentType.agda", "a", "b")

which very make sense. To check `a`, the type checker must evaluate `A-or-B true ℕ Bool` to `ℕ` first, then check `suc zero : ℕ`. Type checking now runs programs.

Until we found something like the following.

#agda-def("dependent-type/rejected/TerminationIssue/Endless.agda", "endless")

- `endless zero` computes to `Bool`
- However, `endless (suc n)` computes to `endless (suc n)`, then again, forever!

If the type checker asks what `endless (suc zero)` is, it never gets an answer, the checking itself never stops. Agda rejects `endless` with "Termination checking failed". Thus, we need termination check, it is the topic of #mention("01-type-system/05-dt/02-termination"). Before that, Lambda Cube is one way to place dependent type among type systems. The classification is a bit dated, languages like Agda have universe hierarchy, different notions of equality and more that the cube never mentions, but it is still a fine map to start with.
