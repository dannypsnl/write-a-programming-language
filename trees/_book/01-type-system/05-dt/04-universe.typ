#import "../../../_lib/source.typ": agda-def
#import "../../../_lib/mention.typ": mention

We have been writing `Type` the whole chapter. What is the type of `Type` itself? Try the `List` from #mention("01-type-system/05-dt"):

#agda-def("dependent-type/rejected/UnequalTypes/ListOfTypes.agda", "types")

Agda rejects it, saying `Type₁` and `Type` are not equal. So `Type : Type₁`, `Type` is not a member of itself. Why this design? We have to start from set theory.

Naive set theory defines a set by any property: `{ x | P(x) }`. Then there is also "the set of all sets" `V`, and `V ∈ V`. In 1901, Russell wrote down this set:

```
R = { x | x ∉ x }
```

Ask `R ∈ R`: if it is, by definition `R ∉ R`; if it is not, by definition `R ∈ R`. Contradiction. The problem is that a set can talk about "all sets, including itself".

There are two ways to fix it:
- ZF set theory restricts how sets are defined: a new set can only pick elements out of an existing set (separation). Then "the set of all sets" does not exist.
- #link("https://doi.org/10.2307/2369948")[Russell (1908)] puts objects into levels: individuals at level 0, sets of individuals at level 1, and so on. A set only contains things one level lower, `x ∈ x` cannot even be written. These levels are the original meaning of "type".

Russell's paradox cannot be written in type theory: `x : x` is a judgment, not a proposition, it cannot be negated inside the system. But that does not make `Type : Type` safe. The first type theory of Martin-Löf assumed a type of all types, which is also a member of itself. #link("https://girard.perso.math.cnrs.fr/These.pdf")[Girard (1972)] proved the system inconsistent: the empty type has an element, so every proposition is provable. Martin-Löf abandoned the axiom #link("https://lawrencecpaulson.github.io/papers/ML-Int-TT.pdf")[(Martin-Löf 1975)].

Girard used another paradox, Burali-Forti's. Put all well-orders together, they form a well-order again, longer than every member, including itself. "All" is counted as "one of them" again, the same shape as Russell's paradox. #link("https://doi.org/10.1007/BFb0014058")[Hurkens (1995)] simplified Girard's construction into less than thirty lines. Agda can turn on `Type : Type` with `--type-in-type`, at the cost of logical consistency.

So type theory borrows Russell's idea and puts types into levels:

```
Type₀ : Type₁ : Type₂ : ...
```

A type of types is called a *universe*. `Type` is `Type₀`. Each level contains the lower levels, but not itself.

How to write "contains types" in the rules has two formulations, both named by #link("https://www.cse.chalmers.se/~peterd/papers/MartinL%C3%B6f1984.pdf")[Martin-Löf (1984)]. The difference is in the judgments of the type theory itself:

- *à la Russell*: `A : U` itself means "`A` is a type".
- *à la Tarski*: "`A` is a type" and "`a : U`" are two different judgments. `U` contains codes, and the system has a decoding operator `T`: from `a : Uᵢ` we get a type `Tᵢ(a)`. Each type former has its own code and a definitional equation, e.g. `Tᵢ(natᵢ) = ℕ`. The name comes from Tarski's definition of truth: a language and its interpretation are kept apart.

They also differ in going up a level. Tarski style moves a code up explicitly with a lifting operator `tᵢ₊₁`, with `Tᵢ₊₁(tᵢ₊₁ a) = Tᵢ(a)`. Russell style can simply state that `A : Uᵢ` also gives `A : Uᵢ₊₁`, this is called *cumulativity*.

Russell style is easier to write; Tarski style is semantically more fundamental, a universe in a model is usually "a set of codes with their interpretation". The two are not equivalent. #link("https://www.cs.rhul.ac.uk/~zhaohui/universes.pdf")[Luo (2012)] points out that in current intensional type theories, Russell style gets cumulativity by subsumption, which conflicts with the general elimination rules of inductive types, so canonicity and subject reduction fail. His suggestion: use Tarski style in the core, insert the lifting operators automatically as coercions, so users still write in Russell style.

Agda's `Type` is in Russell style, so below we keep reading `A : Type` as "`A` is a type". The rule of function type is: if `A : Type i` and `B : Type j`, then `(x : A) → B : Type (i ⊔ j)`, the higher of the two. For example

#agda-def("dependent-type/Universe.agda", "Id")

`Id` quantifies over `A : Type`, and `Type` is in `Type₁`, so `Id` is in `Type₁` too. This is also why `_≐_` of #mention("01-type-system/05-dt/03-equality") is in `Type₁`: it quantifies over `P : A → Type`.

Levels bring a new trouble: a `List` of `ℕ` and a `List` of `Type` have to be written separately, once for every level. The solution is to make the level a parameter, called *universe polymorphism*:

#agda-def("dependent-type/Universe.agda", "List", "numbers", "types")

The type of `ℓ` is `Level`, now the same `List` works at every level.

Then where is a type quantifying over all levels?

#agda-def("dependent-type/Universe.agda", "PolyId")

It is higher than every `Type ℓ`, Agda puts it in `Typeω`. But `Typeω` is not a `Type ℓ`: `ℓ : Level` can only be a finite level, `ω` is not one of them. So the `List` that works at every level cannot contain `PolyId`:

#agda-def("dependent-type/rejected/UnequalTypes/ListOfPolyId.agda", "ids")

Agda rejects it, saying `Typeω` and `Type _ℓ` are not equal. Universe polymorphism only works among finite levels; at `Typeω` we are back to the beginning:

#agda-def("dependent-type/Universe.agda", "omega")

and `Typeω₁ : Typeω₂`, and so on. This is the lesson of Burali-Forti: "all" cannot be "one of them", however abstract, it can only go one level higher.

Finally, how real systems choose cumulativity:
- Rocq (formerly Coq) is cumulative, its rules have `Type(i) ≤ Type(j)` when `i ≤ j` #link("https://rocq-prover.org/doc/v9.1/refman/language/cic.html#subtyping-rules")[(Rocq manual)].
- Agda is not by default, the flag `--cumulativity` turns it on since 2.6.1 #link("https://agda.readthedocs.io/en/latest/language/cumulativity.html")[(Agda docs)].
- Lean is not either, `ULift` lifts a type to a higher level by hand #link("https://lean-lang.org/doc/reference/latest/The-Type-System/Universes/")[(Lean reference)].
