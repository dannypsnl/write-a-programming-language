#import "../../../_lib/source.typ": lean-block
#import "../../../_lib/mention.typ": mention

`Id = (A : Type) → A → A` of #mention("01-type-system/05-dt/04-universe") is in `Type₁`: it quantifies over `Type`, so it has to go one level higher. Write a proposition of the same shape in Lean:

#lean-block("prop/Prop.lean", "#check")

Lean answers `Prop` for the first and `Type 1` for the second. A proposition quantifying over all propositions is still in `Prop`, it does not go higher. It can even be applied to itself:

#lean-block("prop/Prop.lean", "theorem idProp", "example : idProp")

A definition is *impredicative* if what it quantifies over includes itself; it is *predicative* if it only quantifies over things already below it. The universe hierarchy from #mention("01-type-system/05-dt/04-universe") is predicative; Lean's `Prop` is impredicative.

This is not new. λ2 (System F) of the Lambda Cube is impredicative: `∀ α. α → α` quantifies over all types, including itself. The calculus of constructions of #link("https://doi.org/10.1016/0890-5401(88)90005-3")[Coquand and Huet (1988)] puts it into dependent type, and proves strong normalization: all computations terminate. Consistency follows: a closed proof of the empty type `∀ A. A` would normalize to a normal form, but `∀ A. A` has no closed normal term.

Then why does `Type : Type` break, but impredicative `Prop` does not? The difference is whether we can take things out of a proof. #link("https://hdl.handle.net/1813/6600")[Hook and Howe (1986)] proved: in an impredicative universe, if an existential can give its witness back (strong existential), it is equivalent to `Type : Type`, and Girard's paradox comes back. So Lean forbids it:

#lean-block("prop/rejected/propRecLargeElim/Witness.lean", "def witness")

Lean rejects it, saying `Exists.casesOn` can only eliminate into `Prop`. A proof can prove other propositions, but cannot compute data. To take `n` out, use a subtype in `Type` instead:

#lean-block("prop/Prop.lean", "def witness₁")

The exception is subsingleton: a proposition with at most one way to be constructed, e.g. `Eq`, `And` and `False`, can eliminate into `Type`. There is no choice in what comes out, so no information leaks.

What about the axiom of choice? Lean has `Classical.choice : Nonempty α → α`, which takes data out of a proposition:

#lean-block("prop/Prop.lean", "noncomputable def witness₂")

It does not bring the paradox back. The problem of strong existential is its computation rule: put in `⟨A, p⟩`, the projection gives back the same `A` definitionally. The axiom of choice is just an axiom without computation rule, `choose` gets "some" value satisfying the condition, not the one put in. The cost: it cannot run, Lean requires `noncomputable`; and together with extensionality it derives excluded middle (Diaconescu's theorem), this is how Lean proves `Classical.em`.

Since we cannot look inside proofs, Lean goes further and makes any two proofs of the same proposition definitionally equal:

#lean-block("prop/Prop.lean", "example \\(P")

This is called *definitional proof irrelevance* #link("https://lean-lang.org/doc/reference/latest/The-Type-System/Propositions/")[(Lean reference)]. It is also why `choose` leaks nothing: all proofs are equal, so the result of `choose` can only depend on the proposition. But it has a price, and this is why #mention("01-type-system/05-dt/03-equality") said Lean's definitional equality is undecidable in theory:
- #link("https://github.com/digama0/lean-type-theory/releases/tag/v1.0")[Carneiro (2019)] points out that proof irrelevance with subsingleton elimination makes the ideal definitional equality undecidable. What Lean checks is a decidable approximation, which is not transitive, and subject reduction fails.
- #link("https://doi.org/10.23638/LMCS-16(2:14)2020")[Abel and Coquand (2020)] prove that normalization fails with an impredicative universe of propositions and a proof-irrelevant equality. Their counterexample is adapted from Girard's counterexample against System F with a decider for type equality, and replays directly in Lean 3: a closed term without weak head normal form.

#link("https://doi.org/10.1145/3290316")[Gilbert et al. (2019)] give another way to add definitional proof irrelevance, which keeps type checking decidable. Agda and Rocq both adopt it:
- Agda's `Prop` (turned on by `--prop`) has definitional proof irrelevance, but it is predicative: `(P : Prop) → P → P` is in `Prop₁`.
- Rocq's `Prop` is impredicative, but has no definitional proof irrelevance; it provides `SProp` (strict proposition) separately, which has both #link("https://rocq-prover.org/doc/v9.1/refman/addendum/sprop.html")[(Rocq manual)].
