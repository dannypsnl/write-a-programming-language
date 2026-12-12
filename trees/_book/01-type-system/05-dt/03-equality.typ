#import "../../../_lib/source.typ": agda-def
#import "../../../_lib/mention.typ": mention

#import "../../../_lib/kodama.typ": auto-frame

#let derive(..rows) = auto-frame(block(inset: (left: 1.5em, y: 0.4em), {
  set text(font: "Libertinus Serif", size: 1.1em)
  show raw: set text(font: "DejaVu Sans Mono", size: 1.15em)
  grid(
    columns: 3,
    column-gutter: 0.5em,
    row-gutter: 0.75em,
    align: (right, center, left),
    ..rows.pos().map(r => if type(r) == array {
      r.map(x => if type(x) == str { raw(x) } else { x })
    } else {
      (grid.cell(colspan: 3, align: left, text(fill: luma(90))[$-$\[ #r \]$-->$]),)
    }).flatten()
  )
}))
#let eq = $eq.quest$

Equality is the core of type theory, and it appears at two levels.

The first level is judgment: the elaborator has to know how to decide two types are equal. `a` in #mention("01-type-system/05-dt") is accepted, because the elaborator decides `A-or-B true ℕ Bool ≟ ℕ`. This decision is called *conversion check*. The elaborator has a set of definitional equality rules:

- #sym.beta: apply a function
- #sym.delta: unfold a definition
- #sym.iota: pick the clause of a pattern matching
- #sym.eta: e.g. `f` equals `λ x → f x`

To compare two terms, it computes both sides to weak head normal form with these rules, compares the heads, then breaks them apart structurally and compares the parts. In our example

#derive(
  ("A-or-B true ℕ Bool", eq, "ℕ"),
  [δ unfolds `A-or-B`, ι picks the `true` clause],
  ("ℕ", eq, "ℕ"),
)

then the heads match. Here computing is exactly deciding equality, the result is called *definitional equality*.

The two sides are not always known. `A` and `n` of `head` are implicit. For `head (true ∷ [])`, the elaborator does not know them yet, so it inserts two metavariables `head {?A} {?n} (true ∷ [])`, then compares the types:

#derive(
  ("Vec ?A (suc ?n)", eq, "Vec Bool (suc zero)"),
  [record solutions],
  ("?A", $:=$, "Bool"),
  ("?n", $:=$, "zero"),
)

When the structural comparison meets an unsolved metavariable, it does not fail but records a solution. Before recording `?α := t`, it has to do *occurs check*: `?α` cannot occur in `t`, otherwise a solution like `?α := List ?α` is an infinite term. Conversion with metavariables and recorded solutions is *unification*.

The second level is type. With #sym.Pi and a universe, we can write Leibniz equality: `x` equals `y` if `y` has every property of `x`.

#agda-def("dependent-type/Equality.agda", "_≐_", "refl≐")

(`Type₁` is the universe one level above `Type`.)

With `x ≐ y` we can turn `P x` into `P y`, but it lacks a full induction principle. Leibniz equality is the Church encoding of the identity type #link("https://doi.org/10.1017/S0956796820000155")[(Abel et al. 2020)], and System F style encodings lack #sym.eta, hence have no dependent eliminator #link("https://arxiv.org/abs/1802.02820")[(Awodey et al. 2018)]. Fixing it takes extra conditions: Abel et al. show Leibniz equality is isomorphic to the identity type under parametricity and function extensionality.

So how do we get the full induction principle? The easiest way is to be lazy: the elaborator already implements inductive families, the eliminator, induction principle and pattern matching are generated from a `data` declaration mechanically, so equality just reuses them.

#agda-def("dependent-type/Equality.agda", "_≡_")

This is not the only way. Martin-Löf presented the identity type as primitive rules: formation, `refl` and the eliminator J. The path type of cubical type theory and the equality of #link("https://doi.org/10.1145/1292597.1292608")[observational type theory] are also implemented by the elaborator itself.

The two levels meet at `refl`. The following is accepted

#agda-def("dependent-type/Equality.agda", "left")

since `_+_` recurs on its first argument, conversion uses #sym.iota to compute `zero + n` to `n`.

What if we ask `n + zero ≡ n`? `right n = refl` gets rejected: `n` is a variable, #sym.iota cannot pick a clause, `n + zero` is stuck. We have to prove it by induction.

#agda-def("dependent-type/Equality.agda", "right")

`n + zero ≡ n` is a type, a proof is a program, this is *propositional equality*. A type theory is *intensional* if it keeps the two apart, the checker only uses definitional equality it can compute.

*Extensional* type theory adds the reflection rule: given a proof `p : a ≡ b`, `a` and `b` are definitionally equal. This breaks "compute then compare" from the first level. Assume a variable `h` in context, nobody has to prove it:

```
h : ℕ ≡ (ℕ → ℕ)
ω = λ (x : ℕ) → x x
ω ω : ℕ
```

Reflection makes `ℕ` and `ℕ → ℕ` definitionally equal, so `ω` and `ω ω` are both accepted. To compute `ω ω` to weak head normal form, conversion never stops. More generally, whether any Turing machine halts can be encoded as an equality in extensional type theory, so its type checking is undecidable.

Agda and Rocq are intensional, NuPRL is extensional. Lean is a different case: it has no reflection rule, but function extensionality is provable from the quotient axiom `Quot.sound`; besides, Lean's definitional equality is undecidable in theory.

Function extensionality says two functions are equal if they are equal on every input. In intensional type theory, `(λ n → n + zero) ≡ (λ n → n)` cannot be proved, but cannot be refuted either: it holds in some models of type theory, and fails in others. Like CH to ZFC, function extensionality is independent of intensional equality, so we can add it as an axiom without contradiction.

#agda-def("dependent-type/Equality.agda", "postulate")

A postulate does not compute, a term using it gets stuck forever. Cubical Agda takes a different equality, where function extensionality is a theorem.
