#import "../../../_lib/mention.typ": mention

You already learn type inference concept, but the `infer` in #mention("01-type-system/03-inference") only handles literals. Once functions come in, especially polymorphic functions, can we still avoid most type annotations and get benefit from the type system? For full *polymorphic lambda calculus (also known as System F)*, the answer is no: type inference of System F is undecidable (J. B. Wells, 1994). For example

```haskell
\f -> (f 1, f "")
```

has type `(forall a. a -> a) -> (Integer, String)` in System F, but this `forall` appears at the left of an arrow (a higher rank type), and no algorithm can always find such annotation for us.

*Hindley-Milner type system* makes a restriction: `forall` can only appear at the outermost of a type, and only a *let binding* can get such polymorphic type, a parameter of lambda is always monomorphic. Thus HM looks like System F, but it is only a fragment of it, in return, inference is decidable and every well-typed term has a most general type. Compare

```haskell
let id = \x -> x
in (id 1, id "")
```

which is type checked, with

```haskell
(\id -> (id 1, id "")) (\x -> x)
```

which is rejected, though they compute the same thing. The rest of this section implements this difference.
