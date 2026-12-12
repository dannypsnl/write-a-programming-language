#import "../../../_lib/source.typ": decl, arms, signature, notations

The difference comes from two rules:

- *GEN*: in `let id = \x -> x`, after inferring `\x -> x` to have type `?0 -> ?0`, since `?0` does not appear in context, we can generalize the type of `id` to `forall a. a -> a`.
- *INST*: every time `id` is used, we instantiate `forall a. a -> a` with fresh type variables, so `id 1` gets `?1 -> ?1` and `id ""` gets `?2 -> ?2`, they won't affect each other.

A lambda parameter never gets generalized, all uses of it share the same type variable, so `id 1` and `id ""` unify the same variable with `Integer` then `String`, and we get `cannot unify`.

The complete code is a #link("https://lean-lang.org")[Lean] project #link("https://github.com/dannypsnl/write-a-programming-language/tree/develop/trees/_code/infer-poly")[`infer-poly`], all code below is taken from it. First, types, type schemes, context and terms:

#decl("MonoType", "Scheme", "Context", "Term")

`MonoType` is a type without `forall`, its `variable` is a type variable which will be solved by unification. A `Scheme` is a `MonoType` with quantified `variables`, so `forall a. a -> a` is a scheme, a monomorphic type is just a scheme with empty `variables`. The context maps names to schemes.

To write and read types easier, we give `MonoType` some notations, and print it like the types we wrote in this section:

#notations()

#decl("MonoType.render")

Thus `(.integer ⇒ ?1) ⇒ ?1` is printed as `(Integer -> ?1) -> ?1`.

#decl("ElabM", "freshVariable", "solution", "solve")

`ElabM` keeps solutions of all type variables, the solution of `?x` is at index `x`, `none` means it is not solved yet. With these, we can write `infer`, rule by rule.

#signature("infer")

- Variable rule is *INST*: replace each quantified variable with a fresh type variable.

  #arms("infer", "variable", "variable")

  #decl("instantiate", "MonoType.substitute")

- Lambda rule: we don't know the type of parameter, so give it a fresh type variable `parameterType`, and bind it with empty `variables`, that's why a parameter is monomorphic. Then infer the body in the extended context.

  #arms("infer", "lambda", "lambda")

- `let` rule is *GEN*: infer `bound`, generalize its type, then bind `x` to the scheme to infer `body`.

  #arms("infer", "letIn", "letIn")

  #decl("generalize", "MonoType.freeVariables")

  Consider `\y -> let z = y in (z 1, z "")`. `y` gets `?0`, so does `z`. If we generalize `?0` to `forall a. a`, then `z 1` and `z ""` both pass, but `z` is just `y`, which cannot be `Integer` and `String` at the same time. The problem is that `?0` appears in context: it belongs to an outer binding and can still be solved by later unification. Thus `generalize` skips variables appear in context, `z` shares `?0` with `y`, and the code is rejected.

- Application rule: the type of `function` is not always an arrow yet, for example in `\f -> f 1` it is just a type variable. Thus we create `resultType` for the result, and unify `functionType` with `argumentType ⇒ resultType`.

  #arms("infer", "application", "application")

- `list` are something like `[1, 2, 3]`, `pair` are cartesian product `(1, 2)`. To infer type of list, must considering the case that we have no element in it `[]`. When handling such case, we still need to give it a type, this is another place we would like to insert a type variable. Thus, the first step is create a type variable, then unify each given elements with the variable, return the list type of the variable in the end. Pair is much more simple, we infer sub-expression and build a product type as result.

  #arms("infer", "pair", "list")

- Finally, we get some simple, builtin type(monolithic)

  #arms("infer", "integer", "character")

Then here was the key of all the stuff: `unify`.

*unification* is all about binding variable with any order. Thus, `unify ?a Integer` and `unify Integer ?a` should produce same result and make `?a` be `Integer`.

We also believe `?a` cannot unify with `String` again since it is `Integer`, and `Integer` is not `String`, so below code must fail

```lean
unify ?a Integer
unify ?a String
```

However, unifying `?a` with `?b` is an option, it should have no different with `unify ?b Integer` and `unify ?b ?a`.

The last thing we need to be careful was recursion, consider if we `unify ?a (List ?a)`, our process would run into trouble: `?a` is `List ?a`, but what's `List ?a`? We have to expand `?a` then get `List (List ?a)`, but then what's `?a`? Again and again... Thus, we must check `?a` didn't occur in the type which it's going to bind.

Before we look into the code, we need a helper function `force`, it follows solutions until reaching an unsolved type variable or a type which is not a variable, thus unification always works on the most known form of a type.

#decl("force")

Then the occurs check

#decl("occurs")

With all requirement is ready, we can write the `unify` function

#decl("unify")

To get a type with all solved variables replaced, `forceAll` forces every part of a type, and `typeOf` runs everything from an empty context.

#decl("forceAll", "typeOf")

`typeOf` agrees with what we said at the beginning, `let id = \x -> x in (id 1, id "")` gets `(Integer, String)`, while `(\id -> (id 1, id "")) (\x -> x)` gets `cannot unify Integer and String`. These cases are checked in the project's `Test.lean`.
