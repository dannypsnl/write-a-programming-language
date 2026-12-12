You already learn type inference concept, but if you keep going, you will find the code in chapter 2 cannot handle many important case. With polymorphism, our type getting more horrible now. Can we avoid most type mark and still get benefit from the type system? The answer is no for *polymorphic lambda calculus(also known as system F)*, for example, the following code cannot have fixed result

```haskell
\f -> f 1
```

Let's see how it goes to 

we know `1` has type `Integer`, but what's the result type of `f`? It can be `f : Integer -> ?`, but if we cannot ensure `?` is what, we are not able to unify `?` with any type. Thus, the inference on *system F* is not decidable. However, the following code is type checked

```haskell
(\f -> f 1) (\x -> x)
```

We get `f : a -> a` from `\x -> x`, then `a = Integer` when apply `f` with `1`, hence `(\f -> f 1) (\x -> x) : Integer`. The most important observation here is: If we can detect the implementation of an appliable binding, then inference is decidable. Thus, *Hindley-Milner type system* introduces *let binding* into the system, which gives a such form.
