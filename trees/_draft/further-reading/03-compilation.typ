A compiler usually turns nested expressions into a form where every intermediate result has a name. For `f (g x) (h y)`, A-normal form (ANF) gives

```
let a = g x in
let b = h y in
f a b
```

while continuation-passing style (CPS) also makes "what to do next" explicit, every function takes an extra continuation `k`:

```
g x (λa. h y (λb. f a b k))
```

Both make evaluation order explicit, which is needed by later passes such as closure conversion and code generation. Which one to use as intermediate representation has been debated for decades.

#link("https://dannypsnl.me/ASEH/")[To CPS or not to CPS：編譯理論之爭] (in Chinese) follows this debate from Rabbit and Appel to recent work, and explains ANF, join points, monadic form, and the remained problem case-of-case.
