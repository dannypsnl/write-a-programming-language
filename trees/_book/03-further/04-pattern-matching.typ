Consider

```
zip [] _ = []
zip _ [] = []
zip (x :: xs) (y :: ys) = (x, y) :: zip xs ys
```

To run it, the compiler must decide which argument to test first, and avoid testing the same thing twice. To report errors, it must tell whether some input matches no clause (not exhaustive), and whether some clause can never be reached (redundant). With dependent type, matching on a value also refines types, for example matching `n` with `suc m` makes `Vec A n` become `Vec A (suc m)`. These questions are more interesting than any particular implementation, so I recommend papers here:

- Luc Maranget. #link("https://doi.org/10.1145/1411304.1411311")[Compiling pattern matching to good decision trees]. ML Workshop 2008.
- Luc Maranget. #link("https://doi.org/10.1017/S0956796807006223")[Warnings for pattern matching]. Journal of Functional Programming 2007.
- Jesper Cockx and Andreas Abel. #link("https://doi.org/10.1145/3236770")[Elaborating dependent (co)pattern matching]. ICFP 2018.
