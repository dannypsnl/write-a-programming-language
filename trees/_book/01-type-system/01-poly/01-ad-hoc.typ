*Ad-hoc* can be simply understandsing as overloading (though that's to simple but enough for now), in Haskell you have `class` (not `class` in C++/Java), in Java and C++ you have overloaded function, there has no different down to the core. This feature allows a function definition works with different type. Three concrete approaches(Haskell, Java, and implicit instance parameter style) looks different at first:

- Haskell version

  ```haskell
  class Countable a where
    count :: a -> Int

  instance Countable [a] where
    count lst = length lst

  instance Countable Human where
    count Human { age=age } = age
  ```

- Java version

  ```java
  <T> int count(List<T> lst) { return lst.size(); }
  int count(Human h) { return h.getAge(); }
  ```

- Implicit instance parameter version (Scala 3's `using` and Agda's instance arguments both work this way)

  ```scala
  trait Countable[A]:
    def count(a: A): Int

  def total[A](xs: List[A])(using c: Countable[A]): Int =
    xs.map(c.count).sum

  def report(people: List[Human]): Int =
    given Countable[Human] with
      def count(h: Human) = h.age
    total(people)
  ```

All of them implemented by the same way:

1. using encoding duplicate functions' name(ignore parametric polymorphism for now) and record these *instances*, for example:
   - Haskell get: `Countable.[a].count :: [a] -> Int`, `Countable.Human.count :: Human -> Int`
   - Java get: `count_List<T>`, `count_Human`
   - Implicit instance parameter get: an ordinary value of type `Countable[Human]` declared by `given`, and `total` takes it as parameter `c : Countable[A]`
2. search *instances* for function call, for example:
   - `count [1, 2, 3]` get `Countable.[a].count :: [a] -> Int`
   - `count 1` get nothing and hence get an error
   - Implicit instance parameter searches local scope (parameters, local definitions) first, and only then global *instances*. Once `total` takes `c : Countable[A]` as implicit instance parameter, the compiler can fast forward `c` to every call below that needs `Countable[A]`, without searching again. This brings
     - lower search cost and easier inference, since most search ends in local scope with few candidates.
     - easier to understand why the compiler picked an instance, the answer is usually in the scope you are reading.
     - global *instances* can be reduced to a minimum, which makes it a very handy design for effect control.

How about dynamic typing? Dynamic typed language still implements ad-hoc since they simply accept all types, which means the previous two-steps method didn't need by them, but the cost is them would crash in runtime if no *instance*.

Multimethods in some languages (e.g. CLOS in Common Lisp, Julia) also follow the same two steps: record each method under its generic function, then search by the types of all arguments, the difference is the search can happen in runtime with the actual types of arguments.
