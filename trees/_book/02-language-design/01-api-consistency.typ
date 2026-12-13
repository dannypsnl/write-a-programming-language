#set raw(syntaxes: "../../_lib/php.sublime-syntax")

Look at four functions of PHP, signatures taken from #link("https://www.php.net/manual/en/ref.array.php")[the manual]:

```php
strpos(string $haystack, string $needle, int $offset = 0): int|false
in_array(mixed $needle, array $haystack, bool $strict = false): bool
array_map(?callable $callback, array $array, array ...$arrays): array
array_filter(array $array, ?callable $callback = null, int $mode = 0): array
```

The first two both find one thing in a pile of things, `strpos` puts the pile first, but `in_array` puts the thing first. The last two both process an array with a function, `array_map` puts the function first, `array_filter` puts the array first. Each function alone is fine, but users cannot infer one from another, they have to check the manual every time.

Consistency means: learn one, and you can guess the next one right.

=== Argument order follows composition

Argument order is not purely a matter of taste, the way a language composes functions makes some order easier. OCaml functions are curried, and its standard library puts the data last:

```ocaml
[1; 2; 3] |> List.map (fun x -> x + 1) |> List.filter (fun x -> x > 2)
```

`List.map (fun x -> x + 1)` itself is a function waiting for a list. #link("https://ocaml.org/manual/latest/api/Stdlib.html")[OCaml's `|>`] is just reversed application: `x |> f` is `f x`. It needs no special rule to connect functions taking data last.

Elixir functions are not curried, so #link("https://hexdocs.pm/elixir/Kernel.html#%7C%3E/2")[its `|>`] puts the left value into the first argument of the call on the right, and its standard library puts the data first:

```elixir
[1, [2], 3] |> List.flatten() |> Enum.map(fn x -> x * 2 end)
```

#link("https://rescript-lang.org/docs/manual/pipe")[ReScript] had both: `->` pipes into the first argument, `|>` into the last (Deprecated). It calls JavaScript libraries directly, which mostly take data first, so ReScript recommends `->`.

So the pipe operator is a design choice too, it has to be decided together with argument order. What goes wrong is mixing both in one language: whichever side the pipe picks, it only fits half of the functions, the other half needs a lambda wrapper.

=== Names that encode meaning

#link("https://people.csail.mit.edu/jaffer/r5rs/Naming-conventions.html")[Scheme's convention]: a procedure returning a boolean ends with `?`, a procedure mutating existing data ends with `!`, a procedure take an object of one type and return an analogous object of another type puts `->` in the middle!

```scm
(null? xs)
(set-car! pair 1)
(list->vector xs)
```

Ruby's `!` means the same. #link("https://docs.ruby-lang.org/en/master/syntax/methods_rdoc.html")[Its documentation] says a core library method ending with `!` modifies its receiver, and almost always has a non-modifying counterpart of the same name: `xs.sort` returns a new array, `xs.sort!` sorts in place.

Python does the same thing without names: `list.sort()` sorts in place and returns `None`, `sorted()` returns a new list. #link("https://docs.python.org/3/library/stdtypes.html")[The documentation] explains that returning `None` reminds users the method works by side effect. The reminder only shows up afterwards: write `ys = xs.sort()`, and `ys` is `None`. The name itself shows no difference.

=== Uniform access principle

Meyer proposed in _Object-Oriented Software Construction_: all services of a module should be available through a uniform notation, which does not betray whether they are stored or computed #link("https://www.martinfowler.com/bliki/UniformAccessPrinciple.html")[(Fowler)]. Java writes `p.age` and `p.getAge()` differently, turning a field into a computed value changes every caller; Python's `@property` writes both as `p.age`, the implementation can change while callers stay.

=== Make consistency checkable

A convention kept only by discipline drifts sooner or later. Better let the language or tools enforce it:
- #link("https://go.dev/ref/spec#Exported_identifiers")[The Go specification] says an identifier is exported if its name starts with an uppercase letter. Whether something is public is written in its name, and guaranteed by the compiler.
- The Rust compiler warns by default on names not following its naming style, e.g. `non_snake_case`.

Once a rule can be checked, consistency no longer depends on every library author remembering it.
