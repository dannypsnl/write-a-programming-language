#import "../../../_lib/source.typ": agda-def
#import "../../../_lib/mention.typ": mention
#import "../../../_lib/kodama.typ": auto-figure, auto-frame

#let cube = {
  let side = 130
  let depth = (65, -55)
  let origin = (20, 200)
  let at(x, y, back) = (
    origin.at(0) + x + if back { depth.at(0) } else { 0 },
    origin.at(1) - y + if back { depth.at(1) } else { 0 },
  )
  let vertices = (
    stlc: (at(0, 0, false), $lambda arrow.r$),
    pi: (at(side, 0, false), $lambda Pi$),
    poly: (at(0, side, false), $lambda 2$),
    pi-poly: (at(side, side, false), $lambda Pi 2$),
    omega: (at(0, 0, true), $lambda omega$),
    pi-omega: (at(side, 0, true), $lambda Pi omega$),
    f-omega: (at(0, side, true), $F omega$),
    coc: (at(side, side, true), $lambda C$),
  )
  let gap = 16
  let edge(from, to, hidden: false) = {
    let (x1, y1) = vertices.at(from).at(0)
    let (x2, y2) = vertices.at(to).at(0)
    let len = calc.sqrt(calc.pow(x2 - x1, 2) + calc.pow(y2 - y1, 2))
    let (ux, uy) = ((x2 - x1) / len, (y2 - y1) / len)
    place(line(
      start: ((x1 + ux * gap) * 1pt, (y1 + uy * gap) * 1pt),
      end: ((x2 - ux * gap) * 1pt, (y2 - uy * gap) * 1pt),
      stroke: if hidden { (thickness: 0.6pt, dash: "dashed") } else { 0.6pt },
    ))
  }
  box(width: 240pt, height: 220pt, {
    edge("stlc", "pi")
    edge("stlc", "poly")
    edge("poly", "pi-poly")
    edge("pi", "pi-poly")
    edge("poly", "f-omega")
    edge("pi-poly", "coc")
    edge("pi", "pi-omega")
    edge("f-omega", "coc")
    edge("pi-omega", "coc")
    edge("stlc", "omega", hidden: true)
    edge("omega", "f-omega", hidden: true)
    edge("omega", "pi-omega", hidden: true)
    for (_, ((x, y), name)) in vertices {
      place(center + horizon, dx: x * 1pt - 120pt, dy: y * 1pt - 110pt, name)
    }
  })
}

Lambda Cube, as its name, is a cube. It classifies type systems to its vertices, each edge is a direction that extends the type system at its source to the one at its target. Going up adds polymorphism, going right adds dependent type, going backward adds type operator.

#auto-figure(auto-frame(cube))

Below, Agda's `Type` plays the role of $*$, the type of types.

Its starts from *STLC* ($lambda arrow.r$), where terms depend on terms only.

#agda-def("dependent-type/DependentType.agda", "not")

We have three directions can pick.

1. polymorphism: $lambda 2$

    Also known as *System F*, this allows *term depends on type*, by the following rule.

    $
    frac(
      Gamma"," a : * tack.r t : B,
      Gamma tack.r
        Lambda a. t : Pi a. B
    )
    $

    For example, `id` takes a type `A` as its first argument.

    #agda-def("dependent-type/DependentType.agda", "id")

    `id ℕ zero` has type `ℕ`, `id Bool true` has type `Bool`. The output of `id` depends on the type we pass in.

2. dependent type: $lambda Pi$(lambda Pi or lambda P)

    This system allows *type depends on term*, by the following rule.

    $
    frac(
      Gamma"," x : A tack.r B : *,
      Gamma tack.r Pi_(x : A) B_x : *
    )
    $

    $A : *$ says $A$ is a type, this rule says: If a context with `x` has type `A` can shows `B` is a type, then $Pi_(x : A) B_x$ is a type in that context.

    $B_x$ is standing for $x$ can occur in $B$. For example, the type of `head` in #mention("01-type-system/05-dt") mentions the term `n`.

    #agda-def("dependent-type/DependentType.agda", "head")

3. type operator: $lambda omega$(lambda omega)

   This system provides *type depends on type*, for example, `List` takes a type and produces a type.

   #agda-def("dependent-type/DependentType.agda", "List")

   `List ℕ` and `List Bool` are two different types.

Combine them we can get

1. $F omega$
2. $lambda Pi 2$
3. $lambda Pi omega$

and all of them $lambda C$, the *calculus of construction* system. In $lambda C$ the three directions use the same arrow: `id : (A : Type) → A → A` binds a type, `head` binds a term `n`, `List : Type → Type` maps a type to a type, all of them are $Pi$. `Vec` needs two directions at once: `A : Type` is type depends on type, `ℕ → Type` is type depends on term. In following chapters *dependent type* usually just refer to this system rather than $lambda Pi$.
