#let book = (
  slug: "index",
  title: "Write you a programming language",
  body: include "overview.typ",
  children: (
    (
      slug: "type-system",
      title: "Type System",
      body: include "type-system/intro.typ",
      children: (
        (slug: "poly", title: "Polymorphism & Advanced Type Inference", body: include "type-system/poly.typ"),
        (slug: "lc", title: "Foundation: Lambda Calculus", body: include "type-system/lc.typ"),
        (slug: "inference", title: "Type Inference", body: include "type-system/inference.typ"),
        (slug: "infer-poly", title: "Inference with polymorphic type", body: include "type-system/infer-poly.typ"),
        (slug: "lc-cube", title: "Lambda Cube", body: include "type-system/lc-cube.typ"),
        (slug: "dt", title: "Dependent Type", body: include "type-system/dt.typ"),
        (slug: "curry-howard", title: "Curry-Howard Correspondence", body: include "type-system/curry-howard.typ"),
      ),
    ),
    (
      slug: "appendix",
      title: "Appendix",
      body: [],
      children: (
        (slug: "parser", title: "Appendix A: Parser", body: include "appendix/parser.typ"),
      ),
    ),
  ),
)

#let find(node, slug) = {
  if node.slug == slug { return node }
  for child in node.at("children", default: ()) {
    let found = find(child, slug)
    if found != none { return found }
  }
  none
}
