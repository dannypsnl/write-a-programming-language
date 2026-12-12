#let book = (
  slug: "index",
  title: "Write you a programming language",
  body: include "00-overview.typ",
  children: (
    (
      slug: "01-type-system",
      title: "Type System",
      body: include "01-type-system/00-intro.typ",
      children: (
        (slug: "01-type-system/01-poly", title: "Polymorphism & Advanced Type Inference", body: include "01-type-system/01-poly.typ"),
        (slug: "01-type-system/02-lc", title: "Foundation: Lambda Calculus", body: include "01-type-system/02-lc.typ"),
        (slug: "01-type-system/03-inference", title: "Type Inference", body: include "01-type-system/03-inference.typ"),
        (slug: "01-type-system/04-infer-poly", title: "Inference with polymorphic type", body: include "01-type-system/04-infer-poly.typ"),
        (slug: "01-type-system/05-lc-cube", title: "Lambda Cube", body: include "01-type-system/05-lc-cube.typ"),
        (slug: "01-type-system/06-dt", title: "Dependent Type", body: include "01-type-system/06-dt.typ"),
        (slug: "01-type-system/07-curry-howard", title: "Curry-Howard Correspondence", body: include "01-type-system/07-curry-howard.typ"),
      ),
    ),
    (
      slug: "02-appendix",
      title: "Appendix",
      body: [],
      children: (
        (slug: "02-appendix/01-parser", title: "Appendix A: Parser", body: include "02-appendix/01-parser.typ"),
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
