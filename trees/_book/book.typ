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
        (
          slug: "01-type-system/01-poly",
          title: "Polymorphism & Advanced Type Inference",
          body: include "01-type-system/01-poly/00-intro.typ",
          children: (
            (slug: "01-type-system/01-poly/01-ad-hoc", title: "Ad-hoc polymorphism", body: include "01-type-system/01-poly/01-ad-hoc.typ"),
            (slug: "01-type-system/01-poly/02-parametric", title: "Parametric polymorphism", body: include "01-type-system/01-poly/02-parametric.typ"),
            (slug: "01-type-system/01-poly/03-subtyping", title: "Subtyping", body: include "01-type-system/01-poly/03-subtyping.typ"),
            (slug: "01-type-system/01-poly/04-row", title: "Row Polymorphism", body: include "01-type-system/01-poly/04-row.typ"),
          ),
        ),
        (slug: "01-type-system/02-lc", title: "Foundation: Lambda Calculus", body: include "01-type-system/02-lc.typ"),
        (slug: "01-type-system/03-inference", title: "Type Inference", body: include "01-type-system/03-inference.typ"),
        (
          slug: "01-type-system/04-infer-poly",
          title: "Inference with polymorphic type",
          body: include "01-type-system/04-infer-poly/00-intro.typ",
          children: (
            (slug: "01-type-system/04-infer-poly/01-implementation", title: "Implementation", body: include "01-type-system/04-infer-poly/01-implementation.typ"),
            (slug: "01-type-system/04-infer-poly/02-more", title: "More", body: include "01-type-system/04-infer-poly/02-more.typ"),
          ),
        ),
        (
          slug: "01-type-system/05-dt",
          title: "Dependent Type",
          body: include "01-type-system/05-dt/00-intro.typ",
          children: (
            (slug: "01-type-system/05-dt/01-lc-cube", title: "Lambda Cube", body: include "01-type-system/05-dt/01-lc-cube.typ"),
            (slug: "01-type-system/05-dt/02-termination", title: "Termination Check", body: include "01-type-system/05-dt/02-termination.typ"),
            (slug: "01-type-system/05-dt/03-equality", title: "Intensional and Extensional Equality", body: include "01-type-system/05-dt/03-equality.typ"),
            (slug: "01-type-system/05-dt/04-universe", title: "Universe", body: include "01-type-system/05-dt/04-universe.typ"),
            (slug: "01-type-system/05-dt/05-prop", title: "Impredicative Prop", body: include "01-type-system/05-dt/05-prop.typ"),
          ),
        ),
        (slug: "01-type-system/06-curry-howard", title: "Curry-Howard Correspondence", body: include "01-type-system/06-curry-howard.typ"),
      ),
    ),
    (
      slug: "02-language-design",
      title: "Language Design",
      body: include "02-language-design/00-intro.typ",
      children: (
        (slug: "02-language-design/01-api-consistency", title: "API Consistency", body: include "02-language-design/01-api-consistency.typ"),
      ),
    ),
    (
      slug: "0A-appendix",
      title: "Appendix",
      body: [],
      children: (
        (
          slug: "0A-appendix/01-parser",
          title: "Appendix A: Parser",
          body: include "0A-appendix/01-parser/00-intro.typ",
          children: (
            (slug: "0A-appendix/01-parser/01-simple-parser", title: "Simple parser and why we have next section", body: include "0A-appendix/01-parser/01-simple-parser.typ"),
            (slug: "0A-appendix/01-parser/02-lexer", title: "Lexer", body: include "0A-appendix/01-parser/02-lexer.typ"),
            (slug: "0A-appendix/01-parser/03-manual-parser", title: "Manual parser", body: include "0A-appendix/01-parser/03-manual-parser.typ"),
            (slug: "0A-appendix/01-parser/04-combinator", title: "Combinator", body: include "0A-appendix/01-parser/04-combinator.typ"),
            (slug: "0A-appendix/01-parser/05-conclusion", title: "Conclusion", body: include "0A-appendix/01-parser/05-conclusion.typ"),
          ),
        ),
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
