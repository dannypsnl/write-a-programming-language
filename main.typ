#import "template.typ": *
#import "trees/_book/book.typ": book

#show: project.with(
  title: book.title,
  authors: (
    "Lîm Tsú-thuàn",
  ),
)

#set heading(numbering: "1.")

#outline(depth: 2)

#let render(node, depth) = {
  for child in node.at("children", default: ()) {
    [#heading(level: depth, child.title) #label(child.slug)]
    child.body
    render(child, depth + 1)
  }
}

#book.body
#render(book, 1)
