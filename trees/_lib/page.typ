#import "kodama.typ": *
#import "/_book/book.typ": book, find

#let page(slug) = {
  let node = find(book, slug)
  metadata((title: node.title))
  node.body
  for child in node.at("children", default: ()) {
    embed("./" + child.slug + ".typst", child.title, numbering: true)
  }
}
