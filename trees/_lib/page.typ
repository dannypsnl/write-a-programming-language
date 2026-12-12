#import "kodama.typ": *
#import "/_book/book.typ": book, find

#let page(slug) = {
  let node = find(book, slug)
  let dir = slug.split("/").slice(0, -1).join("/")
  let prefix = if dir == none or dir == "" { "" } else { dir + "/" }
  metadata((title: node.title))
  node.body
  for child in node.at("children", default: ()) {
    embed("./" + child.slug.slice(prefix.len()) + ".typst", child.title, numbering: true)
  }
}
