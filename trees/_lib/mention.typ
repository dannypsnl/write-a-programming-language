#import "kodama.typ": local, with-target-check

#let mention(slug) = with-target-check(target => if target == "html" {
  local("/" + slug)
} else {
  context link(label(slug), query(label(slug)).first().body)
})
