#let infer-poly-src = read("../_code/infer-poly/InferPoly.lean").split("\n")

#let decl-start(lines, name) = lines.position(l => l.match(regex("^(partial )?(def|inductive|structure|abbrev) " + name.replace(".", "\\.") + "(\\s|$)")) != none)

#let decl-lines(lines, name) = {
  let start = decl-start(lines, name)
  let rest = lines.slice(start + 1)
  let len = rest.position(l => l != "" and not l.starts-with(" "))
  lines.slice(start, start + 1 + if len == none { rest.len() } else { len })
}

#let lean(lines) = raw(lines.join("\n").trim(at: end), lang: "lean", block: true)

#let decl(..names) = lean(names.pos().map(n => decl-lines(infer-poly-src, n).join("\n").trim(at: end)).intersperse(""))

#let arms(name, first, last) = {
  let lines = decl-lines(infer-poly-src, name)
  let is-arm(l, ctor) = l.match(regex("^  \\| \\." + ctor + "(\\s|,)")) != none
  let start = lines.position(l => is-arm(l, first))
  let last-start = lines.position(l => is-arm(l, last))
  let after = lines.slice(last-start + 1).position(l => l.starts-with("  | "))
  lean(lines.slice(start, if after == none { lines.len() } else { last-start + 1 + after }))
}

#let signature(name) = lean(decl-lines(infer-poly-src, name).slice(0, 1))

#let notations() = lean(infer-poly-src.filter(l => l.match(regex("^(prefix|infix|infixl|infixr|notation)[:\\s]")) != none))
