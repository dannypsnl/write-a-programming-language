#let file-lines(path) = read("../_code/" + path).split("\n")

#let listing(lines, lang) = raw(lines.join("\n").trim(at: end), lang: lang, block: true)

#let first-match(lines, pattern) = lines.position(l => l.match(regex(pattern)) != none)

#let top-level-block(lines, pattern) = {
  let start = first-match(lines, pattern)
  let rest = lines.slice(start + 1)
  let len = rest.position(l => l != "" and not l.starts-with(" "))
  lines.slice(start, start + 1 + if len == none { rest.len() } else { len })
}

#let snippet(path, lang, from: none, to: none) = {
  let lines = file-lines(path)
  let start = if from == none { 0 } else { first-match(lines, from) }
  let stop = if to == none { lines.len() } else { start + first-match(lines.slice(start), to) + 1 }
  listing(lines.slice(start, stop), lang)
}

#let python-def(path, ..names) = listing(names.pos().map(n => top-level-block(file-lines(path), "^def " + n + "\\(").join("\n").trim(at: end)).intersperse(""), "py")

#let infer-poly-src = file-lines("infer-poly/InferPoly.lean")

#let lean-decl-lines(name) = top-level-block(infer-poly-src, "^(partial )?(def|inductive|structure|abbrev) " + name.replace(".", "\\.") + "(\\s|$)")

#let decl(..names) = listing(names.pos().map(n => lean-decl-lines(n).join("\n").trim(at: end)).intersperse(""), "lean")

#let arms(name, first, last) = {
  let lines = lean-decl-lines(name)
  let is-arm(l, ctor) = l.match(regex("^  \\| \\." + ctor + "(\\s|,)")) != none
  let start = lines.position(l => is-arm(l, first))
  let last-start = lines.position(l => is-arm(l, last))
  let after = lines.slice(last-start + 1).position(l => l.starts-with("  | "))
  listing(lines.slice(start, if after == none { lines.len() } else { last-start + 1 + after }), "lean")
}

#let signature(name) = listing(lean-decl-lines(name).slice(0, 1), "lean")

#let notations() = listing(infer-poly-src.filter(l => l.match(regex("^(prefix|infix|infixl|infixr|notation)[:\\s]")) != none), "lean")

#let racket-define(path, ..names) = listing(names.pos().map(n => top-level-block(file-lines(path), "^\\((define|struct) \\(?" + n + "([ )]|$)").join("\n").trim(at: end)).intersperse(""), "rkt")

#let brace-item(lines, pattern) = {
  let start = first-match(lines, pattern)
  let begin = start
  while begin > 0 and lines.at(begin - 1).starts-with("#[") { begin -= 1 }
  let stop = if lines.at(start).ends-with(";") { start + 1 } else { start + first-match(lines.slice(start), "^}$") + 1 }
  lines.slice(begin, stop)
}

#let rust-item(path, ..patterns) = listing(patterns.pos().map(p => brace-item(file-lines(path), "^(pub )?" + p + "\\b").join("\n").trim(at: end)).intersperse(""), "rust")

#let agda-block(lines, pattern) = {
  let start = first-match(lines, pattern)
  let len = lines.slice(start).position(l => l == "")
  lines.slice(start, if len == none { lines.len() } else { start + len })
}

#let agda-def(path, ..names) = listing(names.pos().map(n => agda-block(file-lines(path), "^(data )?" + n.replace("+", "\\+") + "( |$)").join("\n")).intersperse(""), "haskell")

#let lean-block(path, ..patterns) = listing(patterns.pos().map(p => agda-block(file-lines(path), "^" + p).join("\n")).intersperse(""), "lean")
