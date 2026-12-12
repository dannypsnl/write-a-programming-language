inductive MonoType where
  | variable : Nat → MonoType
  | integer : MonoType
  | string : MonoType
  | character : MonoType
  | arrow : MonoType → MonoType → MonoType
  | product : MonoType → MonoType → MonoType
  | list : MonoType → MonoType
  deriving Repr, BEq, Inhabited

prefix:max "?" => MonoType.variable
infixr:25 " ⇒ " => MonoType.arrow
infixr:35 " ⊗ " => MonoType.product

def MonoType.render (atArrowLeft : Bool := false) : MonoType → String
  | .variable x => s!"?{x}"
  | .integer => "Integer"
  | .string => "String"
  | .character => "Char"
  | .arrow a b =>
    let s := s!"{a.render true} -> {b.render}"
    if atArrowLeft then s!"({s})" else s
  | .product a b => s!"({a.render}, {b.render})"
  | .list a => s!"[{a.render}]"

instance : ToString MonoType := ⟨(·.render)⟩

structure Scheme where
  variables : List Nat
  body : MonoType

abbrev Context := List (String × Scheme)

inductive Term where
  | variable : String → Term
  | lambda : String → Term → Term
  | application : Term → Term → Term
  | letIn : String → Term → Term → Term
  | pair : Term → Term → Term
  | list : List Term → Term
  | integer : Nat → Term
  | string : String → Term
  | character : Char → Term

abbrev ElabM := StateT (Array (Option MonoType)) (Except String)

def freshVariable : ElabM MonoType := do
  let solutions ← get
  set (solutions.push none)
  return .variable solutions.size

def solution (x : Nat) : ElabM (Option MonoType) :=
  return (← get)[x]?.join

def solve (x : Nat) (t : MonoType) : ElabM Unit :=
  modify (·.set! x (some t))

partial def force : MonoType → ElabM MonoType
  | .variable x => do
    match ← solution x with
    | some t => force t
    | none => return .variable x
  | t => return t

partial def occurs (x : Nat) (t : MonoType) : ElabM Bool := do
  match ← force t with
  | .variable y => return x == y
  | .arrow a b | .product a b => return (← occurs x a) || (← occurs x b)
  | .list a => occurs x a
  | _ => return false

partial def unify (t u : MonoType) : ElabM Unit := do
  match ← force t, ← force u with
  | .variable x, .variable y => unless x == y do solve x (.variable y)
  | .variable x, t | t, .variable x =>
    if ← occurs x t then throw "occurs check failed" else solve x t
  | .arrow a b, .arrow a' b' | .product a b, .product a' b' =>
    unify a a'
    unify b b'
  | .list a, .list a' => unify a a'
  | .integer, .integer | .string, .string | .character, .character => return
  | t, u => throw s!"cannot unify {t} and {u}"

partial def forceAll (t : MonoType) : ElabM MonoType := do
  match ← force t with
  | .arrow a b => return .arrow (← forceAll a) (← forceAll b)
  | .product a b => return .product (← forceAll a) (← forceAll b)
  | .list a => return .list (← forceAll a)
  | t => return t

def MonoType.freeVariables : MonoType → List Nat
  | .variable x => [x]
  | .arrow a b | .product a b => a.freeVariables ++ b.freeVariables
  | .list a => a.freeVariables
  | _ => []

def MonoType.substitute (substitution : List (Nat × MonoType)) : MonoType → MonoType
  | .variable x => (substitution.lookup x).getD (.variable x)
  | .arrow a b => .arrow (a.substitute substitution) (b.substitute substitution)
  | .product a b => .product (a.substitute substitution) (b.substitute substitution)
  | .list a => .list (a.substitute substitution)
  | t => t

def generalize (context : Context) (t : MonoType) : ElabM Scheme := do
  let mut inContext : List Nat := []
  for (_, scheme) in context do
    let freeVariables := (← forceAll scheme.body).freeVariables
    inContext := inContext ++ freeVariables.filter (!scheme.variables.contains ·)
  let t ← forceAll t
  return ⟨(t.freeVariables.filter (!inContext.contains ·)).eraseDups, t⟩

def instantiate (scheme : Scheme) : ElabM MonoType := do
  let substitution ← scheme.variables.mapM fun x => do return (x, ← freshVariable)
  return scheme.body.substitute substitution

partial def infer (context : Context) : Term → ElabM MonoType
  | .variable x => do
    match context.lookup x with
    | some scheme => instantiate scheme
    | none => throw s!"unbound variable {x}"
  | .lambda x body => do
    let parameterType ← freshVariable
    return .arrow parameterType (← infer ((x, ⟨[], parameterType⟩) :: context) body)
  | .letIn x bound body => do
    let scheme ← generalize context (← infer context bound)
    infer ((x, scheme) :: context) body
  | .application function argument => do
    let functionType ← infer context function
    let argumentType ← infer context argument
    let resultType ← freshVariable
    unify functionType (.arrow argumentType resultType)
    return resultType
  | .pair a b => return .product (← infer context a) (← infer context b)
  | .list elements => do
    let elementType ← freshVariable
    for element in elements do
      unify (← infer context element) elementType
    return .list elementType
  | .integer _ => return .integer
  | .string _ => return .string
  | .character _ => return .character

def typeOf (term : Term) : Except String MonoType :=
  (do forceAll (← infer [] term)).run' #[]
