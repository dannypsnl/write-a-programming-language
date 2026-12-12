inductive Typ where
  | tyVar : Nat → Typ
  | strTy : Typ
  | numTy : Typ
  | charTy : Typ
  | arrTy : Typ → Typ → Typ
  | prodTy : Typ → Typ → Typ
  | listTy : Typ → Typ
  deriving Repr, BEq, Inhabited

structure Scheme where
  vars : List Nat
  body : Typ

abbrev Ctx := List (String × Scheme)

inductive Term where
  | var : String → Term
  | lam : String → Term → Term
  | app : Term → Term → Term
  | letIn : String → Term → Term → Term
  | pair : Term → Term → Term
  | list : List Term → Term
  | str : String → Term
  | num : Nat → Term
  | char : Char → Term

abbrev M := StateT (Array (Option Typ)) (Except String)

def mkTyVar : M Typ := do
  let solutions ← get
  set (solutions.push none)
  return .tyVar solutions.size

def solution (x : Nat) : M (Option Typ) :=
  return (← get)[x]?.join

def solve (x : Nat) (ty : Typ) : M Unit :=
  modify (·.set! x (some ty))

partial def force : Typ → M Typ
  | .tyVar x => do
    match ← solution x with
    | some ty => force ty
    | none => return .tyVar x
  | ty => return ty

partial def occurs (x : Nat) (ty : Typ) : M Bool := do
  match ← force ty with
  | .tyVar y => return x == y
  | .arrTy a b | .prodTy a b => return (← occurs x a) || (← occurs x b)
  | .listTy a => occurs x a
  | _ => return false

partial def unify (t u : Typ) : M Unit := do
  match ← force t, ← force u with
  | .tyVar x, .tyVar y => unless x == y do solve x (.tyVar y)
  | .tyVar x, ty | ty, .tyVar x =>
    if ← occurs x ty then throw "occurs check failed" else solve x ty
  | .arrTy a b, .arrTy a' b' | .prodTy a b, .prodTy a' b' =>
    unify a a'
    unify b b'
  | .listTy a, .listTy a' => unify a a'
  | .strTy, .strTy | .numTy, .numTy | .charTy, .charTy => return
  | t, u => throw s!"cannot unify {repr t} and {repr u}"

partial def deepForce (ty : Typ) : M Typ := do
  match ← force ty with
  | .arrTy a b => return .arrTy (← deepForce a) (← deepForce b)
  | .prodTy a b => return .prodTy (← deepForce a) (← deepForce b)
  | .listTy a => return .listTy (← deepForce a)
  | ty => return ty

def Typ.freeVars : Typ → List Nat
  | .tyVar x => [x]
  | .arrTy a b | .prodTy a b => a.freeVars ++ b.freeVars
  | .listTy a => a.freeVars
  | _ => []

def Typ.subst (σ : List (Nat × Typ)) : Typ → Typ
  | .tyVar x => (σ.lookup x).getD (.tyVar x)
  | .arrTy a b => .arrTy (a.subst σ) (b.subst σ)
  | .prodTy a b => .prodTy (a.subst σ) (b.subst σ)
  | .listTy a => .listTy (a.subst σ)
  | ty => ty

def generalize (ctx : Ctx) (ty : Typ) : M Scheme := do
  let mut inCtx : List Nat := []
  for (_, s) in ctx do
    let fvs := (← deepForce s.body).freeVars
    inCtx := inCtx ++ fvs.filter (!s.vars.contains ·)
  let ty ← deepForce ty
  return ⟨(ty.freeVars.filter (!inCtx.contains ·)).eraseDups, ty⟩

def instantiate (s : Scheme) : M Typ := do
  let σ ← s.vars.mapM fun x => do return (x, ← mkTyVar)
  return s.body.subst σ

partial def infer (ctx : Ctx) : Term → M Typ
  | .var x => do
    match ctx.lookup x with
    | some s => instantiate s
    | none => throw s!"unbound variable {x}"
  | .lam x t => do
    let synthTy ← mkTyVar
    return .arrTy synthTy (← infer ((x, ⟨[], synthTy⟩) :: ctx) t)
  | .letIn x t e => do
    let s ← generalize ctx (← infer ctx t)
    infer ((x, s) :: ctx) e
  | .app f arg => do
    let fTy ← infer ctx f
    let argTy ← infer ctx arg
    let synthTy ← mkTyVar
    unify fTy (.arrTy argTy synthTy)
    return synthTy
  | .pair a b => return .prodTy (← infer ctx a) (← infer ctx b)
  | .list xs => do
    let synthTy ← mkTyVar
    for x in xs do
      unify (← infer ctx x) synthTy
    return .listTy synthTy
  | .str _ => return .strTy
  | .num _ => return .numTy
  | .char _ => return .charTy

def typeOf (t : Term) : Except String Typ :=
  (do deepForce (← infer [] t)).run' #[]
