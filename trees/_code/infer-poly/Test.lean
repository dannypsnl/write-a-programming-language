import InferPoly

def hasType (t : Term) (ty : Typ) : Bool :=
  match typeOf t with
  | .ok ty' => ty' == ty
  | .error _ => false

def rejects (t : Term) : Bool :=
  match typeOf t with
  | .ok _ => false
  | .error _ => true

def idFn : Term := .lam "x" (.var "x")

def useIdTwice : Term := .pair (.app (.var "id") (.num 1)) (.app (.var "id") (.str ""))

#guard hasType (.letIn "id" idFn useIdTwice) (.prodTy .numTy .strTy)
#guard rejects (.app (.lam "id" useIdTwice) idFn)
#guard hasType (.app (.lam "f" (.app (.var "f") (.num 1))) idFn) .numTy
#guard hasType (.lam "f" (.app (.var "f") (.num 1))) (.arrTy (.arrTy .numTy (.tyVar 1)) (.tyVar 1))
#guard hasType (.list []) (.listTy (.tyVar 0))
#guard rejects (.list [.num 1, .str ""])
#guard rejects (.lam "x" (.app (.var "x") (.var "x")))
#guard rejects (.var "y")
#guard hasType (.lam "y" (.letIn "z" (.var "y") (.app (.var "z") (.num 1)))) (.arrTy (.arrTy .numTy (.tyVar 1)) (.tyVar 1))
#guard rejects (.lam "y" (.letIn "z" (.var "y") (.pair (.app (.var "z") (.num 1)) (.app (.var "z") (.str "")))))
