import InferPoly

def hasType (term : Term) (expected : MonoType) : Bool :=
  match typeOf term with
  | .ok actual => actual == expected
  | .error _ => false

def rejects (term : Term) : Bool :=
  match typeOf term with
  | .ok _ => false
  | .error _ => true

def identity : Term := .lambda "x" (.variable "x")

def useIdTwice : Term :=
  .pair (.application (.variable "id") (.integer 1)) (.application (.variable "id") (.string ""))

def applyToOne : Term := .lambda "f" (.application (.variable "f") (.integer 1))

#guard hasType (.letIn "id" identity useIdTwice) (.integer ⊗ .string)
#guard rejects (.application (.lambda "id" useIdTwice) identity)
#guard hasType (.application applyToOne identity) .integer
#guard hasType applyToOne ((.integer ⇒ ?1) ⇒ ?1)
#guard hasType (.list []) (.list ?0)
#guard rejects (.list [.integer 1, .string ""])
#guard rejects (.lambda "x" (.application (.variable "x") (.variable "x")))
#guard rejects (.variable "y")
#guard hasType (.lambda "y" (.letIn "z" (.variable "y") (.application (.variable "z") (.integer 1)))) ((.integer ⇒ ?1) ⇒ ?1)
#guard rejects (.lambda "y" (.letIn "z" (.variable "y") (.pair (.application (.variable "z") (.integer 1)) (.application (.variable "z") (.string "")))))
#guard (typeOf (.application (.lambda "id" useIdTwice) identity) matches .error "cannot unify Integer and String")
#guard toString ((.integer ⇒ ?1) ⇒ ?1 ⊗ .string) == "(Integer -> ?1) -> (?1, String)"
