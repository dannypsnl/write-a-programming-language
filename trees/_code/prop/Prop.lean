#check ∀ (P : Prop), P → P
#check (A : Type) → A → A

theorem idProp : ∀ (P : Prop), P → P := fun _ p => p

example : idProp (∀ (P : Prop), P → P) idProp = idProp := rfl

def witness₁ (h : { n : Nat // n > 0 }) : Nat := h.val

noncomputable def witness₂ (h : ∃ n : Nat, n > 0) : Nat := Classical.choose h

example (P : Prop) (p q : P) : p = q := rfl
