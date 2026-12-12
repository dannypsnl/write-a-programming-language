def witness (h : ∃ n : Nat, n > 0) : Nat :=
  match h with
  | ⟨n, _⟩ => n
