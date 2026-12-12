module Universe where

open import Agda.Primitive using (Level) renaming (Set to Type; Setω to Typeω)

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

Id : Type₁
Id = (A : Type) → A → A

infixr 5 _∷_
data List {ℓ : Level} (A : Type ℓ) : Type ℓ where
  [] : List A
  _∷_ : A → List A → List A

numbers : List ℕ
numbers = zero ∷ suc zero ∷ []

types : List Type
types = ℕ ∷ (ℕ → ℕ) ∷ []

PolyId : Typeω
PolyId = {ℓ : Level} (A : Type ℓ) → A → A

omega : Typeω₁
omega = Typeω
