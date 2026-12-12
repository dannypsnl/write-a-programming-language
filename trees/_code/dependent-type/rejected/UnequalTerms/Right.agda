module Right where

open import Agda.Primitive using () renaming (Set to Type)

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

infixl 6 _+_
_+_ : ℕ → ℕ → ℕ
zero + m = m
suc n + m = suc (n + m)

infix 4 _≡_
data _≡_ {A : Type} (x : A) : A → Type where
  refl : x ≡ x

right : (n : ℕ) → n + zero ≡ n
right n = refl
