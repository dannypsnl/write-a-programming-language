module DependentType where

open import Agda.Primitive using () renaming (Set to Type)

data Bool : Type where
  true false : Bool

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

not : Bool → Bool
not true = false
not false = true

id : (A : Type) → A → A
id A x = x

data List (A : Type) : Type where
  [] : List A
  _∷_ : A → List A → List A

data Vec (A : Type) : ℕ → Type where
  [] : Vec A zero
  _∷_ : {n : ℕ} → A → Vec A n → Vec A (suc n)

head : {A : Type} {n : ℕ} → Vec A (suc n) → A
head (x ∷ xs) = x

A-or-B : Bool → Type → Type → Type
A-or-B true A B = A
A-or-B false A B = B

a : A-or-B true ℕ Bool
a = suc zero

b : A-or-B false ℕ Bool
b = true
