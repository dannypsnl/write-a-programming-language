module Endless where

open import Agda.Primitive using () renaming (Set to Type)

data Bool : Type where
  true false : Bool

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

endless : ℕ → Type
endless zero = Bool
endless (suc n) = endless (suc n)
