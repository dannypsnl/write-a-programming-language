module Grow where

open import Agda.Primitive using () renaming (Set to Type)

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

grow : ℕ → ℕ
grow zero = zero
grow (suc n) = grow (suc (suc n))
