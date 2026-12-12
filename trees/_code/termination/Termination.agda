module Termination where

open import Agda.Primitive using () renaming (Set to Type)

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

_+_ : ℕ → ℕ → ℕ
zero + m = m
suc n + m = suc (n + m)
