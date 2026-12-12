module Grow where

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

grow : ℕ → ℕ
grow zero = zero
grow (suc n) = grow (suc (suc n))
