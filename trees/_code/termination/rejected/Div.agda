module Div where

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

minus : ℕ → ℕ → ℕ
minus zero m = zero
minus (suc n) zero = suc n
minus (suc n) (suc m) = minus n m

div : ℕ → ℕ → ℕ
div zero m = zero
div (suc n) m = suc (div (minus n m) m)
