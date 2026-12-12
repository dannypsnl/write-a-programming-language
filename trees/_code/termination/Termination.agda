{-# OPTIONS --sized-types #-}
module Termination where

open import Agda.Builtin.Size

data ℕ : Set where
  zero : ℕ
  suc : ℕ → ℕ

_+_ : ℕ → ℕ → ℕ
zero + m = m
suc n + m = suc (n + m)

data SizedNat : Size → Set where
  zero : {i : Size} → SizedNat (↑ i)
  suc : {i : Size} → SizedNat i → SizedNat (↑ i)

minus : {i : Size} → SizedNat i → SizedNat ∞ → SizedNat i
minus zero m = zero
minus (suc n) zero = suc n
minus (suc n) (suc m) = minus n m

div : {i : Size} → SizedNat i → SizedNat ∞ → SizedNat i
div zero m = zero
div (suc n) m = suc (div (minus n m) m)
