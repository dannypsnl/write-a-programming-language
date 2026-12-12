module Equality where

open import Agda.Primitive using () renaming (Set to Type)

data ℕ : Type where
  zero : ℕ
  suc : ℕ → ℕ

infixl 6 _+_
_+_ : ℕ → ℕ → ℕ
zero + m = m
suc n + m = suc (n + m)

_≐_ : {A : Type} → A → A → Type₁
_≐_ {A} x y = (P : A → Type) → P x → P y

refl≐ : {A : Type} {x : A} → x ≐ x
refl≐ P px = px

infix 4 _≡_
data _≡_ {A : Type} (x : A) : A → Type where
  refl : x ≡ x

cong : {A B : Type} {x y : A} (f : A → B) → x ≡ y → f x ≡ f y
cong f refl = refl

left : (n : ℕ) → zero + n ≡ n
left n = refl

right : (n : ℕ) → n + zero ≡ n
right zero = refl
right (suc n) = cong suc (right n)

postulate
  funext : {A B : Type} {f g : A → B} → ((x : A) → f x ≡ g x) → f ≡ g
