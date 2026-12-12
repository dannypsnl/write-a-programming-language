module ListOfPolyId where

open import Agda.Primitive using (Level) renaming (Set to Type; Setω to Typeω)

data List {ℓ : Level} (A : Type ℓ) : Type ℓ where
  [] : List A
  _∷_ : A → List A → List A

PolyId : Typeω
PolyId = {ℓ : Level} (A : Type ℓ) → A → A

ids : List PolyId
ids = []
