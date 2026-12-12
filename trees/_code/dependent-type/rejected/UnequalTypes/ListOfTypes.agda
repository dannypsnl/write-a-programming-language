module ListOfTypes where

open import Agda.Primitive using () renaming (Set to Type)

data List (A : Type) : Type where
  [] : List A
  _∷_ : A → List A → List A

types : List Type
types = []
