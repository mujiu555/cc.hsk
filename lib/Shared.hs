module Shared (Name, Atom(..)) where

type Name = String

data Atom
  = U
  | I Integer
  | F Float
  | B Bool
  | C Char
  | S String
  deriving (Eq, Show)

