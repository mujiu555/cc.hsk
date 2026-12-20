module L0 (L0(..)) where

import Shared

data L0
  = Atm Atom
  | Sym Name
  | List [L0]
  deriving (Eq, Show)
