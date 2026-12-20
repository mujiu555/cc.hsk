module L1 (L1(..), Type(..), Bind(..), Define(..), Pattern(..)) where

import Shared

data Type
  = TUnit
  | TNever
  | TTop
  | TInt
  | TFloat
  | TBool
  | TChar
  | TStr
  | TRecord [(Name, Type)]
  | TEnum [(Name, Type)]
  | TTuple [Type]
  | TUnion [Type]
  | TArrow Type Type
  | TType
  deriving (Eq, Show)

data Bind
  = Bind Name Type
  deriving (Eq, Show)

data Define
  = Define Bind L1
  deriving (Eq, Show)

data Pattern
  = PAtm Atom
  | PSym Name
  | PRecord [(Name, Pattern)]
  | PEnum Name Pattern
  | PTuple [Pattern]
  | PUnion Type Pattern
  | PElse
  deriving (Eq, Show)

data L1
  = Atm Atom
  | Sym Name
  | Def Define
  | Let [Define] L1
  | If L1 L1 L1
  | For Name [Define] L1
  | Lam [Name] L1
  | App L1 [L1]
  | Match L1 [(Pattern, L1)]
  | Record [(Name, L1)]
  | Enum [(Name, L1)]
  | Tuple [L1]
  | Union Type L1
  deriving (Eq, Show)
