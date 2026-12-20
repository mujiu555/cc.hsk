
module T01 (Type(..), Bind(..), Define(..), Pattern(..), lower, lowerType) where

import qualified L0
import L1
import Shared (Name)

-- Convert a surface expression into its abstract syntax tree.
lower :: L0.L0 -> Either String L1
-- Literal: 42, true, "hello"
lower (L0.Atm atom) = Right (Atm atom)
-- Variable: <name>
lower (L0.Sym name) = Right (Sym name)
lower (L0.List (L0.Sym keyword : args)) = case (keyword, args) of
  -- (define (: <name> <type>) <val>)
  ("define", [binding, value]) -> Def <$> lowerDefine binding value
  -- (let (((: <name> <type>) <val>)...) <body>)
  ("let", [L0.List bindings, body]) -> Let <$> traverse lowerDefinition bindings <*> lower body
  -- (if <cond> <then> <else>)
  ("if", [cond, yes, no]) -> If <$> lower cond <*> lower yes <*> lower no
  -- (for <name> (((: <name> <type>) <val>)...) <body>)
  ("for", [L0.Sym name, L0.List bindings, body]) -> For name <$> traverse lowerDefinition bindings <*> lower body
  -- (lambda (<name>...) <body>)
  ("lambda", [L0.List names, body]) -> Lam <$> traverse lowerName names <*> lower body
  -- (match <candidate> (<pattern> <body>)...)
  ("match", candidate : clauses@(_ : _)) -> Match <$> lower candidate <*> traverse lowerClause clauses
  -- (record (: <field> <val>)...)
  ("record", fields) -> Record <$> traverse (lowerField lower) fields
  -- (enum (: <field> <val>)...)
  ("enum", fields) -> Enum <$> traverse (lowerField lower) fields
  -- (tuple <val>...)
  ("tuple", values) -> Tuple <$> traverse lower values
  -- (union (: <type> <val>))
  ("union", [L0.List [L0.Sym ":", ty, value]]) -> Union <$> lowerType ty <*> lower value
  -- Reject malformed special forms, then handle (<name> <arg>...).
  _ | keyword `elem` ["define", "let", "if", "for", "lambda", "match", "union"] -> Left ("Invalid " ++ keyword ++ " expression")
    | otherwise -> App (Sym keyword) <$> traverse lower args
-- (<fn-expr> <arg>...)
lower (L0.List (fn : args)) = App <$> lower fn <*> traverse lower args
lower (L0.List []) = Left "Empty expression"

lowerName :: L0.L0 -> Either String Name
-- <name>
lowerName (L0.Sym name) = Right name
lowerName form = Left ("Expected name: " ++ show form)

lowerField :: (L0.L0 -> Either String a) -> L0.L0 -> Either String (Name, a)
-- (: <name> <type-or-val-or-pattern>)
lowerField convert (L0.List [L0.Sym ":", L0.Sym name, value]) = (name,) <$> convert value
lowerField _ form = Left ("Invalid field: " ++ show form)

lowerDefine :: L0.L0 -> L0.L0 -> Either String Define
-- (: <name> <type>) and <val>, supplied separately.
lowerDefine binding value = do
  (name, ty) <- lowerField lowerType binding
  Define (Bind name ty) <$> lower value

lowerDefinition :: L0.L0 -> Either String Define
-- ((: <name> <type>) <val>)
lowerDefinition (L0.List [binding, value]) = lowerDefine binding value
lowerDefinition form = Left ("Invalid binding: " ++ show form)

lowerType :: L0.L0 -> Either String Type
-- Built-in types: Unit, Never, Top, Int, Float, Boolean, Char, String, *.
lowerType (L0.Sym name) = case name of
  "Unit" -> Right TUnit
  "Never" -> Right TNever
  "Top" -> Right TTop
  "Int" -> Right TInt
  "Float" -> Right TFloat
  "Boolean" -> Right TBool
  "Char" -> Right TChar
  "String" -> Right TStr
  "*" -> Right TType
  _ -> Left ("Unknown type: " ++ name)
-- (record (: <field> <type>)...)
lowerType (L0.List (L0.Sym "record" : fields)) = TRecord <$> traverse (lowerField lowerType) fields
-- (enum (: <field> <type>)...)
lowerType (L0.List (L0.Sym "enum" : fields)) = TEnum <$> traverse (lowerField lowerType) fields
-- (tuple <type>...)
lowerType (L0.List (L0.Sym "tuple" : types)) = TTuple <$> traverse lowerType types
-- (union <type>...)
lowerType (L0.List (L0.Sym "union" : types)) = TUnion <$> traverse lowerType types
-- (-> <type> <type>...), associates to the right.
lowerType (L0.List (L0.Sym "->" : first : rest@(_ : _))) = foldr1 TArrow <$> traverse lowerType (first : rest)
lowerType form = Left ("Invalid type: " ++ show form)

lowerClause :: L0.L0 -> Either String (Pattern, L1)
-- (<pattern> <body>), including (:else <body>).
lowerClause (L0.List [patternForm, body]) = (,) <$> lowerPattern patternForm <*> lower body
lowerClause form = Left ("Invalid match clause: " ++ show form)

lowerPattern :: L0.L0 -> Either String Pattern
-- <literal>
lowerPattern (L0.Atm atom) = Right (PAtm atom)
-- :else
lowerPattern (L0.Sym ":else") = Right PElse
-- <name>
lowerPattern (L0.Sym name) = Right (PSym name)
-- (record (: <field> <pattern>)...)
lowerPattern (L0.List (L0.Sym "record" : fields)) = PRecord <$> traverse (lowerField lowerPattern) fields
-- (enum (: <field> <pattern>))
lowerPattern (L0.List [L0.Sym "enum", field]) = uncurry PEnum <$> lowerField lowerPattern field
-- (tuple <pattern>...)
lowerPattern (L0.List (L0.Sym "tuple" : patterns)) = PTuple <$> traverse lowerPattern patterns
-- (union (: <type> <pattern>))
lowerPattern (L0.List [L0.Sym "union", L0.List [L0.Sym ":", ty, patternForm]]) = PUnion <$> lowerType ty <*> lowerPattern patternForm
lowerPattern form = Left ("Invalid pattern: " ++ show form)
