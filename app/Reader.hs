module Reader (readL0, readL0s) where

import Data.Char (isSpace)
import Data.Void (Void)
import Core (L0(..), Atom(..))
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as Lex

type Parser = Parsec Void String

-- Read exactly one S-expression.
readL0 :: String -> Either String L0
readL0 = either (Left . errorBundlePretty) Right . parse (spaceConsumer *> sexpr <* eof) "<input>"

-- Read a source file containing zero or more S-expressions.
readL0s :: String -> Either (ParseErrorBundle String Void) [L0]
readL0s = parse (spaceConsumer *> many sexpr <* eof) "<input>"

-- Whitespace and Lisp-style line comments.
spaceConsumer :: Parser ()
spaceConsumer = Lex.space space1 (Lex.skipLineComment ";") empty

-- (<expr>...), literals, or symbols.
sexpr :: Parser L0
sexpr = Lex.lexeme spaceConsumer (list <|> stringLiteral <|> charLiteral <|> tokenExpr)

list :: Parser L0
list = List <$> between (char '(' *> spaceConsumer) (char ')') (many sexpr)

-- "hello", including escaped characters.
stringLiteral :: Parser L0
stringLiteral = Atm . S <$> (char '"' *> manyTill Lex.charLiteral (char '"'))

-- 'a', including escaped characters.
charLiteral :: Parser L0
charLiteral = Atm . C <$> between (char '\'') (char '\'') Lex.charLiteral

-- Read a whole token before classifying it, preserving symbols such as -> and :else.
tokenExpr :: Parser L0
tokenExpr = classify <$> some (satisfy isTokenChar)
  where
    isTokenChar c = not (isSpace c || c `elem` "();\"'")

classify :: String -> L0
classify "true" = Atm (B True)
classify "false" = Atm (B False)
classify "unit" = Atm U
classify name = case parseMaybe (Lex.signed (pure ()) Lex.decimal :: Parser Integer) name of
  Just value -> Atm (I value)
  Nothing -> case parseMaybe (Lex.signed (pure ()) Lex.float :: Parser Float) name of
    Just value -> Atm (F value)
    Nothing -> Sym name
