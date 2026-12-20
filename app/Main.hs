module Main (main) where

import Core (lower)
import Reader (readL0)
import Control.Monad (unless)
import Data.Char (isSpace)
import System.IO (hFlush, isEOF, stdout)
import Text.Show.Pretty (ppShow)

main :: IO ()
main = repl

repl :: IO ()
repl = do
  putStr "daisy> "
  hFlush stdout
  eof <- isEOF
  unless eof $ do
    input <- getLine
    unless (input == ":quit") $ do
      unless (all isSpace input) $ do
        case readL0 input of
          Left err -> putStrLn err
          Right l0 -> do
            putStrLn "L0:"
            putStrLn (ppShow l0)
            case lower l0 of
              Left err -> putStrLn err
              Right l1 -> do
                putStrLn "L1:"
                putStrLn (ppShow l1)
      repl
