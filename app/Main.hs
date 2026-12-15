{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Snek.Analysis
import Snek.Lex.Lexer
import Snek.Parser
import Snek.Util
import System.Environment
import System.Exit
import Snek.Ir (compile)

main :: IO ()
main = getArgs >>= fstArg >>= scanFile >>= escalate . parse >>= escalate . analyze >>= print . compile
  where
    fstArg [x] = return x
    fstArg _ = putStrLn "todo: real arg parsing" >> exitWith (ExitFailure 1)
