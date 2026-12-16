module Main (main) where

import Snek.Analysis
import Snek.Lex.Lexer
import Snek.Parser
import Snek.Util
import System.Environment
import System.Exit
import Snek.Ir (compile)
import Snek.Lower (lower)
import System.IO (hPrint, stderr)
import qualified Data.Text.IO

main :: IO ()
main = getArgs >>= fstArg >>= scanFile >>= escalate . parse >>= escalate . analyze >>= escalate . compile >>= inspect >>= escalate . lower >>= Data.Text.IO.putStrLn
  where
    fstArg [x] = return x
    fstArg _ = putStrLn "todo: real arg parsing" >> exitWith (ExitFailure 1)

    inspect :: Show a => a -> IO a
    inspect x = hPrint stderr x >> return x
