module Main (main) where

import Snek.Analysis
import Snek.Lex.Lexer
import Snek.Parser
import Snek.Util
import System.Environment
import System.Exit
import Snek.Ir (compile)
import Snek.Lower (lower)
import System.IO (stderr, hPutStrLn)
import Snek.Ir (Symbol (V, Fn), Ins (IRLabel, Jump, BranchZ, Ret))
import qualified Data.Text.IO as Text
import Data.Text (unpack)

main :: IO ()
main = getArgs >>= fstArg >>= scanFile >>= escalate . parse >>= escalate . analyze >>= escalate . compile >>= \c -> do
    comped <- escalate (lower c)
    Text.putStrLn comped
    outputCfg c
  where
    fstArg [x] = return x
    fstArg _ = putStrLn "todo: real arg parsing" >> exitWith (ExitFailure 1)

    -- Malice. Sorry.
    outputCfg :: [Symbol] -> IO ()
    outputCfg s = hPutStrLn stderr formatCfg
      where
        formatCfg = unlines $ ["digraph cfg {"] ++ formatCfg' s ++ ["}"]

        formatCfg' :: [Symbol] -> [String]
        formatCfg' [] = []
        formatCfg' (x:xs) = formatSym x ++ formatCfg' xs

        formatSym (V _ _) = []
        formatSym (Fn n inses) = ["subgraph cluster_" ++ unpack n ++ " {", "label = " ++ show n ++ ";"] ++ formatInses (unpack n) (0::Integer) Nothing inses ++ [ "}"]

        formatInses :: String -> Integer -> (Maybe String) -> [Ins] -> [String]
        formatInses _ _ _ [] = []
        formatInses fnName count prev ((Ret):xs) =
          let us = fnName ++ "ret"
          in [
            node us "out"
          ] ++ formatInses fnName count Nothing xs ++ prevLink us prev
        formatInses fnName count prev ((Jump l):xs) =
          let us = fnName ++ show count
          in [
            node us l,
            show us ++ " -> " ++ show (fnName ++ show l) ++ ";"
          ] ++ formatInses fnName (count + 1) Nothing xs ++ prevLink us prev
        formatInses fnName count prev ((BranchZ _ t f):xs) =
          let us = fnName ++ show count
          in [
            node us "BranchEq",
            show us ++ " -> " ++ show (fnName ++ show t) ++ ";",
            show us ++ " -> " ++ show (fnName ++ show f) ++ ";"
          ] ++ formatInses fnName count Nothing xs ++ prevLink us prev
        formatInses fnName count prev ((IRLabel l):xs) =
          let us = fnName ++ show l in
          [node us l] ++ formatInses fnName (count + 1) (Just us) xs ++ prevLink us prev
        formatInses fnName count prev (ins:xs) =
          let us = fnName ++ show count in [
            node us (show ins)
          ] ++ prevLink us prev ++ formatInses fnName (count + 1) (Just us) xs

        prevLink :: String -> (Maybe String) -> [String]
        prevLink dst (Just src) = [show src ++ " -> " ++ show dst]
        prevLink _ Nothing = []

        node n l = show n ++ " [label="  ++ show l ++"];"
