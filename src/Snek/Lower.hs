{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Snek.Lower (Error, lower) where

import Snek.Ir (Symbol (..), Ins (..), Value (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Control.Monad.State (StateT, execStateT, modify, gets)
import Control.Exception (Exception)

data LoweringState = LoweringState{ text :: Text, dataSection :: Text, inMain :: Bool }

data Error = Error
  deriving (Show)

instance Exception Error

type LoweringM a = StateT LoweringState (Either Error) a

extractAsm :: LoweringState -> Text
extractAsm LoweringState{text, dataSection} = Text.unlines [
    "\t.section .data.rel.local,\"aw\"",
    dataSection,
    "\t.section .note.GNU-stack,\"\",@progbits",
    "\t.text\n.globl main",
    text]

emptyState :: LoweringState
emptyState = LoweringState{ text = "", dataSection = "", inMain = False}

lower :: [Symbol] -> Either Error Text
lower ins = extractAsm <$> execStateT (mapM lower' ins) emptyState
  where
    lower' :: Symbol -> LoweringM ()
    lower' (Fn name body) = lowerFunction name body
    lower' (V name val) = lowerValue name val

lowerFunction :: Text -> [Ins] -> LoweringM ()
lowerFunction name ins =
  let
    prologue = Text.unlines [
      Text.concat [name, ":"],
      "\tpushq %rbp",
      "\tmovq %rsp, %rbp",
      Text.concat ["\tsubq $", Text.show stackSize, ", %rsp"]
      ]
    epilogue = Text.unlines ["\tleave", "\tret"]
  in do
    if name == "main" then setMain else return ()
    addText prologue >> mapM_ lowerIns ins >> addText epilogue
    clearMain
  where
    stackSize = 8 * maximum (map highestLoc ins)
    highestLoc :: Ins -> Int
    highestLoc (Set l _) = l
    highestLoc (StoreTuple l ls) = maximum (l:ls)
    highestLoc (StoreLabel l _) = l
    highestLoc (Move dst src) = max dst src
    highestLoc (AddInts dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (ConcatStrs dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (Branch _ a b _ _) = max a b
    highestLoc (Jump _) = 0
    highestLoc (SetArg l) = l
    highestLoc (GetArg l) = l
    highestLoc (Call l) = l
    highestLoc (CallBuiltin _) = 0
    highestLoc (SetRet l) = l
    highestLoc (GetRet l) = l
    highestLoc (Ret) = 0

lowerIns :: Ins -> LoweringM ()
lowerIns (StoreLabel dst loc) = addText $ Text.unlines [
  Text.concat ["\tleaq ", loc, "(%rip), ", "%rsi"],
  storeLocal "%rsi" dst
  ]
lowerIns (SetRet loc) =
  do
    main <- checkIfMain
    addText $ loadLocal loc "%rax" `Text.append` "\n"
    if main then addText $ Text.concat ["\tmovq (%rax), %rax\n"] else return ()
lowerIns (GetRet loc) = addText $ storeLocal "%rax" loc `Text.append` "\n"
lowerIns Ret = addText "\tleave\n\tret\n"
lowerIns (Call loc) = addText $ Text.concat ["\tcall *", Text.show ((loc + 1) * (-8)), "(%rbp)\n"]
lowerIns _ = error "lowerIns: unimpl"

lowerValue :: Text -> Value -> LoweringM ()
lowerValue n (Snek.Ir.Int i) = addData n (".quad " `Text.append` Text.show i)
lowerValue n (Str s) = do
    addRoData ("." `Text.append` n) (".asciz " `Text.append` Text.show s)
    addData n (Text.concat [".quad ", ".", n])

lowerValue n (Bool b) = addData n (".quad" `Text.append` if b then "1" else "0")
lowerValue _ (Tuple _) = error "unimpl"


addData :: Text -> Text -> LoweringM ()
addData label directive = modify addData'
  where
    addData' LoweringState{text, dataSection, inMain} = LoweringState{text, dataSection = Text.concat [dataSection, label, ":\n\t", directive, "\n"], inMain}

addText :: Text -> LoweringM ()
addText new = modify addText'
  where
    addText' LoweringState{text, dataSection, inMain} = LoweringState{text = text `Text.append` new, dataSection, inMain}

addRoData :: Text -> Text -> LoweringM ()
addRoData label directive = modify addRoData'
  where
    addRoData' LoweringState{text, dataSection, inMain} = LoweringState{text, dataSection = Text.append dataSection addition, inMain}
    addition = Text.unlines [
        "\t.section .rodata",
        Text.concat [label, ":\n\t", directive],
        "\t.section .data.rel.local,\"aw\""]

setMain :: LoweringM ()
setMain = modify setMain'
  where
    setMain' LoweringState{text, dataSection, inMain = _} = LoweringState{ text, dataSection, inMain = True }

clearMain :: LoweringM ()
clearMain = modify setMain'
  where
    setMain' LoweringState{text, dataSection, inMain = _} = LoweringState{ text, dataSection, inMain = False }

checkIfMain :: LoweringM Bool
checkIfMain = gets isMain
  where
    isMain LoweringState{text = _, dataSection = _, inMain} = inMain


storeLocal :: Text -> Int -> Text
storeLocal dst src = Text.concat ["\tmovq ", dst, ", ", Text.show ((src + 1) * (-8)), "(%rbp)"]

loadLocal :: Int -> Text -> Text
loadLocal dst src = Text.concat ["\tmovq ", Text.show ((dst + 1) * (-8)), "(%rbp), ", src]
