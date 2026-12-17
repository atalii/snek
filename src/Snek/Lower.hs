{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Snek.Lower (Error, lower) where

import Snek.Ir (Symbol (..), Ins (..), Value (..))
import Data.Text (Text)
import qualified Data.Text as Text
import Control.Monad.State (StateT, execStateT, modify)
import Control.Exception (Exception)

data LoweringState = LoweringState{ text :: Text, dataSection :: Text}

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
emptyState = LoweringState{ text = "", dataSection = ""}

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
  in addText prologue >> mapM_ lowerIns ins >> addText epilogue
  where
    stackSize = 8 * (maximum (0:(map highestLoc ins)) + 1) -- + 1 bc zero-indexed!
    highestLoc :: Ins -> Int
    highestLoc (Set l _) = l
    highestLoc (StoreTuple l ls) = maximum (l:ls)
    highestLoc (LoadTuple l t _) = max l t
    highestLoc (LoadLabel l _) = l
    highestLoc (FindLabel l _) = l
    highestLoc (Move dst src) = max dst src
    highestLoc (AddInts dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (MultInts dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (ConcatStrs dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (CmpEq dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (CmpLt dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (LAnd dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (LOr dst src1 src2) = maximum [dst, src1, src2]
    highestLoc (LNot dst src) = maximum [dst, src]
    highestLoc (BranchZ l _ _) = l
    highestLoc (Jump _) = 0
    highestLoc (SetArg l) = l
    highestLoc (GetArg l) = l
    highestLoc (Call l) = l
    highestLoc (CallBuiltin _) = 0
    highestLoc (SetRet l) = l
    highestLoc (GetRet l) = l
    highestLoc (Ret) = 0
    highestLoc (PrintStr l) = l
    highestLoc (Builtin _ (Just l)) = l
    highestLoc (Builtin _ Nothing) = 0
    highestLoc (IRLabel _) = 0

lowerIns :: Ins -> LoweringM ()
lowerIns (Builtin b l) = addText $ Text.unlines [
  (case l of
    Just l' -> loadLocal "%rdi" l'
    Nothing -> ""),

  Text.concat ["\tcall ", b, "@PLT"]
  ]
lowerIns (LoadLabel dst lbl) = addText $ Text.unlines [
  Text.concat ["\tmovq ", lbl, "(%rip), ", "%rsi"],
  storeLocal dst "%rsi"
  ]
lowerIns (FindLabel dst lbl) = addText $ Text.unlines [
  Text.concat ["\tleaq ", lbl, "(%rip), ", "%rsi"],
  storeLocal dst "%rsi"
  ]
lowerIns (SetRet loc) = addText $ loadLocal "%rax" loc `Text.append` "\n"
lowerIns (GetRet loc) = addText $ storeLocal loc "%rax" `Text.append` "\n"
lowerIns Ret = addText "\tleave\n\tret\n"
lowerIns (Call loc) = addText $ Text.concat ["\tcall *", Text.show ((loc + 1) * (-8)), "(%rbp)\n"]
lowerIns (AddInts lhs rhs dst) = addText $ Text.unlines
  [ loadLocal "%rdi" lhs,
    loadLocal "%rsi" rhs,
    "\taddq %rdi, %rsi",
    storeLocal dst "%rsi"
  ]
lowerIns (MultInts lhs rhs dst) = addText $ Text.unlines
  [ loadLocal "%rdi" lhs,
    loadLocal "%rax" rhs,
    "\tmulq %rsi",
    storeLocal dst "%rax"
  ]
lowerIns (SetArg l) = addText $ Text.unlines [loadLocal "%rdi" l]
lowerIns (GetArg l) = addText $ Text.unlines ["\tmovq (%rdi), %rdi", storeLocal l "%rdi"]
lowerIns (StoreTuple dst srcs) = addText $ Text.unlines $ [
  Text.concat ["\tmovq $", Text.show (length srcs), ", %rdi"],
  "call snek_builtin_allocTuple@PLT",
  "xorq %rdi, %rdi"
  ] ++ storeValues srcs ++ [
  storeLocal dst "%rax"
  ]
  where
    storeValues [] = []
    storeValues (x:xs) = (Text.unlines [
      loadLocal "%rsi" x,
      "\tmovq %rsi, (%rax, %rdi, 8)",
      "\tincq %rdi"
      ]):(storeValues xs)
lowerIns (LoadTuple dst src idx) = addText $ Text.unlines $
  [ loadLocal "%rdi" src,
    Text.concat ["\tmovq $", Text.show idx, ", %rsi"],
    "\tmovq (%rdi, %rsi, 8), %rdi",
    storeLocal dst "%rdi"
  ]
lowerIns (CmpEq dst lhs rhs) = addText $ Text.unlines $ [
    loadLocal "%rdi" lhs,
    loadLocal "%rsi" rhs,
    "\txorq %rsi, %rdi",
    "\ttestq %rdi, %rdi",
    "\tsete %al",
    "\tmovzx %al, %rax",
    storeLocal dst "%rax"
  ]
lowerIns (CmpLt dst lhs rhs) = addText $ Text.unlines $ [
    loadLocal "%rdi" lhs,
    loadLocal "%rsi" rhs,
    "\tsubq %rsi, %rdi",
    "\tsetb %al",
    "\tmovzx %al, %rax",
    storeLocal dst "%rax"
  ]
lowerIns (LAnd dst lhs rhs) = addText $ Text.unlines $ [
    loadLocal "%rdi" lhs,
    loadLocal "%rsi" rhs,
    "\tandq %rsi, %rdi",
    storeLocal dst "%rdi"
  ]
lowerIns (LOr dst lhs rhs) = addText $ Text.unlines $ [
    loadLocal "%rdi" lhs,
    loadLocal "%rsi" rhs,
    "\torq %rsi, %rdi",
    storeLocal dst "%rdi"
  ]
lowerIns (LNot dst src) = addText $ Text.unlines $ [
    loadLocal "%rdi" src,
    "\tnegq %rdi",
    storeLocal dst "%rdi"
  ]
lowerIns (BranchZ t tb fb) = addText $ Text.unlines $ [
    loadLocal "%rdi" t,
    "\ttestq %rdi, %rdi",
    Text.concat ["\tjz ", fb],
    Text.concat ["\tjmp ", tb]
  ]
lowerIns (Jump l) = addText $ Text.concat ["\tjmp ", l, "\n"]

lowerIns (Move dst src) = addText $ Text.unlines $ [
  loadLocal "%rdi" src,
  storeLocal dst "%rdi"
  ]

lowerIns (IRLabel t) = addText $ Text.concat [t, ":\n"]

lowerIns i = error $ "lowerIns: unimpl: " ++ show i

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
    addData' LoweringState{text, dataSection} = LoweringState{text, dataSection = Text.concat [dataSection, label, ":\n\t", directive, "\n"]}

addText :: Text -> LoweringM ()
addText new = modify addText'
  where
    addText' LoweringState{text, dataSection} = LoweringState{text = text `Text.append` new, dataSection}

addRoData :: Text -> Text -> LoweringM ()
addRoData label directive = modify addRoData'
  where
    addRoData' LoweringState{text, dataSection} = LoweringState{text, dataSection = Text.append dataSection addition}
    addition = Text.unlines [
        "\t.section .rodata",
        Text.concat [label, ":\n\t", directive],
        "\t.section .data.rel.local,\"aw\""]

loadLocal :: Text -> Int -> Text
loadLocal dst src = Text.concat ["\tmovq ", Text.show ((src + 1) * (-8)), "(%rbp), ", dst]

storeLocal :: Int -> Text -> Text
storeLocal dst src = Text.concat ["\tmovq ", src, ", ", Text.show ((dst + 1) * (-8)), "(%rbp)"]
