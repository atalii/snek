{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
-- ^We don't use GADTs, I just like the syntax.

module Snek.Ir (Ins (..), compile) where
import Data.Text (Text, append)
import Snek.Ast (TypedProgram, Statement (..), ReturnBehavior, Ty (..), Name, Expr (..), Literal)
import qualified Snek.Ast
import Control.Monad.State (StateT, evalStateT, MonadTrans (lift), MonadState (put, get), modify)
import qualified Data.Text as Text
import qualified Data.List
import Snek.Util (fst3, snd3, third)
import Data.Maybe (catMaybes)

type Loc = Int
type Label = Text
data Comparison = LThan | Equal | GThan
data SymbolEntry = Argument

-- This is our... third Value type? (Counting the generic type's two
-- instantiations. It would be cool if they were all the same, but, since we
-- don't support higher order functions, Value is nothing.)
data Value where
    Int :: Integer -> Value
    Str :: Text -> Value
    Bool :: Bool -> Value
    Tuple :: [Value] -> Value

-- Almost identical to the IR as given in the assignment, but not quite:
-- + No BRZ. Feels like an instruction selection thing in a lower level to me,
--   but, shrug emoji.
--
-- + We have string instructions. (I thought these were in yours as well? But
--   the assignment on the website doesn't list them.)
--
-- + We have tuple instructions.
--
-- + We don't have RET or LEAVE because functions are just part of the IR at a
--   higher level,
data Ins where
    Set :: Loc -> Value -> Ins
    StoreTuple :: Loc -> [Loc] -> Ins
    StoreLabel :: Loc -> Label -> Ins
    Move :: Loc -> Loc -> Ins
    AddInts :: Loc -> Loc -> Loc -> Ins
    ConcatStrs :: Loc -> Loc  -> Loc -> Ins
    GetLabelAddr :: Loc -> Label -> Ins
    Branch :: Comparison -> Loc -> Loc -> Label -> Label -> Ins
    Jump :: Label -> Ins
    SetArg :: Loc -> Ins
    GetArg :: Loc -> Ins
    Call :: Loc -> Ins
    SetRet :: Loc -> Ins
    GetRet :: Loc -> Ins

-- Poorly named, but this stores a labeled part of an executable.
data Symbol where
    Fn :: Label -> [Ins] -> Symbol
    V :: Label -> Value -> Symbol

deriving instance Show Value
deriving instance Show Comparison
deriving instance Show Ins
deriving instance Show Symbol

data CompilerState = CompilerState {scope :: [(Label, SymbolEntry)], nextFresh :: Int}

emptyCompilerState :: CompilerState
emptyCompilerState = CompilerState {scope = [], nextFresh = 0}

-- I would use lenses here if I had time:
setScopeTo :: [(Text, SymbolEntry)] -> CompilerState -> CompilerState
setScopeTo scope CompilerState{scope = _, nextFresh} = CompilerState{scope, nextFresh}

incFresh :: CompilerState -> (Int, CompilerState)
incFresh CompilerState{scope, nextFresh} = (nextFresh, CompilerState{scope, nextFresh = nextFresh + 1})

type CompilerM m a = StateT CompilerState m a

type ErrorMsg = Text

compile :: TypedProgram -> Either ErrorMsg [Symbol]
compile p = evalStateT (concat <$> mapM compileTopLevel p) emptyCompilerState

compileTopLevel :: Statement ReturnBehavior Ty -> CompilerM (Either ErrorMsg) [Symbol]
compileTopLevel (Declare _ n _ e) = compDecl n e
compileTopLevel x = lift $ Left $ "Can't compile top level statement: " `append` (Text.show x)

compDecl :: Name -> Expr ReturnBehavior Ty -> CompilerM (Either ErrorMsg) [Symbol]
compDecl (_, name) (Use _ l) = lift $ Data.List.singleton <$> V name <$> eatLiteral l
compDecl (_, name) (Snek.Ast.Fn _ arg block) = enterFn arg >> compFn name block
compDecl _ e = lift $ Left $ "Can't compile declaration: " `append` (Text.show e)

compFn :: Text -> Snek.Ast.Block ReturnBehavior Ty -> CompilerM (Either ErrorMsg) [Symbol]
compFn n stmts = do comped <- mapM compSt stmts
                    let ins = concat $ map fst comped
                    let syms = concat $ map snd comped
                    return $ [Snek.Ir.Fn n ins] ++ syms

compSt :: Statement ReturnBehavior Ty -> CompilerM (Either ErrorMsg) ([Ins], [Symbol])
compSt (Invoke _ e) = (\(ins, syms, _) -> (ins, syms)) <$> compE e
compSt s = lift $ Left $ "Can't compile statement: " `append` (Text.show s)

-- Comile an expression. Return new symbols, instructions that need to be run,
-- and, additionally, where we can find the result of the expression if it
-- exists.
compE :: Expr ReturnBehavior Ty -> CompilerM (Either ErrorMsg) ([Ins], [Symbol], Maybe Loc)
compE (Snek.Ast.Call ty target args) = do
  computeArgsData <- mapM compE args
  let computeArgsIns = concat $ map fst3 computeArgsData
  let computeArgsSyms = concat $ map snd3 computeArgsData
  let computeArgsLocs = catMaybes $ map third computeArgsData

  argsLoc <- getFreshLoc
  let setupIns = if null args then []
        else computeArgsIns ++ [StoreTuple argsLoc computeArgsLocs, SetArg argsLoc]

  (targetIns, targetSyms, targetLoc) <- compE target
  (callIns, callSyms) <- case targetLoc of
    Nothing -> lift $ Left $ "Did you typecheck? No valid calling target at: " `append` (Text.show target)
    Just loc -> return (setupIns ++ targetIns ++ [Snek.Ir.Call loc], computeArgsSyms ++ targetSyms)

  if (returnIsNone ty)
    then
      return (callIns, callSyms, Nothing)
    else do
      retLoc <- getFreshLoc
      return (callIns ++ [GetRet retLoc], callSyms, Just retLoc)

compE (Snek.Ast.Use _ l) = do
  v <- lift $ eatLiteral l
  lbl <- getFreshLbl
  loc <- getFreshLoc
  return ([GetLabelAddr loc lbl], [V lbl v], Just loc)

compE (Snek.Ast.Lookup _ (_, n)) = do
  loc <- getFreshLoc
  return ([GetLabelAddr loc n], [], Just loc)

compE e = lift $ Left $ "Can't compile expression: " `append` (Text.show e)

-- Set context necessary for compiling a function. That is, clear the local
-- namespace and register the given name as referring to the function argument.
enterFn :: Name -> CompilerM (Either ErrorMsg) ()
enterFn (_, n) = modify (setScopeTo [(n, Argument)])

eatLiteral :: Literal vs ve -> Either ErrorMsg Value
eatLiteral (_, Snek.Ast.IntegerV i) = return $ Int i
eatLiteral (_, Snek.Ast.StrV s) = return $ Str s
eatLiteral (_, Snek.Ast.BoolV b) = return $ Bool b -- Never added syntax for literal booleans, so this path is cold.
eatLiteral (_, Snek.Ast.Tuple a b cs) = Tuple <$> mapM (eatLiteral . asLiteral) ([a, b] ++ cs)
  where
    asLiteral value = (Snek.Ast.Loc {Snek.Ast.line = 0, Snek.Ast.column = 0}, value)
eatLiteral e = Left $ "Require a literal, got: " `append` (Text.show e)

returnIsNone :: Ty -> Bool
returnIsNone (FnArrow _ TyUnit) = True
returnIsNone _ = False

getFreshLoc :: Monad m => CompilerM m Loc
getFreshLoc = do
  s <- get
  let (fresh, s') = incFresh s
  put s'
  return fresh

getFreshLbl :: Monad m => CompilerM m Label
getFreshLbl = (append "s" . Text.show) <$> getFreshLoc
