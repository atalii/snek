{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
-- ^We don't use GADTs, I just like the syntax.

module Snek.Ir (Ins (..), compile, Symbol (..), Value (..)) where
import Data.Text (Text, append)
import Snek.Ast (TypedProgram, Statement (..), ReturnBehavior, Ty (..), Name, Expr (..), Literal)
import qualified Snek.Ast
import Control.Monad.State (StateT, evalStateT, MonadTrans (lift), MonadState (put, get), modify, gets)
import qualified Data.Text as Text
import qualified Data.List
import Snek.Util (fst3, snd3, third)
import Data.Maybe (catMaybes)
import Control.Exception (Exception)
import Debug.Trace (traceShowId)

type Loc = Int
type Label = Text
type SymbolEntry = Loc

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
-- + We don't have ENTER or LEAVE because functions are just part of the IR at a
--   higher level,
data Ins where
    Builtin :: Label -> Maybe Loc -> Ins
    Set :: Loc -> Value -> Ins
    StoreTuple :: Loc -> [Loc] -> Ins
    LoadTuple :: Loc -> Loc -> Int -> Ins
    LoadLabel :: Loc -> Label -> Ins
    FindLabel :: Loc -> Label -> Ins
    Move :: Loc -> Loc -> Ins
    AddInts :: Loc -> Loc -> Loc -> Ins
    MultInts :: Loc -> Loc -> Loc -> Ins
    LAnd :: Loc -> Loc -> Loc -> Ins
    LOr :: Loc -> Loc -> Loc -> Ins
    LNot :: Loc -> Loc -> Ins
    CmpEq :: Loc -> Loc -> Loc -> Ins
    CmpLt :: Loc -> Loc -> Loc -> Ins
    ConcatStrs :: Loc -> Loc  -> Loc -> Ins
    BranchZ :: Loc -> Label -> Label -> Ins
    Jump :: Label -> Ins
    SetArg :: Loc -> Ins
    GetArg :: Loc -> Ins
    Call :: Loc -> Ins
    CallBuiltin :: Text -> Ins
    SetRet :: Loc -> Ins
    GetRet :: Loc -> Ins
    Ret :: Ins
    PrintStr :: Loc -> Ins
    IRLabel :: Label -> Ins

-- Poorly named, but this stores a labeled part of an executable.
data Symbol where
    Fn :: Label -> [Ins] -> Symbol
    V :: Label -> Value -> Symbol

deriving instance Show Value
deriving instance Show Ins
deriving instance Show Symbol

data CompilerState = CompilerState {scope :: [(Label, SymbolEntry)], nextFreshLabel :: Int, nextFreshLoc :: Int, fns :: [Text]}

emptyCompilerState :: TypedProgram -> CompilerState
emptyCompilerState tp = CompilerState {scope = [], nextFreshLabel = 0, nextFreshLoc = 0, fns = getFns tp}
  where
    getFns [] = []
    getFns ((Declare _ (_, n) (FnArrow _ _) _):xs) = (n:getFns xs)
    getFns (_:xs) = getFns xs

-- I would use lenses here if I had time:
setScopeTo :: [(Text, SymbolEntry)] -> CompilerState -> CompilerState
setScopeTo newScope CompilerState{scope = _, nextFreshLabel, nextFreshLoc, fns} = CompilerState{scope = newScope, nextFreshLabel, nextFreshLoc, fns}

resetStack :: CompilerState -> CompilerState
resetStack CompilerState{scope = _, nextFreshLabel, nextFreshLoc = _, fns} = CompilerState{scope = [], nextFreshLabel, nextFreshLoc = 0, fns}

-- TODO: why tf didn't i make these monadic??? literally returning (a, State) LOL
incFreshLabel :: CompilerState -> (Int, CompilerState)
incFreshLabel CompilerState{scope, nextFreshLabel, nextFreshLoc, fns} = (nextFreshLabel, CompilerState{scope, nextFreshLabel = nextFreshLabel + 1, nextFreshLoc, fns})

incFreshLoc :: CompilerState -> CompilerState
incFreshLoc CompilerState{scope, nextFreshLabel, nextFreshLoc, fns} = CompilerState{scope, nextFreshLabel, nextFreshLoc = nextFreshLoc + 1, fns}

type CompilerM m a = StateT CompilerState m a

data CompError = E Text
  deriving (Show)

instance Exception CompError

compile :: TypedProgram -> Either CompError [Symbol]
compile p = evalStateT (concat <$> mapM compileTopLevel p) (emptyCompilerState p)

compileTopLevel :: Statement ReturnBehavior Ty -> CompilerM (Either CompError) [Symbol]
compileTopLevel (Declare _ n _ e) = compDecl n e
compileTopLevel x = lift $ Left $ E $ "Can't compile top level statement: " `append` (Text.show x)

compDecl :: Name -> Expr ReturnBehavior Ty -> CompilerM (Either CompError) [Symbol]
compDecl (_, name) (Use _ l) = lift $ Data.List.singleton <$> V name <$> eatLiteral l
compDecl (_, name) (Snek.Ast.Fn ty (_,arg) block) = compFn ty name arg block
compDecl _ e = lift $ Left $ E $ "Can't compile declaration: " `append` (Text.show e)

compFn :: Ty -> Text -> Text -> Snek.Ast.Block ReturnBehavior Ty -> CompilerM (Either CompError) [Symbol]
compFn (FnArrow TyUnit _) n _ stmts = do
                    modify resetStack
                    comped <- mapM compSt stmts
                    let ins = concat $ map fst comped
                    let syms = concat $ map snd comped
                    return $ [Snek.Ir.Fn n ins] ++ syms
compFn _ n arg stmts = do
  modify resetStack
  argL <- getFreshLoc
  modify (setScopeTo [(arg, argL)])

  comped <- mapM compSt stmts
  let ins = concat $ map fst comped
  let syms = concat $ map snd comped
  return $ [Snek.Ir.Fn n ([GetArg argL] ++ ins)] ++ syms

compSt :: Statement ReturnBehavior Ty -> CompilerM (Either CompError) ([Ins], [Symbol])
compSt (Invoke _ e) = (\(ins, syms, _) -> (ins, syms)) <$> compE e

compSt (Pass _) = return ([], [])

compSt (Snek.Ast.Cond _ cond tb fb) = do
  (condIns, condSyms, cond') <- compE cond
  case cond' of
    Just cond'' -> do
      tb' <- mapM compSt tb
      let tbIns = concat $ map fst tb'
      let tbSyms = concat $ map snd tb'
      fb' <- mapM compSt fb
      let fbIns = concat $ map fst fb'
      let fbSyms = concat $ map snd fb'
      tbLabel <- getFreshLbl
      fbLabel <- getFreshLbl
      return (condIns ++ [BranchZ cond'' tbLabel fbLabel, IRLabel tbLabel] ++ tbIns ++ [IRLabel fbLabel] ++ fbIns,
          condSyms ++ tbSyms ++ fbSyms)
    Nothing -> error "unreachable"

compSt (Snek.Ast.Assign _ (_, n) e) = do
  (ins, syms, src) <- compE e
  dst <- gets $ findVar n
  case (dst, src) of
    (Just dst', Just src') -> return (ins ++ [Move dst' src'], syms)
    _ -> error "unreachable"

compSt (Snek.Ast.Declare _ (_, n) _ e) = do
  (ins, syms, loc) <- compE e
  case loc of
    Just loc' -> do
      addToStack n loc'
      return (ins, syms)
    Nothing -> lift $ Left $ E $ "Did you typecheck? Assignment to no value: " `Text.append` Text.show e

compSt (Snek.Ast.Return _ e) = do
  (ins, syms, loc) <- compE e
  case loc of
    Just loc' -> do
      return (ins ++ [SetRet loc', Ret], syms)
    Nothing -> lift $ Left $ E $ "Did you typecheck? Return without a value: " `Text.append` Text.show e

compSt (Snek.Ast.WhileLoop _ cond body) = do
  (condIns, condSyms, condLoc) <- compE cond
  case condLoc of
    Just condLoc' -> do
      body' <- mapM compSt body
      let bodyIns = concat $ map fst body'
      let bodySyms = concat $ map snd body'
      check <- getFreshLbl
      loopBody <- getFreshLbl
      out <- getFreshLbl
      return (
          [Jump check, IRLabel loopBody] ++ bodyIns ++ [IRLabel check] ++ condIns ++ [BranchZ condLoc' loopBody out, IRLabel out],
          condSyms ++ bodySyms)
    Nothing -> error "unreachable"

-- Compile an expression. Return new symbols, instructions that need to be run,
-- and, additionally, where we can find the result of the expression if it
-- exists.
compE :: Expr ReturnBehavior Ty -> CompilerM (Either CompError) ([Ins], [Symbol], Maybe Loc)

-- LOL—Overload resolution should prob happen. Also snek_builtin_* should be an illegal name for uesrs. but whatever
compE (Snek.Ast.Call _ (Lookup _ (_,"print")) [arg]) = do
  (ins, syms, l) <- compE arg
  case l of
    Just l' -> do
      fn <- pickFunction $ Snek.Ast.getVe arg
      return (ins ++ [Builtin fn (Just l')], syms, Nothing)
    Nothing -> error "unreachable"
  where
    pickFunction TyInt = return "snek_builtin_printInt"
    pickFunction TyStr = return "snek_builtin_printStr"
    pickFunction TyBool = return "snek_builtin_printBool"
    pickFunction t = lift $ Left $ E $ "Can't print: " `Text.append` Text.show t

compE (Snek.Ast.Call _ (Lookup _ (_,"input")) []) = do
   r <- getFreshLoc
   return ([Builtin "snek_builtin_input" Nothing, GetRet r], [], Just r)

compE (Snek.Ast.Call ty target args) = do
  computeArgsData <- mapM compE args
  let computeArgsIns = concat $ map fst3 computeArgsData
  let computeArgsSyms = concat $ map snd3 computeArgsData
  let computeArgsLocs = catMaybes $ map third computeArgsData

  argsLoc <- getFreshLoc
  let setupIns = if null args then []
        else computeArgsIns ++ [StoreTuple argsLoc computeArgsLocs, SetArg argsLoc]

  (targetIns, targetSyms, targetLoc) <- compE (traceShowId target)
  (callIns, callSyms) <- case targetLoc of
    Nothing -> lift $ Left $ E $ "Did you typecheck? No valid calling target at: " `append` (Text.show target)
    Just loc -> return (targetIns ++ setupIns ++ [Snek.Ir.Call loc], computeArgsSyms ++ targetSyms)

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
  return ([LoadLabel loc lbl], [V lbl v], Just loc)

compE (Snek.Ast.Lookup _ (_, n)) = do
  loc <- gets $ findVar n
  -- Messy, should be monadic.
  case loc of
    Just l -> return ([], [], Just l)
    Nothing -> do
      l <- getFreshLoc
      isFunc <- elem n <$> gets fns
      return $ if isFunc then  ([FindLabel l n], [], Just l) else ([LoadLabel l n], [], Just l)

compE (Snek.Ast.Add TyInt lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      result <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [AddInts lhs' rhs' result], lhsSyms ++ rhsSyms, Just result)
    _ -> lift $ Left $ E $ "Did you typecheck? Adding without operands: " `append` (Text.show lhs)

compE (Snek.Ast.Mult TyInt lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      result <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [MultInts lhs' rhs' result], lhsSyms ++ rhsSyms, Just result)
    _ -> lift $ Left $ E $ "Did you typecheck? Adding without operands: " `append` (Text.show lhs)

compE (Snek.Ast.Expn TyInt lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      args <- getFreshLoc
      result <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [
        StoreTuple args [lhs', rhs'],
        SetArg args,
        Builtin "snek_builtin_expn" (Just args),
        GetRet result
        ], lhsSyms ++ rhsSyms, Just result)
    _ -> error "unreachable"

compE (Snek.Ast.CmpEq _ lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      r <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [Snek.Ir.CmpEq r lhs' rhs'], lhsSyms ++ rhsSyms, Just r)
    _ -> error "unreachable"

compE (Snek.Ast.CmpLt _ lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      r <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [Snek.Ir.CmpLt r lhs' rhs'], lhsSyms ++ rhsSyms, Just r)
    _ -> error "unreachable"

-- I'm copy-pasting this kind of thing. Just for time pressure—otherwise there's an easy abstraction here for binops.
compE (Snek.Ast.And _ lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      result <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [LAnd lhs' rhs' result], lhsSyms ++ rhsSyms, Just result)
    _ -> error "unreachable"

-- I'm copy-pasting this kind of thing. Just for time pressure—otherwise there's an easy abstraction here for binops.
compE (Snek.Ast.Or _ lhsE rhsE) = do
  (lhsIns, lhsSyms, lhs) <- compE lhsE
  (rhsIns, rhsSyms, rhs) <- compE rhsE
  case (lhs, rhs) of
    (Just lhs', Just rhs') -> do
      result <- getFreshLoc
      return (lhsIns ++ rhsIns ++ [LOr lhs' rhs' result], lhsSyms ++ rhsSyms, Just result)
    _ -> error "unreachable"

compE (Snek.Ast.Not _ e) = do
  (eIns, eSyms, e') <- compE e
  case e' of
    Just e'' -> do
      r <- getFreshLoc
      return (eIns ++ [LNot e'' r], eSyms, Just r)
    Nothing -> error "unreachable"

-- A 1-tuple is identical to its containee.
compE (Snek.Ast.MkTuple _ []) = error "unreachable"
compE (Snek.Ast.MkTuple _ [e]) = compE e
compE (Snek.Ast.MkTuple _ tups) = do
  computeArgsData <- mapM compE tups
  let tupsIns = concat $ map fst3 computeArgsData
  let tupsSyms = concat $ map snd3 computeArgsData
  let tupsLocs = catMaybes $ map third computeArgsData
  l <- getFreshLoc
  return $ (tupsIns ++ [StoreTuple l tupsLocs], tupsSyms, Just l)

compE (Snek.Ast.TupleIdx _ tE i) = do
  (tIns, tSym, tLoc) <- compE tE
  dst <- getFreshLoc
  case tLoc of
    Just t' -> return (tIns ++ [LoadTuple dst t' (fromInteger i)], tSym, Just dst)
    Nothing -> error "unreachable"

compE e = lift $ Left $ E $ "Can't compile expression: " `append` (Text.show e)

findVar :: Text -> CompilerState -> Maybe SymbolEntry
findVar n state = findVar' $ scope state
  where
    findVar' [] = Nothing
    findVar' ((x, l):_) | x == n = Just l
    findVar' (_:xs) = findVar' xs

eatLiteral :: Literal vs ve -> Either CompError Value
eatLiteral (_, Snek.Ast.IntegerV i) = return $ Int i
eatLiteral (_, Snek.Ast.StrV s) = return $ Str s
eatLiteral (_, Snek.Ast.BoolV b) = return $ Bool b -- Never added syntax for literal booleans, so this path is cold.
eatLiteral (_, Snek.Ast.Tuple a b cs) = Tuple <$> mapM (eatLiteral . asLiteral) ([a, b] ++ cs)
  where
    asLiteral value = (Snek.Ast.Loc {Snek.Ast.line = 0, Snek.Ast.column = 0}, value)
eatLiteral e = Left $ E $ "Require a literal, got: " `append` (Text.show e)

returnIsNone :: Ty -> Bool
returnIsNone (FnArrow _ TyUnit) = True
returnIsNone _ = False

getFreshLoc :: Monad m => CompilerM m Loc
getFreshLoc = gets nextFreshLoc <* modify incFreshLoc

getFreshLbl :: Monad m => CompilerM m Label
getFreshLbl = do
  s <- get
  let (fresh, s') = incFreshLabel s
  put s'
  return $ append "s" (Text.show fresh)


addToStack :: Text -> Loc -> CompilerM (Either CompError) ()
addToStack lbl loc = modify addToStack'
  where
    addToStack' CompilerState{scope, nextFreshLabel, nextFreshLoc, fns} = CompilerState{scope = (lbl, loc):scope, nextFreshLabel, nextFreshLoc, fns}
