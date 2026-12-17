{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ExistentialQuantification #-}

module Snek.Analysis (analyze, Problem (..)) where

import Control.Exception
import Control.Monad (foldM)
import Control.Monad.State.Lazy
import Data.Map
import Data.Text
import Snek.Ast
import Snek.Util

data Problem
  = forall vs ve. (Show vs, Show ve) => UnexpectedTopLevel (Statement vs ve)
  | DefinedTwice Text
  | MismatchedReturn Text
  | ShouldReturn Text Ty
  | DoesntAlwaysReturn Text Ty
  | MismatchedDecl Text Ty Ty
  | MismatchedAssgn Name Ty Ty
  | Unbound Name
  | CondMustBeBool Ty
  | UnreachableCode
  | CantReturnEither Ty Ty
  | BadBinOp Ty Ty
  | NegationOf Ty
  | ClosuresUnimplemented
  | BadCall

deriving instance Show Problem

instance Exception Problem

type Defs = Map Text Ty

type Symtab = Map Text Ty

type TypecheckingM a = StateT Symtab (Either Problem) a

analyze :: Program -> Either Problem TypedProgram
analyze p = collectDefs p >>= typecheck p

collectDefs :: Program -> Either Problem Defs
collectDefs (Program stmts) = fromAList =<< mapM collectDefs' stmts
  where
    collectDefs' :: Statement () () -> Either Problem (Text, Ty)
    collectDefs' (Declare _ n t _) = Right (snd n, t)
    collectDefs' s = Left (UnexpectedTopLevel s)

    fromAList :: [(Text, Ty)] -> Either Problem Defs
    fromAList = foldM (insertOr DefinedTwice) prelude

    prelude = fromList [("print", FnArrow TyAny TyUnit), ("input", FnArrow TyUnit TyStr)]

typecheck :: Program -> Defs -> Either Problem TypedProgram
typecheck (Program stmts) delta = typecheckB delta Data.Map.empty stmts

typecheckB :: Defs -> Symtab -> Block vs ve -> Either Problem (Block ReturnBehavior Ty)
typecheckB delta gamma stmts = evalStateT (mapM (typecheckS delta) stmts) gamma

typecheckS :: Defs -> Statement vs ve -> TypecheckingM (Statement ReturnBehavior Ty)
typecheckS delta (Declare _ n t@(FnArrow argT retT) (Fn _ argN body)) = do
  gamma <- Control.Monad.State.Lazy.get
  body' <- lift (typecheckB delta (insert (snd argN) argT gamma) body)
  retBehavior <- lift $ seqRbs $ Prelude.map getVs body'
  let f' = Fn t argN body'
  let decl = Declare retBehavior n t f'
  case retBehavior of
    CertainRet r | r == retT -> lift $ Right decl
    CertainRet _ -> lift $ Left $ ShouldReturn (snd n) retT
    NoRet | retT == TyUnit -> lift $ Right decl
    NoRet -> lift $ Left $ ShouldReturn (snd n) retT
    Possibly _ -> lift $ Left $ DoesntAlwaysReturn (snd n) retT
typecheckS delta (Declare _ n ty e) = do
  gamma <- Control.Monad.State.Lazy.get
  e' <- lift $ typecheckE delta gamma e
  let ty' = getVe e'
  if ty == ty'
    then do
      modify (insert (snd n) ty)
      lift $ Right (Declare NoRet n ty e')
    else lift $ Left (MismatchedDecl (snd n) ty ty')
typecheckS delta (Assign _ lhs rhs) = do
  gamma <- Control.Monad.State.Lazy.get
  case gamma !? (snd lhs) of
    Nothing -> lift $ Left $ Unbound lhs
    Just ty -> do
      rhs' <- lift $ typecheckE delta gamma rhs
      let ty' = getVe rhs'
      let rv = Assign NoRet lhs rhs'
      if ty == ty' then lift (Right rv) else lift (Left (MismatchedAssgn lhs ty ty'))
typecheckS _ (Pass _) = lift $ Right $ Pass NoRet
typecheckS delta (Cond _ c lhs rhs) = do
  gamma <- Control.Monad.State.Lazy.get
  c' <- lift $ typecheckE delta gamma c
  let ty' = getVe c'
  if ty' /= TyBool
    then lift $ Left (CondMustBeBool ty')
    else do
      lhs' <- lift $ typecheckB delta gamma lhs
      rhs' <- lift $ typecheckB delta gamma rhs
      lhsRb <- lift $ seqRbs $ Prelude.map getVs lhs'
      rhsRb <- lift $ seqRbs $ Prelude.map getVs rhs'
      rb <- lift $ eitherRb lhsRb rhsRb
      lift $ return $ Cond rb c' lhs' rhs'
typecheckS delta (WhileLoop _ c b) = do
  gamma <- Control.Monad.State.Lazy.get
  c' <- lift $ typecheckE delta gamma c
  let ty' = getVe c'
  if ty' /= TyBool
    then lift $ Left (CondMustBeBool ty')
    else do
      b' <- lift $ typecheckB delta gamma b
      tRb <- lift $ seqRbs $ Prelude.map getVs b'
      rb <- lift $ eitherRb NoRet tRb
      lift $ return $ WhileLoop rb c' b'
typecheckS delta (Return _ e) = do
  gamma <- Control.Monad.State.Lazy.get
  e' <- lift $ typecheckE delta gamma e
  lift $ return $ Return (CertainRet (getVe e')) e'
typecheckS delta (Invoke _ e) = do
  gamma <- Control.Monad.State.Lazy.get
  e' <- lift $ typecheckE delta gamma e
  lift $ return $ Invoke NoRet e'

wranglePrimV :: (a, Value vs ve) -> (a, Value vs' ve')
wranglePrimV (a, IntegerV x)= (a, IntegerV x)
wranglePrimV (a, StrV x) = (a, StrV x)
wranglePrimV (a, BoolV x) = (a, BoolV x)
wranglePrimV _ = error "unacceptable value type"

typecheckE :: Defs -> Symtab -> Expr vs ve -> Either Problem (Expr ReturnBehavior Ty)
typecheckE delta gamma (Lookup _ name) = flip Lookup name <$>
    maybeToEither ((gamma !? (snd name)) `orElse` (delta !? (snd name))) (Unbound name)

typecheckE _ _ (Use _ l@(_, IntegerV _)) = return $ Use TyInt $ wranglePrimV l
typecheckE _ _ (Use _ l@(_, StrV _)) = return $ Use TyStr $ wranglePrimV l
typecheckE _ _ (Use _ l@(_, BoolV _)) = return $ Use TyBool $ wranglePrimV l
typecheckE _ _ (Use _ _) = error "impossible AST"
typecheckE delta gamma (Add _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyStr, TyStr) -> Right (Add TyStr lhs' rhs')
    (TyInt, TyInt) -> Right (Add TyInt lhs' rhs')
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (Mult _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyInt, TyInt) -> Right (Mult TyInt lhs' rhs')
    (TyStr, TyInt) -> Right (Mult TyStr lhs' rhs')
    (TyInt, TyStr) -> Right (Mult TyStr lhs' rhs')
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (Div _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyInt, TyInt) -> Right (Div TyInt lhs' rhs')
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (Expn _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyInt, TyInt) -> Right (Expn TyInt lhs' rhs')
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (CmpLt _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyInt, TyInt) -> Right $ CmpLt TyBool lhs' rhs'
    (TyStr, TyStr) -> Right $ CmpLt TyBool lhs' rhs'
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (CmpEq _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyInt, TyInt) -> Right $ CmpEq TyBool lhs' rhs'
    (TyStr, TyStr) -> Right $ CmpEq TyBool lhs' rhs'
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (And _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyBool, TyBool) -> Right $ And TyBool  lhs' rhs'
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (Or _ lhs rhs) = do
  lhs' <- typecheckE delta gamma lhs
  rhs' <- typecheckE delta gamma rhs
  case (getVe lhs', getVe rhs') of
    (TyBool, TyBool) -> Right $ Or TyBool lhs' rhs'
    (lt, rt) -> Left $ BadBinOp lt rt
typecheckE delta gamma (Not _ x) = do
  xt <- typecheckE delta gamma x
  if getVe xt == TyBool then Right (Not TyBool xt) else Left (NegationOf (getVe xt))
typecheckE _ _ (Fn _ _ _) = Left ClosuresUnimplemented
typecheckE delta gamma (Call _ fn args) = do
  fn' <- typecheckE delta gamma fn
  args' <- mapM (typecheckE delta gamma) args
  let argsT = tyListToTy $ Prelude.map getVe args'
  case (getVe fn', argsT) of
    (FnArrow TyAny b, _) -> Right (Call b fn' args')
    (FnArrow a b, c) | a == c -> Right (Call b fn' args')
    _ -> Left BadCall
typecheckE delta gamma (MkTuple _ args) = do
  args' <- mapM (typecheckE delta gamma) args
  let ty' = tyListToTy $ Prelude.map getVe args'
  return $ MkTuple ty' args'
typecheckE delta gamma (TupleIdx _ e idx) = do
  e' <- typecheckE delta gamma e
  let ty = getVe e'
  case (ty, idx) of
    (p@(Prod _ _), n) -> return $ TupleIdx (getNthProd p n) e' idx
    (_, 0) -> return e'
    _ -> Left BadCall
  where
    getNthProd (Prod t _) 0 = t
    getNthProd t 0 = t
    getNthProd (Prod _ r) n = getNthProd r (n - 1)
    getNthProd _ _ = error "not how tuples work"

eitherRb :: ReturnBehavior -> ReturnBehavior -> Either Problem ReturnBehavior
eitherRb NoRet NoRet = Right NoRet
eitherRb NoRet (CertainRet t) = Right (Possibly t)
eitherRb NoRet (Possibly t) = Right (Possibly t)
eitherRb (Possibly t) NoRet = Right (Possibly t)
eitherRb (Possibly t) (Possibly v) | t == v = Right (Possibly t)
eitherRb (Possibly t) (Possibly v) = Left (CantReturnEither t v)
eitherRb (Possibly t) (CertainRet v) | t == v = Right (Possibly t)
eitherRb (Possibly t) (CertainRet v) = Left (CantReturnEither t v)
eitherRb (CertainRet t) NoRet = Right (Possibly t)
eitherRb (CertainRet t) (Possibly v) | t == v = Right (Possibly t)
eitherRb (CertainRet t) (Possibly v) = Left (CantReturnEither t v)
eitherRb (CertainRet t) (CertainRet v) | t == v = Right (CertainRet t)
eitherRb (CertainRet t) (CertainRet v) = Left (CantReturnEither t v)

seqRbs :: [ReturnBehavior] -> Either Problem ReturnBehavior
seqRbs = foldM seqRb2 NoRet

seqRb2 :: ReturnBehavior -> ReturnBehavior -> Either Problem ReturnBehavior
seqRb2 NoRet x = Right x
seqRb2 (CertainRet _) _ = Left UnreachableCode
seqRb2 (Possibly x) NoRet = Right (Possibly x)
seqRb2 (Possibly x) (CertainRet y) | x == y = Right (CertainRet y)
seqRb2 (Possibly x) (CertainRet y) = Left (CantReturnEither x y)
seqRb2 (Possibly x) (Possibly y) | x == y = Right (Possibly y)
seqRb2 (Possibly x) (Possibly y) = Left (CantReturnEither x y)
