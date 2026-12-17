{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Snek.Eval (eval) where

import Control.Applicative (liftA3)
import Control.Exception
import Control.Monad.State.Lazy
import Data.Map
import Data.Text
import Data.Text.IO
import Snek.Ast
import Snek.Util

data EvalExc = Unbound Name | UnknownBuiltin Text | BadTypes
  deriving (Show)

instance Exception EvalExc

eval :: Program -> IO ()
eval (Program stmts) = evalStateT (mapM_ run stmts) bltns >> return ()
  where
    bltns = fromList [("print", BuiltinV bPrint)]

    bPrint args = stringify args >>= liftIO . Data.Text.IO.putStrLn >> return NoneV
    stringify exprs = Data.Text.intercalate " " <$> mapM (Data.Text.show <.> getValue) exprs

set :: Name -> Value () () -> SnekIM ()
set name = modify . Data.Map.insert (Snek.Ast.get name)

mkFresh :: SnekIM Name
mkFresh = mkFresh' 0
  where
    mkFresh' :: Integer -> SnekIM Name
    mkFresh' x =
      gets (Data.Map.lookup $ Data.Text.show x) >>= \case
        Just _ -> mkFresh' (x + 1)
        Nothing -> return (Loc {column = 0, line = 0}, Data.Text.show x)

getv :: Name -> SnekIM (Maybe (Value () ()))
getv name = gets (Data.Map.lookup $ Snek.Ast.get name)

run :: Statement () () -> SnekIM (Value () ())
run (Assign _ name expr) = getValue expr >>= set name >> return NoneV
run (Pass _) = return NoneV
run (Cond _ c t f) =
  getValue c >>= \case
    BoolV True -> Prelude.last <$> mapM run t
    BoolV False -> Prelude.last <$> mapM run f
    IntegerV i | i /= 0 -> Prelude.last <$> mapM run t
    IntegerV _ -> Prelude.last <$> mapM run f
    _ -> liftIO $ throwIO $ BadTypes
run e@(WhileLoop _ cond t) =
  getValue cond >>= \case
    BoolV True -> Prelude.last <$> (mapM run $ t ++ [e])
    BoolV False -> return NoneV
    _ -> liftIO $ throwIO $ BadTypes
run (Return _ e) = getValue e
run (Invoke _ e) = getValue e >> return NoneV
run (Declare v n _ e) = run (Assign v n e)

getValue :: Expr () () -> StateT (EvalState () ()) IO (Value () ())
getValue (Use _ l) = return (Snek.Ast.get l)
getValue (Lookup _ name) = getv name >>= unwrapOr (Unbound name)
getValue (Add _ l r) = do
  l' <- getValue l
  r' <- getValue r
  addVs l' r'
getValue (Mult _ l r) = do
  l' <- getValue l
  r' <- getValue r
  multVs l' r'
getValue (Div _ l r) = do
  l' <- getValue l
  r' <- getValue r
  divVs l' r'
getValue (Expn _ l r) = do
  l' <- getValue l
  r' <- getValue r
  expnVs l' r'
getValue (CmpLt _ l r) = do
  l' <- getValue l
  r' <- getValue r
  ltVs l' r'
getValue (CmpEq _ l r) = do
  l' <- getValue l
  r' <- getValue r
  eqVs l' r'
getValue (And _ l r) = do
  l' <- getValue l
  r' <- getValue r
  andVs l' r'
getValue (Or _ l r) = do
  l' <- getValue l
  r' <- getValue r
  orVs l' r'
getValue (Not _ l) = do
  l' <- getValue l
  notV l'
getValue (Fn _ n f) = return $ FnV n f
getValue (Call _ f args) =
  getValue f >>= \case
    FnV n b -> case args of
      [arg] -> do
        argValue <- getValue arg
        fresh <- mkFresh
        set fresh argValue
        Prelude.last <$> (mapM run $ Prelude.map (substS n fresh) b)
      _ -> error "todo"
    BuiltinV r -> r args
    _ -> liftIO $ throwIO $ BadTypes
-- Handle degenerate cases where the tuple syntax is used to provide the unit type or (with one element) a sub-expression.
getValue (MkTuple _ []) = return $ NoneV
getValue (MkTuple _ [x]) = getValue x
getValue (MkTuple _ (a : b : rest)) = liftA3 Tuple (getValue a) (getValue b) (mapM getValue rest)
getValue _ = error "unimpl"

substS :: Name -> Name -> Statement vs ve -> Statement vs ve
substS m n (Assign v l f) | (Snek.Ast.get m) == (Snek.Ast.get l) = Assign v n $ substE m n f
substS m n (Assign v l f) = Assign v l $ substE m n f
substS _ _ (Pass v) = (Pass v)
substS n e (Cond v f g h) = Cond v (substE n e f) (Prelude.map (substS n e) g) (Prelude.map (substS n e) h)
substS n e (WhileLoop v f g) = WhileLoop v (substE n e f) (Prelude.map (substS n e) g)
substS m n (Return v f) = Return v $ substE m n f
substS m n (Invoke v f) = Invoke v $ substE m n f
substS m n (Declare v s _ e) = substS m n (Assign v s e)

substE :: Name -> Name -> Expr vs ve -> Expr vs ve
substE m n (Lookup v l) | (Snek.Ast.get m) == (Snek.Ast.get l) = Lookup v n
substE _ _ (Lookup v m) = Lookup v m
substE _ _ u@(Use _ _) = u
substE m n (Add v lhs rhs) = Add v (substE m n lhs) (substE m n rhs)
substE m n (Mult v lhs rhs) = Mult v (substE m n lhs) (substE m n rhs)
substE m n (Div v lhs rhs) = Div v (substE m n lhs) (substE m n rhs)
substE m n (Expn v lhs rhs) = Expn v (substE m n lhs) (substE m n rhs)
substE m n (CmpLt v lhs rhs) = CmpLt v (substE m n lhs) (substE m n rhs)
substE m n (CmpEq v lhs rhs) = CmpEq v (substE m n lhs) (substE m n rhs)
substE m n (And v lhs rhs) = And v (substE m n lhs) (substE m n rhs)
substE m n (Or v lhs rhs) = Or v (substE m n lhs) (substE m n rhs)
substE m n (Not v lhs) = Not v (substE m n lhs)
substE m n (Fn v l b) | (Snek.Ast.get m) /= (Snek.Ast.get l) = Fn v l (Prelude.map (substS m n) b)
substE _ _ (Fn v m b) = Fn v m b
substE m n (Call v f gs) = Call v (substE m n f) (Prelude.map (substE m n) gs)
substE m n (MkTuple v vs) = MkTuple v $ Prelude.map (substE m n) vs
substE _ _ _ = error "unimpl"

addVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
addVs (IntegerV lhs) (IntegerV rhs) = return $ IntegerV $ lhs + rhs
addVs (StrV lhs) (StrV rhs) = return $ StrV $ lhs <> rhs
addVs _ _ = liftIO $ throwIO $ BadTypes

multVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
multVs (IntegerV lhs) (IntegerV rhs) = return $ IntegerV $ lhs * rhs
multVs (StrV lhs) (IntegerV rhs) = return $ StrV $ mconcat $ Prelude.take (fromIntegral rhs) $ repeat lhs
multVs lhs@(IntegerV _) rhs@(StrV _) = multVs rhs lhs
multVs _ _ = liftIO $ throwIO $ BadTypes

divVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
divVs (IntegerV lhs) (IntegerV rhs) = return $ IntegerV $ lhs `div` rhs
divVs _ _ = liftIO $ throwIO $ BadTypes

expnVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
expnVs (IntegerV lhs) (IntegerV rhs) = return $ IntegerV $ lhs ^ rhs
expnVs _ _ = liftIO $ throwIO $ BadTypes

ltVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
ltVs (IntegerV lhs) (IntegerV rhs) = return $ BoolV $ lhs < rhs
ltVs _ _ = liftIO $ throwIO $ BadTypes

eqVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
eqVs (IntegerV lhs) (IntegerV rhs) = return $ BoolV $ lhs == rhs
eqVs (StrV lhs) (StrV rhs) = return $ BoolV $ lhs == rhs
eqVs (BoolV lhs) (BoolV rhs) = return $ BoolV $ lhs == rhs
eqVs _ _ = liftIO $ throwIO $ BadTypes

andVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
andVs (BoolV lhs) (BoolV rhs) = return $ BoolV $ lhs && rhs
andVs _ _ = liftIO $ throwIO $ BadTypes

orVs :: Value vs ve -> Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
orVs (BoolV lhs) (BoolV rhs) = return $ BoolV $ lhs || rhs
orVs _ _ = liftIO $ throwIO $ BadTypes

notV :: Value vs ve -> StateT (EvalState vs ve) IO (Value vs ve)
notV (BoolV l) = return $ BoolV $ not l
notV _ = liftIO $ throwIO $ BadTypes
