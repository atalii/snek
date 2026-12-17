{-# LANGUAGE ExistentialQuantification #-}

module Snek.Ast (Loc (..), get, tag, Program (..), Ty (..), tyListToTy, Block, Name, Literal, Args, Statement (..), Expr (..), Value (..), SnekIM, EvalState, ReturnBehavior (..), TypedProgram, getVe, getVs) where

import Control.Monad.State.Lazy (StateT)
import Data.List (intercalate)
import Data.Map
import Data.Text (Text, unpack)

type EvalState vs ve = Map Text (Value vs ve)

type SnekIM a = StateT (EvalState () ()) IO a

data Value vs ve
  = IntegerV Integer
  | StrV Text
  | BoolV Bool
  -- Existential quantification here since evaluation should never care about
  -- data associated with the AST; just the AST itself.
  | FnV Name (Block vs ve)
  | BuiltinV ([Expr vs ve] -> SnekIM (Value vs ve))
  | NoneV
  | Tuple (Value vs ve) (Value vs ve) [Value vs ve] -- Tuples must contain at least two elements.

instance Show (Value vs ve) where
  show (IntegerV i) = show i
  show (StrV t) = unpack t
  show (BoolV b) = show b
  show (FnV a _) = "fn " ++ show a
  show NoneV = "None"
  show (BuiltinV _) = "⟨builtin⟩"
  show (Tuple a b rest) = intercalate ", " $ fmap show ([a, b] ++ rest)

data Loc = Loc {line :: Integer, column :: Integer}
  deriving (Show)

type LocTagged a = (Loc, a)

get :: LocTagged a -> a
get = snd

tag :: LocTagged a -> Loc
tag = fst

data Program = Program (Block () ())
  deriving (Show)

type TypedProgram = Block ReturnBehavior Ty

type Block vs ve = [Statement vs ve]

type Name = LocTagged Text

-- TODO: use a more precise type; we can't have a literal function, for instance
type Literal vs ve = LocTagged (Value vs ve)

type Args vs ve = [Expr vs ve]

data Ty = TyInt | TyStr | TyUnit | TyBool | Prod Ty Ty | FnArrow Ty Ty | TyAny
  deriving (Show, Eq)

data ReturnBehavior = NoRet | CertainRet Ty | Possibly Ty
  deriving (Show)

tyListToTy :: [Ty] -> Ty
tyListToTy [] = TyUnit
tyListToTy [t] = t
tyListToTy (t : ts) = Prod t (tyListToTy ts)

data Statement vs ve
  = Assign vs Name (Expr vs ve)
  | Declare vs Name Ty (Expr vs ve) -- TODO: remove Ty parameter!
  | Pass vs
  | Cond vs (Expr vs ve) (Block vs ve) (Block vs ve)
  | WhileLoop vs (Expr vs ve) (Block vs ve)
  | Return vs (Expr vs ve)
  | Invoke vs (Expr vs ve)
  deriving (Show)

data Expr vs ve
  = Lookup ve Name
  | Use ve (Literal vs ve)
  | Add ve (Expr vs ve) (Expr vs ve)
  | Mult ve (Expr vs ve) (Expr vs ve)
  | Div ve (Expr vs ve) (Expr vs ve)
  | Expn ve (Expr vs ve) (Expr vs ve)
  | CmpLt ve (Expr vs ve) (Expr vs ve)
  | CmpEq ve (Expr vs ve) (Expr vs ve)
  | And ve (Expr vs ve) (Expr vs ve)
  | Or ve (Expr vs ve) (Expr vs ve)
  | Not ve (Expr vs ve)
  | Fn ve Name (Block vs ve)
  | Call ve (Expr vs ve) (Args vs ve)
  | MkTuple ve (Args vs ve)
  | TupleIdx ve (Expr vs ve) Integer
  deriving (Show)

getVe :: Expr vs ve -> ve
getVe (Lookup ve _) = ve
getVe (Use ve _) = ve
getVe (Add ve _ _) = ve
getVe (Mult ve _ _) = ve
getVe (Div ve _ _) = ve
getVe (Expn ve _ _) = ve
getVe (CmpLt ve _ _) = ve
getVe (CmpEq ve _ _) = ve
getVe (And ve _ _) = ve
getVe (Or ve _ _) = ve
getVe (Not ve _) = ve
getVe (Fn ve _ _) = ve
getVe (Call ve _ _) = ve
getVe (MkTuple ve _) = ve
getVe (TupleIdx ve _ _) = ve

getVs :: Statement vs ve -> vs
getVs (Assign vs _ _) = vs
getVs (Declare vs _ _ _) = vs
getVs (Pass vs) = vs
getVs (Cond vs _ _ _) = vs
getVs (WhileLoop vs _ _) = vs
getVs (Return vs _) = vs
getVs (Invoke vs _) = vs
