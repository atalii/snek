{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}
-- ^We don't use GADTs, I just like the syntax.

module Snek.Ir (Ins (..), compile) where
import Data.Text (Text, append)
import Snek.Ast (TypedProgram, Statement (..), ReturnBehavior, Ty, Name, Expr (..), Literal)
import qualified Snek.Ast
import Control.Monad.State (StateT, evalStateT, MonadTrans (lift))
import qualified Data.Text as Text

type Loc = Int
type Label = Int
data Comparison = LThan | Equal | GThan

-- This is our... third Value type? (Counting the generic type's two
-- instantiations. It would be cool if they were all the same, but, since we
-- don't support higher order functions, Value is nothing.)
data Value where
    Int :: Integer -> Value
    Str :: Text -> Value
    Bool :: Bool -> Value
    Tuple :: [Value] -> Value

-- Almost identical to the IR as given in the assignment, but not quite:
-- + Loc 0 always stores the value 0,
-- + ...so we don't have BRZ.
--
-- + We do have extra string instructions.
--
-- + We don't have RET or LEAVE because functions are just part of the IR at a
--   higher level,
-- + ...which means that Call takes a "Text" argument for the function name.
data Ins where
    Set :: Loc -> Value -> Ins
    StoreLabel :: Loc -> Label -> Ins
    Move :: Loc -> Loc -> Ins
    AddInts :: Loc -> Loc -> Loc -> Ins
    ConcatStrs :: Loc -> Loc  -> Loc -> Ins
    Label :: Label -> Ins
    Branch :: Comparison -> Loc -> Loc -> Label -> Label -> Ins
    Jump :: Label -> Ins
    SetArg :: Int -> Loc -> Ins
    Call :: Text -> Ins
    SetRet :: Loc -> Ins
    GetRet :: Loc -> Ins

-- Poorly named, but this stores a labeled part of an executable.
data Symbol where
    Fn :: Text -> [Ins] -> Symbol
    V :: Text -> Value -> Symbol

deriving instance Show Value
deriving instance Show Comparison
deriving instance Show Ins
deriving instance Show Symbol

data CompilerState = CompilerState{}

emptyCompilerState :: CompilerState
emptyCompilerState = CompilerState{}

type CompilerM m a = StateT CompilerState m a

type ErrorMsg = Text

compile :: TypedProgram -> Either ErrorMsg [Symbol]
compile p = evalStateT (mapM compileTopLevel p) emptyCompilerState

compileTopLevel :: Statement ReturnBehavior Ty -> CompilerM (Either ErrorMsg) Symbol
compileTopLevel (Declare _ n _ e) = compDecl n e
compileTopLevel x = lift $ Left $ "Can't compile: " `append` (Text.show x)

compDecl :: Name -> Expr ReturnBehavior Ty -> CompilerM (Either ErrorMsg) Symbol
compDecl (_, name) (Use _ l) = lift $ V name <$> eatLiteral l
compDecl _ e = lift $ Left $ "Can't compile: " `append` (Text.show e)

eatLiteral :: Literal vs ve -> Either ErrorMsg Value
eatLiteral (_, Snek.Ast.IntegerV i) = return $ Int i
eatLiteral (_, Snek.Ast.StrV s) = return $ Str s
eatLiteral (_, Snek.Ast.BoolV b) = return $ Bool b -- Never added syntax for literal booleans, so this path is cold.
eatLiteral (_, Snek.Ast.Tuple a b cs) = Tuple <$> mapM (eatLiteral . asLiteral) ([a, b] ++ cs)
  where
    asLiteral value = (Snek.Ast.Loc {Snek.Ast.line = 0, Snek.Ast.column = 0}, value)
eatLiteral e = Left $ "Require a literal, got: " `append` (Text.show e)
