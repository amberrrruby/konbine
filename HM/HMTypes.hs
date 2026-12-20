module HMTypes where

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Hashable (Hashable, hashWithSalt)
import Data.List (intercalate)

{-
 -
 - e ::= x
 -     | e1 e2
 -     | \x -> e
 -     | let x = e1 in e2
 -
 -}

newtype Variable = Variable String
  deriving (Show, Eq)

instance Hashable Variable where
  hashWithSalt salt (Variable s) = hashWithSalt salt s

data Expression
  = VariableExpression { var :: Variable }
  | ApplicationExpression { applFn :: Expression, applArg :: Expression }
  | AbstractionExpression { absParam :: Variable, absBody :: Expression }
  | LetExpression { letVar :: Variable, letValue :: Expression, letBody :: Expression }
  | IntegerExpression { num :: Integer }
  | BooleanExpression { bool :: Bool }
  deriving (Show, Eq)

{-
 - Types:
 -
 - * Monotypes
 - mu ::= a
 -      | C mu_0 ... mu_n
 -
 - * Polytypes
 - sigma ::= mu
 -         | forall a. sigma
 -
 - -}


data TypeVariable = TypeVariable
  { typeVariableId   :: Int
  , typeVariableName :: String
  }
  deriving (Show)

instance Eq TypeVariable where
  TypeVariable tvId1 _ == TypeVariable tvId2 _
    = tvId1 == tvId2

instance Hashable TypeVariable where
  hashWithSalt salt (TypeVariable tvId _) = hashWithSalt salt tvId
  -- Uniqueness according to ID is guaranteed by newTypeVar
  --   and caller calls that to instantiate new type variables

data TypeFunction = TFArrow | TFBool | TFList | TFInt
  deriving (Show, Eq, Ord)

data TypeFunctionApplication
  = TypeFunctionApplication TypeFunction [Monotype]
  deriving (Show, Eq)

data Monotype
  = MTVar TypeVariable
  | MTFnApp TypeFunctionApplication
  deriving (Show, Eq)

data Polytype
  = PTMono Monotype
  | PTForall TypeVariable Polytype
  deriving (Show, Eq)


pprintMonotype :: Monotype -> String
pprintPolytype :: Polytype -> String
pprintMonotype (MTVar tv) = typeVariableName tv
pprintMonotype
  (MTFnApp (TypeFunctionApplication TFArrow mts)) =
    "(" ++ (intercalate " -> " $ map pprintMonotype mts) ++ ")"

pprintMonotype
  (MTFnApp (TypeFunctionApplication TFList [mt])) =
    "[ " ++ pprintMonotype mt ++ " ]"

pprintMonotype
  (MTFnApp (TypeFunctionApplication TFInt [])) = "Int"

pprintMonotype
  (MTFnApp (TypeFunctionApplication TFBool [])) = "Bool"

pprintPolytype (PTMono mt) = pprintMonotype mt
pprintPolytype (PTForall (TypeVariable _ tvName) pt) =
  "forall " ++ tvName ++ ". " ++ pprintPolytype pt


newtype Context = Context (HashMap Variable Polytype)
  deriving (Show)

extendContext :: Context -> Variable -> Polytype -> Context
extendContext (Context context) var pt =
  Context (HashMap.insert var pt context)
