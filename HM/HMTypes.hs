module HMTypes where

import Data.Map (Map)
import qualified Data.Map as Map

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

data Expression
  = VariableExpression { varName :: Variable }
  | ApplicationExpression { applFn :: Expression, applArg :: Expression }
  | AbstractionExpression { absParam :: Variable, absBody :: Expression }
  | LetExpression { letVar :: Variable, letValue :: Expression, letBody :: Expression }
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


newtype TypeVariable = TypeVariable String
  deriving (Show, Eq, Ord)

data TypeFunction = TFArrow | TFBool | TFList | TFInt
  deriving (Show, Eq, Ord)

data TypeFunctionApplication
  = TypeFunctionApplication TypeFunction [Monotype]
  deriving (Show, Eq)

data TypeQuantifier
  = TypeQuantifier TypeVariable Polytype
  deriving (Show, Eq)

data Monotype
  = MTVar TypeVariable
  | MTFn TypeFunctionApplication
  deriving (Show, Eq)

data Polytype
  = PTMono Monotype
  | PTQuant TypeQuantifier
  deriving (Show, Eq)


type Context = Map Variable Polytype
