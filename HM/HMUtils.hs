module HMUtils where

import HMTypes

import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet


newtype Substitution = Substitution
  { mappings :: HashMap TypeVariable Monotype }
  deriving (Show, Eq)

newtype InferenceError = InferenceError String
  deriving (Show, Eq)

applySubstMonotype :: Substitution -> Monotype -> Monotype
applySubstPolytype :: Substitution -> Polytype -> Polytype
applySubstContext  :: Substitution -> Context  -> Context

composeSubst :: Substitution -> Substitution -> Substitution

newTypeVar :: TypeVariable

instantiateQuantified :: Polytype -> Monotype

generaliseMonotype :: Context -> Monotype -> Polytype

freeTypeVarsMonotype :: Monotype -> HashSet TypeVariable
freeTypeVarsPolytype :: Polytype -> HashSet TypeVariable
freeTypeVarsContext  :: Context  -> HashSet TypeVariable

unify :: Monotype -> Monotype -> Either InferenceError Substitution
