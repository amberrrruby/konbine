module HMUtils where

import HMTypes

import Data.HashMap.Strict (HashMap, elems)
import qualified Data.HashMap.Strict as HashMap
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Control.Monad.State (State)
import qualified Control.Monad.State as State


newtype Substitution = Substitution
  { mappings :: HashMap TypeVariable Monotype }
  deriving (Show, Eq)

newtype InferenceError = InferenceError String
  deriving (Show, Eq)

applySubstMonotype :: Substitution -> Monotype -> Monotype
applySubstMonotype (Substitution mappings) mt@(MTVar tv) =
  HashMap.findWithDefault mt tv mappings

applySubstMonotype subst@(Substitution mappings)
  (MTFnApp (TypeFunctionApplication tf mts)) =
  MTFnApp (TypeFunctionApplication tf (map (applySubstMonotype subst) mts))

-- don't think this really warrants making Monotype a Functor
--   or something

applySubstPolytype :: Substitution -> Polytype -> Polytype
applySubstPolytype subst (PTMono mt) =
  PTMono (applySubstMonotype subst mt)

applySubstPolytype subst (PTForall tv pt) =
  PTForall tv (applySubstPolytype subst pt)


applySubstContext  :: Substitution -> Context  -> Context
applySubstContext subst =
  HashMap.map (applySubstPolytype subst)

-- Here, it's "apply s1 first, then apply s2"
{-
 - Say subst1 has:
 -   {
 -     alpha |-> (Int -> beta)
 -     gamma |-> List Int
 -   }
 - and subst2 has:
 -   {
 -     beta |-> Bool
 -     zeta |-> (Int -> Int)
 -   }
 - "applied subst1. now subst2":
 -   {
 -     al...  ... ... -> beta) <== oh there's a
 -             |                   beta |-> Bool, we can
 -             V                   swap it into:
 -     alpha |-> (Int -> Bool)
 -     gamma |-> List Int
 -                                 << have to add whatever's
 -     zeta  |-> (Int -> Int)         not used yet in subst2
 -
 -   } <== resulting substitution that does the same as
 -        `subst2 . subst1`.
 - -}
--              |--- s1 ---|    |--- s2 ---|
composeSubst :: Substitution -> Substitution -> Substitution
composeSubst s1@(Substitution m1) s2@(Substitution m2) =
  Substitution $
    HashMap.union
      (HashMap.map (applySubstMonotype s2) m1)
      m2

type Inferred = State Int

-- TODO: the initial state is provided by _
newTypeVar :: Inferred TypeVariable
newTypeVar = do
  n <- State.get
  State.put (n + 1) -- increment state ("next handed number will be _")
  return (TypeVariable ("t" ++ show n)) -- and handover the number


-- Maps a type variable bound in a forall
--   to a new type variable NOT bound in a forall.
type InstantiationMapping = HashMap TypeVariable TypeVariable

-- gets less and less general
--  ==> restrict based on a given context
instantiateQuantified :: InstantiationMapping -> Polytype -> Inferred Monotype
instantiateQuantified instMap (PTMono mt) =
  case mt of
    MTVar tv
      -> pure $ MTVar (HashMap.findWithDefault tv tv instMap)
    MTFnApp (TypeFunctionApplication tf mts)
      -> MTFnApp . TypeFunctionApplication tf <$>
        mapM (instantiateQuantified instMap . PTMono) mts

-- slap a one-time, fresh, new, handed-out type variable
--   on the quantified `tv` here.
--
-- * here I slap a new type variable provided by newTypeVar
-- * newTypeVar returns a state monad
-- * hence this branch should return a monad instead, not a
--   pure function
-- * hence, vvvvvvvvv this function has to return `Inferred`.
instantiateQuantified instMap (PTForall tv pt) = do
  slappedTv <- newTypeVar
  instantiateQuantified
    (HashMap.insert tv slappedTv instMap)
    pt


-- gets more and more general
--  ==> sprinkle `forall`s based on a given context
--      sprinkle it on free type variables.
generaliseMonotype :: Context -> Monotype -> Polytype
generaliseMonotype context mt =
  let freeTypeVars = HashSet.toList $ HashSet.difference (freeTypeVarsMonotype mt) (freeTypeVarsContext context) -- NOT the other way round!
  in foldr PTForall (PTMono mt) freeTypeVars


freeTypeVarsMonotype :: Monotype -> HashSet TypeVariable

-- it all starts here
freeTypeVarsMonotype (MTVar tv) = HashSet.singleton tv

freeTypeVarsMonotype (MTFnApp (TypeFunctionApplication tf mts)) =
  HashSet.unions $ map freeTypeVarsMonotype mts

freeTypeVarsPolytype :: Polytype -> HashSet TypeVariable
freeTypeVarsPolytype (PTMono mt) = freeTypeVarsMonotype mt

-- `tv` is part of `forall`, can't be generalized
--   so if `tv` is in `pt`, remove it
freeTypeVarsPolytype (PTForall tv pt) =
  HashSet.delete tv $ freeTypeVarsPolytype pt

freeTypeVarsContext :: Context  -> HashSet TypeVariable
freeTypeVarsContext = HashSet.unions . map freeTypeVarsPolytype . elems
-- eta-reduced! might make more sense if expanded


unify :: Monotype -> Monotype -> Either InferenceError Substitution
unify = undefined
