module HMUtils where

import HMTypes

import Data.HashMap.Strict (HashMap, elems)
import qualified Data.HashMap.Strict as HashMap
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Control.Monad.Except
import Control.Monad.State (State)
import qualified Control.Monad.State as State


newtype Substitution = Substitution
  { mappings :: HashMap TypeVariable Monotype }
  deriving (Show, Eq)

newtype InferenceError = InferenceError String
  deriving (Show, Eq)


{-
 - My take on addressing capture avoidance:
 -   simply tag quantified variables, and apply the same
 -   tag across the same level.
 -
 - This would require sticking a tag to a type variable -
 -   where should I include that?
 -
 - Actually now that I think again, simply assigning a
 -   numeric id to each type variable is simply fine.
 -   No worries here, only one small call site needs
 -   refactoring, everything is well encapsulated.
 -   Three cheers for good software engineering practices
 -
 - tagQuantifiedVars :: Polytype -> Polytype
 -
 - Don't think I need something like this.
 -
 - Whoever created the actual Polytypes would register
 -   IDs onto type variables, the numbers coming from
 -   something like a global counter ensuring uniqueness.
 -
 - -}


applySubstMonotype :: Substitution -> Monotype -> Monotype
applySubstPolytype :: Substitution -> Polytype -> Polytype
applySubstContext  :: Substitution -> Context  -> Context

applySubstMonotype (Substitution mappings) mt@(MTVar tv) =
  HashMap.findWithDefault mt tv mappings

applySubstMonotype subst@(Substitution mappings)
  (MTFnApp (TypeFunctionApplication tf mts)) =
  MTFnApp (TypeFunctionApplication tf (map (applySubstMonotype subst) mts))


applySubstPolytype subst (PTMono mt) =
  PTMono (applySubstMonotype subst mt)

applySubstPolytype subst (PTForall tv pt) =
  PTForall tv (applySubstPolytype subst pt)


applySubstContext subst (Context context) =
  Context (HashMap.map (applySubstPolytype subst) context)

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
--                 first:          then:
composeSubst :: Substitution -> Substitution -> Substitution
composeSubst s1@(Substitution m1) s2@(Substitution m2) =
  Substitution $
    HashMap.union
      (HashMap.map (applySubstMonotype s2) m1)
      m2

type Inferred = ExceptT InferenceError (State Int) -- Thank you ChatGPT...?

-- TODO: the initial state is provided by _
newTypeVar :: Inferred TypeVariable
newTypeVar = do
  n <- State.get
  State.put (n + 1) -- increment state ("next handed number will be _")
  return (TypeVariable n ("t" ++ show n)) -- and handover the number

newTypeVarWithName :: String -> Inferred TypeVariable
newTypeVarWithName name = do
  n <- State.get
  State.put (n + 1)
  return (TypeVariable n name)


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
  slappedTv <- newTypeVarWithName (typeVariableName tv)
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
freeTypeVarsContext (Context context) =
  (HashSet.unions . map freeTypeVarsPolytype . HashMap.elems) context
-- eta-reduced! might read better if expanded

{-
 -
 - Robinson's unification algorithm.
 - https://steshaw.org/hm/hindley-milner.pdf, page 9.
 -
 - * t, t', si, s'i are monotypes. Can't be polytypes, because
 -   they're already dealt with upstream (instantiation etc.)
 - * x, y are type variables, NOT types themselves.
 - * a is called a "constant" in the paper - couldn't comprehend quite yet
 - * f are type functions, like List, Maybe, even Int (zero arity)!
 - * In the paper, x/y means x |-> y, x replaces y. Not set difference...
 -
 -
 - i.   If t = x and t' = y
 -      Then U = [x/y]
 -
 - For example: t = alpha, t' = beta
 - ii.  If t = x and t' = f(si for i in 1..n)
 -               and x does not occur in t'
 -      Then U = [t'/x]
 -      Similarly if vice versa (aka t = f(...), t' = x)
 -
 - For example: t = alpha, t' = List Int
 -
 - iii. if t = a and t' = a
 -      Then U = []
 -
 - For example: t = Int, t' = Int
 -
 - iv.  If t = f(si for i in 1..n) and t' = f(s'i for i in 1..n)
 -      Then U = (unify f(U1si for i in 2..n) f(U1s'i for i in 2..n))
 -        `compose` U1
 -        where U1 = unify s1 s'1.
 -
 - For example: t = Maybe alpha, t' = Maybe Int
 -   The point here: the two fs are the same!
 -
 - v.   If otherwise:
 -        No satisfying U, fail (or infini-type, fail here.)
 -
 - For example: t = Int, t' = Bool
 - -}

typeVariableOccursInMonotype ::
  TypeVariable -> Monotype -> Bool

typeVariableOccursInMonotype tv1 (MTVar tv2) = tv1 == tv2

typeVariableOccursInMonotype tv
  (MTFnApp (TypeFunctionApplication _ mts)) =
    any (typeVariableOccursInMonotype tv) mts


unify :: Monotype -> Monotype -> Either InferenceError Substitution
unify t t' =
  case (t, t') of
    (x@(MTVar tv1), y@(MTVar tv2))
      | x == y    -> Right (Substitution HashMap.empty) -- case (iii)
      | otherwise -> Right (Substitution (HashMap.singleton tv1 y)) -- case (i)

    (MTVar tv, MTFnApp tfa) ->
      if typeVariableOccursInMonotype tv t'
      then Left (InferenceError ("Failed occurs check:\n"
                                ++ "type variable: "
                                ++ pprintMonotype t
                                ++ "\nand type function: "
                                ++ pprintMonotype t'))
      else Right (Substitution (HashMap.singleton tv t'))
        -- case (ii)

    (MTFnApp tfa, MTVar tv) -> unify t' t

    (MTFnApp tfa1@(TypeFunctionApplication tf1 mts1), MTFnApp tfa2@(TypeFunctionApplication tf2 mts2))
      | tf1 /= tf2 -> Left
        (InferenceError ("Type functions don't match: \n"
                        ++ show tf1
                        ++ "\nand: "
                        ++ show tf2))
      | length mts1 /= length mts2
        -> Left (InferenceError ("Arities don't match: \n"
                                ++ show tfa1
                                ++ "\nand: "
                                ++ show tfa2))
      | length mts1 == 0 -> Right (Substitution HashMap.empty)
        -- the two lengths are equal here, enforced above!

      | otherwise ->
        let (s1 : r1)  = mts1 in
        let (s2 : r2) = mts2 in
        case unify s1 s2 of
          err@(Left _) -> err
          Right u1     ->
            case unify
              (MTFnApp (TypeFunctionApplication tf1 rest1))
              (MTFnApp (TypeFunctionApplication tf2 rest2)) of
                err'@(Left _) -> err'
                Right uRest   -> Right (composeSubst u1 uRest)
            where
              rest1 = map (applySubstMonotype u1) r1
              rest2 = map (applySubstMonotype u1) r2

