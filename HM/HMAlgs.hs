module HMAlgs where

import HMUtils
import HMTypes

import Control.Monad.Except
import Control.Monad.State
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap

{-
 - OK, I try to explain this to myself...
 -
 - Algorithm W.
 - "Tell me, what type is this expression, and what
 -   substitution do I apply to get that?"
 -
 - * x is a type variable
 - * e1 e2 are expressions
 - * tau1, tau2 are types
 -
 - i. algW c x:
 -    > S   = [] (no need substitutions)
 -    > tau = c[x] (throws if no type mapping)
 -    NOTE: I forgot...
 -      if c[x] is a monotype, we're fine
 -      if c[x] is a quantified, we have to instantiate it!
 -
 - ii. algW c (e1 e2):
 -       e1 must be a function!
 -
 -       set the *RESULTING type* to be alpha.
 -         => e1 is of type: tau2 -> alpha!
 -         (tau2 is the type of e2, tau1 similarly.)
 -
 -       first we do algW on e1.
 -
 -     > S1, tau1 = algW c e1
 -
 -       apply the inferred S1 onto whatever we know.
 -
 -     > newContext = applySubstContext S1 c
 -     > S2, tau2 = algW newContext e2
 -     > newTau1 = applySubstMonotype S2 tau1
 -
 -       then from what we know, newTau1 must match
 -         tau2 -> alpha!
 -
 -     > S3 = unify newTau1 (tau2 -> alpha)
 -
 -       so: S1 is the information we got from the function,
 -         S2 is what we got from the argument,
 -         and S3 is what we got from the fact that
 -         e2 is applied to e1 and that e1 is a function.
 -       in order the final substitution would be applied
 -         this way (I use `o` for composition; something
 -         that's "A o B" does the same as "apply B then A")
 -
 -     > return (S3 o S2 o S1, applySubstMonotype S3 alpha)
 -
 -
 - iii. algW c (\x -> e):
 -        all references to x should always mean the
 -          function argument! and hence whatever type that
 -          x has, all references of x in e should also have
 -          the same type!
 -        so we say:
 -
 -      > type of x := newTypeVar called alpha
 -      > newC = extendContext c (`x` -> alpha)
 -      (Edit: Oops, forgot to update alpha. Here I corrected)
 -      > s1, t1 = algW newC e
 -
 -        then resolve alpha.
 -
 -      > resolvedAlpha = applySubstMonotype s1 alpha
 -      > return (
 -          s1,
 -          TypeFunctionApplication `resolvedAlpha -> t1`
 -        )
 -
 -
 - iv. algW c (let x = e1 in e2):
 -       note that here, x can be polymorphic!
 -       meaning x can take on a type with `forall`.
 -       a lambda can't!
 -       anyways, first we could infer the type of e1:
 -
 -     > S1, tau1 = algW c e1
 -     > newC = applySubstContext S1 c
 -     > newTau1 = applySubstMonotype S1 tau1
 -       ("update with information obtained from inferring
 -         the type of e1")
 -
 -       and we throw the new context along with e2 into alg
 -         W right? not so fast! x can take on a type with
 -         `forall`!
 -       which means we have to generalize tau1 - add
 -         `forall`s to free type variables.
 -
 -     > genTau1 = generaliseMonotype newC newTau1
 -     > newCWithGen = extendContext newC (`x` -> genTau1)
 -     > S2, tau2 = algW newCWithGen e2
 -     > return S2 o S1, tau2
 -
 - -}

algW :: Context -> Expression -> Inferred (Substitution, Monotype)
algW (Context context) (VariableExpression x@(Variable xName)) =
  case HashMap.lookup x context of
    Nothing ->
      throwError $ InferenceError ("Variable unbound: " ++ xName)
    Just pt -> do
      mt <- instantiateQuantified HashMap.empty pt
      pure (Substitution HashMap.empty, mt)


algW context (ApplicationExpression e1 e2) = do
  (s1, tau1) <- algW context e1
  let newContext = applySubstContext s1 context
  (s2, tau2) <- algW newContext e2
  let newTau1 = applySubstMonotype s2 tau1
  alpha <- newTypeVar
  let mtAlpha = MTVar alpha
  s3 <- either throwError pure $
          unify newTau1
            (MTFnApp
              (TypeFunctionApplication
                TFArrow [tau2, mtAlpha]))

  let finalS = composeSubst (composeSubst s1 s2) s3
  let finalType = applySubstMonotype s3 mtAlpha
  pure (finalS, finalType)


algW context (AbstractionExpression x@(Variable xName) e) = do
  tvForX <- newTypeVarWithName xName
  let newC = extendContext context x (PTMono $ MTVar tvForX)
  (s1, t1) <- algW newC e
  let mtForX = MTVar tvForX
  let resolvedAlpha = applySubstMonotype s1 mtForX
  pure $ (s1, MTFnApp
    (TypeFunctionApplication TFArrow [resolvedAlpha, t1]))

algW context (LetExpression x e1 e2) = do
  (s1, tau1) <- algW context e1
  let newC = applySubstContext s1 context
  let newTau1 = applySubstMonotype s1 tau1
  let genTau1 = generaliseMonotype newC newTau1
  let newCWithGen = extendContext newC x genTau1
  (s2, tau2) <- algW newCWithGen e2
  pure $ (composeSubst s1 s2, tau2)

algW _ (IntegerExpression _) =
  pure $ (Substitution HashMap.empty,
    MTFnApp (TypeFunctionApplication TFInt []))

algW _ (BooleanExpression _) =
  pure $ (Substitution HashMap.empty,
    MTFnApp (TypeFunctionApplication TFBool []))


{-
 -
 - Algorithm M now.
 - The signature is different here - algorithm M is more like
 -   a "checking algorithm" more than a "deducing algorithm"
 -   compared to W.
 -
 - "Tell me, if this expression is this type under this
 -   context, is there a substitution I apply to get that?
 -   (If there is, what's the substitution?)"
 -
 - Similarly:
 - * x is a type variable
 - * e1 e2 are expressions
 - * tau1, tau2 are types
 -
 - i. algM c x mt:
 -      first look up the type of x in c, and throw if no
 -        type mapping exists
 -
 -    > tau = c[x]
 -
 -      don't forget!
 -      instantiate tau if tau is a quantified polytype.
 -
 -    > instTau = instantiateQuantified [] tau
 -
 -      then we try to unify mt with instTau - that will tell
 -        us if there's a substitution
 -
 -    > return unify mt instTau
 -
 - ii. algM c (e1 e2) mt:
 -       e1 must be a function here!
 -       so we set the type of e1 to be tau1 -> mt for some
 -         tau1, then recurse on e1 with that type.
 -
 -     > tau2 = newTypeVar
 -     > s1 = algM c e1 `tau2 -> mt`
 -     > newC = applySubstContext s1 c
 -     > newTau2 = applySubstMonotype s1 tau2
 -
 -       note that tau2 is the type of e2!
 -       then we simply infer the type for newTau2.
 -
 -     > s2 = algM newC e2 newTau2
 -     > return s2 o s1
 -
 - iii. algM c (\x -> e) mt:
 -        say \x -> e has type tau1 -> tau2
 -        then mt must be something like expTau1 -> expTau2
 -        we check if the two match - unify them.
 -
 -      > tau1 = newTypeVar
 -      > tau2 = newTypeVar
 -      > s1 = unify mt `tau1 -> tau2`
 -
 -        update the type variables and context!
 -
 -      > newTau1 = applySubstMonotype s1 tau1
 -      > newTau2 = applySubstMonotype s1 tau2
 -      > newC = applySubstContext s1 context
 -      > contextWithX = extendContext c (`x` -> newTau1)
 -
 -        then use the new context and apply alg M on e.
 -
 -      > s2 = algM contextWithX e newTau2
 -      > return s2 o s1
 -
 - iv. algM c (let x = e1 in e2) mt:
 -       first thing we infer the type for e1 first.
 -       note that it's e2 that is expected to take the
 -         type of mt!
 -
 -     > tau1 = newTypeVar
 -     > s1 = algM c e1 tau1
 -     > newC = applySubstContext s1 c
 -     > newTau1 = applySubstMonotype s1 tau1
 -
 -       and remember to generalize!
 -
 -     > genTau1 = generaliseMonotype newC newTau1
 -
 -       map x to this type, and simply recurse alg M on e2.
 -
 -     > newCWithGen = extendContext newC (`x` -> genTau1)
 -     > return algM newCWithGen e2 mt
 -
 - -}

algM :: Context -> Expression -> Monotype -> Inferred Substitution

algM (Context context) (VariableExpression x@(Variable xName)) mt =
  case HashMap.lookup x context of
    Nothing ->
      throwError $ InferenceError ("Variable unbound: " ++ xName)
    Just pt -> do
      instTau <- instantiateQuantified HashMap.empty pt
      either throwError pure $ unify mt instTau

algM context (ApplicationExpression e1 e2) mt = do
  tau2 <- newTypeVar
  let mtTau2 = MTVar tau2

  let expectedTau1 = MTFnApp (TypeFunctionApplication TFArrow [mtTau2, mt])

  s1 <- algM context e1 expectedTau1

  let newC = applySubstContext s1 context
  let newTau2 = applySubstMonotype s1 (MTVar tau2)

  s2 <- algM newC e2 newTau2
  pure $ composeSubst s1 s2

algM context (AbstractionExpression x e) mt = do
  tau1 <- newTypeVar
  tau2 <- newTypeVar
  let mtTau1 = MTVar tau1
  let mtTau2 = MTVar tau2

  s1 <- either throwError pure $
    unify mt
      (MTFnApp
        (TypeFunctionApplication TFArrow [mtTau1, mtTau2]))

  let newTau1 = applySubstMonotype s1 mtTau1
  let newTau2 = applySubstMonotype s1 mtTau2
  let newC = applySubstContext s1 context
  let contextWithX = extendContext newC x (PTMono newTau1)

  s2 <- algM contextWithX e newTau2
  pure $ composeSubst s1 s2

algM context (LetExpression x e1 e2) mt = do
  tau1 <- newTypeVar
  let mtTau1 = MTVar tau1
  s1 <- algM context e1 mtTau1

  let newC = applySubstContext s1 context
  let newTau1 = applySubstMonotype s1 mtTau1
  let genTau1 = generaliseMonotype newC newTau1

  let newCWithGen = extendContext newC x genTau1

  algM newCWithGen e2 mt

algM _ (IntegerExpression _) mt =
  case mt of
    MTVar tv ->
      (pure . Substitution) $
        HashMap.singleton tv (MTFnApp (TypeFunctionApplication TFInt []))
    MTFnApp (TypeFunctionApplication TFInt []) ->
      pure $ Substitution HashMap.empty
    otherwise ->
      throwError $
        InferenceError ("Expected type " ++ show mt
                        ++ ", got type Int")

algM _ (BooleanExpression _) mt =
  case mt of
    MTVar tv ->
      (pure . Substitution) $
        HashMap.singleton tv (MTFnApp (TypeFunctionApplication TFBool []))
    MTFnApp (TypeFunctionApplication TFBool []) ->
      pure $ Substitution HashMap.empty
    otherwise ->
      throwError $
        InferenceError ("Expected type " ++ show mt
                        ++ ", got type Bool")


data AlgTag = AlgW | AlgM


runInference :: AlgTag -> Context -> Expression -> Either InferenceError (Substitution, Monotype)
runInference AlgW context expression =
  evalState (runExceptT (algW context expression)) 0

runInference AlgM context expression =
  evalState (runExceptT action) 0
  where
    action = do
      topAlpha <- newTypeVarWithName "topAlpha"
      let mtTopAlpha = MTVar topAlpha

      subst <- algM context expression mtTopAlpha

      let expectedType = applySubstMonotype subst mtTopAlpha
      pure (subst, expectedType)
