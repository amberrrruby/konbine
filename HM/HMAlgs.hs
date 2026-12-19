module HMAlgs where

import HMUtils
import HMTypes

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
 -      > return algW newC e
 -
 - iv. algW c (let x = e1 in e2):
 -       note that here, x can be polymorphic!
 -       meaning x can take on a type with `forall`.
 -       a lambda can't!
 -       anyways, first we could infer the type of e1:
 -
 -     > S1, tau1 = algW c e1
 -     > newC = applySubstContext S1 c
 -     > newTau1 = applySubstMonotype tau1 c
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

algW :: Context -> Expression -> (Substitution, Monotype)
algW context (VariableExpression x) = undefined

algW context (ApplicationExpression e1 e2) = undefined

algW context (AbstractionExpression x e1) = undefined

algW context (LetExpression x e1 e2) = undefined


