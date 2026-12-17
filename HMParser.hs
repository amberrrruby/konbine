module HMParser where

import Konbine
import HMTypes

import Control.Applicative
import Data.Char (isLower)


-- NOTE: simply only chars, so [a-z]+
consumeIdentifier :: Parser String
consumeIdentifier =
  withContextOf "identifier"
  $ consumeOneOrMoreCharsWhile isLower

-- \x->e
-- no enforced spacing here
consumeBackslash :: Parser ()
consumeBackslash =
  withContextOf "`\\`"
  $ fmap (const ()) (consumeChar '\\')

consumeArrow :: Parser ()
consumeArrow =
  withContextOf "`->`"
  $ fmap (const ()) (consumeString "->")

-- let x=e1 in e2
-- ^^^^ ^  ^^^^
--     ^ ^^    ^^
--     ^ ^^    ^^
consumeSpacedLetKeyword :: Parser ()
consumeSpacedLetKeyword =
  withContextOf "`let ` keyword"
  $ fmap (const ()) (consumeString "let ")

consumeTheSpacedInKeyword :: Parser ()
consumeTheSpacedInKeyword =
  withContextOf "the ` in ` keyword"
  $ fmap (const ()) (consumeString " in ")

consumeEquals :: Parser ()
consumeEquals =
  withContextOf "`=`"
  $ fmap (const ()) (consumeChar '=')


consumeLParen :: Parser ()
consumeLParen =
  withContextOf "`(`"
  $ fmap (const ()) (consumeChar '(')

consumeRParen :: Parser ()
consumeRParen =
  withContextOf "`)`"
  $ fmap (const ()) (consumeChar ')')


---------------
-- Above are basically useful aliases.
-- They start with `consume` to show that they're more
-- or less primitives from Konbine.
--
-- Language-dependent parsers start with `parse` to show
-- that they're derived from the primitives and yield
-- something that's specialized.
---------------


parseExpression :: Parser Expression
parseExpression =
  parseVariableExpression
  <|> parseAbstractionExpression
  <|> parseLetExpression
  -- NOT: <|> parseApplicationExpression
  -- Left recursion would send this down an infinite loop!


-- x
parseVariableExpression :: Parser Expression
parseVariableExpression =
  fmap (\str -> VariableExpression (Variable str)) consumeIdentifier


-- \x -> e
parseAbstractionExpression :: Parser Expression
parseAbstractionExpression =
  collect <$>
    (consumeBackslash
      *> consumeIdentifier)
    <*> (consumeArrow
      *> parseExpression)
  where
    collect :: String -> Expression -> Expression
    collect ident expr =
      AbstractionExpression (Variable ident) expr


-- let x=e1 in e2
parseLetExpression :: Parser Expression
parseLetExpression =
  collect <$>
    (consumeSpacedLetKeyword
      *> consumeIdentifier)
    <*> (consumeEquals
      *> parseExpression)
    <*> (consumeTheSpacedInKeyword
      *> parseExpression)
  where
    collect :: String -> Expression -> Expression
      -> Expression
    collect ident e1 e2 =
      LetExpression (Variable ident) e1 e2


-- e1 e2 e3 ... e_n
collectToApplicationExpression :: [Expression] -> Expression
collectToApplicationExpression exprs
  | null exprs       = error "[collectToFunctionApplication] Got empty argument `exprs`"
  | length exprs == 1 = exprs !! 0
  | otherwise =
    ApplicationExpression
      (collectToApplicationExpression $ init exprs)
      (last exprs)



