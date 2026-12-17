module HMParser where

import Konbine
import HMTypes

import Control.Applicative
import Data.Char (isLower)


banLetAndIn :: Parser String -> Parser String
banLetAndIn = withReservedStrings ["let", "in"]


-- NOTE: simply only chars, so [a-z]+
consumeIdentifier :: Parser String
consumeIdentifier =
  banLetAndIn
  $ withContextOf "identifier"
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
  withContextOf "the `in ` keyword"
  $ fmap (const ()) (consumeString "in ")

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
      *> consumeOptionalWhitespace
      *> consumeIdentifier)
    <*> (consumeOptionalWhitespace
      *> consumeArrow
      *> consumeOptionalWhitespace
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
      *> consumeOptionalWhitespace
      *> consumeIdentifier)
    <*> (consumeOptionalWhitespace
      *> consumeEquals
      *> consumeOptionalWhitespace
      *> parseExpression)
    <*> (consumeEnforcedWhitespace -- Careful! I'll see if this works out.
      *> consumeTheSpacedInKeyword
      *> consumeOptionalWhitespace
      *> parseExpression)
  where
    collect :: String -> Expression -> Expression
      -> Expression
    collect ident e1 e2 =
      LetExpression (Variable ident) e1 e2


-- e1 e2 e3 ... e_n
collectToApplicationExpression :: [Expression] -> Expression
collectToApplicationExpression exprs
  | null exprs       = error "[collectToApplicationExpression] Got empty argument `exprs`"
  | length exprs == 1 = exprs !! 0
  | otherwise =
    ApplicationExpression
      (collectToApplicationExpression $ init exprs)
      (last exprs)


theParser :: Parser Expression
theParser =
  consumeOptionalWhitespace *>
  parseExpression
  <* consumeOptionalWhitespace <* expectEndOfInput
