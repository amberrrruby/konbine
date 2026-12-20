module HMParser where

import Konbine
import HMTypes

import Control.Applicative
import Data.Char (isAlpha, isAlphaNum, isDigit, isLower)


banReserved :: Parser String -> Parser String
banReserved = withReservedStrings ["let", "in", "true", "false"]


consumeIdentifier :: Parser String
consumeIdentifier =
  banReserved
  $ withContextOf "identifier"
    $ ((:) <$> consumeOneAlphabeticChar <*> consumeZeroOrMoreCharsWhile (\ch -> isAlphaNum ch || ch == '_'))
  where
    consumeOneAlphabeticChar :: Parser Char
    consumeOneAlphabeticChar = Parser $ \input ->
      case input of
      []        -> Left (ParserError "Expected an alphabetic character, got end of input")
      ch : rest ->
        if isAlpha ch
          then Right (rest, ch)
          else Left (ParserError ("Expected an alphabetic character, got: " ++ show ch))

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

consumeTrueKeyword :: Parser Expression
consumeTrueKeyword =
  withContextOf "`true` keyword"
  $ fmap (const (BooleanExpression True)) (consumeString "true")

consumeFalseKeyword :: Parser Expression
consumeFalseKeyword =
  withContextOf "`false` keyword"
  $ fmap (const (BooleanExpression False)) (consumeString "false")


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
  -- This is a more general case of parseVariableExpression:
  --   it handles application, and also just one variable
  --   (one variable is also an application!)
  parseApplicationExpression
  <|> parseAbstractionExpression
  <|> parseLetExpression
  <|> parseIntegerExpression
  <|> parseBooleanExpression
  <|> (consumeLParen *> parseExpression <* consumeRParen) -- simple...?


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


parseAtomExpression :: Parser Expression
parseAtomExpression =
  parseIntegerExpression
  <|> parseBooleanExpression
  <|> parseVariableExpression
  <|> (consumeLParen *> parseExpression <* consumeRParen)

-- Because this can be INSIDE of a let assignment
--   it should NOT just simply take care of trailing spaces
--   because `in` of the let expression has to enforce 
--   spaces before it!
parseApplicationExpression :: Parser Expression
parseApplicationExpression =
  collectToApplicationExpression
    -- (consumeOptionalWhitespace *> parseVariableExpression)
    -- Above fails because before numbers and bools are added,
    --   the only "atoms" are just variable expressions!
    --
    -- "e1 [, ei]*" pattern
    <$>
    ((:)
      <$> (consumeOptionalWhitespace *> parseAtomExpression)
        <*> (parseZeroOrMoreTimesOf
          (consumeEnforcedWhitespace *> parseAtomExpression)))

    -- some guy said: after learning haskell, the hardest
    --   thing about haskell is how to indent to not make GHC
    --   go angry



-- Shamelessly stolen from JsonParser
parseNonZeroDigit :: Parser Char
parseNonZeroDigit = Parser f where
  f input =
    case input of
      [] -> Left (ParserError "Expected a digit, got none")
      ch : rest
        | not $ isDigit ch -> Left (ParserError ("Expected a digit, got a non-digit " ++ show ch))
        | ch == '0'        -> Left (ParserError "Expected a non-zero, got '0'")
        | otherwise        -> Right (rest, ch)

consumeNumber :: Parser String
consumeNumber = (const "0" <$> consumeChar '0')
  <|> ((:) <$> parseNonZeroDigit <*> consumeZeroOrMoreCharsWhile isDigit)

parseIntegerExpression :: Parser Expression
parseIntegerExpression =
  fmap (IntegerExpression . read) consumeNumber

parseBooleanExpression :: Parser Expression
parseBooleanExpression = consumeTrueKeyword <|> consumeFalseKeyword


theParser :: Parser Expression
theParser =
  consumeOptionalWhitespace *>
  parseExpression
  <* consumeOptionalWhitespace <* expectEndOfInput
