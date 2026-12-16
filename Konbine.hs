module Konbine where

import Control.Applicative
import Data.Char (isDigit, isSpace)

{-
 -
 - A parser that can parse something of type alpha,
 - simply is a String -> alpha.
 -
 - Parser alpha :: String -> alpha
 -
 -
 - "But you swallowed the whole thing... Pass it down?"
 -
 - Parser alpha :: String -> (String, alpha)
 -
 -
 - "But it might fail..."
 -
 - Parser alpha :: String -> Maybe (String, alpha)
 -
 -
 - "But I want to know 'How does it fail?'"
 -
 - Parser alpha :: String -> Either ParserError (String, alpha)
 -
 -}

-- TODO: Better error reporting soon!
newtype ParserError = ParserError String
  deriving (Show, Eq)

newtype Parser alpha = Parser
  { runParser :: String -> Either ParserError (String, alpha)
  }

{-
 - ghci> :t Parser
 - Parser
 -   :: (String -> Either ParserError (String, alpha)) -> Parser alpha 
 -
 - => Parser is a constructor function that takes in a parser function,
 -   and returns the parser itself that you can run stuff on!
 -
 - -}


parserOfChar :: Char -> Parser Char
parserOfChar ch = Parser f where
  f []            = Left  (ParserError "End of string")
  f (first : rest)
    | first == ch = Right (rest, first)
    | otherwise   = Left  (ParserError $ "Expected character " ++ [ch] ++ ", received: " ++ [first])


{-
 - OK, sure we can parse a char. Then what?
 - What about a number? `true`? `null`?
 - In other words after a successful parse we want to transform the result into
 - something useful.
 -
 - Parser Char -> Parser Bool
 -
 - In some sense, we're trying to transform whatever's inside,
 - given that we have a Char -> Bool!
 -
 - fmap can do that, but we have to show that Parser is a Functor:
 - ghci> :t fmap  
 - fmap :: Functor f => (a -> b) -> f a -> f b
 -
 - -}

instance Functor Parser where
  fmap innerFunc (Parser parserFunc) = Parser newFunc
    where
      newFunc str =
        case parserFunc str of
          Right (rest, ch) -> Right (rest, innerFunc ch)
          Left pe          -> Left pe

{-
 - OK, but parsing a bool requires parsing either `true`
 - or `false`. All of them are not one character...
 -
 - We have:
 - Char -> Parser Char
 -
 - What about:
 - String -> Parser String?
 - Note this is equal to [Char] -> Parser [Char].
 - Piecing together whatever we have can bring us this far:
 -
 - [Char] -> [Parser Char].
 -
 - In the imperative flavour we would do:
 -
 - consumeCharOrFail('t') # if fail: return err or something
 - consumeCharOrFail('r') # same
 - consumeCharOrFail('u') # same
 - consumeCharOrFail('e') # same
 -
 - The [Parser Char] list represents this.
 - So how do we apply this sequentially, or, represent this whole thing as
 - ONE Parser?
 -
 - Applicative does that for us, some examples here:
 -
 - ghci> (*) <$> Just 100 <*> Just 2
 - Just 200
 - ghci> (*) <$> Nothing <*> Just 4
 - Nothing
 -
 - This conceptually maps to how we'll probably use the power of Applicative:
 - (someParser <$> parserResult1) <*> parserResult2
 -
 - (,,,) <$> somethingGivingResult1 <*> somethingGivingResult2
 -    <*> somethingGivingResult3 <*> somethingGivingResult4
 - would give (result1, result2, result3, result4) - something like that.
 -
 - -}

instance Applicative Parser where
  pure identityResult = Parser (\input -> Right (input, identityResult))
  (Parser parserFunc1) <*> (Parser parserFunc2) = Parser $
    \input -> do
      (rest, curriedResultCombiner) <- parserFunc1 input
      (rest', current) <- parserFunc2 rest
      Right (rest', curriedResultCombiner current)

{-
 - Honestly I still don't know how from first principles can
 - we think of using this, but apparantly we can finally:
 -
 - -}


-- parserOfWord :: [Char] -> Parser [Char]
parserOfWord :: String -> Parser String
-- parserOfWord word = sequenceA $ map parserOfChar word
parserOfWord = traverse parserOfChar -- thank you hlint


{-
 - Nice! But what happens when we actually want to parse
 - `true` and `false`?
 -
 - In the imperative flavour we would do:
 -
 - prevParserStateCapture = parserState
 -
 - if prevParserStateCapture.currChar == 't':
 -   try parsing "rue"
 - else if prevParserStateCapture.currChar == 'f':
 -   try parsing "alse"
 - else:
 -   fail
 -
 - Basically:
 - parseJsonBool = fmap (<some fn>) $ 
 -   (tryWhateverSuccesses (parserOfWord "true") (parserOfWord "false"))
 -
 - And lo and behold, I fish out `Alternative`:
 -
 - ghci> Just 3 <|> Just 1 <|> Nothing <|> Just 6
 - Just 3
 - ghci> Nothing <|> Just 1 <|> Nothing <|> Just 6
 - Just 1
 - ghci> Nothing <|> Nothing <|> Nothing
 - Nothing
 - ghci> :info Maybe
 - ...
 - instance Applicative Maybe
 -   -- Defined in `ghc-internal-9.1003.0:GHC.Internal.Base'
 -
 - It takes the first succeeding case and propagates it down.
 -
 - -}

instance Alternative Parser where
  empty = Parser $ \input -> Left (ParserError "No alternative succeeded") -- Failure case
  (Parser p1) <|> (Parser p2) = Parser $
    \input ->
      case p1 input of
        result@(Right _) -> result
        Left _           -> p2 input


{-
 -
 - OK now cool, if we can combine a sequence of parsers into
 - one parser, surely we can do something like:
 -
 - * consume an opening bracket
 - * consume whatever's inside
 - * wait and consume a pairing closing bracket
 -
 - Or, whatever we'll be doing next that's relevant:
 -
 -    "never gonna give you up"
 - 1. ^ consume this
 - 2.  ^^^^^^^^^^^^^^^^^^^^^^^ consume whatever this is
 - 3.       then consume this ^
 -
 - Applicative provides us with this:
 -
 - ghci> (*) <$> Just 5 <*> Just 6
 - Just 30
 - ghci> Just 5 <* Just 6
 - Just 5
 - ghci> Just 5 *> Just 6
 - Just 6
 - ghci> Just 5 *> Nothing
 - Nothing
 - ghci> Just 5 <* Nothing
 - Nothing
 -
 - ghci> (++) <$> Just "(" *> Just "stuff" <* Just ")"
 - Just "stuff"
 - ghci> (++) <$> Nothing *> Just "stuff" <* Just ")"
 - Nothing
 -
 - It's now clear how can this tool help us in parsing a string literal.
 -
 -
 -
 - -}

{-
parseSurrounding :: String -> String -> Parser String
parseSurrounding leftSurr rightSurr =
  (parserOfWord leftSurr) *> literalParser <* (parserOfWord rightSurr)
    where
      literalParser :: Parser String
      literalParser = _uhhhh
-}

{-
 - Right - how do we continuously parse until some condition fails?
 -
 - In the imperative flavour, if we're parsing simply positive integers:
 -
 - currDigitLiteral = ""
 - while parser.currChar().isDigit():
 -   currDigitLiteral += parser.currChar()
 -   parser.advance()
 - currDigit = int(currDigitLiteral)
 -
 - It looks like `takeWhile` - "take" chars "while" it's a digit.
 - But it throws away whatever's left behind!
 - What about `dropWhile`? Good news, it throws away whatever's in front, but keeps whatever's behind.
 -
 - ghci> takeWhile (\x -> x `mod` 2 == 1) [3,1,4,1,5,9]
 - [3,1]
 - ghci> dropWhile (\x -> x `mod` 2 == 1) [3,1,4,1,5,9]
 - [4,1,5,9]
 -
 - We kind of need both - and `span` is the way to go:
 - ghci> span (\x -> x `mod` 2 == 1) [3,1,4,1,5,9]
 - ([3,1],[4,1,5,9])
 -
 - (Why call it `span`? Why not `partition` or something? No idea...)
 -
 - So we could first use `span` to partition the char stream, then pass them into the parser respectively.
 -
 - -}


consumeWhile :: (Char -> Bool) -> Parser String
consumeWhile pred = Parser $ \input ->
  let (literal, rest) = span pred input in
  Right (rest, literal)


-- parserOfNumber :: Parser String
-- parserOfNumber = consumeWhile isDigit

{-
 - But:
 -
 - ghci> runParser parseJsonValue "123"
 - Right ("",JsonNumber 123)
 - ghci> runParser parseJsonValue "'123'"
 - Right ("'123'",JsonNumber *** Exception: Prelude.read: no parse
 -
 - It might parse nothing! Parsing "qwerty" would give Right ("qwerty", ""),
 - and in our case, if it's empty, it means it failed!
 -
 - -}


parserOfDigits :: Parser String
parserOfDigits = Parser $ \input ->
  let (Parser p) = consumeWhile isDigit in
    case p input of
      Right (rest, parsed) | null parsed -> Left (ParserError "Failed to parse number")
      result@(Right (rest, parsed))      -> result
      err@(Left _)                       -> err


parseNonZeroDigit :: Parser Char
parseNonZeroDigit = Parser f where
  f (ch : rest)
    | not $ isDigit ch = Left (ParserError "expected a digit")
    | ch == '0'        = Left (ParserError "expected a non-zero")
    | otherwise        = Right (rest, ch)


-- NOTE: made this a stricter version: no trailing zeros
parserOfNumber :: Parser String
parserOfNumber = (const "0" <$> parserOfChar '0')
  <|> ((:) <$> parseNonZeroDigit <*> consumeWhile isDigit)


-- NOTE: This simply matches the first closing!
-- This won't work: "[true, [false, [1337]]]"
--                    ^^^^^^^^^^^^^^^^^^^
--                    it just takes this!

parseSurrounding :: Char -> Char -> Parser String
parseSurrounding leftSurr rightSurr =
  parserOfChar leftSurr *> consumeWhile (/= rightSurr) <* parserOfChar rightSurr


{-
 - Cool. Next requirement: parse a meaningful sequence of stuff.
 - As in, parse these:
 -
 - "[1,2,3,4,5]"
 - "{ 3, 1, 4, 1, 5, 9 }"
 -
 - In informal BNF:
 - theSequenceOfStuff ::= empty
 -                      | thing { delimiter thing }
 - where {`stuff`} means "zero or more of" `stuff`.
 -
 - (Well, we've also realized that we need to deal with whitespace too! Soon after we'll address that. For now spaces don't exist...)
 -
 - Translating the BNF into imperative code:
 -
 - stuff = []
 - hasParsedAtLeastOneElement = false
 - consume '['
 -
 - while parser.currChar() != ']':
 -   if hasParsedAtLeastOneElement:
 -     consume delimiter
 -
 -   parsed = parseElement()
 -   stuff.add(transform(parsed))
 -   hasParsedAtLeastOneElement = true
 -
 - consume ']'
 -
 - And turns out, since we showed how Parser is Alternative:
 - ghci> runParser parseJsonBool "truefalsetrue"       
 - Right ("falsetrue",JsonBool True)
 - ghci> import Control.Applicative                    
 - ghci> runParser (many parseJsonBool) "truefalsetrue"
 - Right ("",[JsonBool True,JsonBool False,JsonBool True])
 - ghci> runParser (many parseJsonBool) ""             
 - Right ("",[])
 - ghci> runParser (some parseJsonBool) ""
 - Left (ParserError "End of string")
 -
 - The new parser we've just created is capable of parsing
 - multiple (different flavours as you can see) elements!
 -
 - Parser thing -> Parser [thing]
 -
 - `many` and `some` are just exactly the tools we need to express that.
 -
 - -}


{-
 - Addressing whitespaces.
 - We'll handle it this way:
 -
 - [  123,  456   , [789]  ]
 - |-||-||-||----|  |   |-|
 -                || |-|   |
 -
 - aka. each token takes care of its trailing whitespaces.
 -
 - -}

-- NOTE: Currently my decision is: let the users of the primitives here take care of whitespaces themselves.
-- So parserOfNumber here won't take care of that. parseJsonNumber should.

consumeWhitespace :: Parser String
consumeWhitespace = consumeWhile isSpace


parseStringLiteral :: Parser String
parseStringLiteral =
  parseSurrounding '"' '"' <|> parseSurrounding '\'' '\'' <* consumeWhitespace


parserOfElements :: Parser alpha -> Char -> Parser [alpha]
parserOfElements p delim =
  (:) <$> p <*> many (parserOfChar delim *> consumeWhitespace *> p) -- The idiom I had to learn...
  <|> pure [] -- The no-element case.
