module Konbine where

import Control.Applicative
import Data.Char (isSpace)
import qualified Data.HashSet as HashSet (fromList, lookupElement)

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


consumeChar :: Char -> Parser Char
consumeChar ch = Parser f where
  f []            = Left  (ParserError "End of string")
  f (first : rest)
    | first == ch = Right (rest, first)
    | otherwise   = Left  (ParserError $ "Expected character " ++ [ch] ++ ", received: " ++ if first == ' ' then "<space>" else [first])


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


-- consumeString :: [Char] -> Parser [Char]
consumeString :: String -> Parser String
-- consumeString word = sequenceA $ map consumeChar word
consumeString = traverse consumeChar -- thank you hlint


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
 -   (tryWhateverSuccesses (consumeString "true") (consumeString "false"))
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
  (consumeString leftSurr) *> literalParser <* (consumeString rightSurr)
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


-- previously consumeWhile
-- WARN: won't fail!
consumeZeroOrMoreCharsWhile :: (Char -> Bool) -> Parser String
consumeZeroOrMoreCharsWhile pred = Parser $ \input ->
  let (literal, rest) = span pred input in
  Right (rest, literal)


consumeOneOrMoreCharsWhile :: (Char -> Bool) -> Parser String
consumeOneOrMoreCharsWhile pred = Parser $ \input ->
  case span pred input of
    (literal, _rest) | null literal -> Left (ParserError "Failed to consume one or more chars")
    (literal, rest)                 -> Right (rest, literal)


-- WARN: won't fail!
consumeZeroOrOneCharThat :: (Char -> Bool) -> Parser (Maybe Char)
consumeZeroOrOneCharThat pred = Parser $ \input ->
  if null input || not (pred $ head input)
  then Right (input, Nothing)
  else Right (tail input, Just $ head input)


-- These are simply aliases, not sure if I'll expand this further, but for now this would do...
-- "for readability lol"
parseZeroOrMoreTimesOf :: Parser a -> Parser [a]
parseZeroOrMoreTimesOf = many

parseOneOrMoreTimesOf :: Parser a -> Parser [a]
parseOneOrMoreTimesOf = some

parseZeroOrOneTimeOf :: Parser a -> Parser (Maybe a)
parseZeroOrOneTimeOf = optional



-- NOTE: Currently my decision is: let the users of the primitives here take care of whitespaces themselves.
-- So parserOfNumber here won't take care of that. parseJsonNumber should.

consumeOptionalWhitespace :: Parser ()
consumeOptionalWhitespace = (const ()) <$> consumeZeroOrMoreCharsWhile isSpace


consumeEnforcedWhitespace :: Parser ()
consumeEnforcedWhitespace = (const ()) <$> consumeOneOrMoreCharsWhile isSpace


-- Basically: `lexeme p` returns a similar parser
--   but it is responsible for trailing <whatever>
consumeLexeme :: Parser a -> Parser () -> Parser a
consumeLexeme parser trailingConsumer =
  parser <* trailingConsumer


consumeSymbol :: String -> Parser () -> Parser String
consumeSymbol word = consumeLexeme (consumeString word)


{-
 - ghci> runParser (consumeSymbol "ruby") "ruby123"
 - Right ("123","ruby")
 - ghci> runParser (consumeSymbol "ruby" <* consumeOneOrMoreCharsWhile isSpace) "ruby123"
 - Left (ParserError "Failed to consume one or more chars")
 - ghci> runParser (consumeSymbol "ruby") "ruby)"
 - Right (")","ruby")
 - 
 - * `consumeSymbol` consumes literally a symbol, and:
 - * `consumeLexeme` can accept a broader type of `Parser` - probably a rule-based parser, not a word-matching `Parser`.
 - * And if I want to expect whitespace behind I have to show it myself, at the use site:
 - 
 - let ruby = 123;
 -    ^    ^ ^
 -    ^    "these spaces? whatever"
 -    ^
 -    a MUST HAVE space
 -
 --}


consumeElementsSeparatedBy :: Parser alpha -> Char -> Parser [alpha]
consumeElementsSeparatedBy p delim =
  (:) <$> p <*> many (consumeChar delim *> consumeOptionalWhitespace *> p) -- The idiom I had to learn...
  <|> pure [] -- The no-element case.


expectEndOfInput :: Parser ()
expectEndOfInput = Parser $ \input ->
  if null input then
    Right ("", ())
  else
    Left (ParserError ("Expected end of file, got:\n  ..." ++ input))


withContextOf :: String -> Parser alpha -> Parser alpha
withContextOf info (Parser parserFunc) = Parser $ \input ->
  case parserFunc input of
    result@(Right _)       -> result
    Left (ParserError err) -> Left (ParserError $ err ++ "\n  (context: " ++ info ++ ")")


-- Must be a Parser String because we're checking strings against a given [String]
-- Caller should probably make a curried version of this, then apply this to
-- existing parsers instead of making a hash set every time.
withReservedStrings :: [String] -> Parser String -> Parser String
withReservedStrings [] parser = parser
withReservedStrings banlist (Parser parserFunc) = Parser $ \input ->
  case parserFunc input of
    err@(Left _) -> err
    result@(Right (restToParse, parsed)) ->
      case HashSet.lookupElement parsed $ HashSet.fromList banlist of
        Nothing -> result
        Just _  -> Left (ParserError $ "String " ++ parsed ++ " is reserved")


