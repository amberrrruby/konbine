module Konbine where

import Control.Applicative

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
