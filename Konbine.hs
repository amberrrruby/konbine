module Konbine where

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


