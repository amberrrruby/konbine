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

enumerate :: [a] -> [(Int, a)]
enumerate = zip [0..]


parserOfChar :: Char -> Parser Char
parserOfChar ch = Parser f where
  f []            = Left  (ParserError "End of string")
  f (first : rest)
    | first == ch = Right (rest, first)
    | otherwise   = Left  (ParserError $ "Expected character " ++ [ch] ++ ", received: " ++ [first])








