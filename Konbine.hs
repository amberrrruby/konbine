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

data ParserError = ParserError
  { fromIndex :: Int
  , toIndex :: Int
  , description :: String
  }
  deriving (Show, Eq)

newtype Parser alpha = Parser
  { runParser :: String -> Either ParserError (String, alpha)
  }










