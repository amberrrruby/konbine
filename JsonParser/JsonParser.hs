module JsonParser where

import Konbine
import Data.Char (isDigit)
import Data.List (intercalate)
import Data.Map (Map, fromList, toList)
import Data.Maybe (fromJust)
import Text.Read (readMaybe)
import qualified Data.Map as Map
import Control.Applicative

data JsonValue
  = JsonNull
  | JsonNumber Double
  | JsonBool Bool
  | JsonString String
  | JsonArray [JsonValue]
  | JsonObject (Map String JsonValue)
  deriving (Eq)

instance Show JsonValue where
  show JsonNull         = "null"
  show (JsonNumber num) = show num
  show (JsonBool True)  = "true"
  show (JsonBool False) = "false"
  show (JsonString str) = show str
  show (JsonArray lst)  =
    "["
    ++ (intercalate "," $ map show lst)
    ++ "]"
  show (JsonObject obj) =
    "{"
    ++ (intercalate "," $ map showPair (Map.toList obj))
    ++ "}"
      where
        showPair (k, v) = show k ++ ": " ++ show v


------------------------------------
---------  HELPERS  ----------------
------------------------------------

consumeDigits :: Parser String
consumeDigits = withContextOf "digits" $ consumeOneOrMoreCharsWhile isDigit


parseNonZeroDigit :: Parser Char
parseNonZeroDigit = Parser f where
  f input =
    case input of
      [] -> Left (ParserError "Expected a digit")
      ch : rest
        | not $ isDigit ch -> Left (ParserError "Expected a digit")
        | ch == '0'        -> Left (ParserError "Expected a non-zero")
        | otherwise        -> Right (rest, ch)


-- NOTE: made this a stricter version: no trailing zeros
consumeNumber :: Parser String
consumeNumber = (const "0" <$> consumeChar '0')
  <|> ((:) <$> parseNonZeroDigit <*> consumeZeroOrMoreCharsWhile isDigit)


-- NOTE: This simply matches the first closing!
-- This won't work: "[true, [false, [1337]]]"
--                    ^^^^^^^^^^^^^^^^^^^
--                    it just takes this!

parseSurrounding :: Char -> Char -> Parser String
parseSurrounding leftSurr rightSurr =
  consumeChar leftSurr *> consumeZeroOrMoreCharsWhile (/= rightSurr) <* consumeChar rightSurr


parseStringLiteral :: Parser String
parseStringLiteral =
  parseSurrounding '"' '"' <|> parseSurrounding '\'' '\'' <* consumeOptionalWhitespace


------------------------------------
------------------------------------
------------------------------------


parseJsonValue :: Parser JsonValue
parseJsonValue = consumeOptionalWhitespace *> -- No one took care of the initial whitespace, we address it here.
  (parseJsonNull
    <|> parseJsonBool
    <|> parseJsonNumber
    <|> parseJsonString
    <|> parseJsonArray
    <|> parseJsonObject)


parseJsonNull :: Parser JsonValue
parseJsonNull = fmap (const JsonNull) (consumeString "null" <* consumeOptionalWhitespace)


parseJsonBool :: Parser JsonValue
parseJsonBool =
  fmap (const (JsonBool True)) (consumeString "true" <* consumeOptionalWhitespace)
  <|> fmap (const (JsonBool False)) (consumeString "false" <* consumeOptionalWhitespace)


parseJsonNumber :: Parser JsonValue
parseJsonNumber =
  -- fmap (JsonNumber . read) (consumeNumber <* consumeOptionalWhitespace)
  collector <$> optional (consumeChar '-')
  <*> consumeNumber
  <*> optional (consumeChar '.' *> consumeDigits)
  <*> optional
    ((consumeChar 'e' <|> consumeChar 'E')
    *> (f <$> optional (consumeChar '+' <|> consumeChar '-'))
    <*> consumeDigits)
  <* consumeOptionalWhitespace
  where
    f Nothing = id
    f (Just signChar) = (signChar :)

    -- Ceremonial number parser, handled by library
    collector optSign num optFrac optExpo =
      JsonNumber $ fromJust $ readMaybe stringifiedNumber
        where
          stringifiedNumber =
            (maybe "" (:"") optSign)
              ++ num
              ++ (maybe "" ('.':) optFrac)
              ++ (maybe "" ('e':) optExpo)


parseJsonString :: Parser JsonValue
parseJsonString =
  fmap JsonString parseStringLiteral


parseJsonArray :: Parser JsonValue
parseJsonArray =
  fmap JsonArray (consumeChar '[' *> consumeOptionalWhitespace *> consumeElementsSeparatedBy parseJsonValue ',' <* consumeOptionalWhitespace <* consumeChar ']' <* consumeOptionalWhitespace)


parseJsonKeyValuePair :: Parser (String, JsonValue)
parseJsonKeyValuePair =
  (,) <$>
    (parseStringLiteral <* consumeChar ':' <* consumeOptionalWhitespace)
    <*> parseJsonValue



parseJsonObject :: Parser JsonValue
parseJsonObject =
  fmap (JsonObject . Map.fromList) (consumeChar '{' *> consumeOptionalWhitespace *> consumeElementsSeparatedBy parseJsonKeyValuePair ',' <* consumeOptionalWhitespace <* consumeChar '}' <* consumeOptionalWhitespace)

