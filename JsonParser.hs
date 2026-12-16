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
consumeDigits = Parser $ \input ->
  let (Parser p) = consumeWhile isDigit in
    case p input of
      Right (rest, parsed) | null parsed -> Left (ParserError "Failed to parse number")
      result@(Right (rest, parsed))      -> result
      err@(Left _)                       -> err


parseNonZeroDigit :: Parser Char
parseNonZeroDigit = Parser f where
  f input@(ch : rest)
    | not $ isDigit ch = Left (ParserError "expected a digit")
    | ch == '0'        = Left (ParserError "expected a non-zero")
    | input == []      = Left (ParserError "expected a digit")
    | otherwise        = Right (rest, ch)


-- NOTE: made this a stricter version: no trailing zeros
consumeNumber :: Parser String
consumeNumber = (const "0" <$> consumeChar '0')
  <|> ((:) <$> parseNonZeroDigit <*> consumeWhile isDigit)


-- NOTE: This simply matches the first closing!
-- This won't work: "[true, [false, [1337]]]"
--                    ^^^^^^^^^^^^^^^^^^^
--                    it just takes this!

parseSurrounding :: Char -> Char -> Parser String
parseSurrounding leftSurr rightSurr =
  consumeChar leftSurr *> consumeWhile (/= rightSurr) <* consumeChar rightSurr


parseStringLiteral :: Parser String
parseStringLiteral =
  parseSurrounding '"' '"' <|> parseSurrounding '\'' '\'' <* consumeWhitespace


------------------------------------
------------------------------------
------------------------------------


parseJsonValue :: Parser JsonValue
parseJsonValue = consumeWhitespace *> -- No one took care of the initial whitespace, we address it here.
  (parseJsonNull
    <|> parseJsonBool
    <|> parseJsonNumber
    <|> parseJsonString
    <|> parseJsonArray
    <|> parseJsonObject)


parseJsonNull :: Parser JsonValue
parseJsonNull = fmap (const JsonNull) (consumeString "null" <* consumeWhitespace)


parseJsonBool :: Parser JsonValue
parseJsonBool =
  fmap (const (JsonBool True)) (consumeString "true" <* consumeWhitespace)
  <|> fmap (const (JsonBool False)) (consumeString "false" <* consumeWhitespace)


parseJsonNumber :: Parser JsonValue
parseJsonNumber =
  -- fmap (JsonNumber . read) (consumeNumber <* consumeWhitespace)
  collector <$> optional (consumeChar '-')
  <*> consumeNumber
  <*> optional (consumeChar '.' *> consumeDigits)
  <*> optional
    ((consumeChar 'e' <|> consumeChar 'E')
    *> (f <$> optional (consumeChar '+' <|> consumeChar '-'))
    <*> consumeDigits)
  <* consumeWhitespace
  where
    f Nothing = id
    f (Just signChar) = (signChar :)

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
  fmap JsonArray (consumeChar '[' *> consumeWhitespace *> consumeElementsSeparatedBy parseJsonValue ',' <* consumeWhitespace <* consumeChar ']' <* consumeWhitespace)


parseJsonKeyValuePair :: Parser (String, JsonValue)
parseJsonKeyValuePair =
  (,) <$>
    (parseStringLiteral <* consumeChar ':' <* consumeWhitespace)
    <*> parseJsonValue



parseJsonObject :: Parser JsonValue
parseJsonObject =
  fmap (JsonObject . Map.fromList) (consumeChar '{' *> consumeWhitespace *> consumeElementsSeparatedBy parseJsonKeyValuePair ',' <* consumeWhitespace <* consumeChar '}' <* consumeWhitespace)

