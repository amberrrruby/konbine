module JsonParser where

import Konbine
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


parseJsonValue :: Parser JsonValue
parseJsonValue = consumeWhitespace *> -- No one took care of the initial whitespace, we address it here.
  (parseJsonNull
    <|> parseJsonBool
    <|> parseJsonNumber
    <|> parseJsonString
    <|> parseJsonArray
    <|> parseJsonObject)


parseJsonNull :: Parser JsonValue
parseJsonNull = fmap (const JsonNull) (parserOfWord "null" <* consumeWhitespace)


parseJsonBool :: Parser JsonValue
parseJsonBool =
  fmap (const (JsonBool True)) (parserOfWord "true" <* consumeWhitespace)
  <|> fmap (const (JsonBool False)) (parserOfWord "false" <* consumeWhitespace)


parseJsonNumber :: Parser JsonValue
parseJsonNumber =
  -- fmap (JsonNumber . read) (parserOfNumber <* consumeWhitespace)
  collector <$> optional (parserOfChar '-')
  <*> parserOfNumber
  <*> optional (parserOfChar '.' *> parserOfDigits)
  <*> optional
    ((parserOfChar 'e' <|> parserOfChar 'E')
    *> (f <$> optional (parserOfChar '+' <|> parserOfChar '-'))
    <*> parserOfDigits)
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
  fmap JsonArray (parserOfChar '[' *> consumeWhitespace *> parserOfElements parseJsonValue ',' <* consumeWhitespace <* parserOfChar ']' <* consumeWhitespace)


parseJsonKeyValuePair :: Parser (String, JsonValue)
parseJsonKeyValuePair =
  (,) <$>
    (parseStringLiteral <* parserOfChar ':' <* consumeWhitespace)
    <*> parseJsonValue



parseJsonObject :: Parser JsonValue
parseJsonObject =
  fmap (JsonObject . Map.fromList) (parserOfChar '{' *> consumeWhitespace *> parserOfElements parseJsonKeyValuePair ',' <* consumeWhitespace <* parserOfChar '}' <* consumeWhitespace)

