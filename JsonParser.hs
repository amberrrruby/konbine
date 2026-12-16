module JsonParser where

import Konbine
import Data.Map (Map, fromList)
import qualified Data.Map as Map
import Control.Applicative ((<|>))

data JsonValue
  = JsonNull
  | JsonNumber Integer
  | JsonBool Bool
  | JsonString String
  | JsonArray [JsonValue]
  | JsonObject (Map String JsonValue)
  deriving (Show, Eq)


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
  fmap (JsonNumber . read) (parserOfNumber <* consumeWhitespace)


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

