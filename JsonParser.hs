module JsonParser where

import Konbine
import Data.Map (Map)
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
    <|> parseJsonArray)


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
  fmap JsonString
    (parseSurrounding '"' '"' <|> parseSurrounding '\'' '\'' <* consumeWhitespace)


parseJsonArray :: Parser JsonValue
parseJsonArray =
  fmap JsonArray (parserOfChar '[' *> consumeWhitespace *> parserOfElements parseJsonValue ',' <* consumeWhitespace <* parserOfChar ']' <* consumeWhitespace)

