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
parseJsonValue = parseJsonNull
  <|> parseJsonBool
  <|> parseJsonNumber
  <|> parseJsonString
  <|> parseJsonArray


parseJsonNull :: Parser JsonValue
parseJsonNull = fmap (\_ -> JsonNull) (parserOfWord "null")


parseJsonBool :: Parser JsonValue
parseJsonBool =
  (fmap (\_ -> JsonBool True) (parserOfWord "true"))
  <|> (fmap (\_ -> JsonBool False) (parserOfWord "false"))


parseJsonNumber :: Parser JsonValue
parseJsonNumber =
  fmap (JsonNumber . read) parserOfNumber


parseJsonString :: Parser JsonValue
parseJsonString =
  fmap JsonString $
  (parseSurrounding '"' '"') <|> (parseSurrounding '\'' '\'')


parseJsonArray :: Parser JsonValue
parseJsonArray =
  fmap JsonArray (parserOfChar '[' *> parserOfElements parseJsonValue ',' <* parserOfChar ']')

