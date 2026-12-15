module JsonParser where

import Konbine
import Data.Map (Map)
import qualified Data.Map as Map

data JsonValue
  = JsonNull
  | JsonNumber Num
  | JsonBool Bool
  | JsonString String
  | JsonArray [JsonValue]
  | JsonObject Map String JsonValue
