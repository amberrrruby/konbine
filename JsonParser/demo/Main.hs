module Main where

import Konbine
import JsonParser


main :: IO ()
main = do
  contents <- readFile "test-json-data.json"
  writeFile "main-read-this.json" contents
  let Right (shouldBeEmpty, stuff) = runParser parseJsonValue contents
  writeFile "result-is-this.json" (show stuff)
