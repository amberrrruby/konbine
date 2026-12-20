module Main where

import HMAlgs
import HMParser
import HMTypes
import HMUtils
import Konbine

import Control.Monad (unless)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import System.IO

{-
 -
 - Something like a mini utop - "mu"-top?
 - Never mind - just a simple, single expression type
 -   evaluator would do.
 - A bit lazy to make a full REPL...
 -
 - Anyways a *mini* REPL here.
 - https://github.com/joelchelliah/simple-repl-in-haskell/blob/master/Repl.hs
 - Handrolled it following this.
 -
 - -}

main :: IO ()
main = do
  input <- putStr ">> "
            >> hFlush stdout
            >> getLine

  unless (input == ":q")
    $ putStrLn ("\n" ++ eval' input)
    >> main

eval' :: String -> String
eval' ":?" =
  ":? shows help; :q to quit; :examples for examples.\n"

eval' ":examples" =
  "Try: \n"
  ++ "  :examples I / :examples K / :examples ChurchTwo\n"
  ++ "  / :examples LetPoly / :examples Y / :examples W.\n"


eval' ":examples I" =
  let theExpression = "\\x -> x" in
    "I combinator: " ++ theExpression ++ "\n"
    ++ eval' theExpression

eval' ":examples K" =
  let theExpression = "\\x -> \\y -> x" in
    "K combinator: " ++ theExpression ++ "\n"
    ++ eval' theExpression

eval' ":examples ChurchTwo" =
  let theExpression = "\\succ -> \\origin -> succ (succ origin)" in
    "2 in Church numerals: " ++ theExpression ++ "\n"
    ++ eval' theExpression

eval' ":examples LetPoly" =
  let theExpression = "let id = \\x -> x in let n = id 1 in id true" in
    "Let polymorphism demo: " ++ theExpression ++ "\n"
    ++ eval' theExpression

eval' ":examples Y" =
  let theExpression =
        "\\f -> (\\x -> f (x x)) (\\x -> f (x x))" in
      "Y combinator (fails under HM occurs check):\n  " ++ theExpression ++ "\n"
        ++ eval' theExpression

eval' ":examples W" =
  let theExpression = "\\f -> \\x -> f x x" in
    "W combinator: " ++ theExpression ++ "\n"
    ++ eval' theExpression

eval' (':':rest) = "Unknown command."

eval' inp =
  case runParser theParser inp of
    Left (ParserError errMsg) -> "Parsing error:\n" ++ errMsg
    Right ("", ast) ->
      -- case runInference AlgW (Context HashMap.empty) ast of
      case runInference AlgM (Context HashMap.empty) ast of -- Pick one
        Left (InferenceError errMsg')
          -> "Inference error:\n" ++ errMsg'
        Right (_, mt)
          -> "type: " ++ pprintMonotype mt ++ "\n"
