module HMParserSpec (spec) where

import Konbine
import HMTypes
import HMParser

import Control.Exception (evaluate)
import Data.Either (isLeft)
import Test.Hspec

spec :: Spec
spec = do
  -- TODO: unit tests for each parser

  describe "parseVariableExpression" $ do
    -- TODO: spec changed, change this too

    -- it "consumes input till a non-lowercase, remaining input correctly passed" $ do
    --   runParser parseVariableExpression "thing other"
    --     `shouldBe` Right
    --       (" other", VariableExpression (Variable "thing"))
    --
    --   runParser parseVariableExpression "thingOther"
    --     `shouldBe` Right
    --       ("Other", VariableExpression (Variable "thing"))

    it "yields a failure if no lowercase char matched" $ do
      runParser parseVariableExpression "\thing->other"
        `shouldSatisfy` isLeft

      -- runParser parseVariableExpression "Thing"
      --   `shouldSatisfy` isLeft

    it "does not consume right side whitespace" $ do
      runParser parseVariableExpression "right     "
        `shouldBe` Right
          ("     ", VariableExpression (Variable "right"))

  describe "parseAbstractionExpression" $ do
    it "captures the variable and expression correctly" $ do
      runParser parseAbstractionExpression "\\x->e"
        `shouldBe` Right
          ("", AbstractionExpression (Variable "x") (VariableExpression (Variable "e")))

      runParser parseAbstractionExpression "\\qwerty->asdfgh"
        `shouldBe` Right
          ("", AbstractionExpression (Variable "qwerty") (VariableExpression (Variable "asdfgh")))

      runParser parseAbstractionExpression "\\->e"
        `shouldSatisfy` isLeft

      runParser parseAbstractionExpression "\\x->"
        `shouldSatisfy` isLeft

    it "supports optional whitespace" $ do
      let xToE = Right ("", AbstractionExpression (Variable "x") (VariableExpression (Variable "e")))

      runParser parseAbstractionExpression "\\   x->e"
        `shouldBe` xToE

      runParser parseAbstractionExpression "\\x   ->e"
        `shouldBe` xToE

      runParser parseAbstractionExpression "\\x->   e"
        `shouldBe` xToE

      runParser parseAbstractionExpression "\\  x  ->  e"
        `shouldBe` xToE

  describe "parseLetExpression" $ do
    it "captures the three fields correctly" $ do
      runParser parseLetExpression "let x=e in ee"
        `shouldBe`
            Right ("",
              LetExpression (Variable "x")
                (VariableExpression (Variable "e"))
                (VariableExpression (Variable "ee")))

      runParser parseLetExpression "let letin=tin in infinity"
        `shouldBe`
            Right ("",
              LetExpression (Variable "letin")
                (VariableExpression (Variable "tin"))
                (VariableExpression (Variable "infinity")))


    it "enforces compulsory spaces" $ do
      runParser parseLetExpression "letx=e in ee"
        `shouldSatisfy` isLeft

      runParser parseLetExpression "let x=ein ee"
        `shouldSatisfy` isLeft

      runParser parseLetExpression "let x=e inee"
        `shouldSatisfy` isLeft

    it "supports optional spaces" $ do
      let xeee =
            Right ("",
              LetExpression (Variable "x")
                (VariableExpression (Variable "e"))
                (VariableExpression (Variable "ee")))

      runParser parseLetExpression "let   x=e in ee"
        `shouldBe` xeee

      runParser parseLetExpression "let x  =e in ee"
        `shouldBe` xeee

      runParser parseLetExpression "let x=   e in ee"
        `shouldBe` xeee

      runParser parseLetExpression "let x=e   in ee"
        `shouldBe` xeee

      runParser parseLetExpression "let x=e in   ee"
        `shouldBe` xeee

      runParser parseLetExpression "let f = g in h"
        `shouldBe` Right
          (""
          , LetExpression (Variable "f")
              (VariableExpression (Variable "g"))
              (VariableExpression (Variable "h"))
          )

  describe "collectToApplicationExpression" $ do
    let ve1 = VariableExpression (Variable "letin")
    let ve2 = VariableExpression (Variable "e2")
    let ve3 = VariableExpression (Variable "e3")
    let ve4 = VariableExpression (Variable "e4")

    it "throws if argument list is empty" $ do
      evaluate (collectToApplicationExpression [])
        `shouldThrow` anyException

    it "accepts one expression" $ do
      collectToApplicationExpression [ve1]
        `shouldBe` ve1

    it "two or more expressions" $ do
      collectToApplicationExpression [ve2, ve3]
        `shouldBe` ApplicationExpression ve2 ve3

      collectToApplicationExpression [ve2, ve3, ve4]
        `shouldBe`
          ApplicationExpression
            (ApplicationExpression ve2 ve3)
            ve4

  describe "application expressions" $ do
    let ve1 = VariableExpression (Variable "letin")
    let ve2 = VariableExpression (Variable "two")
    let ve3 = VariableExpression (Variable "three")
    let ve4 = VariableExpression (Variable "four")
    let ve5 = VariableExpression (Variable "inlet")
    let ve6 = VariableExpression (Variable "input")

    -- Codex writes:
    -- app in app
    it "applies one variable to another" $
      runParser theParser "letin two"
        `shouldBe` Right ("", ApplicationExpression ve1 ve2)

    -- app in app in app in ...
    it "associates a chain of applications to the left" $
      runParser theParser "letin two three four"
        `shouldBe` Right
          ( ""
          , ApplicationExpression
              (ApplicationExpression
                (ApplicationExpression ve1 ve2)
                ve3)
              ve4
          )

    -- app in arrow
    -- e.g. \x -> e1 e2
    --            ~~~~~ application binds tighter here!
    it "allows an application in an abstraction body" $
      runParser theParser "\\x -> letin two"
        `shouldBe` Right
          ( ""
          , AbstractionExpression
              (Variable "x")
              (ApplicationExpression ve1 ve2)
          )

    -- app in let
    -- let x = e in f g
    --         ~    ~~~ again application binds tighter here
    it "allows an application in a let body" $
      runParser theParser "let x = letin in two three"
        `shouldBe` Right
          ( ""
          , LetExpression
              (Variable "x")
              ve1
              (ApplicationExpression ve2 ve3)
          )

    -- app in let
    -- let x = f g in e
    --         ~~~    ~
    it "allows an application in a let body" $
      runParser theParser "let x = inlet input in two"
        `shouldBe` Right
          ( ""
          , LetExpression
              (Variable "x")
              (ApplicationExpression ve5 ve6)
              ve2
          )

    -- let x = a b in c d
    --         ~~~    ~~~
    it "parses applications in both parts of a let" $
      runParser theParser "let x = two inlet in three four"
        `shouldBe` Right
          ( ""
          , LetExpression (Variable "x")
              (ApplicationExpression ve2 ve5)
              (ApplicationExpression ve3 ve4)
          )

  describe "more mixed expressions (without parentheses)" $ do
    let v name = VariableExpression (Variable name)

    -- TODO: arrow in app only makes sense with parentheses
    --   e.g. `id (\x -> 67)`. For example both Haskell and OCaml
    --   won't accept `id \x -> 67` (or `id fun x -> 67`).

    -- arrow in arrow
    it "parses an abstraction inside an abstraction body" $
      runParser theParser "\\f -> \\g -> g f"
        `shouldBe` Right
          ( ""
          , AbstractionExpression (Variable "f")
              (AbstractionExpression (Variable "g")
                (ApplicationExpression (v "g") (v "f")))
          )

    -- arrow in let
    it "parses abstractions in both parts of a let" $
      runParser theParser "let x = \\y -> y in \\z -> x z"
        `shouldBe` Right
          ( ""
          , LetExpression (Variable "x")
              (AbstractionExpression (Variable "y") (v "y"))
              (AbstractionExpression (Variable "z")
                (ApplicationExpression (v "x") (v "z")))
          )

    -- TODO: similarly let in app only makes sense with
    -- parentheses. `double let x = 1 in x` won't parse for
    -- both reference languages.

    -- let in arrow
    it "parses a let inside an abstraction body" $
      runParser theParser "\\x -> let y = x in y x"
        `shouldBe` Right
          ( ""
          , AbstractionExpression (Variable "x")
              (LetExpression (Variable "y") (v "x")
                (ApplicationExpression (v "y") (v "x")))
          )

    -- let in let
    -- Should've separated both for clearer testing...
    it "parses nested lets in both parts of an outer let" $
      runParser theParser "let x = let y = a in b in let z = c in d"
        `shouldBe` Right
          ( ""
          , LetExpression (Variable "x")
              (LetExpression (Variable "y") (v "a") (v "b"))
              (LetExpression (Variable "z") (v "c") (v "d"))
          )
