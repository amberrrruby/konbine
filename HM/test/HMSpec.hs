module HMSpec (spec) where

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
    it "consumes input till a non-lowercase, remaining input correctly passed" $ do
      runParser parseVariableExpression "thing other"
        `shouldBe` Right
          (" other", VariableExpression (Variable "thing"))

      runParser parseVariableExpression "thingOther"
        `shouldBe` Right
          ("Other", VariableExpression (Variable "thing"))

    it "yields a failure if no lowercase char matched" $ do
      runParser parseVariableExpression "\thing->other"
        `shouldSatisfy` isLeft

      runParser parseVariableExpression "Thing"
        `shouldSatisfy` isLeft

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

    -- Codex finishes:
    -- f g
    it "applies one variable to another" $
      runParser theParser "letin two"
        `shouldBe` Right ("", ApplicationExpression ve1 ve2)

    -- f g h k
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

    -- \x->e1 e2
    -- ~~~~~~
    it "allows an application in an abstraction body" $
      runParser theParser "\\x -> letin two"
        `shouldBe` Right
          ( ""
          , AbstractionExpression
              (Variable "x")
              (ApplicationExpression ve1 ve2)
          )

    -- let x = e in f g
    -- ~~~~~~~~~    ~~~
    it "allows an application in a let body" $
      runParser theParser "let x = letin in two three"
        `shouldBe` Right
          ( ""
          , LetExpression
              (Variable "x")
              ve1
              (ApplicationExpression ve2 ve3)
          )
