module KonbineSpec (spec) where

import Konbine

import Data.Char (isDigit, isSpace)
import Data.Either (isLeft)
import Test.Hspec

spec :: Spec
spec = do
  describe "consumeChar" $ do
    it "consume a char if char matches, remaining input correctly passed" $
      runParser (consumeChar 'q') "qwerty"
        `shouldBe` Right ("werty", 'q')

    it "does not consume anything if char doesn't match, yields a failure" $
      runParser (consumeChar 'p') "qwerty"
        `shouldSatisfy` isLeft

    it "yields a failure if input is empty" $
      runParser (consumeChar 'r') ""
        `shouldSatisfy` isLeft

  describe "consumeString" $ do
    it "consume the fully-matching prefix, remaining input correctly passed" $
      runParser (consumeString "konbi") "konbineta"
        `shouldBe` Right ("neta", "konbi")

    it "does not consume anything if prefix doesn't match, yields a failure" $
      runParser (consumeString "asdf") "qwerty"
        `shouldSatisfy` isLeft

    it "yields a failure if input is empty" $
      runParser (consumeString "mt") ""
        `shouldSatisfy` isLeft

    it "yields a failure if string matches but shorter than pattern" $
      runParser (consumeString "konbineta") "konbine"
        `shouldSatisfy` isLeft

  describe "consumeZeroOrMoreCharsWhile" $ do
    it "consumes multiple chars that passes a predicate, remaining input correctly passed" $
      runParser (consumeZeroOrMoreCharsWhile (isDigit)) "1234qwer"
        `shouldBe` Right ("qwer", "1234")

    it "consumes zero chars that passes a predicate and doesn't fail, remaining input correctly passed" $
      runParser (consumeZeroOrMoreCharsWhile (isDigit)) "onetwothreefourqwer"
        `shouldBe` Right ("onetwothreefourqwer", "")

    it "treats empty string as none passed and doesn't fail" $
      runParser (consumeZeroOrMoreCharsWhile (isSpace)) ""
        `shouldBe` Right ("", "")

  describe "consumeOneOrMoreCharsWhile" $ do
    it "consumes multiple chars that passes a predicate, remaining input correctly passed" $
      runParser (consumeOneOrMoreCharsWhile (isDigit)) "1234qwer"
        `shouldBe` Right ("qwer", "1234")

    it "consumes zero chars that passes a predicate and fails" $
      runParser (consumeOneOrMoreCharsWhile (isDigit)) "onetwothreefourqwer"
        `shouldSatisfy` isLeft

    it "treats empty string as none passed and fails" $
      runParser (consumeOneOrMoreCharsWhile (isSpace)) ""
        `shouldSatisfy` isLeft

  describe "consumeZeroOrOneCharThat" $ do
    it "consumes a char that passes a predicate, remaining input correctly passed" $
      runParser (consumeZeroOrOneCharThat (isDigit)) "1a"
        `shouldBe` Right ("a", Just '1')

    it "consumes just one char that passes, remaining input correctly passed" $
      runParser (consumeZeroOrOneCharThat (isDigit)) "12345"
        `shouldBe` Right ("2345", Just '1')

    it "consumes no char that passes, remaining input correctly passed" $
      runParser (consumeZeroOrOneCharThat (isDigit)) "qwerty"
        `shouldBe` Right ("qwerty", Nothing)

    it "treats empty string as none passed and doesn't fail" $
      runParser (consumeZeroOrOneCharThat (isSpace)) ""
        `shouldBe` Right ("", Nothing)

  describe "consumeOptionalWhitespace" $ do
    it "consumes prefixed whitespace if exists, remaining input correctly passed" $
      runParser consumeOptionalWhitespace "   x = 1;"
        `shouldBe` Right ("x = 1;", ())

    it "consumes nothing if no whitespace, remaining input correctly passed" $
      runParser consumeOptionalWhitespace "y = 137;"
        `shouldBe` Right ("y = 137;", ())

    it "treats empty string as no spaces and doesn't fail" $
      runParser consumeOptionalWhitespace ""
        `shouldBe` Right ("", ())

  describe "consumeEnforcedWhitespace" $ do
    it "consumes prefixed whitespace if exists, remaining input correctly passed" $
      runParser consumeEnforcedWhitespace "   x = 1;"
        `shouldBe` Right ("x = 1;", ())

    it "fails if no whitespace to consume" $
      runParser consumeEnforcedWhitespace "y = 137;"
        `shouldSatisfy` isLeft

    it "treats empty string as no spaces and fails" $
      runParser consumeEnforcedWhitespace ""
        `shouldSatisfy` isLeft

  -- TODO: I'm lazy
