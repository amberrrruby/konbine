module Main where

import Test.Hspec
import qualified KonbineSpec
import qualified JsonParserSpec
import qualified HMSpec

main :: IO ()
main = hspec $ do
  KonbineSpec.spec
  JsonParserSpec.spec
  HMSpec.spec
