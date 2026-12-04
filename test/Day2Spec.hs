{-# LANGUAGE OverloadedLists #-}

module Day2Spec where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Vector.Generic.Mutable as N
import Day2
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

rawProgram1 :: T.Text
rawProgram1 = "roygbv"

program1 :: NonEmpty Colour
program1 = [Red, Orange, Yellow, Green, Blue, Violet]

rawProgram2 :: T.Text
rawProgram2 = "vbgyor"

program2 :: NonEmpty Colour
program2 = [Violet, Blue, Green, Yellow, Orange, Red]

rawProgram3 :: T.Text
rawProgram3 = "vvvvvv"

nreplicate :: Int -> a -> NonEmpty a
nreplicate n a = a N.:| replicate (n - 1) a

program3 :: NonEmpty Colour
program3 = nreplicate 6 Violet

rawProgram4 :: T.Text
rawProgram4 = "rybryb"

program4 :: NonEmpty Colour
program4 = [Red, Yellow, Blue, Red, Yellow, Blue]

program4' :: NonEmpty Colour
program4' = [Red, Red, Blue, Blue, Yellow, Yellow]

rawProgram5 :: T.Text
rawProgram5 = "vrvbvg"

program5 :: NonEmpty Colour
program5 = [Violet, Red, Violet, Blue, Violet, Green]

program5' :: NonEmpty Colour
program5' = [Red, Violet, Violet, Violet, Blue, Green]

spec :: Spec
spec = describe "Day 2" $ do
  it "distance example 1" $
    distance Red Orange `shouldBe` Distance 1

  it "distance example 2" $
    distance Orange Blue `shouldBe` Distance 3

  it "distance example 3" $
    distance Blue Blue `shouldBe` Distance 6

  it "distance example 4" $
    distance Blue Violet `shouldBe` Distance 1

  it "distance example 5" $
    distance Violet Blue `shouldBe` Distance 5

  it "total distance example 1" $
    totalDistance Red program1 `shouldBe` Distance 11

  it "total distance example 2" $
    totalDistance Red program2 `shouldBe` Distance 30

  it "total distance example 3" $
    totalDistance Red program3 `shouldBe` Distance 35

  it "parse example 1" $
    parse rawProgram1 `shouldBe` Right program1

  it "parse example 2" $
    parse rawProgram2 `shouldBe` Right program2

  it "parse example 3" $
    parse rawProgram3 `shouldBe` Right program3

  it "rearrange example 4" $
    rearrange program4 `shouldBe` program4'

  it "rearrange example 5" $
    rearrange program5 `shouldBe` program5'
