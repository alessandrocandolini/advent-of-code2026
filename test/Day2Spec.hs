{-# LANGUAGE OverloadedLists #-}

module Day2Spec where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import qualified Data.Text as T
import Day2
import Test.Hspec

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

  it "parse example 4" $
    parse rawProgram4 `shouldBe` Right program4

  it "parse example 5" $
    parse rawProgram5 `shouldBe` Right program5

  it "rearrange example 4" $
    rearrange program4 `shouldBe` program4'

  it "rearrange example 5" $
    rearrange program5 `shouldBe` program5'

  it "solve example 1 part 1" $
    fmap solution1 (solve rawProgram1) `shouldBe` Right (Distance 11)

  it "solve example 2 part 1" $
    fmap solution1 (solve rawProgram2) `shouldBe` Right (Distance 30)

  it "solve example 3 part 1" $
    fmap solution1 (solve rawProgram3) `shouldBe` Right (Distance 35)

  it "solve example 4 part 2" $
    fmap solution2 (solve rawProgram4) `shouldBe` Right (Distance 32)

  it "solve example 5 part 2" $
    fmap solution2 (solve rawProgram5) `shouldBe` Right (Distance 33)

  it "solve example 6 part 2" $
    fmap solution2 (solve "groovyyoyo") `shouldBe` Right (Distance 55)

  it "solve example 7 part 2" $
    fmap solution2 (solve "roygbvroygbvroygbv") `shouldBe` Right (Distance 103)
