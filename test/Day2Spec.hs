{-# LANGUAGE OverloadedLists #-}

module Day2Spec where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import Data.Maybe (isJust)
import qualified Data.Text as T
import Day2 (
  Colour (..),
  Distance (Distance),
  Solution (solution1, solution2),
  colours,
  distance,
  optimalRearrange,
  parse,
  simulation1,
  solve,
  solve1,
  solve2,
  splitAtFirst,
  totalDistance,
  travel,
  zipWhen,
 )
import Test.Hspec (Spec, describe, it, shouldBe, shouldNotBe)
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary, Gen, conjoin, counterexample, elements, forAll, shuffle, vectorOf, (===))
import Test.QuickCheck.Arbitrary (Arbitrary (arbitrary))
import Test.QuickCheck.Property ((==>))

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

instance Arbitrary Colour where
  arbitrary = elements colours

rearrangements :: NonEmpty a -> Gen (NonEmpty a)
rearrangements = fmap N.fromList . shuffle . N.toList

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

  it "distance is not symmetric (ie, it's not a metrics)" $
    distance Orange Violet `shouldNotBe` distance Violet Orange

  it "total distance example 1" $
    totalDistance Red program1 `shouldBe` Distance 11

  it "total distance example 2" $
    totalDistance Red program2 `shouldBe` Distance 30

  it "total distance example 3" $
    totalDistance Red program3 `shouldBe` Distance 35

  it "travel starts at the first supplied waypoint" $
    travel [Blue, Orange, Green, Violet] [Orange, Violet] `shouldBe` Just [Distance 1, Distance 2]

  it "travel fails when the destination is absent" $
    travel [Blue, Orange] [Red] `shouldBe` Nothing

  it "travel fails when the destination is absent (case of same colour of current position)" $
    travel [Blue, Green] [Blue] `shouldBe` Nothing

  it "travel fails when the waypoints run out before all destinations are reached" $
    travel [Blue, Orange] [Orange, Blue] `shouldBe` Nothing

  it "travel fails when the waypoints run out before all destinations are reached (case of same colour of current position)" $
    travel [Blue, Orange] [Orange, Orange] `shouldBe` Nothing

  it "travel uses a new waypoint for a repeated destination" $
    travel [Blue, Orange, Blue, Blue] [Blue, Blue]
      `shouldBe` Just [Distance 2, Distance 1]

  prop "splitAtFirst succeeds exactly when the target occurs in the list" $
    \target values ->
      isJust (splitAtFirst target (values :: [Colour]))
        === (target `elem` values)

  prop "concatenating the split reconstructs the original list" $
    \values ->
      let original = N.toList values :: [Colour]
       in forAll (elements original) $ \target ->
            fmap (uncurry (<>)) (splitAtFirst target original)
              === Just original

  prop "zipWhen a list with itself returns all the content of the list" $
    \as -> (not . null) (as :: [Int]) ==> zipWhen (==) as as === fmap (\a -> Just (a, a)) as

  it "zipWhen positive integers and positive even numbers results in a list with positive even numbers" $
    let
      numbers, evenNumbers :: [Int]
      numbers = [0 .. 100]
      evenNumbers = fmap (2 *) numbers
      f n
        | even n = Just (n, n)
        | otherwise = Nothing
     in
      zipWhen (==) numbers evenNumbers `shouldBe` fmap f numbers

  it "simulation1 moves to the next red for an initial red instruction" $
    simulation1 [Red] `shouldBe` Distance 6

  it "simulation1 moves one step for an initial orange instruction" $
    simulation1 [Orange] `shouldBe` Distance 1

  prop "part 1 agrees with travel along the repeating colour cycle" $
    \destinations -> simulation1 destinations === solve1 destinations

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
    optimalRearrange program4 `shouldBe` program4'

  it "rearrange example 5" $
    optimalRearrange program5 `shouldBe` program5'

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

  prop "no rearrangement travels farther than the optimal order" $
    \destinations ->
      forAll (vectorOf 100 (rearrangements destinations)) $
        \candidates ->
          let optimal = solve2 destinations
           in conjoin
                [ counterexample ("Rearrangement: " <> show candidate) $
                    solve1 candidate <= optimal
                | candidate <- candidates
                ]
