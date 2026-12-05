{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Day3Spec where

import Control.Applicative.Combinators (choice)
import Control.Comonad.Traced (traced)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Day3
import NeatInterpolation (trimming)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.Hspec.QuickCheck.Classes (testLaws)
import Test.QuickCheck
import Test.QuickCheck.Classes (monoidLaws)

example1 :: T.Text
example1 =
  [trimming|
#...#
.....
.....
.....
#...#
|]

instance Arbitrary Point where
  arbitrary = point <$> choose bounds <*> choose bounds
   where
    bounds = (-upperBound, upperBound)
    upperBound = 10

instance Arbitrary Scale where
  arbitrary = Scale <$> choose (1, 10)

instance Arbitrary Transform where
  arbitrary = Transform <$> arbitrary <*> arbitrary

spec :: Spec
spec = describe "Day 3" $ do
  testLaws @Transform [monoidLaws]

  it "semidirect product example 1" $
    Transform (Point (1, 1)) (Scale 1) <> Transform (Point (0, 0)) (Scale 2) `shouldBe` Transform (Point (1, 1)) (Scale 2)

  it "observe relative coordinates of vertices (without scaling)" $
    vertices coordinates
      `shouldBe` Vertices
        { topLeft = point 0 0
        , topRight = point 1 0
        , bottomLeft = point 0 1
        , bottomRight = point 1 1
        }
