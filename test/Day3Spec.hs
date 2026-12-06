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

instance Arbitrary Translation where
  arbitrary = Translation <$> ((,) <$> choose bounds <*> choose bounds)
   where
    bounds = (-upperBound, upperBound)
    upperBound = 10

instance Arbitrary Dilation where
  arbitrary = Dilation <$> choose (1, 10)

instance Arbitrary Similarity where
  arbitrary = Similarity <$> arbitrary <*> arbitrary

spec :: Spec
spec = describe "Day 3" $ do
  testLaws @Similarity [monoidLaws]

  it "semidirect product example 1" $
    Similarity (Translation (1, 1)) (Dilation 1) <> Similarity (Translation (0, 0)) (Dilation 2) `shouldBe` Similarity (Translation (1, 1)) (Dilation 2)

  it "observe relative coordinates of vertices (without scaling)" $
    unitSquare (coordinates (Point 0 0))
      `shouldBe` Vertices
        { topLeft = Point 0 0
        , topRight = Point 1 0
        , bottomLeft = Point 0 1
        , bottomRight = Point 1 1
        }

  it "observe a subset of the orbit" $
    observe unitSquare (coordinates (Point 0 0)) [mempty, shiftRight, dilate 2, dilate 3 <> shiftRight]
      `shouldBe` [ Vertices
                     (Point 0 0)
                     (Point 1 0)
                     (Point 0 1)
                     (Point 1 1)
                 , Vertices
                     (Point 1 0)
                     (Point 2 0)
                     (Point 1 1)
                     (Point 2 1)
                 , Vertices
                     (Point 0 0)
                     (Point 2 0)
                     (Point 0 2)
                     (Point 2 2)
                 , Vertices
                     (Point 3 0)
                     (Point 6 0)
                     (Point 3 3)
                     (Point 6 3)
                 ]

  it "admissibleSimilarities counter" $
    length (admissibleSimilarities 5 5) `shouldBe` 30

  it "observations" $
    observations 2 2 (Point 0 0) (pure Tree)
      `shouldBe` [ Vertices
                     (Point 0 0, Tree)
                     (Point 1 0, Tree)
                     (Point 0 1, Tree)
                     (Point 1 1, Tree)
                 ]
