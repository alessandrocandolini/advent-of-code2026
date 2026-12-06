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
    unitSquare coordinates
      `shouldBe` Vertices
        { topLeft = Translation (0, 0)
        , topRight = Translation (1, 0)
        , bottomLeft = Translation (0, 1)
        , bottomRight = Translation (1, 1)
        }

  it "observe a subset of the orbit" $
    observation unitSquare coordinates [mempty, shiftRight, dilate 2, dilate 3 <> shiftRight]
      `shouldBe` [ Vertices
                     (Translation (0, 0))
                     (Translation (1, 0))
                     (Translation (0, 1))
                     (Translation (1, 1))
                 , Vertices
                     (Translation (1, 0))
                     (Translation (2, 0))
                     (Translation (1, 1))
                     (Translation (2, 1))
                 , Vertices
                     (Translation (0, 0))
                     (Translation (2, 0))
                     (Translation (0, 2))
                     (Translation (2, 2))
                 , Vertices
                     (Translation (3, 0))
                     (Translation (6, 0))
                     (Translation (3, 3))
                     (Translation (6, 3))
                 ]
