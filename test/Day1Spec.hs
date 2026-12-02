{-# LANGUAGE QuasiQuotes #-}

module Day1Spec where

import qualified Data.Text as T
import qualified Data.Text.IO as T
import Day1
import NeatInterpolation (trimming)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.QuickCheck

rawInput :: T.Text
rawInput =
  [trimming|
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
|]

exampleInput :: [ContainerId]
exampleInput =
  ContainerId
    <$> [ 57
        , 57
        , 55
        , 57
        , 76
        , 78
        , 57
        , 45
        , 43
        , 78
        , 43
        , 76
        , 43
        , 78
        , 57
        , 45
        , 57
        , 76
        , 43
        , 43
        , 76
        ]

spec :: Spec
spec = describe "Day 1" $ do
  it "parse can parse example input" $
    parse rawInput `shouldBe` Right exampleInput

  it "extract top 3 most frequent elements" $
    (mostFrequent 3 . frequencies) exampleInput
      `shouldBe` [ (ContainerId 57, Frequency 6)
                 , (ContainerId 43, Frequency 5)
                 , (ContainerId 76, Frequency 4)
                 ]

  it "extract top 3 less frequent elements" $
    (lessFrequent 3 . frequencies) exampleInput
      `shouldBe` [ (ContainerId 55, Frequency 1)
                 , (ContainerId 45, Frequency 2)
                 , (ContainerId 78, Frequency 3)
                 ]

  it "solve1" $
    solve1 3 exampleInput `shouldBe` (ContainerId 186276)

  it "solve2" $
    solve2 3 exampleInput `shouldBe` (ContainerId 193050)

  it "solve" $
    solve rawInput `shouldBe` Right (Solution (ContainerId 186276) (ContainerId 193050))
