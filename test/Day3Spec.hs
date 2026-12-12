{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TypeApplications #-}

module Day3Spec where

import Control.Applicative.Combinators (choice)
import Control.Comonad (extend)
import Control.Comonad.Traced (trace, traced)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Vector as V
import Day3
import NeatInterpolation (trimming)
import Test.Hspec
import Test.Hspec.QuickCheck
import Test.Hspec.QuickCheck.Classes (testLaws)
import Test.QuickCheck
import Test.QuickCheck.Classes (monoidLaws)

rawExample1 :: T.Text
rawExample1 =
  [trimming|
#...#
.....
.....
.....
#...#
|]

example1 :: Grid Tile
example1 =
  Grid 5 5 $
    V.fromList
      [ Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      ]

rawExample2 :: T.Text
rawExample2 =
  [trimming|
.#..#
.....
.....
.#..#
.....
|]

example2 :: Grid Tile
example2 =
  Grid 5 5 $
    V.fromList
      [ Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      ]

rawExample3 :: T.Text
rawExample3 =
  [trimming|
.....
.....
.##..
.##..
.....
|]

example3 :: Grid Tile
example3 =
  Grid 5 5 $
    V.fromList
      [ Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      ]

rawExample4 :: T.Text
rawExample4 =
  [trimming|
#.###
.##.#
##.##
.#.#.
.##.#
|]

example4 :: Grid Tile
example4 =
  Grid 5 5 $
    V.fromList
      [ Tree
      , Ground
      , Tree
      , Tree
      , Tree
      , Ground
      , Tree
      , Tree
      , Ground
      , Tree
      , Tree
      , Tree
      , Ground
      , Tree
      , Tree
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      , Tree
      ]

rawExample5 :: T.Text
rawExample5 =
  [trimming|
#..#
.##.
.##.
#..#
|]

example5 :: Grid Tile
example5 =
  Grid 4 4 $
    V.fromList
      [ Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Tree
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      ]

rawExample6 :: T.Text
rawExample6 =
  [trimming|
#...#
.....
..#.#
.....
#.#.#
|]

example6 :: Grid Tile
example6 =
  Grid 5 5 $
    V.fromList
      [ Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Tree
      ]

rawExample7 :: T.Text
rawExample7 =
  [trimming|
#...#..
.......
..#...#
.......
#...#..
.......
..#...#
|]

example7 :: Grid Tile
example7 =
  Grid 7 7 $
    V.fromList
      [ Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      ]

rawExample8 :: T.Text
rawExample8 =
  [trimming|
.##..
.##.#
.....
#.##.
..##.
|]

example8 :: Grid Tile
example8 =
  Grid 5 5 $
    V.fromList
      [ Ground
      , Tree
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Tree
      , Ground
      ]

rawExample9 :: T.Text
rawExample9 =
  [trimming|
#.#.#
.....
#.#.#
.....
#.#.#
|]

example9 :: Grid Tile
example9 =
  Grid 5 5 $
    V.fromList
      [ Tree
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Tree
      , Ground
      , Tree
      ]

rawExample10 :: T.Text
rawExample10 =
  [trimming|
#####
#####
#####
#####
#####
|]

example10 :: Grid Tile
example10 =
  Grid 5 5 $
    V.fromList
      [ Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      ]

rawExample11 :: T.Text
rawExample11 =
  [trimming|
.#...
....#
.....
#....
...#.
|]

example11 :: Grid Tile
example11 =
  Grid 5 5 $
    V.fromList
      [ Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      ]

rawExample12 :: T.Text
rawExample12 =
  [trimming|
..#..
.....
#...#
.....
..#..
|]

example12 :: Grid Tile
example12 =
  Grid 5 5 $
    V.fromList
      [ Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      ]

rawExample13 :: T.Text
rawExample13 =
  [trimming|
....#..
.......
#......
.......
......#
.......
..#....
|]

example13 :: Grid Tile
example13 =
  Grid 7 7 $
    V.fromList
      [ Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      ]

rawExample14 :: T.Text
rawExample14 =
  [trimming|
#..#..#
.......
.......
#..#..#
.......
.......
#..#..#
|]

example14 :: Grid Tile
example14 =
  Grid 7 7 $
    V.fromList
      [ Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Tree
      ]

rawExample15 :: T.Text
rawExample15 =
  [trimming|
..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
|]

example15 :: Grid Tile
example15 =
  Grid 7 7 $
    V.fromList
      [ Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Ground
      , Tree
      , Ground
      , Ground
      ]

rawExample16 :: T.Text
rawExample16 =
  [trimming|
#######
#######
#######
#######
#######
#######
#######
|]

example16 :: Grid Tile
example16 =
  Grid 7 7 $
    V.fromList
      [ Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      , Tree
      ]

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
        { topLeft = Point 0 0
        , topRight = Point 1 0
        , bottomLeft = Point 0 1
        , bottomRight = Point 1 1
        }

  it "observe a subset of the orbit" $
    -- (Trace m a -> b) -> Trace m a -> m
    trace shiftRight (extend unitSquare coordinates)
      `shouldBe` Vertices
        (Point 1 0)
        (Point 2 0)
        (Point 1 1)
        (Point 2 1)

  it "observe a subset of the orbit" $
    observe unitSquare coordinates [mempty, shiftRight, dilate 2, dilate 3 <> shiftRight]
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
    observations 2 2 (coordinatesWithContent (pure Tree))
      `shouldBe` [ Vertices
                     (Tree, Point 0 0)
                     (Tree, Point 1 0)
                     (Tree, Point 0 1)
                     (Tree, Point 1 1)
                 ]

  describe "fromNestedList" $ do
    it "normalises both empty representations to a 0x0 grid" $ do
      fromNestedList @Int [] `shouldBe` Right (Grid 0 0 V.empty)
      fromNestedList @Int [[]] `shouldBe` Right (Grid 0 0 V.empty)

    it "rejects multiple empty rows" $ do
      fromNestedList @Int [[], []] `shouldBe` Left InconsistentGrid
      fromNestedList @Int [[], [], []] `shouldBe` Left InconsistentGrid

    it "rejects unequal row lengths, including mixed empty and nonempty rows" $ do
      fromNestedList @Int [[1, 2], [3]] `shouldBe` Left InconsistentGrid
      fromNestedList @Int [[], [1]] `shouldBe` Left InconsistentGrid
      fromNestedList @Int [[1], []] `shouldBe` Left InconsistentGrid

    it "preserves dimensions and row order for a rectangular grid" $
      fromNestedList @Int [[1, 2, 3], [4, 5, 6]]
        `shouldBe` Right (Grid 3 2 (V.fromList [1, 2, 3, 4, 5, 6]))

  describe "parse" $ do
    it "parses example 1" $
      parse rawExample1 `shouldBe` Right example1

    it "parses example 2" $
      parse rawExample2 `shouldBe` Right example2

    it "parses example 3" $
      parse rawExample3 `shouldBe` Right example3

    it "parses example 4" $
      parse rawExample4 `shouldBe` Right example4

    it "parses example 5" $
      parse rawExample5 `shouldBe` Right example5

    it "parses example 6" $
      parse rawExample6 `shouldBe` Right example6

    it "parses example 7" $
      parse rawExample7 `shouldBe` Right example7

    it "parses example 8" $
      parse rawExample8 `shouldBe` Right example8

    it "parses example 9" $
      parse rawExample9 `shouldBe` Right example9

    it "parses example 10" $
      parse rawExample10 `shouldBe` Right example10

    it "parses example 11" $
      parse rawExample11 `shouldBe` Right example11

    it "parses example 12" $
      parse rawExample12 `shouldBe` Right example12

    it "parses example 13" $
      parse rawExample13 `shouldBe` Right example13

    it "parses example 14" $
      parse rawExample14 `shouldBe` Right example14

    it "parses example 15" $
      parse rawExample15 `shouldBe` Right example15

    it "parses example 16" $
      parse rawExample16 `shouldBe` Right example16

  describe "matchingSquares" $ do
    it "finds no squares in an empty grid" $
      matchingSquares Tree (Grid 0 0 V.empty) `shouldBe` []

    it "extracts the tree squares and their corners from example 1" $
      matchingSquares Tree example1
        `shouldMatchList` [ Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 4 0)
                              (Tree, Point 0 4)
                              (Tree, Point 4 4)
                          ]

    it "extracts the tree squares and their corners from example 2" $
      matchingSquares Tree example2
        `shouldMatchList` [ Vertices
                              (Tree, Point 1 0)
                              (Tree, Point 4 0)
                              (Tree, Point 1 3)
                              (Tree, Point 4 3)
                          ]

    it "extracts the tree squares and their corners from example 3" $
      matchingSquares Tree example3
        `shouldMatchList` [ Vertices
                              (Tree, Point 1 2)
                              (Tree, Point 2 2)
                              (Tree, Point 1 3)
                              (Tree, Point 2 3)
                          ]

    it "extracts the tree squares and their corners from example 4" $
      matchingSquares Tree example4
        `shouldMatchList` [ Vertices
                              (Tree, Point 1 1)
                              (Tree, Point 4 1)
                              (Tree, Point 1 4)
                              (Tree, Point 4 4)
                          ]

    it "extracts the tree squares and their corners from example 5" $
      matchingSquares Tree example5
        `shouldMatchList` [ Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 3 0)
                              (Tree, Point 0 3)
                              (Tree, Point 3 3)
                          , Vertices
                              (Tree, Point 1 1)
                              (Tree, Point 2 1)
                              (Tree, Point 1 2)
                              (Tree, Point 2 2)
                          ]

    it "extracts the tree squares and their corners from example 6" $
      matchingSquares Tree example6
        `shouldMatchList` [ Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 4 0)
                              (Tree, Point 0 4)
                              (Tree, Point 4 4)
                          , Vertices
                              (Tree, Point 2 2)
                              (Tree, Point 4 2)
                              (Tree, Point 2 4)
                              (Tree, Point 4 4)
                          ]

    it "extracts the tree squares and their corners from example 7" $
      matchingSquares Tree example7
        `shouldMatchList` [ Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 4 0)
                              (Tree, Point 0 4)
                              (Tree, Point 4 4)
                          , Vertices
                              (Tree, Point 2 2)
                              (Tree, Point 6 2)
                              (Tree, Point 2 6)
                              (Tree, Point 6 6)
                          ]

    it "extracts the tree squares and their corners from example 8" $
      matchingSquares Tree example8
        `shouldMatchList` [ Vertices
                              (Tree, Point 1 0)
                              (Tree, Point 2 0)
                              (Tree, Point 1 1)
                              (Tree, Point 2 1)
                          , Vertices
                              (Tree, Point 2 3)
                              (Tree, Point 3 3)
                              (Tree, Point 2 4)
                              (Tree, Point 3 4)
                          ]

    it "extracts the tree squares and their corners from example 9" $
      matchingSquares Tree example9
        `shouldMatchList` [ Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 2 0)
                              (Tree, Point 0 2)
                              (Tree, Point 2 2)
                          , Vertices
                              (Tree, Point 0 0)
                              (Tree, Point 4 0)
                              (Tree, Point 0 4)
                              (Tree, Point 4 4)
                          , Vertices
                              (Tree, Point 0 2)
                              (Tree, Point 2 2)
                              (Tree, Point 0 4)
                              (Tree, Point 2 4)
                          , Vertices
                              (Tree, Point 2 0)
                              (Tree, Point 4 0)
                              (Tree, Point 2 2)
                              (Tree, Point 4 2)
                          , Vertices
                              (Tree, Point 2 2)
                              (Tree, Point 4 2)
                              (Tree, Point 2 4)
                              (Tree, Point 4 4)
                          ]

    it "finds 30 tree squares in example 10" $
      length (matchingSquares Tree example10) `shouldBe` 30

  describe "solve1" $ do
    it "counts the squares in example 1" $
      solve1 example1 `shouldBe` 1

    it "counts the squares in example 2" $
      solve1 example2 `shouldBe` 1

    it "counts the squares in example 3" $
      solve1 example3 `shouldBe` 1

    it "counts the squares in example 4" $
      solve1 example4 `shouldBe` 1

    it "counts the squares in example 5" $
      solve1 example5 `shouldBe` 2

    it "counts the squares in example 6" $
      solve1 example6 `shouldBe` 2

    it "counts the squares in example 7" $
      solve1 example7 `shouldBe` 2

    it "counts the squares in example 8" $
      solve1 example8 `shouldBe` 2

    it "counts the squares in example 9" $
      solve1 example9 `shouldBe` 5

    it "counts the squares in example 10" $
      solve1 example10 `shouldBe` 30

  describe "solve" $ do
    it "solves example 1 from text" $
      solve rawExample1 `shouldBe` Right (Solution 1 1)

    it "solves example 2 from text" $
      solve rawExample2 `shouldBe` Right (Solution 1 1)

    it "solves example 3 from text" $
      solve rawExample3 `shouldBe` Right (Solution 1 1)

    xit "solves example 4 from text" $
      solve rawExample4 `shouldBe` Right (Solution 1 5)

    it "solves example 5 from text" $
      solve rawExample5 `shouldBe` Right (Solution 2 2)

    it "solves example 6 from text" $
      solve rawExample6 `shouldBe` Right (Solution 2 2)

    xit "solves example 7 from text" $
      solve rawExample7 `shouldBe` Right (Solution 2 4)

    xit "solves example 8 from text" $
      solve rawExample8 `shouldBe` Right (Solution 2 3)

    xit "solves example 9 from text" $
      solve rawExample9 `shouldBe` Right (Solution 5 6)

    xit "solves example 10 from text" $
      solve rawExample10 `shouldBe` Right (Solution 30 50)

    xit "solves example 11 from text" $
      solve rawExample11 `shouldBe` Right (Solution 0 1)

    xit "solves example 12 from text" $
      solve rawExample12 `shouldBe` Right (Solution 0 1)

    xit "solves example 13 from text" $
      solve rawExample13 `shouldBe` Right (Solution 0 1)

    xit "solves example 14 from text" $
      solve rawExample14 `shouldBe` Right (Solution 5 6)

    xit "solves example 15 from text" $
      solve rawExample15 `shouldBe` Right (Solution 0 6)

    xit "solves example 16 from text" $
      solve rawExample16 `shouldBe` Right (Solution 91 196)

  describe "solve2" $ do
    it "counts squares at any rotation in example 1" $
      solve2 example1 `shouldBe` 1

    xit "counts squares at any rotation in example 11" $
      solve2 example11 `shouldBe` 1

    xit "counts squares at any rotation in example 12" $
      solve2 example12 `shouldBe` 1

    xit "counts squares at any rotation in example 13" $
      solve2 example13 `shouldBe` 1

    xit "counts squares at any rotation in example 14" $
      solve2 example14 `shouldBe` 6

    xit "counts squares at any rotation in example 15" $
      solve2 example15 `shouldBe` 6

    xit "counts squares at any rotation in example 4" $
      solve2 example4 `shouldBe` 5

    xit "counts squares at any rotation in example 16" $
      solve2 example16 `shouldBe` 196
