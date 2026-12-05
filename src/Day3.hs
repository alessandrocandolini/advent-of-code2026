{-# LANGUAGE DerivingVia #-}

module Day3 where

import Args (Verbosity)
import Control.Applicative ((<|>))
import Control.Comonad.Traced (Traced)
import Data.Bifunctor (Bifunctor (bimap), first)
import Data.Functor (($>))
import Data.Semigroup (Product (..), Sum (..))
import qualified Data.Text as T
import Data.Vector (Vector)
import Text.Megaparsec (Parsec, ShowErrorComponent (showErrorComponent), customFailure, eof, errorBundlePretty, runParser, sepEndBy, some)
import Text.Megaparsec.Char (char, newline)
import Text.Megaparsec.Stream (Stream)

data Solution = Solution deriving (Eq, Show)

program :: Verbosity -> T.Text -> IO ()
program _ = print . (solve :: T.Text -> Either () Solution)

solve :: T.Text -> Either a Solution
solve = const (Right Solution)

newtype Point = Point {unpoint :: (Int, Int)}
  deriving (Eq, Show)
  deriving (Semigroup, Monoid) via (Sum Int, Sum Int)

point :: Int -> Int -> Point
point = curry Point

newtype Scale = Scale Word
  deriving (Eq, Show) via Word
  deriving (Semigroup, Monoid) via (Product Word)

scalePoint :: Scale -> Point -> Point
scalePoint (Scale s) = Point . bimap f f . unpoint
 where
  f = (*) (fromIntegral s)

data Transform = Transform
  { shift :: Point
  , zoom :: Scale
  }
  deriving (Eq, Show)

instance Semigroup Transform where
  -- semidirect product
  (Transform p s) <> (Transform q t) = Transform (p <> scalePoint s q) (s <> t)

instance Monoid Transform where
  mempty = Transform mempty mempty

data Grid a = Grid
  { width :: Int
  , height :: Int
  , cells :: Vector a
  }
  deriving (Eq, Show)

type Space a = Traced Transform a

data GridError = InconsistentGrid deriving (Eq, Show, Ord)

fromNestedList :: [[a]] -> Either GridError (Grid a)
fromNestedList as = undefined

allSquares :: Grid a -> [Square a]
allSquares = undefined

data Square a = Square {vertices :: Vertices a, size :: Int} deriving (Eq, Show)

data Vertices a = Vertices {topLeft :: a, topRight :: a, bottomLeft :: a, bottomRight :: a} deriving (Eq, Show)

hasVerticesEqualTo :: (Eq a) => a -> Vertices a -> Bool
hasVerticesEqualTo a v = topLeft v == a && topRight v == a && bottomLeft v == a && bottomRight v == a

countSquaresWithVerticesEqualTo :: (Eq a) => a -> Grid a -> Int
countSquaresWithVerticesEqualTo a = length . filter (hasVerticesEqualTo a) . fmap vertices . allSquares

data Tile = Tree | Ground deriving (Eq, Show)

solve1 :: Grid Tile -> Int
solve1 = countSquaresWithVerticesEqualTo Tree

type Parser = Parsec GridError T.Text

instance ShowErrorComponent GridError where
  showErrorComponent InconsistentGrid = "Inconsistent grid size"

runParser' :: Parser a -> (T.Text -> Either String a)
runParser' p = first errorBundlePretty . runParser (p <* eof) "Day 3"

parse :: T.Text -> Either String (Grid Tile)
parse = runParser' gridParser

tileParser :: Parser Tile
tileParser =
  char '.' $> Ground
    <|> char '#' $> Tree

rowParser :: Parser [Tile]
rowParser = some tileParser

elementsParser :: Parser [[Tile]]
elementsParser = sepEndBy rowParser newline

emap :: (ShowErrorComponent e, Stream t) => (a -> Either e b) -> Parsec e t a -> Parsec e t b
emap f = (=<<) $ \a -> case f a of
  (Left e) -> customFailure e
  (Right r) -> pure r

gridParser :: Parsec GridError T.Text (Grid Tile)
gridParser = emap fromNestedList elementsParser
