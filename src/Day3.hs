{-# LANGUAGE DerivingVia #-}

module Day3 where

import Args (Verbosity)
import Control.Applicative ((<|>))
import Control.Comonad (extend, extract)
import Control.Comonad.Traced (Traced, trace, traced)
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

newtype Translation = Translation (Int, Int)
  deriving (Eq, Show)
  deriving (Semigroup, Monoid) via (Sum Int, Sum Int)

newtype Dilation = Dilation Word
  deriving (Eq, Show) via Word
  deriving (Semigroup, Monoid) via (Product Word)

data Similarity = Similarity
  { translation :: Translation
  , dilation :: Dilation
  }
  deriving (Eq, Show)

scalePoint :: Dilation -> Translation -> Translation
scalePoint (Dilation s) = Translation . bimap f f . unwrap
 where
  unwrap (Translation p) = p
  f = (*) (fromIntegral s)

instance Semigroup Similarity where
  -- semidirect product (ie, dilation dilates the translation)
  (Similarity p s) <> (Similarity q t) = Similarity (p <> scalePoint s q) (s <> t)

instance Monoid Similarity where
  mempty = Similarity mempty mempty

data Vertices a = Vertices {topLeft :: a, topRight :: a, bottomLeft :: a, bottomRight :: a} deriving (Eq, Show)

type Space a = Traced Similarity a

shiftRight :: Similarity
shiftRight = Similarity (Translation (1, 0)) mempty

shiftUp :: Similarity
shiftUp = Similarity (Translation (0, 1)) mempty

dilate :: Word -> Similarity
dilate scale = Similarity mempty (Dilation scale)

unitSquare :: Space a -> Vertices a
unitSquare w =
  Vertices
    { topLeft = extract w
    , topRight = trace shiftRight w
    , bottomLeft = trace shiftUp w
    , bottomRight = trace (shiftUp <> shiftRight) w
    }

-- a parameterised representation of the orbit of the unit square
-- extends in general produces the orbit of a pattern
orbit :: Space a -> Space (Vertices a)
orbit = extend unitSquare

experiments :: (Monoid m, Functor f) => Traced m a -> f m -> f a
experiments w = fmap (`trace` w)

-- Used to "observe" an orbit (extend p is the orbit of the "canonical" pattern)
observe :: (Monoid m, Functor f) => (Traced m a -> b) -> Traced m a -> f m -> f b
observe p = experiments . extend p

coordinates :: Space Translation
coordinates = traced translation

coordinatesWithContent :: Space a -> Space (Translation, a)
coordinatesWithContent w = (,) <$> coordinates <*> w

data Grid a = Grid
  { width :: Int
  , height :: Int
  , cells :: Vector a
  }
  deriving (Eq, Show)

data GridError = InconsistentGrid deriving (Eq, Show, Ord)

fromNestedList :: [[a]] -> Either GridError (Grid a)
fromNestedList as = undefined

hasVerticesEqualTo :: (Eq a) => a -> Vertices a -> Bool
hasVerticesEqualTo a v = topLeft v == a && topRight v == a && bottomLeft v == a && bottomRight v == a

data Tile = Tree | Ground deriving (Eq, Show)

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
