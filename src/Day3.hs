{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingVia #-}

module Day3 where

import Args (Verbosity)
import Control.Applicative ((<|>))
import Control.Comonad (extend, extract)
import Control.Comonad.Traced (Traced, trace, traced)
import Data.Bifunctor (Bifunctor (bimap), first)
import Data.Functor (($>))
import Data.Maybe (mapMaybe)
import Data.Semigroup (Product (..), Sum (..), mtimesDefault)
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V
import Text.Megaparsec (Parsec, ShowErrorComponent (showErrorComponent), customFailure, eof, errorBundlePretty, runParser, sepEndBy, some)
import Text.Megaparsec.Char (char, newline)
import Text.Megaparsec.Stream (Stream)

data Solution = Solution
  { solution1 :: Int
  , solution2 :: Int
  }
  deriving (Eq, Show)

program :: Verbosity -> T.Text -> IO ()
program _ = print . solve

solve :: T.Text -> Either String Solution
solve = fmap solveBoth . parse
 where
  solveBoth = Solution <$> solve1 <*> solve2

data Point = Point Int Int deriving (Eq, Show)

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

dilateTranslation :: Dilation -> Translation -> Translation
dilateTranslation (Dilation s) = Translation . bimap f f . unwrap
 where
  unwrap (Translation p) = p
  f = (*) (fromIntegral s)

instance Semigroup Similarity where
  -- non-commutative semidirect product (ie, dilation dilates the translation)
  (Similarity p s) <> (Similarity q t) = Similarity (p <> dilateTranslation s q) (s <> t)

instance Monoid Similarity where
  mempty = Similarity mempty mempty

data Vertices a = Vertices {topLeft :: a, topRight :: a, bottomLeft :: a, bottomRight :: a} deriving (Eq, Show, Functor, Foldable, Traversable)

type Space a = Traced Similarity a

shiftRight :: Similarity
shiftRight = Similarity (Translation (1, 0)) mempty

shiftDown :: Similarity
shiftDown = Similarity (Translation (0, 1)) mempty

dilate :: Word -> Similarity
dilate scale = Similarity mempty (Dilation scale)

unitSquare :: Space a -> Vertices a
unitSquare w =
  Vertices
    { topLeft = extract w
    , topRight = trace shiftRight w
    , bottomLeft = trace shiftDown w
    , bottomRight = trace (shiftDown <> shiftRight) w
    }

experiments :: (Monoid m, Functor f) => Traced m a -> f m -> f a
experiments w = fmap (`trace` w)

-- Used to "observe" an orbit (extend p is the orbit of the "canonical" pattern)
observe :: (Monoid m, Functor f) => (Traced m a -> b) -> Traced m a -> f m -> f b
observe p = experiments . orbit
 where
  orbit = extend p

coordinates :: Space Point
coordinates = traced (atOrigin . translation)
 where
  atOrigin (Translation (a, b)) = Point a b

coordinatesWithContent :: Space a -> Space (a, Point)
coordinatesWithContent w = (,) <$> w <*> coordinates

newtype Width = Width Word deriving (Eq, Show, Num) via Word

newtype Height = Height Word deriving (Eq, Show, Num) via Word

admissibleSimilarities :: Width -> Height -> [Similarity]
admissibleSimilarities (Width 0) _ = []
admissibleSimilarities _ (Height 0) = []
admissibleSimilarities (Width w) (Height h) =
  do
    s <- [1 .. min w h - 1]
    x <- [0 .. w - 1 - s]
    y <- [0 .. h - 1 - s]
    pure $ mtimesDefault x shiftRight <> mtimesDefault y shiftDown <> dilate s

observations :: Width -> Height -> Space a -> [Vertices a]
observations w h s = observe unitSquare s (admissibleSimilarities w h)

data Grid a = Grid
  { width :: Width
  , height :: Height
  , cells :: Vector a
  }
  deriving (Eq, Show)

data GridError = InconsistentGrid deriving (Eq, Show, Ord)

lookupPoint :: Grid a -> Point -> Maybe a
lookupPoint (Grid (Width w) (Height h) underlying) (Point a b)
  | 0 <= a && fromIntegral a < w && 0 <= b && fromIntegral b < h = underlying V.!? (b * fromIntegral w + a)
  | otherwise = Nothing

fromGrid :: Grid a -> Space (Maybe a)
fromGrid grid = lookupPoint grid <$> coordinates

fromNestedList :: [[a]] -> Either GridError (Grid a)
fromNestedList [] = Right (Grid 0 0 V.empty)
fromNestedList [[]] = Right (Grid 0 0 V.empty)
fromNestedList rows@(row : rest)
  | w > 0 && all ((== w) . length) rest =
      Right $
        Grid
          (Width (fromIntegral w))
          (Height (fromIntegral (length rows)))
          (V.fromList (concat rows))
  | otherwise = Left InconsistentGrid
 where
  w = length row

collectVertices :: Vertices (Maybe a, Point) -> Maybe (Vertices (a, Point))
collectVertices = traverse (\(ma, p) -> (\a -> (a, p)) <$> ma)

matchingSquares :: (Eq a) => a -> Grid a -> [Vertices (a, Point)]
matchingSquares target grid =
  filter (hasVerticesEqualTo ((== target) . fst)) $
    mapMaybe collectVertices $
      observe unitSquare (coordinatesWithContent (fromGrid grid)) (admissibleSimilarities (width grid) (height grid))

hasVerticesEqualTo :: (a -> Bool) -> Vertices a -> Bool
hasVerticesEqualTo p v = p (topLeft v) && p (topRight v) && p (bottomLeft v) && p (bottomRight v)

solve1 :: Grid Tile -> Int
solve1 = length . matchingSquares Tree

solve2 :: Grid Tile -> Int
solve2 = solve1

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
