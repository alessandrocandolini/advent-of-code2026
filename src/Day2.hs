{-# LANGUAGE DerivingVia #-}

module Day2 (solve, program, solve1, simulation1, solve2, parse, totalDistance, travel, splitAtFirst, optimalRearrange, distance, Distance (..), Colour (..), Solution (..), colours, zipWhen) where

import Args (Verbosity)
import Control.Applicative ((<|>))
import qualified Control.Monad.Combinators.NonEmpty as NE
import Data.Bifunctor (Bifunctor (first))
import Data.Foldable (fold)
import Data.Foldable1 (fold1)
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import Data.Maybe (catMaybes)
import Data.Ord (Down (Down))
import Data.Semigroup (Sum (..))
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec (MonadParsec (eof), Parsec, errorBundlePretty, runParser)
import Text.Megaparsec.Char (char)

data Solution = Solution
  { solution1 :: Distance
  , solution2 :: Distance
  }
  deriving (Eq, Show)

program :: Verbosity -> T.Text -> IO ()
program _ = print . solve

solve :: T.Text -> Either String Solution
solve = fmap solveBoth . parse
 where
  solveBoth = Solution <$> solve1 <*> solve2

data Colour
  = Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet
  deriving (Eq, Show, Enum, Bounded)

newtype Distance = Distance Int
  deriving (Eq, Show, Ord) via Int
  deriving (Semigroup, Monoid) via (Sum Int)

colours :: [Colour]
colours = [minBound .. maxBound]

distance :: Colour -> Colour -> Distance
distance origin destination = (Distance . normalise) (fromEnum destination - fromEnum origin)
 where
  size = length colours
  normalise n
    | n > 0 = n
    | otherwise = n + size

distances :: Colour -> NonEmpty Colour -> NonEmpty Distance
distances origin destinations = uncurry distance <$> N.zip (origin N.<| destinations) destinations

totalDistance :: Colour -> NonEmpty Colour -> Distance
totalDistance origin = fold1 . distances origin

startingColour :: Colour
startingColour = Red

solve1 :: NonEmpty Colour -> Distance
solve1 = totalDistance startingColour

solve2 :: NonEmpty Colour -> Distance
solve2 = solve1 . optimalRearrange

optimalRearrange :: NonEmpty Colour -> NonEmpty Colour
optimalRearrange = N.sortOn (Down . distance startingColour)

-- Less performant simulation of explicit travelling between waypoints, used as model checking
simulation1 :: NonEmpty Colour -> Distance
simulation1 = fold . fold . travel waypoints
 where
  waypoints = N.fromList (cycle colours)

indexed :: NonEmpty a -> NonEmpty (a, Int)
indexed = flip N.zip (N.iterate (+ 1) 0)

travel :: NonEmpty Colour -> NonEmpty Colour -> Maybe [Distance]
travel waypoints destinations = result
 where
  matches = catMaybes $ zipWhen ((==) . fst) ((N.tail . indexed) waypoints) (N.toList destinations)
  indexes = fmap (snd . fst) matches
  result =
    if length matches == length destinations
      then Just (fmap Distance (zipWith (-) indexes (0 : indexes)))
      else Nothing

zipWhen :: (a -> b -> Bool) -> [a] -> [b] -> [Maybe (a, b)]
zipWhen _ [] _ = []
zipWhen _ _ [] = []
zipWhen p (a : as) (b : bs) =
  if p a b
    then Just (a, b) : zipWhen p as bs
    else Nothing : zipWhen p as (b : bs) -- consume, don't consume b

splitAtFirst :: (Eq a) => a -> [a] -> Maybe ([a], [a])
splitAtFirst _ [] = Nothing
splitAtFirst a (h : t)
  | h == a = Just ([h], t)
  | otherwise = first (h :) <$> splitAtFirst a t

type Parser = Parsec Void T.Text

runParser' :: Parser a -> (T.Text -> Either String a)
runParser' p = first errorBundlePretty . runParser (p <* eof) "Day 2"

parse :: T.Text -> Either String (NonEmpty Colour)
parse = runParser' coloursParser

colourParser :: Parser Colour
colourParser =
  char 'r' $> Red
    <|> char 'o' $> Orange
    <|> char 'y' $> Yellow
    <|> char 'g' $> Green
    <|> char 'b' $> Blue
    <|> char 'v' $> Violet

coloursParser :: Parser (NonEmpty Colour)
coloursParser = NE.some colourParser
