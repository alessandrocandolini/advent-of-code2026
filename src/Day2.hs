{-# LANGUAGE DerivingVia #-}

module Day2 (solve, program, solve1, simulation1, solve2, parse, totalDistance, travel, splitAtFirst, optimalRearrange, distance, Distance (..), Colour (..), Solution (..), colours) where

import Args (Verbosity)
import Control.Applicative ((<|>))
import qualified Control.Monad.Combinators.NonEmpty as NE
import Data.Bifunctor (Bifunctor (first))
import Data.Foldable (fold)
import Data.Foldable1 (fold1)
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import Data.Maybe (fromMaybe)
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

simulation1 :: NonEmpty Colour -> Distance
simulation1 = fold . fold . travel waypoints
 where
  waypoints = N.fromList (cycle colours)

-- The first waypoint is the current position; every instruction moves forward.
travel :: NonEmpty Colour -> NonEmpty Colour -> Maybe [Distance]
travel waypoints destinations = go (N.tail waypoints) (N.toList destinations)
 where
  go _ [] = Just []
  go remaining (destination : rest) = do
    (prefix, suffix) <- splitAtFirst destination remaining
    (Distance (length prefix) :) <$> go suffix rest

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
