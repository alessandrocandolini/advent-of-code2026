{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ExplicitForAll #-}

module Day2 where

import Args (Verbosity)
import Control.Applicative ((<|>))
import qualified Control.Monad.Combinators.NonEmpty as NE
import Data.Bifunctor (Bifunctor (first))
import Data.Foldable (fold)
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as N
import Data.Ord (Down (Down))
import Data.Semigroup (Sum (..))
import qualified Data.Text as T
import Data.Void (Void)
import Text.Megaparsec (MonadParsec (eof), Parsec, errorBundlePretty, runParser)
import Text.Megaparsec.Char (char)

data Solution = Solution Distance Distance deriving (Eq, Show)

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
colours = enumFrom (toEnum 0)

distance :: Colour -> Colour -> Distance
distance origin destination =
  let
    size = length colours
    normalise n
      | n > 0 && n < size = n
      | otherwise = n + size
   in
    (Distance . normalise) (fromEnum destination - fromEnum origin)

distances :: Colour -> NonEmpty Colour -> NonEmpty Distance
distances origin destinations = uncurry distance <$> N.zip (origin N.<| destinations) destinations

totalDistance :: Colour -> NonEmpty Colour -> Distance
totalDistance origin = fold . distances origin

startingColour :: Colour
startingColour = Red

solve1 :: NonEmpty Colour -> Distance
solve1 = totalDistance startingColour

solve2 :: NonEmpty Colour -> Distance
solve2 = solve1 . rearrange

rearrange :: NonEmpty Colour -> NonEmpty Colour
rearrange = N.sortOn (Down . distance startingColour)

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
