{-# LANGUAGE DerivingVia #-}

module Day1 where

import Args (Verbosity)
import Data.Bifunctor (first)
import Data.Coerce (Coercible)
import Data.List (sortOn)
import Data.Ord (Down (Down))
import Data.Semigroup (Product (Product), Sum (Sum))
import qualified Data.Text as T
import Data.Void (Void)
import IntLike.Map (IntLikeMap)
import qualified IntLike.Map as L
import Text.Megaparsec (Parsec, errorBundlePretty, runParser, sepEndBy1)
import Text.Megaparsec.Char (newline)
import Text.Megaparsec.Char.Lexer (decimal)

data Solution = Solution {solution1 :: ContainerId, solution2 :: ContainerId} deriving (Eq, Show)

program :: Verbosity -> T.Text -> IO ()
program _ = print . solve

solve :: T.Text -> Either String Solution
solve = fmap solveBoth . parse
 where
  solveBoth = Solution <$> solve1 3 <*> solve2 3

newtype ContainerId = ContainerId Int
  deriving (Eq, Show) via Int
  deriving (Semigroup, Monoid) via (Product Int)

newtype Frequency = Frequency Int
  deriving (Eq, Ord, Show) via Int
  deriving (Semigroup) via (Sum Int)

frequencies :: (Coercible a Int) => [a] -> IntLikeMap a Frequency
frequencies = L.fromListWith (<>) . fmap (\a -> (a, Frequency 1))

mostFrequent :: (Coercible a Int) => Int -> IntLikeMap a Frequency -> [(a, Frequency)]
mostFrequent n = take n . sortOn (Down . snd) . L.toList

lessFrequent :: (Coercible a Int) => Int -> IntLikeMap a Frequency -> [(a, Frequency)]
lessFrequent n = take n . sortOn snd . L.toList

solve1 :: (Coercible a Int, Monoid a) => Int -> [a] -> a
solve1 n = foldMap fst . mostFrequent n . frequencies

solve2 :: (Coercible a Int, Monoid a) => Int -> [a] -> a
solve2 n = foldMap fst . lessFrequent n . frequencies

type Parser = Parsec Void T.Text

parse :: T.Text -> Either String [ContainerId]
parse = first errorBundlePretty . runParser containerIdsParser "Day 1"

containerIdParser :: Parser ContainerId
containerIdParser = ContainerId <$> decimal

containerIdsParser :: Parser [ContainerId]
containerIdsParser = sepEndBy1 containerIdParser newline
