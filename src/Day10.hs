module Day10 where
import Args (Verbosity)
import qualified Data.Text as T
import qualified Data.Text.IO as T

data Solution = Solution deriving (Eq, Show)

program :: Verbosity -> T.Text -> IO ()
program _ = print . (solve :: T.Text -> Either () Solution)

solve :: T.Text -> Either a Solution
solve = const (Right Solution)