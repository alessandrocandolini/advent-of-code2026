module Solutions where

import Args (Verbosity)
import Data.IntMap (IntMap)
import qualified Data.IntMap as M
import qualified Data.Text as T
import Day1 (program)
import Day2 (program)
import Day3 (program)
import Day4 (program)
import Day5 (program)
import Day6 (program)
import Day7 (program)
import Day8 (program)
import Day9 (program)
import Day10 (program)

solutions :: IntMap (Verbosity -> T.Text -> IO ())
solutions =
  M.fromList
    [ (1, Day1.program)
    , (2, Day2.program)
    , (3, Day3.program)
    , (4, Day4.program)
    , (5, Day5.program)
    , (6, Day6.program)
    , (7, Day7.program)
    , (8, Day8.program)
    , (9, Day9.program)
    , (10, Day10.program)
    ]