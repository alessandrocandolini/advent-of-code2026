module Main where

import Criterion.Main (bench, defaultMain, nf)

main :: IO ()
main = defaultMain
  [ -- Replace this placeholder with benchmarks for your puzzle solutions.
    bench "placeholder/reverse" $ nf reverse ([1 .. 1000] :: [Int])
  ]