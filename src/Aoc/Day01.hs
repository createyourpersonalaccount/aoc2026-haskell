module Aoc.Day01 where

import Aoc.Common
import Aoc.IntCounter.Strict
import Control.Parallel (pseq)

-- * IO actions

-- | The frequencies of container IDs extracted from the input file.
frequencies :: IO IntCounter
frequencies = do
  path <- getInputPath 1
  contents <- readFile path
  pure $ fromList $ read <$> lines contents

-- * Solution

day01a :: IntCounter -> Int
day01a counter =
  let topThree = fst <$> (take 3 $ top counter)
  in product topThree

day01b :: IntCounter -> Int
day01b counter =
  let bottomThree = fst <$> (takeLast 3 $ top counter)
  in product bottomThree

day01 :: IO (Int, Int)
day01 = do
  counter <- frequencies
  let a = day01a counter
      b = day01b counter
  -- Optimization: We are using 'pseq' to ensure that 'day01a' is
  -- evaluated prior to 'day01b' so that the list is not lingering in
  -- memory for longer that it needs to. Not necessary for this code
  -- of course since 'day01a' is fast.
  pure $ a `pseq` (b `pseq` (a, b))
