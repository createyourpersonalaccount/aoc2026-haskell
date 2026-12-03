module Aoc.Common where

import Paths_aoc (getDataFileName)
import Control.Monad (ap)

-- | Path to the /Advent of Code/ @n@-th day input.
getInputPath :: Int -> IO String
getInputPath n = getDataFileName $ "input/" <> (show n) <> "/input"

-- * General list constructs

-- | The last @n@ elements of a list.
--
-- = __Examples:__
--
-- >>> takeLast 3 [1..5]
-- [3,4,5]
--
-- >>> takeLast 5 [1,2]
-- [1,2]
--
-- >>> takeLast 0 [1,2,3]
-- []
takeLast :: Int -> [a] -> [a]
takeLast n xs =
  -- Explanation:
  --
  -- 1. The arrow monad is used here. Note that ap is equivalently
  -- <*>, with type m (a -> b) -> m a -> m b. Understand m a by
  -- thinking of it as a function from a fixed type, say r, into
  -- a. Thus we can peel off the monad by applying the r argument. The
  -- result is that ap f g x === f x (g x).
  --
  -- 2. In f as below, both f and g expect [a] as first argument. In
  -- fact the result of (drop n xs) is also [a], so f expects both
  -- arguments to be of type [a].
  --
  -- 3. What does the foldl' do? The (flip $ const $ drop 1) is a
  -- function that feeds its first argument to (drop 1) and its second
  -- argument is ignored. Using this with foldl' means that (drop 1)
  -- is called many times on the initial value, as many as the list it
  -- is given, which is (drop n xs).
  --
  -- Looking back, how do we come up with this code? The trick is to
  -- realize that we want to traverse len-n elements of the list; and
  -- for each element we want to drop 1 from the original list. I
  -- can't proceed further with intuition on this, it seems to rely on
  -- knowing a good amount of Haskell.
  --
  -- NOTE: drop 1 is used instead of tail to satisfy the lint checker;
  -- either will work since under no circumstances is (tail []) ever
  -- evaluated.
  ap (foldl' (flip $ const $ drop 1))
     (drop n)
     xs
