{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}

module Aoc.IntCounter.Strict where

#ifdef INSPECTION
import Test.Inspection
#endif

import qualified Data.IntMap.Strict as M
import Data.List (sortOn)
import Data.Ord (Down(..))

type IntCounter = M.IntMap Int

-- | The empty 'IntCounter'.
emptyCounter :: IntCounter
emptyCounter = M.empty

-- | Increment the frequency of a key in 'IntCounter' by one.
increment :: Int -> IntCounter -> IntCounter
increment k = M.insertWith (+) k 1

-- | Convert a list to an 'IntCounter'.
fromList :: [Int] -> IntCounter
fromList =
  foldl' (\m x -> M.insertWith (+) x 1 m) M.empty
  -- These tuples are fused and eliminated; we know this by peering
  -- into the implementation of M.fromListWith which uses INLINE.
  --
  -- This approach should be faster than @foldl' increment
  -- emptyCounter xs@ since it uses the MapBuilder abstraction (as
  -- someone said to me).
  --
  -- TODO: Use
  -- <https://hackage.haskell.org/package/inspection-testing> to
  -- verify that they are always inlined correctly even in the future.
  -- M.fromListWith (+) ((,1) <$> xs)

#ifdef INSPECTION
inspect $ hasNoType 'fromList ''(,)
#endif

-- | The frequency of a key in 'IntCounter'.
count :: Int -> IntCounter -> Int
count key = M.findWithDefault 0 key

-- | Key-value pairs of 'IntCounter' sorted by frequency.
top :: IntCounter -> [(Int, Int)]
top counter = sortOn (Down . snd) $ M.toList counter
