-- |
-- Module      : RandomUtil
-- Description : Thread-local random utilities.
--
-- This module provides helper functions for generating random values
-- used by each user thread, including random delays and random selections.
module RandomUtil
  ( newThreadGen
  , choose
  , randomDelay
  ) where

import System.Random (StdGen, mkStdGen, randomIO, randomR)

-- | Create a new random number generator for a thread.
--
-- Each thread is given its own generator seeded using 'randomIO', which
-- avoids contention on a shared global generator and improves randomness.
newThreadGen :: IO StdGen
newThreadGen = do
  seed <- randomIO
  pure (mkStdGen seed)

-- | Choose a random element from a non-empty list.
--
-- Returns the chosen element along with the updated random generator.
choose :: StdGen -> [a] -> (a, StdGen)
choose g xs =
  let (i, g') = randomR (0, length xs - 1) g
  in (xs !! i, g')

-- | Generate a random delay in microseconds.
--
-- The delay is chosen uniformly between 50 milliseconds and 400 milliseconds.
randomDelay :: StdGen -> (Int, StdGen)
randomDelay g =
  let (d, g') = randomR (50000, 400000) g
  in (d, g')

