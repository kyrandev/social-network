-- |
-- Module      : Main
-- Description : Entry point for the social network simulation.
--
-- This module constructs the initial set of users, runs the concurrent
-- simulation, and prints the final per-user results.
module Main (main) where

import Control.Concurrent.MVar (newMVar)
import Simulation (runSimulation)
import Stats (printStats, printExtensionStats)
import Types (Message, User (..))

-- | The number of users in the simulated social network.
userCount :: Int
userCount = 10

-- | Maximum number of messages kept in each user's inbox (extension).
inboxLimit :: Int
inboxLimit = 5

main :: IO ()
main = do
  users <- mapM (makeUser inboxLimit) [0 .. userCount - 1]

  -- Run simulation with inboxLimit and online/offline behaviour enabled.
  runSimulation inboxLimit users

  putStrLn "\nFinal message counts (received):"
  printStats users

  putStrLn ""
  printExtensionStats inboxLimit users

-- | Create a new 'User' value.
makeUser :: Int -> Int -> IO User
makeUser _limit i = do
  rc <- newMVar 0
  sc <- newMVar 0
  ib <- newMVar ([] :: [Message])
  on <- newMVar True
  pure User
    { userId = i
    , username = "user" ++ show i
    , receivedCount = rc
    , sentCount = sc
    , inbox = ib
    , online = on
    }

