-- |
-- Module      : Simulation
-- Description : Core concurrent simulation logic.
--
-- This module contains the concurrent behaviour of the social network,
-- including spawning user threads, sending messages, and ensuring correct
-- termination after a fixed number of messages.
module Simulation
  ( runSimulation
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , putMVar
  , readMVar
  , takeMVar
  )
import Control.Monad (filterM, forM_, replicateM)
import RandomUtil (choose, newThreadGen, randomDelay)
import System.Random (StdGen, randomR)
import Types (Message (..), User (..))

-- | Total number of messages to deliver.
totalMessages :: Int
totalMessages = 100

-- | Message bodies users can choose from.
messagePool :: [String]
messagePool =
  [ "hey"
  , "lol"
  , "how are you?"
  , "Haskell is cool"
  , "brb"
  , "nice!"
  , "this is a test message"
  , "see you later"
  ]

-- | Run the full social network simulation.
--
-- The simulation delivers exactly 'totalMessages' messages.
-- Users may go online/offline during the run; messages are only delivered to
-- recipients who are currently online.
runSimulation :: Int -> [User] -> IO ()
runSimulation inboxLimit users = do
  remaining <- newMVar totalMessages
  doneVars  <- replicateM (length users) newEmptyMVar

  -- Spawn one thread per user.
  forM_ (zip users doneVars) $ \(u, done) ->
    forkIO (userThread inboxLimit u users remaining done)

  -- Wait for every user thread to finish.
  forM_ doneVars takeMVar

-- | Randomly toggle a user's online status with a small probability.
--
-- Returns the updated generator.
maybeToggleOnline :: User -> StdGen -> IO StdGen
maybeToggleOnline u g = do
  let (roll, g') = randomR (1 :: Int, 10) g
  if roll == 1
    then do
      -- 10% chance to flip online/offline
      modifyMVar_ (online u) (pure . not)
      pure g'
    else pure g'

-- | Claim a message slot from the global budget.
--
-- Returns 'True' if a slot was claimed (so the caller should deliver a message),
-- otherwise 'False' when the budget is exhausted.
claimSlot :: MVar Int -> IO Bool
claimSlot remaining =
  modifyMVar remaining $ \n ->
    if n <= 0 then pure (0, False) else pure (n - 1, True)

-- | Behaviour of a single user thread (online/offline + inbox + sent counts).
userThread :: Int -> User -> [User] -> MVar Int -> MVar () -> IO ()
userThread inboxLimit me users remaining done = do
  gen0 <- newThreadGen
  loop gen0
  putMVar done ()
  where
    loop g = do
      -- User might go online/offline occasionally.
      g0 <- maybeToggleOnline me g

      -- Wait a random delay before attempting a send.
      let (d, g1) = randomDelay g0
      threadDelay d

      -- Only send if there is at least one other ONLINE user.
      onlineRecipients <- onlineOthers users me
      if null onlineRecipients
        then do
          -- Nobody else is online: wait briefly and try again (do NOT consume a slot).
          threadDelay 50000
          loop g1
        else do
          -- Choose recipient + message first; then claim a slot.
          let (recipient, g2) = choose g1 onlineRecipients
          let (msgBody, g3)   = choose g2 messagePool

          allowed <- claimSlot remaining
          if not allowed
            then pure ()
            else do
              let msg = Message
                    { fromUser = username me
                    , toUser   = username recipient
                    , body     = msgBody
                    }

              -- Base spec: recipient received count
              modifyMVar_ (receivedCount recipient) $ \c -> pure (c + 1)

              -- Extension: sender sent count
              modifyMVar_ (sentCount me) $ \c -> pure (c + 1)

              -- Extension: recipient inbox (keep most recent N)
              modifyMVar_ (inbox recipient) $ \msgs ->
                pure (take inboxLimit (msg : msgs))

              loop g3

-- | Get all users except the sender who are currently online.
onlineOthers :: [User] -> User -> IO [User]
onlineOthers users me = do
  let others = filter (\u -> userId u /= userId me) users
  filterM (\u -> readMVar (online u)) others

