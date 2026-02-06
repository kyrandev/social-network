-- |
-- Module      : Stats
-- Description : Final results and extension summaries.
--
-- This module prints the required message counts and additional extension
-- statistics such as sent counts, inbox previews, and online/offline status.
module Stats
  ( printStats
  , printExtensionStats
  ) where

import Control.Concurrent.MVar (readMVar)
import Control.Monad (forM, forM_)
import Data.List (intercalate)
import Types (Message (..), User (..))

-- | Print the number of messages received by each user (required output).
printStats :: [User] -> IO ()
printStats users =
  forM_ users $ \u -> do
    count <- readMVar (receivedCount u)
    putStrLn (username u ++ ": " ++ show count)

-- | Print extension statistics:
--   * sent counts,
--   * most active sender(s),
--   * final online/offline status,
--   * and inbox previews.
printExtensionStats :: Int -> [User] -> IO ()
printExtensionStats inboxLimit users = do
  putStrLn "Extension: sent counts:"
  sentPairs <- forM users $ \u -> do
    sc <- readMVar (sentCount u)
    putStrLn ("  " ++ username u ++ ": " ++ show sc)
    pure (username u, sc)

  let maxSent = maximum (map snd sentPairs)
  let topSenders = [name | (name, sc) <- sentPairs, sc == maxSent]

  putStrLn ""
  putStrLn ("Extension: most active sender(s) with " ++ show maxSent ++ " sent: "
           ++ intercalate ", " topSenders)

  putStrLn ""
  putStrLn "Extension: final online status:"
  forM_ users $ \u -> do
    isOn <- readMVar (online u)
    putStrLn ("  " ++ username u ++ ": " ++ if isOn then "online" else "offline")

  putStrLn ""
  putStrLn ("Extension: inbox preview (last " ++ show inboxLimit ++ " messages):")
  forM_ users $ \u -> do
    msgs <- readMVar (inbox u)
    putStrLn ("- " ++ username u ++ ":")
    if null msgs
      then putStrLn "    (no messages)"
      else forM_ (reverse msgs) $ \m ->
             putStrLn ("    from " ++ fromUser m ++ ": " ++ show (body m))

