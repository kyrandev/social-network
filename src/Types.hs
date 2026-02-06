-- |
-- Module      : Types
-- Description : Core data types for the social network simulation.
--
-- This module defines the fundamental data structures used to model users
-- and messages in the concurrent social network.
module Types
  ( User (..)
  , Message (..)
  ) where

import Control.Concurrent.MVar (MVar)

-- | A user in the social network.
--
-- Each user has a stable identity and mutable state used by concurrent threads.
data User = User
  { userId        :: !Int              -- ^ Unique numeric identifier for the user.
  , username      :: !String           -- ^ Display name of the user.
  , receivedCount :: !(MVar Int)       -- ^ Number of messages received.
  , sentCount     :: !(MVar Int)       -- ^ Number of messages sent (extension).
  , inbox         :: !(MVar [Message]) -- ^ Most recent received messages (extension).
  , online        :: !(MVar Bool)      -- ^ Whether the user is currently online (extension).
  }

-- | A message sent between two users.
data Message = Message
  { fromUser :: !String -- ^ Username of the sender.
  , toUser   :: !String -- ^ Username of the recipient.
  , body     :: !String -- ^ Textual content of the message.
  } deriving (Eq, Show)
