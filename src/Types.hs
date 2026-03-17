module Types where

import Control.Concurrent (MVar, ThreadId)
import qualified Data.Map.Strict as Map

data UserPersonality 
    = Normal               
    | Influencer  
    | Lurker      
    | Spammer     
    deriving (Show, Eq)

data User = User
    { username    :: String             --  The username
    , inbox       :: MVar [Message]     --  The inbox
    , personality :: UserPersonality    --  Behavioral trait
    , followers   :: MVar [String]      --  List of users who follow this user
    , following   :: MVar [String]      --  List of users this user follows
    }

-- | 'Message' represents a message sent between users.
data Message = Message
    { sender  :: String --  The username of the sender.
    , content :: String --  The content of the message.
    } deriving (Show)

-- | 'GlobalState' represents the shared state of the simulation.
-- It tracks the total number of messages sent and the trending topics.
data GlobalState = GlobalState
    { messageCount   :: MVar Int                  --  A shared counter for the total number of messages.
    , trendingTopics :: MVar (Map.Map String Int) --  A shared map to track the frequency of hashtags.
    , influenceMap   :: MVar (Map.Map String Int) --  A shared map to track user influence likes.
    }

--  Helper main to guide users who accidentally run this file.
main :: IO ()
main = putStrLn "Error: This is a library file. Please run the project using 'stack run' in the terminal."
