module Lib where

import Control.Concurrent (MVar, newMVar, readMVar, modifyMVar_, threadDelay, forkIO, putMVar, takeMVar)
import Control.Monad (forever, replicateM, when)
import qualified Data.Map.Strict as Map
import System.Random (randomRIO)

import Data.List (sortBy, isInfixOf)
import Data.Ord (comparing, Down(..))

import Types

-- | 'simulateUser' simulates the behavior of a single user thread based on their personality.
simulateUser :: User -> [User] -> GlobalState -> IO ()
simulateUser me allUsers globalState = forever $ do
    -- 1. Dynamic Sleep based on Personality
    delay <- case personality me of
        Spammer    -> randomRIO (50000, 100000)   -- 0.05 - 0.1s (Fast)
        Influencer -> randomRIO (100000, 300000)  -- 0.1 - 0.3s (Frequent)
        Normal     -> randomRIO (200000, 600000)  -- 0.2 - 0.6s
        Lurker     -> randomRIO (1000000, 2000000)-- 1.0 - 2.0s (Rare)
    threadDelay delay

    -- 2. Graph Evolution (Follow/Unfollow logic)
    -- Occasionally (10% chance), try to change connections
    shouldGraphUpdate <- randomRIO (1, 10 :: Int)
    when (shouldGraphUpdate == 1) $ manageConnections me allUsers globalState

    -- 3. Process Inbox (Simulate reading and liking)
    processInbox me globalState

    -- 4. Post Message (Multicast to Followers)
    -- Lurkers rarely post (10% chance even when they wake up)
    shouldPost <- if personality me == Lurker 
                  then randomRIO (1, 10 :: Int) 
                  else return 1
    
    when (shouldPost == 1) $ do
        msgContent <- generateRandomMessage (personality me)
        let msg = Message { sender = username me, content = msgContent }
        
        myFollowersNames <- readMVar (followers me)
        -- Find User objects for these names
        let recipients = filter (\u -> username u `elem` myFollowersNames) allUsers
        
        -- Multicast
        mapM_ (\r -> sendMessage r msg globalState) recipients


-- | 'manageConnections' handles the dynamic following logic.
-- Users look for high-influence users to follow.
manageConnections :: User -> [User] -> GlobalState -> IO ()
manageConnections me allUsers globalState = do
    infMap <- readMVar (influenceMap globalState)
    myFollowing <- takeMVar (following me)
    
    -- Find someone with high influence who I don't follow yet
    let others = filter (\u -> username u /= username me && username u `notElem` myFollowing) allUsers
    
    unless (null others) $ do
        -- Pick a potential target weighted by influence
        target <- pickWeightedUser me others (influenceMap globalState)
        
        -- Logic: If they have > 5 influence, follow them! 
        -- Or just randomness: 30% chance to follow anyway.
        let targetInf = Map.findWithDefault 0 (username target) infMap
        shouldFollow <- randomRIO (0, 10 :: Int)
        
        if targetInf > 5 || shouldFollow < 3 then do
            -- FOLLOW
            -- Update my 'following' list
            putMVar (following me) (username target : myFollowing)
            
            -- Update target's 'followers' list
            modifyMVar_ (followers target) $ \fs -> return (username me : fs)
            
            -- Log (optional, can be noisy)
            
        else
            putMVar (following me) myFollowing -- Put back unchanged

-- | 'generateRandomMessage' creates a random message string, tailored by personality.
generateRandomMessage :: UserPersonality -> IO String
generateRandomMessage persona = do
    let baseMessages = ["Hello world", "Learning Haskell", "Functional programming rocks", "MVars are cool"] 
    let hashtags = ["#haskell", "#coding", "#queenmary", "#msc", "#ai"]
    let spamTags = ["#win", "#free", "#crypto", "#money", "#followback"]
    
    case persona of
        Spammer -> do
            t1 <- randomRIO (0, length spamTags - 1)
            t2 <- randomRIO (0, length hashtags - 1)
            return $ "SPAM! " ++ (spamTags !! t1) ++ " " ++ (hashtags !! t2)
        Influencer -> do
            -- Influencers use more hashtags
            msgIdx <- randomRIO (0, length baseMessages - 1)
            t1 <- randomRIO (0, length hashtags - 1)
            return $ (baseMessages !! msgIdx) ++ " " ++ (hashtags !! t1) ++ " #influencer"
        _ -> do
            -- Normal/Lurker
            msgIdx <- randomRIO (0, length baseMessages - 1)
            let base = baseMessages !! msgIdx
            addHashtag <- randomRIO (1, 10 :: Int)
            if addHashtag <= 3
                then do
                    tagIdx <- randomRIO (0, length hashtags - 1)
                    return $ base ++ " " ++ (hashtags !! tagIdx)
                else return base

-- | Users with higher influence have a higher chance of being picked.
pickWeightedUser :: User -> [User] -> MVar (Map.Map String Int) -> IO User
pickWeightedUser me others infMVar = do
    infMap <- readMVar infMVar
    
    -- Calculate weights: Default weight 1, plus influence score
    let weights = map (\u -> 1 + Map.findWithDefault 0 (username u) infMap) others
    let totalWeight = sum weights
    
    if totalWeight == 0 
        then do 
            idx <- randomRIO (0, length others - 1)
            return (others !! idx)
        else do
            rn <- randomRIO (1, totalWeight)
            return $ selectByWeight rn (zip others weights)

-- | Helper to select item by cumulative weight
selectByWeight :: Int -> [(User, Int)] -> User
selectByWeight _ [] = error "Should not happen: empty list in selectByWeight"
selectByWeight _ [(u, _)] = u
selectByWeight target ((u, w):rest)
    | target <= w = u
    | otherwise   = selectByWeight (target - w) rest

-- | 'processInbox' checks the inbox.
processInbox :: User -> GlobalState -> IO ()
processInbox me globalState = do
    msgs <- readMVar (inbox me)
    unless (null msgs) $ do
        idx <- randomRIO (0, length msgs - 1)
        let msg = msgs !! idx
        maybeLikeMessage globalState msg

-- helper for unless
unless :: Bool -> IO () -> IO ()
unless p action = if p then return () else action

-- | 'maybeLikeMessage' randomly likes a message.
maybeLikeMessage :: GlobalState -> Message -> IO ()
maybeLikeMessage globalState msg = do
    shouldLike <- randomRIO (0, 1 :: Int)
    when (shouldLike == 1) $ do
        modifyMVar_ (influenceMap globalState) $ \infMap ->
            return (Map.insertWith (+) (sender msg) 1 infMap)

-- | 'sendMessage' adds a message to the recipient's inbox and updates global state.
sendMessage :: User -> Message -> GlobalState -> IO ()
sendMessage recipient msg globalState = do
    -- Add to recipient's inbox
    modifyMVar_ (inbox recipient) $ \msgs -> return (msg : msgs)

    -- Update global message count
    let countMVar = messageCount globalState
    modifyMVar_ countMVar $ \count -> return (count + 1)

    -- Update trending topics if hashag exists
    updateTrendingTopics (content msg) (trendingTopics globalState)

-- | 'updateTrendingTopics' parses a message and updates the trending map.
updateTrendingTopics :: String -> MVar (Map.Map String Int) -> IO ()
updateTrendingTopics msgContent topicsMVar = do
    let wordsInMsg = words msgContent
    let tags = filter (\w -> "#" `isInfixOf` w) wordsInMsg
    mapM_ (\tag -> modifyMVar_ topicsMVar $ \topics -> 
        return (Map.insertWith (+) tag 1 topics)) tags

-- | 'monitorTrendingTopics' periodically prints the top trending topics.
monitorTrendingTopics :: MVar (Map.Map String Int) -> MVar Int -> IO ()
monitorTrendingTopics topicsMVar countMVar = forever $ do
    threadDelay 2000000 -- Check every 2 seconds
    
    count <- readMVar countMVar
    topics <- readMVar topicsMVar
    
    let sortedTopics = take 3 $ sortBy (comparing (Down . snd)) (Map.toList topics)
    
    putStrLn $ "\n--- Trending Topics (Total Msgs: " ++ show count ++ ") ---"
    mapM_ (\(tag, freq) -> putStrLn $ "  " ++ tag ++ ": " ++ show freq) sortedTopics
    putStrLn "----------------------------------------------\n"
