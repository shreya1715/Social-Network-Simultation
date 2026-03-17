module Main where

import Control.Concurrent (forkIO, newMVar, readMVar, threadDelay, killThread, MVar, modifyMVar_, putMVar, takeMVar)
import Control.Monad (replicateM, forM_, when)
import qualified Data.Map.Strict as Map
import Text.Printf (printf)
import Data.List (sortBy)
import Data.Ord (comparing, Down(..))
import System.Random (randomRIO)

import Types
import Lib

-- 'main' is the entry point of the simulation.
-- It initializes users, spawns threads, monitors progress, and generates the final report.
main :: IO ()
main = do
    putStrLn "Starting Social Network Simulation..."

    -- Initialize Shared State
    countMVar <- newMVar 0
    topicsMVar <- newMVar Map.empty
    influenceMVar <- newMVar Map.empty
    let globalState = GlobalState countMVar topicsMVar influenceMVar

    -- Create Users
    users <- replicateM 10 $ do
        return () 
    
    -- Assign Personalities:
    -- 1 Spammer, 2 Influencers, rest Normal 
    -- Indices 0=Spammer, 1,2=Influencer, 3..9=Normal
    userList <- mapM (\i -> do
        box <- newMVar []
        followersBox <- newMVar [] 
        followingBox <- newMVar []
        
        -- Let's say everyone follows Person 1 (Influencer) to start.
        -- Let's initialize a random subset , Each user follows 2 random people to start.
        
        let persona = case i of
                1 -> Spammer
                2 -> Influencer
                3 -> Influencer
                4 -> Lurker
                _ -> Normal
                
        return $ User { username = "User" ++ show i
                      , inbox = box
                      , personality = persona
                      , followers = followersBox
                      , following = followingBox 
                      }
        ) [1..10]
        
    -- Initial Random Connections (Bootstrap the graph)
    forM_ userList $ \u -> do
        let potentialTargets = filter (\target -> username target /= username u) userList
        targets <- pickNRandom 2 potentialTargets
        
        -- Update My Following
        modifyMVar_ (following u) $ \_ -> return (map username targets)
        
        -- Update Their Followers
        forM_ targets $ \t -> do
             modifyMVar_ (followers t) $ \fs -> return (username u : fs)

    -- Spawn User Threads
    userThreads <- mapM (\u -> forkIO $ simulateUser u userList globalState) userList

    -- Spawn Trending Monitor Thread
    monitorThread <- forkIO $ monitorTrendingTopics topicsMVar countMVar

    -- Main loop: wait for 100 messages
    waitForCompletion countMVar

    -- Cleanup
    mapM_ killThread userThreads
    killThread monitorThread

    putStrLn "\nSimulation Completed (100 messages reached)."
    
    -- Final Report
    printFinalReport userList countMVar topicsMVar influenceMVar

-- | Helper to pick N random items
pickNRandom :: Int -> [a] -> IO [a]
pickNRandom 0 _ = return []
pickNRandom _ [] = return []
pickNRandom n xs = do
    idx <- randomRIO (0, length xs - 1)
    let item = xs !! idx
    let remaining = take idx xs ++ drop (idx+1) xs
    rest <- pickNRandom (n-1) remaining
    return (item : rest)

-- | 'waitForCompletion' blocks until the message count reaches 100.
waitForCompletion :: MVar Int -> IO ()
waitForCompletion countMVar = do
    count <- readMVar countMVar
    if count >= 100
        then return ()
        else do
            threadDelay 100000 -- Check every 0.1s
            waitForCompletion countMVar

-- | 'printFinalReport' outputs the required simulation statistics.
printFinalReport :: [User] -> MVar Int -> MVar (Map.Map String Int) -> MVar (Map.Map String Int) -> IO ()
printFinalReport users countMVar topicsMVar influenceMVar = do
    putStrLn "\n============================================"
    putStrLn "           FINAL SIMULATION REPORT          "
    putStrLn "============================================"
    
    total <- readMVar countMVar
    printf "Total Messages Processed: %d\n\n" total

    putStrLn "--- User Analysis (Personality & Reach) ---"
    printf "%-10s %-12s %-15s %-15s %s\n" "User" "Type" "Followers" "Following" "Msgs Rcvd"
    putStrLn "----------------------------------------------------------------------"
    
    forM_ users $ \u -> do
        msgs <- readMVar (inbox u)
        followrs <- readMVar (followers u)
        follwing <- readMVar (following u)
        printf "%-10s %-12s %-15d %-15d %d\n" 
            (username u) (show (personality u)) (length followrs) (length follwing) (length msgs)

    influence <- readMVar influenceMVar
    putStrLn "\n--- User Influence Scores Likes Received ---"
    let sortedInf = sortBy (comparing (Down . snd)) (Map.toList influence)
    mapM_ (\(u, i) -> printf "%s: %d likes\n" u i) sortedInf

    topics <- readMVar topicsMVar

    putStrLn "\n--- Final Trending Topics ---"
    if Map.null topics
        then putStrLn "No hashtags were used."
        else mapM_ (\(t, c) -> printf "%s: %d mentions\n" t c) (Map.toList topics)
    
    putStrLn "\n============================================"
