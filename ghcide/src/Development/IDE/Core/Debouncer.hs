-- Copyright (c) 2019 The DAML Authors. All rights reserved.
-- SPDX-License-Identifier: Apache-2.0

module Development.IDE.Core.Debouncer
    ( Debouncer
    , registerEvent
    , flushDebouncer
    , withAsyncDebouncer
    , noopDebouncer
    ) where

import           Control.Concurrent.Async     (mapConcurrently_, race)
import           Control.Concurrent.STM       (STM, TVar, check, modifyTVar',
                                               newTVarIO, readTVar, readTVarIO,
                                               registerDelay, writeTVar)
import           Control.Concurrent.STM.Stats (atomically)
import           Control.Exception            (bracket_, finally, mask)
import           Control.Exception.Safe       (tryAny)
import           Control.Monad                (forever, unless, void, when)
import           Data.Foldable                (for_)
import           Data.Hashable
import qualified Data.Map.Strict              as Map
import           Data.Maybe                   (catMaybes)
import           Data.Void                    (Void, absurd)
import           GHC.Clock                    (getMonotonicTime)
import qualified StmContainers.Map            as STM
import           System.Time.Extra            (Seconds)

-- | A debouncer can be used to avoid triggering many events
-- (e.g. diagnostics) for the same key (e.g. the same file)
-- within a short timeframe. This is accomplished
-- by delaying each event for a given time. If another event
-- is registered for the same key within that timeframe,
-- only the new event will fire. Events for one key never run concurrently.
--
-- We abstract over the debouncer used so we an use a proper debouncer in the IDE but disable
-- debouncing in the DAML CLI compiler.
data Debouncer k = Debouncer
    { registerEvent  :: Seconds -> k -> IO () -> IO ()
    , flushDebouncer :: IO ()
      -- ^ Fire the events registered so far and wait
    }

-- | The events of a key. A key with neither is not in the map.
data Slot = Slot
    { running :: !Bool
    , pending :: !(Maybe (Seconds, IO ()))
      -- ^ The latest delayed event and when it is due
    }

data Events k = Events
    { slots    :: STM.Map k Slot
    , schedule :: TVar (Map.Map Seconds [k])
      -- ^ When pending events are due. Replaced events leave stale entries.
    , wakeups  :: TVar Int
      -- ^ Wakes the worker before its timer, for a new earliest deadline
    , flushers :: TVar Int
    }

-- | Debouncer used in the IDE that delays events as expected. A worker that
-- lives as long as the given action runs the delayed events.
withAsyncDebouncer :: (Eq k, Hashable k) => (Debouncer k -> IO a) -> IO a
withAsyncDebouncer body = do
    events <- Events <$> STM.newIO <*> newTVarIO Map.empty <*> newTVarIO 0 <*> newTVarIO 0
    result <- race (runDelayedEvents events) $ body Debouncer
        { registerEvent = asyncRegisterEvent events
        , flushDebouncer = asyncFlush events
        }
    pure $ either absurd id result

-- | Register an event that will fire after the given delay if no other event
-- for the same key gets registered until then. An event without delay fires in
-- the calling thread once the key's running event, if any, has finished.
--
-- Events are run unmasked so it is up to the user of `registerEvent`
-- to mask if required.
asyncRegisterEvent :: (Eq k, Hashable k) => Events k -> Seconds -> k -> IO () -> IO ()
asyncRegisterEvent events delay k fire
    | delay == 0 = mask $ \restore -> do
        atomically $ do
            slot <- STM.lookup k (slots events)
            check (not (maybe False running slot))
            STM.insert (Slot True Nothing) k (slots events)
        restore fire `finally` atomically (finishRunning events k)
    | otherwise = do
        now <- getMonotonicTime
        let due = now + delay
        atomically $ do
            slot <- STM.lookup k (slots events)
            STM.insert (Slot (maybe False running slot) (Just (due, fire))) k (slots events)
            earliest <- Map.lookupMin <$> readTVar (schedule events)
            flushing <- (> 0) <$> readTVar (flushers events)
            modifyTVar' (schedule events) (Map.insertWith (++) due [k])
            when (flushing || maybe True (\(first, _) -> due < first) earliest) $
                modifyTVar' (wakeups events) succ

-- | Schedules the event registered while the key was running
finishRunning :: (Eq k, Hashable k) => Events k -> k -> STM ()
finishRunning events k = do
    slot <- STM.lookup k (slots events)
    case pending =<< slot of
        Just (due, fire) -> do
            STM.insert (Slot False (Just (due, fire))) k (slots events)
            modifyTVar' (schedule events) (Map.insertWith (++) due [k])
            modifyTVar' (wakeups events) succ
        Nothing -> STM.delete k (slots events)

-- | Runs the delayed events once due, and sleeps until the next one is
runDelayedEvents :: (Eq k, Hashable k) => Events k -> IO Void
runDelayedEvents events = forever $ do
    seen <- readTVarIO (wakeups events)
    now <- getMonotonicTime
    ran <- mask $ \restore -> do
        due <- atomically (takeDue now)
        restore (runAll (map snd due))
            `finally` atomically (for_ due (finishRunning events . fst))
        pure (not (null due))
    unless ran $ waitForWork seen now
  where
    takeDue now = do
        flushing <- (> 0) <$> readTVar (flushers events)
        (ready, later) <- if flushing
            then (, Map.empty) <$> readTVar (schedule events)
            else Map.spanAntitone (<= now) <$> readTVar (schedule events)
        writeTVar (schedule events) later
        catMaybes <$> sequence
            [ claim flushing at k | (at, ks) <- Map.toList ready, k <- ks ]

    -- Skips stale entries, and running keys that 'finishRunning' reschedules
    claim flushing at k = do
        slot <- STM.lookup k (slots events)
        case slot of
            Just (Slot False (Just (due, fire))) | flushing || due == at -> do
                STM.insert (Slot True Nothing) k (slots events)
                pure (Just (k, fire))
            _ -> pure Nothing

    runAll [fire] = void (tryAny fire)
    runAll fires  = mapConcurrently_ (void . tryAny) fires

    waitForWork seen now = do
        next <- Map.lookupMin <$> readTVarIO (schedule events)
        timer <- case next of
            Nothing       -> newTVarIO False
            Just (due, _) -> registerDelay (ceiling ((due - now) * 1e6))
        atomically $ do
            fired <- readTVar timer
            woken <- (/= seen) <$> readTVar (wakeups events)
            check (fired || woken)

asyncFlush :: Events k -> IO ()
asyncFlush events = bracket_ start stop waitIdle
  where
    start = atomically $ do
        modifyTVar' (flushers events) succ
        modifyTVar' (wakeups events) succ
    stop = atomically $ modifyTVar' (flushers events) pred
    waitIdle = atomically $ STM.null (slots events) >>= check

-- | Debouncer used in the DAML CLI compiler that emits events immediately.
noopDebouncer :: Debouncer k
noopDebouncer = Debouncer
    { registerEvent = \_ _ fire -> fire
    , flushDebouncer = mempty
    }
