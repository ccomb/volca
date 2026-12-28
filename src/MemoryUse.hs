{- | How much of the memory given to the engine it holds.

At its limit the engine stops, whatever it was doing, so whoever loads
databases has to be told before.
-}
module MemoryUse (
    MemoryUse (..),
    Collection (..),
    closeToLimit,
    settled,
    settledMemoryUse,
) where

import Control.Concurrent.MVar (MVar, modifyMVar)
import Data.Word (Word64)
import GHC.RTS.Flags (GCFlags (generations, maxHeapSize), getGCFlags)
import GHC.Stats (GCDetails (gcdetails_gen, gcdetails_live_bytes), RTSStats, getRTSStats, getRTSStatsEnabled)
import qualified GHC.Stats
import System.Mem (performMajorGC)

-- | What the engine holds, beside the most it may hold.
data MemoryUse = MemoryUse
    { muHeld :: !Word64
    , muLimit :: !Word64
    }
    deriving (Eq, Show)

-- | The garbage collection a figure was read after.
data Collection
    = -- | Everything unused was freed: the figure is what the engine holds
      Complete
    | -- | Old data no longer used is still counted: the figure can only be too high
      Partial
    deriving (Eq, Show)

{- | From three quarters of the limit on. Reading the files of a database takes
several hundred megabytes more than the database keeps, and an engine that held
83 % of three gigabytes stopped on a medium-sized one.
-}
closeToLimit :: MemoryUse -> Bool
closeToLimit use = 4 * muHeld use >= 3 * muLimit use

{- | What the engine holds, from the figure just read and the one kept from
before with what was loaded then. 'Nothing' when only a complete collection can
tell: the figure is close to the limit, garbage may be the reason, and what is
loaded has changed.
-}
settled :: (Eq loaded) => Maybe (loaded, MemoryUse) -> loaded -> (Collection, MemoryUse) -> Maybe MemoryUse
settled kept loaded (collection, use)
    | collection == Complete || not (closeToLimit use) = Just use
    | otherwise = case kept of
        Just (before, known) | before == loaded -> Just known
        _ -> Nothing

{- | What the engine holds, 'Nothing' when it was given no limit.

A complete collection stops everything for seconds on gigabytes, so it is asked
for once at most for the same databases, and never far from the limit.
-}
settledMemoryUse :: (Eq loaded) => MVar (Maybe (loaded, MemoryUse)) -> loaded -> IO (Maybe MemoryUse)
settledMemoryUse keptVar loaded = modifyMVar keptVar $ \kept -> do
    reading <- readMemoryUse
    use <- case reading of
        Nothing -> pure Nothing
        Just figure -> maybe collected (pure . Just) (settled kept loaded figure)
    pure ((,) loaded <$> use, use)
  where
    collected :: IO (Maybe MemoryUse)
    collected = performMajorGC >> fmap snd <$> readMemoryUse

-- | The figure left by the last collection, 'Nothing' without a limit or without statistics.
readMemoryUse :: IO (Maybe (Collection, MemoryUse))
readMemoryUse = do
    counted <- getRTSStatsEnabled
    flags <- getGCFlags
    if counted && maxHeapSize flags > 0
        then Just . figure flags <$> getRTSStats
        else pure Nothing
  where
    figure :: GCFlags -> RTSStats -> (Collection, MemoryUse)
    figure flags stats =
        ( if gcdetails_gen lastOne + 1 == generations flags then Complete else Partial
        , MemoryUse{muHeld = gcdetails_live_bytes lastOne, muLimit = blockBytes * fromIntegral (maxHeapSize flags)}
        )
      where
        lastOne :: GCDetails
        lastOne = GHC.Stats.gc stats

    -- The runtime counts its limit in blocks of this size.
    blockBytes :: Word64
    blockBytes = 4096
