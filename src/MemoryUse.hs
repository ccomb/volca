{-# LANGUAGE ScopedTypeVariables #-}

{- | How much of the memory given to the engine it holds.

At its limit the engine stops, whatever it was doing, so whoever loads
databases has to be told before.
-}
module MemoryUse (
    MemoryUse (..),
    Collection (..),
    Figure (..),
    closeToLimit,
    settled,
    settledMemoryUse,
) where

import Control.Concurrent.MVar (MVar, modifyMVar)
import Data.Foldable (find)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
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

-- | What was read at one time, and what was loaded then.
data Figure loaded = Figure
    { fgLoaded :: !loaded
    , fgTables :: !Int
    -- ^ How many tables built for it were kept then
    , fgSecond :: !Double
    -- ^ On a clock that only goes forward
    , fgAfter :: !Collection
    , fgUse :: !MemoryUse
    }
    deriving (Eq, Show)

{- | From three quarters of the limit on. Reading the files of a database takes
several hundred megabytes more than the database keeps, and an engine that held
83 % of three gigabytes stopped on a medium-sized one.
-}
closeToLimit :: MemoryUse -> Bool
closeToLimit use = 4 * muHeld use >= 3 * muLimit use

{- | The figure to answer with, of the one kept from before and the latest.
'Nothing' when only a complete collection can tell: the latest is close to the
limit, garbage may be the reason, and the one kept is of no use.
-}
settled :: forall loaded. (Eq loaded) => Maybe (Figure loaded) -> Figure loaded -> Maybe (Figure loaded)
settled kept latest
    | fgAfter latest == Complete || not (closeToLimit (fgUse latest)) = Just latest
    | otherwise = find stillGood kept
  where
    -- The tables of a database are built in the half minute after its load:
    -- twelve points of the limit more after five databases loaded in a row.
    -- Computing adds next to nothing once they are there. Names and a number of
    -- tables do not tell everything, a larger database put under the same name
    -- for one, so no figure lasts for good.
    stillGood :: Figure loaded -> Bool
    stillGood known = fgLoaded known == fgLoaded latest && fgSecond latest - fgSecond known < lasting known
    lasting :: Figure loaded -> Double
    lasting known = if fgTables known == fgTables latest then 600 else 60

{- | What the engine holds, 'Nothing' when it was given no limit.

A complete collection stops everything for seconds on gigabytes, so it is asked
for only when the latest figure is close to the limit, and for the same
databases once in ten minutes, or once a minute while their tables are built.
-}
settledMemoryUse :: (Eq loaded) => MVar (Maybe (Figure loaded)) -> loaded -> Int -> IO (Maybe MemoryUse)
settledMemoryUse keptVar loaded tables = modifyMVar keptVar $ \kept -> do
    latest <- readMemoryUse loaded tables
    reading <- case latest of
        Nothing -> pure Nothing
        Just figure -> maybe (performMajorGC >> readMemoryUse loaded tables) (pure . Just) (settled kept figure)
    pure (reading, fgUse <$> reading)

-- | The figure left by the last collection, 'Nothing' without a limit or without statistics.
readMemoryUse :: forall loaded. loaded -> Int -> IO (Maybe (Figure loaded))
readMemoryUse loaded tables = do
    counted <- getRTSStatsEnabled
    flags <- getGCFlags
    if counted && maxHeapSize flags > 0
        then Just <$> (figureOf flags <$> getMonotonicTime <*> getRTSStats)
        else pure Nothing
  where
    figureOf :: GCFlags -> Double -> RTSStats -> Figure loaded
    figureOf flags second stats =
        Figure
            { fgLoaded = loaded
            , fgTables = tables
            , fgSecond = second
            , fgAfter = if gcdetails_gen lastOne + 1 == generations flags then Complete else Partial
            , fgUse = MemoryUse{muHeld = gcdetails_live_bytes lastOne, muLimit = blockBytes * fromIntegral (maxHeapSize flags)}
            }
      where
        lastOne :: GCDetails
        lastOne = GHC.Stats.gc stats

    -- The runtime counts its limit in blocks of this size.
    blockBytes :: Word64
    blockBytes = 4096
