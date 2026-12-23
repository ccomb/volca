{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- | Monte Carlo iterations over a chain of databases.

An iteration draws every database its demands reach: each line that states a
distribution moves its cell of A or B, or its link to another database, by a
factor 'Draw' computes from the seed, the iteration and the line. A database
is drawn and factorised once per iteration, however many demands and
databases reach it, and the chain is then solved as a deterministic request
solves it, through 'computeInventoryMatrixBatchWithDepsCached', with the
drawn databases in place of the loaded ones.

An iteration's answers depend on its seed and number alone, never on the
other iterations, the order they run in or the number of cores.

What does not depend on the draw is not checked here: a demand whose chain
reaches a process the allocation gate refused is refused by the door a
deterministic request goes through, once, before a run starts.
-}
module MonteCarlo (
    DrawnBase (..),
    drawnDatabase,
    Base,
    baseDatabase,
    baseOf,
    Run (..),
    Validity (..),
    IterationOutcome (..),
    RunOutcome (..),
    runIterations,
    Coverage (..),
    coverageOf,
    Summary (..),
    summaryOf,
    maxIterations,
    largestExactInteger,
) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.DeepSeq (NFData, force)
import Control.Exception (SomeException, bracket_, evaluate, mask, throwIO, try)
import Control.Monad ((<=<))
import Data.Either (fromRight)
import Data.List (sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.Word (Word64)
import Database.MatrixBuild (DrawnCells (..), NoColumn, UncertainCell (..), UncertainIndex (..), UncertainLink (..), drawnCells, uncertainIndex)
import Draw (Factor (..), Iteration, LineKey, Seed, drawFactor, drawKey, drawnLineKey, factorValue, iterationHash)
import Matrix.Sparse (Extent (..))
import SharedSolver (CrossDBSolution (..), DepSolverLookup, Factorised (..), SharedSolver, computeInventoryMatrixBatchWithDepsCached, factorisedSolver, trustedPivot)
import Types
import UnitConversion (UnitConfig)

-- | A database at one iteration's draw, and the lines whose draw was cut at zero.
data DrawnBase = DrawnBase
    { dbDrawn :: !Database
    , dbCutAtZero :: !(S.Set LineKey)
    }

{- | The database with every line its index lists drawn: the loaded entries of
A and B kept, each drawn line's change added beside its own, which the
factorisation and the biosphere sum with it; and each link answering a drawn
line asking its supplier for that line's drawn amount. A matrix with no drawn
line is kept as it was loaded, so what was computed from it still serves.
-}
drawnDatabase :: Seed -> Iteration -> UncertainIndex -> Database -> Either Text DrawnBase
drawnDatabase seed iteration index db = do
    drawnBiosphere <- if V.null (uiBiosphere index) then Right (dbBiosphere db) else withEntries (dbBiosphereTriples db <> dcAdded biosphere) (dbBiosphere db)
    pure
        DrawnBase
            { dbDrawn =
                db
                    { dbTechnosphereTriples = if V.null (uiTechnosphere index) then dbTechnosphereTriples db else dbTechnosphereTriples db <> dcAdded technosphere
                    , dbBiosphere = drawnBiosphere
                    , dbCrossDBLinks = zipWith drawnLink [0 ..] (dbCrossDBLinks db)
                    }
            , dbCutAtZero = dcCutAtZero technosphere <> dcCutAtZero biosphere <> S.fromList [drawnLineKey (ulLine l) | (l, CutAtZero) <- M.elems linkFactors]
            }
  where
    technosphere, biosphere :: DrawnCells
    technosphere = drawnCells seed iteration (uiTechnosphere index)
    biosphere = drawnCells seed iteration (uiBiosphere index)

    linkFactors :: M.Map Int (UncertainLink, Factor)
    linkFactors = M.fromList [(ulLink l, (l, drawFactor (drawKey (iterationHash seed iteration) (ulLine l)) (ulSpread l))) | l <- uiLinks index]

    drawnLink :: Int -> CrossDBLink -> CrossDBLink
    drawnLink n link = maybe link (\(_, factor) -> link{cdlCoefficient = cdlCoefficient link * factorValue factor}) (M.lookup n linkFactors)

{- | What a run draws: the processes of a root database, and the databases they
reach, each read once for the whole run: a database reloaded meanwhile does
not enter it.
-}
data Run = Run
    { runUnits :: !UnitConfig
    , runWorkers :: !Int
    -- ^ How many iterations run at a time, each holding its own drawn copies and factors
    , runRootName :: !Text
    , runRoot :: !Base
    , runBases :: !(M.Map Text Base)
    -- ^ The other databases read before the run, those the deterministic solve reached
    , runDatabases :: !DepSolverLookup
    -- ^ Where to read a database only a draw reaches, once
    , runDemands :: ![ProcessId]
    , runSeed :: !Seed
    }

{- | Whether an iteration's answers can be read. The solver answers on a loop
close to singular, through a pivot that has lost most of its digits: such an
iteration is set aside and counted, not averaged in.
-}
data Validity
    = Valid
    | -- | The database whose drawn factorisation divided by this pivot.
      NearlySingular !Text !Double
    deriving (Eq, Show)

-- | One iteration: its answers, one per demand in order, or why a demand had none.
data IterationOutcome = IterationOutcome
    { ioIteration :: !Iteration
    , ioValidity :: !Validity
    , ioAnswers :: ![Either Text CrossDBSolution]
    , ioCutAtZero :: !(M.Map Text (S.Set LineKey))
    -- ^ The lines cut at zero, by database, only those that cut any.
    }

-- | The summaries of a run's iterations, in their order, and what no draw could reach.
data RunOutcome a = RunOutcome
    { roIterations :: ![a]
    , roNoColumn :: !(M.Map Text [NoColumn])
    -- ^ By database reached, the processes whose lines no draw moves, only those that have any.
    }

-- | A database as a run reads it, with its index.
data Base = Base
    { baseDatabase :: !Database
    , baseSolver :: !SharedSolver
    , baseIndex :: !UncertainIndex
    }

-- | A database and its solver as a run reads them, its index built here.
baseOf :: UnitConfig -> Database -> SharedSolver -> IO Base
baseOf unitConfig db solver = evaluate (Base db solver (uncertainIndex unitConfig db))

-- | A database at one iteration: its drawn copy, its solver, and its pivot when it was factorised again.
data Drawn = Drawn
    { drawnBase :: !DrawnBase
    , drawnSolver :: !SharedSolver
    , drawnPivot :: !(Maybe Double)
    }

{- | Run these iterations, at most 'runWorkers' at a time. Each iteration is
summarised, and the summary computed, before its place goes to the next: a
run holds the drawn copies and factors of that many iterations, and of the
summaries the rest. Each database is read, and its index built, once.
-}
runIterations :: (NFData a) => Run -> (IterationOutcome -> IO a) -> [Iteration] -> IO (RunOutcome a)
runIterations run summarise iterations = do
    known <- traverse (newMVar . Right . Just) (M.insert (runRootName run) (runRoot run) (runBases run))
    bases <- newMVar known
    slots <- newQSem (max 1 (runWorkers run))
    summaries <- mapConcurrently (bracket_ (waitQSem slots) (signalQSem slots) . (evaluate . force <=< summarise <=< iterationOf bases)) iterations
    read' <- M.map (fromRight Nothing) <$> (traverse readMVar =<< readMVar bases)
    pure
        RunOutcome
            { roIterations = summaries
            , roNoColumn = M.filter (not . null) (M.mapMaybe (fmap (uiNoColumn . baseIndex)) read')
            }
  where
    readBase :: MVar (M.Map Text (MVar (Either SomeException (Maybe Base)))) -> Text -> IO (Maybe Base)
    readBase bases name = memo bases name (traverse (uncurry (baseOf (runUnits run))) =<< runDatabases run name)

    iterationOf :: MVar (M.Map Text (MVar (Either SomeException (Maybe Base)))) -> Iteration -> IO IterationOutcome
    iterationOf bases iteration = do
        drawn <- newMVar M.empty
        let drawnOf :: Text -> IO (Maybe Drawn)
            drawnOf name = memo drawn name (traverse (drawBase iteration name) =<< readBase bases name)
            lookupDrawn :: DepSolverLookup
            lookupDrawn name = fmap (\d -> (dbDrawn (drawnBase d), drawnSolver d)) <$> drawnOf name
        root <- maybe (throwIO (userError "the root database of a run is always found")) pure =<< drawnOf (runRootName run)
        answers <- computeInventoryMatrixBatchWithDepsCached (runUnits run) lookupDrawn (dbDrawn (drawnBase root)) (runRootName run) (drawnSolver root) (runDemands run)
        found <- M.mapMaybe (fromRight Nothing) <$> (traverse readMVar =<< readMVar drawn)
        pure
            IterationOutcome
                { ioIteration = iteration
                , ioValidity = validity found
                , ioAnswers = answers
                , ioCutAtZero = M.filter (not . S.null) (M.map (dbCutAtZero . drawnBase) found)
                }

    drawBase :: Iteration -> Text -> Base -> IO Drawn
    drawBase iteration name base = do
        drawnOne <- either (throwIO . userError . T.unpack) pure (drawnDatabase (runSeed run) iteration (baseIndex base) (baseDatabase base))
        let drawnDb = dbDrawn drawnOne
        if V.null (uiTechnosphere (baseIndex base))
            then pure (Drawn drawnOne (baseSolver base) Nothing)
            else do
                Factorised solver held <- factorisedSolver name (dbTechnosphereTriples drawnDb) (fromIntegral (dbActivityCount drawnDb))
                pure (Drawn drawnOne solver (Just (smallestPivot held)))

    validity :: M.Map Text Drawn -> Validity
    validity reached = case [(name, pivot) | (name, Drawn{drawnPivot = Just pivot}) <- M.toList reached, pivot < trustedPivot] of
        (name, pivot) : _ -> NearlySingular name pivot
        [] -> Valid

{- | What a key maps to, computed by the first to ask, on its own thread, the
others waiting for it: two demands of one iteration reaching one database
draw and factorise it once. A computation that fails, or is cancelled, hands
its exception to whoever waits.
-}
memo :: forall v. MVar (M.Map Text (MVar (Either SomeException v))) -> Text -> IO v -> IO v
memo cells key compute = mask $ \restore -> do
    (mine, cell) <- modifyMVar cells claimed
    if mine
        then do
            result <- try (restore compute)
            putMVar cell result
            either throwIO pure result
        else either throwIO pure =<< restore (readMVar cell)
  where
    claimed :: M.Map Text (MVar (Either SomeException v)) -> IO (M.Map Text (MVar (Either SomeException v)), (Bool, MVar (Either SomeException v)))
    claimed known = case M.lookup key known of
        Just cell -> pure (known, (False, cell))
        Nothing -> do
            cell <- newEmptyMVar
            pure (M.insert key cell known, (True, cell))

{- | How much of a process's chain in one database a run draws: the lines of
the columns its deterministic solve scales, and how many of them state a
distribution. On the technosphere side, the lines bought from another
database count too. An entry is one line of one column, on both sides.
-}
data Coverage = Coverage
    { covTechnosphereDrawn :: !Int
    , covTechnosphereEntries :: !Int
    , covBiosphereDrawn :: !Int
    , covBiosphereEntries :: !Int
    }
    deriving (Eq, Show)

-- | The coverage of a database at the scaling a deterministic solve found for it.
coverageOf :: Base -> VU.Vector Double -> Coverage
coverageOf base scaling =
    Coverage
        { covTechnosphereDrawn = V.length (V.filter (scaled . ucColumn) (uiTechnosphere index)) + length (filter (linkScaled . ulLink) (uiLinks index))
        , covTechnosphereEntries = VU.length (VU.filter (\(SparseTriple _ j _) -> scaled j) (dbTechnosphereTriples db)) + V.length (V.filter consumerScaled links)
        , covBiosphereDrawn = V.length (V.filter (scaled . ucColumn) (uiBiosphere index))
        , covBiosphereEntries = VU.length (VU.filter (\(SparseTriple _ j _) -> scaled j) (dbBiosphereTriples db))
        }
  where
    index :: UncertainIndex
    index = baseIndex base
    db :: Database
    db = baseDatabase base
    scaled :: ProcessId -> Bool
    scaled j = maybe False (/= 0) (scaling VU.!? fromIntegral j)
    links :: V.Vector CrossDBLink
    links = V.fromList (dbCrossDBLinks db)
    consumerScaled :: CrossDBLink -> Bool
    consumerScaled link = maybe False scaled (findProcessId db (cdlConsumerActUUID link) (cdlConsumerProdUUID link))
    linkScaled :: Int -> Bool
    linkScaled n = maybe False consumerScaled (links V.!? n)

{- | The statistics of a sample, as numpy, pandas and R compute them by
default: a percentile interpolated linearly between the two values around
it (R's type 7), and the standard deviation of a sample, divided by n - 1
(numpy needs @ddof=1@ for it). None for an empty sample, and no deviation for
a sample of one.
-}
data Summary = Summary
    { smMean :: !Double
    , smSd :: !(Maybe Double)
    , smMedian :: !Double
    , smPercentile2_5 :: !Double
    , smPercentile97_5 :: !Double
    }
    deriving (Eq, Show)

summaryOf :: [Double] -> Maybe Summary
summaryOf [] = Nothing
summaryOf xs =
    Just
        Summary
            { smMean = mean
            , smSd = if n < 2 then Nothing else Just (sqrt (sum [(x - mean) ^ (2 :: Int) | x <- xs] / fromIntegral (n - 1)))
            , smMedian = percentile 0.5
            , smPercentile2_5 = percentile 0.025
            , smPercentile97_5 = percentile 0.975
            }
  where
    n :: Int
    n = length xs
    mean :: Double
    mean = sum xs / fromIntegral n
    sorted :: VU.Vector Double
    sorted = VU.fromList (sort xs)
    percentile :: Double -> Double
    percentile p =
        let h = p * fromIntegral (n - 1)
            lo = floor h
            hi = min (n - 1) (lo + 1)
         in sorted VU.! lo + (h - fromIntegral lo) * (sorted VU.! hi - sorted VU.! lo)

-- | The most iterations one request runs: a slice holds a scoring slot for its whole length.
maxIterations :: Int
maxIterations = 1000

-- | 2^53 - 1, the largest integer a browser reads exactly: the largest seed and iteration number a request takes.
largestExactInteger :: Word64
largestExactInteger = 9007199254740991
