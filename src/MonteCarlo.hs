{-# LANGUAGE OverloadedStrings #-}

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
-}
module MonteCarlo (
    DrawnBase (..),
    drawnDatabase,
    Validity (..),
    IterationOutcome (..),
    runIterations,
) where

import Control.Concurrent.Async (Async, async, mapConcurrently, wait)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import Database.MatrixBuild (DrawnCells (..), UncertainIndex (..), UncertainLink (..), drawnCells, uncertainIndex)
import Draw (Factor (..), Iteration, LineKey, Seed, drawFactor, drawKey, drawnLineKey, factorValue, iterationHash)
import Matrix.Sparse (Extent (..))
import SharedSolver (CrossDBSolution (..), DepSolverLookup, SharedSolver, computeInventoryMatrixBatchWithDepsCached, factorisedSolver, trustedPivot)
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
line asking its supplier for that line's drawn amount.
-}
drawnDatabase :: Seed -> Iteration -> UncertainIndex -> Database -> DrawnBase
drawnDatabase seed iteration index db =
    DrawnBase
        { dbDrawn =
            db
                { dbTechnosphereTriples = dbTechnosphereTriples db <> dcAdded technosphere
                , dbBiosphere = byColumn (dbBiosphereTriples db <> dcAdded biosphere)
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

-- | A database drawn and factorised for one iteration.
data Solved = Solved
    { sBase :: !DrawnBase
    , sSolver :: !SharedSolver
    , sExtent :: !Extent
    }

{- | Run these iterations of the processes of the root database, at most
@workers@ at a time. Each database's index is built once for the whole run.
-}
runIterations :: UnitConfig -> Int -> DepSolverLookup -> Text -> Database -> [ProcessId] -> Seed -> [Iteration] -> IO [IterationOutcome]
runIterations unitConfig workers depLookup rootName rootDb pids seed iterations = do
    indexes <- newMVar M.empty
    slots <- newQSem (max 1 workers)
    mapConcurrently (bracket_ (waitQSem slots) (signalQSem slots) . runOne indexes) iterations
  where
    runOne :: MVar (M.Map Text UncertainIndex) -> Iteration -> IO IterationOutcome
    runOne indexes iteration = do
        drawn <- newMVar M.empty
        let solvedFor :: Text -> Database -> IO Solved
            solvedFor name db = memo drawn name (solve iteration name db =<< indexOf indexes name db)
            lookupDrawn :: DepSolverLookup
            lookupDrawn name = depLookup name >>= traverse (\(db, _) -> (\s -> (dbDrawn (sBase s), sSolver s)) <$> solvedFor name db)
        root <- solvedFor rootName rootDb
        answers <- computeInventoryMatrixBatchWithDepsCached unitConfig lookupDrawn (dbDrawn (sBase root)) rootName (sSolver root) pids
        reached <- traverse wait =<< readMVar drawn
        pure
            IterationOutcome
                { ioIteration = iteration
                , ioValidity = validity reached
                , ioAnswers = map (>>= finite) answers
                , ioCutAtZero = M.filter (not . S.null) (M.map (dbCutAtZero . sBase) reached)
                }

    solve :: Iteration -> Text -> Database -> UncertainIndex -> IO Solved
    solve iteration name db index = do
        let base = drawnDatabase seed iteration index db
            drawnDb = dbDrawn base
        (solver, held) <- factorisedSolver name (dbTechnosphereTriples drawnDb) (fromIntegral (dbActivityCount drawnDb))
        pure (Solved base solver held)

    indexOf :: MVar (M.Map Text UncertainIndex) -> Text -> Database -> IO UncertainIndex
    indexOf indexes name db = modifyMVar indexes $ \known -> case M.lookup name known of
        Just index -> pure (known, index)
        Nothing -> let index = uncertainIndex unitConfig db in index `seq` pure (M.insert name index known, index)

    validity :: M.Map Text Solved -> Validity
    validity reached = case [(name, smallestPivot (sExtent s)) | (name, s) <- M.toList reached, smallestPivot (sExtent s) < trustedPivot] of
        (name, pivot) : _ -> NearlySingular name pivot
        [] -> Valid

    finite :: CrossDBSolution -> Either Text CrossDBSolution
    finite solution
        | all (\v -> not (isNaN v || isInfinite v)) (csInventory solution) = Right solution
        | otherwise = Left "the drawn inventory is not finite"

{- | What a key maps to, computed by the first to ask, the others waiting for
it: two demands of one iteration reaching one database draw and factorise it
once.
-}
memo :: MVar (M.Map Text (Async a)) -> Text -> IO a -> IO a
memo cells key compute = wait =<< modifyMVar cells (\known -> maybe (fresh known) (\cell -> pure (known, cell)) (M.lookup key known))
  where
    fresh known = do
        cell <- async compute
        pure (M.insert key cell known, cell)
