{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

{- |
Module      : RecipeTrial
Description : What a write of a process model would change, scored without writing it

The files sent go through the functions of the write, up to the database it
would publish. That database is scored in a manager of its own
('Database.Manager.asideFor') and dropped: the engine, its journal and its
caches are left as they were.
-}
module RecipeTrial (
    TrialAsked (..),
    TrialRefusal (..),
    Trial (..),
    TriedProcess (..),
    Fate (..),
    Computed (..),
    TriedScore (..),
    TriedValue (..),
    Consumer (..),
    tryModel,
) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (readTVarIO)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Vector.Unboxed as VU
import GHC.Generics (Generic)

import API.Types.Activity (ActivityForAPI (..), ExchangeWithUnit)
import Config (DatabaseConfig (..))
import Database.Block (Row, rowText)
import Database.Cutoffs (CheckedSolution, chainRefusalSentence, checkedSolution)
import Database.Edit (WriteRefusal (..), reachable, refusalMessage, stillRequired, writeContext)
import Database.Journal (JournalOp (..), applyOp)
import Database.Manager
import Database.Recipe (Blocking (..))
import Database.RecipeFile (FileName, SupplierHome (..), Variant)
import Database.RecipeWrite (RecipesReport, Stopped (..), Tried (..), boughtByHand, tryRecipes)
import EcoSpold.Common (acrossCapabilities)
import Impact (PartScore (..), ProcessParts (..), checkSolution, newFlatWeights, processContributionsWith, scoreSolution, splitProcessParts, withheldDatabases)
import Method.Types (Method (..))
import Service (convertActivityForAPI)
import SharedSolver (computeInventoryMatrixWithDepsCached)
import Types

-- | The files a write would send, and what to score the processes they change with.
data TrialAsked = TrialAsked
    { taDatabase :: !Text
    , taFiles :: !(Map FileName (Maybe Text))
    , taCollection :: !CollectionName
    , taMethods :: ![Method]
    , taLimit :: !(Int -> Maybe Text)
    -- ^ Why the engine will not score this many processes at once, when it will not.
    }

data TrialRefusal
    = -- | The write would refuse it too, and there is nothing to compute.
      NothingToTry !WriteRefusal
    | -- | It changes more processes than this engine scores at once.
      TooMany !Text

data Trial = Trial
    { tlReport :: !RecipesReport
    -- ^ What the write would answer.
    , tlRefusals :: ![Text]
    -- ^ What would refuse the write.
    , tlProcesses :: ![TriedProcess]
    , tlUnchanged :: !Int
    -- ^ The processes of the model that neither change nor buy from one that does.
    , tlConsumers :: ![Consumer]
    }

-- | A process written by hand that buys from one the write would change.
data Consumer = Consumer
    { cnProcess :: !Row
    , cnBuysFrom :: !ProcessRef
    }

data TriedProcess = TriedProcess
    { tpVariant :: !Variant
    , tpProcess :: !ProcessRef
    , tpFate :: !Fate
    , tpHeldBack :: ![Blocking]
    -- ^ The checks that keep the write from making it.
    }

data Fate
    = Appears !Computed
    | Leaves !Computed
    | -- | Before, then after.
      Changes !Computed !Computed
    | -- | It is made today, and has no number any more.
      Stops !Computed !(NonEmpty Blocking)

data Computed = Computed
    { cpLines :: ![ExchangeWithUnit]
    , cpScores :: !(Either Text [TriedScore])
    -- ^ Or why its chain cannot be computed.
    }

data TriedScore = TriedScore
    { tsMethod :: !UUID
    , tsScore :: !(Either Text TriedValue)
    }
    deriving (Eq, Show, Generic, NFData)

data TriedValue = TriedValue
    { tvScore :: !Double
    , tvUnsigned :: !Double
    -- ^ The sum of what each process of the chain gives, without its sign, a withheld database counting for one.
    }
    deriving (Eq, Show, Generic, NFData)

{- | What a write of these files would change. The caller holds a scoring slot:
a trial holds a whole database beside the loaded one.
-}
tryModel :: DatabaseManager -> TrialAsked -> IO (Either TrialRefusal Trial)
tryModel manager asked = runExceptT $ do
    loaded <- maybe (nothing (NotLoaded name)) pure =<< liftIO (getDatabase manager name)
    if dcIsUploaded (ldConfig loaded) then pure () else nothing (NotWritable name)
    given <- liftIO (writeContext manager (ldDatabase loaded))
    tried <- withExceptT (NothingToTry . Malformed . NE.toList) (except (tryRecipes given (taFiles asked)))
    context <- liftIO (authorContext manager (ldDatabase loaded))
    edited <- withExceptT (NothingToTry . WriteFailed) (except (maybe (Right (ldDatabase loaded)) (applyOp context . RecipesChanged) (trWritten tried)))
    dependents <- liftIO (dependentsOf manager name)
    let moved = movedBetween dependents (ldDatabase loaded) edited
    maybe (pure ()) (throwE . TooMany) (taLimit asked (S.size moved))
    required <- liftIO (stillRequired manager name)
    before <- liftIO (computedIn manager asked moved)
    after <- liftIO (if S.null moved then pure M.empty else withMVar (dmFactorisationLock manager) (const (computedAside manager asked loaded{ldDatabase = edited} moved)))
    let made = M.fromList [(ref, variant) | (variant, ref) <- madeVariants (dbRecipes edited)]
        madeBefore = M.fromList [(ref, variant) | (variant, ref) <- madeVariants (dbRecipes (ldDatabase loaded))]
        process :: ProcessRef -> Maybe TriedProcess
        process ref = do
            let stopped = M.lookup ref (trStopped tried)
            variant <- M.lookup ref (M.unions [made, M.map soVariant (trStopped tried), madeBefore])
            fate <- fateOf Sides{sdBefore = M.lookup ref before, sdAfter = M.lookup ref after} (soWhy <$> stopped)
            pure TriedProcess{tpVariant = variant, tpProcess = ref, tpFate = fate, tpHeldBack = foldMap toList (M.lookup variant (trHeldBack tried))}
    pure
        Trial
            { tlReport = trReport tried
            , tlRefusals = trRefusals tried <> either (pure . refusalMessage) (const []) required
            , tlProcesses = sortOn tpVariant (mapMaybe process (S.toAscList moved))
            , tlUnchanged = S.size (M.keysSet made `S.difference` moved)
            , tlConsumers = [Consumer{cnProcess = row, cnBuysFrom = ref} | (ref, rows) <- M.toAscList (boughtByHand (ldDatabase loaded) moved), row <- distinct (toList rows)]
            }
  where
    name :: Text
    name = taDatabase asked

    nothing :: WriteRefusal -> ExceptT TrialRefusal IO a
    nothing = throwE . NothingToTry

    -- A process can buy the same thing on two lines.
    distinct :: [Row] -> [Row]
    distinct rows = M.elems (M.fromList [(rowText row, row) | row <- rows])

-- | A process before the write and after it, where it is there.
data Sides = Sides
    { sdBefore :: !(Maybe Computed)
    , sdAfter :: !(Maybe Computed)
    }

fateOf :: Sides -> Maybe (NonEmpty Blocking) -> Maybe Fate
fateOf sides stopped = case (sdBefore sides, sdAfter sides) of
    (Just was, Just is) -> Just (Changes was is)
    (Nothing, Just is) -> Just (Appears is)
    (Just was, Nothing) -> Just (maybe (Leaves was) (Stops was) stopped)
    (Nothing, Nothing) -> Nothing

-- | The loaded databases that buy from this one, however far.
dependentsOf :: DatabaseManager -> Text -> IO (Set Text)
dependentsOf manager name = (\loaded -> S.delete name (dependentsClosure loaded name)) <$> readTVarIO (dmLoadedDbs manager)

{- | The processes of the model that a write changes, and those whose chain
reaches one of them, before or after. One that buys from another database that
buys back from this one counts as reaching it.
-}
movedBetween :: Set Text -> Database -> Database -> Set ProcessRef
movedBetween dependents before after = S.unions (map reaching [before, after]) `S.intersection` (M.keysSet (written before) <> M.keysSet (written after))
  where
    touched :: Set ProcessRef
    touched = M.keysSet (M.filter not (M.mergeWithKey (\_ one other -> Just (one == other)) (False <$) (False <$) (written before) (written after)))

    written :: Database -> Map ProcessRef Written
    written db = M.fromList [(ref, writtenAs act) | (_, ref) <- madeVariants (dbRecipes db), Just act <- [getActivity db =<< processOf db ref]]

    reaching :: Database -> Set ProcessRef
    reaching db
        | S.null touched = S.empty
        | otherwise = S.fromList (mapMaybe (processIdToRef db . fromIntegral) (IS.toList (reachable (consumersIn db) (map fromIntegral (mapMaybe (processOf db) (S.toList touched <> roundabout db))))))

    roundabout :: Database -> [ProcessRef]
    roundabout db = [ProcessRef (cdlConsumerActUUID link) (cdlConsumerProdUUID link) | link <- dbCrossDBLinks db, cdlSourceDatabase link `S.member` dependents]

    consumersIn :: Database -> Int -> [Int]
    consumersIn db = \supplier -> IM.findWithDefault [] supplier consumers
      where
        consumers :: IM.IntMap [Int]
        consumers = IM.fromListWith (<>) [(fromIntegral row, [fromIntegral column]) | SparseTriple row column _ <- VU.toList (dbTechnosphereTriples db)]

-- | What a process is computed from: its place, and its lines without what is said about them.
data Written = Written
    { wnPlace :: !Text
    , wnLines :: ![WrittenLine]
    }
    deriving (Eq)

data WrittenLine = WrittenLine
    { wlFlow, wlUnit :: !UUID
    , wlSupplier :: !(Maybe RecordedSupplier)
    -- ^ With its database: two releases can give a process one identifier.
    , wlTaken :: !Bool
    , wlAmount :: !Double
    }
    deriving (Eq)

writtenAs :: Activity -> Written
writtenAs act = Written{wnPlace = activityLocation act, wnLines = map line (exchanges act)}
  where
    line :: Exchange -> WrittenLine
    line one = WrittenLine{wlFlow = exchangeFlowId one, wlUnit = exchangeUnitId one, wlSupplier = supplierOf one, wlTaken = exchangeIsInput one, wlAmount = exchangeAmount one}

    supplierOf :: Exchange -> Maybe RecordedSupplier
    supplierOf one = (RecordedSupplier Here <$> exchangeActivityLinkId one) <|> claimedRecord (exchangeSupplierClaim one)

processOf :: Database -> ProcessRef -> Maybe ProcessId
processOf db ref = findProcessId db (prActivity ref) (prProduct ref)

{- | These processes in the database as the write would leave it, linked to the
others as a write links it.
-}
computedAside :: DatabaseManager -> TrialAsked -> LoadedDatabase -> Set ProcessRef -> IO (Map ProcessRef Computed)
computedAside manager asked edited moved = do
    synonyms <- getMergedSynonymDB manager
    (db, solver) <- withRuntime name synonyms (ldDatabase edited)
    linked <- linkedAgain manager name edited{ldDatabase = db, ldSharedSolver = solver}
    aside <- asideFor manager name edited{ldDatabase = roDatabase linked, ldSharedSolver = solver}
    void (carryTables manager aside name (taCollection asked))
    computedIn (asideManager aside) asked moved
  where
    name :: Text
    name = taDatabase asked

-- | Those of these processes that the database of a manager holds, with their lines and their scores.
computedIn :: DatabaseManager -> TrialAsked -> Set ProcessRef -> IO (Map ProcessRef Computed)
computedIn manager asked moved =
    getDatabase manager name >>= \case
        Nothing -> pure M.empty
        Just loaded -> do
            units <- getMergedUnitConfig manager
            weights <- newFlatWeights
            let db = ldDatabase loaded
                computed :: (ProcessRef, ProcessId, Activity) -> IO (ProcessRef, Computed)
                computed (ref, pid, act) = do
                    solved <- computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) db name (ldSharedSolver loaded) pid
                    checked <- either (pure . Left) (fmap (first (chainRefusalSentence (activityName act))) . checkSolution manager SeeDetailedScores) solved
                    scores <- traverse (\solution -> traverse (scoreOf db solution) (taMethods asked)) checked
                    -- Unforced, a score would keep the whole solution it is read from.
                    kept <- evaluate (force scores)
                    pure (ref, Computed{cpLines = pfaExchanges (convertActivityForAPI db pid act), cpScores = kept})
                scoreOf :: Database -> CheckedSolution -> Method -> IO TriedScore
                scoreOf db' solution method = do
                    tables <- mapMethodToTablesCached manager name (taCollection asked) db' method
                    score <- scoreSolution manager (taCollection asked) method tables solution
                    parts <- processContributionsWith weights manager (taCollection asked) method tables solution
                    withheld <- withheldDatabases manager SeeDetailedScores (checkedSolution solution)
                    pure TriedScore{tsMethod = methodId method, tsScore = TriedValue <$> score <*> (unsigned . splitProcessParts withheld <$> parts)}
            M.fromList <$> acrossCapabilities computed [(ref, pid, act) | ref <- S.toList moved, Just pid <- [processOf db ref], Just act <- [getActivity db pid]]
  where
    name :: Text
    name = taDatabase asked

    unsigned :: ProcessParts -> Double
    unsigned parts = sum (M.map abs (ppShown parts)) + sum [abs (psScore part) | part <- ppWithheld parts]
