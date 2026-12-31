{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

{- | Scoring one method against one solved inventory, and saying which flows
and which activities made the score.

A method carrying regional characterization factors is scored from the
per-database scaling vectors rather than from the merged inventory, because a
factor that depends on where a flow occurs cannot be applied to a total that
has forgotten. Which of the two paths a method takes is a property of the
method, not of who is asking, so the choice belongs below every surface rather
than inside one of them.

The score and the flows that make it leave by the same path, which is what
keeps the shares summing to the total: a score taken from the dot product over
per-column weights and shares taken from a region-blind walk over the merged
inventory published percentages that added up to anything but a hundred.

Everything that publishes a score comes through here: the REST impact routes,
the two contributing endpoints and the assistant tools. A list by flow and a
list by activity are the same sum folded on its two axes, so they leave by the
same path as the score and add up to it.

The long-term policy travels with the solution rather than beside it. Dropping
the delayed emissions from an inventory cannot reach a path that reads columns,
a column not being a flow, so the regionalized path reads the policy and the
per-column sum those emissions were left out of. 'withLongTermPolicy' is the
one place that records it, so a filtered inventory and a policy saying otherwise
cannot be built.

Whether a method is scored that way is asked of every database the solution
reads, not of the root alone. A database's tables answer whether this method's
regional factors reached the flows /that/ database holds, and the root's
answered for all of them only as long as its flow closure kept reaching its
dependencies'. A root blind to them would otherwise score a dependency's
located emissions with one world factor, or with none.
-}
module Impact (
    scoreSolution,
    scoreSolutionWith,
    contributionsOf,
    processContributionsOf,
    FlatWeights,
    newFlatWeights,
    processContributionsWith,
    withLongTermPolicy,
    LicencedSolution (..),
    WithheldPart (..),
    PartScore (..),
    partitionByLicence,
    licencedSolution,
    checkSolution,
    Licences,
    licencesFor,
    checkUnder,
    solutionOfScaling,
    scoreParts,
    LicencedContributions (..),
    licencedContributionsOf,
    withheldDatabases,
    inventoryRefusal,
    ProcessParts (..),
    splitProcessParts,
    unknownInventoryFlows,
    warnUnknownFlowIds,
) where

import Control.Exception (evaluate)
import Control.Monad (forM, join, unless)
import Data.Bifunctor (first)
import Data.Containers.ListUtils (nubOrd)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Lazy as ML
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)

import Database.Cutoffs (ChainRefusal, CheckedSolution, GapIndex, checkedOf, checkedSolution, reshaped)
import Database.Manager (CollectionName, DatabaseManager (..), getGapIndex, getMergedFlowMetadata, getMergedUnitConfig, mapMethodToTablesCached, mkDepSolverLookup, refusingDatabases)
import Matrix (Inventory, Vector, applyBiosphereMatrix)
import Method.Mapping (
    FlowContribution (..),
    LCIAOutcome (..),
    LongTermMode (..),
    MethodTables (..),
    Participant (..),
    applyLongTermMode,
    computeLCIAScoreFromTables,
    contributionsAt,
    flatActivityWeights,
    inventoryContributions,
    placedFactors,
    regionalizedContributionsCrossDB,
    regionalizedProcessContributions,
    sumRegionalizedLCIAScoreCrossDB,
 )
import Method.Types (Method (..))
import Progress (ProgressLevel (..), reportProgress)
import SharedSolver (Reached (..))
import qualified SharedSolver
import Types (BioFlowDB, Database, Permission (..), ProcessId, UnitDB, includedSentence)

{- | The flows and units a solution is read with: those of the database it was
solved from, and behind them those of every other.
-}
solutionFlows :: DatabaseManager -> SharedSolver.CrossDBSolution -> IO (BioFlowDB, UnitDB)
solutionFlows dbManager = getMergedFlowMetadata dbManager . rootName

-- | The database a solution was solved from.
rootName :: SharedSolver.CrossDBSolution -> Text
rootName = reachedName . NE.head . SharedSolver.csScalings

{- | Record the long-term emission policy on a solution: drop the delayed
emissions from its inventory and say so, in one move.

Both halves are needed because the two scoring paths read different things. A
flat score reads the inventory and wants them gone; a regionalized score reads
the per-database scaling vectors, where they cannot be taken out, and wants to
be told. Setting one without the other is what let @exclude_long_term@ be
honoured by one path and ignored by the other.
-}
withLongTermPolicy :: DatabaseManager -> LongTermMode -> SharedSolver.CrossDBSolution -> IO SharedSolver.CrossDBSolution
withLongTermPolicy _ IncludeLongTerm sol = pure sol
withLongTermPolicy dbManager ExcludeLongTerm sol = do
    (mFlows, _) <- solutionFlows dbManager sol
    pure
        sol
            { SharedSolver.csInventory = applyLongTermMode mFlows ExcludeLongTerm (SharedSolver.csInventory sol)
            , SharedSolver.csLongTerm = ExcludeLongTerm
            }

{- | A solution split by what the licences of the databases it reads let a
reader see in detail: the part shown, and one part per dependency that keeps
its detail to itself, each to be answered as a single line.

The root is never one of them: what the requested database refuses is refused
before anything is solved, so a root revisited through a cycle stays shown.
-}
data LicencedSolution = LicencedSolution
    { lsWhole :: CheckedSolution
    -- ^ What the score is read on: the shown part and the withheld ones add up to it.
    , lsShown :: CheckedSolution
    , lsWithheld :: [WithheldPart]
    }

-- | One dependency's share of a solution, alone.
data WithheldPart = WithheldPart
    { wpDatabase :: Text
    , wpSolution :: CheckedSolution
    }

{- | Check a solution for a calculation that sums its chain, with the indexes
the manager keeps, and read its cut-offs under the licences for one
permission: named in the part the licences show, one count for each dependency
that keeps its detail, since the products it misses are part of that detail.
A database whose licence keeps the amounts of its exchanges to itself (it
refuses ReadInventory), the root's own included, is counted rather than named
too: an unsupplied input and what the chain asks of it are such amounts, as
the unlinked waste a batch drops under that licence is.
-}
checkSolution :: DatabaseManager -> Permission -> SharedSolver.CrossDBSolution -> IO (Either ChainRefusal CheckedSolution)
checkSolution dbManager permission sol = do
    licences <- licencesFor dbManager permission
    checkUnder (getGapIndex dbManager) licences sol

-- | The licences a check reads, read once by a caller that checks many solutions.
data Licences = Licences
    { lcAmountsKept :: S.Set Text
    -- ^ The databases whose licence keeps the amounts of their exchanges
    , lcRefusing :: S.Set Text
    -- ^ The databases whose licence refuses the permission the check is for
    }

-- | The licences the engine serves, for one permission.
licencesFor :: DatabaseManager -> Permission -> IO Licences
licencesFor dbManager permission = Licences <$> refusingDatabases dbManager ReadInventory <*> refusingDatabases dbManager permission

{- | 'checkSolution' under licences already read, each database's gap index
from the function given: a Monte Carlo run checks a drawn solution at every
iteration, and hands the indexes of the loaded databases, which a draw does
not change, where the manager's cache would keep one per name and be
overwritten at every iteration.
-}
checkUnder :: (Text -> Database -> IO GapIndex) -> Licences -> SharedSolver.CrossDBSolution -> IO (Either ChainRefusal CheckedSolution)
checkUnder indexFor licences sol = checkedOf indexFor (S.fromList (withheldNames (lcRefusing licences) sol) <> lcAmountsKept licences) sol

-- | The solution across databases of a scaling vector of @db@, one perturbed by a sensitivity for one.
solutionOfScaling :: DatabaseManager -> Database -> Text -> Vector -> IO (Either Text SharedSolver.CrossDBSolution)
solutionOfScaling dbManager db dbName x = do
    unitCfg <- getMergedUnitConfig dbManager
    fromMaybe (Left "cross-DB propagation returned empty result") . listToMaybe
        <$> SharedSolver.goWithDepsFromScalings unitCfg (mkDepSolverLookup dbManager) db dbName [] [Right x] 0

{- | Split a solution by the databases whose licence refuses a permission.

A part keeps every database of the solution and zeroes the vectors of the
others, rather than dropping them: whether a method is scored regionalized is
asked of the databases a solution lists, and a dependency dropped from the
list would switch the others to the flat path, scored with other tables, and
the parts would no longer add up to the score. A database listed twice (two
links reaching it, or a cycle) moves as one, its parts summed.

The inventory of a part is rebuilt the way the solver builds it, each
database's biosphere times its vector, then the long-term policy again. When
no dependency keeps anything the solution is returned as it is.
-}
partitionByLicence :: BioFlowDB -> S.Set Text -> CheckedSolution -> LicencedSolution
partitionByLicence flowDB refusing checkedSol
    | null withheld = LicencedSolution{lsWhole = checkedSol, lsShown = checkedSol, lsWithheld = []}
    | otherwise =
        LicencedSolution
            { lsWhole = checkedSol
            , lsShown = reshaped (const (keeping (`notElem` withheld))) checkedSol
            , lsWithheld = [WithheldPart{wpDatabase = name, wpSolution = reshaped (const (keeping (== name))) checkedSol} | name <- withheld]
            }
  where
    sol :: SharedSolver.CrossDBSolution
    sol = checkedSolution checkedSol

    scalings :: NE.NonEmpty Reached
    scalings = SharedSolver.csScalings sol

    withheld :: [Text]
    withheld = withheldNames refusing sol

    keeping :: (Text -> Bool) -> SharedSolver.CrossDBSolution
    keeping kept =
        let scalings' = fmap (\r -> if kept (reachedName r) then r else SharedSolver.atZero r) scalings
         in sol
                { SharedSolver.csScalings = scalings'
                , SharedSolver.csInventory =
                    applyLongTermMode flowDB (SharedSolver.csLongTerm sol) $
                        M.unionsWith (+) [applyBiosphereMatrix db sv | Reached name db sv <- NE.toList scalings, kept name]
                }

-- | The dependencies of a solution among the refusing databases, each once.
withheldNames :: S.Set Text -> SharedSolver.CrossDBSolution -> [Text]
withheldNames refusing sol =
    nubOrd [name | name <- map reachedName (NE.toList (SharedSolver.csScalings sol)), name /= rootName sol, name `S.member` refusing]

{- | 'partitionByLicence' under the licences the engine serves, of a solution
checked for a calculation that sums its chain, which is what a split is for.
-}
licencedSolution :: DatabaseManager -> Permission -> CheckedSolution -> IO LicencedSolution
licencedSolution dbManager permission checkedSol = do
    (mFlows, _) <- solutionFlows dbManager (checkedSolution checkedSol)
    refusing <- refusingDatabases dbManager permission
    pure (partitionByLicence mFlows refusing checkedSol)

-- | 'withheldNames' under the licences the engine serves.
withheldDatabases :: DatabaseManager -> Permission -> SharedSolver.CrossDBSolution -> IO [Text]
withheldDatabases dbManager permission sol = (`withheldNames` sol) <$> refusingDatabases dbManager permission

{- | Why the aggregated inventory of a solution is not answered, when it
sums the exchanges of a dependency whose licence keeps their amounts. A line
for that dependency could carry no amount, and the inventory without its part
would read as a total.
-}
inventoryRefusal :: DatabaseManager -> SharedSolver.CrossDBSolution -> IO (Maybe Text)
inventoryRefusal dbManager sol = fmap (includedSentence (rootName sol)) . listToMaybe <$> withheldDatabases dbManager ReadInventory sol

-- | What one database that keeps its detail adds to a score, in one number.
data PartScore = PartScore
    { psDatabase :: Text
    , psScore :: Double
    }

-- | Each withheld part's score, by the database that keeps it.
scoreParts ::
    DatabaseManager ->
    CollectionName ->
    Method ->
    MethodTables ->
    [WithheldPart] ->
    IO (Either Text [PartScore])
scoreParts dbManager collection method tables parts =
    sequence <$> traverse (\p -> fmap (PartScore (wpDatabase p)) <$> scoreSolution dbManager collection method tables (wpSolution p)) parts

{- | The flows of a score as the licences of its databases let them be read:
those of the part shown, with the flow UUIDs the merged metadata has no record
of, and one score per dependency that keeps what weighs in its scores. The
rows and those scores add up to the score.
-}
data LicencedContributions = LicencedContributions
    { lcRows :: [FlowContribution]
    , lcUnknown :: [UUID]
    , lcWithheld :: [PartScore]
    }

licencedContributionsOf ::
    DatabaseManager ->
    CollectionName ->
    Method ->
    MethodTables ->
    LicencedSolution ->
    IO (Either Text LicencedContributions)
licencedContributionsOf dbManager collection method tables LicencedSolution{lsShown = shown, lsWithheld = parts} = do
    rowsE <- contributionsOf dbManager collection method tables shown
    partsE <- scoreParts dbManager collection method tables parts
    pure (LicencedContributions <$> fmap fst rowsE <*> fmap snd rowsE <*> partsE)

{- | Every process's part of a score, split by the databases that keep theirs:
the parts shown, and each withheld database's parts summed into one. They add
up to the score.
-}
data ProcessParts = ProcessParts
    { ppShown :: M.Map (Text, ProcessId) Double
    , ppWithheld :: [PartScore]
    }

-- | A process id names its database, so nothing is solved again.
splitProcessParts :: [Text] -> M.Map (Text, ProcessId) Double -> ProcessParts
splitProcessParts names contributions =
    ProcessParts
        { ppShown = M.filterWithKey (\(name, _) _ -> name `notElem` names) contributions
        , ppWithheld = [PartScore name (sum [c | ((n, _), c) <- M.toList contributions, n == name]) | name <- names]
        }

{- | The score of one method against a cross-database solution.

A 'Left' is a scoring integrity error – a regionalized method with a gap it
cannot fill. It propagates rather than collapsing to a zero the consumer could
not tell from a real score.
-}
scoreSolution ::
    DatabaseManager ->
    -- | Reaches each dependency database's tables
    CollectionName ->
    Method ->
    MethodTables ->
    CheckedSolution ->
    IO (Either Text Double)
scoreSolution dbManager collection = scoreSolutionWith dbManager (\name db -> mapMethodToTablesCached dbManager name collection db)

{- | 'scoreSolution', each database's tables read through the given function:
a caller scoring many solutions of the same databases reads them once.
-}
scoreSolutionWith ::
    DatabaseManager ->
    -- | The tables of a method for a database, by the name it is loaded under
    (Text -> Database -> Method -> IO MethodTables) ->
    Method ->
    MethodTables ->
    CheckedSolution ->
    IO (Either Text Double)
scoreSolutionWith dbManager tablesOf method tables checkedSol = do
    let sol = checkedSolution checkedSol
    unitCfg <- getMergedUnitConfig dbManager
    (mFlows, mUnits) <- solutionFlows dbManager sol
    perDb <- perDatabaseTables tablesOf method sol
    label method $
        if anyRegionalized perDb
            then traverse evaluate (sumRegionalizedLCIAScoreCrossDB unitCfg mUnits mFlows ltMode (dmLocationHierarchy dbManager) perDb)
            else Right <$> evaluate (loScore (computeLCIAScoreFromTables unitCfg mUnits mFlows (SharedSolver.csInventory sol) tables))
  where
    ltMode :: LongTermMode
    ltMode = SharedSolver.csLongTerm (checkedSolution checkedSol)

{- | The flows that made that score, each with what it contributed and the
factor the score applied to it.

Same dispatch as 'scoreSolution', and that is the point: the rows sum to the
score because they are the same products, added in another order.

Returns what 'Method.Mapping.inventoryContributions' returns – the rows, and
the flow UUIDs the merged metadata has no record of, which the caller
surfaces.
-}
contributionsOf ::
    DatabaseManager ->
    CollectionName ->
    Method ->
    MethodTables ->
    CheckedSolution ->
    IO (Either Text ([FlowContribution], [UUID]))
contributionsOf dbManager collection method tables checkedSol = do
    let sol = checkedSolution checkedSol
    unitCfg <- getMergedUnitConfig dbManager
    (mFlows, mUnits) <- solutionFlows dbManager sol
    perDb <- perDatabaseTables (\name db -> mapMethodToTablesCached dbManager name collection db) method sol
    label method $
        if anyRegionalized perDb
            then pure (regionalizedContributionsCrossDB unitCfg mUnits mFlows ltMode perDb)
            else pure (Right (inventoryContributions unitCfg mUnits mFlows (SharedSolver.csInventory sol) tables))
  where
    ltMode :: LongTermMode
    ltMode = SharedSolver.csLongTerm (checkedSolution checkedSol)

{- | Whether any database of the solution carries factors that depend on where
a flow occurs. One that carries none is not evidence that the method has none:
it is evidence about that database's flows.
-}
anyRegionalized :: [Participant MethodTables] -> Bool
anyRegionalized = any (placedFactors . partTables)

{- | The activities that made that score, each with what it contributed.

The same sum as 'contributionsOf', folded on its other axis: a regionalized
score is @Σ_a s[a] · w[a]@ over activity columns, and one column is one process,
so the term is what that process contributed and there is nothing to walk. A
database whose tables caught none of the method's located factors is read flat
over its own slice, as the score reads it.

Same dispatch as the other two, and for the same reason: a method no database
locates is scored from the merged inventory with the root's tables, so its
activities are read from each slice with those same tables. Read with each
database's own, they would answer a total the impact routes do not publish,
because a root's tables and a dependency's need not agree on a dependency flow.

A process id is local to its database, so the key names both: the same id in
two databases is two processes.
-}
processContributionsOf ::
    DatabaseManager ->
    CollectionName ->
    Method ->
    -- | The root's tables, which a method no database locates is scored from
    MethodTables ->
    CheckedSolution ->
    IO (Either Text (M.Map (Text, ProcessId) Double))
processContributionsOf dbManager collection method tables checkedSol = do
    weights <- newFlatWeights
    processContributionsWith weights dbManager collection method tables checkedSol

{- | What one unit of each process brings to the methods read flat, worked out
the first time a solution asks for it. Good for the solutions of one database
of one manager, under one long-term policy: nothing else is in its keys.
-}
newtype FlatWeights = FlatWeights (IORef (ML.Map WeightsKey Vector))

data WeightsKey = WeightsKey
    { wkMethod :: !UUID
    , wkDatabase :: !Text
    , wkTables :: !ReadWith
    }
    deriving (Eq, Ord)

-- | Whose tables a database is read flat with.
data ReadWith = RootTables | OwnTables
    deriving (Eq, Ord)

newFlatWeights :: IO FlatWeights
newFlatWeights = FlatWeights <$> newIORef ML.empty

-- | Kept and given unevaluated: two threads asking for the same one share it, and nobody pays for one that is not read.
rememberedIn :: FlatWeights -> WeightsKey -> Vector -> IO Vector
rememberedIn (FlatWeights held) key weights =
    join . atomicModifyIORef' held $ \known -> case ML.lookup key known of
        Just found -> (known, pure found)
        Nothing -> (ML.insert key weights known, pure weights)

{- | 'processContributionsOf', for a caller reading many solutions of the same
database: the weights are worked out once for all of them.
-}
processContributionsWith ::
    FlatWeights ->
    DatabaseManager ->
    CollectionName ->
    Method ->
    MethodTables ->
    CheckedSolution ->
    IO (Either Text (M.Map (Text, ProcessId) Double))
processContributionsWith weights dbManager collection method tables checkedSol = do
    let sol = checkedSolution checkedSol
    unitCfg <- getMergedUnitConfig dbManager
    (mFlows, mUnits) <- solutionFlows dbManager sol
    perDb <- perDatabaseTables (\name db -> mapMethodToTablesCached dbManager name collection db) method sol
    let ltMode = SharedSolver.csLongTerm sol
        flatWeights :: ReadWith -> MethodTables -> Participant MethodTables -> IO Vector
        flatWeights readWith by part =
            rememberedIn
                weights
                WeightsKey{wkMethod = methodId method, wkDatabase = partName part, wkTables = readWith}
                (flatActivityWeights unitCfg mUnits mFlows ltMode (partDatabase part) by)
        named :: Participant MethodTables -> M.Map ProcessId Double -> M.Map (Text, ProcessId) Double
        named part = M.mapKeysMonotonic (partName part,)
        regional, flat :: Participant MethodTables -> IO (Either Text (M.Map (Text, ProcessId) Double))
        regional part = (\own -> named part <$> regionalizedProcessContributions ltMode own part) <$> flatWeights OwnTables (partTables part) part
        flat part = Right . named part . contributionsAt (partScaling part) (partDatabase part) <$> flatWeights RootTables tables part
    label method (fmap (M.unionsWith (+)) . sequence <$> traverse (if anyRegionalized perDb then regional else flat) perDb)

{- | The flows of an inventory the merged metadata has no record of.

A flow nothing describes is a flow nothing can characterize, and a score that
quietly leaves it out is a score nobody can tell from a complete one. Read from
the inventory rather than from the rows a score produced: those name what was
characterized, which is the other question.
-}
unknownInventoryFlows :: BioFlowDB -> Inventory -> [UUID]
unknownInventoryFlows mFlows inventory =
    [fid | (fid, qty) <- M.toList inventory, qty /= 0, not (M.member fid mFlows)]

-- | Say so, naming the surface that asked.
warnUnknownFlowIds :: Text -> [UUID] -> IO ()
warnUnknownFlowIds surface unknown =
    unless (null unknown) $
        reportProgress Warning $
            "["
                <> T.unpack surface
                <> "] "
                <> show (length unknown)
                <> " inventory flow UUID(s) absent from merged FlowDB – characterization incomplete. Samples: "
                <> show (take 3 unknown)

-- | Each database of the solution, with this method's tables built against it.
perDatabaseTables ::
    (Text -> Database -> Method -> IO MethodTables) ->
    Method ->
    SharedSolver.CrossDBSolution ->
    IO [Participant MethodTables]
perDatabaseTables tablesOf method sol =
    forM (NE.toList (SharedSolver.csScalings sol)) $ \(Reached n d sv) -> do
        tbls <- tablesOf n d method
        pure (Participant n d sv tbls)

-- | Name the method in front of whatever went wrong, once for both paths.
label :: Method -> IO (Either Text a) -> IO (Either Text a)
label method = fmap (first (("[LCIA " <> methodName method <> "] ") <>))
