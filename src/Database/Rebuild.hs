{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
Module      : Database.Rebuild
Description : How a changed activity set becomes a database again (pure)

Editing a database is two things: deciding what changes, which is effectful
(the registry, the files, the solver – "Database.Edit"), and turning the
changed activity set back into a 'Database', which is not. This module is the
second half, and nothing here touches the manager or the disk.

The split is what lets anything below the effectful editor apply an edit.
Every function is @Database -> Either Text Database@ or smaller, so the same
primitives serve a live mutation and a replay of edits recorded earlier.

The rebuild reuses the exact pure builders that back a freshly-loaded database
('buildInterningTables' / 'buildTechTriples' / 'buildBioTriples' /
'buildProductIndex' / 'buildIndexesWithProcessIds'), so an edited database is
indistinguishable from one that was loaded that way to begin with.
-}
module Database.Rebuild (
    -- * Delete
    deleteActivities,
    deleteActivitiesWith,

    -- * Insert and replace
    insertActivities,
    replaceActivities,
    changeProducts,

    -- * The process model
    AdoptedFlows (..),
    RecipesWritten (..),
    Transfer (..),
    Moved (..),
    takenIn,
    keptIn,
    onlyWritten,
    changesFrom,
    withChanges,
    applyRecipes,
    applyTransfer,
    withAdopted,
    identityWords,

    -- * The rebuild itself
    rebuildFromActivities,

    -- * Identity
    processKey,
    resolveProcess,
) where

import Data.Bifunctor (first)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V

import BioRows (namePlaces)
import Data.Maybe (isNothing)
import Database (buildIndexesWithProcessIds, buildProductIndex)
import Database.Allocation (producerKeyOf)
import Database.Author (AuthorContext (..), IdentityWords (..), ResolvedInsert (..), spelledBy)
import Database.Block (Row (..), Written (..), askedFor, blockProducts, dividedProcesses, heldRows, partOfWhole, processName, productKey, refuseMade, rowActivity, rowActivityId, rowProducts, vocabularyOf, writtenOf)
import Database.KeptProcess (KeptProcess, keptActivity)
import Database.Line (ProcessTexts (..), lookupUnit, unitTable)
import Database.MatrixBuild (
    InterningTables (..),
    buildBioTriples,
    buildInterningTables,
    buildTechTriples,
    collectBioFlowOrder,
 )
import Database.Recipe (Blocking, Described (..), described)
import Database.RecipeFile (FileName, Variant, bookTexts, byRecipe, readBook)
import Types (
    Activity (..),
    BiosphereFlow (..),
    Block (..),
    Database (..),
    Exchange (..),
    ExchangeLocation (..),
    FlowsByCAS (..),
    FlowsByName (..),
    ProcessId,
    ProcessRef (..),
    Recipes (..),
    TechnosphereFlow (..),
    UUID,
    Unit (..),
    WasteFlow (..),
    biosphereMatrix,
    exchanges,
    findProcessId,
    findProcessIdByActivityUUID,
    madeVariants,
    packExchanges,
    parseProcessRef,
    processIdToRef,
    processRefText,
    readExchangeLocation,
 )
import UnitConversion (UnitConfig, defaultUnitConfig)

-- ---------------------------------------------------------------------------
-- Delete
-- ---------------------------------------------------------------------------

{- | Remove a set of activities (by 'ProcessId') and rebuild every dependent
structure. Uses 'defaultUnitConfig'; effectful call sites that carry a merged
unit config (the only place where non-SI conversions matter) should call
'deleteActivitiesWith' instead so a coefficient is never silently dropped on
an unknown-unit conversion.
-}
deleteActivities :: [ProcessId] -> Database -> Either Text Database
deleteActivities = deleteActivitiesWith defaultUnitConfig

{- | 'deleteActivities' with an explicit 'UnitConfig'.

Steps, all pure:

  1. Resolve the delete set to the @(activityUUID, productUUID)@ keys it
     occupies in 'dbProcessIdTable', validating that every requested
     'ProcessId' exists (no silent skip).
  2. Split on those keys; for every surviving activity, UNLINK any technosphere
     / waste exchange whose @(activityLink, flow)@ pointed at a deleted key –
     clear its activity link, keeping on the exchange the location the supplier
     supplied from ('unlinkActivity').
  3. Rebuild interning tables, indexes, matrices and the product index from
     the surviving activity map via the shared loader builders.

Fails (Left) when an out-of-range 'ProcessId' is requested, or when matrix
construction reports an inconsistency (e.g. an unknown unit conversion under
the given config), when the request takes a process the model computes, which
the rebuild would compute again, or when it takes some of the products of a whole
process and leaves the others: all of them together take the whole process. A
result with no process is a database like any other: whether a delete may empty
one is the caller's to decide ('Database.Journal.applyOp').
-}
deleteActivitiesWith :: UnitConfig -> [ProcessId] -> Database -> Either Text Database
deleteActivitiesWith unitConfig pids db = do
    deletedKeys <- resolveDeleteKeys db pids
    refuseMade db deletedKeys
    let written = writtenOf db
    case partOfWhole (dbTechFlows db) written deletedKeys of
        [] -> Right ()
        refusals@(_ : _) -> Left (T.unwords refusals)
    -- The two halves come from one split, because the survivors are unlinked
    -- against what the other half says: where each deleted activity supplied
    -- from, which after the delete nothing else records.
    let (removed, survivors) = M.partitionWithKey (\key _ -> S.member key deletedKeys) (heldRows db)
        unlink = unlinkActivity survivors (M.map suppliedFrom removed)
        stays :: UUID -> Block -> Bool
        stays activity block = all ((`M.member` survivors) . productKey) (blockProducts activity block)
    rebuildFromActivities
        unitConfig
        db
        Written
            { wrProcesses = M.map unlink (M.withoutKeys (wrProcesses written) deletedKeys)
            , wrBlocks = M.map (\block -> block{blWhole = unlink (blWhole block)}) (M.filterWithKey stays (wrBlocks written))
            , wrRecipes = wrRecipes written
            }

{- | Resolve each requested 'ProcessId' to its @(activityUUID, productUUID)@ key.
Every id must be in range – an out-of-range id is a caller error, surfaced as
'Left' rather than silently ignored. The result is a 'Set' so membership tests
during unlinking are @O(log n)@.
-}
resolveDeleteKeys :: Database -> [ProcessId] -> Either Text (S.Set (UUID, UUID))
resolveDeleteKeys db = fmap S.fromList . traverse (fmap productKey . processKey db)

-- | Where an activity supplied from, as an exchange buying from it would state it.
suppliedFrom :: Activity -> ExchangeLocation
suppliedFrom = readExchangeLocation . activityLocation

{- | Reset technosphere / waste exchanges on a surviving activity whose producer
link no longer resolves to a surviving @(activityUUID, productUUID)@ key.

The link target is exactly that pair: 'findProducer' resolves
@(activityLink, flowId)@ against the interning table, so a multi-product
activity that keeps at least one product stays a valid target for exchanges
pointing at a *surviving* product, while exchanges pointing at a deleted
product are unlinked. A parent's block kept whole answers its coproducts under
their own keys ('producerKeyOf'), and keeps them while it survives. A biosphere exchange has no producer link and is
returned unchanged. An already-orphan link stays orphan.

An unlinked line keeps the location its supplier supplied from, when it states
none of its own. The link was the whole of what said where a line bought, so
dropping it and nothing else leaves a row asking for a product with no
geography at all: exported and read back, it is answered by whichever activity
of any country the ranking puts first, which is how a foreground exported away
from its background comes home buying its electricity somewhere it never did.
A location the line already states is the source's own word and is left alone.
-}
unlinkActivity :: M.Map (UUID, UUID) Activity -> M.Map (UUID, UUID) ExchangeLocation -> Activity -> Activity
unlinkActivity survivors removed act =
    act{activityLines = packExchanges (map unlinkExchange (exchanges act))}
  where
    dangling :: UUID -> UUID -> Bool
    dangling link flow = isNothing (producerKeyOf survivors (link, flow))

    supplied :: UUID -> UUID -> Maybe ExchangeLocation
    supplied link flow = M.lookup (link, flow) removed

    unlinkExchange :: Exchange -> Exchange
    unlinkExchange ex = case ex of
        BiosphereExchange{} -> ex
        TechnosphereExchange{techActivityLinkId = Just link, techFlowId = flow}
            | dangling link flow ->
                ex
                    { techActivityLinkId = Nothing
                    , techLocation = keptLocation (techLocation ex) (supplied link flow)
                    }
        TechnosphereExchange{} -> ex
        WasteExchange{waActivityLinkId = Just link, waFlowId = flow}
            | dangling link flow ->
                ex
                    { waActivityLinkId = Nothing
                    , waLocation = keptLocation (waLocation ex) (supplied link flow)
                    }
        WasteExchange{} -> ex

-- | The line's own location, or the removed supplier's where it states none.
keptLocation :: ExchangeLocation -> Maybe ExchangeLocation -> ExchangeLocation
keptLocation LocationNone (Just gone) = gone
keptLocation stated _ = stated

{- | Rebuild a 'Database' from its processes as written, reusing the exact pure
builders that back a freshly-loaded database. The whole processes are divided
here and those of the model computed, and the database keeps the whole processes
and the model handed over, not the ones it held. Flow /
unit tables are carried over unchanged: deletion removes activities, never the
flow or unit vocabulary, so a relink can still resolve the surviving links.
Runtime fields (synonym, flow-name, BM25 indexes) are reset to their unloaded
state; the effectful caller re-attaches them with the merged synonym DB.
-}
rebuildFromActivities :: UnitConfig -> Database -> Written -> Either Text Database
rebuildFromActivities unitConfig db written = do
    activities <- dividedProcesses (vocabularyOf unitConfig db) written
    let tables = buildInterningTables activities
        indexes = buildIndexesWithProcessIds (itActivities tables) (itProcessIdTable tables)
        named = namePlaces (dbBioFlows db)
        bioFlowUUIDs = collectBioFlowOrder named (itActivities tables)
        bioTriples = buildBioTriples named bioFlowUUIDs tables
        productIndex = buildProductIndex (itProcessIdTable tables) (dbTechFlows db)
     in do
            (techTriples, _warnings) <- buildTechTriples unitConfig (dbUnits db) tables
            biosphere <- biosphereMatrix bioFlowUUIDs (itActivityCount tables) bioTriples
            Right
                db
                    { dbProcessIdTable = itProcessIdTable tables
                    , dbProcessIdLookup = itProcessIdLookup tables
                    , dbActivityUUIDIndex = itActivityUUIDIndex tables
                    , dbProductIndex = productIndex
                    , dbActivities = itActivities tables
                    , dbIndexes = indexes
                    , dbBlocks = wrBlocks written
                    , dbRecipes = wrRecipes written
                    , dbTechnosphereTriples = techTriples
                    , dbBiosphere = biosphere
                    , dbActivityIndex = V.generate (fromIntegral (itActivityCount tables)) fromIntegral
                    , -- Cross-DB links may now reference deleted activities; clear so a
                      -- subsequent relink rebuilds them against the surviving set.
                      dbCrossDBLinks = []
                    , -- Linking stats describe the pre-delete set (input count, completeness,
                      -- missing suppliers); reset to the fresh-load default so the setup/status
                      -- endpoint never reports stale numbers until the next relink.
                      dbLinkingStats = mempty
                    , -- Runtime-only indexes are reset; re-attached by the effectful caller.
                      dbSynonymDB = Nothing
                    , dbFlowsByName = FlowsByName M.empty
                    , dbFlowsByCAS = FlowsByCAS M.empty
                    , dbProductSearchIndex = M.empty
                    , dbBM25Index = Nothing
                    }

-- ---------------------------------------------------------------------------
-- Insert / replace
-- ---------------------------------------------------------------------------

{- | Whether a batch means to add rows the database does not have, or to
rewrite rows it does. There is deliberately no upsert: a mistyped identity
must fail, not quietly become a second copy of an activity the author thought
they were correcting.
-}
data WriteIntent = Insert | Replace

{- | Add authored activities to a database and rebuild everything that depends
on them.

Every key must be absent – 'Database.Author' mints identity from the activity's
own name, location, product and unit, so a key that already exists means the
author is re-describing something the database already holds and wants
'replaceActivities' instead.
-}
insertActivities :: UnitConfig -> [ResolvedInsert] -> Database -> Either Text Database
insertActivities = applyResolved Insert

{- | Rewrite activities the database already holds, keeping their identity.

Every key must be present, and none that of a process the model computes.
Replacing keeps the old version's flows in the vocabulary, exactly as deletion
does: a flow no activity uses any more is inert, and dropping it would break a
relink that still resolves through it.
-}
replaceActivities :: UnitConfig -> [ResolvedInsert] -> Database -> Either Text Database
replaceActivities = applyResolved Replace

{- | Shared write path. The vocabulary the batch brings (its product flows and
any new biosphere flows) lands in the same step as the activities that
reference it, so no intermediate value exists in which an exchange points at a
flow the database cannot name.

An empty batch returns the database untouched rather than rebuilding: a
rebuild resets cross-database links ('rebuildFromActivities'), so treating "no
activities to write" as a no-op is what keeps a caller's empty request from
silently unlinking the database.
-}
applyResolved :: WriteIntent -> UnitConfig -> [ResolvedInsert] -> Database -> Either Text Database
applyResolved intent unitConfig inserts db
    | null inserts = Right db
    | otherwise = do
        checkKeys intent (heldRows db) written
        case intent of
            Insert -> Right ()
            Replace -> refuseMade db (S.fromList (map productKey written))
        checkAlone intent db rows
        rebuildFromActivities unitConfig (withVocabulary inserts db) (foldl' putRow (writtenOf db) rows)
  where
    rows :: [Row]
    rows = map riRow inserts

    written :: [ProcessRef]
    written = concatMap rowProducts rows

{- | Put a process in the place of every process of its activity: it makes other
products, so the ones it made alone or together are not its own any more.
Whether something still consumes them is the caller's to judge
('Database.Author.withProducts').
-}
changeProducts :: UnitConfig -> ResolvedInsert -> Database -> Either Text Database
changeProducts unitConfig insert db = rebuildFromActivities unitConfig (withVocabulary [insert] db) (putRow without row)
  where
    row :: Row
    row = riRow insert

    without :: Written
    without =
        let written = writtenOf db
         in Written
                { wrProcesses = M.filterWithKey (\(activity, _) _ -> activity /= rowActivityId row) (wrProcesses written)
                , wrBlocks = M.delete (rowActivityId row) (wrBlocks written)
                , wrRecipes = wrRecipes written
                }

putRow :: Written -> Row -> Written
putRow held row = case row of
    ProcessRow ref act -> held{wrProcesses = M.insert (productKey ref) act (wrProcesses held)}
    WholeRow activity block -> held{wrBlocks = M.insert activity block (wrBlocks held)}

withVocabulary :: [ResolvedInsert] -> Database -> Database
withVocabulary inserts =
    withAdopted AdoptedFlows{afTech = concatMap riNewTechFlows inserts, afWaste = concatMap riNewWasteFlows inserts, afBio = concatMap riNewBioFlows inserts, afUnits = []}

-- ---------------------------------------------------------------------------
-- The process model
-- ---------------------------------------------------------------------------

-- | The flows and the units a write brings, of those the database does not hold yet.
data AdoptedFlows = AdoptedFlows
    { afTech :: ![TechnosphereFlow]
    , afWaste :: ![WasteFlow]
    , afBio :: ![BiosphereFlow]
    , afUnits :: ![Unit]
    }
    deriving (Eq, Show)

instance Semigroup AdoptedFlows where
    a <> b = AdoptedFlows{afTech = afTech a <> afTech b, afWaste = afWaste a <> afWaste b, afBio = afBio a <> afBio b, afUnits = afUnits a <> afUnits b}

instance Monoid AdoptedFlows where
    mempty = AdoptedFlows{afTech = [], afWaste = [], afBio = [], afUnits = []}

{- | What a write of the process model resolved. It asks nothing of another
database, so a replay applies it as the write itself did.
-}
data RecipesWritten = RecipesWritten
    { rwFiles :: !(M.Map FileName (Maybe Text))
    -- ^ The files this write changed, 'Nothing' for one it removed.
    , rwFlows :: !AdoptedFlows
    , rwMade :: !(M.Map Variant (Maybe ProcessRef))
    -- ^ The variants this write made, or gave another process, 'Nothing' for one it no longer makes. The others stay.
    }
    deriving (Eq, Show)

-- | What has to be written to go from one to the other, 'Nothing' for what leaves.
changesFrom :: (Ord k, Eq v) => M.Map k v -> M.Map k v -> M.Map k (Maybe v)
changesFrom before after = M.union (M.map Just (M.differenceWith unlessSame after before)) (Nothing <$ M.difference before after)
  where
    unlessSame :: (Eq a) => a -> a -> Maybe a
    unlessSame new old = if new == old then Nothing else Just new

withChanges :: (Ord k) => M.Map k (Maybe v) -> M.Map k v -> M.Map k v
withChanges changes before = M.mapMaybe id (M.union changes (M.map Just before))

-- | Two writes as one: applying it gives what applying the first, then the second, gives.
instance Semigroup RecipesWritten where
    a <> b = RecipesWritten{rwFiles = M.union (rwFiles b) (rwFiles a), rwFlows = rwFlows a <> rwFlows b, rwMade = M.union (rwMade b) (rwMade a)}

-- | A write of the model, with the processes that change sides with it.
data Transfer = Transfer
    { tnWritten :: !RecipesWritten
    , tnMoved :: !(M.Map ProcessRef Moved)
    }
    deriving (Eq, Show)

data Moved
    = -- | Written by hand before, made by a variant from now on.
      TakenOver
    | -- | Made by a variant before, written by hand from now on.
      KeptOut !KeptProcess
    deriving (Eq, Show)

onlyWritten :: RecipesWritten -> Transfer
onlyWritten written = Transfer{tnWritten = written, tnMoved = M.empty}

takenIn :: Transfer -> S.Set ProcessRef
takenIn transfer = M.keysSet (tnMoved transfer) S.\\ M.keysSet (keptIn transfer)

keptIn :: Transfer -> M.Map ProcessRef KeptProcess
keptIn = M.mapMaybe kept . tnMoved
  where
    kept :: Moved -> Maybe KeptProcess
    kept = \case
        TakenOver -> Nothing
        KeptOut process -> Just process

{- | Put a written model in the database of the context, and compute its
processes. Refused when the files mean nothing, when a variant that is made
cannot be computed, or when its texts do not give the identifier it is made
under: it would be another process. What only protects the person who writes is
not asked here ('Database.RecipeFile.judge').
-}
applyRecipes :: AuthorContext -> RecipesWritten -> Either Text Database
applyRecipes ctx = applyTransfer ctx . onlyWritten

{- | A write of the model that takes over processes written by hand, or that
keeps some of those the model made. Refused, besides what refuses any write,
when a process is not on the side it is said to leave, or not on the other one
afterwards.
-}
applyTransfer :: AuthorContext -> Transfer -> Either Text Database
applyTransfer ctx transfer = do
    book <- first (T.intercalate "; " . NE.toList) (readBook (withChanges (rwFiles written) (bookTexts (rsBook held))))
    let recipes = Recipes{rsBook = book, rsMade = byRecipe (withChanges (rwMade written) (M.fromList (madeVariants held)))}
    case misnamed ctx{acDb = db} recipes of
        [] -> do
            refuse "is not written by hand" (S.filter ((`M.notMember` byHand) . productKey) taken)
            refuse "is made by no variant" (taken S.\\ madeIn recipes)
            refuse "was not made by the process model" (M.keysSet kept S.\\ madeIn held)
            refuse "is still made by the process model" (M.keysSet kept `S.intersection` madeIn recipes)
            rows <- M.traverseWithKey (keptActivity db) kept
            rebuildFromActivities (acUnitConfig ctx) db before{wrProcesses = M.union (M.mapKeysMonotonic productKey rows) (M.withoutKeys byHand (S.map productKey taken)), wrRecipes = recipes}
        reasons@(_ : _) -> Left (T.intercalate "; " reasons)
  where
    written :: RecipesWritten
    written = tnWritten transfer

    taken :: S.Set ProcessRef
    taken = takenIn transfer

    kept :: M.Map ProcessRef KeptProcess
    kept = keptIn transfer

    before :: Written
    before = writtenOf (acDb ctx)

    byHand :: M.Map (UUID, UUID) Activity
    byHand = wrProcesses before

    madeIn :: Recipes -> S.Set ProcessRef
    madeIn = S.fromList . map snd . madeVariants

    refuse :: Text -> S.Set ProcessRef -> Either Text ()
    refuse what offenders
        | S.null offenders = Right ()
        | otherwise = Left (T.intercalate ", " (map processRefText (S.toList offenders)) <> " " <> what)

    held :: Recipes
    held = dbRecipes (acDb ctx)

    db :: Database
    db = withAdopted (rwFlows written) (acDb ctx)

-- | The variants whose texts give another identifier than theirs. One whose texts cannot be written is refused by the rebuild.
misnamed :: AuthorContext -> Recipes -> [Text]
misnamed ctx recipes =
    [ askedFor variant <> " does not make " <> processRefText ref <> ": its name, its place, its product and its unit give another identifier"
    | (variant, ref) <- madeVariants recipes
    , Just (Right texts) <- [M.lookup variant called]
    , Just (_, unit) <- [lookupUnit (unitTable (acUnitConfig ctx) (dbUnits (acDb ctx))) (dsUnit texts)]
    , let named = identityWords texts unit
    , not (spelledBy ctx named ref)
    ]
  where
    called :: M.Map Variant (Either (NE.NonEmpty Blocking) Described)
    called = described (rsBook recipes)

-- | What a variant takes its identity from, under the name its database gives the unit of its product.
identityWords :: Described -> Text -> IdentityWords
identityWords texts unit = IdentityWords{iwProcess = ptName (dsTexts texts), iwPlace = ptPlace (dsTexts texts), iwProduct = dsProduct texts, iwUnit = unit}

withAdopted :: AdoptedFlows -> Database -> Database
withAdopted flows db =
    db
        { dbTechFlows = M.union (indexBy tfId (afTech flows)) (dbTechFlows db)
        , dbBioFlows = M.union (indexBy bfId (afBio flows)) (dbBioFlows db)
        , dbWasteFlows = M.union (indexBy wfId (afWaste flows)) (dbWasteFlows db)
        , dbUnits = M.union (indexBy unitId (afUnits flows)) (dbUnits db)
        }
  where
    indexBy :: (a -> UUID) -> [a] -> M.Map UUID a
    indexBy key xs = M.fromList [(key x, x) | x <- xs]

{- | Refuse a batch whose keys contradict the intent, naming every offending
identity at once so a long batch is not fixed one round-trip at a time.
-}
checkKeys :: WriteIntent -> M.Map (UUID, UUID) Activity -> [ProcessRef] -> Either Text ()
checkKeys intent existing keys = case intent of
    Insert -> refuse "already exists" (filter held keys)
    Replace -> refuse "does not exist" (filter (not . held) keys)
  where
    held :: ProcessRef -> Bool
    held key = M.member (productKey key) existing
    refuse _ [] = Right ()
    refuse what offenders =
        Left $
            "Refusing to write: "
                <> T.intercalate ", " (map processRefText offenders)
                <> " "
                <> what
                <> " in this database"

{- | Refuse a whole process beside another process of its name and place, either
one already there. The write was judged on a database another write may have
changed since, and a whole process written over another would replace it unsaid.
-}
checkAlone :: WriteIntent -> Database -> [Row] -> Either Text ()
checkAlone intent db rows = case intent of
    Replace -> Right ()
    Insert -> case filter crowded rows of
        [] -> Right ()
        offenders@(_ : _) ->
            Left $
                "Refusing to write: already in this database, where a whole process is the only one of its name and place: "
                    <> T.intercalate ", " (map (processName . rowActivity) offenders)
  where
    crowded :: Row -> Bool
    crowded row = case row of
        ProcessRow ref _ -> M.member (prActivity ref) (dbBlocks db)
        WholeRow activity _ -> M.member activity (dbActivityUUIDIndex db)

{- | The identity a 'ProcessId' currently stands for. Out of range is a caller
error and says so, rather than resolving to whichever row is at that index
after the next rebuild.
-}
processKey :: Database -> ProcessId -> Either Text ProcessRef
processKey db pid =
    maybe (Left ("ProcessId out of range: " <> T.pack (show pid))) Right (processIdToRef db pid)

{- | Resolve a process-id string to its 'ProcessId'. Accepts the canonical
@activityUUID_productUUID@ form and the bare-activity-UUID fallback (when the
activity has a unique reference product), mirroring
'Service.resolveActivityAndProcessId'. The UI, the CLI and the journal all
carry these textual ids, because a 'ProcessId' is a matrix index that
renumbers on every edit. Unresolvable ids fail loudly rather than being
silently dropped.
-}
resolveProcess :: Database -> Text -> Either Text ProcessId
resolveProcess db queryText =
    maybe (Left ("Unknown process id: " <> queryText)) Right $ case parseProcessRef queryText of
        Just ref -> findProcessId db (prActivity ref) (prProduct ref)
        Nothing -> UUID.fromText queryText >>= findProcessIdByActivityUUID db
