{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}

{- |
Module      : Database.Loader
Description : High-performance EcoSpold XML loading with matrix caching

This module provides optimized loading of EcoSpold XML files together with a
single cache storing the fully indexed database and pre-computed sparse
matrices. When the cache is absent or invalidated, the loader reparses all
EcoSpold datasets, builds the in-memory structures, and writes the matrix cache
for subsequent runs.

Key performance features:
- Parallel parsing with controlled concurrency (prevents resource exhaustion)
- Automatic cache invalidation when the schema or the build inputs change
- Memory-efficient chunked processing for large databases
- Hash-based cache filenames for multi-dataset support

Cache performance (Ecoinvent 3.8 with 18K activities):
- Cold start (XML parsing + matrix build): ~45s
- Matrix cache hit: ~0.5s

The cache keeps day-to-day execution fast while preserving reproducibility.
-}
module Database.Loader (
    -- * Main Loading Functions
    loadDatabase,
    defaultBuildInputs,
    loadDatabaseWithLocationAliases,
    loadSimaProCSV,
    loadDatabaseWithCrossDBLinking,
    findFilesByExtRecursive,

    -- * Cache Operations
    loadCachedDatabaseWithMatrices,
    saveCachedDatabaseWithMatrices,
    matrixCacheFile,

    -- * Cross-Database Linking
    fixActivityLinksWithCrossDB,
    relinkSimpleDatabase,
    findAllCrossDBLinks,
    findLinksOf,
    CrossDBLinkingStats (..),
    crossDBLinksCount,
    unresolvedCount,
    crossDBBySource,

    -- * Database Analysis
    demandsOnce,
    countAnsweredDemands,
    countTotalTechInputs,
    countUnlinkedExchanges,
    collectDanglingProductNames,
    unsuppliedDemands,
    collectStagedDanglingProductNames,

    -- * Supplier-gap report
    GapReason (..),
    GapEdge (..),
    GapConsumer (..),
    GapEntry (..),
    GapReport (..),
    gapEdgesForLoaded,
    gapEdgesOfProcesses,
    gapReasons,
    lostDemands,
    lostDemandsInPreparation,
    gapReportForLoaded,
    gapReportInPreparation,

    -- * Internal Linking
    linkWithinDatabaseByName,
    fixEcoSpold1ActivityLinks,

    -- * Reporting
    reportCrossDBLinkingStats,
    lineInLinkUnit,

    -- * Internal (exposed for testing)
    normalizeText,
    mergeTechFlows,
    mergeBioFlows,
    mergeWasteFlows,
    Harvest (..),
    harvestOf,
    unitNamesDisagreeing,
    generateActivityUUIDFromActivity,
    datasetUUIDFromPath,
    getReferenceProductUUID,
    statedKey,
    indexActivities,
    UnlinkedSummary (..),
    UnlinkedExchange (..),
    leftForADependency,
    LocationOverride (..),
    AmbiguousProducer (..),
    NameOnlyIndex,
    NameProducer (..),
    ecoSpold1LinkContext,
    fixAllActivities,
    buildSupplierIndex,
    buildSupplierIndexByName,
    fixExchangeLinkByName,
) where

import qualified BrightwayExcel.Parser as BrightwayExcel
import qualified Codec.Compression.Zstd as Zstd
import Control.Applicative ((<|>))
import Control.Concurrent.Async
import Control.DeepSeq (force, rnf)
import Control.Exception (SomeException, catch, evaluate)
import Control.Monad
import Data.Bits (xor)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (lefts, partitionEithers, rights)
import Data.Indexing (groupInOrder)
import Data.List (intercalate, mapAccumL, partition, sort, sortBy, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M

-- The flow tables are merged through the strict API: one substance now appears
-- in many datasets, so every merge that used to be a no-op (keys were unique
-- per dataset) is real, and the lazy API would stack one unforced merge per
-- occurrence, holding every superseded record until something forced the chain.
import qualified Data.Map.Strict as MS
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import Data.Proxy (Proxy (..))
import qualified Data.Set as S
import Data.Store (decodeEx, encode)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, diffUTCTime, getCurrentTime)
import Data.Typeable (typeRep, typeRepFingerprint)
import qualified Data.UUID as UUID
import qualified Data.UUID.V5 as UUID5
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import Data.VisibleFiles (visibleEntries, visibleFiles)
import Data.Word (Word64)
import Database.Allocation (
    Allocating (..),
    allocateAll,
    allocateWith,
    isCoproduct,
    keptWhole,
    noExchangeShares,
    producerKeyOf,
    productsMade,
 )
import Database.CrossLinking (
    AliasMap,
    CrossDBLinkResult (..),
    IndexedDatabase (..),
    LinkWarning (..),
    LinkingContext (..),
    NamedActivity (..),
    SupplierEntry (..),
    SupplierQuery (..),
    UnitBridge (..),
    WasteTreatmentMatch (..),
    aliasApplies,
    designatesProcess,
    directionFactor,
    emptyAliasMap,
    extractBracketedLocation,
    findRecordedSupplier,
    findSupplierByActivityProduct,
    findSupplierInIndexedDBs,
    findWasteTreatmentAcrossDatabases,
    findWasteTreatmentByActivity,
    linkingContext,
    normalizeUnicode,
 )
import Database.MatrixBuild (findProducer, wholeBlockSupplier)
import Database.Patch (applyExchangePatches, describeExchangePatch)
import Database.RecipeFile (DatabaseName (..), SupplierHome (..))
import Database.Upload (DatabaseFormat (..), referenceConventionOf)
import EcoSpold.Common (ParsedDataset (..), distributeFiles)
import EcoSpold.Parser1 (streamParseAllDatasetsFromFile1)
import EcoSpold.Parser2 (parseUnitConversions, streamParseActivityAndFlowsFromFile)
import qualified Expr
import GHC.Conc (getNumCapabilities)
import GHC.Fingerprint (Fingerprint (..))
import Geographies (shippedPlacesFingerprint)
import qualified ILCD.Parser as ILCD
import Method.Types (Location)
import qualified OlcaSchema.Package as OlcaPackage
import qualified OlcaSchema.Parser as OlcaSchema
import PackedLines (AtPosition (..))
import Progress
import qualified SimaPro.Parser as SimaPro
import SynonymDB (SynonymDB)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath (takeBaseName, takeDirectory, takeExtension, takeFileName, (</>))
import Text.Printf (printf)
import Types
import qualified UnitConversion as UC

-- | Magic bytes to identify Volca cache files
cacheMagic :: BS.ByteString
cacheMagic = "VOLCACHE"

{- | Merge two technosphere flows with the same UUID, combining their synonyms
and keeping whichever of the two declares a CAS number, a valid one first.
When multiple .spold files reference the same flow each may carry different
synonyms; M.fromListWith mergeTechFlows ensures no synonym is lost.

The CAS is kept the same way because a file that declares it and a file that
omits it describe the same substance, and which one lands first is an accident
of how the loader distributed the files over its workers. Of the export
measured here, 430 flows are declared with a CAS in some datasets and without
in others; losing it there would silently disable the CAS rung of the
characterization cascade for the whole database.
-}
mergeTechFlows :: TechnosphereFlow -> TechnosphereFlow -> TechnosphereFlow
mergeTechFlows a b =
    a
        { tfSynonyms = M.unionWith S.union (tfSynonyms a) (tfSynonyms b)
        , tfCAS = tfCAS a <> tfCAS b
        }

-- | Biosphere counterpart of 'mergeTechFlows'.
mergeBioFlows :: BiosphereFlow -> BiosphereFlow -> BiosphereFlow
mergeBioFlows a b =
    a
        { bfSynonyms = M.unionWith S.union (bfSynonyms a) (bfSynonyms b)
        , bfCAS = bfCAS a <> bfCAS b
        }

{- | Waste counterpart of 'mergeTechFlows'. A waste flow carries the same two
fields, and an EcoSpold 2 file fills its synonyms from the same place.
-}
mergeWasteFlows :: WasteFlow -> WasteFlow -> WasteFlow
mergeWasteFlows a b =
    a
        { wfSynonyms = M.unionWith S.union (wfSynonyms a) (wfSynonyms b)
        , wfCAS = wfCAS a <> wfCAS b
        }

{- | What one reader harvested from the files it was given: a piece of the
database, the dataset numbers those files carried, and how many flow and unit
declarations it read before deduplication. A load is the sum of its harvests.

Summing is not the same operation as harvesting, and the two must not be
collapsed into one. Inside a harvest the last dataset read wins a duplicate key:
'M.fromList' keeps the last entry, and 'MS.fromListWith' hands the newer row to
'mergeTechFlows' as the base. Between two harvests the earlier reader wins:
'M.union' keeps the leftmost, and 'MS.unionWith' keeps its left argument as the
base. 'LoaderSpec' pins both directions through 'harvestOf' and this instance,
which is why the two are exported. The qualifiers are not interchangeable
either: the flow tables are merged strictly, for the reason the import of
'Data.Map.Strict' gives, and the rest is left as the build sites had it.

'hvUnits' is under neither law and needs no arbitration: an identifier given
two names stops the load, and the only merge left is a real name displacing the
placeholder a nameless declaration carries.

'hvDatasetNumbers' is the one table under neither law: a repeated number is the
ordinary shape there, not a collision to arbitrate, so both sides are kept and
the reader picks by product name. See 'DatasetNumberIndex'. It is built and
merged strictly, like the flow tables and for the same reason: its value grows
by repeated '<>', and the lazy API would leave that chain unforced.
'hvProductNumbers' is built and merged the same way.
-}
data Harvest = Harvest
    { hvActivities :: !ActivityMap
    , hvTechFlows :: !TechFlowDB
    , hvBioFlows :: !BioFlowDB
    , hvWasteFlows :: !WasteFlowDB
    , hvUnits :: !UnitDB
    , hvDatasetNumbers :: !DatasetNumberIndex
    , hvProductNumbers :: !DatasetNumberIndex
    {- ^ The number of each product line that is not its dataset's, to the
    process making that product: see 'numberIndex'.
    -}
    , hvRawFlows :: !Int
    -- ^ flow declarations read, before deduplication
    , hvRawUnits :: !Int
    -- ^ unit declarations read, before deduplication
    , hvLiterature :: !(S.Set LibraryDocument)
    -- ^ The sources the datasets cite, once each
    , hvUnitNames :: !(M.Map UUID.UUID (S.Set T.Text))
    {- ^ The names the files gave each unit identifier, the placeholder of a
    nameless declaration aside. The identifier is the file's own and the name
    is what a writer prints and what a conversion looks up, so two names under
    one identifier are two units, not two spellings: see 'unitNamesDisagreeing'.
    -}
    , hvEditionsLeftOut :: ![[T.Text]]
    {- ^ What each dataset read left out of its edition, one entry per dataset
    that left something out, as the file holds it rather than per process its
    allocation gives: see
    'editionWarning'. Filled from the datasets before allocation, not by
    'harvestOf'.
    -}
    }

instance Semigroup Harvest where
    a <> b =
        Harvest
            { hvActivities = M.union (hvActivities a) (hvActivities b)
            , hvTechFlows = MS.unionWith mergeTechFlows (hvTechFlows a) (hvTechFlows b)
            , hvBioFlows = MS.unionWith mergeBioFlows (hvBioFlows a) (hvBioFlows b)
            , hvWasteFlows = MS.unionWith mergeWasteFlows (hvWasteFlows a) (hvWasteFlows b)
            , hvUnits = MS.unionWith (\l r -> if isPlaceholderUnit l then r else l) (hvUnits a) (hvUnits b)
            , hvUnitNames = MS.unionWith S.union (hvUnitNames a) (hvUnitNames b)
            , hvDatasetNumbers = MS.unionWith (<>) (hvDatasetNumbers a) (hvDatasetNumbers b)
            , hvProductNumbers = MS.unionWith (<>) (hvProductNumbers a) (hvProductNumbers b)
            , hvRawFlows = hvRawFlows a + hvRawFlows b
            , hvRawUnits = hvRawUnits a + hvRawUnits b
            , hvLiterature = S.union (hvLiterature a) (hvLiterature b)
            , hvEditionsLeftOut = hvEditionsLeftOut a <> hvEditionsLeftOut b
            }

instance Monoid Harvest where
    mempty = Harvest M.empty MS.empty MS.empty MS.empty M.empty M.empty M.empty 0 0 S.empty M.empty []

{- | Harvest a batch of parsed datasets, each already keyed by the (activity,
product) pair its source names it under.
-}
harvestOf :: [((UUID, UUID), ParsedDataset)] -> Harvest
harvestOf entries =
    Harvest
        { hvActivities = M.fromList [(key, pdActivity parsed) | (key, parsed) <- entries]
        , hvTechFlows = MS.fromListWith mergeTechFlows [(tfId f, f) | f <- techs]
        , hvBioFlows = MS.fromListWith mergeBioFlows [(bfId f, f) | f <- bios]
        , hvWasteFlows = MS.fromListWith mergeWasteFlows [(wfId f, f) | f <- wastes]
        , hvUnits = MS.fromListWith namedOverPlaceholder [(unitId u, u) | u <- units]
        , hvDatasetNumbers =
            groupInOrder
                [ (pdDatasetNumber parsed, filed)
                | (key, parsed) <- entries
                , pdDatasetNumber parsed /= 0
                , filed <- key : coproductKeys key (pdActivity parsed)
                ]
        , hvProductNumbers =
            groupInOrder
                [ (number, filed)
                | (key, parsed) <- entries
                , (number, flow) <- pdProductNumbers parsed
                , number /= pdDatasetNumber parsed
                , filed <- key : coproductKeys key (pdActivity parsed)
                , snd filed == flow
                ]
        , hvRawFlows = length techs + length bios + length wastes
        , hvRawUnits = length units
        , hvUnitNames = MS.fromListWith S.union [(unitId u, S.singleton (unitName u)) | u <- units, not (isPlaceholderUnit u)]
        , hvLiterature = S.fromList (concatMap (pdLiterature . snd) entries)
        , hvEditionsLeftOut = []
        }
  where
    -- A block kept whole answers its number for each of its coproducts too,
    -- under the key its child gives the piece making it ('producerKeyOf'), so
    -- an input carrying the number and a coproduct's name finds it.
    coproductKeys :: (UUID, UUID) -> Activity -> [(UUID, UUID)]
    coproductKeys (actUUID, _) act =
        [(actUUID, flow) | keptWhole act, flow <- nubOrd [exchangeFlowId ex | ex <- nonPlainExchanges act, isCoproduct ex]]

    -- The only two rows under one identifier that can be reconciled: a
    -- declaration with no name carries a placeholder, and a real name takes
    -- its place whichever was read first. Two real names stop the load.
    namedOverPlaceholder :: Unit -> Unit -> Unit
    namedOverPlaceholder new old = if isPlaceholderUnit old then new else old

    techs :: [TechnosphereFlow]
    techs = concatMap (pdTechFlows . snd) entries
    bios :: [BiosphereFlow]
    bios = concatMap (pdBioFlows . snd) entries
    wastes :: [WasteFlow]
    wastes = concatMap (pdWasteFlows . snd) entries
    units :: [Unit]
    units = concatMap (pdUnits . snd) entries

{- | The unit identifiers the files gave more than one name, with the names.

The identifier is the file's own and the name is what a writer prints and what
a conversion looks up, so @kg@ and @t@ under one identifier are not two
spellings of one unit: they are two units, and every amount carrying that
identifier is a thousand times one or the other. Nothing in the files says
which, so the load stops rather than picking.
-}
unitNamesDisagreeing :: Harvest -> [T.Text]
unitNamesDisagreeing h =
    [ "Unit "
        <> T.pack (UUID.toString uid)
        <> " is given more than one name: "
        <> T.intercalate ", " (S.toList names)
    | (uid, names) <- M.toList (hvUnitNames h)
    , S.size names > 1
    ]

-- | The tables of a harvest that make a database, and the literature its datasets cite; the rest describes the reading.
harvestDatabase :: ReferenceConvention -> Harvest -> SimpleDatabase
harvestDatabase convention h =
    SimpleDatabase (hvActivities h) (hvTechFlows h) (hvBioFlows h) (hvWasteFlows h) (hvUnits h) noDocumentation{dbdocLiterature = S.toList (hvLiterature h)} M.empty [] convention

{- |
Schema signature of the cache payload.

The 'Typeable' fingerprint names the 'Database' type (package, module, name)
and nothing more: it does not move when a field is added or a nested type
changes. Every change to what the cache holds, layout or meaning, therefore
needs a bump of the trailing constant, so existing caches are rebuilt on the
next load instead of being misread or silently returning stale numbers.

History of manual bumps:
- 5: reference-product amounts normalized to canonical base unit at ingest
     (SimaPro CSV parser); matrices built before this bump divided by the
     raw amount regardless of unit, so e.g. a 1-ton reference yielded
     impacts 1000× too large.
- 6: SimaPro CSV parser now extracts location from the older "name//[XX]"
     pattern (ecoinvent 3.9.1 export). Caches built before this bump have
     empty activityLocation for every activity in such databases, which
     breaks geography-aware supplier lookups.
- 7: SimaPro multi-product processes now share one activityUUID across
     coproducts (activityName derived from "Process name" field, not from
     the product name). Activity record gained activityAllocationPercent
     and activityAllocationFormula. Old caches have stale per-product
     UUIDs and miss the allocation fields entirely.
- 8: EcoSpold1 biosphere-flow UUID now includes the subCategory, so an
     emission to two subcompartments (e.g. river + groundwater, long-term)
     no longer collapses to one row scored at a single arbitrary
     subcompartment's CF. Old caches merged those amounts under one flow.
- 9: LinkBlocker gained AliasTargetMissing (geo-aware relink mapping), which
     changes the Store layout of the linking stats embedded in the cache; a
     downgrade reading a newer cache would fail mid-decode, so both directions
     rebuild once instead.
- 10: Activity record gained activityFormulaCheck (mathematicalRelation
     consistency outcome, surfaced by the database quality report). Old
     caches miss the field and would fail mid-decode.
- 11: SimaPro flow CAS now backfilled from the export's own substance
     registry at parse time – a value change with no type change, so the
     fingerprint alone would accept old caches. Caches built before the
     backfill keep every SimaPro biosphere flow CAS-less, and the method
     CAS bridge silently never fires on them.
- 12: EcoSpold1 activity UUID now taken from the dataset file's own name
     when that name carries one, instead of always being minted from
     name and location. Old caches key the same dataset under the minted
     UUID, so a mixed pair would compare as two disjoint databases.
- 13: Activity record gained activityLocationSource (declared, read off the
     dataset name, or neither). Old caches miss the field; the Store layout
     is positional, so decoding them would misread every field after it.
- 14: EcoSpold1 flow UUID no longer carries the dataset a flow was read from,
     so one substance is one flow across the export. Old caches hold one flow
     per (dataset, substance) pair – a value change with no type change, which
     the fingerprint alone would accept.
- 15: Activity record gained activityDocumentation (the provenance a dataset
     states about itself: published source, technology, review). Old caches
     miss the field; the Store layout is positional, so decoding them would
     misread every field after it.
- 16: a dimension's reference unit is now its shortest spelling at factor 1.0,
     and the energy column of the unit table is scaled so that MJ carries it.
     A reference product ingested from SimaPro or Brightway Excel is therefore
     recorded as 3.6 mj where it used to be 3.6e6 j, which divides the
     activity's normalization factor by a million, and a volume or count
     reference is recorded under m3 / p rather than cubic meter /
     dimensionless, which changes the product flow's UUID (it is derived from
     the unit name) and so the activity's process id. Value changes with no
     type change, which the fingerprint alone would accept.
- 17: the flow index now lists the rows that use a flow, not their activity
     UUIDs, and the product and activity indexes list every row a flow or an
     activity was written as instead of one. The fingerprint hashes the
     identity of Database, never the types inside it, so an old cache would
     pass the check and be decoded reading 16-byte UUIDs as 4-byte row
     numbers, or one row number as a list of them.
- 18: a dataset read from SimaPro or Brightway Excel is identified by the
     identifier its file publishes, a flow by its name folded in case and its
     compartment with no unit, and every row is recorded in the reference unit
     of its dimension. Process ids, flow ids and amounts all move, and none of
     it changes a type, so an old cache would pass the fingerprint and answer
     with identifiers no request would name again.
- 19: an avoided product has its own role, a product row carries its declared
     share and its category, and every activity passes the allocation gate
     before the matrix. The cached exchanges of an allocated database say
     less than the loader now reads, so they are read again.
- 20: the payload records the unit table and location aliases the database
     was built with ('dbBuiltWith'), compared before a cache is trusted. Old
     caches end before the field.
- 21: a technosphere line carries the physical properties its source states
     ('techProperties'), the material an allocation key other than the declared
     one is computed from. Cached exchanges end before the field.
- 22: the payload records the allocation key the database was divided under
     ('dbBuiltWith'), so a cache of one key is not served to a load asking for
     another. Old caches end before the field.
- 23: the index of a block's products is gone, the activity UUID index being
     the same map: the payload has one field fewer, and every field after it
     would be read at the wrong offset.
- 24: an EcoSpold 1 activity now carries the number its dataset is published
     under, in a field that already existed and was already stored. Nothing
     changes type, so a cache written just before this would pass the
     fingerprint and go on reporting that those datasets have no identifier.
- 25: an EcoSpold 2 elementary exchange in the "inventory indicator"
     compartment is a biosphere flow again, not a waste one. Nothing changes
     type, so a cache written just before this would pass the fingerprint and
     go on holding those flows on the waste axis - invisible to every method,
     and demanding a supplier no activity can be.
- 26: a SimaPro "Final waste flows" row is an elementary flow of medium
     "waste", not a waste exchange. Nothing changes type, so a cache written
     just before this would pass the fingerprint and keep those flows on an
     axis no method reads.
- 27: the same row read from an EcoSpold 1 file is an elementary flow too, and
     an export writes it as one. Nothing changes type, so a cache written just
     before this would pass the fingerprint and keep those flows on the waste
     axis, still counted as demands the gap report can never close.
- 28: a compartment's medium is a 'Types.Medium', not text. The stored shape
     changes and the resource flows of a SimaPro-sourced database change
     identity, since the medium is hashed into it.
- 29: a technosphere line carries the supplier activity its source names apart
     from the product ('techSupplierActivity'), and the linking stats carry the
     inputs several activities of one dependency answered equally well. Cached
     exchanges end before the field, and every field after it would be read at
     the wrong offset.
- 30: a technosphere or waste line no longer carries a process link. It was a
     matrix row index on a parsed exchange, which no parser can know and none
     ever wrote; the record is one field shorter, so every field after it
     would be read at the wrong offset.
- 31: a waste line carries its source's claim too, and a technosphere claim is
     a 'SupplierClaim' rather than a bare name, so the bytes of both differ
     from 29's.
- 32: the supplier an exchange resolved to is a 'Maybe', not a UUID with nil
     standing for none. The field changes width, so every field after it would
     be read at the wrong offset.
- 33: an EcoSpold 1 elementary exchange whose category states the direction as
     well as the medium ("emissions to air") is placed in that medium, where it
     used to be left with no compartment at all. Nothing changes type, so a
     cache written just before this would pass the fingerprint and go on
     holding every emission of such an export uncharacterizable - a zero score
     under every method, beside resource categories that look right.
- 34: the unit table a database was built against is keyed by the spelling it
     writes rather than by that spelling lower-cased, so 'UnitConfig' loses a
     'Map Text Text' and gains a 'Map Text [(Text, UnitDef)]' in its place.
     'BuildInputs' holds one, so the stored bytes differ and every field after
     it would be read at the wrong offset.
- 35: a SimaPro file's own unit block is read, so an amount written in a unit
     only that file sizes is converted where it used to be left as written.
     Nothing changes type, so a cache written just before this would pass the
     fingerprint and keep the unconverted amount.
- 36: an unsupplied product records how many demands each reason refused, where
     it recorded a total and the first reason. The linking stats travel inside
     the payload, so an old cache holds a count and a single blocker where the
     decoder now reads a map, and every field after it would be read at the
     wrong offset.
- 37: a SimaPro formula stops at '//', which that program reads as a comment,
     where the expression parser used to refuse the whole line and leave every
     amount under it at zero. Nothing changes type, so a cache written just
     before this would pass the fingerprint and keep the zeros.
- 38: the formula check keeps one formula it could not evaluate. The field sits
     inside a record the fingerprint does not look into, so an old cache would
     pass it and every field after the new one would be read at the wrong
     offset.
- 39: that formula now carries why it could not be evaluated. Nothing changes
     type, so a cache written just before this would pass the fingerprint and
     keep the example without its reason.
- 40: an exchange's location says what the source states rather than carrying
     the code as text, so the two answers a source repeats cost no bytes at
     all. The field sits inside a record the fingerprint does not look into,
     and it changes width, so an old cache would pass the check and every
     field after it would be read at the wrong offset.
- 41: an input whose product name states a geography is linked to a producer
     offering the product there, where it used to be linked on the name alone.
     Nothing changes type, so a cache written just before this would pass the
     fingerprint and keep the links made on the name.
- 42: the refused inputs a linking report stores are keyed by what each asked
     for (product, activity, location) instead of the product name. The map
     sits inside a record the fingerprint does not look into, so an old cache
     would pass the check and be read with the wrong key.
- 43: a Brightway Excel row asking for a product made in another database than
     the workbook's own designates a flow of its own, where it used to share
     the flow of the workbook's product spelt the same way. Nothing changes
     type, so a cache written just before this would pass the fingerprint and
     keep the two as one flow.
- 44: what a database was built with now includes the patches applied to its
     exchanges. The field sits inside a record the fingerprint does not look
     into, and it changes width, so an old cache would pass the check and every
     field after it would be read at the wrong offset.
- 45: an EcoSpold dataset that lists its activity's other products at zero
     beside the one it makes keeps that one alone as its reference, where it
     used to keep them all and be refused a score. Nothing changes type, so a
     cache written just before this would pass the fingerprint and keep the
     zeros.
- 46: such a dataset's unit is that of the product it makes, where it was the
     unit of the product it listed last. Nothing changes type, so a cache
     written just before this would pass the fingerprint and keep the other
     product's unit.
- 47: an EcoSpold 2 flow filed under the medium @social@ keeps its compartment,
     where it used to be read with none. Nothing changes type, so a cache
     written just before this would pass the fingerprint and keep the flow
     without its compartment.
- 48: Activity record gained activityDates (the days a dataset says it was
     created, last revised, or written without saying which). Old caches miss
     the field; the Store layout is positional, so decoding them would misread
     every field after it.
- 49: Database gained dbDocumentation (the export a SimaPro file is and the
     system descriptions it holds), and a SimaPro process reads its
     documentation fields. Old caches miss both.
- 50: an EcoSpold 1 database gathers the sources its datasets cite into its
     literature. Nothing changes type, so a cache written just before this
     would pass the fingerprint and keep an empty literature.
- 51: an EcoSpold 1 source a converter titled with a placeholder is read from
     the text it wrote the reference in. Nothing changes type, so a cache
     written just before this would keep the placeholder.
- 52: an ILCD package's sources are read, both as its literature and as the
     documentation of each process that cites them. Nothing changes type, so a
     cache written just before this would keep both empty.
- 53: a literature entry lists the files the database ships with it. The
     field does not change the fingerprint.
- 54: an openLCA package is read by its own reader. A package read as ILCD
     until now may have left a cache, which nothing in the fingerprint tells
     from this reader's.
- 55: the openLCA reader nets an elementary flow written on both sides, reads
     a causal factor naming no product, and merges a product's lines. Nothing
     changes type, so a cache written just before this would keep the old
     amounts.
- 56: an EcoSpold 2 relation is read in the format's own formula language.
     Nothing changes type, so a cache written just before this would keep
     the old count of relations evaluated, divergent and refused.
- 57: LinkBlocker gained AliasConflict (relink-mapping rows that disagree on
     one demand) and AliasDeclined (a row naming no supplier), which the
     cached linking stats can carry.
- 58: a SimaPro block with no Process line above its Process name is read as
     a process. Nothing changes type, so a cache written just before this
     would keep the database without it.
- 59: SimaPro formulas are read in SimaPro's own language (decimal log, iff,
     comparisons). Nothing changes type, so a cache written just before this
     would keep the amounts computed the old way.
- 60: calculated SimaPro and openLCA parameters are given their values in the
     order they read each other, so one that shadows a known value reaches
     every formula reading it. Nothing changes type, so a cache written just
     before this would keep the amounts computed the old way.
- 61: an activity keeps its parameters in one map, and every exchange has room
     for the formula its amount follows.
- 62: EcoSpold 2 exchanges keep their formula and name, in Volca's language,
     as calculated parameters of every format now do; a named EcoSpold 2
     property is a parameter.
- 63: an EcoSpold 2 formula calling @UnitConversion@ is read with the
     package's own conversion factors, so more of them are kept.
- 64: SimaPro exchanges keep the formula their amount follows.
- 65: a database keeps the parameters every process of it reads, and a
     SimaPro process keeps only its own.
- 66: openLCA exchanges keep the formula their amount follows, and the
     package's global parameters are the database's.
- 67: a SimaPro parameter defined at a finer level replaces a more general
     one of its name, input or calculated.
- 68: a parameter keeps its unit and description.
- 69: an input parameter keeps its uncertainty.
- 70: a Brightway workbook keeps its parameters, and a line with a formula
     the amount the formula gives.
- 71: a cross-database link names the consumer exchange it supplies.
- 72: a Brightway workbook line bought from another database names its
     supplier activity alone, and its formula may be a sympy @Piecewise@.
- 73: a named line of a block split by its shares is a calculated parameter
     of each process, so the share is not applied twice to its readers.
- 74: an openLCA package keeps the parameter sets its product systems ship,
     as scenarios of the database.
- 75: it keeps the product systems themselves, their reference and target,
     and their parameter sets as the file states them.
- 76: a SimaPro waste treatment row is read in the layout of its section, so
     one whose waste type is one word keeps its inventory instead of a 0 %
     share.
- 77: Database gained dbReferenceConvention (how its inputs read a supplier
     whose reference is negative), and a SimaPro, ILCD or EcoSpold 1 input
     reaching such a treatment in another database is a demand on it. Old
     caches miss the field.
- 78: an exchange's properties carry a price, read from an EcoSpold 2
     @price@ property.
- 79: an EcoSpold 2 input without an @activityLinkId@ is linked to the one
     process of its database whose reference product it buys.
- 80: the reading a cache was built under is a 'FileReading' (declared or
     whole), not an allocation key that could name a property, so the stamp
     in 'BuildInputs' changes layout.
- 81: a parent links an input buying a coproduct of a block it keeps whole
     to that block, where it used to leave it to another database.
- 82: an ILCD process's type of dataset is read from @typeOfDataSet@, where
     packages state it, so a process read before has a type now.
- 83: a flow filed under @non material emissions@ (noise) has the medium
     'Immaterial', where it used to have no compartment.
- 84: a waste output naming a treatment of another database whose reference
     is a product is linked to it, where it used to be cut off. Nothing
     changes type, so a cache written just before would keep the cut-off.
- 85: the index of the rows using each flow holds its row numbers in an
     array, where it held them in a list.
- 86: the plain biosphere lines of an activity are held in columns, where
     each was an exchange in a list.
- 87: an EcoSpold2 process carries the classification of its reference
     product (CPC, HS), where it carried the activity's alone. Nothing
     changes type, so a cache written just before would keep it without.
- 88: an EcoSpold 1 dataset of several products is divided by its
     allocation keys, its dataset number answers for each coproduct of a
     block kept whole, and a single file of one such dataset is keyed by its
     file name. Nothing changes type, so a cache written just before would
     keep the block undivided.
- 89: a product its source divides line by line carries 'ShareByLine'
     rather than a share of 100 %, so a block read whole has no price
     deduced for it.
- 90: an EcoSpold 1 input quoting the number of a product line is linked
     to the process making that product, where only a dataset's number
     linked. Nothing changes type, so a cache written just before would
     keep the input linked by name, or not at all.
- 91: a database depends only on the databases its links carrying an amount
     draw on, and keeps links into those alone. Nothing changes type, so a
     cache written just before would keep a database depending on every
     other one loaded beside it for its inputs of zero.
- 92: an EcoSpold 1 input bought from another database is linked by the
     name of the activity it names before its product's. Nothing changes
     type, so a cache written just before would keep the input unlinked.
- 93: an ILCD flow filed under land use is placed under natural resource,
     in land, where it had no place. Nothing changes type, so a cache written
     just before would keep the flow without one.
- 94: a SimaPro name ending in a slash and a word takes that word for a
     place only when the geographies table knows it. Nothing changes type,
     so a cache written just before would keep "B-S" of "cement, CEM II/B-S"
     for a place.
- 95: a product row listed at zero, which allocation leaves out, leaves its
     name behind as a parameter at zero. Nothing changes type, so a cache
     written just before would hold formulas reading a name nothing defines.
- 96: an ILCD treatment whose reference is a waste flow keeps it as its
     reference, and the waste an LCI result gives out is an elementary flow
     of medium Waste. Nothing changes type, so a cache written just before
     would keep the treatments without a reference and drop the waste.
- 97: a SimaPro cell ending in a character whose last byte is A0 (a
     no-break space, an "à") keeps it, where the reader cut that byte and
     left an invalid character. Nothing changes type,
     so a cache written just before would keep the name with that character.
- 98: an ILCD process keeps its parameters, and a line whose amount is one
     of them reads it. Nothing changes type, so a cache written just before
     would hold the process without them.
- 99: Activity record gained activityEdition (the reference year, the year
     its data is valid until and the version a dataset states), and an ILCD
     process keeps its description, technology and time period.
- 100: an ILCD package's life cycle models link the inputs they connect and
     are kept as product systems, with their parameter values as a scenario.
- 101: Exchange gained the spread its source states (techSpread, bioSpread,
     waSpread), and a plain biosphere line keeps it in its shape.
- 102: the ILCD and openLCA readers keep the spread each exchange states.
     Nothing changes type, so a cache written just before would load with
     every such exchange at a fixed amount.
- 103: a reader moves onto the amount a distribution stated for another one
     (a part of a line split among suppliers, an amount a formula
     recomputes), which it used to leave fixed or, for bounds, spread around
     the wrong value. Nothing changes type.
- 104: an exchange patch may change a line's spread (ExchangePatch's xpOp
     became xpChange), and the patches a database was built with are stored
     with it.
- 105: the ILCD reader places a flow filed as openLCA files the elementary
     flows of SimaPro, under the SimaPro section then the subcompartment
     ("Emissions to air" / "high. pop.", "Final waste flows"), which it left
     without a compartment. Nothing changes type.
- 106: an empty location hierarchy links with no hierarchy at load and at a
     staged relink, as it already did at a relink of a loaded database,
     instead of falling back to the built-in one. Nothing changes type, so a
     cache written just before would keep links only that fallback made.
- 107: the EcoSpold 1 reader keeps the infrastructure flag of a process's
     reference function, as a classification. Nothing changes type.
- 108: a biosphere row is a flow and the place its line states apart from
     its process's (dbBiosphereOrder holds BioRow), and the EcoSpold 1
     reader no longer copies the process's place onto an elementary line
     that states none.
- 109: the EcoSpold 1 reader takes for documentation neither the period nor
     the source Volca's own writer makes up, nor the name of the process's
     place. Nothing changes type.
- 111: the openLCA and Brightway readers keep what a process documents about
     itself, with its dates, its years and its version. Nothing changes type.
- 112: a flow's CAS is valid, invalid or absent (tfCAS, bfCAS, wfCAS hold a
     Cas).
- 113: an elementary line that states no place, or the globe, takes the row of
     the place its flow's name ends in ("Ammonia, FR"). The geographies table
     the binary carries decides what such a place is, so the signature also
     follows its codes. Nothing changes type.
- 114: an elementary line that states its process's place keeps it on its row,
     which a method naming its places reads. Nothing changes type.
- 115: a process keeps the quality rating an expert gave it (activityQuality),
     which the ILCD reader reads.
- 116: the product index keeps the rows producing each product flow only, its
     name and location maps having had no reader.
- 117: an ILCD directory with a file that does not read, or is cut short, is
     refused, where the database was built without it. Nothing changes type,
     so a cache written just before would keep serving that database.
- 120: a hidden file is no dataset, nor is what a hidden folder holds, where an
     EcoSpold or openLCA reader took one named so. Nothing changes type.
- 121: an ILCD directory with an amount that is not a number is refused, where
     the exchange counted for zero, and a resulting amount of zero is kept
     whatever its place in the file. Nothing changes type.
- 122: an EcoSpold number that is no whole number is read as none, where its
     leading digits were taken and could link an input to a dataset it does not
     name. Nothing changes type.
- 123: an ILCD directory with an internal number, a direction or an allocated
     share that does not read is refused, where the number was cut to its
     digits or taken for zero and the direction for an output. Nothing changes
     type.
- 124: a line whose flow reference is no UUID is a flow by the text written,
     where they all were one flow, bought from whichever process made it.
     Nothing changes type.
- 125: an EcoSpold 2 or openLCA formula is judged against its stored amount
     with no floor under the difference, so the count of divergent ones grows.
     Nothing changes type.
- 126: an ILCD process whose product has a unit the package does not say is
     per an unknown one, where it had a kilogram nothing states; and one that
     points at no reference takes the unit of its sole product. Nothing changes
     type.
- 127: Database gained dbBlocks, the processes of several products as they were
     written, which the process of each product is computed from.
- 128: a waste output to a treatment of its own database whose reference is
     positive asks it to run forward, where it ran it backwards. Nothing
     changes type, so a cache written just before would keep the credit.
- 129: a waste an ILCD process gives out is linked to the process of its
     package taking that waste in. Nothing changes type.
- 130: a Brightway line repeating its product in its name column buys from the
     activity of that name, where the first maker of the product took it.
     Nothing changes type.
- 131: SupplierClaim gained ClaimRecorded, the supplier a line was recorded
     with and the database it was found in, LinkBlocker RecordedInSeveral, and
     SupplierRequest the supplier recorded. Database gained dbRecipes, its
     process model and the variants of it that are made.

The signature is stored inside the cache file and checked on load.
If it doesn't match, the cache is automatically invalidated and rebuilt.
-}
schemaSignature :: Word64
schemaSignature =
    let Fingerprint hi lo = typeRepFingerprint (typeRep (Proxy :: Proxy Database))
     in hi `xor` lo `xor` shippedPlacesFingerprint `xor` 131

{- |
Helper function to parse UUID from Text with deterministic UUID generation fallback.
Uses the same namespace as Parser.hs to ensure consistency.
-}
testDataNamespace :: UUID.UUID
testDataNamespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ T.encodeUtf8 "acvengine.test")

parseUUID :: T.Text -> UUID.UUID
parseUUID txt = fromMaybe (UUID5.generateNamed testDataNamespace (BS.unpack $ T.encodeUtf8 txt)) (UUID.fromText txt)

-- | Namespace for EcoSpold1 UUID generation
ecospold1Namespace :: UUID.UUID
ecospold1Namespace = UUID5.generateNamed UUID5.namespaceURL (BS.unpack $ T.encodeUtf8 "ecospold1.ecoinvent.org")

-- | Generate activity UUID from activity name and location (for EcoSpold1)
generateActivityUUIDFromActivity :: Activity -> UUID.UUID
generateActivityUUIDFromActivity act =
    let key = activityName act <> ":" <> activityLocation act
     in UUID5.generateNamed ecospold1Namespace (BS.unpack $ T.encodeUtf8 key)

{- | The identifier an EcoSpold1 dataset publishes in its own file name,
@process_<uuid>.xml@ or plain @<uuid>.xml@.

Publishers that keep this identifier stable across releases (it survives a
rename, which a name-derived UUID does not) let two versions of a database be
compared dataset by dataset. Files named any other way – ecoinvent's EcoSpold1
exports are numbered, not identified – yield 'Nothing' and keep the minted
UUID.
-}
datasetUUIDFromPath :: FilePath -> Maybe UUID.UUID
datasetUUIDFromPath path =
    let base = T.pack (takeBaseName path)
     in UUID.fromText (fromMaybe base (T.stripPrefix "process_" base))

-- | Get reference product UUID from activity exchanges
getReferenceProductUUID :: Activity -> UUID.UUID
getReferenceProductUUID act =
    case filter exchangeIsReference (nonPlainExchanges act) of
        (ref : _) -> exchangeFlowId ref
        [] -> UUID.nil -- No reference product found

{- | The (activity, product) pair an EcoSpold 2 dataset states itself, for a file
whose name states none. Neither half may be missing: a dataset with no
reference product would be filed under the nil UUID, shared with every other.
-}
statedKey :: ParsedDataset -> Maybe (UUID.UUID, UUID.UUID)
statedKey parsed = do
    actUUID <- pdActivityId parsed
    let prodUUID = getReferenceProductUUID (pdActivity parsed)
    guard (prodUUID /= UUID.nil)
    pure (actUUID, prodUUID)

{- | Key the activities of a name-linked file by @(activityUUID, productUUID)@,
naming every key two blocks claimed.

A block with no published identifier is named by its name folded in case and
its location, so two blocks whose names differ only in case claim one key, and
a map keeps one activity: the last read, as 'M.fromList' always did. Keeping it
in silence is what is not acceptable, since the other block's inventory goes
with it, so each contested key is described for the caller to report.
-}
indexActivities :: [Activity] -> (ActivityMap, [T.Text])
indexActivities activities =
    (M.map NE.head grouped, mapMaybe contested (M.elems grouped))
  where
    grouped :: M.Map (UUID.UUID, UUID.UUID) (NE.NonEmpty Activity)
    grouped =
        M.fromListWith
            (<>)
            [ ((SimaPro.generateActivityUUID act, getReferenceProductUUID act), pure act)
            | act <- activities
            ]
    contested :: NE.NonEmpty Activity -> Maybe T.Text
    contested group = describe (NE.head group) . NE.toList <$> snd (NE.uncons group)
    describe :: Activity -> [Activity] -> T.Text
    describe kept dropped =
        "'"
            <> activityName kept
            <> "' and "
            <> T.intercalate ", " ["'" <> activityName act <> "'" | act <- dropped]
            <> " are one process at '"
            <> activityLocation kept
            <> "': they differ only in case, no process identifier tells them apart, and only the last read keeps its inventory"

{- | Supplier lookup for EcoSpold1, mapping @(normalized product name,
location)@ to every activity answering it, ranked by 'producerOrder' so the head
is the one the tie-break picks.

Several is not the exception it looks like: a name and a location leave a block
exported twice, and an allocated block's coproducts, indistinguishable. Keeping
one entry kept whichever the map ordering of the identifiers put last, which is
a ranking on minted identity and the one thing the ranking must never be.
-}
type SupplierIndex = M.Map (T.Text, T.Text) (NE.NonEmpty NameProducer)

{- | One activity of this database producing a given product name.

The reference-product unit lets the linker reject a candidate whose unit is
dimensionally incompatible with the consumer exchange (which the matrix builder
could not convert), instead of forming a link that aborts the whole load. The
activity name is what an input naming its supplier is matched against.

The two locations answer two different questions and are both needed. The
activity's is where the dataset was documented, which is what a reader sees and
what the EcoSpold1 index is keyed on. The product row's is the geography that
row offers its product under, which is what an input naming a product is
matched against: a format writing the geography into the product name, as the
SimaPro convention @Product/XX U@ does, states the two independently, and the
row a consumer wrote names the second.
-}
data NameProducer = NameProducer
    { npActivityUUID :: !UUID.UUID
    , npProductUUID :: !UUID.UUID
    , npActivityName :: !T.Text
    , npLocation :: !T.Text
    , npProductLocation :: !ExchangeLocation
    , npObsolete :: !Bool
    , npReferenceUnit :: !T.Text
    }
    deriving (Eq, Show)

{- | Name-only supplier lookup, mapping a normalized product name to every
activity producing it, ranked by 'producerOrder' so the head is the one the
tie-break picks.

Several is the ordinary shape, not the exception: a product name carries no
location, so one name covers every geography the product is made in. The
SimaPro and Brightway Excel readers narrow it by what the consuming row states
about its supplier ('answering', 'offeredAt') and take the head of what is
left; the EcoSpold1 reader refuses a name covering more than one dataset,
because there a location was expected and is missing.
-}
type NameOnlyIndex = M.Map T.Text (NE.NonEmpty NameProducer)

{- | Dataset number → the datasets carrying it, for EcoSpold1 Tier 1 linking,
and, for a block kept whole, the key each of its coproducts is linked by
('producerKeyOf'), which names the block rather than a dataset of its own.

One number names several datasets rather than one whenever the block it came
from declares more than one product: allocation rewrites such a block into one
dataset per coproduct, all of them carrying the number the block was read
under. Keeping one would leave the others unreachable by number, and the
reading order does not say which coproduct an input meant. The product name
does, and that is what Tier 1 already checks.
-}
type DatasetNumberIndex = M.Map Int (NE.NonEmpty (UUID.UUID, UUID.UUID))

{- | The numbers an input may quote: a dataset's, and failing that a product
line's, which names the process making that product.

A file that keeps a block of several products whole numbers each coproduct on
its own line, and its buyers quote that number. A file that also holds the
block's allocated datasets often numbers a coproduct line after the dataset
making it; the dataset's number then wins, and nothing changes for that file.
-}
numberIndex :: Harvest -> DatasetNumberIndex
numberIndex harvest = M.union (hvDatasetNumbers harvest) (hvProductNumbers harvest)

-- | Information about an unlinked technosphere exchange
data UnlinkedExchange = UnlinkedExchange
    { ueFlowName :: !T.Text
    , ueLocation :: !T.Text
    }
    deriving (Eq, Ord, Show)

{- | An EcoSpold1 input whose dataset number and declared location name two
different datasets of the product. The number is what the file links, so it
wins; this is the trace that the file contradicted itself.
-}
data LocationOverride = LocationOverride
    { loConsumer :: !T.Text
    , loConsumerLocation :: !T.Text
    , loFlowName :: !T.Text
    , loDeclared :: !T.Text -- the location the exchange declares
    , loLinked :: !T.Text -- the location of the dataset its number names
    , loDatasetNumber :: !Int
    }
    deriving (Eq, Ord, Show)

{- | One input several activities of this database answer equally well.

The winner is then the tie-break's, not the data's: it reads the file's own
ranking (a block filed under an obsolete category supplies nothing, then
activity name, then location) and the identifier breaks the last tie. An input
that names its supplier narrows the field to the activities carrying that name,
and is counted here only when several of them do. Reported so a modeller can
say which one was meant.
-}
data AmbiguousProducer = AmbiguousProducer
    { apProduct :: !T.Text
    -- ^ Product name several activities produce
    , apChosen :: !T.Text
    -- ^ Activity the tie-break returned
    , apCandidates :: !Int
    -- ^ How many activities answered
    }
    deriving (Eq, Ord, Show)

{- | Summary of unlinked exchanges grouped by consumer activity, and of the
linked ones worth a word.
'Monoid' is hand-written: bare 'Int' has no canonical instance, and using
'Sum Int' would force every reader to unwrap.
-}
data UnlinkedSummary = UnlinkedSummary
    { usActivities :: !(M.Map T.Text [UnlinkedExchange]) -- consumer name → list of unlinked exchanges
    , usTotalLinks :: !Int
    , usFoundLinks :: !Int
    , usMissingLinks :: !Int
    , usLocationOverrides :: ![LocationOverride]
    , usAmbiguousProducers :: ![AmbiguousProducer]
    }
    deriving (Show)

instance Semigroup UnlinkedSummary where
    s1 <> s2 =
        UnlinkedSummary
            { usActivities = M.unionWith (++) (usActivities s1) (usActivities s2)
            , usTotalLinks = usTotalLinks s1 + usTotalLinks s2
            , usFoundLinks = usFoundLinks s1 + usFoundLinks s2
            , usMissingLinks = usMissingLinks s1 + usMissingLinks s2
            , usLocationOverrides = usLocationOverrides s1 ++ usLocationOverrides s2
            , usAmbiguousProducers = usAmbiguousProducers s1 ++ usAmbiguousProducers s2
            }

instance Monoid UnlinkedSummary where
    mempty =
        UnlinkedSummary
            { usActivities = M.empty
            , usTotalLinks = 0
            , usFoundLinks = 0
            , usMissingLinks = 0
            , usLocationOverrides = []
            , usAmbiguousProducers = []
            }

{- | Report the inputs this database does not answer itself, and the ties broken
blind. Nothing here is a missing supplier yet: a dependency is asked next.
-}
reportUnlinkedSummary :: UnlinkedSummary -> IO ()
reportUnlinkedSummary summary = do
    mapM_ (reportProgress Info . T.unpack) (leftForADependency summary)
    reportAmbiguousProducers (usAmbiguousProducers summary)

{- | Report the inputs whose supplier the ranking picked among several.
Deduplicated on (product, chosen activity): one line per choice made, however
many activities of the database buy that product.
-}
reportAmbiguousProducers :: [AmbiguousProducer] -> IO ()
reportAmbiguousProducers [] = return ()
reportAmbiguousProducers ties = do
    reportProgress Warning $
        printf
            "%d product(s) several activities of this database answer equally well - nothing in the row says which, so the ranking chose"
            (length unique)
    forM_ unique $ \AmbiguousProducer{apProduct, apChosen, apCandidates} ->
        reportProgress Warning $
            printf
                "  - %s - %d producers, linked to %s"
                (T.unpack apProduct)
                apCandidates
                (T.unpack apChosen)
  where
    -- One line per choice made, and the first one made. A later row for the
    -- same product and activity can carry a different count, when its input
    -- named its supplier and narrowed the field; the line says which choice was
    -- made, and the report below names the inputs that named one.
    unique :: [AmbiguousProducer]
    unique = oncePerKey (\t -> (apProduct t, apChosen t)) ties

{- | The inputs no activity of this database answers, grouped by the activity
that buys them, the ten hungriest first and three inputs each.

They are not missing suppliers: this pass only asks the database about itself,
and a dependency is asked next ('fixActivityLinksWithCrossDB'), which is where
an input that nothing can answer is finally named. Saying "missing" here made a
file that loads whole read as broken.
-}
leftForADependency :: UnlinkedSummary -> [T.Text]
leftForADependency summary
    | M.null (usActivities summary) = []
    | otherwise =
        -- The count sits on the line before, which every caller prints; naming
        -- it again here would only make "1 activities" possible.
        "Left for a dependency, by the activity that buys them:"
            : concatMap activityLines sortedActivities
                <> [T.pack (printf "  ... and %d more activities" remainingCount) | remainingCount > 0]
  where
    activities :: M.Map T.Text [UnlinkedExchange]
    activities = usActivities summary

    activityCount :: Int
    activityCount = M.size activities

    sortedActivities :: [(T.Text, [UnlinkedExchange])]
    sortedActivities = take 10 $ reverse $ sortOn' (length . snd) $ M.toList activities

    remainingCount :: Int
    remainingCount = activityCount - length sortedActivities

    activityLines :: (T.Text, [UnlinkedExchange]) -> [T.Text]
    activityLines (actName, unlinkedExchanges) =
        ("  - " <> actName <> ": " <> countedInputs (length uniqueExchanges))
            : map inputLine (take 3 uniqueExchanges)
                <> [T.pack (printf "      ... and %d more" (length uniqueExchanges - 3)) | length uniqueExchanges > 3]
      where
        uniqueExchanges :: [UnlinkedExchange]
        uniqueExchanges = nub unlinkedExchanges

    countedInputs :: Int -> T.Text
    countedInputs 1 = "1 input"
    countedInputs n = T.pack (show n) <> " inputs"

    inputLine :: UnlinkedExchange -> T.Text
    inputLine ue
        | T.null (ueLocation ue) = "      * " <> ueFlowName ue
        | otherwise = "      * " <> ueFlowName ue <> " [" <> ueLocation ue <> "]"

    sortOn' :: (Ord b) => (a -> b) -> [a] -> [a]
    sortOn' f = sortBy (\a b -> compare (f a) (f b))

    nub :: [UnlinkedExchange] -> [UnlinkedExchange]
    nub = map NE.head . NE.group . sort

-- | Normalize text for matching: lowercase, strip whitespace, normalize Unicode
normalizeText :: T.Text -> T.Text
normalizeText = T.toLower . T.strip . normalizeUnicode

{- | Every activity of the database under the key its reference product gives
it, ranked best first.

When several activities answer one key they are duplicates of each other, a
block exported twice, most often because one of the two has been retired. The
file says which: a retired block is filed under an obsolete category, and
'activityIsObsolete' reads it, so the block still in service supplies and the
retired one supplies nothing. On the Agribalyse 4.0 export of 13 May 2026 that
settles all ten of its duplicated products.

Two blocks the file gives no way to tell apart are ordered by activity name
then by location, never by identifier: a change in how identity is minted must
not move a supply chain. The identifier breaks the last tie only.

'activityIsObsolete' answers on a spelling: a @Category@ whose segments include
one reading @Obsolete@. A format that marks a retired block some other way, or
not at all, therefore answers 'False' for every dataset, and the ranking starts
at the activity name. The axis is there for the formats that say it.

The duplication is a defect in its own right, and 'Database.Quality' reports it
as one, along with an input a retired block supplies.
-}
rankedProducers ::
    (Ord k) =>
    (T.Text -> Activity -> k) ->
    UnitDB ->
    ActivityMap ->
    TechFlowDB ->
    M.Map k (NE.NonEmpty NameProducer)
rankedProducers keyOf unitDB activities techFlowDb =
    M.map (NE.sortWith producerOrder) $
        M.fromListWith
            (<>)
            [ (keyOf (normalizeText (tfName flow)) act, producing actUUID made act ex NE.:| [])
            | ((actUUID, prodUUID), act) <- M.toList activities
            , (made, ex) <- productsMade prodUUID act
            , Just flow <- [M.lookup (exchangeFlowId ex) techFlowDb]
            ]
  where
    producing :: UUID.UUID -> UUID.UUID -> Activity -> Exchange -> NameProducer
    producing actUUID prodUUID act ex =
        NameProducer
            { npActivityUUID = actUUID
            , npProductUUID = prodUUID
            , npActivityName = activityName act
            , npLocation = activityLocation act
            , npProductLocation = exchangeStatedLocation ex
            , npObsolete = activityIsObsolete act
            , npReferenceUnit = getUnitNameForExchange unitDB ex
            }

-- | Supplier lookup for EcoSpold1: the reference product name and the location.
buildSupplierIndex :: UnitDB -> ActivityMap -> TechFlowDB -> SupplierIndex
buildSupplierIndex = rankedProducers (\name act -> (name, activityLocation act))

-- | Supplier lookup for SimaPro: the reference product name and nothing else.
buildSupplierIndexByName :: UnitDB -> ActivityMap -> TechFlowDB -> NameOnlyIndex
buildSupplierIndexByName = rankedProducers const

-- | The rank a producer holds among those sharing a product name.
producerOrder :: NameProducer -> (Bool, T.Text, T.Text, UUID.UUID)
producerOrder p = (npObsolete p, npActivityName p, npLocation p, npActivityUUID p)

{- | Fix EcoSpold1 activity links by resolving supplier references.
An input's dataset number names its supplier first, checked against the
product name; (flowName, location) is the fallback when the number resolves
to nothing, and the name alone when it covers a single dataset. A number that
contradicts the declared location is reported, not overruled.
Unlinked exchanges stay unlinked so that cross-DB linking can resolve them.
Location aliases map wrongLocation → correctLocation (e.g., "ENTSO" → "ENTSO-E")
-}
fixEcoSpold1ActivityLinks :: M.Map T.Text T.Text -> DatasetNumberIndex -> SimpleDatabase -> IO SimpleDatabase
fixEcoSpold1ActivityLinks locationAliases dsIndex db = do
    let ctx = ecoSpold1LinkContext locationAliases dsIndex db
        (fixedActivities, summary) = fixAllActivities ctx (sdbActivities db)
    reportProgress Info $
        printf
            "Built supplier index with %d entries for activity linking (%d location aliases, %d name-only entries, %d dataset-number entries)"
            (M.size (elcSupplierIndex ctx))
            (M.size locationAliases)
            (M.size (elcNameIndex ctx))
            (M.size dsIndex)

    reportProgress Info $
        printf
            "Linking within the database: %d/%d inputs answered here (%.1f%%), %d left for a dependency"
            (usFoundLinks summary)
            (usTotalLinks summary)
            (if usTotalLinks summary > 0 then 100.0 * fromIntegral (usFoundLinks summary) / fromIntegral (usTotalLinks summary) else 0.0 :: Double)
            (usMissingLinks summary)

    -- Report grouped summary of unlinked exchanges
    reportUnlinkedSummary summary
    reportLocationOverrides (usLocationOverrides summary)

    return $ db{sdbActivities = fixedActivities}

{- | One line per input whose dataset number and declared location named two
different datasets, sorted so one consumer's lines sit together.
-}
reportLocationOverrides :: [LocationOverride] -> IO ()
reportLocationOverrides [] = pure ()
reportLocationOverrides overrides = do
    reportProgress Warning $
        printf
            "Dataset number overrides the declared location on %d inputs (the number is the supplier the file links; the location is a label)"
            (length overrides)
    forM_ shown $ \o ->
        reportProgress Warning $
            printf
                "  - %s [%s]: %s declares %s, dataset %d is %s"
                (T.unpack (loConsumer o))
                (T.unpack (loConsumerLocation o))
                (T.unpack (loFlowName o))
                (T.unpack (loDeclared o))
                (loDatasetNumber o)
                (T.unpack (loLinked o))
    when (length overrides > length shown) $
        reportProgress Warning $
            printf "  ... and %d more" (length overrides - length shown)
  where
    shown :: [LocationOverride]
    shown = take 20 (sort overrides)

{- | Bundle of lookup tables threaded through EcoSpold1 activity-link resolution.
Previously these fields were passed as positional parameters through
'fixAllActivities' -> 'fixActivityExchanges' -> 'fixExchangeLink', each call
re-forwarding the same values. The record collapses the cascade to a single
argument and makes the dependencies explicit.
-}
data ExchangeLinkContext = ExchangeLinkContext
    { elcLocationAliases :: !(M.Map T.Text T.Text)
    , elcSupplierIndex :: !SupplierIndex
    , elcNameIndex :: !NameOnlyIndex
    , elcDatasetIndex :: !DatasetNumberIndex
    , elcFlowDB :: !TechFlowDB
    , elcActivities :: !ActivityMap
    }

-- | The lookup tables 'fixAllActivities' links an EcoSpold1 database with.
ecoSpold1LinkContext :: M.Map T.Text T.Text -> DatasetNumberIndex -> SimpleDatabase -> ExchangeLinkContext
ecoSpold1LinkContext locationAliases dsIndex db =
    ExchangeLinkContext
        { elcLocationAliases = locationAliases
        , elcSupplierIndex = buildSupplierIndex (sdbUnits db) (sdbActivities db) (sdbTechFlows db)
        , -- Name-only index, for exchanges missing the location attribute
          elcNameIndex = buildSupplierIndexByName (sdbUnits db) (sdbActivities db) (sdbTechFlows db)
        , elcDatasetIndex = dsIndex
        , elcFlowDB = sdbTechFlows db
        , elcActivities = sdbActivities db
        }

-- | Fix all activities and return statistics with unlinked summary
fixAllActivities :: ExchangeLinkContext -> ActivityMap -> (ActivityMap, UnlinkedSummary)
fixAllActivities ctx activities =
    let results = M.map (fixActivityExchanges ctx) activities
        summaries = map snd $ M.elems results
        combinedSummary = mconcat summaries
        fixedActivities = M.map fst results
     in (fixedActivities, combinedSummary)

-- | Fix activity exchanges and return (fixed activity, UnlinkedSummary)
fixActivityExchanges :: ExchangeLinkContext -> Activity -> (Activity, UnlinkedSummary)
fixActivityExchanges ctx act =
    let (fixedExchanges, summaries) = unzip $ map (fixExchangeLink ctx act) (exchanges act)
        combinedSummary = mconcat summaries
     in (act{activityLines = packExchanges fixedExchanges}, combinedSummary)

{- | Fix a single exchange's activity link by (flowName, location) match.

Unlinked exchanges stay unlinked for cross-DB resolution.
Returns (fixed exchange, UnlinkedSummary)
-}
fixExchangeLink :: ExchangeLinkContext -> Activity -> Exchange -> (Exchange, UnlinkedSummary)
fixExchangeLink ExchangeLinkContext{..} consumer ex@TechnosphereExchange{techFlowId = fid, techRole = role, techSupplierClaim = claim, techLocation = statedLoc}
    | role == Input || role == ReferenceInput =
        let linked overrides ties actUUID prodUUID =
                ( ex{techFlowId = prodUUID, techActivityLinkId = Just actUUID}
                , mempty{usTotalLinks = 1, usFoundLinks = 1, usLocationOverrides = overrides, usAmbiguousProducers = ties}
                )
            unlinked flow lookupLoc =
                let ue = UnlinkedExchange (tfName flow) lookupLoc
                 in (ex, mempty{usActivities = M.singleton (activityName consumer) [ue], usTotalLinks = 1, usMissingLinks = 1})
         in case M.lookup fid elcFlowDB of
                Just flow ->
                    -- Tier 1: dataset-number lookup with name validation
                    case claimedNumber claim >>= \dsNum -> (,) dsNum <$> (M.lookup dsNum elcDatasetIndex >>= supplierNamed flow) of
                        Just (dsNum, (actUUID, prodUUID)) ->
                            linked (locationOverride flow dsNum (actUUID, prodUUID)) [] actUUID prodUUID
                        Nothing ->
                            -- Tier 2: name + location lookup
                            let soleSupplier = M.lookup (normalizeText (tfName flow)) elcNameIndex >>= sole
                                lookupLoc
                                    | T.null declaredLoc = maybe declaredLoc npLocation soleSupplier
                                    | otherwise = declaredLoc
                                key = (normalizeText (tfName flow), lookupLoc)
                             in case M.lookup key elcSupplierIndex of
                                    Just producers ->
                                        let chosen = NE.head producers
                                         in linked [] (tiedOn (tfName flow) producers) (npActivityUUID chosen) (npProductUUID chosen)
                                    Nothing ->
                                        -- Tier 3: the name alone, and only when it
                                        -- covers a single dataset. A name shared by
                                        -- several geographies names none of them.
                                        case soleSupplier of
                                            Just p -> linked [] [] (npActivityUUID p) (npProductUUID p)
                                            Nothing -> unlinked flow lookupLoc
                Nothing ->
                    (ex, mempty{usTotalLinks = 1, usMissingLinks = 1})
    | otherwise = (ex, mempty)
  where
    loc :: T.Text
    loc = locationCode statedLoc

    declaredLoc :: T.Text
    declaredLoc = fromMaybe loc (M.lookup loc elcLocationAliases)

    -- The number names several datasets whenever the block it came from was
    -- allocated into coproducts, and then only the product name says which one
    -- the input asked for. That name was already what Tier 1 checked when the
    -- number named a single dataset; here it also chooses. Two coproducts
    -- published under one name leave it with nothing to choose on, so the
    -- number answers nothing and the tiers below take their turn, exactly as
    -- when the name does not match at all.
    supplierNamed :: TechnosphereFlow -> NE.NonEmpty (UUID.UUID, UUID.UUID) -> Maybe (UUID.UUID, UUID.UUID)
    supplierNamed flow candidates =
        NE.nonEmpty (NE.filter (produces (normalizeText (tfName flow))) candidates) >>= sole

    produces :: T.Text -> (UUID.UUID, UUID.UUID) -> Bool
    produces name (_, prodUUID) = Just name == (normalizeText . tfName <$> M.lookup prodUUID elcFlowDB)

    -- The number named a dataset. When the declared location names another
    -- dataset of the same product, the number still wins: it is what the file
    -- links, and the results a database publishes follow it. The override is
    -- recorded so a reader can see the file contradict itself.
    locationOverride :: TechnosphereFlow -> Int -> (UUID.UUID, UUID.UUID) -> [LocationOverride]
    locationOverride flow dsNum supplierKey =
        [ LocationOverride
            { loConsumer = activityName consumer
            , loConsumerLocation = activityLocation consumer
            , loFlowName = tfName flow
            , loDeclared = loc
            , loLinked = activityLocation supplier
            , loDatasetNumber = dsNum
            }
        | not (T.null declaredLoc)
        , Just supplier <- [producerKeyOf elcActivities supplierKey >>= (`M.lookup` elcActivities)]
        , activityLocation supplier /= declaredLoc
        , M.member (normalizeText (tfName flow), declaredLoc) elcSupplierIndex
        ]
fixExchangeLink _ _ ex@BiosphereExchange{} = (ex, mempty)
-- A WasteExchange in input direction (consumed by treatment) would benefit
-- from the same supplier-lookup logic as a technosphere Input, but at this
-- stage we leave waste links to the cross-DB linker (see CrossLinking) and
-- the downstream parsers. Pure pass-through here.
fixExchangeLink _ _ ex@WasteExchange{} = (ex, mempty)

{- |
Load all EcoSpold files with optimized parallel processing and deduplication.

This function implements a high-performance loading strategy:
1. **Chunked Processing**: Split files into optimal chunks (500 files/chunk)
2. **Controlled Parallelism**: Limit concurrent file handles (4 max)
3. **Memory Management**: Process chunks sequentially to control memory usage
4. **Deduplication**: Automatic flow and unit deduplication across files

Performance characteristics:
- Memory usage: ~2-4GB peak for Ecoinvent 3.8
- Processing time: ~45s for 18K activities (cold start)
- Parallelism: 4x concurrent file parsing within chunks
- Chunk size: 500 files (optimal for memory vs parallelism trade-off)

Used when no cache exists or caching is disabled.
-}
loadDatabase :: UC.UnitConfig -> FilePath -> IO (Either T.Text SimpleDatabase)
loadDatabase unitConfig = loadDatabaseWithLocationAliases (defaultBuildInputs unitConfig)

{- | Load all EcoSpold files with location aliases
Location aliases map wrongLocation → correctLocation (e.g., "ENTSO" → "ENTSO-E")

The 'UnitConfig' is passed down to parsers so reference-product amounts can be
normalized to the canonical base unit of their dimension at ingest time.

The patches are applied here, to what the source states, and nowhere later: a
database rebuilt from the activities of a loaded one (re-staged to edit its
dependencies) reads amounts that already carry them, and a @scale@ applied
again there would compound.
-}
loadDatabaseWithLocationAliases :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
loadDatabaseWithLocationAliases opts path = do
    loaded <- readSourceUnder opts path
    traverse (patchedUnder opts) loaded

{- | The database with the configured patches applied, saying what each one
touched. A patch that matched no exchange is almost certainly a wrong selector
(a mistyped name, a location spelt as another format spells it), and staying
silent would leave the database scoring as if the patch had never been
declared.
-}
patchedUnder :: BuildInputs -> SimpleDatabase -> IO SimpleDatabase
patchedUnder opts db = patched <$ mapM_ reportPatch stats
  where
    patched :: SimpleDatabase
    stats :: [(ExchangePatch, Int)]
    (patched, stats) = applyExchangePatches (biPatches opts) db

    reportPatch :: (ExchangePatch, Int) -> IO ()
    reportPatch (patch, 0) =
        reportProgress Warning $
            "  [patch] \"" <> T.unpack (describeExchangePatch patch) <> "\" touched 0 exchanges. Check the selector."
    reportPatch (patch, touched) =
        reportProgress Info $
            "  [patch] \"" <> T.unpack (describeExchangePatch patch) <> "\" applied to " <> show touched <> " exchanges"

-- | The load itself, before anything is said about what the key refused.
readSourceUnder :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
readSourceUnder opts path = do
    -- Check if path is a file (SimaPro CSV) or directory (EcoSpold)
    isFile <- doesFileExist path
    isDir <- doesDirectoryExist path

    if isFile
        then case map toLower (takeExtension path) of
            ".csv" -> loadSimaProCSV opts path
            ".xml" -> loadSingleEcoSpold1File opts path
            ".spold" -> loadEcoSpoldFiles opts (EcoSpold2Files M.empty [path])
            ".xlsx" -> loadBrightwayExcel opts path
            _ -> return $ Left $ T.pack $ "Unsupported file type: " ++ path
        else
            if isDir
                then do
                    isOlca <- OlcaPackage.isOlcaPackage path
                    hasProcesses <- doesDirectoryExist (path </> "processes")
                    if isOlca
                        then OlcaSchema.parseOlcaDirectory (biUnitConfig opts) (biAllocation opts) path
                        else
                            if hasProcesses
                                then ILCD.parseILCDDirectory (biUnitConfig opts) (biAllocation opts) path
                                else loadEcoSpoldDirectory opts path
                else return $ Left $ T.pack $ "Path does not exist: " ++ path

-- | What 'allocate' reads, for a load of these inputs over these units.
allocating :: BuildInputs -> UnitDB -> Allocating
allocating opts unitDB =
    Allocating
        { alKey = fileReadingKey (biAllocation opts)
        , alUnitConfig = biUnitConfig opts
        , alUnitDB = unitDB
        }

-- | The inputs of a load with nothing configured.
defaultBuildInputs :: UC.UnitConfig -> BuildInputs
defaultBuildInputs unitConfig =
    BuildInputs
        { biUnitConfig = unitConfig
        , biLocationAliases = M.empty
        , biAllocation = ReadDeclared
        , biPatches = []
        }

{- | Everything a directory load was offered and could not turn into a dataset.

Named together rather than one at a time: a publisher writes its file names by
one convention, so a directory that has one unreadable file usually has
thousands, and naming the first alone would take as many loads to find that out
as there are files. The first ten are named and the count says how many there
were.
-}
refusedFiles :: Int -> NE.NonEmpty T.Text -> T.Text
refusedFiles offered refusals =
    T.intercalate "\n" (header : map ("  " <>) (NE.take 10 refusals) <> rest)
  where
    refused :: Int
    refused = length refusals

    header :: T.Text
    header = T.pack $ printf "%d of %d files became no process:" refused offered

    rest :: [T.Text]
    rest = ["  ... and " <> T.pack (show (refused - 10)) <> " more" | refused > 10]

{- | Allocate a parsed dataset before it is keyed: one entry per process
'allocateWith' splits it into, with the fractions the dataset gives single
lines, each carrying the file's flows and units, so the entry is then keyed on
its own reference product. Those fractions name lines by their place in the
block, so no entry keeps them.
-}
allocateParsed :: BuildInputs -> ParsedDataset -> [ParsedDataset]
allocateParsed opts parsed =
    [ parsed{pdActivity = act, pdExchangeShares = noExchangeShares}
    | act <- NE.toList (allocateWith (allocating opts unitMap) (pdExchangeShares parsed) (pdActivity parsed))
    ]
  where
    unitMap :: UnitDB
    unitMap = M.fromList [(unitId u, u) | u <- pdUnits parsed]

-- | Load SimaPro CSV file
loadSimaProCSV :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
loadSimaProCSV opts csvPath = do
    let unitConfig = biUnitConfig opts
    parsed <- SimaPro.parseSimaProCSV unitConfig csvPath
    case parsed of
        Left err -> return (Left err)
        Right SimaPro.SimaProFile{spfActivities = activities, spfTechFlows = techFlowDB, spfBioFlows = bioFlowDB, spfWasteFlows = wasteFlowDB, spfUnits = unitDB, spfDocumentation = documentation, spfParameters = parameters} ->
            if null activities
                then return $ Left "No processes found in SimaPro CSV file."
                else do
                    -- Build ActivityMap with generated ProcessIds
                    -- For SimaPro: use the same UUID for both activity and product (like EcoSpold1)
                    let (procMap, collisions) = indexActivities (allocateAll (allocating opts unitDB) activities)
                    forM_ collisions $ reportProgress Warning . T.unpack

                    -- Build initial database
                    let simpleDb = SimpleDatabase procMap techFlowDB bioFlowDB wasteFlowDB unitDB documentation parameters [] (referenceConventionOf SimaProCSV)

                    -- Fix activity links using supplier lookup (same as EcoSpold1)
                    Right <$> linkWithinDatabaseByName unitConfig simpleDb

{- | Load a Brightway Excel (.xlsx) inventory.

Mirrors 'loadSimaProCSV': activities are
keyed @(activityUUID, referenceProductUUID)@, the workbook's parameters are the
database's, and within-file supplier
references are resolved by the shared name-based pass. Cross-database links to a
background database (e.g. ecoinvent) are resolved later by
'fixActivityLinksWithCrossDB', exactly as for SimaPro and EcoSpold.
-}
loadBrightwayExcel :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
loadBrightwayExcel opts xlsxPath = do
    let unitConfig = biUnitConfig opts
    parsed <- BrightwayExcel.parseBrightwayExcel unitConfig xlsxPath
    case parsed of
        Left err -> return $ Left err
        Right BrightwayExcel.Workbook{wbActivities = activities, wbTechFlows = techFlowDB, wbBioFlows = bioFlowDB, wbUnits = unitDB, wbParameters = parameters}
            | null activities -> return $ Left "No processes found in Brightway Excel file."
            | otherwise -> do
                let (procMap, collisions) = indexActivities (allocateAll (allocating opts unitDB) activities)
                    simpleDb = SimpleDatabase procMap techFlowDB bioFlowDB M.empty unitDB noDocumentation parameters [] (referenceConventionOf BrightwayExcel)
                forM_ collisions $ reportProgress Warning . T.unpack
                Right <$> linkWithinDatabaseByName unitConfig simpleDb

{- | Link a database to itself: every input looks for its supplier among this
database's own activities, by product name and without a location. What it
leaves unlinked is for a dependency to supply, not a missing supplier.
-}
linkWithinDatabaseByName :: UC.UnitConfig -> SimpleDatabase -> IO SimpleDatabase
linkWithinDatabaseByName unitConfig db = do
    let nameIndex = buildSupplierIndexByName (sdbUnits db) (sdbActivities db) (sdbTechFlows db)
    reportProgress Info $ printf "Built name-only supplier index with %d entries for linking within the database" (M.size nameIndex)

    -- Count and report statistics
    let (fixedActivities, summary) = fixAllActivitiesByName unitConfig (sdbUnits db) nameIndex (sdbTechFlows db) (sdbActivities db)

    reportProgress Info $
        printf
            "Linking within the database: %d/%d inputs answered here (%.1f%%), %d left for a dependency"
            (usFoundLinks summary)
            (usTotalLinks summary)
            (if usTotalLinks summary > 0 then 100.0 * fromIntegral (usFoundLinks summary) / fromIntegral (usTotalLinks summary) else 0.0 :: Double)
            (usMissingLinks summary)

    -- Report grouped summary of unlinked exchanges
    reportUnlinkedSummary summary

    return $ db{sdbActivities = fixedActivities}

{- | Link an EcoSpold 2 input that names no activity to the one process of the
database whose reference product is the flow it buys. An exported parent
writes such inputs: they bought a coproduct, which only the allocation made
into a process of its own. The line carries no geography, so a flow several
processes make names none of them, and stays for a dependency to supply.
-}
linkSoleProducers :: SimpleDatabase -> IO SimpleDatabase
linkSoleProducers db = do
    let producers = M.fromListWith (<>) [(productId, activityId NE.:| []) | (activityId, productId) <- M.keys (sdbActivities db)]
        linkToSole ex = case ex of
            TechnosphereExchange{techActivityLinkId = Nothing, techRole = role, techFlowId = flow}
                | role == Input || role == ReferenceInput || role == AvoidedProduct
                , Just producer <- M.lookup flow producers >>= sole ->
                    ex{techActivityLinkId = Just producer}
            _ -> ex
        linked = M.map (\act -> act{activityLines = packExchanges (map linkToSole (exchanges act))}) (sdbActivities db)
        count = length . concatMap (filter (isJust . exchangeActivityLinkId) . nonPlainExchanges) . M.elems
    reportProgress Info $ printf "Linking within the database: %d input(s) without an activityLinkId bought the product of a single process here" (count linked - count (sdbActivities db))
    pure db{sdbActivities = linked}

-- | Fix all activities using name-only matching
fixAllActivitiesByName :: UC.UnitConfig -> UnitDB -> NameOnlyIndex -> TechFlowDB -> ActivityMap -> (ActivityMap, UnlinkedSummary)
fixAllActivitiesByName unitConfig unitDB idx techFlowDb activities =
    let results = M.map (fixActivityExchangesByName unitConfig unitDB idx techFlowDb) activities
        summaries = map snd $ M.elems results
        combinedSummary = mconcat summaries
        fixedActivities = M.map fst results
     in (fixedActivities, combinedSummary)

-- | Fix activity exchanges using name-only matching
fixActivityExchangesByName :: UC.UnitConfig -> UnitDB -> NameOnlyIndex -> TechFlowDB -> Activity -> (Activity, UnlinkedSummary)
fixActivityExchangesByName unitConfig unitDB idx techFlowDb act =
    let (fixedExchanges, summaries) = unzip $ map (fixExchangeLinkByName unitConfig unitDB idx techFlowDb (activityName act)) (exchanges act)
        combinedSummary = mconcat summaries
     in (act{activityLines = packExchanges fixedExchanges}, combinedSummary)

{- | A name-based supplier link is admissible only when the matrix builder could
later convert the consumer's exchange unit to the supplier's reference-product
unit. This mirrors the builder's own rule exactly (see 'Database.MatrixBuild'):
a conversion is needed only when the two units differ and both are non-empty,
and it must then succeed. So a link is safe when the units are identical, when
either side is empty, or when they are dimensionally compatible. Forming any
other link would abort the whole load – better to leave the input unlinked.
-}
linkUnitsCompatible :: UC.UnitConfig -> T.Text -> T.Text -> Bool
linkUnitsCompatible unitConfig consumerUnit supplierUnit =
    UC.unitKey unitConfig consumerUnit == UC.unitKey unitConfig supplierUnit
        || T.null (T.strip consumerUnit)
        || T.null (T.strip supplierUnit)
        || UC.unitsCompatible unitConfig consumerUnit supplierUnit

{- | Fix a single exchange's activity link using name-only matching.
Inputs and non-reference outputs (coproducts / avoided-production credits)
are eligible for relinking. A candidate is accepted only if its
reference-product unit is dimensionally compatible with the consumer exchange
('linkUnitsCompatible'); an incompatible candidate is skipped rather than
forming a link the matrix builder cannot convert – which would otherwise abort
the whole load.

Whatever the input says about its supplier is honoured first: a product name
several activities of the database produce says which one only when the row
states something more, and the two things a row states are the activity's name
(a Brightway Excel workbook writes one) and the geography it buys the product
under (a SimaPro row writes one into the product name, a Brightway Excel
workbook into its location column). The ranked head is the
fallback, and when it decides alone among several the tie is reported.

There is no second guess. An input naming a product no activity of this
database produces, or naming it under an activity name or a geography none of
them offers, stays unlinked, and the cross-database linker gets its turn on it.
Returns (fixed exchange, UnlinkedSummary).
-}
fixExchangeLinkByName :: UC.UnitConfig -> UnitDB -> NameOnlyIndex -> TechFlowDB -> T.Text -> Exchange -> (Exchange, UnlinkedSummary)
-- An input already answered keeps its supplier: a file read by name links none,
-- and a database built from another keeps the links that one made.
fixExchangeLinkByName _ _ _ _ _ ex@TechnosphereExchange{techActivityLinkId = Just _} = (ex, mempty{usTotalLinks = 1, usFoundLinks = 1})
-- One whose supplier was recorded buys from that very process: its name is not asked.
fixExchangeLinkByName _ _ _ _ _ ex@TechnosphereExchange{techSupplierClaim = ClaimRecorded _} = (ex, mempty{usTotalLinks = 1, usMissingLinks = 1})
fixExchangeLinkByName unitConfig unitDB idx techFlowDb consumerName ex@TechnosphereExchange{techFlowId = fid, techRole = role, techSupplierClaim = claim, techLocation = loc}
    | role == Input || role == ReferenceInput || role == AvoidedProduct =
        case M.lookup fid techFlowDb of
            Just flow ->
                let key = normalizeText (tfName flow)
                    consumerUnit = getUnitNameForExchange unitDB ex
                    relink p = ex{techFlowId = npProductUUID p, techActivityLinkId = Just (npActivityUUID p)}
                    -- Accept a candidate only when its reference unit can convert.
                    accept p
                        | linkUnitsCompatible unitConfig consumerUnit (npReferenceUnit p) = Just p
                        | otherwise = Nothing
                    unlinked =
                        ( ex
                        , mempty
                            { usActivities = M.singleton consumerName [UnlinkedExchange (tfName flow) (locationCode loc)]
                            , usTotalLinks = 1
                            , usMissingLinks = 1
                            }
                        )
                 in case M.lookup key idx >>= answering (claimedName claim) >>= offeredAt loc of
                        Nothing -> unlinked
                        Just answers -> case accept (NE.head answers) of
                            Nothing -> unlinked
                            Just p ->
                                ( relink p
                                , mempty
                                    { usTotalLinks = 1
                                    , usFoundLinks = 1
                                    , usAmbiguousProducers = tiedOn (tfName flow) answers
                                    }
                                )
            Nothing ->
                -- Flow not in technosphere map – shouldn't happen but be safe
                (ex, mempty{usTotalLinks = 1, usMissingLinks = 1})
    | otherwise = (ex, mempty) -- Reference products: nothing to relink
fixExchangeLinkByName _ _ _ _ _ ex@BiosphereExchange{} = (ex, mempty)
-- Waste link resolution is deferred to the cross-DB linker path.
fixExchangeLinkByName _ _ _ _ _ ex@WasteExchange{} = (ex, mempty)

-- | The dataset number a claim names, when it names one.
claimedNumber :: SupplierClaim -> Maybe Int
claimedNumber = \case
    ClaimByDatasetNumber n -> Just n
    ClaimByProduct -> Nothing
    ClaimById _ -> Nothing
    ClaimRecorded _ -> Nothing
    ClaimByName _ -> Nothing
    ClaimByNameAlone _ -> Nothing

{- | Whether the source named an activity by an identifier another database
could carry. An input that did and still found no supplier there is a dangling
identity, which the dangling scan names; anything else is an unsupplied
product, which the blocker report names.

A dataset number is not one of those: it numbers a dataset inside its own file
and means nothing in another database, so a row carrying one is judged on the
name it carries like any other.
-}
claimsAnActivityUUID :: SupplierClaim -> Bool
claimsAnActivityUUID = \case
    ClaimById _ -> True
    ClaimRecorded _ -> True
    ClaimByDatasetNumber _ -> False
    ClaimByProduct -> False
    ClaimByName _ -> False
    ClaimByNameAlone _ -> False

{- | The producers that answer an input, best first.

An input naming no activity is answered by every producer of the product it
asks for. One that names an activity is answered by the producers carrying that
name, and by nothing else: a name this database does not carry is a reference
to another database, so the input stays here unlinked and the cross-database
linker gets its turn on it. The name is matched the way every other name here
is, on 'normalizeText'.
-}
answering :: Maybe T.Text -> NE.NonEmpty NameProducer -> Maybe (NE.NonEmpty NameProducer)
answering Nothing producers = Just producers
answering (Just name) producers = NE.nonEmpty (NE.filter named producers)
  where
    named :: NameProducer -> Bool
    named p = normalizeText name == normalizeText (npActivityName p)

{- | The producers offering the product where the input says it buys it.

An input claims its supplier by product, and where the format writes the
geography into the product name the row claims a geography too, which its
'techLocation' carries. One product name covers every geography the
product is made in, so when the row states one it is the statement that says
which producer answers, and the ranking is left with nothing to decide.

A row stating no geography is answered by every producer, as before. One
stating a geography no producer of this database offers is answered by none:
the same reasoning as 'answering', because the geography is very often one of a
database this one depends on, and the cross-database linker weighs geographies
where this index cannot. Answering it with a producer of another geography
would be a fallback taken when the lookup failed, which is the defect this
narrowing exists to remove, not a smaller version of it.
-}
offeredAt :: ExchangeLocation -> NE.NonEmpty NameProducer -> Maybe (NE.NonEmpty NameProducer)
offeredAt stated producers = case stated of
    LocationNone -> Just producers
    LocationGlobal -> offering
    LocationCode _ -> offering
  where
    offering :: Maybe (NE.NonEmpty NameProducer)
    offering = NE.nonEmpty (NE.filter ((== stated) . npProductLocation) producers)

{- | The tie an input left the ranking to break: several producers answered it
equally well, and nothing in the row says which.
-}
tiedOn :: T.Text -> NE.NonEmpty NameProducer -> [AmbiguousProducer]
tiedOn productName answers
    | count <= 1 = []
    | otherwise =
        [ AmbiguousProducer
            { apProduct = productName
            , apChosen = npActivityName (NE.head answers)
            , apCandidates = count
            }
        ]
  where
    count :: Int
    count = NE.length answers

{- | Recursively collect files under @dir@ whose lowercased extension matches
@ext@. Lets an EcoSpold package load from its root even when the .spold datasets
sit in a subdirectory (e.g. ecoinvent's datasets/).
-}
findFilesByExtRecursive :: String -> FilePath -> IO [FilePath]
findFilesByExtRecursive ext =
    fmap (filter ((== ext) . map toLower . takeExtension)) . visibleFiles

{- | The unit conversions an EcoSpold 2 package ships in its master data, which
its formulas read. Without that file, or with tables that do not read, a
formula calling @UnitConversion@ is left out like any other that does not read.
-}
readUnitConversions :: [FilePath] -> IO Expr.UnitConversions
readUnitConversions files =
    either (\reason -> M.empty <$ reportProgress Warning (intercalate ", " files ++ ": " ++ reason)) pure . parseUnitConversions
        =<< mapM BS.readFile files

-- | Load EcoSpold files from directory
loadEcoSpoldDirectory :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
loadEcoSpoldDirectory opts dir = do
    reportProgress Info "Scanning directory for EcoSpold files"
    files <- visibleEntries dir
    -- .spold datasets may live in a subdirectory (e.g. ecoinvent's datasets/),
    -- so find them recursively. .xml (EcoSpold1) stays top-level to avoid
    -- sweeping up MasterData/metadata XML that sits beside the datasets.
    entries <- visibleFiles dir
    let spold2Files = filter ((== ".spold") . map toLower . takeExtension) entries
        conversionFiles = filter ((== "unitconversions.xml") . map toLower . takeFileName) entries
        spold1Files = [dir </> f | f <- files, map toLower (takeExtension f) == ".xml"]

    -- Determine which format to use based on what's found
    case (spold2Files, spold1Files) of
        ([], []) -> return $ Left $ T.pack $ "No EcoSpold files found in directory: " ++ dir
        ([], [singleXml]) -> do
            -- Single XML file: likely a multi-dataset EcoSpold1 file
            reportProgress Info $ "Found single EcoSpold1 file: " ++ singleXml
            reportColdLoad
            loadSingleEcoSpold1File opts singleXml
        ([], xs) -> do
            reportProgress Info $ "Found " ++ show (length xs) ++ " EcoSpold1 (.XML) files for processing"
            reportColdLoad
            loadEcoSpoldFiles opts (EcoSpold1Files xs)
        (xs, _) -> do
            -- Prefer EcoSpold2 if both present
            reportProgress Info $ "Found " ++ show (length xs) ++ " EcoSpold2 (.spold) files for processing"
            reportColdLoad
            conversions <- readUnitConversions conversionFiles
            loadEcoSpoldFiles opts (EcoSpold2Files conversions xs)

{- | The EcoSpold files of one load. EcoSpold 2 formulas read the unit
conversions its package ships beside the datasets; EcoSpold 1 has none.
-}
data EcoSpoldFiles
    = EcoSpold1Files [FilePath]
    | EcoSpold2Files Expr.UnitConversions [FilePath]

{- | Load the EcoSpold files named, divided among the workers.

The files may be a directory's or one file the caller named: what a file is
read as is decided here, by its own name and content, not by where it sits.
-}
loadEcoSpoldFiles :: BuildInputs -> EcoSpoldFiles -> IO (Either T.Text SimpleDatabase)
loadEcoSpoldFiles opts files = do
    -- Get actual number of CPU capabilities (respects +RTS -N)
    numWorkers <- getNumCapabilities
    let workers = distributeFiles numWorkers allFiles
    reportProgress Info $
        printf
            "Processing %d files with %d parallel workers (%d files per worker)"
            (length allFiles)
            numWorkers
            (length allFiles `div` numWorkers)

    -- Process all workers in parallel
    startTime <- getCurrentTime
    scoped <- inheritLogScope
    results <- mapConcurrently (scoped . processWorker startTime) (zip [1 ..] workers)

    -- Every file no worker could turn into a dataset, in one message: the
    -- workers each hold a share of the directory, so what one of them
    -- refused is a share of the answer.
    case concatMap NE.toList (lefts results) of
        (refusal : rest) -> return $ Left $ refusedFiles (length allFiles) (refusal NE.:| rest)
        [] -> do
            let !harvested = mconcat (rights results)

            endTime <- getCurrentTime
            let totalDuration = realToFrac $ diffUTCTime endTime startTime
            let totalFiles = length allFiles
            let avgFilesPerSec = fromIntegral totalFiles / totalDuration
            let totalRawFlows = hvRawFlows harvested
            let totalRawUnits = hvRawUnits harvested
            let totalFlows = M.size (hvTechFlows harvested) + M.size (hvBioFlows harvested)
            let flowDeduplication = if totalRawFlows > 0 then 100.0 * (1.0 - fromIntegral totalFlows / fromIntegral totalRawFlows) else 0.0 :: Double
            let unitDeduplication = if totalRawUnits > 0 then 100.0 * (1.0 - fromIntegral (M.size (hvUnits harvested)) / fromIntegral totalRawUnits) else 0.0 :: Double

            reportProgress Info $ printf "Parsing completed (%s, %.1f files/sec):" (formatDuration totalDuration) avgFilesPerSec
            reportProgress Info $ printf "  Activities: %d processes" (M.size (hvActivities harvested))
            reportProgress Info $
                printf
                    "  Flows: %d tech + %d bio (%.1f%% deduplication from %d raw)"
                    (M.size (hvTechFlows harvested))
                    (M.size (hvBioFlows harvested))
                    flowDeduplication
                    totalRawFlows
            reportProgress Info $
                printf
                    "  Units: %d unique (%.1f%% deduplication from %d raw)"
                    (M.size (hvUnits harvested))
                    unitDeduplication
                    totalRawUnits
            mapM_ (reportProgress Warning . T.unpack) (editionWarning (hvEditionsLeftOut harvested))

            -- For EcoSpold1: fix activity links using supplier lookup table
            let simpleDb = harvestDatabase (referenceConventionOf (if isEcoSpold1 then EcoSpold1 else EcoSpold2)) harvested
            case unitNamesDisagreeing harvested of
                (conflict : more) -> return (Left (T.intercalate "; " (conflict : more)))
                []
                    | isEcoSpold1 -> Right <$> fixEcoSpold1ActivityLinks locationAliases (numberIndex harvested) simpleDb
                    | otherwise -> Right <$> linkSoleProducers simpleDb
  where
    locationAliases :: MS.Map T.Text T.Text
    locationAliases = biLocationAliases opts

    allFiles :: [FilePath]
    allFiles = case files of
        EcoSpold1Files fs -> fs
        EcoSpold2Files _ fs -> fs

    isEcoSpold1 :: Bool
    isEcoSpold1 = case files of
        EcoSpold1Files _ -> True
        EcoSpold2Files _ _ -> False

    -- Process one worker's share of files
    processWorker :: UTCTime -> (Int, [FilePath]) -> IO (Either (NE.NonEmpty T.Text) Harvest)
    processWorker _startTime (workerNum, workerFiles) = do
        workerStartTime <- getCurrentTime
        reportProgress Info $ printf "Worker %d started: processing %d files" workerNum (length workerFiles)

        -- Parse all files for this worker using appropriate parser. An
        -- EcoSpold 1 file may hold several datasets, every one of which is
        -- read; EcoSpold 2 holds one, and addresses its suppliers by UUID
        -- rather than by dataset number, so it fills neither of those fields.
        let parseFile = case files of
                EcoSpold1Files _ -> streamParseAllDatasetsFromFile1
                EcoSpold2Files conversions _ -> fmap (fmap pure) . streamParseActivityAndFlowsFromFile conversions
        workerResults <- mapM parseFile workerFiles
        let paired = zipWith (\f -> either (Left . T.pack) (Right . (f,))) workerFiles workerResults
        let (unread, oks) = partitionEithers paired
        let (unreadableNames, keyed) = partitionEithers [keyDatasetsOf f (length rs) (concatMap (allocateParsed opts) rs) | (f, rs) <- oks]

        -- A file whose content has no reading and a file whose name has none
        -- are the same answer: it was offered and it becomes no dataset. They
        -- refuse together rather than one of them being dropped with a word.
        case unread <> unreadableNames of
            (refusal : rest) -> return $ Left (refusal NE.:| rest)
            [] -> do
                -- Forced whole here, so the list holds no dataset of this worker past its return.
                let !leftOut = force (filter (not . null) (map pdEditionLeftOut (concatMap snd oks)))
                    !harvested = (harvestOf (concat keyed)){hvEditionsLeftOut = leftOut}
                -- Each exchange is worked out here, on this worker's core: the formula
                -- kept on one is otherwise worked out later by the one thread that
                -- forces the whole database.
                evaluate (rnf [exchanges act | act <- M.elems (hvActivities harvested)])

                -- The one reading a name without a pair leaves is taken, and said.
                mapM_
                    (\f -> reportProgress Info $ f ++ ": the name states no activityUUID_productUUID, so the dataset is filed under the activity id and reference product it states")
                    [f | not isEcoSpold1, (f, _) <- oks, isNothing (pairInName f)]

                workerEndTime <- getCurrentTime
                let workerDuration = realToFrac $ diffUTCTime workerEndTime workerStartTime
                let filesPerSec = fromIntegral (length workerFiles) / workerDuration
                reportProgress Info $
                    printf
                        "Worker %d completed: %d activities, %d tech + %d bio + %d waste flows (%s, %.1f files/sec)"
                        workerNum
                        (M.size (hvActivities harvested))
                        (M.size (hvTechFlows harvested))
                        (M.size (hvBioFlows harvested))
                        (M.size (hvWasteFlows harvested))
                        (formatDuration workerDuration)
                        filesPerSec

                return $ Right harvested

    -- \| The datasets one file becomes, each under its own key, or the one
    --    reason it becomes none.
    --
    --    The key is read once per process the file holds, but a file with none is
    --    refused once: the traversal stops at the first process refused, so the
    --    refusals counted never exceed the files the directory offered.
    --
    --    An EcoSpold 2 file the allocation divided into several processes names
    --    one product, and each process is filed under its own product beside the
    --    activity the name gives: a process kept whole with its coproducts, once
    --    written and read back under a key, keeps every product it had.
    --
    keyDatasetsOf :: FilePath -> Int -> [ParsedDataset] -> Either T.Text [((UUID, UUID), ParsedDataset)]
    keyDatasetsOf filepath datasetsRead parsed =
        traverse (\p -> (,p) . ownProduct p <$> processKeyOf onlyDataset filepath p) parsed
      where
        ownProduct :: ParsedDataset -> (UUID, UUID) -> (UUID, UUID)
        ownProduct p (actUUID, prodUUID)
            | not isEcoSpold1 && length parsed > 1 = (actUUID, getReferenceProductUUID (pdActivity p))
            | otherwise = (actUUID, prodUUID)

        -- Several datasets share one file name, so none of them can claim it.
        onlyDataset :: Bool
        onlyDataset = datasetsRead == 1

    -- The (activity, product) pair one process is filed under
    processKeyOf :: Bool -> FilePath -> ParsedDataset -> Either T.Text (UUID, UUID)
    processKeyOf onlyDataset filepath parsed
        | isEcoSpold1 =
            -- EcoSpold1: prefer the identifier the file itself carries, so a
            -- dataset keeps its identity across releases; mint from name and
            -- location only when the file name carries none, or when the file
            -- holds several datasets.
            let activity = pdActivity parsed
                fileUUID = if onlyDataset then datasetUUIDFromPath filepath else Nothing
                actUUID = fromMaybe (generateActivityUUIDFromActivity activity) fileUUID
             in Right (actUUID, getReferenceProductUUID activity)
        | otherwise =
            -- EcoSpold2: a name with no reading (a file called after its
            -- product, say) leaves the dataset to name itself.
            maybe
                (Left $ T.pack $ filepath ++ ": the name is not [datasetNumber_]activityUUID_productUUID, and the file states no activity id that is a UUID, or no reference product, to be filed under instead")
                Right
                (pairInName filepath <|> statedKey parsed)

    -- EcoSpold2: the identifiers are in the file name. Some publishers put the
    -- dataset number in front of the pair, and the pair is then the last two
    -- parts. What says the leading part is a number rather than half of the
    -- name is that the two behind it are both identifiers, so a longer name is
    -- read only when they are: in any other name a part could as easily have
    -- been added at the end as at the front, and there is nothing to choose
    -- between the two readings. The number is dropped, this format addressing
    -- its suppliers by UUID and numbering no dataset.
    pairInName :: FilePath -> Maybe (UUID, UUID)
    pairInName filepath =
        case reverse (T.splitOn "_" (T.pack (takeBaseName filepath))) of
            [prodUUIDText, actUUIDText] ->
                Just (parseUUID actUUIDText, parseUUID prodUUIDText)
            prodUUIDText : actUUIDText : _ : _ ->
                (,) <$> UUID.fromText actUUIDText <*> UUID.fromText prodUUIDText
            _ -> Nothing

{- | Load a single EcoSpold1 file containing multiple datasets
This handles files where <ecoSpold> contains multiple <dataset> elements.

A file holding exactly one dataset is keyed like the per-file directory
path: the identifier its file name carries wins over the minted UUID.
Several datasets share one file name, so none of them can claim it.
-}
loadSingleEcoSpold1File :: BuildInputs -> FilePath -> IO (Either T.Text SimpleDatabase)
loadSingleEcoSpold1File opts filepath = do
    let locationAliases = biLocationAliases opts
    reportProgress Info "Parsing multi-dataset EcoSpold1 file..."
    read1 <- streamParseAllDatasetsFromFile1 filepath
    -- A file that holds no dataset would otherwise load as an empty database,
    -- which reads exactly like a complete one. It refuses instead, and says
    -- what the parser made of it, as it does for a CSV holding no process.
    case read1 of
        Left reason -> return $ Left (T.pack reason)
        Right parsed -> do
            reportProgress Info $ "Parsed " ++ show (length parsed) ++ " datasets from file"
            let results = concatMap (allocateParsed opts) parsed

            -- Build activity map from all parsed activities
            -- Counted as read, before allocation, as a directory counts them:
            -- a dataset of several products is still one dataset of the file.
            let fileUUID = case parsed of
                    [_] -> datasetUUIDFromPath filepath
                    _ -> Nothing
                !harvested = harvestOf [(datasetKey fileUUID r, r) | r <- results]
                simpleDb = harvestDatabase (referenceConventionOf EcoSpold1) harvested

            reportProgress Info $ printf "  Activities: %d processes" (M.size (hvActivities harvested))
            reportProgress Info $ printf "  Flows: %d tech + %d bio + %d waste (from %d raw)" (M.size (hvTechFlows harvested)) (M.size (hvBioFlows harvested)) (M.size (hvWasteFlows harvested)) (hvRawFlows harvested)
            reportProgress Info $ printf "  Units: %d unique (from %d raw)" (M.size (hvUnits harvested)) (hvRawUnits harvested)
            mapM_ (reportProgress Warning . T.unpack) (editionWarning (map pdEditionLeftOut parsed))

            Right <$> fixEcoSpold1ActivityLinks locationAliases (numberIndex harvested) simpleDb
  where
    datasetKey :: Maybe UUID.UUID -> ParsedDataset -> (UUID.UUID, UUID.UUID)
    datasetKey fileUUID parsed =
        let activity = pdActivity parsed
            actUUID = fromMaybe (generateActivityUUIDFromActivity activity) fileUUID
         in (actUUID, getReferenceProductUUID activity)

{- |
Where the matrix cache of a database sits. Naming it creates nothing: the
directory is made when the cache is saved, so asking where the cache of a
database just deleted was does not bring its directory back.

Matrix caches store pre-computed sparse matrices (technosphere A,
biosphere B) enabling direct LCA solving without matrix construction.

The cache lives next to the configured source path
(@takeDirectory sourcePath@). For uploaded databases this is the
upload directory; for preloaded/host-mounted databases it is the
mount directory. Either way the cache persists across restarts as
long as the source location does.

Cache invalidation is handled by a schema signature stored inside
the cache file, not by the filename.
-}
matrixCacheFile :: T.Text -> FilePath -> FilePath
matrixCacheFile dbName sourcePath = takeDirectory sourcePath </> ("volca.cache." ++ T.unpack dbName ++ ".bin.zst")

{- |
Load Database with pre-computed matrices from cache (second-tier).

This is the fastest loading method (~0.5s) as it bypasses both
XML parsing and matrix construction. The Database includes:
- All activities, flows, units (from SimpleDatabase)
- Pre-built indexes for fast querying
- Pre-computed sparse matrices (technosphere A, biosphere B)
- Activity and flow UUID mappings for matrix operations

Returns Nothing if no matrix cache exists, or if the one found was built with
other inputs than the ones in force: what it holds would not be what a fresh
read produces.
-}
loadCachedDatabaseWithMatrices :: T.Text -> FilePath -> BuildInputs -> IO (Maybe Database)
loadCachedDatabaseWithMatrices dbName dataDir inputs = do
    let zstdFile = matrixCacheFile dbName dataDir
    zstdExists <- doesFileExist zstdFile
    if not zstdExists
        then do
            reportCacheOperation "No matrix cache found"
            return Nothing
        else do
            -- Delegate to the shared reader; a Nothing here means the cache
            -- is corrupted or was written by another schema, and the database
            -- is rebuilt from source, as it is when the cache was built under
            -- other inputs. The file is left alone: a rebuild overwrites it
            -- anyway, and a host that ships only the cache (see
            -- 'Manager.loadDatabaseRawWithCrossDB') has no source to rebuild
            -- from, so deleting it there destroyed the only copy of the data.
            result <- loadCompressedCacheFile zstdFile
            case result of
                Just db | dbBuiltWith db == inputs -> return (Just db)
                Just db -> do
                    reportCacheOperation $ "Cache was built with another " ++ builtWithDifference (dbBuiltWith db) inputs
                    rebuild
                Nothing -> rebuild
  where
    rebuild :: IO (Maybe Database)
    rebuild = Nothing <$ reportCacheOperation "Will rebuild database from source files"

-- | Which of the build inputs a cache disagrees with, for the log line.
builtWithDifference :: BuildInputs -> BuildInputs -> String
builtWithDifference cached current =
    intercalate " and " $
        ["unit table" | biUnitConfig cached /= biUnitConfig current]
            ++ ["location aliases" | biLocationAliases cached /= biLocationAliases current]
            ++ ["allocation key" | biAllocation cached /= biAllocation current]
            ++ ["patches" | biPatches cached /= biPatches current]

-- | Load compressed (.bin.zst) cache file with header validation
loadCompressedCacheFile :: FilePath -> IO (Maybe Database)
loadCompressedCacheFile zstdFile = do
    reportCacheInfo zstdFile
    catch
        ( withProgressTiming Cache "Matrix cache load with zstd decompression" $ do
            contents <- BS.readFile zstdFile
            -- Check minimum size for header (16 bytes)
            if BS.length contents < 16
                then do
                    reportCacheOperation "Cache file too small (missing header)"
                    return Nothing
                else do
                    let (header, compressed) = BS.splitAt 16 contents
                        (magic, sigBytes) = BS.splitAt 8 header
                    -- Check magic bytes
                    if magic /= cacheMagic
                        then do
                            reportCacheOperation "Invalid cache file (wrong magic bytes)"
                            return Nothing
                        else do
                            -- Check schema signature
                            let storedSig = decodeEx sigBytes :: Word64
                            if storedSig /= schemaSignature
                                then do
                                    reportCacheOperation $ "Schema mismatch: cache=" ++ show storedSig ++ " current=" ++ show schemaSignature
                                    reportCacheOperation "Cache will be rebuilt with new schema"
                                    return Nothing
                                else do
                                    -- Decompress and decode the payload
                                    case Zstd.decompress compressed of
                                        Zstd.Skip -> do
                                            reportError "Zstd decompression failed: Skip"
                                            return Nothing
                                        Zstd.Error err -> do
                                            reportError $ "Zstd decompression failed: " ++ show err
                                            return Nothing
                                        Zstd.Decompress decompressed -> do
                                            -- 'store' evaluates each value it reads before building the next
                                            -- one with it, so the database comes out whole: forcing it deeply
                                            -- again walked a gigabyte of values for nothing.
                                            db' <- evaluate (decodeEx decompressed)
                                            reportCacheOperation $
                                                "Matrix cache loaded: "
                                                    ++ show (dbActivityCount db')
                                                    ++ " activities, "
                                                    ++ show (VU.length $ dbTechnosphereTriples db')
                                                    ++ " tech entries, "
                                                    ++ show (VU.length $ dbBiosphereTriples db')
                                                    ++ " bio entries (decompressed)"
                                            return (Just db')
        )
        ( \(e :: SomeException) -> do
            reportError $ "Compressed cache load failed: " ++ show e
            reportCacheOperation "The compressed cache file is corrupted or incompatible"
            return Nothing
        )

{- |
Save Database with pre-computed matrices to cache.

Serializes the complete Database including sparse matrices to enable
ultra-fast startup (~0.5s load time). The cache file includes:
- 8 bytes magic ("VOLCACHE")
- 8 bytes schema signature (auto-generated from type structure)
- Zstd compressed Database binary

Should be called after matrix construction is complete.
-}
saveCachedDatabaseWithMatrices :: T.Text -> FilePath -> Database -> IO ()
saveCachedDatabaseWithMatrices dbName dataDir db = do
    let zstdFile = matrixCacheFile dbName dataDir
    createDirectoryIfMissing True (takeDirectory zstdFile)
    reportCacheOperation $ "Saving Database with matrices to compressed cache: " ++ zstdFile
    withProgressTiming Cache "Matrix cache save with zstd compression" $ do
        -- Serialize to ByteString (store returns strict ByteString)
        let serialized = encode db
        -- Compress with zstd (level 1 = fast compression, ~5% larger than level 3)
        let compressed = Zstd.compress 1 serialized
        -- Build header: magic (8 bytes) + schema signature (8 bytes)
        let signatureBytes = encode schemaSignature
        let header = cacheMagic <> signatureBytes
        -- Write header + compressed data
        BS.writeFile zstdFile (header <> compressed)
        reportCacheOperation $
            "Matrix cache saved ("
                ++ show (dbActivityCount db)
                ++ " activities, "
                ++ show (VU.length $ dbTechnosphereTriples db)
                ++ " tech entries, "
                ++ show (VU.length $ dbBiosphereTriples db)
                ++ " bio entries, compressed)"

--------------------------------------------------------------------------------
-- Cross-Database Linking
--------------------------------------------------------------------------------

{- | CrossDBLinkingStats, mempty, (<>),
  crossDBLinksCount, unresolvedCount, crossDBBySource
  are now defined in Types and re-exported from this module.
-}

{- | Load EcoSpold files with cross-database linking support.

This function loads EcoSpold files and then attempts to resolve unlinked
technosphere exchanges by searching across other already-loaded databases.

The loading sequence:
1. Parse XML files into SimpleDatabase
2. Build supplier index for THIS database
3. Attempt linking within THIS database (standard behavior)
4. For remaining unlinked exchanges, search OTHER databases
5. Report linking summary with cross-DB statistics
-}
loadDatabaseWithCrossDBLinking ::
    -- | What this database is read under: units, aliases, allocation key, patches
    BuildInputs ->
    -- | Pre-built indexes from other databases
    [IndexedDatabase] ->
    -- | Synonym database for name matching
    SynonymDB ->
    -- | Location hierarchy (empty = no hierarchy)
    M.Map Location [Location] ->
    -- | Geography policy for this database
    GeographyPolicy ->
    -- | Path to load from
    FilePath ->
    IO (Either T.Text (SimpleDatabase, CrossDBLinkingStats))
loadDatabaseWithCrossDBLinking opts otherIndexes synonymDB locationHier policy path = do
    let unitConfig = biUnitConfig opts
    result <- loadDatabaseWithLocationAliases opts path
    case result of
        Left err -> return $ Left err
        Right simpleDb -> do
            -- Read every unit the database declares against the unit table.
            let !verdict = UC.judgeUnits unitConfig (map unitName (M.elems (sdbUnits simpleDb)))
                !unknownUnits = S.fromList (UC.uvUnknown verdict)
            mapM_ (reportProgress Warning . T.unpack . respeltLine) (UC.uvRespelt verdict)
            unless (S.null unknownUnits) $
                reportProgress Warning $
                    printf
                        "%d unknown unit(s): %s – add to the [[units]] CSV file"
                        (S.size unknownUnits)
                        (T.unpack $ T.intercalate ", " $ map (\u -> "\"" <> u <> "\"") $ S.toList unknownUnits)
            case unitRefusals verdict of
                [] -> loadOn simpleDb unknownUnits
                refusals -> return $ Left (T.intercalate "; " refusals)
  where
    {- The table spells it differently, and only one way, so the reading is
    settled. Which side is the misspelling is not for the loader to say: it
    reports the row it read the amount against and lets the reader judge. -}
    respeltLine :: (T.Text, T.Text) -> T.Text
    respeltLine (written, spelling) =
        "unit \"" <> written <> "\" is written \"" <> spelling <> "\" in the unit table; amounts read against that row"

    {- Both refusals say the same thing: the evidence leaves more than one
    reading, and a guess between them is worth whatever separates the
    candidates. Neither ranks them. -}
    unitRefusals :: UC.UnitVerdict -> [T.Text]
    unitRefusals verdict =
        [ "unit \"" <> written <> "\" could be " <> T.intercalate " or " (map quoted candidates)
        | (written, candidates) <- UC.uvAmbiguous verdict
        ]
            <> [ "this database tells apart "
                    <> T.intercalate " and " (map quoted written)
                    <> ", and the unit table has only "
                    <> quoted row
                    <> " for all of them"
               | (row, written) <- UC.uvCollapsed verdict
               ]
            <> [ "correct the spelling in the source, or give the missing unit its own row in the [[units]] CSV file"
               | not (null (UC.uvAmbiguous verdict)) || not (null (UC.uvCollapsed verdict))
               ]

    quoted :: T.Text -> T.Text
    quoted t = "\"" <> t <> "\""

    -- \| The pass over the dependencies, run even when there are none: what
    --    nothing can answer is counted there, and a database configured without a
    --    dependency used to be told it was 100% complete.
    --
    loadOn :: SimpleDatabase -> S.Set T.Text -> IO (Either T.Text (SimpleDatabase, CrossDBLinkingStats))
    loadOn simpleDb unknownUnits = do
        (linkedDb, stats) <-
            fixActivityLinksWithCrossDB
                otherIndexes
                synonymDB
                (biUnitConfig opts)
                locationHier
                policy
                simpleDb
        return $ Right (linkedDb, stats{cdlUnknownUnits = unknownUnits})

{- | Fix activity links using cross-database lookup.

For each unlinked technosphere input (one with no activityLinkId),
search across other loaded databases to find a matching supplier.

Matching criteria:
- Product name must match (exact, synonym, or fuzzy)
- Units must be compatible
- Location scoring with hierarchy fallback

Cross-database links are stored in CrossDBLinkingStats.cdlLinks for use
in chained inventory solving. The exchanges are NOT modified - they
remain "unlinked" from the perspective of the internal matrix, but the
CrossDBLinks provide the information needed to resolve them at solve time.
-}
fixActivityLinksWithCrossDB ::
    -- | Pre-built indexes from other databases
    [IndexedDatabase] ->
    -- | Synonym database
    SynonymDB ->
    -- | Unit configuration
    UC.UnitConfig ->
    -- | Location hierarchy (code → parent codes)
    M.Map Location [Location] ->
    -- | Geography policy for this database
    GeographyPolicy ->
    -- | Database to fix
    SimpleDatabase ->
    IO (SimpleDatabase, CrossDBLinkingStats)
fixActivityLinksWithCrossDB indexedDbs synonymDB unitConfig locationHier policy db = do
    -- Count unlinked exchanges before
    let unlinkedBefore = countUnlinkedExchanges db

    -- If no unlinked exchanges, skip
    if unlinkedBefore == 0
        then do
            reportProgress Info "No unlinked exchanges to resolve via cross-DB linking"
            return (db, mempty{cdlTotalInputs = countTotalTechInputs db})
        else do
            reportProgress Info $
                if null indexedDbs
                    then printf "Cross-database linking: %d inputs to answer, and no dependency to ask" unlinkedBefore
                    else
                        printf
                            "Cross-database linking: %d unlinked exchanges, searching %d database(s)..."
                            unlinkedBefore
                            (length indexedDbs)

            -- Report index stats
            forM_ indexedDbs $ \idb ->
                reportProgress Info $
                    printf
                        "  - %s: %d products indexed"
                        (T.unpack (idbName idb))
                        (M.size (idbByProductName idb))

            -- The same linking a later relink runs, so the two cannot drift apart.
            reportProgress Info "Finding cross-database suppliers..."
            let !stats' = relinkSimpleDatabase indexedDbs synonymDB unitConfig locationHier policy emptyAliasMap db

            -- Report statistics
            reportCrossDBLinkingStats db stats'

            -- Return the original database unchanged, along with the cross-DB links
            -- The links will be stored in the Database.dbCrossDBLinks field later
            return (db, stats')

{- | Inputs that demand a supplier – the exact set the matrix builder tries to
resolve in 'Database.MatrixBuild.techTriple'.

Biosphere flows need no supplier. Reference exchanges sit on the diagonal of
@(I-A)@ and are skipped by the matrix builder, so a treatment process's
'ReferenceInput' is a self-edge, not a supplier demand – counting it would drag
completeness below 100% for a perfectly solvable database. Waste *outputs* are
generated, not demanded; only waste/technosphere *inputs* remain, and the waste
output that names its treatment ('namesATreatment'), which demands that one.

An input of zero demands nothing either. It reaches no matrix: the builders drop
a zero triple ('Database.MatrixBuild.triplesFor' and 'buildBioTriples'), and
'missingActivityWarning' does not warn about one, so counting it as an unmet
demand would report a gap no solve can encounter.

Whether a row should be *linked* is the other question, and 'namesASupplier'
answers it. A disabled input still points at a producer, and the author who
re-enables it expects the link to be there.
-}
isSupplierDemand :: Exchange -> Bool
isSupplierDemand ex = namesAnother ex && exchangeAmount ex /= 0

-- | A line answered by another process, a supplier or a treatment, whatever its amount.
namesAnother :: Exchange -> Bool
namesAnother ex = namesASupplier ex || namesATreatment ex

{- | The database as its demands are counted and listed, those of a whole
process once ('askingOnce'). Without a whole process, the very database given.
-}
demandsOnce :: M.Map UUID.UUID Block -> SimpleDatabase -> SimpleDatabase
demandsOnce blocks db
    | M.null blocks = db
    | otherwise = db{sdbActivities = M.union (askingOnce (`M.lookup` sdbActivities db) blocks) (sdbActivities db)}

-- | The processes of a loaded database, those of a whole process as 'askingOnce' gives them.
processesAskingOnce :: Database -> [((UUID.UUID, UUID.UUID), Activity)]
processesAskingOnce db = [(key, M.findWithDefault act key once) | (key, act) <- zip (V.toList (dbProcessIdTable db)) (V.toList (dbActivities db))]
  where
    once :: ActivityMap
    once = askingOnce (getActivity db <=< (`M.lookup` dbProcessIdLookup db)) (dbBlocks db)

{- | The products of each whole process, the lines asking for a supplier held by
one of them only, with the amounts of the whole: such a line is one demand,
however many products share it. The first product that takes a share holds
them, since the lines of the others may all be 0; those go too, or a supplier
refusing one would be counted again. A product keeps its other lines, so what
consumes it stays supplied.

To count and to list, never to score: the amounts of the whole stand there
beside those of a product.
-}
askingOnce :: ((UUID.UUID, UUID.UUID) -> Maybe Activity) -> M.Map UUID.UUID Block -> ActivityMap
askingOnce processAt = M.foldMapWithKey ofWhole
  where
    ofWhole :: UUID.UUID -> Block -> ActivityMap
    ofWhole activity Block{blWhole = whole} = case break (takesAShare . snd) products of
        (before, (key, holder) : after) ->
            M.insert key (holding (demandsOf whole) holder) (foldMap (\(other, act) -> M.singleton other (keeping (not . namesAnother) act)) (before <> after))
        (_, []) -> M.empty
      where
        products :: [((UUID.UUID, UUID.UUID), Activity)]
        products = [(key, act) | ex <- nonPlainExchanges whole, exchangeIsProductOutput ex, let key = (activity, exchangeFlowId ex), Just act <- [processAt key]]

    -- The share the division applied, whatever share was typed on the whole.
    takesAShare :: Activity -> Bool
    takesAShare = maybe False ((> 0) . dsPercent) . activityReferenceShare

    demandsOf :: Activity -> [Exchange]
    demandsOf = filter isSupplierDemand . nonPlainExchanges

    holding :: [Exchange] -> Activity -> Activity
    holding demands act = act{activityLines = packExchanges (filter (not . isSupplierDemand) (exchanges act) <> demands)}

    keeping :: (Exchange -> Bool) -> Activity -> Activity
    keeping kept act = act{activityLines = packExchanges (filter kept (exchanges act))}

{- | A waste output naming the treatment meant to take it. That treatment
answers it as a supplier answers an input, so one loaded nowhere is a gap like
a missing supplier, and the completeness report names it beside them.
-}
namesATreatment :: Exchange -> Bool
namesATreatment = \case
    WasteExchange{waIsInput = isInput, waSupplierClaim = claim} -> not isInput && claimsAnActivityUUID claim
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False

-- | The name a demand is reported under: its product's, or its waste's.
demandedName :: TechFlowDB -> WasteFlowDB -> Exchange -> Maybe T.Text
demandedName techFlows wasteFlows = \case
    ex@TechnosphereExchange{} -> tfName <$> M.lookup (exchangeFlowId ex) techFlows
    ex@WasteExchange{} -> wfName <$> M.lookup (exchangeFlowId ex) wasteFlows
    BiosphereExchange{} -> Nothing

{- | An input that names a supplier, whatever it asks of it. The linker's
question, where 'isSupplierDemand' is the completeness report's.
-}
namesASupplier :: Exchange -> Bool
namesASupplier ex =
    not (isBiosphereExchange ex)
        && exchangeIsInput ex
        && not (exchangeIsReference ex)

{- | True when a staged input resolves to a producer activity present in the
same database – the @(activityLinkId, flowId)@ branch of
'Database.MatrixBuild.findProducer'.

The process-link branch is deliberately omitted: a 'ProcessId' is an interned
index assigned only when matrices are built, so it never exists on a
'SimpleDatabase' (it is always 'Nothing' here). The loaded-database counterpart
'collectDanglingProductNames' has the real lookup and asks 'answeredHere'
directly, honouring both branches.

A link to a coproduct of a block a parent keeps whole is answered by that
block ('producerKeyOf'): its child cuts the piece under that very key.

An absent @activityLinkId@ (SimaPro inputs awaiting cross-DB linking, or a genuine
orphan) is never an internal producer. A *non-nil* link to an activity absent
from this database – e.g. a partial EcoSpold2 import that references ecoinvent
background activities it doesn't ship – is unresolved too: the matrix builder
silently drops such an exchange, so it must count as unlinked rather than
masquerade as a resolved internal link.
-}
hasInternalProducer :: SimpleDatabase -> Exchange -> Bool
hasInternalProducer db ex =
    case exchangeActivityLinkId ex of
        Nothing -> False
        Just actUUID -> isJust (producerKeyOf (sdbActivities db) (actUUID, exchangeFlowId ex))

{- | Re-resolve the cross-DB links of a 'SimpleDatabase' against the given
dependencies, optionally aliasing supplier names. Unlike
'fixActivityLinksWithCrossDB' this always recomputes – a relink must re-resolve
already-linked exchanges, e.g. to apply a new alias map – and threads @aliases@
into 'lcSupplierAliases', so a staged relink behaves exactly like the loaded one.
-}
relinkSimpleDatabase ::
    [IndexedDatabase] ->
    SynonymDB ->
    UC.UnitConfig ->
    M.Map Location [Location] ->
    GeographyPolicy ->
    AliasMap ->
    SimpleDatabase ->
    CrossDBLinkingStats
relinkSimpleDatabase indexedDbs synonymDB unitConfig locationHier policy aliases =
    findAllCrossDBLinks (linkingContext synonymDB unitConfig locationHier policy){lcIndexedDatabases = indexedDbs, lcSupplierAliases = aliases}

{- | Supplier demands a dependency answers, counted as demands rather than as
links. A link stands for one demand at most, so several links made at one
demand site answer no more than the demands made there ('unansweredBy'), and a
waste output naming no treatment is no demand ('isSupplierDemand'). Counting the links instead
let a database with as many such links as unanswered demands report itself
complete and ready, while the impact routes refused it.

A link carrying no amount is left out for the same reason the solve leaves it
out ('Matrix.accumulateDepDemandsWith' drops a demand of zero): counted, the
link made for an input of zero would answer the demand of a sibling input
asking for the same product at the same consumer.
-}
countAnsweredDemands :: SimpleDatabase -> [CrossDBLink] -> Int
countAnsweredDemands db links =
    sum [length asked - length (unansweredBy id (M.findWithDefault [] site linksAt) (NE.toList asked)) | (site, asked) <- M.toList demands]
  where
    linksAt :: M.Map DemandSite [UUID.UUID]
    linksAt = suppliersBySite (filter ((/= 0) . cdlCoefficient) links)

    demands :: M.Map DemandSite (NE.NonEmpty (Maybe RecordedSupplier))
    demands =
        groupInOrder
            [ (exchangeDemandSite (uncurry ProcessRef key) ex, claimedRecord (exchangeSupplierClaim ex))
            | (key, act) <- M.toList (sdbActivities db)
            , ex <- nonPlainExchanges act
            , isSupplierDemand ex
            , not (hasInternalProducer db ex)
            ]

-- | The suppliers the links of each site go to.
suppliersBySite :: [CrossDBLink] -> M.Map DemandSite [UUID.UUID]
suppliersBySite links = NE.toList <$> groupInOrder [(linkDemandSite l, cdlSupplierActUUID l) | l <- links]

{- | Of the demands made at one site, those left once the links that go from it
to these suppliers have answered. A demand whose supplier was recorded is
answered by a link to that very supplier and by no other: of two electricities
bought at one site, the one left unsupplied is the one whose supplier is lost.
The links left answer as many of the other demands, the first ones read.
-}
unansweredBy :: forall demand. (demand -> Maybe RecordedSupplier) -> [UUID.UUID] -> [demand] -> [demand]
unansweredBy recordedOf suppliers demands = catMaybes unmet <> drop (length left) others
  where
    (recorded, others) = partition (isJust . recordedOf) demands
    (left, unmet) = mapAccumL takeOwn suppliers recorded

    -- The links left once this demand has taken the one to its own supplier, and the demand when there is none.
    takeOwn :: [UUID.UUID] -> demand -> ([UUID.UUID], Maybe demand)
    takeOwn links demand = case break ((== (rsActivity <$> recordedOf demand)) . Just) links of
        (before, _ : after) -> (before <> after, Nothing)
        (_, []) -> (links, Just demand)

-- | Count supplier demands with no resolved internal producer.
countUnlinkedExchanges :: SimpleDatabase -> Int
countUnlinkedExchanges db =
    length
        [ ()
        | act <- M.elems (sdbActivities db)
        , ex <- nonPlainExchanges act
        , isSupplierDemand ex
        , not (hasInternalProducer db ex)
        ]

-- | Count total supplier demands – the completeness denominator.
countTotalTechInputs :: SimpleDatabase -> Int
countTotalTechInputs db =
    length
        [ ()
        | act <- M.elems (sdbActivities db)
        , ex <- nonPlainExchanges act
        , isSupplierDemand ex
        ]

{- | Where a supplier demand is made: the consumer process and the flow it
asks for. A link answers a demand made at the same site, so the link and the
exchange side must both build it here and nowhere else.
-}
data DemandSite
    = DemandSite
        -- | the consumer process
        !ProcessRef
        -- | the flow it asks for
        !UUID.UUID
    deriving (Eq, Ord)

-- | The site a cross-DB link answers.
linkDemandSite :: CrossDBLink -> DemandSite
linkDemandSite l = DemandSite (ProcessRef (cdlConsumerActUUID l) (cdlConsumerProdUUID l)) (cdlConsumerFlowId l)

-- | The site an exchange of the consumer makes its demand at.
exchangeDemandSite :: ProcessRef -> Exchange -> DemandSite
exchangeDemandSite consumer ex = DemandSite consumer (exchangeFlowId ex)

{- | How many cross-DB links resolve each demand site. The engine resolves a
demand by @(activityLinkId, flowId)@, so one activity can consume the same
product flow from several suppliers; counting coverage (rather than testing set
membership) lets the dangling scan drop exactly the covered occurrences and
still name a genuinely unresolved sibling.
-}
crossDBCoveredCounts :: [CrossDBLink] -> M.Map DemandSite Int
crossDBCoveredCounts links =
    M.fromListWith (+) [(linkDemandSite l, 1) | l <- links]

{- | Tally dangling product names from @(demand site, productName)@ pairs,
dropping per site as many occurrences as 'crossDBCoveredCounts' already
covers. Inputs sharing a site share a product name, so the surplus over the
covered count is the real gap.
-}
tallyDangling ::
    M.Map DemandSite Int ->
    [(DemandSite, T.Text)] ->
    M.Map T.Text Int
tallyDangling covered inputs =
    M.fromListWith
        (+)
        [ (name, surplus)
        | (site, (name, n)) <- M.toList bySite
        , let surplus = n - M.findWithDefault 0 site covered
        , surplus > 0
        ]
  where
    bySite =
        M.fromListWith
            (\(nm, a) (_, b) -> (nm, a + b))
            [(site, (name, 1 :: Int)) | (site, name) <- inputs]

{- | Product names of a *loaded* database's dangling internal links: non-nil
@activityLinkId@ inputs that 'findProducer' cannot resolve against the
database's own process lookup (the matrix builder silently drops them) *and*
that no cross-DB link supplies. The loaded-path counterpart that names the
supplier gaps a partial EcoSpold2 import leaves behind – distinct from nil-link
inputs, the cross-DB candidates already tracked in the linking stats.

Sharing 'answeredHere' with the gap report keeps this honest with the matrix: an input the matrix
routes is not dangling, however its activity link looks. Subtracting per-site cross-DB
coverage ('crossDBCoveredCounts') keeps it honest the other way: once the
matching background is loaded, a UUID- or attribute-resolved input is supplied,
not missing. A supplier that was recorded is no name to look for either:
'lostDemands' says it is gone.
-}
collectDanglingProductNames :: Database -> M.Map T.Text Int
collectDanglingProductNames db =
    tallyDangling
        (crossDBCoveredCounts (dbCrossDBLinks db))
        [ (exchangeDemandSite (uncurry ProcessRef key) ex, name)
        | (key, act) <- processesAskingOnce db
        , ex <- nonPlainExchanges act
        , isSupplierDemand ex
        , not (answeredHere db ex)
        , claimsAnActivityUUID (exchangeSupplierClaim ex)
        , isNothing (claimedRecord (exchangeSupplierClaim ex))
        , Just name <- [demandedName (dbTechFlows db) (dbWasteFlows db) ex]
        ]

{- | The lines of a loaded database that one row of the missing-supplier table
counts: the demands for this product, naming this supplier activity (or none),
that nothing answers. They are read from what the table is built from, so a
row's lines are its own. A line whose supplier is recorded is none of them: it
is corrected where it was recorded. A line naming its supplier by identity is
answered when a cross-DB link at its site goes to that very activity. A line
naming it otherwise is unsupplied when the linker recorded a refusal for its
request and the cross-DB links do not cover its site entirely. A line of a
whole process is given once, as the whole states it, under one of its
products. shortcut: a request carries no unit and a link names no line, so
where one line of a request was linked and another refused at the same site,
both are returned; the edit then judges each against the supplier chosen.
-}
unsuppliedDemands :: Database -> T.Text -> Maybe T.Text -> [(ProcessRef, Exchange)]
unsuppliedDemands db wanted named =
    [ (ProcessRef act prod, ex)
    | (site@(DemandSite (ProcessRef act prod) _), ex) <- demands
    , unsupplied site ex
    ]
  where
    demands :: [(DemandSite, Exchange)]
    demands =
        [ (exchangeDemandSite (uncurry ProcessRef key) ex, ex)
        | (key, act) <- processesAskingOnce db
        , ex <- nonPlainExchanges act
        , isSupplierDemand ex
        , not (answeredHere db ex)
        , demandedName (dbTechFlows db) (dbWasteFlows db) ex == Just wanted
        , claimedName (exchangeSupplierClaim ex) == named
        , isNothing (claimedRecord (exchangeSupplierClaim ex))
        ]
    unsupplied :: DemandSite -> Exchange -> Bool
    unsupplied site ex = case claimedId (exchangeSupplierClaim ex) of
        Just activity -> activity `notElem` M.findWithDefault [] site linkedTo
        Nothing ->
            M.member (supplierRequest wanted (exchangeSupplierClaim ex) (exchangeStatedLocation ex)) (cdlUnresolvedRequests (dbLinkingStats db))
                && M.findWithDefault 0 site (crossDBCoveredCounts (dbCrossDBLinks db)) < M.findWithDefault 0 site demandsAt
    -- The supplier activities the cross-DB links of each site go to.
    linkedTo :: M.Map DemandSite [UUID.UUID]
    linkedTo = M.fromListWith (<>) [(linkDemandSite l, [cdlSupplierActUUID l]) | l <- dbCrossDBLinks db]
    demandsAt :: M.Map DemandSite Int
    demandsAt = M.fromListWith (+) [(site, 1) | (site, _) <- demands]

{- | Staged-path counterpart of 'collectDanglingProductNames' on a
'SimpleDatabase' plus its just-computed links. A 'SimpleDatabase' has no process
lookup yet, so internal resolution is checked with 'hasInternalProducer' and
coverage against the supplied links rather than 'dbCrossDBLinks'.
-}
collectStagedDanglingProductNames :: SimpleDatabase -> [CrossDBLink] -> M.Map T.Text Int
collectStagedDanglingProductNames db links =
    tallyDangling
        (crossDBCoveredCounts links)
        [ (exchangeDemandSite (uncurry ProcessRef key) ex, name)
        | (key, act) <- M.toList (sdbActivities db)
        , ex <- nonPlainExchanges act
        , isSupplierDemand ex
        , not (hasInternalProducer db ex)
        , claimsAnActivityUUID (exchangeSupplierClaim ex)
        , isNothing (claimedRecord (exchangeSupplierClaim ex))
        , Just name <- [demandedName (sdbTechFlows db) (sdbWasteFlows db) ex]
        ]

-- ---------------------------------------------------------------------------
-- Supplier-gap report
-- ---------------------------------------------------------------------------

{- | Why one supplier demand is left unsupplied after internal resolution and
cross-DB linking.
-}
data GapReason
    = {- | Nil-link input the attribute matcher could not place, with every
      reason its request was refused for ('Types.reasonsOf'). The reasons
      alone, not the counts beside them: those counts are per request, and an
      entry also splits by unit, so a count carried here would credit one unit
      with demands raised in another.
      -}
      GapBlocked !(NE.NonEmpty BlockerReason)
    | {- | Non-nil source identity no dependency ships, and no attribute match
      rescued it – a partial import referencing activities it doesn't carry.
      -}
      GapDanglingIdentity
    | {- | Waste input (treatment side): never a cross-DB demand, so an
      internally unlinked one is a genuine gap.
      -}
      GapWasteInput
    | {- | A supplier that was recorded, in this database or the one named, and
      that no database holds any more.
      -}
      GapLostSupplier !SupplierHome
    deriving (Show, Eq)

-- | One consumer edge left unsupplied – the unit of the supplier-gap report.
data GapEdge = GapEdge
    { gapFlowName :: !T.Text
    , gapSupplierActivity :: !(Maybe T.Text)
    -- ^ The supplier activity the demand named, when it named one by name
    , gapRecorded :: !(Maybe RecordedSupplier)
    -- ^ The supplier recorded for the demand, when it was
    , gapLocation :: !T.Text
    -- ^ Effective requested location ("" when the demand names none)
    , gapUnit :: !T.Text
    , gapAmount :: !Double
    , gapConsumerAct :: !UUID.UUID
    , gapConsumerProd :: !UUID.UUID
    , gapReason :: !GapReason
    }
    deriving (Show, Eq)

-- | One consuming process of a gap entry, with how many of its edges hit it.
data GapConsumer = GapConsumer
    { gcProcessId :: !T.Text
    -- ^ What names it to the engine: a whole process by the identifier of its activity alone
    , gcActivityName :: !T.Text
    , gcProductName :: !T.Text
    , gcLocation :: !T.Text
    , gcEdges :: !Int
    }
    deriving (Show, Eq)

-- | Aggregate over one 'GapKey' of the gap report.
data GapEntry = GapEntry
    { geFlowName :: !T.Text
    , geSupplierActivity :: !(Maybe T.Text)
    , geLocation :: !T.Text
    , geUnit :: !T.Text
    , geReason :: !GapReason
    , geEdges :: !Int
    , geConsumers :: !Int
    , geDemandSum :: !Double
    , geTopConsumers :: ![GapConsumer]
    }
    deriving (Show, Eq)

-- | Supplier-gap report: header arithmetic plus the aggregated gap entries.
data GapReport = GapReport
    { grDbName :: !T.Text
    , grTotalInputs :: !Int
    , grInternalLinks :: !Int
    , grCrossDBLinks :: !Int
    , grUnresolvedEdges :: !Int
    , grUnresolvedProducts :: !Int
    , grCompleteness :: !Double
    , grGaps :: ![GapEntry]
    }
    deriving (Show, Eq)

{- | Shared gap-edge scan: every supplier demand with no internal producer,
minus per-site cross-DB coverage ('unansweredBy'). The accounting mirrors
'tallyDangling' (count-based: a partially covered site drops its covered
occurrences in scan order), so edge counts stay consistent with the dangling
scans.
-}
gapEdgesWith ::
    (Exchange -> Bool) ->
    SimpleDatabase ->
    [CrossDBLink] ->
    CrossDBLinkingStats ->
    [GapEdge]
gapEdgesWith hasProducer db links stats =
    concat [unansweredBy gapRecorded (M.findWithDefault [] site suppliersAt) edges | (site, edges) <- M.toList bySite]
  where
    suppliersAt :: M.Map DemandSite [UUID.UUID]
    suppliersAt = suppliersBySite links

    bySite :: M.Map DemandSite [GapEdge]
    bySite =
        NE.toList
            <$> groupInOrder
                [ (exchangeDemandSite consumer ex, edge)
                | (key, act) <- M.toList (sdbActivities db)
                , let consumer = uncurry ProcessRef key
                , ex <- nonPlainExchanges act
                , isSupplierDemand ex
                , not (hasProducer ex)
                , Just edge <- [mkGapEdge db stats consumer ex]
                ]

{- | Describe one unsupplied demand. Biosphere exchanges are never demands
('isSupplierDemand'), hence 'Nothing'. A missing flow entry doesn't hide the
edge: the flow UUID stands in for the name so the report stays countable.
-}
mkGapEdge ::
    SimpleDatabase ->
    CrossDBLinkingStats ->
    ProcessRef ->
    Exchange ->
    Maybe GapEdge
mkGapEdge db stats consumer ex = case ex of
    TechnosphereExchange{} -> Just (demandEdge (flowNameOr tfName (sdbTechFlows db)))
    -- A waste naming its treatment, sent as an input or an output, is a demand on it ('findExchangeCrossDBLink').
    WasteExchange{waSupplierClaim = claim}
        | claimsAnActivityUUID claim -> Just (demandEdge (flowNameOr wfName (sdbWasteFlows db)))
        | otherwise -> Just (edge (flowNameOr wfName (sdbWasteFlows db)) GapWasteInput)
    BiosphereExchange{} -> Nothing
  where
    -- An input naming its supplier by identity has a refusal on record only
    -- where a mapping row spoke for it: that refusal is the reason. Otherwise
    -- the identity simply answers nowhere.
    demandEdge name =
        edge name $ case recordedReasons (supplierRequest name (exchangeSupplierClaim ex) (exchangeStatedLocation ex)) of
            Just reasons -> GapBlocked reasons
            Nothing
                | Just supplier <- claimedRecord (exchangeSupplierClaim ex) -> GapLostSupplier (rsDatabase supplier)
                | claimsAnActivityUUID (exchangeSupplierClaim ex) -> GapDanglingIdentity
                | otherwise -> GapBlocked (NE.singleton (blockerReason NoNameMatch))
    -- A name the linker never recorded a refusal for is a name it matched
    -- nowhere, which is what 'NoNameMatch' says.
    recordedReasons :: SupplierRequest -> Maybe (NE.NonEmpty BlockerReason)
    recordedReasons request =
        NE.nonEmpty . map fst . reasonsOf . reasonCounts =<< M.lookup request (cdlUnresolvedRequests stats)
    flowNameOr nameOf flows =
        maybe (UUID.toText (exchangeFlowId ex)) nameOf (M.lookup (exchangeFlowId ex) flows)
    edge name reason =
        GapEdge
            { gapFlowName = name
            , gapSupplierActivity = claimedName (exchangeSupplierClaim ex)
            , gapRecorded = claimedRecord (exchangeSupplierClaim ex)
            , gapLocation =
                let loc = exchangeLocation ex
                 in if T.null loc then extractBracketedLocation name else loc
            , gapUnit = getUnitNameForExchange (sdbUnits db) ex
            , gapAmount = exchangeAmount ex
            , gapConsumerAct = prActivity consumer
            , gapConsumerProd = prProduct consumer
            , gapReason = reason
            }

-- | Consumers shown per gap entry – the tail is countable via 'geConsumers'.
topConsumerCap :: Int
topConsumerCap = 20

-- | What tells one gap entry from another: the product asked for, the supplier named or recorded and the unit, so a sum never mixes units.
data GapKey = GapKey
    { gkFlowName :: !T.Text
    , gkSupplierActivity :: !(Maybe T.Text)
    , gkRecorded :: !(Maybe RecordedSupplier)
    , gkLocation :: !T.Text
    , gkUnit :: !T.Text
    }
    deriving (Eq, Ord)

{- | Group gap edges by what they ask for ('GapKey'), sorted by edge count
descending. Within a group the reason with the richest diagnostic wins
('GapLostSupplier' over 'GapBlocked' over 'GapDanglingIdentity' over
'GapWasteInput'). Consumer processes are named from the database, most-demanding first, and the product of
a whole process by the whole.
-}
gapEntries :: M.Map UUID.UUID Block -> SimpleDatabase -> [GapEdge] -> [GapEntry]
gapEntries blocks db edges =
    sortOn (Down . geEdges) (map entry (M.toList byKey))
  where
    byKey = NE.toList <$> groupInOrder [(keyOf e, e) | e <- edges]
    keyOf :: GapEdge -> GapKey
    keyOf e = GapKey{gkFlowName = gapFlowName e, gkSupplierActivity = gapSupplierActivity e, gkRecorded = gapRecorded e, gkLocation = gapLocation e, gkUnit = gapUnit e}
    reasonRank r = case r of
        GapLostSupplier _ -> 0 :: Int
        GapBlocked _ -> 1
        GapDanglingIdentity -> 2
        GapWasteInput -> 3
    strongerReason a b = if reasonRank a <= reasonRank b then a else b
    entry :: (GapKey, [GapEdge]) -> GapEntry
    entry (key, es) =
        let consumers =
                M.fromListWith (+) [(ProcessRef (gapConsumerAct e) (gapConsumerProd e), 1 :: Int) | e <- es]
         in GapEntry
                { geFlowName = gkFlowName key
                , geSupplierActivity = gkSupplierActivity key
                , geLocation = gkLocation key
                , geUnit = gkUnit key
                , geReason = foldr (strongerReason . gapReason) GapWasteInput es
                , geEdges = length es
                , geConsumers = M.size consumers
                , geDemandSum = sum (map gapAmount es)
                , geTopConsumers =
                    [ consumerOf consumer n
                    | (consumer, n) <- take topConsumerCap (sortOn (Down . snd) (M.toList consumers))
                    ]
                }
    consumerOf :: ProcessRef -> Int -> GapConsumer
    consumerOf consumer@(ProcessRef a p) n =
        GapConsumer
            { gcProcessId = maybe (processRefText consumer) (const (UUID.toText a)) whole
            , gcActivityName = maybe (UUID.toText a) activityName named
            , gcProductName = T.intercalate ", " (map productNamed (maybe [p] productsOf whole))
            , gcLocation = maybe "" activityLocation named
            , gcEdges = n
            }
      where
        whole, named :: Maybe Activity
        whole = blWhole <$> M.lookup a blocks
        named = whole <|> M.lookup (a, p) (sdbActivities db)
    productsOf :: Activity -> [UUID.UUID]
    productsOf act = [exchangeFlowId ex | ex <- nonPlainExchanges act, exchangeIsProductOutput ex]
    productNamed :: UUID.UUID -> T.Text
    productNamed p = maybe (UUID.toText p) tfName (M.lookup p (sdbTechFlows db))

{- | Assemble the report. Header counts reuse the setup-page predicates
('countTotalTechInputs' / 'countUnlinkedExchanges'), and 'grUnresolvedEdges' is
the per-site count the setup page now reads too ('countAnsweredDemands'), so
the two agree. 'grCrossDBLinks' stays a count of links: this report is about
the edges themselves.
-}
buildGapReport :: T.Text -> SimpleDatabase -> Int -> [GapEntry] -> GapReport
buildGapReport dbName db nLinks entries =
    let total = countTotalTechInputs db
        unlinked = countUnlinkedExchanges db
        unresolved = sum (map geEdges entries)
     in GapReport
            { grDbName = dbName
            , grTotalInputs = total
            , grInternalLinks = max 0 (total - unlinked)
            , grCrossDBLinks = nLinks
            , grUnresolvedEdges = unresolved
            , grUnresolvedProducts = length entries
            , grCompleteness =
                if total > 0
                    then 100 * fromIntegral (total - unresolved) / fromIntegral total
                    else 100
            , grGaps = entries
            }

-- | Unsupplied edges of a loaded database ('findProducer' honours process links).
gapEdgesForLoaded :: Database -> [GapEdge]
gapEdgesForLoaded db = loadedEdges db (toSimpleDatabase db)

-- | The same, for some processes only: an edge is one process's, so the scan of those alone finds theirs.
gapEdgesOfProcesses :: Database -> [ProcessId] -> [GapEdge]
gapEdgesOfProcesses db pids = loadedEdges db (simpleDatabaseOf db pids)

-- | Supplier-gap report of a loaded database.
gapReportForLoaded :: T.Text -> Database -> GapReport
gapReportForLoaded dbName db =
    let sdb = demandsOnce (dbBlocks db) (toSimpleDatabase db)
     in buildGapReport dbName sdb (length (dbCrossDBLinks db)) (gapEntries (dbBlocks db) sdb (loadedEdges db sdb))

-- | The scan both of the above run, on the simple view the caller already holds.
loadedEdges :: Database -> SimpleDatabase -> [GapEdge]
loadedEdges db sdb =
    gapEdgesWith (answeredHere db) sdb (dbCrossDBLinks db) (dbLinkingStats db)

-- | The demands of a loaded database whose supplier was recorded and that no database holds any more, a whole process asking once.
lostDemands :: Database -> [GapEdge]
lostDemands db =
    lostAmong (answeredHere db) (demandsOnce (dbBlocks db) (toSimpleDatabase db)) (dbCrossDBLinks db) (dbLinkingStats db)

-- | The same of a database in preparation, against its just-computed links and stats.
lostDemandsInPreparation :: M.Map UUID.UUID Block -> SimpleDatabase -> CrossDBLinkingStats -> [GapEdge]
lostDemandsInPreparation blocks staged stats =
    let sdb = demandsOnce blocks staged
     in lostAmong (hasInternalProducer sdb) sdb (cdlLinks stats) stats

lostAmong :: (Exchange -> Bool) -> SimpleDatabase -> [CrossDBLink] -> CrossDBLinkingStats -> [GapEdge]
lostAmong hasProducer db links stats =
    [edge | edge@GapEdge{gapReason = GapLostSupplier _} <- gapEdgesWith notRecordedOrHeld db links stats]
  where
    notRecordedOrHeld :: Exchange -> Bool
    notRecordedOrHeld ex = isNothing (claimedRecord (exchangeSupplierClaim ex)) || hasProducer ex

{- | Whether a loaded database answers an input itself: the matrix routes it, or
it buys a coproduct of a block kept whole ('producerKeyOf' on the loaded
tables, since a simple view may hold some processes only).
-}
answeredHere :: Database -> Exchange -> Bool
answeredHere db ex =
    isJust (findProducer (dbProcessIdLookup db) ex) || isJust (wholeBlockSupplier activityAt (dbProcessIdLookup db) ex)
  where
    activityAt pid = dbActivities db V.! fromIntegral pid

-- | How a gap's reason is spelled on the wire, by every surface that names one.
gapReasons :: GapReason -> NE.NonEmpty BlockerReason
gapReasons gr = case gr of
    GapBlocked reasons -> reasons
    GapDanglingIdentity -> NE.singleton (BlockerReason "dangling_source_identity" Nothing)
    GapWasteInput -> NE.singleton (BlockerReason "unlinked_waste_input" Nothing)
    GapLostSupplier home -> NE.singleton (BlockerReason "supplier_lost" (foundIn home))
  where
    foundIn :: SupplierHome -> Maybe T.Text
    foundIn = \case
        Here -> Nothing
        In (DatabaseName database) -> Just database

{- | Staged-path counterpart of 'gapReportForLoaded', against the staged
database's just-computed links and stats, and its whole processes.
-}
gapReportInPreparation :: T.Text -> M.Map UUID.UUID Block -> SimpleDatabase -> CrossDBLinkingStats -> GapReport
gapReportInPreparation dbName blocks staged stats =
    let sdb = demandsOnce blocks staged
     in buildGapReport dbName sdb (crossDBLinksCount stats) (gapEntries blocks sdb (gapEdgesWith (hasInternalProducer sdb) sdb (cdlLinks stats) stats))

{- | Per-run linking environment: the cross-DB context, the consumer database's
own activity-key set (for the internal-resolution gate), and its flow tables.
Bundled so the per-activity / per-exchange matchers keep short signatures.

@lsOwnProcesses@ lets the per-exchange matcher tell a non-nil link that resolves
*internally* (the matrix builder handles it) from a dangling one that needs a
cross-DB supplier – so we never emit a redundant cross-DB link for an input
already satisfied in place.
-}
data LinkScan = LinkScan
    { lsCtx :: !LinkingContext
    , lsConvention :: !ReferenceConvention
    , lsOwnProcesses :: !ActivityMap
    , lsTechFlows :: !TechFlowDB
    , lsWasteFlows :: !WasteFlowDB
    , lsUnits :: !UnitDB
    }

{- | Find all cross-database links without modifying activities
Returns statistics including the CrossDBLinks for chained solving, and the
inputs asking a supplier ('cdlTotalInputs', as 'countTotalTechInputs' counts
them), found on the same walk over the lines.

Every product of a whole process is scored, so each has its own links; what
they ask and what they are refused is counted once ('askingOnce').
-}
findLinksOf :: M.Map UUID.UUID Block -> LinkingContext -> SimpleDatabase -> CrossDBLinkingStats
findLinksOf blocks ctx db =
    let activities = sdbActivities db
        !scan = LinkScan ctx (sdbReferenceConvention db) activities (sdbTechFlows db) (sdbWasteFlows db) (sdbUnits db)
        found = M.mapWithKey (findActivityCrossDBLinks scan . uncurry ProcessRef)
        counted = found (askingOnce (`M.lookup` activities) blocks)
     in mconcat (M.elems (M.unionWith (\once each -> once{cdlLinks = cdlLinks each}) counted (found activities)))

-- | 'findLinksOf' in a database holding no whole process.
findAllCrossDBLinks :: LinkingContext -> SimpleDatabase -> CrossDBLinkingStats
findAllCrossDBLinks = findLinksOf M.empty

-- | Find cross-database links for one activity's exchanges
findActivityCrossDBLinks ::
    LinkScan ->
    -- | The consumer: the activity whose exchanges are read
    ProcessRef ->
    Activity ->
    CrossDBLinkingStats
findActivityCrossDBLinks scan consumer act =
    (mconcat [findExchangeCrossDBLink scan consumer (atPosition line) (atLine line) | line <- kept])
        { cdlTotalInputs = length (filter (isSupplierDemand . atLine) kept)
        }
  where
    -- A plain line is an elementary flow, which no supplier answers: only the others are read.
    kept :: [AtPosition Exchange]
    kept = nonPlainExchangesAt act

{- | Find cross-database link for a single exchange.

Technosphere inputs that need a supplier (nil-link, or a non-nil
'activityLinkId' to an activity this database does not ship) resolve via a
cascade:

1. __Exact source identity__ – @(activityLinkId, flowId)@ matched verbatim in a
   dependency ('findSupplierByActivityProduct'). The same-release case; the
   dataset author's own disambiguation, no guessing. Nil-link inputs skip this
   tier (they carry no identity).
2. __Attribute matching__ – name / location / unit scoring
   ('findSupplierInIndexedDBs'), the matcher every other cross-link uses. It
   narrows on the supplier activity the source named, where it named one apart
   from the product, before falling back to the product name alone.
   When a *non-nil* input falls through to here its source activity was absent
   from every dependency, so the match is a likely cross-version stitch,
   recorded in 'cdlAttributeFallbacks' for the consumer to verify.

A link whose target resolves in the internal matrix would be double-counted by
a cross-DB link too, so 'resolvesInternally' gates it out – mirroring
'Database.MatrixBuild.findProducer': a populated process link, or a non-nil
@activityLinkId@ whose @(linkId, flowId)@ key is one of this database's own
('lsOwnProcesses', through 'producerKeyOf'). A waste input that names its
treatment, as EcoSpold 2 writes the waste it sends, is such an input too.
Waste outputs take the same gate, then a strict matcher chosen by
their link – 'findWasteTreatmentByActivity' when they name a treatment,
'findWasteTreatmentAcrossDatabases' when they name none – with no synonym and
no widening in either.
-}
findExchangeCrossDBLink ::
    LinkScan ->
    ProcessRef ->
    -- | The exchange's position among its activity's
    Int ->
    Exchange ->
    CrossDBLinkingStats
findExchangeCrossDBLink scan@LinkScan{lsTechFlows = techFlowDb} consumer position ex@TechnosphereExchange{techFlowId = fid} =
    maybe mempty (findDemandCrossDBLink scan consumer position ex) (M.lookup fid techFlowDb)
-- An EcoSpold 2 file sends its waste to treatment as an input of a negative
-- amount naming the treatment, which is a demand like any input: a cut-off
-- marker names none and is left alone.
findExchangeCrossDBLink scan@LinkScan{lsWasteFlows = wasteFlowDb} consumer position ex@WasteExchange{waIsInput = True, waFlowId = fid, waSupplierClaim = claim}
    | claimsAnActivityUUID claim = maybe mempty (findDemandCrossDBLink scan consumer position ex . asTechnosphereFlow) (M.lookup fid wasteFlowDb)
    | otherwise = mempty
  where
    asTechnosphereFlow WasteFlow{..} = TechnosphereFlow{tfId = wfId, tfName = wfName, tfUnitId = wfUnitId, tfSynonyms = wfSynonyms, tfCAS = wfCAS, tfSubstanceId = wfSubstanceId}
findExchangeCrossDBLink _ _ _ BiosphereExchange{} = mempty
-- Cross-DB linking for waste OUTPUTS the internal matrix does not route:
-- strict match only. No synonym, no fuzzy name match, no location widening.
-- Multi-DB matches stay orphan as 'cdlWasteAmbiguous'. Which matcher applies
-- follows the link: an output that names its treatment is matched on that
-- identity, one that names none on the flow itself. Neither falls back on the
-- other – substituting a treatment found by name for the one the author named
-- would link the waste to an activity nobody asked for.
findExchangeCrossDBLink LinkScan{lsCtx = ctx, lsOwnProcesses = ownProcesses, lsWasteFlows = wasteFlowDb, lsUnits = unitDb} consumer position ex@WasteExchange{waIsInput = False, waFlowId = fid, waAmount = amt, waActivityLinkId = lid, waSupplierClaim = claim, waLocation = waLoc}
    | resolvesInternally = mempty
    | otherwise = case claim of
        ClaimRecorded supplier -> either (maybe mempty amongSeveral) (uncurry sentTo) (findRecordedSupplier ctx supplier fid)
        ClaimById treatment -> answeredBy (findWasteTreatmentByActivity ctx treatment fid)
        ClaimByProduct -> answeredBy byFlow
        ClaimByName _ -> answeredBy byFlow
        ClaimByNameAlone _ -> answeredBy byFlow
        ClaimByDatasetNumber _ -> answeredBy byFlow
  where
    -- Same gate as the technosphere arm: a link the matrix already routes in
    -- place would be counted twice if a cross-DB link were emitted for it too.
    resolvesInternally = maybe False (\supplier -> isJust (producerKeyOf ownProcesses (supplier, fid))) lid
    flowName = maybe "" wfName (M.lookup fid wasteFlowDb)

    byFlow :: WasteTreatmentMatch
    byFlow = findWasteTreatmentAcrossDatabases ctx fid flowName

    answeredBy :: WasteTreatmentMatch -> CrossDBLinkingStats
    answeredBy = \case
        WasteMatched entry dbN -> sentTo entry dbN
        WasteAmbiguous _ -> mempty{cdlWasteAmbiguous = 1}
        WasteNoMatch -> mempty{cdlCutoffWasteCount = 1}

    sentTo :: SupplierEntry -> T.Text -> CrossDBLinkingStats
    sentTo entry dbN = case lineInLinkUnit (lcUnitConfig ctx) unitDb ex (seUnit entry) of
        Just perLine ->
            let
                -- The dep-demand solve drives the matched treatment in
                -- its OWN reference convention: an EcoSpold2 treatment
                -- has a negative-output reference ('seRefSign' = -1),
                -- an ILCD one a positive 'ReferenceInput' (+1). The
                -- consumer's waste-output amount is positive, so we
                -- carry the treatment's sign into the coefficient –
                -- without it a negative-reference background treatment
                -- scores the treated waste's burden with a flipped sign.
                !crossLink =
                    CrossDBLink
                        { cdlConsumerActUUID = prActivity consumer
                        , cdlConsumerProdUUID = prProduct consumer
                        , cdlConsumerFlowId = fid
                        , cdlSupplierActUUID = seActivityUUID entry
                        , cdlSupplierProdUUID = seProductUUID entry
                        , cdlCoefficient = amt * perLine * signFactor (seRefSign entry)
                        , cdlExchangeUnit = seUnit entry
                        , cdlFlowName = seProductName entry
                        , cdlLocation = seLocation entry
                        , cdlSourceDatabase = dbN
                        , cdlTiedAlternatives = []
                        , cdlAnswers = Just AnsweredExchange{aePosition = position, aeFactor = perLine * signFactor (seRefSign entry)}
                        }
             in
                mempty{cdlLinks = [crossLink], cdlWasteExactLinks = 1}
        -- A treatment measured in another kind of unit than the line treats none of it.
        Nothing -> (refusedFor UnitIncompatible{uiQueryUnit = writtenUnitName unitDb ex, uiSupplierUnit = seUnit entry}){cdlCutoffWasteCount = 1}

    amongSeveral :: LinkBlocker -> CrossDBLinkingStats
    amongSeveral blocker = (refusedFor blocker){cdlWasteAmbiguous = 1}

    refusedFor :: LinkBlocker -> CrossDBLinkingStats
    refusedFor blocker = mempty{cdlUnresolvedRequests = M.singleton (supplierRequest flowName claim waLoc) (UnresolvedProduct (M.singleton blocker 1))}

-- | The supplier of a line that asks for one, read as the flow @flow@.
findDemandCrossDBLink :: LinkScan -> ProcessRef -> Int -> Exchange -> TechnosphereFlow -> CrossDBLinkingStats
findDemandCrossDBLink LinkScan{lsCtx = ctx, lsConvention = convention, lsOwnProcesses = ownProcesses, lsUnits = unitDb} consumer position ex techFlow
    | namesASupplier ex && not resolvesInternally = resolveTechInput techFlow
    | otherwise = mempty
  where
    fid = exchangeFlowId ex
    written = exchangeAmount ex
    linkId = exchangeActivityLinkId ex
    claim = exchangeSupplierClaim ex
    statedLoc = exchangeStatedLocation ex
    loc :: T.Text
    loc = locationCode statedLoc

    resolvesInternally = maybe False (\supplier -> isJust (producerKeyOf ownProcesses (supplier, fid))) linkId
    mkTechLink supAct supProd supName supLoc srcDb tied factor (coefficient, exchangeUnit) =
        CrossDBLink
            { cdlConsumerActUUID = prActivity consumer
            , cdlConsumerProdUUID = prProduct consumer
            , cdlConsumerFlowId = fid
            , cdlSupplierActUUID = supAct
            , cdlSupplierProdUUID = supProd
            , cdlCoefficient = coefficient
            , cdlExchangeUnit = exchangeUnit
            , cdlFlowName = supName
            , cdlLocation = supLoc
            , cdlSourceDatabase = srcDb
            , cdlTiedAlternatives = tied
            , cdlAnswers = Just AnsweredExchange{aePosition = position, aeFactor = factor}
            }
    -- What one unit of the line holds in the flow's unit, Nothing for a unit
    -- that measures something else: refused once a supplier answers the line.
    perLineIn :: T.Text -> Maybe Double
    perLineIn = lineInLinkUnit (lcUnitConfig ctx) unitDb ex
    {- The same, read in the supplier's direction. A database whose treatments
    are positive writes the waste it sends one as a demand of +x; reaching a
    treatment whose reference is -1, that demand carries the treatment's sign,
    as a waste output does, or it would run the treatment backwards. A database
    whose treatments are negative writes a waste line against a reference of -1,
    so reaching a treatment whose reference is +1 the line turns. -}
    signedPerLine :: ReferenceSign -> T.Text -> Maybe Double
    signedPerLine refSign = fmap (* lineSign) . perLineIn
      where
        lineSign = case convention of
            SignedReferences | isWasteExchange ex -> negate (signFactor refSign)
            SignedReferences -> readingSign convention refSign
            PositiveReferences -> readingSign convention refSign
    unitRefused :: TechnosphereFlow -> T.Text -> CrossDBLinkingStats
    unitRefused flow flowUnitName = unresolvedStats flow UnitIncompatible{uiQueryUnit = writtenUnitName unitDb ex, uiSupplierUnit = flowUnitName}
    resolveTechInput :: TechnosphereFlow -> CrossDBLinkingStats
    resolveTechInput flow =
        case claim of
            ClaimRecorded supplier -> either (maybe mempty (refusedFor flow)) (uncurry (linkTo flow [])) (findRecordedSupplier ctx supplier fid)
            ClaimById activity
                -- A mapping row on this very process speaks first, even where a dependency still ships it.
                | not (designatesProcess ctx (ProcessRef activity fid))
                , (entry, srcDb) : rest <- findSupplierByActivityProduct (lcIndexedDatabases ctx) (ProcessRef activity fid) ->
                    linkTo flow (sort (map snd rest)) entry srcDb
                | otherwise -> attributeMatch flow (unitOf flow)
            ClaimByProduct -> attributeMatch flow (unitOf flow)
            ClaimByName _ -> attributeMatch flow (unitOf flow)
            ClaimByNameAlone _ -> attributeMatch flow (unitOf flow)
            ClaimByDatasetNumber _ -> attributeMatch flow (unitOf flow)
    unitOf :: TechnosphereFlow -> T.Text
    unitOf flow = maybe "" unitName (M.lookup (tfUnitId flow) unitDb)
    -- The supplier the line names by its identifier, with the other databases that hold it as well.
    linkTo :: TechnosphereFlow -> [T.Text] -> SupplierEntry -> T.Text -> CrossDBLinkingStats
    linkTo flow tied entry srcDb = case signedPerLine (seRefSign entry) (unitOf flow) of
        Nothing -> unitRefused flow (unitOf flow)
        Just perLine ->
            let !crossLink =
                    mkTechLink
                        (seActivityUUID entry)
                        (seProductUUID entry)
                        (seProductName entry)
                        (seLocation entry)
                        srcDb
                        tied
                        perLine
                        (written * perLine, unitOf flow)
             in mempty{cdlLinks = [crossLink]}
    -- An input of zero that finds no supplier leaves no demand unmet ('isSupplierDemand').
    refusedFor :: TechnosphereFlow -> LinkBlocker -> CrossDBLinkingStats
    refusedFor flow blocker
        | isSupplierDemand ex = unresolvedStats flow blocker
        | otherwise = mempty
    supplierQuery :: TechnosphereFlow -> T.Text -> SupplierQuery
    supplierQuery flow flowUnitName =
        SupplierQuery
            { sqProductName = tfName flow
            , sqSupplierActivity = case claim of
                ClaimByName activity -> Just (NamedWithProduct activity)
                ClaimByNameAlone activity -> Just (NamedAlone activity)
                ClaimById _ -> Nothing
                ClaimRecorded _ -> Nothing
                ClaimByProduct -> Nothing
                -- An EcoSpold 1 line names a dataset, that is an activity, which
                -- carries its product's name only in a database read from that format.
                ClaimByDatasetNumber _ -> Just (NamedAlone (tfName flow))
            , sqLocation = loc
            , sqUnit = flowUnitName
            , sqClaimedProcess = case claim of
                ClaimById actUUID -> Just (ProcessRef actUUID fid)
                ClaimRecorded _ -> Nothing
                ClaimByProduct -> Nothing
                ClaimByName _ -> Nothing
                ClaimByNameAlone _ -> Nothing
                ClaimByDatasetNumber _ -> Nothing
            }
    {- What the link asks of its supplier: the line in the flow's unit, or, where a
    mapping row states a conversion, the amount in the row's source unit divided
    by what one target unit holds, in the row's target unit. The matrix converts
    that unit to the supplier's. -}
    bridgedAmount :: T.Text -> Maybe UnitBridge -> Double -> Maybe (Double, T.Text)
    bridgedAmount flowUnitName bridge amount = case bridge of
        Nothing -> Just (amount, flowUnitName)
        Just UnitBridge{..} ->
            (\inSource -> (inSource / ubTargetInSource, ubTargetUnit))
                <$> inSourceUnit ubSourceUnit
      where
        -- One spelling is one unit, known to the table or not: "kg N" to "kg N" needs no table.
        inSourceUnit sourceUnit
            | UC.unitKey (lcUnitConfig ctx) flowUnitName == UC.unitKey (lcUnitConfig ctx) sourceUnit = Just amount
            | otherwise = UC.convertUnit (lcUnitConfig ctx) flowUnitName sourceUnit amount
    attributeMatch :: TechnosphereFlow -> T.Text -> CrossDBLinkingStats
    attributeMatch flow flowUnitName =
        let query = supplierQuery flow flowUnitName
         in case findSupplierInIndexedDBs ctx query of
                result@CrossDBLinked{} -> case (* directionFactor convention (cdlrDirection result)) <$> signedPerLine (cdlrRefSign result) flowUnitName of
                    Nothing -> unitRefused flow flowUnitName
                    Just perLine -> case bridgedAmount flowUnitName (cdlrBridge result) (written * perLine) of
                        -- The row's units passed the matcher, so this is a unit the
                        -- conversion table cannot read: refused, never guessed.
                        Nothing -> unresolvedStats flow UnitIncompatible{uiQueryUnit = flowUnitName, uiSupplierUnit = maybe "" ubTargetUnit (cdlrBridge result)}
                        Just amount ->
                            let !crossLink =
                                    mkTechLink
                                        (cdlrActivityUUID result)
                                        (cdlrProductUUID result)
                                        (cdlrProductName result)
                                        (cdlrLocation result)
                                        (cdlrDatabaseName result)
                                        (cdlrTiedDatabases result)
                                        -- The conversion that just read the amount reads one unit of it: the default is never taken.
                                        (maybe perLine fst (bridgedAmount flowUnitName (cdlrBridge result) perLine))
                                        amount
                                locFallbacks =
                                    [ LocationFallback
                                        { lfProduct = cdlrProductName result
                                        , lfRequested = req
                                        , lfActual = actLoc
                                        , lfKind = kind
                                        }
                                    | UpperLocationUsed req actLoc kind <- cdlrWarnings result
                                    ]
                                -- Non-nil input matched only by attributes: its named source
                                -- activity was in no dependency – flag the cross-version risk.
                                attrFallbacks =
                                    [ AttributeFallback
                                        { afProduct = tfName flow
                                        , afRequested = loc
                                        , afMatched = cdlrLocation result
                                        , afSourceDatabase = cdlrDatabaseName result
                                        }
                                    | claimsAnActivityUUID claim
                                    ]
                                -- Several activities of the supplier database answered this
                                -- input equally well: the winner is the ranking's, not the
                                -- data's.
                                ambiguities =
                                    [ SupplierAmbiguity
                                        { saProduct = tfName flow
                                        , saRequested = loc
                                        , saChosen = chosen
                                        , saCandidates = candidates
                                        , saSourceDatabase = cdlrDatabaseName result
                                        }
                                    | AmbiguousSupplier chosen candidates <- cdlrWarnings result
                                    ]
                             in mempty
                                    { cdlLinks = [crossLink]
                                    , cdlLocationFallbacks = locFallbacks
                                    , cdlAttributeFallbacks = attrFallbacks
                                    , cdlSupplierAmbiguities = ambiguities
                                    }
                CrossDBNotLinked blocker
                    -- An input designating by its product row reports a rich blocker;
                    -- one that named an identity and matched nothing (no identity, no
                    -- attribute match) is left for the dangling scan.
                    | claimsAnActivityUUID claim && not (aliasApplies ctx query) -> mempty
                    | otherwise -> refusedFor flow blocker
    unresolvedStats flow blocker =
        let unresolved = case blocker of
                LocationRejectedByPolicy{lrRequested = req, lrBestCandidate = actLoc, lrBestKind = kind} ->
                    [ LocationUnresolved
                        { luProduct = tfName flow
                        , luRequested = req
                        , luReason = "policy rejected " <> locationKindCode kind <> " candidate " <> actLoc
                        }
                    ]
                LocationUnavailable req ->
                    [ LocationUnresolved
                        { luProduct = tfName flow
                        , luRequested = req
                        , luReason = "no candidate above link threshold"
                        }
                    ]
                NoNameMatch -> []
                UnitIncompatible{} -> []
                AliasTargetMissing{} -> []
                AliasConflict{} -> []
                AliasDeclined -> []
                RecordedInSeveral{} -> []
         in mempty
                { cdlUnresolvedRequests = M.singleton (supplierRequest (tfName flow) claim statedLoc) (UnresolvedProduct (M.singleton blocker 1))
                , cdlLocationUnresolved = unresolved
                }

{- | What one unit of a line holds in the unit its link to another database
speaks: the flow's for a supplier, the treatment's for a waste, so that the
demands of several lines on one supplier, which are summed, share a unit. 1
where the two are spelled alike or one is unknown, as the matrix reads a line
within its own database; Nothing for two units that measure different things.
-}
lineInLinkUnit :: UC.UnitConfig -> UnitDB -> Exchange -> T.Text -> Maybe Double
lineInLinkUnit cfg unitDb ex target
    | T.null line || T.null target || UC.unitKey cfg line == UC.unitKey cfg target = Just 1
    | otherwise = UC.convertUnit cfg line target 1
  where
    line = writtenUnitName unitDb ex

-- | The unit a line is written in, empty where the database does not know it.
writtenUnitName :: UnitDB -> Exchange -> T.Text
writtenUnitName unitDb ex = maybe "" unitName (M.lookup (exchangeUnitId ex) unitDb)

-- | Report cross-database linking statistics
reportCrossDBLinkingStats :: SimpleDatabase -> CrossDBLinkingStats -> IO ()
reportCrossDBLinkingStats db stats = do
    let !nActivities = M.size (sdbActivities db)
        !nInputs = cdlTotalInputs stats
        !nCrossDB = countAnsweredDemands db (cdlLinks stats)
        !nUnresolved = unresolvedCount stats
        !nInternal = max 0 (nInputs - nCrossDB - nUnresolved)
        !nResolved = nInternal + nCrossDB

    -- Summary line (skip "0/0" for databases without technosphere input tracking)
    if nInputs > 0
        then do
            let !completeness = 100.0 * fromIntegral nResolved / fromIntegral nInputs :: Double
            reportProgress Info $
                printf
                    "Supply chain: %.1f%% complete (%d/%d inputs resolved), %d activities"
                    completeness
                    nResolved
                    nInputs
                    nActivities
            reportProgress Info $
                printf "  Internal: %d, Cross-DB: %d, Unresolved: %d" nInternal nCrossDB nUnresolved
        else
            reportProgress Info $
                printf "Supply chain: %d activities (no technosphere inputs)" nActivities

    -- Per-database breakdown
    forM_ (M.toList (crossDBBySource stats)) $ \(srcDb, count) ->
        reportProgress Info $
            printf "  - %s: %d links" (T.unpack srcDb) count

    -- Waste exchange resolution (only printed when this DB has any waste activity)
    let !wExact = cdlWasteExactLinks stats
        !wAmbig = cdlWasteAmbiguous stats
        !wCutoff = cdlCutoffWasteCount stats
    when (wExact + wAmbig + wCutoff > 0) $
        reportProgress Info $
            printf
                "Waste: %d linked (exact), %d ambiguous, %d cut-off (treatment not modelled)"
                wExact
                wAmbig
                wCutoff

    -- Missing suppliers
    let !missing = sortOn (Down . upDemands . snd) $ M.toList (cdlUnresolvedRequests stats)
    unless (null missing) $ do
        reportProgress Warning $
            printf "Missing suppliers: %d requests unresolved" (length missing)
        forM_ (take 20 missing) $ \(request, unresolved) ->
            reportProgress Warning $
                printf
                    "  - %s (%d activities) – %s"
                    (T.unpack (describeRequest request))
                    (upDemands unresolved)
                    (showReasons unresolved)
        when (length missing > 20) $
            reportProgress Warning $
                printf "  ... and %d more" (length missing - 20)

    -- Unknown units
    let !unknowns = S.toList (cdlUnknownUnits stats)
    unless (null unknowns) $
        reportProgress Warning $
            printf "Unknown units: %s" (T.unpack $ T.intercalate ", " unknowns)

    -- Location fallbacks (deduplicated)
    let !uniqueFallbacks = deduplicateFallbacks (cdlLocationFallbacks stats)
        !nFallbacks = length uniqueFallbacks
    when (nFallbacks > 0) $ do
        reportProgress Info $
            printf "Location fallbacks: %d unique products matched with different location" nFallbacks
        forM_ uniqueFallbacks $ \LocationFallback{lfProduct, lfRequested, lfActual, lfKind} ->
            reportProgress Info $
                printf
                    "  - %s: %s → %s (%s)"
                    (T.unpack lfProduct)
                    (T.unpack lfRequested)
                    (T.unpack lfActual)
                    (T.unpack (locationKindCode lfKind))

    -- Inputs rejected by geography_policy (deduplicated)
    let !uniqueUnresolved = deduplicateUnresolved (cdlLocationUnresolved stats)
        !nUnresolved' = length uniqueUnresolved
    when (nUnresolved' > 0) $ do
        reportProgress Warning $
            printf "Location unresolved: %d unique products with no acceptable supplier" nUnresolved'
        forM_ uniqueUnresolved $ \LocationUnresolved{luProduct, luRequested, luReason} ->
            reportProgress Warning $
                printf
                    "  - %s [%s] – %s"
                    (T.unpack luProduct)
                    (T.unpack luRequested)
                    (T.unpack luReason)

    -- Attribute fallbacks: source-identity inputs matched by attributes because
    -- no dependency shipped the exact activity – a likely cross-version stitch.
    let !uniqueAttrFallbacks = deduplicateAttributeFallbacks (cdlAttributeFallbacks stats)
        !nAttrFallbacks = length uniqueAttrFallbacks
    when (nAttrFallbacks > 0) $ do
        reportProgress Warning $
            printf
                "%d background link(s) matched by attributes, not source identity – verify the dependency is the same source release"
                nAttrFallbacks
        forM_ uniqueAttrFallbacks $ \AttributeFallback{afProduct, afRequested, afMatched, afSourceDatabase} ->
            reportProgress Warning $
                printf
                    "  - %s [%s] → %s in %s"
                    (T.unpack afProduct)
                    (T.unpack afRequested)
                    (T.unpack afMatched)
                    (T.unpack afSourceDatabase)

    -- Ambiguous suppliers: several activities of one dependency tied for the
    -- same input, so the winner is the ranking's and not the data's.
    let !uniqueAmbiguities = deduplicateSupplierAmbiguities (cdlSupplierAmbiguities stats)
        !nAmbiguities = length uniqueAmbiguities
    when (nAmbiguities > 0) $ do
        reportProgress Warning $
            printf
                "%d input(s) several activities of one dependency answer equally well - name the supplier meant, by its activity name or a relink mapping"
                nAmbiguities
        forM_ uniqueAmbiguities $ \SupplierAmbiguity{saProduct, saRequested, saChosen, saCandidates, saSourceDatabase} ->
            reportProgress Warning $
                printf
                    "  - %s [%s] - %d candidates in %s, linked to %s"
                    (T.unpack saProduct)
                    (T.unpack saRequested)
                    saCandidates
                    (T.unpack saSourceDatabase)
                    (T.unpack saChosen)

{- | Every reason a product was refused, biggest first, on one line. A lone
reason is written bare: the line already states the product's demand total, and
repeating it after the only reason that can account for it says nothing.
Several are each followed by the share of the total they refused, which is the
whole point of keeping them apart. Same words as the page and the API, so a
reader moving between them recognises what they read.
-}
showReasons :: UnresolvedProduct -> String
showReasons unresolved = case reasonsOf (reasonCounts unresolved) of
    [(reason, _)] -> showReason reason
    counted -> intercalate ", " [printf "%s (%d)" (showReason reason) n | (reason, n) <- counted]
  where
    showReason :: BlockerReason -> String
    showReason BlockerReason{brReason = code, brDetail = detail} =
        T.unpack (code <> maybe "" (" " <>) detail)
