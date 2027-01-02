{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}

module Database.Manager (
    -- * Types
    DatabaseManager (..),
    LoadedDatabase (..),
    DatabaseStatus (..),
    DatabaseLoadStatus (..),
    StagedDatabase (..),
    DatabaseSetupInfo (..),
    SetupError (..),
    setupErrorMessage,
    MissingSupplier (..),
    DependencyChoice (..),
    DependencyStatus (..),
    MethodCollectionStatus (..),
    RefDataStatus (..),

    -- * Format detection
    resolveDataPath,
    narrowToDataFile,
    withExtracted,

    -- * Re-exports
    DepLoadResult (..),

    -- * Initialization
    initDatabaseManager,
    readRefDataSource,
    withReservedName,

    -- * Operations
    getDatabase,
    mkDepSolverLookup,
    listDatabases,
    databaseStatus,
    clearMethodMappingCacheForDb,
    getGapIndex,
    dependencyNames,
    dependentsClosure,
    clearMethodCachesFor,

    -- * Load/Unload
    loadDatabase,
    uploadMetaToConfig,
    unloadDatabase,
    memoryUse,
    relinkDatabase,
    linkedAgain,
    Aside (..),
    asideFor,
    carryTables,
    RelinkOutcome (..),
    relinkSummary,
    withRuntime,
    recordDependencies,
    relinkDatabaseWithMapping,
    RelinkResult (..),
    addDatabase,
    removeDatabase,
    deleteUpload,
    editHome,
    databaseModification,
    journalsCarried,
    filesOwner,
    originalOf,
    Asked (..),
    scoreBasis,
    solutionBasis,
    BasisSources (..),
    basisOf,
    databasesRead,
    scenariosHome,
    supplierMappingPath,
    storedSupplierMapping,

    -- * Method Operations
    listMethodCollections,
    defaultMethodCollection,
    loadMethodCollection,
    loadMethodCollectionLocked,
    loadMethodCollectionFromConfig,
    loadMethodCollectionFromPath,
    loadOlcaPackageMethod,
    PackageMethods (..),
    readPackageMethods,
    applyMethodConfig,
    configToScoringSet,
    namedOnce,
    unloadMethodCollection,
    getLoadedMethods,
    getMethodCollection,
    addMethodCollection,
    removeMethodCollection,

    -- * Geography
    parseGeographies,
    parseGeographiesCSV,

    -- * Reference Data Operations
    autoCreateFlowSynonyms,
    SynonymOrigin (..),
    listFlowSynonyms,
    loadFlowSynonyms,
    unloadFlowSynonyms,
    addFlowSynonyms,
    removeFlowSynonyms,
    flowSynonymsUploadsDir,
    listCompartmentMappings,
    loadCompartmentMappings,
    unloadCompartmentMappings,
    addCompartmentMappings,
    removeCompartmentMappings,
    compartmentMappingsUploadsDir,
    listUnitDefs,
    loadUnitDefs,
    unloadUnitDefs,
    addUnitDefs,
    removeUnitDefs,
    unitDefsUploadsDir,
    getFlowSynonymGroups,
    getMergedSynonymDB,
    getBuiltinSynonymDB,
    flowListNamed,
    getMergedCompartmentMap,
    getMergedEnergyDensities,
    getMergedUnitConfig,
    getMergedFlowMetadata,
    hierarchyFromGeographies,
    managerGeographies,

    -- * Staged Database Operations
    readDocumentFile,
    databaseLicence,
    sharingRefusal,
    refusalToShare,
    copiedFrom,
    sourcesHeld,
    packagingRefusal,
    releasesRead,
    parentOf,
    systemModelOf,
    madeFrom,
    workPackage,
    packageOffer,
    PackageOffer (..),
    offersItsFiles,
    offeredOriginal,
    PackageBase (..),
    packageBase,
    filesOf,
    carryingOriginal,
    takesKeptName,
    processTraced,
    termsToAccept,
    acceptedTerms,
    acceptTerms,
    refusingDatabases,
    setUploadLicence,
    SettingRefusal (..),
    setUploadRelease,
    setUploadDisplayName,
    setUploadDescription,
    acceptSubstitution,
    getDatabaseSetupInfo,
    buildLoadedSetupInfo,
    databaseGapReport,
    databaseQualityReport,
    databaseCoverageReport,
    explainFlowFactor,
    flowFactors,
    FlowFactors (..),
    CollectionExplanation (..),
    MethodExplanation (..),
    authorContext,
    announceFlows,
    Announcement (..),
    AnnouncementFailure (..),
    AnnouncedFlow (..),
    CollectionReach (..),
    MethodReach (..),
    addDependencyToStaged,
    DependencyEdit (..),
    removeDependencyFromStaged,
    setDataPath,
    RelativeDataPath (..),
    finalizeDatabase,

    -- * Cached flow mapping
    CollectionName (..),
    mapMethodToFlowsCached,
    collectionVocabulary,
    effectiveMethodMappings,
    readMethodMappings,
    mapMethodToTablesCached,
    mapMethodSetToTablesCached,
    mapMethodToIndexCached,
    Standing (..),
    BuiltFrom (..),
    TablesKey (..),
    VersionedCache (..),

    -- * Internal (for tests: lowest-level loader, says where the load came from)
    loadDatabaseRawWithCrossDB,
    RawLoad (..),
    LoadSource (..),
    CachePolicy (..),

    -- * Internal (for tests: pure dependency-list builder)
    buildDependencyChoices,

    -- * Internal (for tests: the names two entries both claim)
    shadowedNames,
    shadowedMethods,

    -- * Installing a database the caller built itself
    solverFor,
    withSettings,
    withBlocksDivided,
    gapIndexOf,
    buildMethodTablesFor,
    publishLoaded,
) where

import API.JsonOptions (Stripped (..))
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (mapConcurrently, mapConcurrently_)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.QSem (QSem, newQSem)
import Control.Concurrent.STM
import Control.Exception (IOException, SomeException, evaluate, try)
import qualified Control.Exception
import Control.Lens ((&), (?~))
import Control.Monad (filterM, forM, forM_, join, mfilter, unless, void, when, (<=<), (>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=))
import qualified Data.Aeson as A
import Data.Aeson.Types (Parser)
import Data.Bifunctor (bimap, first)
import Data.Char (toLower)
import Data.Either (fromRight, isLeft, lefts, partitionEithers, rights)
import Data.Foldable (asum, fold, toList)
import Data.Functor ((<&>))
import Data.Indexing (groupInOrder)
import qualified Data.Indexing as Indexing
import Data.List (dropWhileEnd, find, intercalate, isPrefixOf, mapAccumL, nub, partition, sort, sortOn)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Lazy as ML
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.OpenApi (NamedSchema (..), OpenApiType (..), ToParamSchema, ToSchema (..), enum_, type_)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Database.Crate (Division (..), FilesRead (..), Identity (..), MadeFrom (..), OriginalFiles (..), PackageOriginal (..), Replay (..), Replays (..), Shipped (..), carriedNameRefusal)
import Database.Digest (fileDigest, sourcesDigest, textDigest)
import Database.SystemModel (ModelOnParent, Traced (..), takenProcesses, traceOf)
import GHC.Generics (Generic)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, doesPathExist, listDirectory, makeAbsolute, pathIsSymbolicLink, removeDirectoryRecursive, removeFile)
import System.FilePath (addTrailingPathSeparator, dropTrailingPathSeparator, isPathSeparator, isRelative, joinPath, makeRelative, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performGC)
import System.Mem.StableName (StableName, makeStableName)

import BioRows (flowsStatingPlace)
import Builtin (BuiltinMethod, BuiltinTable (BuiltinFlowSynonyms), builtinContent, builtinMethodContent, builtinMethodName, builtinMethods, builtinName)
import Config
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import Database (Geographies, buildDatabaseWithMatrices, readGeographies)
import Database.Allocation (dividedAsWritten)
import qualified Database.Child as Child
import Database.Cutoffs (GapIndex, gapIndexMoved, linkCheckIn, refusesSomewhere, scannedGaps, withLinksAnswered)
import qualified Database.Loader as Loader
import Database.MatrixBuild (technosphereChange)
import qualified Database.Quality as Quality
import Geographies (parseGeographies, shippedTable)
import MemoryUse (Figure, MemoryUse, settledMemoryUse)
import Method.ChemSynonyms (ChemSynonyms, emptyChemSynonyms, loadChemSynonyms, shippedChemSynonyms)
import qualified Method.Coverage as Coverage
import qualified Method.Explain as Explain
import Method.Mapping (
    CF (..),
    CFUnit (..),
    ContestedFactor (..),
    MapContext,
    MatchedLines (..),
    MethodIndex,
    MethodSetEntry (..),
    MethodSetTables (..),
    MethodTables,
    MethodVocabulary (..),
    Placing (..),
    RefusalReason,
    RegionalActivityWeights (..),
    Resolution,
    SiblingLines (..),
    Substance (..),
    SynonymSearch (..),
    buildMethodIndex,
    buildMethodSetTables,
    buildMethodTables,
    characterizedFlowIds,
    contestedFactors,
    directionExcludedCFs,
    dropExcludedMappings,
    expandProxyEdges,
    expandSynonymMappings,
    fillBroadcastVector,
    fillRegionalActivityWeights,
    isExclusionCF,
    lciaLine,
    mapContextFor,
    matchMethodFlows,
    methodVocabulary,
    mtJudged,
    mtRegionalActivityWeights,
    mtRegionalizedCF,
    mtSiblingLines,
    mtStatedPlaceCF,
    mtSynonyms,
    projectRegionalFlows,
    reachedWithout,
    readMappings,
    reweigh,
    spreadLocatedRows,
    statedPlaceFactors,
    statedPlacesUnnamed,
    synonymLines,
    withSynonymNames,
    writtenIn,
    zeroedMatchedCFs,
 )
import Method.Types (
    Compartment (..),
    CompartmentMap,
    EnergyDensityMap,
    FlowUnits (..),
    Location (..),
    Method (..),
    MethodCF (..),
    MethodCollection (..),
    PackageFlow (..),
    ScoringSet (..),
    ScoringSetOrigin (..),
    buildCompartmentMapFromCSV,
    buildEnergyDensityMapFromCSV,
    compartmentMapSize,
    energyDensityMapSize,
    noFlowUnits,
    noPackageFlows,
    packageFlows,
    perFlowUnits,
    pfFlows,
    pfMethods,
 )
import Parametric (Setting, parameterised)
import Progress (ProgressLevel (..), reportCacheOperation, reportError, reportProgress, reportProgressWithTiming, withLogScope)
import qualified Search.BM25 as BM25
import Servant.API (FromHttpApiData)
import SharedSolver (SharedSolver, correctedFor, createSharedSolver)
import qualified SharedSolver
import SubstanceRegistry (CASNumber, Cas (..), NormName (..), SubstanceEdge, casBindingsFromEdges, casText, edgesWithoutEffect, parseSubstanceEdges, validCas)
import SynonymDB (BridgeDirection (..), SynEdge (..), SynonymDB (..), buildFromCSV, emptySynonymDB, loadFromCSVFileWithCache, mergeSynonymDBs, normalizeName, reopenedBridges, synonymCount, uncoveredUnitSuffixes)
import Types (
    Activity,
    AddedAt (..),
    AllocationKey (..),
    AttributeFallback (..),
    BioFlowDB,
    BioRow,
    BiosphereFlow (..),
    Block,
    BlockerReason (..),
    BuildInputs (..),
    CopiedFrom (..),
    CountedRelease (..),
    CrossDBLink (..),
    CrossDBLinkingStats (..),
    Database (..),
    DatabaseDocumentation (..),
    DisplayName (..),
    ExchangeLocation (..),
    FileReading (..),
    FlowClosure (..),
    GeographyPolicy (..),
    LibraryDocument (..),
    Licence (..),
    LinkBlocker (..),
    LocationFallback (..),
    LocationUnresolved (..),
    ModelTitle (..),
    Modification (..),
    Permission (..),
    ProcessId,
    Reading (..),
    Recipes (..),
    RecordedSupplier,
    ReferenceConvention (..),
    Release (..),
    SimpleDatabase (..),
    SupplierAmbiguity (..),
    SupplierRequest (..),
    SystemModel,
    Terms (..),
    UUID,
    Unit (..),
    UnitDB,
    UnresolvedProduct (..),
    UsageCount (..),
    addedText,
    allocationKeyText,
    bfCompartmentName,
    bfCompartmentSub,
    biosphereFlowIds,
    blockerReason,
    buildFlowCASIndex,
    buildFlowNameIndex,
    computeMinimalSelectedDeps,
    crossDBBySource,
    crossDBRedundantSources,
    dbActivityCount,
    dbBiosphereOrder,
    dbBiosphereTriples,
    deduplicateAttributeFallbacks,
    deduplicateFallbacks,
    deduplicateSupplierAmbiguities,
    deduplicateUnresolved,
    enrichBioFlowCAS,
    flowClosure,
    getActivity,
    granted,
    initializeRuntimeFields,
    licenceRefusal,
    licenceUsage,
    linksInto,
    modelOf,
    modelTitle,
    noDocumentation,
    noRecipes,
    nonBlankText,
    parseAllocationKey,
    readingKey,
    reasonCounts,
    reasonsOf,
    sharedFlowSynonyms,
    statedCode,
    systemModelsRead,
    termsAsked,
    toSimpleDatabase,
    unmodified,
    unresolvedCount,
 )
import qualified Types as VT
import qualified UnitConversion

-- CrossDBLinkingStats is now in Types, re-exported from Database.Loader

import API.Types (BasisDatabase (..), BasisMethods (..), DepLoadResult (..), ParameterValue, ScoreBasis (..), Substitution)
import Data.Containers.ListUtils (nubOrd)
import Data.JournalFile (Entry (..), readEntries)
import Data.VisibleFiles (visibleEntries)
import Database.Arrival (Arrival, arrivalFile, readArrival)
import Database.Author (AuthorContext (..), FoundBioFlow (..), NamedFlow (..), NewFlow (..), editingContext, flowNamed, isAuthoredBioFlow, withStatedUnits)
import Database.CrossLinking (IndexedDatabase (..), LinkingContext (..), ModelLinks (..), buildIndexedDatabaseFromDB, keyedAsOpenLca, linkingContext, modelLinks)
import Database.DependencyChoices (overriddenDeclarations, readKept, settleWith, standingKept, writeKept)
import Database.History (Carried (..))
import qualified Database.Journal as Journal
import Database.RecipeFile (DatabaseName (..), Recipe (..), Sheets (..), TakenFrom (..), bookSheets, recipeSources)
import Database.RelinkMapping (SupplierMapping (..), mappingAliases, readSupplierMapping)
import Database.Requirements (ReleaseSubstitution (..), RequiredRelease, acceptSubstitute, admission, admits, linksTo, requiredDatabases, requiredReleases, unmetRequirements)
import Database.Upload (detectMethodFormat, detectedFormatLabel, findMethodDirectory)
import qualified Database.Upload as Upload
import qualified Database.UploadedDatabase as UploadedDB
import EcoSpold.Common (acrossCapabilities)
import ILCD.Common (Indexed (..), unreadLine)
import ILCD.Parser (FlowClass (..), classifyFlowType, propertyReferenceUnits)
import Method.Cache (BinaryStamp, MethodRead (..), binaryStamp, methodCacheFile, readMethodCache, writeMethodCache)
import Method.FlowResolver (CachedFlows (..), ILCDFlowInfo (..), isFlowCache)
import qualified Method.FlowResolver as FlowResolver
import Method.Journal (MethodLine (..), changesScores, replayMethodJournal)
import qualified Method.Parser
import qualified Method.Parser.OlcaSchema as OlcaSchema
import Method.ParserCSV (parseMethodCSVBytes, stripBOM)
import Method.ParserSimaPro (isSimaProMethodCSV, parseSimaProMethodCSVBytes)
import qualified Method.Patch
import Method.SimaProScoring (SimaProMethodFile (..), simaProCollection)
import OlcaSchema.ProductKey (productKeys)
import SimaPro.Parser (ensureUtf8)
import SynonymDB.Extract (SynonymCandidate (..), extractFromEcoSpold2, extractFromILCDFlows, synonymCandidate)
import qualified Version

-- | A fully loaded database with solver ready for queries
data LoadedDatabase = LoadedDatabase
    { ldDatabase :: !Database
    , ldSharedSolver :: !SharedSolver
    , ldConfig :: !DatabaseConfig
    , ldSupplierMapping :: !(Maybe SupplierMapping)
    {- ^ The mapping the database was last relinked with. Every later relink
    applies it, or the links it made would drop at the next edit, dependency
    reload or restart.
    -}
    }

{- | A staged database awaiting dependency configuration
This is the intermediate state before building matrices
-}
data StagedDatabase = StagedDatabase
    { sdSimpleDB :: !SimpleDatabase
    -- ^ Parsed data (activities, flows, units)
    , sdBlocks :: !(M.Map UUID Block)
    {- ^ The whole processes, which 'sdSimpleDB' holds divided only. Finalizing
    puts them back, or a change of dependencies would lose them.
    -}
    , sdRecipes :: !Recipes
    -- ^ The process model, whose processes 'sdSimpleDB' holds computed only. Put back the same way.
    , sdConfig :: !DatabaseConfig
    -- ^ Configuration
    , sdMissingProducts :: ![MissingProduct]
    -- ^ Products whose requests went unanswered, most demanded first
    , sdSelectedDeps :: ![Text]
    -- ^ Selected dependency database names
    , sdCrossDBLinks :: ![CrossDBLink]
    -- ^ Cross-DB links found so far
    , sdSupplierMapping :: !(Maybe SupplierMapping)
    {- ^ The mapping the last relink applied. Finalizing relinks once more,
    and without it would drop the links the mapping made.
    -}
    , sdLinkingStats :: !CrossDBLinkingStats
    -- ^ Linking statistics
    , sdBuiltWith :: !BuildInputs
    {- ^ What the parse ran under. The finalized database is stamped with it,
    not with whatever is in force at finalize time: the amounts and the
    unknown units were read under this table, so a table that changed in
    between makes the next start read the source again.
    -}
    , sdCachedDB :: !(Maybe Database)
    -- ^ Pre-built DB from cache (skip rebuild)
    }

-- | Information about a missing supplier product
data MissingSupplier = MissingSupplier
    { msProductName :: !Text
    , msSupplierActivity :: !(Maybe Text)
    -- ^ The supplier activity the inputs named, when they named one by name
    , msCount :: !Int
    -- ^ Number of activities needing this supplier
    , msLocation :: !(Maybe Text)
    -- ^ Never filled: read 'msLocations'. Dropped in 0.15.0
    , msLocations :: ![Text]
    -- ^ The locations the inputs refused for this reason stated, most demanded first
    , msReason :: !Text
    -- ^ The code of the reason, as the gap report spells it ('Loader.gapReasons')
    , msDetail :: !(Maybe Text)
    -- ^ e.g. "kg vs ton", "FR not available"
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped MissingSupplier)

{- | Whether a candidate dependency is currently selected, merely available,
or redundant under the minimal cover (matches links but every link it wins
can be re-supplied by another selected DB at the same score).
-}
data DependencyStatus = SelectedDep | AvailableDep | RedundantDep
    deriving (Show, Eq, Generic)

instance ToJSON DependencyStatus where
    toJSON SelectedDep = A.String "selected"
    toJSON AvailableDep = A.String "available"
    toJSON RedundantDep = A.String "redundant"

{- | String-enum schema matching the lowercase wire codes from ToJSON above.
The previous default-Generic schema advertised the raw Haskell constructor
names (SelectedDep / AvailableDep / RedundantDep), which is what the schema
said but never what the wire emitted.
-}
instance ToSchema DependencyStatus where
    declareNamedSchema _ =
        pure $
            NamedSchema (Just "DependencyStatus") $
                mempty
                    & type_ ?~ OpenApiString
                    & enum_ ?~ [toJSON (c :: Text) | c <- ["selected", "available", "redundant"]]

-- | A candidate dependency database in one of three states
data DependencyChoice = DependencyChoice
    { dchStatus :: !DependencyStatus
    , dchDatabaseName :: !Text
    , dchDisplayName :: !Text
    , dchMatchCount :: !Int
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped DependencyChoice)

{- | One of the candidate data directories inside an uploaded database's
upload root. Surfaces in @DatabaseSetupInfo.dsiAvailablePaths@ so the UI
can present a picker. The schema is now a proper named object instead
of a positional 3-tuple.
-}
data PathCandidate = PathCandidate
    { pcPath :: !Text
    -- ^ Relative path under the upload root
    , pcFormat :: !Text
    -- ^ Format label (e.g. "EcoSpold 2", "SimaPro CSV", "Unknown")
    , pcFileCount :: !Int
    -- ^ Number of data files detected in this directory
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON, ToSchema) via (Stripped PathCandidate)

-- | Setup info for a database (for the setup page)
data DatabaseSetupInfo = DatabaseSetupInfo
    { dsiName :: !Text
    , dsiDisplayName :: !Text
    , dsiActivityCount :: !Int
    , dsiInputCount :: !Int
    -- ^ Total technosphere inputs
    , dsiCompleteness :: !Double
    -- ^ Percentage of resolved links (0-100)
    , dsiInternalLinks :: !Int
    -- ^ Links resolved within this database
    , dsiCrossDBLinks :: !Int
    -- ^ Links resolved via dependencies
    , dsiUnresolvedLinks :: !Int
    -- ^ Still unresolved, which keeps the database from being finalized
    , dsiLostSuppliers :: !Int
    -- ^ Bought from a supplier that was recorded and is gone, which refuses the scores that need it and nothing else
    , dsiMissingSuppliers :: ![MissingSupplier]
    -- ^ Top missing suppliers
    , dsiDependencies :: ![DependencyChoice]
    {- ^ Candidate dependencies in one alpha-sorted list, each tagged as
    selected, available, or redundant under the minimal cover.
    -}
    , dsiIsReady :: !Bool
    -- ^ True if can be finalized
    , dsiUnknownUnits :: ![Text]
    -- ^ Unknown units from sdbUnits
    , dsiLocationFallbacks :: ![LocationFallback]
    -- ^ Accepted links with widened geography, tagged with 'LocationKind'
    , dsiLocationUnresolved :: ![LocationUnresolved]
    {- ^ Inputs that could not be linked because the database's
    'GeographyPolicy' rejected every candidate (or no candidate existed)
    -}
    , dsiAttributeFallbacks :: ![AttributeFallback]
    {- ^ Source-identity inputs (non-nil 'activityLinkId') matched by attributes
    because no loaded dependency shipped the exact activity, a likely
    cross-version stitch the consumer should verify against the source release.
    -}
    , dsiSupplierAmbiguities :: ![SupplierAmbiguity]
    {- ^ Inputs several activities of one dependency answered equally well, so
    the supplier linked is the ranking's choice and not the data's. Named here
    as well as in the load report, because the setup page is where the other
    link diagnostics are read.
    -}
    , dsiDataPath :: !Text
    -- ^ Current selected data path (relative)
    , dsiAvailablePaths :: ![PathCandidate]
    -- ^ Candidate data directories within the upload root
    , dsiIsLoaded :: !Bool
    -- ^ True if database is already loaded (read-only info)
    , dsiDocumentation :: !DatabaseDocumentation
    -- ^ What the database says about itself: the export it is, the system descriptions its datasets name
    , dsiLicence :: !Licence
    -- ^ The licence it is published under and whether it may be downloaded
    , dsiRelease :: !(Maybe Release)
    -- ^ Which published database it is, as its owner declared
    , dsiSystemModels :: ![Text]
    {- ^ The system models its activities state, each once: one is the proposal
    for its release, several are all shown rather than one picked.
    -}
    , dsiRequiredReleases :: ![RequiredRelease]
    -- ^ The releases the package it arrived in was built on, and how this engine stands with each
    }
    deriving (Show, Eq, Generic)
    deriving (ToJSON) via (Stripped DatabaseSetupInfo)

-- | Errors from getDatabaseSetupInfo
data SetupError
    = SetupNotFound Text
    | {- | A database that must be loaded before setup: a configured one, or an
      upload that is more than its files.
      -}
      SetupNotLoaded Text
    | SetupFailed Text
    deriving (Show, Eq)

setupErrorMessage :: SetupError -> Text
setupErrorMessage (SetupNotFound msg) = msg
setupErrorMessage (SetupNotLoaded name) = "Database not loaded: " <> name
setupErrorMessage (SetupFailed msg) = msg

-- | Load status: derivable from TVar membership + linking stats
data DatabaseLoadStatus = Unloaded | PartiallyLinked | Loaded
    deriving (Show, Eq, Generic)

instance ToJSON DatabaseLoadStatus where
    toJSON Unloaded = A.String "unloaded"
    toJSON PartiallyLinked = A.String "partially_linked"
    toJSON Loaded = A.String "loaded"

instance FromJSON DatabaseLoadStatus where
    parseJSON = A.withText "DatabaseLoadStatus" $ \case
        "unloaded" -> pure Unloaded
        "partially_linked" -> pure PartiallyLinked
        "loaded" -> pure Loaded
        other -> fail $ "Unknown DatabaseLoadStatus: " <> T.unpack other

-- | Status of a database for API responses
data DatabaseStatus = DatabaseStatus
    { dsName :: !Text -- Internal identifier (slug)
    , dsDisplayName :: !Text -- Human-readable name for UI
    , dsDescription :: !(Maybe Text)
    , dsLoadAtStartup :: !Bool -- Configured to load at startup
    , dsStatus :: !DatabaseLoadStatus -- Derived from TVar membership + linking stats
    , dsIsUploaded :: !Bool -- True if path starts with "uploads/"
    , dsPath :: !Text -- Data path
    , dsFormat :: !(Maybe Upload.DatabaseFormat) -- Detected format
    , dsActivityCount :: !Int -- Number of activities (0 if unloaded)
    , dsDependsOn :: ![Text] -- Names of databases this one depends on (for cross-DB linking)
    , dsAllocation :: !AllocationKey -- The key its multi-output blocks were divided under; a child's model's default
    , dsSystemModel :: !(Maybe ModelTitle) -- The model a child was divided by
    , dsSource :: !(Maybe Text) -- The database whose files it reads, when it owns none
    , dsLicence :: !Licence -- What it is served under, its source's for a copy
    , dsCopiedFrom :: !(Maybe [CopiedFrom]) -- The databases its variants were made from; none until it is loaded
    , dsSharingRefusal :: !(Maybe Text) -- Why a licence keeps it from leaving the engine
    , dsRelease :: !(Maybe Release) -- Which published database it is, as its owner declared
    , dsModification :: !Modification -- How its data differs from the files it reads
    , dsPackage :: !(Either Text PackageOffer) -- Its package for another Volca, or why it has none
    , dsAdded :: !(Maybe AddedAt) -- When the engine made it; none for a configured database
    , dsArrival :: !(Maybe Arrival) -- What its work package asked for and what stands for it here; none unless imported from one
    }
    deriving (Show, Eq, Generic)

instance ToJSON DatabaseStatus where
    toJSON DatabaseStatus{..} =
        A.object
            [ "dsName" .= dsName
            , "dsDisplayName" .= dsDisplayName
            , "dsDescription" .= dsDescription
            , "dsLoadAtStartup" .= dsLoadAtStartup
            , "dsStatus" .= dsStatus
            , "dsIsUploaded" .= dsIsUploaded
            , "dsPath" .= dsPath
            , "dsFormat" .= dsFormat
            , "dsActivityCount" .= dsActivityCount
            , "dsDependsOn" .= dsDependsOn
            , "dsAllocation" .= allocationKeyText dsAllocation
            , "dsSystemModel" .= dsSystemModel
            , "dsSource" .= dsSource
            , "dsLicence" .= dsLicence
            , "dsCopiedFrom" .= dsCopiedFrom
            , "dsSharingRefusal" .= dsSharingRefusal
            , "dsRelease" .= dsRelease
            , "dsModification" .= dsModification
            , "dsPackageRefusal" .= either Just (const Nothing) dsPackage
            , "dsPackageItsFiles" .= offersItsFiles dsPackage
            , "dsPackageOriginal" .= offeredOriginal dsPackage
            , "dsAdded" .= dsAdded
            , "dsArrival" .= dsArrival
            ]

instance FromJSON DatabaseStatus where
    parseJSON = A.withObject "DatabaseStatus" $ \v ->
        DatabaseStatus
            <$> v .: "dsName"
            <*> v .: "dsDisplayName"
            <*> v .:? "dsDescription"
            <*> v .: "dsLoadAtStartup"
            <*> v .: "dsStatus"
            <*> v .: "dsIsUploaded"
            <*> v .: "dsPath"
            <*> v .:? "dsFormat"
            <*> v .: "dsActivityCount"
            <*> v .:? "dsDependsOn" A..!= []
            -- A status written before the key was on the wire describes a
            -- database divided the way its source declares, which is what it
            -- was. A word this client cannot read is not that: showing
            -- "declared" beside shares some other key produced is the silent
            -- misreading the field was put on the wire to end.
            <*> (v .:? "dsAllocation" A..!= "declared" >>= either (fail . T.unpack) pure . parseAllocationKey)
            -- Before models were on the wire no database was divided by one.
            <*> v .:? "dsSystemModel"
            <*> v .:? "dsSource"
            -- Before terms were on the wire every database could be downloaded.
            <*> v .:? "dsLicence" A..!= LicenceUnstated
            -- Before sources were on the wire none was recorded.
            <*> v .:? "dsCopiedFrom"
            <*> v .:? "dsSharingRefusal"
            -- Before releases were on the wire no database declared one.
            <*> v .:? "dsRelease"
            -- Before modifications were on the wire none was reported.
            <*> v .:? "dsModification" A..!= unmodified
            <*> packageRead v
            -- Before the moment was on the wire none was known.
            <*> v .:? "dsAdded"
            -- Before imports were on the wire no database came from a work package.
            <*> v .:? "dsArrival"
      where
        packageRead :: A.Object -> Parser (Either Text PackageOffer)
        packageRead v = do
            -- Before the package for another Volca was on the wire no database had one.
            refusal <- fromMaybe (Just "This engine makes no package for another Volca.") <$> v A..:! "dsPackageRefusal"
            -- Before a package carried its database's own files none did.
            itsFiles <- v .:? "dsPackageItsFiles" A..!= False
            -- Before the original was on the wire no package could carry its files.
            original <- v .:? "dsPackageOriginal"
            pure (maybe (Right (if itsFiles then OfferItsFiles else maybe OfferJournalAlone OfferOriginal original)) Left refusal)

-- | Status of a method collection (e.g., EF-3.1) for API responses
data MethodCollectionStatus = MethodCollectionStatus
    { mcsName :: !Text -- Internal identifier
    , mcsDisplayName :: !Text -- Human-readable name
    , mcsDescription :: !(Maybe Text) -- Optional description
    , mcsStatus :: !DatabaseLoadStatus -- Loaded/Unloaded (reuse existing type)
    , mcsIsUploaded :: !Bool -- True if uploaded (vs. configured in TOML)
    , mcsSource :: !(Maybe Text) -- The collection this one is a copy of
    , mcsPath :: !Text -- Path to method directory
    , mcsMethodCount :: !Int -- Number of impact categories (0 if unloaded)
    , mcsFormat :: !Text -- "SimaPro CSV", "ILCD", etc.
    , mcsAdded :: !(Maybe AddedAt) -- When the engine made it; none for a declared or built-in collection
    }
    deriving (Show, Eq, Generic)

instance ToJSON MethodCollectionStatus where
    toJSON MethodCollectionStatus{..} =
        A.object
            [ "mcsName" .= mcsName
            , "mcsDisplayName" .= mcsDisplayName
            , "mcsDescription" .= mcsDescription
            , "mcsStatus" .= mcsStatus
            , "mcsIsUploaded" .= mcsIsUploaded
            , "mcsSource" .= mcsSource
            , "mcsPath" .= mcsPath
            , "mcsMethodCount" .= mcsMethodCount
            , "mcsFormat" .= mcsFormat
            , "mcsAdded" .= mcsAdded
            ]

instance FromJSON MethodCollectionStatus where
    parseJSON = A.withObject "MethodCollectionStatus" $ \v ->
        MethodCollectionStatus
            <$> v .: "mcsName"
            <*> v .: "mcsDisplayName"
            <*> v .:? "mcsDescription"
            <*> v .: "mcsStatus"
            <*> v .: "mcsIsUploaded"
            <*> v .:? "mcsSource"
            <*> v .: "mcsPath"
            <*> v .: "mcsMethodCount"
            <*> v .: "mcsFormat"
            <*> v .:? "mcsAdded"

{- | The database manager maintains state for multiple databases
Databases with load=true are pre-loaded at startup for instant switching
-}
data DatabaseManager = DatabaseManager
    { dmLoadedDbs :: !(TVar (Map Text LoadedDatabase)) -- All loaded databases
    , dmStagedDbs :: !(TVar (Map Text StagedDatabase)) -- Staged databases (parsed but not finalized)
    , dmStagingDbs :: !(TVar (S.Set Text)) -- Databases currently being staged
    , dmIndexedDbs :: !(TVar (Map Text IndexedDatabase)) -- Pre-built indexes for cross-DB linking
    , dmAvailableDbs :: !(TVar (Map Text DatabaseConfig)) -- All configured databases
    , dmAvailableMethods :: !(TVar (Map Text MethodConfig)) -- All configured method collections
    , dmLoadedMethods :: !(TVar (Map Text MethodCollection)) -- name → parsed methods + NW data
    -- Reference data: flow synonyms
    , dmAvailableFlowSyns :: !(TVar (Map Text RefDataConfig))
    , dmLoadedFlowSyns :: !(TVar (Map Text SynonymDB))
    , -- Reference data: compartment mappings
      dmAvailableCompMaps :: !(TVar (Map Text RefDataConfig))
    , dmLoadedCompMaps :: !(TVar (Map Text CompartmentMap))
    , -- Reference data: unit definitions
      dmAvailableUnitDefs :: !(TVar (Map Text RefDataConfig))
    , dmLoadedUnitDefs :: !(TVar (Map Text UnitConversion.UnitConfig))
    , -- Reference data: energy densities (mass/volume → energy for energy-denominated CFs)
      dmAvailableEnergyDensities :: !(TVar (Map Text RefDataConfig))
    , dmLoadedEnergyDensities :: !(TVar (Map Text EnergyDensityMap))
    , dmCachePolicy :: !CachePolicy
    , dmFlowLists :: ![FlowListConfig]
    -- ^ The lists of flows a database can be exported under the names of, as configured
    , dmSoftware :: ![SoftwareConfig]
    -- ^ The software an export can be written for, as configured
    , dmGeographies :: !(Map Text (Text, [Text])) -- code → (display_name, parent_codes)
    , dmLocationHierarchy :: !(Map Location [Location])
    {- ^ 'dmGeographies' in the shape the regionalized scoring path and the
    linking paths read it, derived once beside it. Sourced from the configured
    geographies file, empty when none is configured or it fails to parse.
    -}
    , dmMethodMappingCache :: !(TVar (Map (Text, CollectionName, UUID) [(MethodCF, Maybe Resolution)]))
    {- ^ Cached flow mappings: (dbName, collection, methodId) → mappings.
    The collection is part of the key because a method UUID is a UUIDv5 of the
    method name alone, so the same name in two collections collides on UUID
    while carrying different CF lists. Invalidated on database/method/synonym
    reload.
    -}
    , dmMethodTablesCache :: !(VersionedCache UUID MethodTables)
    {- ^ Cached LCIA-score lookup tables built from mappings.
    These depend only on (db, collection, method), so building them once per
    triple saves O(n log n) Map constructions on every LCIA call.
    -}
    , dmMethodVocabularyCache :: !(TVar (Map CollectionName MethodVocabulary))
    {- ^ The places each collection writes factors at ('methodVocabulary'),
    which decide the @if_absent@ rows its tables follow. One pass over the
    whole collection, shared by every method and database its tables are
    built for, and invalidated with them.
    -}
    , dmMethodMappingInflight :: !(TVar (Map (Text, CollectionName, UUID) (TMVar (Either SomeException [(MethodCF, Maybe Resolution)]))))
    {- ^ Single-flight slots guarding 'dmMethodMappingCache' builds, as
    'vcInflight' guards the tables: a score arriving while the
    load-time warm-up is matching a method awaits that match instead of
    running it a second time beside it.
    -}
    , dmMethodSetTablesCache :: !(VersionedCache [UUID] MethodSetTables)
    {- ^ Cached stacked CF tables for multi-method scoring.
    The methods are keyed by their sorted ids, so subset-arbitrary requests
    share cache entries with named-collection ones whenever the method ids
    match within the same collection. Purged together with
    'dmMethodTablesCache' on any reload that invalidates the per-method cache
    (collection / synonym / DB load).
    -}
    , dmMethodIndexCache :: !(TVar (Map (Text, CollectionName, UUID) MethodIndex))
    {- ^ Cached inverted indices over a method (CF tokens, by-medium, by-CAS).
    Used by the post-scoring suggester to surface candidate matches for
    uncharacterized flows. Keyed identically to the tables cache and
    invalidated on the same conditions.
    -}
    , dmMemoryUse :: !(MVar (Maybe (Figure [S.Set Text])))
    -- ^ What the engine held when last asked
    , dmChemSynonyms :: !ChemSynonyms
    {- ^ Vendored PubChem snapshot loaded once at startup. Drives the
    suggester's synonym-expansion signal. Empty when no path is configured
    or when the file is missing: suggester degrades to plain Jaccard.
    -}
    , dmSubstanceEdges :: ![SubstanceEdge]
    {- ^ Typed flow-correspondence edges loaded once at startup from
    @substance_edges.csv@. Empty when no path is configured. @ProxyFor@ edges
    feed the CF cascade ('expandProxyEdges'); @SameAs@ name↔CAS edges feed
    'dmCasBindings'.
    -}
    , dmCasBindings :: !(M.Map NormName CASNumber)
    {- ^ Name→CAS identities distilled from the @SameAs@ edges, applied to
    every database at load ('enrichBioFlowCAS') to fill empty @bfCAS@ so the
    native CAS bridge reaches flows a source left CAS-less (e.g. SimaPro
    exports). Empty when no edges bind a name to a CAS.
    -}
    , dmMergedFlowMetadataCache :: !(TVar (Map Text (BioFlowDB, UnitDB)))
    {- ^ Memoized 'getMergedFlowMetadata', per root database. Emptied on any
    'dmLoadedDbs' mutation; collision detection runs once per emptying
    rather than per hot-path call.
    -}
    , dmMergedSynonymCache :: !(TVar (Maybe SynonymDB))
    {- ^ Memoized merge of every loaded flow-synonym set, which numbers the
    synonym groups the supplier indexes file suppliers under. Invalidated on
    'dmLoadedFlowSyns' mutation.
    -}
    , dmMergedUnitConfigCache :: !(TVar (Maybe UnitConversion.UnitConfig))
    {- ^ Memoized merge of every loaded unit-definition set.
    Invalidated on 'dmLoadedUnitDefs' mutation.
    -}
    , dmFlowClosureCache :: !(TVar (Map Text FlowClosure))
    {- ^ Memoized 'FlowClosure' per root database: the flows its
    characterization has to reach, its dependencies' included. Invalidated
    with that database's method caches, which are built from it.
    -}
    , dmGapIndexCache :: !(TVar (Map Text (StableName Database, GapIndex)))
    {- ^ Each database's unsupplied inputs by the process asking for them,
    which a result filters down to its own chain. Invalidated with that
    database's method caches, on the same edits, links and reloads.
    -}
    , dmGapIndexAtValues :: !(TVar (Map Text (StableName Database, GapIndex)))
    {- ^ The same for the last database read at other parameter values, so that
    every process scored at one set reads one index. Apart from the loaded
    database's entry, which a set never evicts.
    -}
    , dmScoringSlots :: !(Maybe QSem)
    {- ^ One unit per scoring request allowed to compute at once
    (@max_concurrent_scoring@), 'Nothing' when the instance sets no bound.
    -}
    , dmFactorisationLock :: !(MVar ())
    {- ^ Held while a request runs on a factorisation of its own, made for the
    database at the parameter values it states: each is as large as the loaded
    database's, so they are made one at a time and the others wait.
    -}
    , dmDependencyLock :: !(MVar ())
    {- ^ Held by every change to the dependencies the engine keeps: each
    writes the whole file from memory, and two interleaved would each write a
    picture missing the other's change, or record a database found unsettled
    after a click settled it.
    -}
    , dmMethodEditLock :: !(MVar ())
    {- ^ Held by every change to a method collection, and by every copy: an
    edit reads the collection, appends a line and swaps the result in, and two
    of them interleaved would each swap in a collection missing the other's
    line. ponytail: one lock for every collection; one per collection if edits
    ever queue.
    -}
    , dmScenarioLock :: !(MVar ())
    {- ^ Held by every save and drop of a scenario, for the same reason: each
    reads the scenarios file before appending to it.
    -}
    , dmAcceptedTerms :: !(TVar (Map (Maybe Text) (S.Set Text)))
    {- ^ The fingerprints of the terms each reader accepted through the MCP
    tool, which sends no cookie. Kept in memory only: after a restart, a
    reader is asked again. Callers reaching the engine without a proxy that
    names them all share the 'Nothing' reader: such an engine serves one
    person, or a team that accepts the terms together.
    -}
    }

{- | The databases a root reaches, transitively, through 'dbDependsOn'. The
root itself is excluded, and a name already seen is not walked again, so a
dependency cycle terminates instead of looping.
-}
dependencyClosure :: Map Text LoadedDatabase -> Text -> [Database]
dependencyClosure loaded root = mapMaybe (fmap ldDatabase . (`M.lookup` loaded)) (dependencyNames loaded root)

-- | The names 'dependencyClosure' walks, loaded ones only.
dependencyNames :: Map Text LoadedDatabase -> Text -> [Text]
dependencyNames loaded root = go (S.singleton root) (depsOf root)
  where
    depsOf :: Text -> [Text]
    depsOf name = maybe [] (dbDependsOn . ldDatabase) (M.lookup name loaded)

    go :: S.Set Text -> [Text] -> [Text]
    go _ [] = []
    go seen (name : rest)
        | S.member name seen = go seen rest
        | M.member name loaded = name : go (S.insert name seen) (rest ++ depsOf name)
        | otherwise = go (S.insert name seen) rest

{- | The releases a computation on a database reads and is counted for: its
own, then those of the databases it depends on, transitively, each with the
database whose files it reads when it is a copy or a re-keyed one: a copy
starts without a release, but its amounts are still its source's. One without
a declared release says nothing about whose data it is, and one whose terms do
not ask its computations to be counted is not counted: both are left out.
-}
releasesRead :: DatabaseManager -> Text -> IO [CountedRelease]
releasesRead manager dbName = do
    names <- databasesRead manager dbName
    configs <- readTVarIO (dmAvailableDbs manager)
    let read' = concatMap (sourceChain configs) names
        counted config = case licenceUsage (licenceOf configs config) of
            Counted disclosure -> (`CountedRelease` disclosure) <$> dcRelease config
            NotCounted -> Nothing
    pure (nub (mapMaybe (counted <=< (`M.lookup` configs)) read'))

-- | A database, then the one whose files it reads, and so on; a loop stops at the first name seen again.
sourceChain :: Map Text DatabaseConfig -> Text -> [Text]
sourceChain configs = go S.empty
  where
    go :: S.Set Text -> Text -> [Text]
    go seen name
        | S.member name seen = []
        | otherwise = name : maybe [] (go (S.insert name seen)) (dcSource =<< M.lookup name configs)

{- | The flows a database's characterization has to reach, memoized per root.

Scoring reads the merged inventory of the whole cross-database solve, so a
mapping cascade built on the root's own flows alone leaves every dependency
flow to the coarse rungs (no synonym bridge, no proxy edge, no regional
projection) and the score changes without anything reporting a gap.

The root's flows are those of the version loaded under its name, not of
@db@: the entry is kept under that name and served to every later caller. A
caller still holding the version before an edit, as the load-time warm-up
does, would otherwise cache the flows the edit replaced, and the flows the
edit wrote would read no factor through a synonym or their region until the
next load.
-}
getFlowClosure :: DatabaseManager -> Text -> Database -> IO FlowClosure
getFlowClosure manager dbName db = atomically $ do
    cached <- readTVar (dmFlowClosureCache manager)
    case M.lookup dbName cached of
        Just closure -> pure closure
        Nothing -> do
            -- The union is built inside the transaction that publishes it, so a
            -- dependency edit committing mid-build invalidates this read of
            -- 'dmLoadedDbs' and the closure is rebuilt rather than cached
            -- against flows that no longer exist.
            loaded <- readTVar (dmLoadedDbs manager)
            let current = maybe db ldDatabase (M.lookup dbName loaded)
                !closure = flowClosure current (dependencyClosure loaded dbName)
            modifyTVar' (dmFlowClosureCache manager) (M.insert dbName closure)
            pure closure

{- | A database's unsupplied inputs by consumer, scanned once per database
('dmGapIndexCache'). The scan of its edges reads only the database, so it runs
outside a transaction, which would retry it each time another database's
entry landed. Its links are checked against the databases loaded, and its
declared dependencies read, in the transaction that stores the entry: a
dependency staged again between a read and the store clears the entry after
it, never before.

An entry is served only to the very database it was scanned from: a request
still holding the version before an edit or a relink may write its index after
the clear, and the index is read at that version's process identifiers.
-}
getGapIndex :: DatabaseManager -> Text -> Database -> IO GapIndex
getGapIndex manager dbName db = do
    identity <- identityOf db
    let scanned = answeredGaps manager dbName db <$> Control.Exception.evaluate (scannedGaps db)
    cached <- M.lookup dbName <$> readTVarIO (dmGapIndexCache manager)
    atValues <- M.lookup dbName <$> readTVarIO (dmGapIndexAtValues manager)
    case (cached, atValues) of
        (Just (builtFrom, idx), _) | builtFrom == identity -> pure idx
        (_, Just (builtFrom, idx)) | builtFrom == identity -> pure idx
        _ ->
            loadedAtDefaults manager dbName db >>= \case
                Nothing -> do
                    answered <- scanned
                    idx <- atomically $ do
                        idx <- answered
                        modifyTVar' (dmGapIndexCache manager) (M.insert dbName (identity, idx))
                        pure idx
                    Control.Exception.evaluate idx
                Just base ->
                    movedFrom base db >>= \case
                        -- At other parameter values: the loaded database's index, its moved processes scanned again.
                        Just pids -> do
                            idx <- Control.Exception.evaluate . gapIndexMoved db pids =<< getGapIndex manager dbName base
                            atomically (modifyTVar' (dmGapIndexAtValues manager) (M.insert dbName (identity, idx)))
                            pure idx
                        Nothing -> Control.Exception.evaluate =<< atomically =<< scanned

{- | The status of a loaded database: partially linked when some input it asks
for would refuse a calculation whose chain reaches it ('refusesSomewhere'),
as a score of such a chain is refused; a cut-off its publisher left keeps it
loaded.
-}
loadStatusOf :: DatabaseManager -> Text -> Database -> IO DatabaseLoadStatus
loadStatusOf manager dbName db = do
    refusing <- refusesSomewhere <$> getGapIndex manager dbName db
    pure (if refusing then PartiallyLinked else Loaded)

{- | The processes @db@ holds in place of those of @base@, told apart by identity
as 'Database.MatrixBuild.withActivities' keeps the others; 'Nothing' when the
two are linked differently, as after a dependency loaded, where more than some
processes moved.
-}
movedFrom :: Database -> Database -> IO (Maybe [ProcessId])
movedFrom base db = do
    sameLinks <- (==) <$> identityOf (dbLinkingStats base) <*> identityOf (dbLinkingStats db)
    if sameLinks
        then Just <$> filterM differs [0 .. fromIntegral (V.length (dbActivities db)) - 1]
        else pure Nothing
  where
    differs :: ProcessId -> IO Bool
    differs pid = (/=) <$> identityOf (dbActivities base V.! fromIntegral pid) <*> identityOf (dbActivities db V.! fromIntegral pid)

identityOf :: a -> IO (StableName a)
identityOf x = makeStableName =<< Control.Exception.evaluate x

{- | The loaded database, when @db@ is it read at other parameter values:
'Database.MatrixBuild.withActivities' changes amounts and keeps the rest by
identity. The gap index kept under a database's name is the loaded database's,
so such a request neither fills it with its own amounts nor evicts it.
-}
loadedAtDefaults :: DatabaseManager -> Text -> Database -> IO (Maybe Database)
loadedAtDefaults manager dbName db = do
    loaded <- getDatabase manager dbName
    case ldDatabase <$> loaded of
        Nothing -> pure Nothing
        Just base -> do
            sameVersion <- (==) <$> identityOf (dbBiosphereOrder base) <*> identityOf (dbBiosphereOrder db)
            sameObject <- (==) <$> identityOf base <*> identityOf db
            pure (if sameVersion && not sameObject then Just base else Nothing)

{- | Whether a request holds the version of a database loaded under its name, or
one an edit replaced since the request took it.
-}
data Standing = AsLoaded | Superseded
    deriving stock (Eq, Ord, Show)

{- | A value indexed by the rows and columns of one version of a database, with
that version. The rows' identity stands for it: every rebuild makes them anew,
and a reading at other parameter values keeps them ('loadedAtDefaults').
Comparing them by value would not do, as an edit that only moves a process to
another place leaves them equal.
-}
data BuiltFrom a = BuiltFrom !(StableName (V.Vector BioRow)) !a

-- | What cached tables answer for. The methods are one identifier, or the sorted ones of a set.
data TablesKey k = TablesKey
    { tkDatabase :: !Text
    , tkCollection :: !CollectionName
    , tkStanding :: !Standing
    , tkMethods :: !k
    }
    deriving stock (Eq, Ord)

{- | Tables read at the rows and columns of the version they were built from,
with the slots guarding their builds. The first caller for a key installs an
empty 'TMVar' and runs the (expensive) build; concurrent callers, including the
load-time warm-up, await that slot instead of each rebuilding the same tables.
The slot is removed when the build finishes, so a failed build is retried
rather than cached. The two are purged together ('keepTables'): a purge that
takes the slot of a running build keeps its result out of the cache.
-}
data VersionedCache k a = VersionedCache
    { vcBuilt :: !(TVar (Map (TablesKey k) (BuiltFrom a)))
    , vcInflight :: !(TVar (Map (TablesKey k) (TMVar (Either SomeException (BuiltFrom a)))))
    }

newVersionedCache :: IO (VersionedCache k a)
newVersionedCache = VersionedCache <$> newTVarIO M.empty <*> newTVarIO M.empty

-- | Purge the tables, built or being built, whose key fails the test.
keepTables :: (TablesKey k -> Bool) -> VersionedCache k a -> STM ()
keepTables kept cache = do
    modifyTVar' (vcBuilt cache) (M.filterWithKey (const . kept))
    modifyTVar' (vcInflight cache) (M.filterWithKey (const . kept))

-- | Tables to serve from a cache, and how to build them where it has none.
data TablesAsked k a = TablesAsked
    { taCache :: !(VersionedCache k a)
    , taCollection :: !CollectionName
    , taMethods :: ![Method]
    , taKey :: !k
    , taBuild :: !(Database -> IO a)
    }

{- | Cached tables, served only to the version of the database they were built
from. Versions an edit replaced share an entry apart, holding the last one
asked for: a long request that outlives an edit neither reads the edited
database's tables nor leaves it its own, and builds them again only when
another replaced version asked in between. That entry is built from the
request's own database, at the parameter values it reads.
-}
servedToItsVersion :: (Ord k) => DatabaseManager -> Text -> Database -> TablesAsked k a -> IO a
servedToItsVersion manager dbName db asked = do
    version <- identityOf (dbBiosphereOrder db)
    loaded <- fmap ldDatabase <$> getDatabase manager dbName
    loadedVersion <- traverse (identityOf . dbBiosphereOrder) loaded
    let (standing, base) = case loaded of
            Just current | loadedVersion == Just version -> (AsLoaded, current)
            Just _ -> (Superseded, db)
            Nothing -> (AsLoaded, db)
        cache = taCache asked
        key = TablesKey{tkDatabase = dbName, tkCollection = taCollection asked, tkStanding = standing, tkMethods = taKey asked}
    cached <- M.lookup key <$> readTVarIO (vcBuilt cache)
    case cached of
        Just (BuiltFrom builtFrom tables) | builtFrom == version -> pure tables
        _ -> do
            BuiltFrom builtFrom tables <-
                singleFlight
                    (vcInflight cache)
                    key
                    (cacheIfCurrent manager (taCollection asked) (taMethods asked) . modifyTVar' (vcBuilt cache) . M.insert key)
                    (BuiltFrom version <$> (Control.Exception.evaluate =<< taBuild asked base))
            if builtFrom == version
                then pure tables
                else -- The build joined was started before an edit: ask again, its slot is free now.
                    servedToItsVersion manager dbName db asked

{- | The name of a method collection. A newtype because it travels next to a
database name, of the same type, through every cache lookup below: swapped,
the two would read and fill the wrong cache entry and nothing would say so.

'FromHttpApiData' and 'ToParamSchema' are derived from 'Text', not written, so
the URL segment a route captures parses and documents itself exactly as it did
when it was a 'Text'. They are what lets the name be minted at the capture
rather than a few lines into each handler.
-}
newtype CollectionName = CollectionName {unCollectionName :: Text}
    deriving stock (Eq, Ord, Show)
    deriving newtype (FromHttpApiData, ToParamSchema)

-- | The flows the methods of a collection are matched against, and the database they are read for.
data MatchBasis = MatchBasis
    { mbCollection :: !CollectionName
    , mbDatabase :: !Database
    , mbClosure :: !FlowClosure
    , mbFlows :: BioFlowDB
    -- ^ Lazy, as the units are: only the tables read them, and merging those of every loaded database costs.
    , mbUnits :: UnitDB
    }

{- | The basis scoring reads: the cached closure and the cached metadata.
Metadata not cached yet is merged here and left out of the cache, since
'getMergedFlowMetadata', which fills it, writes in the log what it finds.
-}
matchBasis :: DatabaseManager -> Text -> CollectionName -> Database -> IO MatchBasis
matchBasis manager dbName collection db = do
    closure <- getFlowClosure manager dbName db
    merged <- atomically $ do
        cached <- M.lookup dbName <$> readTVar (dmMergedFlowMetadataCache manager)
        maybe (mergedMetadata . metadataSources dbName <$> readTVar (dmLoadedDbs manager)) pure cached
    pure MatchBasis{mbCollection = collection, mbDatabase = db, mbClosure = closure, mbFlows = fst merged, mbUnits = snd merged}

{- | The factor lines of a method, stated per a unit of their flow
('perFlowUnits'), each with the flow of the basis it resolves to. Neither
cached nor said: 'mapMethodToFlowsCached' does both.
-}
matchedOn :: DatabaseManager -> MatchBasis -> Method -> IO MatchedLines
matchedOn manager basis method = do
    ctx <- matchContext manager basis method
    matchMethodFlows ctx =<< statedPerFlow manager (mbCollection basis) method

matchContext :: DatabaseManager -> MatchBasis -> Method -> IO MapContext
matchContext manager basis method = do
    cmap <- getMergedCompartmentMap manager
    vocabulary <- collectionVocabulary manager (mbCollection basis) cmap method
    -- Forced: the lines are cached, and may keep it.
    pure $! mapContextFor (mbClosure basis) (fromMaybe emptySynonymDB (dbSynonymDB (mbDatabase basis))) (Placing cmap vocabulary)

-- | A method of a collection as its factors are read, see 'perFlowUnits'.
statedPerFlow :: DatabaseManager -> CollectionName -> Method -> IO Method
statedPerFlow manager (CollectionName name) method = do
    units <- getMergedUnitConfig manager
    maybe method (\collection -> perFlowUnits units collection method) <$> getMethodCollection manager name

{- | Cached flow mapping: avoids re-matching method CFs to database flows on every LCIA call.
The mapping depends only on (database, method), not on the process being evaluated.
-}
mapMethodToFlowsCached :: DatabaseManager -> Text -> CollectionName -> Database -> Method -> IO [(MethodCF, Maybe Resolution)]
mapMethodToFlowsCached manager dbName collection db method = do
    let key = (dbName, collection, methodId method)
    cache <- readTVarIO (dmMethodMappingCache manager)
    case M.lookup key cache of
        Just cached -> return cached
        Nothing ->
            singleFlight
                (dmMethodMappingInflight manager)
                key
                (cacheIfCurrent manager collection [method] . modifyTVar' (dmMethodMappingCache manager) . M.insert key)
                $ do
                    basis <- matchBasis manager dbName collection db
                    matched <- matchedOn manager basis method
                    mapM_ (reportProgress Warning . T.unpack) (mlWarnings matched)
                    pure (mlLines matched)

{- | Cache what was built from some methods unless a change has since replaced
one of them. A change to a collection drops what was built from it, but a build
already under way when the change landed would put its result back, and every
later score would read the factors the change replaced. Its caller still gets
the result; the next one builds again. A method its collection does not hold
under that identifier is cached as before.
-}
cacheIfCurrent :: DatabaseManager -> CollectionName -> [Method] -> STM () -> STM ()
cacheIfCurrent manager (CollectionName name) methods write = do
    held <- maybe [] mcMethods . M.lookup name <$> readTVar (dmLoadedMethods manager)
    unless (any (replacedIn held) methods) write
  where
    replacedIn :: [Method] -> Method -> Bool
    replacedIn held method = any (\h -> methodId h == methodId method && h /= method) held

{- | The expansions scoring applies to the matched lines of a method (located
rows, synonyms, regions, proxies, exclusions). They attach a line to flows that
do not read it, which the tables leave out; a diagnostic that lists what a flow
reads takes 'readMethodMappings' instead.

Before them, a line that went to a flow an author introduced is given back to
the flows it would reach without it ('reachedWithout'): writing an emission
takes no line from another.

Uses the database's frozen-at-load-time synonym DB, which holds the curated
registry plus any source the user had explicitly activated at load time
(auto-extracted candidates are persisted but never loaded by the engine).

The method's exclusions are re-applied last: the expansions travel by flow
name and would otherwise hand an excepted flow the factor of a sibling it
shares a synonym group with (see 'dropExcludedMappings').
-}
effectiveOn :: DatabaseManager -> MatchBasis -> Method -> [(MethodCF, Maybe Resolution)] -> IO [(MethodCF, Maybe Resolution)]
effectiveOn manager basis method mappings = do
    ctx <- matchContext manager basis method
    pure . dropExcludedMappings (filter isExclusionCF (methodFactors method)) $
        expandProxyEdges closure (dmSubstanceEdges manager) $
            projectRegionalFlows (dmLocationHierarchy manager) synDB (clByUUID closure) $
                expandSynonymMappings synDB (clByName closure) $
                    spreadLocatedRows (clByName closure) $
                        reachedWithout (isAuthoredBioFlow (mbUnits basis)) ctx mappings
  where
    closure :: FlowClosure
    closure = mbClosure basis
    synDB :: SynonymDB
    synDB = fromMaybe emptySynonymDB (dbSynonymDB (mbDatabase basis))

-- | The mappings the score tables are built from: the cached lines, expanded by 'effectiveOn'.
effectiveMethodMappings :: DatabaseManager -> Text -> CollectionName -> Database -> Method -> IO [(MethodCF, Maybe Resolution)]
effectiveMethodMappings manager dbName collection db method = do
    mappings <- mapMethodToFlowsCached manager dbName collection db method
    basis <- matchBasis manager dbName collection db
    effectiveOn manager basis method mappings

{- | The pairs of 'effectiveMethodMappings' in which the flow reads the line,
by the placing the score tables are built with: what the factor listing and
the coverage report show, so that neither names a factor the score never
applies.
-}
readMethodMappings :: DatabaseManager -> Text -> CollectionName -> Database -> Method -> IO [(MethodCF, Maybe Resolution)]
readMethodMappings manager dbName collection db method = do
    expanded <- effectiveMethodMappings manager dbName collection db method
    cmap <- getMergedCompartmentMap manager
    vocabulary <- collectionVocabulary manager collection cmap method
    let placing = Placing cmap (withSynonymNames (fromMaybe emptySynonymDB (dbSynonymDB db)) vocabulary)
    pure (readMappings placing expanded)

-- | Cached prepared CF tables: built once per (db, method), reused across inventories.
mapMethodToTablesCached :: DatabaseManager -> Text -> CollectionName -> Database -> Method -> IO MethodTables
mapMethodToTablesCached manager dbName collection db method =
    weighedFor db
        =<< servedToItsVersion
            manager
            dbName
            db
            TablesAsked
                { taCache = dmMethodTablesCache manager
                , taCollection = collection
                , taMethods = [method]
                , taKey = methodId method
                , taBuild = \base -> buildMethodTablesFor manager dbName collection base method
                }

{- | The tables with regionalized weights summed over this database's biosphere:
as cached when they were, summed again when the request reads the database at
other parameter values. The two vectors are told apart by identity; a copy
equal to the cached one only costs the walk again.
-}
weighedFor :: Database -> MethodTables -> IO MethodTables
weighedFor db tables = case mtRegionalActivityWeights tables of
    Nothing -> pure tables
    Just weights -> do
        summedOver <- makeStableName =<< Control.Exception.evaluate (rawSummedOver weights)
        current <- makeStableName =<< Control.Exception.evaluate (dbBiosphereTriples db)
        pure $
            if summedOver == current
                then tables
                else tables{mtRegionalActivityWeights = Just (reweigh db weights)}

{- | The places a collection writes factors at, which decide the @if_absent@
rows its tables follow; computed once per collection ('dmMethodVocabularyCache').
A method is only ever built from a loaded collection; were it not, its own
lines are the one place left to read.

The flows the collection's package defines come with it for a category read
from that package, and for no other ('PackageFlows').
-}
collectionVocabulary :: DatabaseManager -> CollectionName -> CompartmentMap -> Method -> IO MethodVocabulary
collectionVocabulary manager collection cmap method = do
    loaded <- getMethodCollection manager (unCollectionName collection)
    let package = maybe noPackageFlows mcPackageFlows loaded
        forMethod vocabulary
            | S.member (methodId method) (pfMethods package) = vocabulary{mvPackageFlows = pfFlows package}
            | otherwise = vocabulary
    cached <- M.lookup collection <$> readTVarIO (dmMethodVocabularyCache manager)
    fmap forMethod $ case cached of
        Just vocabulary -> pure vocabulary
        Nothing -> do
            let siblings = maybe [method] mcMethods loaded
                -- Published before it is computed, and never over another's: the
                -- methods of a collection prepared together then share one pass
                -- over its factors, where each used to make its own.
                mine = methodVocabulary cmap (concatMap methodFactors siblings)
                cache = dmMethodVocabularyCache manager
            atomically $ do
                cacheIfCurrent manager collection siblings (modifyTVar cache (ML.insertWith (\_ theirs -> theirs) collection mine))
                M.findWithDefault mine collection <$> readTVar cache

{- | The tables of a method up to, and without, the weights of each process,
with what 'buildMethodTablesFor' reads its warnings from.
-}
data FlowTables = FlowTables
    { ftTables :: !MethodTables
    , ftBeforeBroadcast :: !MethodTables
    -- ^ The same before the factor of each flow is read, which is where a flow with several still shows.
    , ftUnreadSynonyms :: Map UUID SiblingLines
    , ftDirectionWarnings :: [Text]
    -- ^ Lazy: only the caller that says them pays for the walk.
    }

{- | Stack the expanded lines of a method into its broadcast, CAS and regional
tables, for the flows of the basis. Says nothing in the log: that is the
caller's.
-}
flowTablesOn :: DatabaseManager -> MatchBasis -> [(MethodCF, Maybe Resolution)] -> Method -> IO FlowTables
flowTablesOn manager basis expanded method = do
    cmap <- getMergedCompartmentMap manager
    vocabulary <- collectionVocabulary manager (mbCollection basis) cmap method
    energyDensities <- getMergedEnergyDensities manager
    unitConfig <- getMergedUnitConfig manager
    -- A method listed in its collection's unregionalized categories is scored without
    -- regionalization: drop its located CFs so the broadcast (global) path, the
    -- method's own unlocated default CF, is the single answer, matching a
    -- reference distribution that flattened the spatial factors to a global value.
    -- A flow that names its region keeps that region's CF: 'projectRegionalFlows'
    -- has already written it as an unlocated line, which this does not drop.
    -- This assumes the method carries such an unlocated default for the flows in
    -- question; a method whose CFs are all region-tagged would be left with none.
    -- The loader warns when such a name matches no method.
    globalMethods <- maybe [] mcUnregionalized <$> getMethodCollection manager (unCollectionName (mbCollection basis))
    stated <- statedPerFlow manager (mbCollection basis) method
    let synDB = fromMaybe emptySynonymDB (dbSynonymDB (mbDatabase basis))
        closure = mbClosure basis
        placing = Placing cmap (withSynonymNames synDB vocabulary)
        !raw0 = (buildMethodTables placing unitConfig energyDensities expanded){mtSynonyms = synDB}
        !raw =
            if methodName method `elem` globalMethods
                then raw0{mtRegionalizedCF = M.empty}
                else raw0{mtStatedPlaceCF = statedPlaceFactors (SynonymSearch synDB (clByName closure) placing) (flowsStatingPlace (mbDatabase basis)) (methodFactors stated)}
        -- Forced: the tables are cached, and an unread merge holds every loaded database.
        !units = mbUnits basis
        !filled = fillBroadcastVector unitConfig units (mbFlows basis) raw
        unreadSynonyms = synonymLines synDB unitConfig units filled (clByUUID closure)
        !withBroadcast = filled{mtSiblingLines = M.union unreadSynonyms (mtSiblingLines filled)}
    pure
        FlowTables
            { ftTables = withBroadcast
            , ftBeforeBroadcast = raw
            , ftUnreadSynonyms = unreadSynonyms
            , ftDirectionWarnings = maybeToList (directionWarning (directionExcludedCFs (Placing cmap vocabulary) synDB (clByName closure) expanded))
            }
  where
    -- A CF matchable through the union synonym tables but not through its own
    -- direction's view was excluded by the direction restriction alone - the
    -- usual cause is a method whose parser defaulted the direction (no
    -- metadata). Warn so the loss is distinguishable from a genuinely
    -- uncharacterized flow.
    directionWarning :: [MethodCF] -> Maybe Text
    directionWarning [] = Nothing
    directionWarning excluded =
        Just . lciaLine method . T.pack $
            show (length excluded)
                <> " CF(s) match a synonym bridge only outside their flow direction "
                <> "(direction metadata may be missing from the method). Samples: "
                <> show (take 3 (map mcfFlowName excluded))

{- | Build the LCIA lookup tables for one method against a database: resolve the
CF→flow mappings, stack them into the broadcast/CAS/regional tables, and
precompute the regionalized per-activity weights. The deduplicated regional
coverage gaps are surfaced once here, at build time, rather than per-pid on the
scoring path. Caching and single-flighting are the caller's responsibility.
-}
buildMethodTablesFor ::
    DatabaseManager -> Text -> CollectionName -> Database -> Method -> IO MethodTables
buildMethodTablesFor manager dbName collection db method = do
    basis <- matchBasis manager dbName collection db
    expanded <- effectiveOn manager basis method =<< mapMethodToFlowsCached manager dbName collection db method
    built <- flowTablesOn manager basis expanded method
    cmap <- getMergedCompartmentMap manager
    unitConfig <- getMergedUnitConfig manager
    let hier = dmLocationHierarchy manager
        mFlows = mbFlows basis
        mUnits = mbUnits basis
        -- Precompute per-activity weights for regionalized methods so subsequent
        -- scoring is a dot product instead of one biosphere-triple walk per pid.
        !tables = fillRegionalActivityWeights unitConfig mUnits mFlows db hier (ftTables built)
    mapM_ (reportProgress Warning . T.unpack) (ftDirectionWarnings built)
    -- Fills the cache the basis only read, and names there the identifiers two databases describe differently.
    void $ getMergedFlowMetadata manager dbName
    mapM_ (reportProgress Warning) (contestedWarning (contestedFactors cmap mUnits (ftBeforeBroadcast built) expanded))
    mapM_ (reportProgress Warning) (regionalGapWarning (mtRegionalActivityWeights tables))
    mapM_ (reportProgress Warning) (unnamedPlaceWarning (statedPlacesUnnamed hier db tables))
    mapM_
        (reportProgress Warning)
        (zeroedWarning mUnits (zeroedMatchedCFs unitConfig mUnits mFlows (ftTables built)))
    mapM_ (reportProgress Warning) (synonymWarning (M.elems (M.intersectionWith (,) (clByUUID (mbClosure basis)) (ftUnreadSynonyms built))))
    pure tables
  where
    -- One "[LCIA <method>] ..." line per warning, or nothing when there is
    -- nothing to say.
    lcia :: String -> String
    lcia = T.unpack . lciaLine method . T.pack

    -- Two values at one place: scoring reads one, so the other is said.
    contestedWarning :: [ContestedFactor] -> Maybe String
    contestedWarning [] = Nothing
    contestedWarning contested =
        Just . lcia $
            show (length contested)
                <> " flow(s) carry several factors at one compartment, of which scoring reads one. Samples (flow, compartment, values, value read): "
                <> show (take 3 [(T.unpack (bfName (cfoFlow c)), compartmentOf (cfoLine c), cfoValues c, cfoKept c) | c <- contested])
      where
        compartmentOf :: MethodCF -> String
        compartmentOf = maybe "" (\(Compartment med sub q) -> T.unpack (T.intercalate "/" (filter (not . T.null) [med, sub, q]))) . mcfCompartment

    regionalGapWarning :: Maybe RegionalActivityWeights -> Maybe String
    regionalGapWarning Nothing = Nothing
    regionalGapWarning (Just weights) = case rawMissingPairs weights of
        [] -> Nothing
        missing ->
            Just . lcia $
                show (length missing)
                    <> " regionalized (flow, location) pair(s) without CF coverage "
                    <> "(after walking parent regions and universal broadcast). "
                    <> "Samples: "
                    <> show (take 3 [(show fid, T.unpack loc) | (fid, Location loc) <- missing])

    unnamedPlaceWarning :: [(UUID, Location)] -> Maybe String
    unnamedPlaceWarning [] = Nothing
    unnamedPlaceWarning unnamed =
        Just . lcia $
            show (length unnamed)
                <> " (flow, place) pair(s) where a line states a place the method names no factor at, "
                <> "for a substance it names places for: those lines read no factor named with a place. Samples: "
                <> show (take 3 [(show fid, T.unpack loc) | (fid, Location loc) <- unnamed])

    -- A CF that matched (broadcast or regionalized) but cannot be
    -- unit-converted scores an (intentional) 0 - refusing wrong-dimension data
    -- is right, hiding the refusal is not: unreported, it reads exactly like an
    -- uncharacterized flow and the method silently undercounts. One
    -- deduplicated WARN per (db, method), same channel as the regionalized
    -- coverage gaps above.
    zeroedWarning :: UnitDB -> [(BiosphereFlow, CF, RefusalReason)] -> Maybe String
    zeroedWarning _ [] = Nothing
    zeroedWarning units zeroed =
        Just . lcia $
            show (length zeroed)
                <> " flow(s) matched a CF that cannot be converted from the flow's unit "
                <> "(no unit-conversion path); their contributions score 0. Samples: "
                <> show (take 3 [(T.unpack (bfName f), flowUnitOf f, T.unpack u, show reason) | (f, CF _ (CFUnit u), reason) <- zeroed])
      where
        flowUnitOf :: BiosphereFlow -> String
        flowUnitOf f = maybe "<unknown unit>" (T.unpack . unitName) (M.lookup (bfUnitId f) units)

    -- The synonyms hold a line of the method as the flow's, and the flow read
    -- none: one side of a balance left out flips the sign of a score.
    synonymWarning :: [(BiosphereFlow, SiblingLines)] -> Maybe String
    synonymWarning [] = Nothing
    synonymWarning unread =
        Just . lcia $
            show (length unread)
                <> " flow(s) read no factor although the method writes their substance under a synonym. "
                <> "Samples (flow, name in the method): "
                <> show (take 3 [(T.unpack (bfName f), map T.unpack (slWrittenAs sl)) | (f, sl) <- unread])

{- | Run @build@ at most once per @key@ across concurrent callers. The first
caller installs a slot and runs the build; others block on the same result
rather than duplicating the work. @onSuccess@ runs in the slot-clearing
transaction, so a built value lands in its cache atomically with the release. A
failed build clears the slot (the next caller retries) and re-throws.

A cache purge that ran while the build was in flight takes the slot away. The
value was computed from the state that purge invalidated, so the owner returns
it to its callers but does not put it in the cache: publishing it would refill,
behind the purge's back, exactly what the purge emptied.
-}
singleFlight ::
    (Ord k) =>
    TVar (Map k (TMVar (Either SomeException a))) ->
    k ->
    (a -> STM ()) ->
    IO a ->
    IO a
singleFlight inflightVar key onSuccess build = do
    (slot, owner) <- atomically $ do
        inflight <- readTVar inflightVar
        case M.lookup key inflight of
            Just s -> pure (s, False)
            Nothing -> do
                s <- newEmptyTMVar
                writeTVar inflightVar (M.insert key s inflight)
                pure (s, True)
    if not owner
        then either Control.Exception.throwIO pure =<< atomically (readTMVar slot)
        else do
            result <- try build
            atomically $ do
                inflight <- readTVar inflightVar
                when (M.lookup key inflight == Just slot) $ do
                    writeTVar inflightVar (M.delete key inflight)
                    either (const (pure ())) onSuccess result
                putTMVar slot result
            either Control.Exception.throwIO pure result

{- | Kick off a background warm-up of every loaded method's lookup tables
against @dbName@, so the expensive (regional) build is paid once at load time
rather than on the first user score. Single-flighting means a request arriving
mid-warm joins the in-flight build instead of starting a second one.

Methods are built one at a time in a single background thread, deliberately
sequential rather than 'mapMethodSetToTablesCached''s concurrent fan-out: the
heavy regional builds (e.g. AWARE water use) thrash the GC when run in parallel,
so serial warming is both lower-peak-memory and faster wall-clock here. A
failure is logged, not fatal: the on-demand path rebuilds and surfaces it.

Each method is built from the version loaded when its turn comes. The warm-up
lasts tens of seconds, and an edit landing meanwhile clears the tables: built
from the version the load handed over, the methods still to come would be
cached under the name from flows the edit replaced.
-}
warmMethodTables :: DatabaseManager -> Text -> IO ()
warmMethodTables manager dbName = void $ forkIO $ withLogScope dbName $ do
    collections <- readTVarIO (dmLoadedMethods manager)
    let methods = [(collName, m) | (collName, mc) <- M.toList collections, m <- mcMethods mc]
    t0 <- getCurrentTime
    reportProgress Info $
        "[warm] " <> T.unpack dbName <> ": warming " <> show (length methods) <> " method table(s) in background…"
    forM_ methods $ \(collName, method) -> do
        let warm loaded = void (mapMethodToTablesCached manager dbName (CollectionName collName) (ldDatabase loaded) method)
        r <- try (mapM_ warm =<< getDatabase manager dbName)
        case r of
            Right () -> pure ()
            Left (e :: SomeException) ->
                reportProgress Warning $
                    "[warm] "
                        <> T.unpack dbName
                        <> " / "
                        <> T.unpack collName
                        <> " / "
                        <> T.unpack (methodName method)
                        <> ": "
                        <> show e
    t1 <- getCurrentTime
    reportProgress Info $
        "[warm] "
            <> T.unpack dbName
            <> ": done ("
            <> show (round (realToFrac (diffUTCTime t1 t0) :: Double) :: Int)
            <> "s)"

{- | Cached stacked CF tables for multi-method scoring. Built once per
(dbName, sortedMethodIds), so two requests asking for the same method set
(in any order) share an entry. Per-method 'MethodTables' are sourced via
'mapMethodToTablesCached' and re-used; the only set-level work is stacking
broadcasts into a dense matrix when none of the methods are regionalized.
-}
mapMethodSetToTablesCached :: DatabaseManager -> Text -> CollectionName -> Database -> [Method] -> IO MethodSetTables
mapMethodSetToTablesCached manager dbName collection db methods =
    setWeighedFor
        =<< servedToItsVersion
            manager
            dbName
            db
            TablesAsked
                { taCache = dmMethodSetTablesCache manager
                , taCollection = collection
                , taMethods = sortedMethods
                , taKey = map methodId sortedMethods
                , taBuild = stacked
                }
  where
    -- Stable regardless of input ordering, so subset-arbitrary requests don't fragment the cache.
    sortedMethods :: [Method]
    sortedMethods = sortOn methodId methods
    -- mapConcurrently here parallelizes the per-method 'MethodTables'
    -- build across the whole collection. On first request for a
    -- method set, this concretely parallelizes the expensive
    -- regionalized 'fillRegionalActivityWeights' walks (one per
    -- regio method × biosphere-triple stream). For EF 3.1 (5 regio
    -- methods over agribalyse) this trades a ~110s sequential warm-up
    -- for a ~25-30s parallel one.
    stacked :: Database -> IO MethodSetTables
    stacked base = do
        tables <- mapConcurrently (mapMethodToTablesCached manager dbName collection base) sortedMethods
        pure (buildMethodSetTables (zip sortedMethods tables))
    -- Only the regional half reads the weights; the broadcast matrix holds for any amounts.
    setWeighedFor :: MethodSetTables -> IO MethodSetTables
    setWeighedFor mst = do
        regional <- traverse entryFor (msRegional mst)
        let byId = M.fromList [(mseMethodId entry, entry) | entry <- V.toList regional]
        pure mst{msAllMethods = fmap (\entry -> M.findWithDefault entry (mseMethodId entry) byId) (msAllMethods mst), msRegional = regional}
    entryFor :: MethodSetEntry -> IO MethodSetEntry
    entryFor entry = (\tables -> entry{mseTables = tables}) <$> weighedFor db (mseTables entry)

{- | Cached method index (CF tokens, by-medium, by-CAS): built once per
(db, method), reused by the post-scoring suggester. Doesn't depend on the
'Database' itself, only on the method's CF list, but keyed by (dbName,
methodId) to share lifetime semantics with the tables cache.
-}
mapMethodToIndexCached :: DatabaseManager -> Text -> CollectionName -> Method -> IO MethodIndex
mapMethodToIndexCached manager dbName collection method = do
    let key = (dbName, collection, methodId method)
    cache <- readTVarIO (dmMethodIndexCache manager)
    case M.lookup key cache of
        Just idx -> pure idx
        Nothing -> do
            !idx <- buildMethodIndex <$> statedPerFlow manager collection method
            atomically $ cacheIfCurrent manager collection [method] (modifyTVar' (dmMethodIndexCache manager) (M.insert key idx))
            pure idx

{- | Hold a database name against concurrent work for the duration of an
action, and release it whether the action returns or throws.

@decide@ runs in the same transaction as the claim, so a caller refuses for
its own reasons (a name already taken, an edit already running) with no
window between finding the name free and taking it. That window is the whole
reason this is one function: two copies of it, written apart, are two chances
to widen it.

The reservation lives in 'dmStagingDbs' whatever the slow work is. Staging,
copying and editing all rewrite the same database under the same name, so
they contend with each other and not only with their own kind.

'getDatabaseSetupInfo' does not come through here on purpose: it waits for
whoever holds the name (STM @retry@) instead of refusing, and it has a third
answer (already staged, nothing to reserve) that this shape has no room for.
-}
withReservedName ::
    DatabaseManager ->
    Text ->
    -- | Refuse with the caller's own error, or carry a value into the action
    STM (Either e a) ->
    (a -> IO (Either e b)) ->
    IO (Either e b)
withReservedName manager dbName decide act = do
    claimed <- atomically $ do
        decided <- decide
        case decided of
            Left err -> pure (Left err)
            Right carried ->
                Right carried <$ modifyTVar' (dmStagingDbs manager) (S.insert dbName)
    case claimed of
        Left err -> pure (Left err)
        Right carried ->
            Control.Exception.finally
                (act carried)
                (atomically $ modifyTVar' (dmStagingDbs manager) (S.delete dbName))

{- | Clear all cached flow mappings (call when databases, methods, or synonyms change).
Also drops the merged flow/unit snapshots: both caches depend on the loaded-DB set.
-}
clearMethodMappingCache :: DatabaseManager -> IO ()
clearMethodMappingCache manager = atomically $ do
    writeTVar (dmMethodMappingCache manager) M.empty
    keepTables (const False) (dmMethodTablesCache manager)
    writeTVar (dmMethodVocabularyCache manager) M.empty
    writeTVar (dmMethodMappingInflight manager) M.empty
    keepTables (const False) (dmMethodSetTablesCache manager)
    writeTVar (dmMethodIndexCache manager) M.empty
    writeTVar (dmMergedFlowMetadataCache manager) M.empty
    writeTVar (dmMergedUnitConfigCache manager) Nothing
    writeTVar (dmFlowClosureCache manager) M.empty
    writeTVar (dmGapIndexCache manager) M.empty
    writeTVar (dmGapIndexAtValues manager) M.empty

{- | Drop what was built from one method collection: its mappings, tables and
vocabulary against every database. The other collections keep theirs; every
key already carries the collection it was built from.
-}
clearMethodCachesFor :: DatabaseManager -> CollectionName -> IO ()
clearMethodCachesFor manager collection = atomically $ do
    modifyTVar' (dmMethodMappingCache manager) (M.filterWithKey keep)
    keepTables ((/= collection) . tkCollection) (dmMethodTablesCache manager)
    modifyTVar' (dmMethodMappingInflight manager) (M.filterWithKey keep)
    keepTables ((/= collection) . tkCollection) (dmMethodSetTablesCache manager)
    modifyTVar' (dmMethodIndexCache manager) (M.filterWithKey keep)
    modifyTVar' (dmMethodVocabularyCache manager) (M.delete collection)
  where
    keep :: (Text, CollectionName, k) -> v -> Bool
    keep (_, c, _) _ = c /= collection

{- | Clear cached flow mappings for a specific database, and for every database
that depends on it: a mapping is built over the root's flow closure, so a
dependency that changes invalidates its dependents' tables as much as its own.

The merged flow/unit snapshots span every loaded DB, so a single-DB mutation
still invalidates them fully.
-}
clearMethodMappingCacheForDb :: DatabaseManager -> Text -> IO ()
clearMethodMappingCacheForDb manager dbName = atomically $ do
    loaded <- readTVar (dmLoadedDbs manager)
    let stale = dependentsClosure loaded dbName
        keep (dn, _, _) _ = not (S.member dn stale)
    modifyTVar' (dmMethodMappingCache manager) (M.filterWithKey keep)
    keepTables ((`S.notMember` stale) . tkDatabase) (dmMethodTablesCache manager)
    modifyTVar' (dmMethodMappingInflight manager) (M.filterWithKey keep)
    keepTables ((`S.notMember` stale) . tkDatabase) (dmMethodSetTablesCache manager)
    modifyTVar' (dmMethodIndexCache manager) (M.filterWithKey keep)
    modifyTVar' (dmFlowClosureCache manager) (M.filterWithKey (\dn _ -> not (S.member dn stale)))
    modifyTVar' (dmGapIndexCache manager) (M.filterWithKey (\dn _ -> not (S.member dn stale)))
    modifyTVar' (dmGapIndexAtValues manager) (M.filterWithKey (\dn _ -> not (S.member dn stale)))
    writeTVar (dmMergedFlowMetadataCache manager) M.empty
    writeTVar (dmMergedUnitConfigCache manager) Nothing

{- | A database and everything that reaches it through 'dbDependsOn',
transitively. The seen set is what makes a dependency cycle terminate.
-}
dependentsClosure :: Map Text LoadedDatabase -> Text -> S.Set Text
dependentsClosure loaded = go S.empty . pure
  where
    go :: S.Set Text -> [Text] -> S.Set Text
    go seen [] = seen
    go seen (name : rest)
        | S.member name seen = go seen rest
        | otherwise = go (S.insert name seen) (rest ++ directDependents name)

    directDependents :: Text -> [Text]
    directDependents name =
        [ other
        | (other, ld) <- M.toList loaded
        , name `elem` dbDependsOn (ldDatabase ld)
        ]

{- | Everything a manager is built out of, gathered by the discovery and
loading steps of 'initDatabaseManager' before any TVar exists.
-}
data ManagerSeed = ManagerSeed
    { msDatabases :: ![DatabaseConfig]
    , msMethods :: ![MethodConfig]
    , msRefData :: !RefDataSources
    , msCachePolicy :: !CachePolicy
    , msGeographies :: !(Map Text (Text, [Text]))
    , msChemSynonyms :: !ChemSynonyms
    , msSubstanceEdges :: ![SubstanceEdge]
    , msCasBindings :: !(Map NormName CASNumber)
    , msScoringSlots :: !(Maybe Int)
    , msFlowLists :: ![FlowListConfig]
    , msSoftware :: ![SoftwareConfig]
    }

-- | The four kinds of reference data, each configured plus whatever was uploaded.
data RefDataSources = RefDataSources
    { rdsFlowSynonyms :: ![RefDataConfig]
    , rdsCompartmentMaps :: ![RefDataConfig]
    , rdsUnitDefs :: ![RefDataConfig]
    , rdsEnergyDensities :: ![RefDataConfig]
    }

{- | Initialize database manager from config
Pre-loads databases with load=true at startup
Also discovers uploaded databases from uploads/ directory
-}
initDatabaseManager :: Config -> CachePolicy -> IO DatabaseManager
initDatabaseManager config cachePolicy = do
    databases <- discoverDatabases config
    methods <- discoverMethods config
    refData <- discoverRefDataSources config
    geographies <- loadGeographies (cfgGeographies config)
    chemSyns <- loadChemSynonymsOrEmpty (cfgChemSynonyms config)
    substanceEdges <- loadSubstanceEdges (cfgSubstanceEdges config)
    casBindings <- bindSubstanceCas substanceEdges
    manager <-
        newManager
            ManagerSeed
                { msDatabases = databases
                , msMethods = methods
                , msRefData = refData
                , msCachePolicy = cachePolicy
                , msGeographies = geographies
                , msChemSynonyms = chemSyns
                , msSubstanceEdges = substanceEdges
                , msCasBindings = casBindings
                , msScoringSlots = hcMaxConcurrentScoring =<< cfgHosting config
                , msFlowLists = cfgFlowLists config
                , msSoftware = cfgSoftware config
                }

    autoLoadRefDataSources manager refData
    forM_ (cfgFlowLists config) $ \list -> do
        present <- doesPathExist (flPath list)
        unless present $
            reportProgress Warning $
                "Flow list " <> T.unpack (flName list) <> ": no file at " <> flPath list <> "; an export naming it is refused until there is one"

    totalStart <- getCurrentTime
    loadAllDatabases manager databases
    loadConfiguredMethods manager config
    totalEnd <- getCurrentTime
    reportProgressWithTiming
        Info
        "Total startup loading time"
        (realToFrac (diffUTCTime totalEnd totalStart) :: Double)

    return manager

-- | Configured databases with their format detected, plus the uploaded ones.
discoverDatabases :: Config -> IO [DatabaseConfig]
discoverDatabases config = do
    configured <- forM (cfgDatabases config) $ \dbConfig -> do
        {- An archive that will not extract leaves the configuration pointing
        at it. Say so here, at boot, where an operator can act on it; the load
        itself refuses later with the same reason. -}
        resolved <- resolveDataPath (dcPath dbConfig)
        let resolvedPath = fromRight (dcPath dbConfig) resolved
        either (reportError . T.unpack) (const (pure ())) resolved
        format <- Upload.detectDatabaseFormat resolvedPath
        return dbConfig{dcPath = resolvedPath, dcFormat = Just format}
    -- Uploaded databases are self-describing, through their meta.toml
    uploaded <- discoverUploadedDatabases
    let combined = withSourcePatches (configured ++ uploaded)
    mapM_ (reportProgress Warning) (shadowedNames "database" dcName dcPath combined)
    onDisk <- readKept >>= either (\err -> M.empty <$ reportProgress Warning ("The dependencies the engine keeps do not read, so none is kept, and no change is written to them, until the file reads again: " <> T.unpack err)) pure
    let (kept, unsound) = standingKept onDisk combined
    mapM_ (reportProgress Warning) (unsound <> overriddenDeclarations kept combined)
    return (map (settleWith kept) combined)

-- | Configured method collections plus the uploaded ones.
discoverMethods :: Config -> IO [MethodConfig]
discoverMethods config = do
    combined <- (cfgMethods config ++) <$> discoverUploadedMethodConfigs
    mapM_ (reportProgress Warning) (shadowedMethods combined)
    return combined

-- | Configured reference data plus whatever sits under @uploads/<kind>/@.
discoverRefDataSources :: Config -> IO RefDataSources
discoverRefDataSources config =
    RefDataSources
        <$> withUploads "flow synonym" (cfgFlowSynonyms config) (refDataUploadsDir flowSynOps)
        <*> withUploads "compartment mapping" (cfgCompartmentMappings config) (refDataUploadsDir compMapOps)
        <*> withUploads "unit" (cfgUnits config) (refDataUploadsDir unitDefOps)
        <*> withUploads "energy density" (cfgEnergyDensities config) (refDataUploadsDir energyDensityOps)
  where
    withUploads :: String -> [RefDataConfig] -> IO FilePath -> IO [RefDataConfig]
    withUploads kind configured uploadsDir = do
        dir <- uploadsDir
        combined <- (configured ++) . snd . mapAccumL named (S.fromList (map rdName configured)) <$> discoverUploadedRefData dir
        mapM_ (reportProgress Warning) (shadowedNames (kind <> " source") rdName (describeSource . rdSource) combined)
        pure combined

    -- An upload whose name is taken goes by its folder, so that it does not
    -- replace the table that has the name.
    named :: S.Set Text -> RefDataConfig -> (S.Set Text, RefDataConfig)
    named taken rd = (S.insert name taken, rd{rdName = name})
      where
        name = case rdSource rd of
            FromFile csvPath | rdName rd `S.member` taken -> free (T.pack (takeFileName (takeDirectory csvPath)))
            _ -> rdName rd

        free :: Text -> Text
        free candidate
            | candidate `S.member` taken = free (candidate <> "-uploaded")
            | otherwise = candidate

{- | One warning per name held by more than one entry, naming the one that is
read and the ones that are not.

'newManager' indexes databases and reference sources by name, so a repeated one
keeps the last and drops the rest. The configuration refuses a repeated name,
but it only ever sees the configured half: what reaches these indexes is that
half concatenated with whatever the uploads directory holds, so an uploaded
directory named like a configured entry is all it takes to replace it. Which
one wins then follows from a concatenation order nothing states, and it used to
be said nowhere.
-}
shadowedNames :: String -> (a -> Text) -> (a -> String) -> [a] -> [String]
shadowedNames kind nameOf describe entries =
    [ "More than one "
        <> kind
        <> " named "
        <> T.unpack name
        <> "; reading "
        <> NE.last paths
        <> ", ignoring "
        <> intercalate ", " (NE.init paths)
    | (name, paths) <- Indexing.collisions [(nameOf e, describe e) | e <- entries]
    ]

{- | The same for method collections, which cannot be told which one is read,
because two registries answer and they disagree.

'dmAvailableMethods' is indexed like the others and keeps the last entry, so a
listing describes the uploaded collection. The boot load walks the configured
list instead and takes the active ones, and an uploaded collection is never
active, so what is actually scored with is the configured one. Under a repeated
name those are two different collections, and neither is simply ignored.
-}
shadowedMethods :: [MethodConfig] -> [String]
shadowedMethods mcs =
    [ "More than one method collection named "
        <> T.unpack name
        <> "; listed from "
        <> NE.last paths
        <> " and loaded from "
        <> NE.head paths
        <> ", so the name answers with two different collections"
    | (name, paths) <- Indexing.collisions [(mcName mc, describeMethodOrigin (mcOrigin mc)) | mc <- mcs]
    ]

{- | The location hierarchy this run scores against. Falling back to the
built-in hierarchy when a named file cannot be read would change every
regionalized score without anyone asking, so a failure leaves no hierarchy.
-}
loadGeographies :: Maybe FilePath -> IO (Map Text (Text, [Text]))
loadGeographies Nothing =
    -- No file named: the hierarchy the binary carries, whose failure to parse
    -- is reported as the defect of the build it is.
    case shippedTable of
        Right geos -> do
            reportProgress Info $ "Loaded " <> show (M.size geos) <> " built-in geographies"
            pure geos
        Left err -> do
            reportError $
                "Could not read "
                    <> T.unpack err
                    <> ": this binary was built wrong, running with no hierarchy"
            pure M.empty
loadGeographies (Just path) = do
    -- A configured file replaces the hierarchy, not the table reading places a
    -- name after a slash, which the binary carries whatever is configured.
    either (\err -> reportError ("Could not read " <> T.unpack err <> ": this binary was built wrong, and reads no place after a slash")) (const (pure ())) shippedTable
    parseGeographiesCSV path >>= \case
        Right geos -> do
            reportProgress Info $ "Loaded " <> show (M.size geos) <> " geographies from " <> path
            pure geos
        Left err -> do
            reportProgress Warning $
                "Could not load geographies from " <> T.unpack err <> " (running with no hierarchy)"
            pure M.empty

{- | The configured snapshot, or the names and formulas the binary carries
when none is configured: a flow search reads them, so @N2O@ finds a flow named
@Dinitrogen monoxide@ on an engine started with no configuration. A path that
names no file says so and falls back on the same list, rather than leaving a
search that finds less than an engine with no configuration at all.
-}
loadChemSynonymsOrEmpty :: Maybe FilePath -> IO ChemSynonyms
loadChemSynonymsOrEmpty Nothing = pure shippedChemSynonyms
loadChemSynonymsOrEmpty (Just path) = do
    exists <- doesFileExist path
    if not exists
        then do
            reportProgress Warning $ "No chem synonyms file at " <> path <> ", using the built-in list"
            pure shippedChemSynonyms
        else loadConfigured
  where
    loadConfigured =
        loadChemSynonyms path >>= \case
            Right cs -> pure cs
            Left err -> do
                reportProgress Warning $ "Could not load chem synonyms from " <> path <> ": " <> err
                pure emptyChemSynonyms

loadSubstanceEdges :: Maybe FilePath -> IO [SubstanceEdge]
loadSubstanceEdges Nothing = pure []
loadSubstanceEdges (Just path) = do
    isFile <- doesFileExist path
    if not isFile
        then do
            reportProgress Warning $ "Substance edges file not found: " <> path
            pure []
        else do
            raw <- BL.readFile path
            case parseSubstanceEdges (NormName . normalizeName) raw of
                Right es -> do
                    let idle = length (edgesWithoutEffect es)
                    when (idle > 0) $
                        reportProgress Warning $
                            path <> ": " <> show idle <> " of its rows change no result: only proxyfor rows, and sameas rows between a name and a cas, are used"
                    pure es
                Left err -> do
                    reportProgress Warning $ "Could not load substance edges from " <> path <> ": " <> T.unpack err
                    pure []

-- | The name-to-CAS bindings the edges imply, announcing every name bound twice.
bindSubstanceCas :: [SubstanceEdge] -> IO (Map NormName CASNumber)
bindSubstanceCas edges = do
    forM_ conflicts $ \(NormName n, (kept, ignored)) ->
        reportProgress Warning $
            "substance_edges.csv binds flow name '"
                <> T.unpack n
                <> "' to two CAS ("
                <> T.unpack (casText kept)
                <> " kept, "
                <> T.unpack (casText ignored)
                <> " ignored)"
    pure bindings
  where
    bindings :: Map NormName CASNumber
    conflicts :: [(NormName, (CASNumber, CASNumber))]
    (bindings, conflicts) = casBindingsFromEdges edges

-- | Every TVar a manager owns, empty, around the values it was seeded with.
newManager :: ManagerSeed -> IO DatabaseManager
newManager ManagerSeed{..} = do
    loadedDbsVar <- newTVarIO M.empty
    stagedDbsVar <- newTVarIO M.empty
    stagingDbsVar <- newTVarIO S.empty
    indexedDbsVar <- newTVarIO M.empty
    availableDbsVar <- newTVarIO $ M.fromList [(dcName dc, dc) | dc <- msDatabases]
    availableMethodsVar <- newTVarIO $ M.fromList [(mcName mc, mc) | mc <- msMethods]
    loadedMethodsVar <- newTVarIO M.empty
    availableFlowSynsVar <- byName (rdsFlowSynonyms msRefData)
    loadedFlowSynsVar <- newTVarIO M.empty
    availableCompMapsVar <- byName (rdsCompartmentMaps msRefData)
    loadedCompMapsVar <- newTVarIO M.empty
    availableUnitDefsVar <- byName (rdsUnitDefs msRefData)
    loadedUnitDefsVar <- newTVarIO M.empty
    availableEnergyDensitiesVar <- byName (rdsEnergyDensities msRefData)
    loadedEnergyDensitiesVar <- newTVarIO M.empty
    methodMappingCacheVar <- newTVarIO M.empty
    methodTablesCache <- newVersionedCache
    methodVocabularyCacheVar <- newTVarIO M.empty
    methodMappingInflightVar <- newTVarIO M.empty
    methodSetTablesCache <- newVersionedCache
    methodIndexCacheVar <- newTVarIO M.empty
    mergedFlowMetadataCacheVar <- newTVarIO M.empty
    mergedSynonymCacheVar <- newTVarIO Nothing
    mergedUnitConfigCacheVar <- newTVarIO Nothing
    flowClosureCacheVar <- newTVarIO M.empty
    gapIndexCacheVar <- newTVarIO M.empty
    gapIndexAtValuesVar <- newTVarIO M.empty
    scoringSlots <- traverse newQSem msScoringSlots
    methodEditLock <- newMVar ()
    dependencyLock <- newMVar ()
    scenarioLock <- newMVar ()
    factorisationLock <- newMVar ()
    acceptedTermsVar <- newTVarIO M.empty
    memoryUseVar <- newMVar Nothing
    return
        DatabaseManager
            { dmLoadedDbs = loadedDbsVar
            , dmStagedDbs = stagedDbsVar
            , dmStagingDbs = stagingDbsVar
            , dmIndexedDbs = indexedDbsVar
            , dmAvailableDbs = availableDbsVar
            , dmAvailableMethods = availableMethodsVar
            , dmLoadedMethods = loadedMethodsVar
            , dmAvailableFlowSyns = availableFlowSynsVar
            , dmLoadedFlowSyns = loadedFlowSynsVar
            , dmAvailableCompMaps = availableCompMapsVar
            , dmLoadedCompMaps = loadedCompMapsVar
            , dmAvailableUnitDefs = availableUnitDefsVar
            , dmLoadedUnitDefs = loadedUnitDefsVar
            , dmAvailableEnergyDensities = availableEnergyDensitiesVar
            , dmLoadedEnergyDensities = loadedEnergyDensitiesVar
            , dmCachePolicy = msCachePolicy
            , dmFlowLists = msFlowLists
            , dmSoftware = msSoftware
            , dmGeographies = msGeographies
            , dmLocationHierarchy = hierarchyFromGeographies msGeographies
            , dmMethodMappingCache = methodMappingCacheVar
            , dmMethodTablesCache = methodTablesCache
            , dmMethodVocabularyCache = methodVocabularyCacheVar
            , dmMethodMappingInflight = methodMappingInflightVar
            , dmMethodSetTablesCache = methodSetTablesCache
            , dmMethodIndexCache = methodIndexCacheVar
            , dmMemoryUse = memoryUseVar
            , dmChemSynonyms = msChemSynonyms
            , dmSubstanceEdges = msSubstanceEdges
            , dmCasBindings = msCasBindings
            , dmMergedFlowMetadataCache = mergedFlowMetadataCacheVar
            , dmMergedSynonymCache = mergedSynonymCacheVar
            , dmMergedUnitConfigCache = mergedUnitConfigCacheVar
            , dmFlowClosureCache = flowClosureCacheVar
            , dmGapIndexCache = gapIndexCacheVar
            , dmGapIndexAtValues = gapIndexAtValuesVar
            , dmScoringSlots = scoringSlots
            , dmFactorisationLock = factorisationLock
            , dmMethodEditLock = methodEditLock
            , dmDependencyLock = dependencyLock
            , dmScenarioLock = scenarioLock
            , dmAcceptedTerms = acceptedTermsVar
            }
  where
    byName :: [RefDataConfig] -> IO (TVar (Map Text RefDataConfig))
    byName rds = newTVarIO (M.fromList [(rdName rd, rd) | rd <- rds])

-- | An engine that holds a tried database in place of the loaded one, and that nobody else sees.
newtype Aside = Aside {asideManager :: DatabaseManager}

{- | A manager that holds this database under the name of a loaded one, to
compute with it before it is published, if it ever is. The databases, their
indexes and what is computed from them are its own, so the engine reads and
keeps nothing of the one tried. The rest is shared: the configurations, the
method collections, the reference data, the locks and the slots.

Every field is named, so that a new one is said to be one or the other.
-}
asideFor :: DatabaseManager -> Text -> LoadedDatabase -> IO Aside
asideFor manager dbName tried = do
    aside <- atomically $ do
        loadedDbs <- copied dmLoadedDbs
        indexedDbs <- copied dmIndexedDbs
        methodMappings <- copied dmMethodMappingCache
        methodTables <- ownTables (dmMethodTablesCache manager)
        vocabularies <- copied dmMethodVocabularyCache
        mappingsInflight <- newTVar M.empty
        methodSetTables <- ownTables (dmMethodSetTablesCache manager)
        methodIndexes <- copied dmMethodIndexCache
        flowMetadata <- copied dmMergedFlowMetadataCache
        synonyms <- copied dmMergedSynonymCache
        unitConfig <- copied dmMergedUnitConfigCache
        flowClosures <- copied dmFlowClosureCache
        gapIndexes <- copied dmGapIndexCache
        gapIndexesAtValues <- copied dmGapIndexAtValues
        pure
            DatabaseManager
                { dmLoadedDbs = loadedDbs
                , dmStagedDbs = dmStagedDbs manager
                , dmStagingDbs = dmStagingDbs manager
                , dmIndexedDbs = indexedDbs
                , dmAvailableDbs = dmAvailableDbs manager
                , dmAvailableMethods = dmAvailableMethods manager
                , dmLoadedMethods = dmLoadedMethods manager
                , dmAvailableFlowSyns = dmAvailableFlowSyns manager
                , dmLoadedFlowSyns = dmLoadedFlowSyns manager
                , dmAvailableCompMaps = dmAvailableCompMaps manager
                , dmLoadedCompMaps = dmLoadedCompMaps manager
                , dmAvailableUnitDefs = dmAvailableUnitDefs manager
                , dmLoadedUnitDefs = dmLoadedUnitDefs manager
                , dmAvailableEnergyDensities = dmAvailableEnergyDensities manager
                , dmLoadedEnergyDensities = dmLoadedEnergyDensities manager
                , dmCachePolicy = dmCachePolicy manager
                , dmFlowLists = dmFlowLists manager
                , dmSoftware = dmSoftware manager
                , dmGeographies = dmGeographies manager
                , dmLocationHierarchy = dmLocationHierarchy manager
                , dmMethodMappingCache = methodMappings
                , dmMethodTablesCache = methodTables
                , dmMethodVocabularyCache = vocabularies
                , dmMethodMappingInflight = mappingsInflight
                , dmMethodSetTablesCache = methodSetTables
                , dmMethodIndexCache = methodIndexes
                , dmMemoryUse = dmMemoryUse manager
                , dmChemSynonyms = dmChemSynonyms manager
                , dmSubstanceEdges = dmSubstanceEdges manager
                , dmCasBindings = dmCasBindings manager
                , dmMergedFlowMetadataCache = flowMetadata
                , dmMergedSynonymCache = synonyms
                , dmMergedUnitConfigCache = unitConfig
                , dmFlowClosureCache = flowClosures
                , dmGapIndexCache = gapIndexes
                , dmGapIndexAtValues = gapIndexesAtValues
                , dmScoringSlots = dmScoringSlots manager
                , dmFactorisationLock = dmFactorisationLock manager
                , dmMethodEditLock = dmMethodEditLock manager
                , dmDependencyLock = dmDependencyLock manager
                , dmScenarioLock = dmScenarioLock manager
                , dmAcceptedTerms = dmAcceptedTerms manager
                }
    atomically (publishLoaded aside dbName tried)
    clearMethodMappingCacheForDb aside dbName
    pure (Aside aside)
  where
    copied :: (DatabaseManager -> TVar a) -> STM (TVar a)
    copied field = newTVar =<< readTVar (field manager)

    -- What is being built is awaited by those who asked the engine for it, and by nobody here.
    ownTables :: VersionedCache k a -> STM (VersionedCache k a)
    ownTables cache = VersionedCache <$> (newTVar =<< readTVar (vcBuilt cache)) <*> newTVar M.empty

{- | Give a manager made by 'asideFor' the tables of a collection that the engine
has for the loaded database. Only the weights depend on its processes, and they
are summed again over the one tried. Nothing is given, and the answer is False,
when the two databases do not offer the factors the same flows: a flow the
tables do not know would count as zero.
-}
carryTables :: DatabaseManager -> Aside -> Text -> CollectionName -> IO Bool
carryTables manager (Aside aside) dbName collection = do
    held <- fmap ldDatabase <$> getDatabase manager dbName
    tried <- fmap ldDatabase <$> getDatabase aside dbName
    maybe (pure False) (uncurry carried) ((,) <$> held <*> tried)
  where
    carried :: Database -> Database -> IO Bool
    carried held tried = do
        sameSynonyms <- (==) <$> traverse identityOf (dbSynonymDB held) <*> traverse identityOf (dbSynonymDB tried)
        let same = sameSynonyms && sameFlows held tried
        when same $ do
            methods <- maybe [] mcMethods <$> getMethodCollection manager (unCollectionName collection)
            void (acrossCapabilities (carryOne held tried) methods)
        pure same

    sameFlows :: Database -> Database -> Bool
    sameFlows held tried =
        dbDependsOn held == dbDependsOn tried
            && dbUnits held == dbUnits tried
            && dbBioFlows held == dbBioFlows tried
            && flowsStatingPlace held == flowsStatingPlace tried

    carryOne :: Database -> Database -> Method -> IO ()
    carryOne held tried method = do
        tables <- mapMethodToTablesCached manager dbName collection held method
        basis <- matchBasis manager dbName collection held
        units <- getMergedUnitConfig manager
        version <- identityOf (dbBiosphereOrder tried)
        weighed <- Control.Exception.evaluate (fillRegionalActivityWeights units (mbUnits basis) (mbFlows basis) tried (dmLocationHierarchy manager) tables)
        let key = TablesKey{tkDatabase = dbName, tkCollection = collection, tkStanding = AsLoaded, tkMethods = methodId method}
        atomically (modifyTVar' (vcBuilt (dmMethodTablesCache aside)) (M.insert key (BuiltFrom version weighed)))

{- | Load the active reference data into the manager. Flow synonyms go through
their own binary cache, which is what keeps 161K pairs under a second instead
of fifteen.
-}
autoLoadRefDataSources :: DatabaseManager -> RefDataSources -> IO ()
autoLoadRefDataSources manager RefDataSources{..} = do
    reportProgress Info $
        "Loading reference data: "
            ++ show (length rdsUnitDefs)
            ++ " unit config(s), paths: "
            ++ unwords (map (describeSource . rdSource) rdsUnitDefs)
    autoLoadFlowSynonyms (dmLoadedFlowSyns manager) rdsFlowSynonyms
    autoLoadRefData compMapOps (dmLoadedCompMaps manager) rdsCompartmentMaps
    autoLoadRefData unitDefOps (dmLoadedUnitDefs manager) rdsUnitDefs
    autoLoadRefData energyDensityOps (dmLoadedEnergyDensities manager) rdsEnergyDensities

-- | Load every configured database, one dependency level at a time, in parallel.
loadAllDatabases :: DatabaseManager -> [DatabaseConfig] -> IO ()
loadAllDatabases manager allDbConfigs =
    case resolveLoadOrder configured of
        Left err -> reportError $ "Dependency resolution failed: " <> T.unpack err
        Right loadOrder -> do
            synonymDB <- getMergedSynonymDB manager
            warnReopenedBridges synonymDB
            unitConfig <- getMergedUnitConfig manager
            let levels = computeDepLevels configMap loadOrder
                dbsToLoad = configsNamed loadOrder
            reportProgress Info $
                "Loading "
                    ++ show (length dbsToLoad)
                    ++ " database(s) in "
                    ++ show (length levels)
                    ++ " dependency levels: "
                    ++ T.unpack (T.intercalate " → " [T.intercalate "," names | names <- levels])
            forM_ (zip [1 :: Int ..] levels) $ \(levelNum, levelNames) -> do
                let levelConfigs = configsNamed levelNames
                reportProgress Info $
                    "  Level "
                        ++ show levelNum
                        ++ ": loading "
                        ++ show (length levelConfigs)
                        ++ " database(s) in parallel"
                currentIndexedDbs <- readTVarIO (dmIndexedDbs manager)
                let level =
                        LoadLevel
                            { llSynonyms = synonymDB
                            , llUnitConfig = unitConfig
                            , llOtherIndexes = M.elems currentIndexedDbs
                            }
                mapConcurrently_ (loadOneDatabase manager level) levelConfigs
            {- An uploaded database a configured one was set to depend on is
            loaded the way any upload is, its journal and mapping with it; its
            dependents are relinked to it as it lands. -}
            loadedNow <- readTVarIO (dmLoadedDbs manager)
            configsNow <- readTVarIO (dmAvailableDbs manager)
            let uploadsNamed =
                    nubOrd
                        [ dep
                        | name <- M.keys loadedNow
                        , Just c <- [M.lookup name configsNow]
                        , dep <- dependsNames (dcDepends c)
                        , M.notMember dep loadedNow
                        , maybe False dcIsUploaded (M.lookup dep configsNow)
                        ]
            forM_ uploadsNamed $ \dep ->
                loadDatabase manager dep >>= either (reportError . (("  [FAIL] Failed to load " <> T.unpack dep <> ": ") <>) . T.unpack) (const (pure ()))
            loadedCount <- M.size <$> readTVarIO (dmLoadedDbs manager)
            reportProgress Info $ "Multi-database mode: " ++ show loadedCount ++ " database(s) loaded"
  where
    -- The order and levels are the configuration's: an upload is not read as files.
    configured :: [DatabaseConfig]
    configured = filter (not . dcIsUploaded) allDbConfigs

    configMap :: Map Text DatabaseConfig
    configMap = M.fromList [(dcName c, c) | c <- configured]

    configsNamed :: [Text] -> [DatabaseConfig]
    configsNamed names = [c | name <- names, Just c <- [M.lookup name configMap]]

-- | Load the method collections the config marks active.
loadConfiguredMethods :: DatabaseManager -> Config -> IO ()
loadConfiguredMethods manager config =
    forM_ (filter mcActive (cfgMethods config)) $ \mc ->
        loadConfiguredCollection (dmCachePolicy manager) mc >>= \case
            Left err ->
                reportError $
                    "  [FAIL] Failed to load method " <> T.unpack (mcName mc) <> ": " <> T.unpack err
            Right ((collection, patchStats), synonyms) -> do
                atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert (mcName mc) collection)
                reportProgress Info $
                    "  [OK] Loaded method: "
                        <> T.unpack (mcName mc)
                        <> " ("
                        <> show (length (mcMethods collection))
                        <> " impact categories)"
                warnZeroTouchPatches (mcName mc) patchStats
                warnUnknownGlobalMethods (mcName mc) collection
                registerSynonymCandidate manager (mcName mc) (SynonymOrigin ("Auto-extracted from " <> mcName mc)) synonyms

{- | Surface a 'global-methods' entry that matches no loaded method: the
de-regionalization is keyed by method name, so a typo or a renamed method
would otherwise be ignored in silence and the method would stay regionalized,
diverging from the reference.
-}
warnUnknownGlobalMethods :: Text -> MethodCollection -> IO ()
warnUnknownGlobalMethods name collection =
    unless (null unknownGlobals) $
        reportProgress Warning $
            "  [global-methods] collection "
                <> T.unpack name
                <> ": no method named "
                <> T.unpack (T.intercalate ", " unknownGlobals)
                <> ". These stay regionalized; check for a typo."
  where
    unknownGlobals :: [Text]
    unknownGlobals = filter (`S.notMember` knownMethodNames) (mcUnregionalized collection)

    knownMethodNames :: S.Set Text
    knownMethodNames = S.fromList (map methodName (mcMethods collection))

{- | What every database in one dependency level is loaded against. The indexes
are a snapshot taken when the level started, and deliberately so: reading
'dmIndexedDbs' per database instead would let each one see its siblings as they
land, and the cross-database links would differ from one startup to the next.
-}
data LoadLevel = LoadLevel
    { llSynonyms :: !SynonymDB
    , llUnitConfig :: !UnitConversion.UnitConfig
    , llOtherIndexes :: ![IndexedDatabase]
    }

{- | Whether a database read from its cache may link otherwise than its cache
says: on dependencies settled since it was written, or with inputs still
unresolved while a database it links to is loaded, which may have come to
supply them since (it failed to load then, or its files were replaced).
-}
cacheBehind :: Map Text DatabaseConfig -> [IndexedDatabase] -> [Text] -> LoadedDatabase -> Bool
cacheBehind configs indexes pinRead loaded =
    not (sameSet pinRead (dbDependsOn db))
        || ( unresolvedCount (dbLinkingStats db) > 0
                && any (\idb -> idbName idb /= dcName config && linksTo configs config (idbName idb)) indexes
           )
  where
    db :: Database
    db = ldDatabase loaded
    config :: DatabaseConfig
    config = fromMaybe (ldConfig loaded) (M.lookup (dcName (ldConfig loaded)) configs)

{- | Load a single database with per-database timing, then register it. It
links to the databases settled for it, or to every one of the level when none
are; a cache read on other dependencies than those is relinked within them.
-}
loadOneDatabase :: DatabaseManager -> LoadLevel -> DatabaseConfig -> IO ()
loadOneDatabase manager LoadLevel{..} dbConfig = withLogScope (dcName dbConfig) $ do
    dbStart <- getCurrentTime
    reportProgress Info $ "[STARTING] Loading database: " <> T.unpack (dcDisplayName dbConfig)
    configs <- readTVarIO (dmAvailableDbs manager)
    let config = fromMaybe dbConfig (M.lookup (dcName dbConfig) configs)
    result <-
        loadDatabaseFromConfigWithCrossDB
            config
            llSynonyms
            llUnitConfig
            (dmCachePolicy manager)
            (filter (linksTo configs config . idbName) llOtherIndexes)
            (dmLocationHierarchy manager)
    case result of
        Right (justRead, source) -> do
            (settled, pinRead) <- settleRead manager justRead
            -- Backfill empty bfCAS from the registry's name↔CAS edges before
            -- indexing, so a CAS-less source (e.g. a SimaPro export) still
            -- reaches the native CAS bridge.
            let loaded = settled{ldDatabase = enrichBioFlowCAS (CasValid <$> dmCasBindings manager) (ldDatabase settled)}
            atomically $ publishLoaded manager (dcName dbConfig) loaded
            configsNow <- readTVarIO (dmAvailableDbs manager)
            when (source == FromCache && cacheBehind configsNow llOtherIndexes pinRead loaded) $
                relinkWithin manager (dcName dbConfig) llOtherIndexes (Just pinRead) LoadedToo
                    >>= either (warnSelfRelinkFailed (dcName dbConfig)) (const (pure ()))
            dbEnd <- getCurrentTime
            let !dbDuration = realToFrac (diffUTCTime dbEnd dbStart) :: Double
            reportProgressWithTiming Info ("  [OK] Loaded: " <> T.unpack (dcDisplayName dbConfig)) dbDuration
            -- Auto-extract synonyms from biosphere flows
            let bioFlowDb = dbBioFlows (ldDatabase loaded)
                !pairs = extractFromEcoSpold2 bioFlowDb
            reportProgress Info (extractSummary bioFlowDb pairs)
            mapM_ (reportProgress Info) (sharedSynonymSummary (sharedFlowSynonyms [bioFlowDb]))
            {- A biosphere flow whose name carries a "/unit" suffix that
            'normalizeName' does not strip silently misses its CF (the SimaPro
            unit-in-name convention; e.g. a "/MJ" absent from 'unitSuffixes').
            Surface it so the fix, adding the unit to 'unitSuffixes', is
            visible. -}
            mapM_ (reportProgress Warning . unstrippedSuffixWarning) $
                M.toList $
                    uncoveredUnitSuffixes
                        (UnitConversion.isKnownUnit llUnitConfig)
                        (map bfName (M.elems bioFlowDb))
            autoCreateFlowSynonyms
                manager
                (dcName dbConfig)
                (SynonymOrigin ("Auto-extracted from " <> dcDisplayName dbConfig))
                pairs
        Left err ->
            reportError $ "  [FAIL] Failed to load " <> T.unpack (dcName dbConfig) <> ": " <> T.unpack err
  where
    extractSummary :: BioFlowDB -> [(Text, Text)] -> String
    extractSummary bioFlowDb pairs =
        "  [EXTRACT] "
            <> T.unpack (dcName dbConfig)
            <> ": "
            <> show (M.size bioFlowDb)
            <> " bio flows, "
            <> show (length [() | f <- M.elems bioFlowDb, not (M.null (bfSynonyms f))])
            <> " with synonyms, "
            <> show (length pairs)
            <> " pairs"

    -- A synonym flows of different names share matches none of them, which
    -- changes the coverage a method gets; say which, and between what.
    sharedSynonymSummary :: M.Map Text (S.Set Text) -> Maybe String
    sharedSynonymSummary shared
        | M.null shared = Nothing
        | otherwise =
            Just $
                "  [SYNONYMS] "
                    <> T.unpack (dcName dbConfig)
                    <> ": "
                    <> show (M.size shared)
                    <> " flow synonyms name flows of different names and are not matched on: "
                    <> T.unpack (T.intercalate "; " [syn <> " (" <> T.intercalate ", " (S.toList names) <> ")" | (syn, names) <- M.toList shared])

    unstrippedSuffixWarning :: (Text, [Text]) -> String
    unstrippedSuffixWarning (unit, egs) =
        "  [UNIT] "
            <> T.unpack (dcName dbConfig)
            <> ": flow-name suffix /"
            <> T.unpack unit
            <> " not stripped on "
            <> show (length egs)
            <> " flows (add \"/"
            <> T.unpack (T.toLower unit)
            <> "\" to unitSuffixes); e.g. "
            <> T.unpack (T.intercalate ", " (take 3 egs))

{- | Compute dependency levels from topo-sorted load order for parallel loading.
  Level 0 = no deps, level N = depends only on levels 0..N-1.
-}
computeDepLevels :: Map Text DatabaseConfig -> [Text] -> [[Text]]
computeDepLevels configMap loadOrder =
    let
        -- Compute level for each name: max(levels of deps) + 1, or 0 if no deps
        levelOf :: Map Text Int -> Text -> Int
        levelOf lvls name = case M.lookup name configMap of
            Nothing -> 0
            Just cfg -> case dependsNames (dcDepends cfg) of
                [] -> 0
                deps -> 1 + foldl' max 0 [M.findWithDefault 0 d lvls | d <- deps]
        -- Fold through topo-sorted order to assign levels
        levels' = foldl (\acc name -> M.insert name (levelOf acc name) acc) M.empty loadOrder
        -- Group by level
        maxLevel = foldl' max 0 (M.elems levels')
     in
        [[name | name <- loadOrder, M.findWithDefault 0 name levels' == lvl] | lvl <- [0 .. maxLevel]]

{- | Discover uploaded databases from uploads/ directory
Reads meta.toml from each subdirectory and converts to DatabaseConfig
-}
discoverUploadedDatabases :: IO [DatabaseConfig]
discoverUploadedDatabases = do
    uploads <- UploadedDB.discoverUploadedDatabases
    forM uploads $ \(slug, dirPath, meta) -> do
        reportProgress Info $ "Discovered uploaded database: " <> T.unpack slug
        -- Always detect format from actual files (old uploads may have "unknown");
        -- a database read from its journal has none.
        let dataDir = dirPath </> UploadedDB.umDataPath meta
        format <- case UploadedDB.umReading meta of
            FromJournal -> pure UploadedDB.UnknownFormat
            FromFiles _ -> Upload.detectDatabaseFormat dataDir
            ByModel _ -> Upload.detectDatabaseFormat dataDir
        return $ uploadMetaToConfig slug dirPath meta{UploadedDB.umFormat = format}

-- | Convert UploadMeta to DatabaseConfig
uploadMetaToConfig :: Text -> FilePath -> UploadedDB.UploadMeta -> DatabaseConfig
uploadMetaToConfig slug dirPath meta =
    DatabaseConfig
        { dcName = slug
        , dcDisplayName = UploadedDB.umDisplayName meta
        , -- Full path to data. An upload's path is relative to its home; a
          -- copy's is absolute (it names the source's files), and '</>'
          -- returns an absolute right operand as it is.
          dcPath = dirPath </> UploadedDB.umDataPath meta
        , dcDescription = UploadedDB.umDescription meta
        , dcLoad = False -- Never auto-load uploads
        , dcDefault = False
        , dcDepends = declaredDepends (UploadedDB.umDepends meta)
        , dcLocationAliases = M.empty
        , dcFormat = Just (UploadedDB.umFormat meta)
        , dcIsUploaded = True -- Discovered from uploads/ directory
        , dcDeletable = True
        , dcGeographyPolicy = GeoGlobal -- Uploads can't yet express policy; default to permissive
        , -- Read, never assumed: a parent or a child is rebuilt from this
          -- config at every restart, and a hardcoded reading here would hand
          -- it back divided the way its source declares under a name
          -- promising the opposite.
          dcReading = UploadedDB.umReading meta
        , -- A copy's or a derived database's come from its source, in 'withSourcePatches'.
          dcPatches = []
        , dcSource = UploadedDB.umSource meta
        , dcLicence = UploadedDB.umLicence meta
        , dcRelease = UploadedDB.umRelease meta
        , dcRequires = UploadedDB.umRequires meta
        , dcAdded = UploadedDB.umAdded meta
        }

{- | Settle a database's dependencies, under 'dmDependencyLock'. The file the
engine keeps is written first, from memory as it will be: a click it could not
record is refused, as a choice lost at the next restart would be. Then the
three configs the database is served from, listed, staged and loaded, move
together.
-}
recordDependencies :: DatabaseManager -> Text -> Dependencies -> IO (Either Text ())
recordDependencies manager dbName deps = withMVar (dmDependencyLock manager) $ \() -> do
    configs <- readTVarIO (dmAvailableDbs manager)
    written <- writeKept [] (M.elems (M.adjust (settledOn deps) dbName configs))
    forM_ written $ \() -> atomically (settleEverywhere manager dbName deps)
    pure written

{- | What linking found, recorded for a database nothing has settled, when it
found something. A click made meanwhile wins, the check and the record being
one step under the lock. A record that would close a loop between databases is
said and left out: the next start could load neither. One the file cannot take
is said, and kept in memory until the restart.
-}
recordFound :: DatabaseManager -> Text -> [Text] -> IO ()
recordFound _ _ [] = pure ()
recordFound manager dbName found = withMVar (dmDependencyLock manager) $ \() -> do
    configs <- readTVarIO (dmAvailableDbs manager)
    loops <- lefts <$> traverse (refuseLoop manager . DependencyEdit dbName) found
    case (dcDepends <$> M.lookup dbName configs, loops) of
        (Just Unsettled, []) -> do
            let deps = Settled Found found
            writeKept [] (M.elems (M.adjust (settledOn deps) dbName configs)) >>= either (reportProgress Warning . T.unpack . notKept) pure
            atomically (settleEverywhere manager dbName deps)
        (Just Unsettled, loop : _) -> reportProgress Warning $ "The dependencies linking found for " <> T.unpack dbName <> " are not kept: " <> T.unpack loop
        _ -> pure ()
  where
    notKept :: Text -> Text
    notKept err = "The dependencies linking found for " <> dbName <> " hold until the restart only: " <> err

-- | A config standing on these dependencies.
settledOn :: Dependencies -> DatabaseConfig -> DatabaseConfig
settledOn deps config = config{dcDepends = deps}

-- | Settle the dependencies of the listed, staged and loaded configs of a database together.
settleEverywhere :: DatabaseManager -> Text -> Dependencies -> STM ()
settleEverywhere manager dbName deps = do
    modifyTVar' (dmAvailableDbs manager) (M.adjust (settledOn deps) dbName)
    modifyTVar' (dmStagedDbs manager) (M.adjust (\st -> st{sdConfig = settledOn deps (sdConfig st)}) dbName)
    modifyTVar' (dmLoadedDbs manager) (M.adjust (\l -> l{ldConfig = settledOn deps (ldConfig l)}) dbName)

-- | The terms a database is served under, Nothing for a name the engine does not know.
databaseLicence :: DatabaseManager -> Text -> IO (Maybe Licence)
databaseLicence manager dbName = do
    configs <- readTVarIO (dmAvailableDbs manager)
    pure (licenceOf configs <$> M.lookup dbName configs)

{- | The databases the variants of this one were made from. One still there is
asked for its licence of the day. One that is gone keeps the licence recorded,
and so does one whose name another database has taken, here or on the engine
where a package was unpacked: the moment it was added tells them apart.
-}
copiedFrom :: M.Map Text DatabaseConfig -> [TakenFrom] -> [CopiedFrom]
copiedFrom configs sources =
    nub
        [ CopiedFrom name (maybe (taLicence one) (licenceOf configs) (stillThere one))
        | one <- sources
        , let DatabaseName name = taDatabase one
        ]
  where
    stillThere :: TakenFrom -> Maybe DatabaseConfig
    stillThere one =
        let DatabaseName name = taDatabase one
         in mfilter ((== taAdded one) . fmap addedText . dcAdded) (M.lookup name configs)

{- | Why a licence keeps a database from leaving the engine, as an export or a
package: its own, that of the original whose data it modifies, or that of a
database its variants were made from. A variant is a modified version of what
it was made from, so both permissions are asked of each of those.

A copy of a database written from an empty one counts as modified from the
start: its journal is all of its data, and once a package is unpacked elsewhere
nothing tells the changes made to the copy from those it came with.
-}
refusalToShare :: M.Map Text DatabaseConfig -> DatabaseConfig -> Modification -> [CopiedFrom] -> Maybe Text
refusalToShare configs config modification sources = asum (own : modified : map taken sources)
  where
    licence :: Licence
    licence = licenceOf configs config

    own, modified :: Maybe Text
    own = licenceRefusal Download (dcName config) licence
    modified = modificationOriginal modification >>= \original -> licenceRefusal ShareModified original licence

    taken :: CopiedFrom -> Maybe Text
    taken one = ((dcName config <> " holds variants made from " <> cfDatabase one <> ". ") <>) <$> sourceRefusal one

-- | Why the licence of a database keeps what was made from it on the engine.
sourceRefusal :: CopiedFrom -> Maybe Text
sourceRefusal (CopiedFrom name terms) = asum [licenceRefusal p name terms | p <- [Download, ShareModified]]

-- | The databases that the recipes of this one name.
sourcesHeld :: Database -> [TakenFrom]
sourcesHeld = concatMap rcTakenFrom . shRecipes . bookSheets . rsBook . dbRecipes

{- | 'sharingRefusal' of a package, which carries the history too: variants since
removed are still in it, with the amounts they were made of.
-}
packagingRefusal :: DatabaseManager -> Text -> IO (Either Text (Maybe Text))
packagingRefusal manager dbName = do
    refused <- sharingRefusal manager dbName
    maybe (fmap (asum . map removed) <$> sourcesEver) (pure . Right . Just) refused
  where
    sourcesEver :: IO (Either Text [CopiedFrom])
    sourcesEver = do
        configs <- readTVarIO (dmAvailableDbs manager)
        homes <- traverse editHome (foldMap (toList . journalsCarried configs) (M.lookup dbName configs))
        events <- traverse Journal.readJournal (catMaybes homes)
        pure (copiedFrom configs . foldMap recipeSources . Journal.recipeFilesWritten . concat <$> sequence events)

    removed :: CopiedFrom -> Maybe Text
    removed one = (("The history of " <> dbName <> " holds variants made from " <> cfDatabase one <> ", since removed. ") <>) <$> sourceRefusal one

-- | 'refusalToShare' of a database by its name, Nothing for one the engine does not know.
sharingRefusal :: DatabaseManager -> Text -> IO (Maybe Text)
sharingRefusal manager dbName = do
    configs <- readTVarIO (dmAvailableDbs manager)
    loaded <- getDatabase manager dbName
    fmap join . forM (M.lookup dbName configs) $ \config -> do
        modification <- databaseModification configs config
        pure (refusalToShare configs config modification (copiedFrom configs (foldMap (sourcesHeld . ldDatabase) loaded)))

{- | The terms a reader accepts before reading these databases: theirs, and
those of every database they depend on, since a computation on one reads the
others' data. A copy is held to its source's terms through 'licenceOf'.
-}
termsToAccept :: DatabaseManager -> [Text] -> IO [Terms]
termsToAccept manager names = do
    loaded <- readTVarIO (dmLoadedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    pure
        ( termsAsked
            [ (name, licenceOf configs config)
            | name <- concatMap (\n -> n : dependencyNames loaded n) names
            , Just config <- [M.lookup name configs]
            ]
        )

-- | The fingerprints of the terms a reader accepted through the MCP tool.
acceptedTerms :: DatabaseManager -> Maybe Text -> IO (S.Set Text)
acceptedTerms manager reader = M.findWithDefault S.empty reader <$> readTVarIO (dmAcceptedTerms manager)

-- | Record that a reader accepted these terms.
acceptTerms :: DatabaseManager -> Maybe Text -> [Terms] -> IO ()
acceptTerms manager reader terms =
    atomically (modifyTVar' (dmAcceptedTerms manager) (M.insertWith S.union reader (S.fromList (map termsFingerprint terms))))

{- | The databases whose licence refuses a permission. One reached as a
dependency of another is answered in one line, or not at all, rather than
read in detail.
-}
refusingDatabases :: DatabaseManager -> Permission -> IO (S.Set Text)
refusingDatabases manager permission = do
    configs <- readTVarIO (dmAvailableDbs manager)
    pure (M.keysSet (M.filter (\config -> not (granted (licenceOf configs config) permission)) configs))

-- | Why a setting of a database cannot be written through the engine.
data SettingRefusal
    = SettingUnknown Text
    | -- | It is written somewhere else: the configuration file, or the source a copy reads.
      SettingHeldElsewhere Text
    | -- | An upload whose meta.toml cannot be read, so nothing would survive a restart.
      SettingUnrecordable Text
    deriving (Show, Eq)

-- | One setting of an uploaded database, and where it is written.
data UploadSetting = UploadSetting
    { usNoun :: !Text
    -- ^ What it is called in a sentence: "licence", "release"
    , usHeldElsewhere :: !(DatabaseConfig -> Maybe Text)
    -- ^ Why an upload's setting is not the engine's to write, when another rule than the configuration file decides it
    , usMeta :: !(UploadedDB.UploadMeta -> UploadedDB.UploadMeta)
    , usConfig :: !(DatabaseConfig -> DatabaseConfig)
    }

{- | Write a setting of an uploaded database: its meta.toml first, as the
record a restart reads back, then the config the engine serves from.

A configured database takes its settings from the configuration file, which is
the operator's to write: set here, they would last until the next restart.
-}
writeUploadSetting :: DatabaseManager -> Text -> UploadSetting -> IO (Either SettingRefusal ())
writeUploadSetting manager dbName UploadSetting{..} = runExceptT $ do
    config <- ExceptT (maybe (Left (SettingUnknown ("Database not found: " <> dbName))) Right . M.lookup dbName <$> readTVarIO (dmAvailableDbs manager))
    maybe (pure ()) (throwE . SettingHeldElsewhere) (inConfigurationFile config <|> usHeldElsewhere config)
    uploadRoot <- liftIO ((</> T.unpack dbName) <$> UploadedDB.getDatabaseUploadsDir)
    meta <- withExceptT (\fault -> SettingUnrecordable (UploadedDB.metaFaultText uploadRoot fault <> "; the " <> usNoun <> " of " <> dbName <> " would be lost at the next restart")) (ExceptT (UploadedDB.readUploadMeta uploadRoot))
    liftIO $ do
        UploadedDB.writeUploadMeta uploadRoot (usMeta meta)
        -- A staged and a loaded database each keep the config they were made
        -- with, which MCP, the export and the setup read: all three move
        -- together. A load still running publishes the config it started
        -- with, so a setting written meanwhile reaches only the list until
        -- the database is loaded again.
        atomically $ do
            modifyTVar' (dmAvailableDbs manager) (M.adjust usConfig dbName)
            modifyTVar' (dmStagedDbs manager) (M.adjust (\s -> s{sdConfig = usConfig (sdConfig s)}) dbName)
            modifyTVar' (dmLoadedDbs manager) (M.adjust (\l -> l{ldConfig = usConfig (ldConfig l)}) dbName)
  where
    inConfigurationFile :: DatabaseConfig -> Maybe Text
    inConfigurationFile config
        | dcIsUploaded config = Nothing
        | otherwise = Just (dbName <> " is set in the configuration file, which is where its " <> usNoun <> " is written")

{- | Set the licence of an uploaded database. A copy is served under its
source's ('licenceOf'), so setting its own would change nothing it serves.
-}
setUploadLicence :: DatabaseManager -> Text -> Licence -> IO (Either SettingRefusal Licence)
setUploadLicence manager dbName terms =
    (terms <$)
        <$> writeUploadSetting
            manager
            dbName
            UploadSetting
                { usNoun = "licence"
                , usHeldElsewhere = readsSource
                , usMeta = \meta -> meta{UploadedDB.umLicence = terms}
                , usConfig = \c -> c{dcLicence = terms}
                }
  where
    readsSource :: DatabaseConfig -> Maybe Text
    readsSource config = (\source -> dbName <> " reads the files of " <> source <> " and is served under its licence") <$> dcSource config

{- | Declare, or clear, which published database an uploaded database is. A
copy declares its own: it is made to be changed, so it is the publisher's
release only when its owner says so.
-}
setUploadRelease :: DatabaseManager -> Text -> Maybe Release -> IO (Either SettingRefusal (Maybe Release))
setUploadRelease manager dbName release = do
    written <-
        writeUploadSetting
            manager
            dbName
            UploadSetting
                { usNoun = "release"
                , usHeldElsewhere = const Nothing
                , usMeta = \meta -> meta{UploadedDB.umRelease = release}
                , usConfig = \c -> c{dcRelease = release}
                }
    -- What a staged package may link to follows the releases declared, so the
    -- ones staged before this declaration are staged again when next asked.
    atomically $ modifyTVar' (dmStagedDbs manager) (M.filter (null . dcRequires . sdConfig))
    pure (release <$ written)

{- | Rename an uploaded database: the name it is shown under, not its slug. A
copy is named in its own meta.toml, so it is renamed apart from its source.
-}
setUploadDisplayName :: DatabaseManager -> Text -> DisplayName -> IO (Either SettingRefusal DisplayName)
setUploadDisplayName manager dbName name =
    (name <$)
        <$> writeUploadSetting
            manager
            dbName
            UploadSetting
                { usNoun = "name"
                , usHeldElsewhere = const Nothing
                , usMeta = \meta -> meta{UploadedDB.umDisplayName = displayNameText name}
                , usConfig = \c -> c{dcDisplayName = displayNameText name}
                }

{- | Describe an uploaded database, or clear its description with 'Nothing' or
a blank text, and answer with the description kept. A copy is described in its
own meta.toml, apart from its source.
-}
setUploadDescription :: DatabaseManager -> Text -> Maybe Text -> IO (Either SettingRefusal (Maybe Text))
setUploadDescription manager dbName sent =
    (description <$)
        <$> writeUploadSetting
            manager
            dbName
            UploadSetting
                { usNoun = "description"
                , usHeldElsewhere = const Nothing
                , usMeta = \meta -> meta{UploadedDB.umDescription = description}
                , usConfig = \c -> c{dcDescription = description}
                }
  where
    description = nonBlankText =<< sent

{- | Accept a database in place of a release an uploaded database requires.
Recorded like any setting; its staged links and its matrix cache are dropped,
so the next setup stages it again within what its requirements now admit.
A loaded one is refused: its links are those it was loaded with, and closing
it is what lets them change.
-}
acceptSubstitution :: DatabaseManager -> Text -> ReleaseSubstitution -> IO (Either SettingRefusal ())
acceptSubstitution manager dbName ReleaseSubstitution{..} = runExceptT $ do
    configs <- liftIO (readTVarIO (dmAvailableDbs manager))
    loaded <- liftIO (M.member dbName <$> readTVarIO (dmLoadedDbs manager))
    config <- maybe (throwE (SettingUnknown ("Database not found: " <> dbName))) pure (M.lookup dbName configs)
    unless (M.member subDatabase configs) $ throwE (SettingUnknown ("Database not found: " <> subDatabase))
    when loaded $ throwE (SettingHeldElsewhere (dbName <> " is loaded with the links it has: close it to accept another database in place of a release it requires"))
    requires <- either (throwE . SettingUnknown) pure (acceptSubstitute subRelease subDatabase config)
    ExceptT $
        writeUploadSetting
            manager
            dbName
            UploadSetting
                { usNoun = "accepted substitution"
                , usHeldElsewhere = const Nothing
                , usMeta = \meta -> meta{UploadedDB.umRequires = requires}
                , usConfig = \c -> c{dcRequires = requires}
                }
    -- Its staged links and its matrix cache were made against the release it no
    -- longer takes, and the cache would bring them back: both go.
    liftIO $ atomically $ modifyTVar' (dmStagedDbs manager) (M.delete dbName)
    liftIO $ deleteMatrixCache dbName (dcPath config)

{- | Discover uploaded methods from uploads/methods/ directory
Reads meta.toml from each subdirectory and converts to MethodConfig
| Convert a ScoringSetConfig to a ScoringSet
-}
configToScoringSet :: ScoringSetConfig -> ScoringSet
configToScoringSet ssc =
    ScoringSet
        { ssName = sscName ssc
        , ssUnit = sscUnit ssc
        , ssVariables = sscVariables ssc
        , ssComputed = sscComputed ssc
        , ssLabels = sscLabels ssc
        , ssNormalization = sscNormalization ssc
        , ssWeighting = sscWeighting ssc
        , ssScores = sscScores ssc
        , ssDisplayMultiplier = sscDisplayMultiplier ssc
        , ssUnits = M.empty
        , ssOrigin = DeclaredInConfig
        }

{- | Fold a 'MethodConfig's post-parse adjustments into a freshly parsed
collection: add the configured scoring sets after the ones read from the
method file, then apply the declarative CF patches ('Config.mcPatches').
Pure: reapplying the same config to the same source file always yields the
same result, so a reload never compounds a patch. Also returns, per patch,
how many CFs it touched (for the zero-touch warning at the call site).

Scores are reported by set name, so a configured set named like one read
from the file would hide it; the load stops and names it instead.
-}
applyMethodConfig :: MethodConfig -> MethodCollection -> Either Text (MethodCollection, [(Config.MethodPatch, Int)])
applyMethodConfig mc collection0 = do
    let configured = map configToScoringSet (Config.mcScoringSets mc)
        fromFile = Method.Types.mcScoringSets collection0
        clashes = [ssName s | s <- configured, ssName s `elem` map ssName fromFile]
        quoted = T.intercalate ", " . map (\n -> "'" <> n <> "'")
    unless (null clashes) $
        Left ("scoring set " <> quoted clashes <> " is declared in the configuration and also read from the method file; rename the configured one")
    pure (Method.Patch.applyMethodPatches (Config.mcPatches mc) collection0{Method.Types.mcScoringSets = fromFile <> configured, mcUnregionalized = Config.mcGlobalMethods mc})

-- | The names that two scoring sets carry.
repeated :: [ScoringSet] -> [Text]
repeated sets = M.keys (M.filter (> (1 :: Int)) (M.fromListWith (+) [(ssName s, 1) | s <- sets]))

{- | Load a collection and fold in what is added to its files: its
configuration for a collection the configuration declares, its journal for one
under @uploads/methods/@. Never both: a collection there has no configuration.
Gives the collection, how many factors each configured patch touched, and the
synonyms its flow definitions offer.
-}
loadConfiguredCollection :: CachePolicy -> MethodConfig -> IO (Either Text ((MethodCollection, [(Config.MethodPatch, Int)]), Maybe SynonymCandidate))
loadConfiguredCollection policy mc = case mcHome mc of
    Nothing -> (>>= adding (applyMethodConfig mc)) <$> loadMethodCollectionFromConfig policy mc
    Just home -> do
        parsed <- loadMethodCollectionFromConfig policy mc
        entries <- readEntries home
        pure (parsed >>= adding (\collection -> (,[]) <$> (replayMethodJournal collection =<< entries)))
  where
    adding :: (MethodCollection -> Either Text a) -> MethodRead -> Either Text (a, Maybe SynonymCandidate)
    adding add reading = (,mrSynonyms reading) <$> add (mrCollection reading)

{- | Surface a patch that matched no characterization factor: the selector is
almost certainly wrong (a typo'd category or flow name), and staying silent
would leave the collection scoring as if the patch were never declared.
-}
warnZeroTouchPatches :: Text -> [(Config.MethodPatch, Int)] -> IO ()
warnZeroTouchPatches collName stats =
    forM_ [p | (p, n) <- stats, n == 0] $ \patch ->
        reportProgress Warning $
            "  [patch] collection "
                <> T.unpack collName
                <> ": \""
                <> T.unpack (Method.Patch.describePatch patch)
                <> "\" touched 0 characterization factors. Check the selector."

discoverUploadedMethodConfigs :: IO [MethodConfig]
discoverUploadedMethodConfigs = do
    uploads <- UploadedDB.discoverUploadedMethods
    fmap catMaybes . forM uploads $ \(slug, dirPath, meta) -> do
        reportProgress Info $ "Discovered uploaded method: " <> T.unpack slug
        originOf dirPath meta >>= \case
            Left err -> Nothing <$ reportProgress Warning (dirPath <> ": " <> T.unpack err <> ", the collection is left out")
            Right (origin, format) ->
                pure . Just $
                    MethodConfig
                        { mcName = UploadedDB.umDisplayName meta
                        , mcOrigin = origin
                        , mcActive = False -- Never auto-load uploaded methods
                        , mcDefault = False
                        , mcHome = Just dirPath
                        , mcSource = UploadedDB.umSource meta
                        , mcDescription = UploadedDB.umDescription meta
                        , mcAdded = UploadedDB.umAdded meta
                        , mcFormat = format
                        , mcScoringSets = []
                        , mcGlobalMethods = []
                        , mcPatches = []
                        , mcPackageMethod = UploadedDB.umPackageMethod meta
                        }

{- | Where an uploaded collection's factors come from, and the format they are
in. An upload holds its own files, found inside its directory; a copy points
at its source's, or names the collection built into the engine it was taken
from; one read from its journal, or a copy of one, reads nothing else. The
format is read off the files rather than meta.toml: the file on disk may
predate method-aware detection, and can't drift this way.
-}
originOf :: FilePath -> UploadedDB.UploadMeta -> IO (Either Text (MethodOrigin, Maybe Text))
originOf dirPath meta
    | UploadedDB.umReading meta == FromJournal = pure (journalOrigin meta)
    | otherwise = case (UploadedDB.umBuiltIn meta, UploadedDB.umSource meta) of
        (Just name, _) ->
            pure $
                maybe
                    (Left ("no method collection named " <> name <> " is built into this engine"))
                    (\b -> Right (MethodBuiltIn b, Nothing))
                    (find ((== name) . builtinMethodName) builtinMethods)
        (Nothing, Just _) -> fromFiles (UploadedDB.umDataPath meta)
        -- One method of a package that lies outside this collection's home.
        (Nothing, Nothing) | Just _ <- UploadedDB.umPackageMethod meta -> fromFiles =<< canonicalizePath (dirPath </> UploadedDB.umDataPath meta)
        -- Find the actual method directory (e.g., ILCD/lciamethods/)
        (Nothing, Nothing) -> fromFiles =<< findMethodDirectory dirPath
  where
    -- A journal read alone and something else to read: two answers, so neither is taken.
    journalOrigin :: UploadedDB.UploadMeta -> Either Text (MethodOrigin, Maybe Text)
    journalOrigin m = case (UploadedDB.umBuiltIn m, UploadedDB.umDataPath m) of
        (Just name, _) -> Left ("it reads its journal alone, yet names the built-in collection " <> name)
        (Nothing, "") -> Right (MethodFromJournal, Nothing)
        (Nothing, path) -> Left ("it reads its journal alone, yet names the files " <> T.pack path)
    fromFiles :: FilePath -> IO (Either Text (MethodOrigin, Maybe Text))
    fromFiles methodDir = Right . (,) (MethodFromFile methodDir) . detectedFormatLabel <$> detectMethodFormat methodDir

-- | Get a database by name
getDatabase :: DatabaseManager -> Text -> IO (Maybe LoadedDatabase)
getDatabase manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    return $ M.lookup dbName loadedDbs

{- | Build a 'DepSolverLookup' backed by the manager's loaded-databases map.
Passed to 'SharedSolver.computeInventoryMatrixBatchWithDepsCached' so it can
recurse into cross-database suppliers.
-}
mkDepSolverLookup :: DatabaseManager -> SharedSolver.DepSolverLookup
mkDepSolverLookup manager depDbName = do
    m <- getDatabase manager depDbName
    pure $ fmap (\ld -> (ldDatabase ld, ldSharedSolver ld)) m

-- | List all databases with their status
listDatabases :: DatabaseManager -> IO [DatabaseStatus]
listDatabases manager = do
    availableDbs <- readTVarIO (dmAvailableDbs manager)
    loadedDbs <- readTVarIO (dmLoadedDbs manager)

    forM (M.toList availableDbs) $ \(name, config) ->
        databaseStatus manager availableDbs config (ldDatabase <$> M.lookup name loadedDbs)

{- | The status of a database, loaded or not, among those configured: its
linking, and its terms, which a copy takes from its source.
-}
databaseStatus :: DatabaseManager -> M.Map Text DatabaseConfig -> DatabaseConfig -> Maybe Database -> IO DatabaseStatus
databaseStatus manager configs config loaded = do
    status <- maybe (pure Unloaded) (loadStatusOf manager (dcName config)) loaded
    modification <- databaseModification configs config
    offer <- packageOffer configs config
    arrival <- arrivalAt config
    sources <- traverse (traverse evaluate . copiedFrom configs . sourcesHeld) loaded
    -- Built now: left for later, it would hold an unloaded database in memory.
    pure $!
        DatabaseStatus
            { dsName = dcName config
            , dsDisplayName = dcDisplayName config
            , dsDescription = dcDescription config
            , dsLoadAtStartup = dcLoad config
            , dsStatus = status
            , dsIsUploaded = dcIsUploaded config
            , dsPath = T.pack (dcPath config)
            , dsFormat = dcFormat config
            , dsActivityCount = maybe 0 (V.length . dbActivities) loaded
            , dsDependsOn = dependsNames (dcDepends config)
            , dsAllocation = readingKey (dcReading config)
            , dsSystemModel = modelTitle <$> modelOf (dcReading config)
            , dsSource = dcSource config
            , dsLicence = licenceOf configs config
            , dsCopiedFrom = sources
            , dsSharingRefusal = refusalToShare configs config modification (fold sources)
            , dsRelease = dcRelease config
            , dsModification = modification
            , dsPackage = offer
            , dsAdded = dcAdded config
            , dsArrival = arrival
            }

{- | Resolve a database path: if it's an archive, extract it first.
Extracts to "{archivePath}.d/" and finds the actual data directory inside.
Plain files/directories pass through unchanged.

'Left' when a path naming an archive could not be extracted. Handing the
archive path back instead, as this used to, sent every caller on to report
whatever it made of a @.zip@: no supported database files found, from the
database loader, and a diagnosis reconstructed from the extension, in the
method loader.
-}
resolveDataPath :: FilePath -> IO (Either Text FilePath)
resolveDataPath path =
    -- A directory, a missing path, or a plain file goes through unchanged, and
    -- the caller reports whatever is wrong with it.
    archiveExtraction path >>= maybe (pure (Right path)) (extractAndFind path)
  where
    extractAndFind :: FilePath -> FilePath -> IO (Either Text FilePath)
    extractAndFind archive extractDir = do
        alreadyExtracted <- hasContent extractDir
        if alreadyExtracted
            then do
                reportProgress Info $ "Using cached extraction: " <> extractDir
                Right <$> Upload.findDataDirectory extractDir
            else do
                createDirectoryIfMissing True extractDir
                reportProgress Info $ "Extracting archive: " <> archive
                result <- either (Left . T.pack . show) id <$> try @SomeException (Upload.extractArchiveFile archive extractDir)
                case result of
                    -- What was unpacked before the refusal would otherwise be
                    -- taken for a finished extraction on the next start.
                    Left err -> do
                        removeDirectoryRecursive extractDir
                        pure . Left $
                            "Archive could not be extracted: " <> T.pack archive <> ": " <> err
                    Right () -> do
                        reportProgress Info "Extraction complete"
                        Right <$> Upload.findDataDirectory extractDir

    -- A directory that exists and holds at least one entry.
    hasContent :: FilePath -> IO Bool
    hasContent dir = do
        exists <- doesDirectoryExist dir
        if exists then not . null <$> listDirectory dir else return False

{- | Read a path that may name an archive, extracting it into a directory of its
own that is removed once read. Unlike 'resolveDataPath', which keeps an
extraction beside the archive for the next start, nothing is written beside
the file: a file the operator replaces is read anew, two reads at once never
see each other's half-written extraction, and a read-only directory serves.
-}
withExtracted :: FilePath -> (FilePath -> IO (Either Text a)) -> IO (Either Text a)
withExtracted path body =
    archiveExtraction path >>= \case
        Nothing -> body path
        Just _ -> withSystemTempDirectory "volca-extract" $ \dir -> do
            extracted <- either (Left . T.pack . show) id <$> try @SomeException (Upload.extractArchiveFile path dir)
            case extracted of
                Left err -> pure (Left ("Archive could not be extracted: " <> T.pack path <> ": " <> err))
                Right () -> body =<< Upload.findDataDirectory dir

-- | The directory a path is extracted to, when it names an archive file.
archiveExtraction :: FilePath -> IO (Maybe FilePath)
archiveExtraction path = do
    isFile <- doesFileExist path
    pure $
        if isFile && map toLower (takeExtension path) `elem` Upload.archiveExtensions
            then Just (path ++ ".d")
            else Nothing

-- | Load a database from its configuration with cross-database linking support
loadDatabaseFromConfigWithCrossDB ::
    DatabaseConfig ->
    SynonymDB ->
    UnitConversion.UnitConfig ->
    CachePolicy ->
    [IndexedDatabase] -> -- Pre-built indexes from other databases for cross-DB linking
    M.Map Location [Location] -> -- Location hierarchy (empty = no hierarchy)
    IO (Either Text (LoadedDatabase, LoadSource))
loadDatabaseFromConfigWithCrossDB dbConfig synonymDB unitConfig cachePolicy otherIndexes locationHier = do
    let sourcePath = dcPath dbConfig
    reportProgress Info $ "Loading database from: " <> sourcePath
    dbResult <-
        loadDatabaseRawWithCrossDB
            RawLoad
                { rlDbName = dcName dbConfig
                , rlInputs = buildInputsOf unitConfig dbConfig
                , rlSourcePath = sourcePath
                , rlCachePolicy = cachePolicy
                , rlSynonymDB = synonymDB
                , rlOtherIndexes = otherIndexes
                , rlLocationHierarchy = locationHier
                , rlGeographyPolicy = dcGeographyPolicy dbConfig
                }

    case dbResult of
        Left err -> return $ Left err
        Right (dbRaw, source) -> do
            -- Initialize runtime fields (synonym DB and flow name index)
            let database = BM25.addBM25Index (initializeRuntimeFields dbRaw synonymDB)
            sharedSolver <- solverFor (dcName dbConfig) database

            return $
                Right
                    ( LoadedDatabase
                        { ldDatabase = database
                        , ldSharedSolver = sharedSolver
                        , ldConfig = dbConfig
                        , ldSupplierMapping = Nothing
                        }
                    , source
                    )

{- | The extension whose file inside a source directory the loader is handed,
for the formats that name one file rather than a tree (a CSV export, a
workbook). 'Nothing' means hand over the directory.
-}
dataFileExtension :: Upload.DatabaseFormat -> Maybe String
dataFileExtension fmt = case fmt of
    Upload.SimaProCSV -> Just ".csv"
    Upload.BrightwayExcel -> Just ".xlsx"
    Upload.EcoSpold1 -> Nothing
    Upload.EcoSpold2 -> Nothing
    Upload.ILCDProcess -> Nothing
    Upload.OpenLcaPackage -> Nothing
    Upload.OpenLcaImpactCategory -> Nothing
    Upload.ColumnarCSV -> Nothing
    Upload.UnknownFormat -> Nothing

{- | How a refusal names what it would have accepted. Derived from the
format type rather than written out, so a format added there cannot go missing
from the sentence a user reads.
-}
supportedSourceFormats :: Text
supportedSourceFormats =
    T.intercalate ", " (mapMaybe label [minBound .. maxBound])
  where
    label :: Upload.DatabaseFormat -> Maybe Text
    label f = case f of
        Upload.EcoSpold2 -> Just "EcoSpold v2 (.spold)"
        Upload.EcoSpold1 -> Just "EcoSpold v1 (.xml)"
        Upload.SimaProCSV -> Just "SimaPro CSV (.csv)"
        Upload.BrightwayExcel -> Just "Brightway Excel (.xlsx)"
        Upload.OpenLcaPackage -> Just "openLCA package (openlca.json)"
        Upload.ILCDProcess -> Just "ILCD"
        -- Methods, not databases.
        Upload.OpenLcaImpactCategory -> Nothing
        Upload.ColumnarCSV -> Nothing
        Upload.UnknownFormat -> Nothing

-- | Files in a directory carrying the given (lowercased) extension.
findFilesWithExtension :: String -> FilePath -> IO [FilePath]
findFilesWithExtension ext path = do
    entries <- Upload.sourceEntries path
    let candidates = [path </> f | f <- entries, map toLower (takeExtension f) == ext]
    -- A directory named "exports.csv" carries the extension and is not a file;
    -- handing it to a parser is a crash where a refusal belongs.
    filterM doesFileExist candidates

{- | The path to hand the loader: the file itself when the source already is
one, otherwise the single file of this format inside the directory. A file is
of this format when the detector says so of it alone, so the file loaded is
the one that made the directory pass for that format, not a table beside it.

A refusal names the format and extension it looked for rather than saying "no
CSV", so a workbook source that holds no workbook does not report a missing CSV.
-}
narrowToDataFile :: Upload.DatabaseFormat -> FilePath -> IO (Either Text FilePath)
narrowToDataFile fmt path = case dataFileExtension fmt of
    Nothing -> pure (Right path)
    Just ext ->
        doesFileExist path >>= \isFile ->
            if isFile
                then pure (Right path)
                else do
                    found <- filterM (fmap (== fmt) . Upload.detectDatabaseFormat) =<< findFilesWithExtension ext path
                    case found of
                        [] -> pure $ Left ("No " <> Upload.formatDisplayText fmt <> " (" <> T.pack ext <> ") file found in: " <> T.pack path)
                        [f] -> pure (Right f)
                        (f : rest) -> do
                            -- listDirectory is unordered, so which one this is
                            -- can differ between two machines. Say so rather
                            -- than let a reload quietly read a different file.
                            reportProgress Warning $
                                "Several "
                                    <> ext
                                    <> " files in "
                                    <> path
                                    <> "; loading "
                                    <> f
                                    <> " and ignoring "
                                    <> show (length rest)
                                    <> " other(s)"
                            pure (Right f)

{- | Everything one raw load reads. Nine values whose positional signature
needed a comment per parameter to be readable at all.
-}
data RawLoad = RawLoad
    { rlDbName :: !Text
    , rlInputs :: !BuildInputs
    , rlSourcePath :: !FilePath
    -- ^ Unresolved: the matrix cache is co-located with it.
    , rlCachePolicy :: !CachePolicy
    , rlSynonymDB :: !SynonymDB
    , rlOtherIndexes :: ![IndexedDatabase]
    -- ^ Pre-built indexes of the databases this one may link against.
    , rlLocationHierarchy :: !(M.Map Location [Location])
    -- ^ Empty means no hierarchy: nothing falls back to the built-in one.
    , rlGeographyPolicy :: !GeographyPolicy
    }

{- | Load raw database from a configured source path, with cross-database linking.

The cache lives next to @sourcePath@ (see 'Loader.matrixCacheFile').
We probe it first using the unresolved @sourcePath@, so a deployment that ships
only the cache (no source archive on disk) still loads, as long as the cache
was built under the unit table and location aliases in force: one that was not
is refused like a stale one, and with no source to read the load fails. On
cache miss/stale we 'resolveDataPath' and parse, saving a fresh cache on
success.
-}
loadDatabaseRawWithCrossDB ::
    RawLoad ->
    IO (Either Text (Database, LoadSource))
loadDatabaseRawWithCrossDB RawLoad{..} = do
    mCachedDb <- case rlCachePolicy of
        NoCache -> return Nothing
        ReadCache -> Loader.loadCachedDatabaseWithMatrices rlDbName rlSourcePath rlInputs
        UseCache -> Loader.loadCachedDatabaseWithMatrices rlDbName rlSourcePath rlInputs
    {- A cache that reads is the database as it was last linked: what it
    could link to since is the relink's to find, never a second reading of the
    sources. -}
    case mCachedDb of
        Just db -> do
            Loader.reportCrossDBLinkingStats (Loader.demandsOnce (dbBlocks db) (toSimpleDatabase db)) (dbLinkingStats db)
            return $ Right (db, FromCache)
        Nothing -> rebuildFromSource
  where
    -- Cache miss: now we need the source. Resolve the archive if any.
    rebuildFromSource :: IO (Either Text (Database, LoadSource))
    rebuildFromSource = resolveDataPath rlSourcePath >>= either (pure . Left) fromPath

    fromPath :: FilePath -> IO (Either Text (Database, LoadSource))
    fromPath path = do
        isFile <- doesFileExist path
        isDir <- doesDirectoryExist path
        if not isFile && not isDir
            then return $ Left $ "Source path does not exist: " <> T.pack rlSourcePath
            else do
                format <- Upload.detectDatabaseFormat path
                case format of
                    -- A CSV export and a workbook each name one file, where the
                    -- other formats name a directory; the parsing itself, and
                    -- the pass over the dependencies, are Loader's business for
                    -- all of them alike.
                    Upload.SimaProCSV -> narrowToDataFile format path >>= either (pure . Left) loadStructured
                    Upload.BrightwayExcel -> narrowToDataFile format path >>= either (pure . Left) loadStructured
                    Upload.EcoSpold2 -> loadStructured path
                    Upload.EcoSpold1 -> loadStructured path
                    Upload.OpenLcaPackage -> loadStructured path
                    Upload.ILCDProcess -> loadStructured path
                    Upload.OpenLcaImpactCategory -> noDatabase path
                    Upload.ColumnarCSV -> noDatabase path
                    Upload.UnknownFormat -> noDatabase path

    noDatabase :: FilePath -> IO (Either Text (Database, LoadSource))
    noDatabase path =
        return $
            Left $
                "No supported database files found in: "
                    <> T.pack path
                    <> ". Supported formats: "
                    <> supportedSourceFormats

    loadStructured :: FilePath -> IO (Either Text (Database, LoadSource))
    loadStructured path = do
        loadResult <-
            Loader.loadDatabaseWithCrossDBLinking
                rlInputs
                rlOtherIndexes
                rlSynonymDB
                rlLocationHierarchy
                rlGeographyPolicy
                path
        case loadResult of
            Left err -> return $ Left err
            Right (simpleDb, stats) -> do
                dbResult <-
                    buildDatabaseWithMatrices rlInputs simpleDb
                case dbResult of
                    Left err -> return $ Left err
                    Right db -> do
                        let depDbs = M.keys (crossDBBySource stats)
                            kept = linksInto depDbs stats
                            dbWithLinks =
                                db
                                    { dbCrossDBLinks = cdlLinks kept
                                    , dbDependsOn = depDbs
                                    , dbLinkingStats = kept
                                    }
                        when (rlCachePolicy == UseCache) $
                            Loader.saveCachedDatabaseWithMatrices rlDbName rlSourcePath dbWithLinks
                        return $ Right (dbWithLinks, FromSource)

-- | Load a single database without auto-loading dependencies
loadDatabaseSingle :: DatabaseManager -> Text -> IO (Either Text LoadedDatabase)
loadDatabaseSingle manager dbName = do
    -- Check if already staged -> try to finalize, or clear stale staged entry
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    case M.lookup dbName stagedDbs of
        Just staged
            -- Same readiness gate as finalize itself, so the shortcut and the
            -- gate can't disagree
            | isNothing (notReadyReason (dcReading (sdConfig staged)) (stagedLinkCounts staged)) -> do
                -- Its links were counted while its dependencies were there: they must still be.
                configs <- readTVarIO (dmAvailableDbs manager)
                loadedNames <- M.keysSet <$> readTVarIO (dmLoadedDbs manager)
                case unmetRequirements configs loadedNames (stagedPin staged) of
                    [] -> finalizeDatabase manager dbName
                    unmet -> pure (Left (T.unwords unmet))
            | otherwise -> do
                -- Cannot finalize: clear the staged entry and load from config,
                -- on the dependencies settled for it, or against what is
                -- loaded when none are.
                atomically $ modifyTVar' (dmStagedDbs manager) (M.delete dbName)
                loadDatabaseSingleFromConfig manager dbName
        Nothing -> loadDatabaseSingleFromConfig manager dbName

{- | How a database that has just been loaded got here. These are what the
work after the load turns on, and the combination a cache-hit flag and a
replayed flag could spell together - read from a cache and replayed over - does
not exist: a cache hit already holds its edits.
-}
data LoadOrigin
    = CacheHit
    | Parsed
    | Replayed
    | -- | Divided from its parent in memory, its own edits replayed over it
      FromParent
    | -- | Built empty, its journal replayed over it
      JournalOnly
    deriving (Eq)

{- | Where the raw loader got the database. 'FromCache' means it came out of
the matrix cache as it stood, so cross-database linking was NOT run against
the indexes the caller passed; 'FromSource' means it was.
-}
data LoadSource = FromCache | FromSource
    deriving (Eq, Show)

{- | Whether a load may read and write the matrix cache. 'NoCache' is what
@--no-cache@ asks for, and what a database whose journal runs ahead of its
cache gets whatever the flag says. 'ReadCache' reads a cache and saves none:
it is what a database with a journal gets, since what its files give lacks the
journal until the replay.
-}
data CachePolicy = UseCache | ReadCache | NoCache
    deriving (Eq, Show)

{- | On a fresh parse 'loadDatabaseRawWithCrossDB' already ran linking against
the current indexes, so a follow-up relink is guaranteed no-op work. A cache
hit carries links computed against a previous dependency set, possibly stale
versions of the same names, so it needs one to converge; and a replay clears
the cross-database links exactly as an edit does, so it needs the same.
-}
needsSelfRelink :: LoadOrigin -> Bool
needsSelfRelink origin = case origin of
    CacheHit -> True
    Parsed -> False
    Replayed -> True
    FromParent -> True
    JournalOnly -> True

-- | Load a database from config (not staged).
loadDatabaseSingleFromConfig :: DatabaseManager -> Text -> IO (Either Text LoadedDatabase)
loadDatabaseSingleFromConfig manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    -- Already loaded is a success, not work to do.
    maybe (runExceptT loadFromConfig) (pure . Right) (M.lookup dbName loadedDbs)
  where
    loadFromConfig :: ExceptT Text IO LoadedDatabase
    loadFromConfig = do
        availableDbs <- liftIO $ readTVarIO (dmAvailableDbs manager)
        dbConfig <-
            except $ maybe (Left ("Database not found: " <> dbName)) Right (M.lookup dbName availableDbs)
        -- Checked here, where a dependency loaded for another passes too, not only the database asked for.
        loadedNames <- liftIO $ M.keysSet <$> readTVarIO (dmLoadedDbs manager)
        case unmetRequirements availableDbs loadedNames dbConfig of
            [] -> pure ()
            unmet -> throwE (T.unwords unmet)
        liftIO $ reportProgress Info $ "[STARTING] Loading database: " <> T.unpack (dcDisplayName dbConfig)
        synonymDB <- liftIO $ getMergedSynonymDB manager
        liftIO $ warnReopenedBridges synonymDB
        ReadForLoad{..} <- parseOrReplay dbConfig synonymDB
        mapping <- liftIO $ storedSupplierMapping manager dbConfig
        let loaded = rlLoaded{ldSupplierMapping = mapping}
        liftIO $ publish loaded rlOrigin rlPinRead
        -- What callers get is the database as the relink left it.
        liftIO $ fromMaybe loaded . M.lookup dbName <$> readTVarIO (dmLoadedDbs manager)

    {- A cache saved before the last edit was journalled would come back
    without it, so that case reads the sources again and the journal is
    replayed over them. A cache hit already holds the edits (its stamp says
    so); a fresh parse holds only what the author uploaded. -}
    parseOrReplay :: DatabaseConfig -> SynonymDB -> ExceptT Text IO ReadForLoad
    parseOrReplay dbConfig synonymDB = do
        configs <- liftIO $ readTVarIO (dmAvailableDbs manager)
        case (dcReading dbConfig, parentOf configs dbConfig) of
            (FromFiles _, _) -> fromFiles configs dbConfig synonymDB
            (ByModel model, Just parentName) -> fromParent dbConfig synonymDB parentName model
            (ByModel _, Nothing) -> throwE (dbName <> " is divided by a system model, and none of its sources is a parent read under none")
            (FromJournal, _) -> fromJournal dbConfig synonymDB

    {- Nothing to read: the database starts empty and its journal writes it.
    shortcut: never read from the cache its edits save, so the whole journal
    is replayed at every load; read that cache when replays show in load times. -}
    fromJournal :: DatabaseConfig -> SynonymDB -> ExceptT Text IO ReadForLoad
    fromJournal dbConfig synonymDB = do
        unitConfig <- liftIO $ getMergedUnitConfig manager
        empty <- ExceptT (emptyJournalDatabase unitConfig)
        (db, solver) <- liftIO $ withRuntime dbName synonymDB empty
        (settled, pinRead) <- liftIO $ settleRead manager LoadedDatabase{ldDatabase = db, ldSharedSolver = solver, ldConfig = dbConfig, ldSupplierMapping = Nothing}
        (edited, _) <- ExceptT (replayEdits manager dbConfig settled)
        pure (ReadForLoad edited JournalOnly pinRead)

    {- The parent is loaded as it stands, its journal replayed, so what was
    edited on it reaches the child.
    shortcut: a child is never cached and is divided again at every load;
    cache it under its parent's journal stamp when that shows in load times. -}
    fromParent :: DatabaseConfig -> SynonymDB -> Text -> SystemModel -> ExceptT Text IO ReadForLoad
    fromParent dbConfig synonymDB parentName model = do
        (parent, _) <- ExceptT (loadDatabase manager parentName)
        unitConfig <- liftIO $ getMergedUnitConfig manager
        liftIO $ reportProgress Info $ "Dividing " <> T.unpack dbName <> " from its parent " <> T.unpack parentName
        child <- ExceptT (Child.childOf unitConfig model (ldDatabase parent))
        (db, solver) <- liftIO $ withRuntime dbName synonymDB child
        (settled, pinRead) <- liftIO $ settleRead manager LoadedDatabase{ldDatabase = db, ldSharedSolver = solver, ldConfig = dbConfig, ldSupplierMapping = Nothing}
        (edited, _) <- ExceptT (replayEdits manager dbConfig settled)
        pure (ReadForLoad edited FromParent pinRead)

    fromFiles :: M.Map Text DatabaseConfig -> DatabaseConfig -> SynonymDB -> ExceptT Text IO ReadForLoad
    fromFiles configs dbConfig synonymDB = do
        currentIndexedDbs <- liftIO $ readTVarIO (dmIndexedDbs manager)
        unitConfig <- liftIO $ getMergedUnitConfig manager
        cachePolicy <- liftIO $ journalCachePolicy (dmCachePolicy manager) dbConfig
        eitherResult <-
            liftIO $
                try $
                    loadDatabaseFromConfigWithCrossDB
                        dbConfig
                        synonymDB
                        unitConfig
                        cachePolicy
                        (filter (linksTo configs dbConfig . idbName) (M.elems currentIndexedDbs))
                        (dmLocationHierarchy manager)
        (justRead, source) <- except $ case eitherResult of
            Left (ex :: SomeException) -> Left $ "Exception loading database: " <> T.pack (show ex)
            Right result -> result
        (settled, pinRead) <- liftIO $ settleRead manager justRead
        case source of
            FromCache -> pure (ReadForLoad settled CacheHit pinRead)
            FromSource -> (\(edited, origin) -> ReadForLoad edited origin pinRead) <$> ExceptT (replayEdits manager dbConfig settled)

    {- The pin read is what the cache holds: when the settled one differs, the
    relink rewrites the cache, even when no link changes. -}
    publish :: LoadedDatabase -> LoadOrigin -> [Text] -> IO ()
    publish loaded origin pinRead = do
        let dbConfig = ldConfig loaded
        atomically $
            publishLoaded manager dbName loaded
        clearMethodMappingCacheForDb manager dbName
        reportProgress Info $ "  [OK] Loaded:" <> T.unpack (dcDisplayName dbConfig)
        -- Auto-extract synonyms from biosphere flows
        autoCreateFlowSynonyms
            manager
            dbName
            (SynonymOrigin ("Auto-extracted from " <> dcDisplayName dbConfig))
            (extractFromEcoSpold2 (dbBioFlows (ldDatabase loaded)))
        -- A fresh parse linked without the mapping, so one held means relinking;
        -- so does a pin settled since the cache was written.
        when (needsSelfRelink origin || isJust (ldSupplierMapping loaded) || not (sameSet pinRead (dbDependsOn (ldDatabase loaded)))) $
            readTVarIO (dmIndexedDbs manager)
                >>= \indexes ->
                    relinkWithin manager dbName (M.elems indexes) (Just pinRead) LoadedToo
                        >>= either (warnSelfRelinkFailed dbName) (const (pure ()))
        relinkDependents manager dbName
        {- Cache what the journal produced, so the next load does not replay
        it, and stamp the cache with the journal it holds. The stamp goes
        last: a cache that is not stamped is read again from source. -}
        when (origin == Replayed) $ recordReplayedCache manager dbConfig

{- | A database read for a load: on the dependencies settled for it, and those
it was read with, which its cache holds.
-}
data ReadForLoad = ReadForLoad
    { rlLoaded :: !LoadedDatabase
    , rlOrigin :: !LoadOrigin
    , rlPinRead :: ![Text]
    }

{- | A database just read, on the dependencies settled for it, before any
journal is replayed over it, since the replay finds its suppliers there. One
nothing has settled records what it was read with, if anything: a parse found
it against the databases loaded, and a cache from before the dependencies were
kept holds what it was last linked to. Also the pin it was read with.
-}
settleRead :: DatabaseManager -> LoadedDatabase -> IO (LoadedDatabase, [Text])
settleRead manager loaded = do
    let name = dcName (ldConfig loaded)
        pinRead = dbDependsOn (ldDatabase loaded)
    recordFound manager name pinRead
    deps <- maybe Unsettled dcDepends . M.lookup name <$> readTVarIO (dmAvailableDbs manager)
    pure (standingOn deps loaded, pinRead)

-- | A loaded database on settled dependencies; as it was read while unsettled.
standingOn :: Dependencies -> LoadedDatabase -> LoadedDatabase
standingOn Unsettled loaded = loaded
standingOn deps@(Settled _ names) loaded =
    loaded{ldDatabase = (ldDatabase loaded){dbDependsOn = names}, ldConfig = settledOn deps (ldConfig loaded)}

-- | The dependencies a database stands on now: loaded, or staged, as a dependency edit leaves it.
standingDependencies :: Map Text LoadedDatabase -> Map Text StagedDatabase -> Text -> Maybe [Text]
standingDependencies loadedDbs stagedDbs dbName =
    (dbDependsOn . ldDatabase <$> M.lookup dbName loadedDbs) <|> (sdSelectedDeps <$> M.lookup dbName stagedDbs)

{- | A self-relink that failed wrote nothing, and the caller carries on: what
was loaded is usable, its cross-database links are just not converged.
-}
warnSelfRelinkFailed :: Text -> Text -> IO ()
warnSelfRelinkFailed dbName err =
    reportProgress Warning $
        "Self-relink of " <> T.unpack dbName <> " failed: " <> T.unpack err

{- | Where a database with a home keeps the mapping it was last relinked with:
the file as it was sent, read again at every load.
-}
supplierMappingPath :: FilePath -> FilePath
supplierMappingPath home = home </> Upload.supplierMappingFile

{- | The mapping a database's home holds, read under the unit table now in
force. One that no longer reads (a conversion the table now contradicts) is
said and left out: the database loads, without the links that mapping made.
-}
storedSupplierMapping :: DatabaseManager -> DatabaseConfig -> IO (Maybe SupplierMapping)
storedSupplierMapping manager dbConfig =
    editHome dbConfig >>= \case
        Nothing -> pure Nothing
        Just home -> do
            let path = supplierMappingPath home
            present <- doesFileExist path
            if not present
                then pure Nothing
                else do
                    units <- getMergedUnitConfig manager
                    bytes <- BS.readFile path
                    let notUtf8 decodeErr = "not valid UTF-8 (" <> T.pack (show decodeErr) <> ")"
                    case first notUtf8 (TE.decodeUtf8' bytes) >>= readSupplierMapping units of
                        Right mapping -> pure (Just mapping)
                        Left err -> do
                            reportProgress Warning $
                                "The relink mapping kept in "
                                    <> path
                                    <> " no longer reads ("
                                    <> T.unpack err
                                    <> "); "
                                    <> T.unpack (dcName dbConfig)
                                    <> " loads without the links it made. Relink it with a corrected mapping."
                            pure Nothing

-- | Keep a database's mapping in its home, for the next load. One without a home keeps it in memory only.
storeSupplierMapping :: DatabaseManager -> Text -> SupplierMapping -> IO ()
storeSupplierMapping manager dbName mapping = do
    availableDbs <- readTVarIO (dmAvailableDbs manager)
    home <- maybe (pure Nothing) editHome (M.lookup dbName availableDbs)
    forM_ home $ \dir -> do
        createDirectoryIfMissing True dir
        BS.writeFile (supplierMappingPath dir) (TE.encodeUtf8 (smCsv mapping))

{- | Where a database keeps its edits, or 'Nothing' for one the engine only
reads from its configuration and never writes.

An upload and a copy both keep theirs in the upload directory named after
them, beside the @meta.toml@ that describes them. For a copy that directory is
the only thing it owns, since its data is the source's.
-}
editHome :: DatabaseConfig -> IO (Maybe FilePath)
editHome dbConfig
    | not (dcIsUploaded dbConfig) = pure Nothing
    | otherwise = do
        uploadsDir <- UploadedDB.getDatabaseUploadsDir
        pure (Just (uploadsDir </> T.unpack (dcName dbConfig)))

{- | How a database's data differs from the files it reads: the journals it
carries, and a division other than that of the database owning the files, found
at the end of its chain of sources. A copy of a re-divided database reads its
files under its source's key, which is still not the files' own.
-}
databaseModification :: M.Map Text DatabaseConfig -> DatabaseConfig -> IO Modification
databaseModification configs config = do
    edited <- or <$> traverse (maybe (pure False) Journal.journalHasEntries <=< editHome) (journalsCarried configs config)
    let reallocated = dcReading (filesOwner configs config) /= dcReading config
    pure
        Modification
            { modificationEdited = edited
            , modificationReallocated = reallocated
            , modificationOriginal = if edited || reallocated then originalOf configs config else Nothing
            }

{- | The database whose data this one's are, by name, at the end of its chain
of sources: none for a database written from an empty one, whose journal is
all of it. A copy of that one has it as its original, and keeps it by the name
its chain recorded once it is deleted: the copy carries a snapshot of its
journal, and its data are still the original's.
-}
originalOf :: M.Map Text DatabaseConfig -> DatabaseConfig -> Maybe Text
originalOf configs config = case dcSource owner of
    Just deleted -> Just deleted
    Nothing
        | dcReading owner == FromJournal && dcName owner == dcName config -> Nothing
        | otherwise -> Just (dcName owner)
  where
    owner :: DatabaseConfig
    owner = filesOwner configs config

{- | Whether an upload holds work its files do not: edits, its own or those it
carries from a parent, a division other than its files', or a relink mapping.
A database read from its journal has no file at all: its journal is all of it.
-}
moreThanItsFiles :: DatabaseManager -> DatabaseConfig -> IO Bool
moreThanItsFiles manager config = do
    configs <- readTVarIO (dmAvailableDbs manager)
    modification <- databaseModification configs config
    mapped <- maybe (pure False) (doesFileExist . supplierMappingPath) =<< editHome config
    pure (dcReading config == FromJournal || modificationEdited modification || modificationReallocated modification || mapped)

-- | What a request substituted, and the parameter sets it scored at.
data Asked = Asked
    { askedSubstitutions :: [Substitution]
    , askedParameterSets :: [[ParameterValue]]
    }

{- | What a score rests on: the databases it read, the database asked first,
the collection, and what the request asked. Reads the journals along the
databases' chains of sources and the collection's; 'basisOf' says the rest.
-}
scoreBasis :: DatabaseManager -> [Text] -> CollectionName -> Asked -> IO ScoreBasis
scoreBasis manager names (CollectionName collection) asked = do
    configs <- readTVarIO (dmAvailableDbs manager)
    methodConfigs <- readTVarIO (dmAvailableMethods manager)
    journaled <- filterM (journalHasLines configs) (nubOrd (map dcName (concatMap (toList . journalsCarried configs) (mapMaybe (`M.lookup` configs) names))))
    methodEdited <- case mcHome =<< M.lookup collection methodConfigs of
        Nothing -> pure False
        -- A journal that cannot be read refuses the collection's load, so it scores nothing to say so of.
        Just home -> either (const True) (any (changesScores . mlOp . jeOp)) <$> readEntries home
    let (databases, methods) = basisOf (BasisSources configs (S.fromList journaled) methodConfigs methodEdited) names collection
    pure
        ScoreBasis
            { sbEngine = engineVersion
            , sbDatabases = databases
            , sbMethods = methods
            , sbSubstitutions = askedSubstitutions asked
            , sbParameterSets = askedParameterSets asked
            }
  where
    journalHasLines :: M.Map Text DatabaseConfig -> Text -> IO Bool
    journalHasLines configs name = case M.lookup name configs of
        Nothing -> pure False
        Just config -> maybe (pure False) Journal.journalHasEntries =<< editHome config

-- | What a solved score rests on: the databases its solution reached, the one asked first.
solutionBasis :: DatabaseManager -> SharedSolver.CrossDBSolution -> CollectionName -> Asked -> IO ScoreBasis
solutionBasis manager sol = scoreBasis manager (map SharedSolver.reachedName (NE.toList (SharedSolver.csScalings sol)))

-- | The databases a score of one of this database's activities may read: itself, then its dependencies, loaded ones only.
databasesRead :: DatabaseManager -> Text -> IO [Text]
databasesRead manager dbName = (dbName :) . (`dependencyNames` dbName) <$> readTVarIO (dmLoadedDbs manager)

-- | What 'basisOf' reads: the configurations, and what the journals say.
data BasisSources = BasisSources
    { srcDatabases :: M.Map Text DatabaseConfig
    , srcJournaled :: S.Set Text
    -- ^ The databases whose own journal records a change.
    , srcCollections :: M.Map Text MethodConfig
    , srcCollectionEdited :: Bool
    -- ^ Whether the collection's journal changes a score.
    }

{- | The databases and the collection a score read. A name the engine no
longer configures is left out, having no configuration to tell.
-}
basisOf :: BasisSources -> [Text] -> Text -> ([BasisDatabase], BasisMethods)
basisOf (BasisSources configs journaled methodConfigs methodEdited) names collection =
    (map basisDatabase (mapMaybe (`M.lookup` configs) (nubOrd names)), methods)
  where
    basisDatabase :: DatabaseConfig -> BasisDatabase
    basisDatabase config =
        let owner = filesOwner configs config
         in BasisDatabase
                { bdName = dcName config
                , bdRelease = listToMaybe (mapMaybe (dcRelease <=< (`M.lookup` configs)) (sourceChain configs (dcName config)))
                , bdReadsFilesOf = if dcName owner == dcName config then Nothing else Just (dcName owner)
                , bdEdited = any ((`S.member` journaled) . dcName) (journalsCarried configs config)
                , bdReallocated = dcReading owner /= dcReading config
                , bdPatched = not (null (dcPatches config))
                }
    methodConfig :: Maybe MethodConfig
    methodConfig = M.lookup collection methodConfigs
    methods :: BasisMethods
    methods =
        BasisMethods
            { bmCollection = collection
            , bmCopyOf = if original == collection then Nothing else Just original
            , bmModified = methodEdited || any (\c -> not (null (mcPatches c)) || not (null (mcGlobalMethods c))) methodConfig
            }
    -- Bounded by the number of collections, so a cycle written by hand ends.
    original :: Text
    original = go (M.size methodConfigs) collection
    go :: Int -> Text -> Text
    go fuel name = case mcSource =<< M.lookup name methodConfigs of
        Just source | fuel > 0 -> go (fuel - 1) source
        _ -> name

{- | The database whose files this one reads, at the end of its chain of
sources: itself, for one that owns its files.
-}
filesOwner :: M.Map Text DatabaseConfig -> DatabaseConfig -> DatabaseConfig
filesOwner configs = go (M.size configs)
  where
    -- Bounded by the number of databases, so a cycle written by hand ends.
    go :: Int -> DatabaseConfig -> DatabaseConfig
    go fuel current
        | fuel > 0 = maybe current (go (fuel - 1)) (dcSource current >>= (`M.lookup` configs))
        | otherwise = current

{- | Where a database's saved scenarios are kept, given its home: a journal of
their own ("Database.Scenarios"), apart from the database's.
-}
scenariosHome :: FilePath -> FilePath
scenariosHome home = home </> "scenarios"

{- | How a database's journal lets its matrix cache be used, under the policy
the engine runs with.

The cache holds the database after its edits, which is what keeps every load
from replaying them. It is only trustworthy while it can say which journal it
was built from, so a cache whose stamp does not match the journal is not used
at all: the sources are read again and the journal replayed over them.

A stamp that matches lets the cache be read, and nothing more. When the cache
is missing or no longer reads, what the files give lacks the journal until the
replay: saved at that point, under a stamp that says the journal is in it, it
would be what the next load takes if the replay is refused or cut short.
-}
journalCachePolicy :: CachePolicy -> DatabaseConfig -> IO CachePolicy
journalCachePolicy NoCache _ = pure NoCache
journalCachePolicy policy dbConfig =
    editHome dbConfig >>= \case
        Nothing -> pure policy
        Just home -> do
            current <- Journal.journalStamp home
            applied <- Journal.readAppliedStamp home
            edited <- Journal.journalHasEntries home
            pure $ case (current == applied, edited) of
                (False, _) -> NoCache
                (True, True) -> ReadCache
                (True, False) -> policy

{- | Replay a database's edits over the sources just parsed, returning whether
there were any.

Everything the author was told had happened lives in the journal, so a failure
here refuses the load rather than handing back a database that quietly
disagrees with its own record. The dependencies are the ones the database
stands on, as for an edit made while it is loaded, because a supplier an edit
points at may live in one of them.
-}
replayEdits :: DatabaseManager -> DatabaseConfig -> LoadedDatabase -> IO (Either Text (LoadedDatabase, LoadOrigin))
replayEdits manager dbConfig loaded =
    editHome dbConfig >>= \case
        Nothing -> pure (Right (loaded, Parsed))
        Just home ->
            Journal.readJournal home >>= \case
                Left err -> pure (Left (dcName dbConfig <> ": " <> err))
                Right [] -> pure (Right (loaded, Parsed))
                Right events -> do
                    loadedDbs <- readTVarIO (dmLoadedDbs manager)
                    unitConfig <- getMergedUnitConfig manager
                    synonymDB <- getMergedSynonymDB manager
                    let deps = [ldDatabase ld | name <- dbDependsOn (ldDatabase loaded), Just ld <- [M.lookup name loadedDbs]]
                        ctx = editingContext unitConfig (ldDatabase loaded) deps
                    reportProgress Info $
                        "Replaying " <> show (length events) <> " recorded edit(s) of " <> T.unpack (dcName dbConfig)
                    case Journal.replayJournal ctx events of
                        Left err -> pure (Left (dcName dbConfig <> ": " <> err))
                        Right edited -> do
                            (db, solver) <- withRuntime (dcName dbConfig) synonymDB edited
                            pure (Right (loaded{ldDatabase = db, ldSharedSolver = solver}, Replayed))

{- | What a database read from its journal is before the journal is replayed:
no process, no flow, no unit. Its lines are an author's, who writes every
amount as a quantity taken or given, so an input reaching a treatment whose
reference is negative is a demand, as in a database read from EcoSpold 1.
-}
emptyJournalDatabase :: UnitConversion.UnitConfig -> IO (Either Text Database)
emptyJournalDatabase unitConfig =
    buildDatabaseWithMatrices
        (Loader.defaultBuildInputs unitConfig)
        SimpleDatabase
            { sdbActivities = M.empty
            , sdbTechFlows = M.empty
            , sdbBioFlows = M.empty
            , sdbWasteFlows = M.empty
            , sdbUnits = M.empty
            , sdbDocumentation = noDocumentation
            , sdbParameters = M.empty
            , sdbProductSystems = []
            , sdbReferenceConvention = PositiveReferences
            }

{- | A database a rebuild handed back, with what the rebuild resets made again:
the runtime indexes, and the solver, since every matrix row moved.
-}
withRuntime :: Text -> SynonymDB -> Database -> IO (Database, SharedSolver)
withRuntime dbName synonymDB rebuilt = do
    let db = BM25.addBM25Index (initializeRuntimeFields rebuilt synonymDB)
    solver <- solverFor dbName db
    pure (db, solver)

{- | The databases whose journals a database's data carry: the parent it is
divided from, then itself. A child divides its parent as the engine holds it,
journal replayed, and keeps no copy of that journal; an edit of the parent is
refused while a child is loaded, so a loaded child carries all of it. A copy
copies its source's journal, and a parent read again from the files reads none
of its source's.
-}
journalsCarried :: M.Map Text DatabaseConfig -> DatabaseConfig -> Carried DatabaseConfig
journalsCarried configs config = Carried (parentOf configs config >>= (`M.lookup` configs)) config

{- | The parent a database is divided from: the nearest one up its chain of
sources read under @none@, when the database itself is divided by a model.

A database read under @declared@ reads its files instead. The shares it applies
are the files' own, per exchange where a source states them, and the parent
keeps only one share per product.
-}
parentOf :: M.Map Text DatabaseConfig -> DatabaseConfig -> Maybe Text
parentOf configs config = case dcReading config of
    ByModel _ -> find readWhole (drop 1 (sourceChain configs (dcName config)))
    FromFiles _ -> Nothing
    FromJournal -> Nothing
  where
    readWhole :: Text -> Bool
    readWhole name = (dcReading <$> M.lookup name configs) == Just (FromFiles ReadWhole)

{- | A child's system model, with each exception and the processes it takes
from the parent as now loaded: the parent's edits since the child was divided
show in what a rule takes.
-}
systemModelOf :: DatabaseManager -> Text -> IO (Either Text ModelOnParent)
systemModelOf manager dbName = do
    configs <- readTVarIO (dmAvailableDbs manager)
    case M.lookup dbName configs of
        Nothing -> pure (Left ("Database not found: " <> dbName))
        Just config -> case dcReading config of
            ByModel model -> fmap fst <$> modelOnParent manager configs config model
            FromFiles _ -> pure (Left (dbName <> " is read from its files, not divided from a parent by a system model"))
            FromJournal -> pure (Left (dbName <> " is written by its journal, not divided from a parent by a system model"))

{- | The row of a child's delivery sheet for one of its processes, with the
parent it names: Nothing for a database read from its files, or a process its
model left as the parent has it. Left when the model cannot be read against
the parent as now loaded, for every process alike: the parent unloaded, or
edited so that a process the model names is gone. A parent unloaded since is
not loaded again for it: reading a page is no reason to spend minutes loading
a database.
-}
processTraced :: DatabaseManager -> LoadedDatabase -> (UUID, UUID) -> IO (Either Text (Maybe (DatabaseConfig, Traced)))
processTraced manager ld key = do
    configs <- readTVarIO (dmAvailableDbs manager)
    case dcReading (ldConfig ld) of
        FromFiles _ -> pure (Right Nothing)
        FromJournal -> pure (Right Nothing)
        ByModel model ->
            fmap (\(onParent, parent) -> (ldConfig parent,) <$> find ((== key) . trProcess) (traceOf onParent (ldDatabase parent) (ldDatabase ld)))
                <$> modelOnParent manager configs (ldConfig ld) model

-- | A child's model read against its loaded parent, and that parent.
modelOnParent :: DatabaseManager -> M.Map Text DatabaseConfig -> DatabaseConfig -> SystemModel -> IO (Either Text (ModelOnParent, LoadedDatabase))
modelOnParent manager configs config model = case parentOf configs config of
    Nothing -> pure (Left (dcName config <> " is divided by a system model, and none of its sources is a parent read under none"))
    Just parentName ->
        getDatabase manager parentName <&> \case
            Nothing -> Left ("the parent " <> parentName <> " of " <> dcName config <> " is not loaded")
            Just parent -> either (Left . T.intercalate "; " . NE.toList) (Right . (,parent)) (takenProcesses model (ldDatabase parent))

{- | What a loaded database was made from, as its package names it: a child,
its parent, model and the trace of each process back to the parent's blocks;
any other database, its own sources and the journal of its changes.
-}
madeFrom :: DatabaseManager -> LoadedDatabase -> IO (Either Text MadeFrom)
madeFrom manager ld = runExceptT $ do
    configs <- liftIO $ readTVarIO (dmAvailableDbs manager)
    case dcReading config of
        FromFiles _ -> ReadFrom <$> ExceptT (sourcesIdentity configs config)
        FromJournal -> ReadFrom <$> liftIO (journalIdentity config)
        ByModel model -> do
            -- The parent may have been unloaded since the child was divided: loaded again, it is the one the child was divided from.
            mapM_ (ExceptT . loadDatabase manager) (parentOf configs config)
            (onParent, parent) <- ExceptT (modelOnParent manager configs config model)
            parentIdentity <- ExceptT (sourcesIdentity configs (ldConfig parent))
            journal <- liftIO (journalDigest config)
            pure $
                DividedFrom
                    Division
                        { dvParent = dcDisplayName (ldConfig parent)
                        , dvParentIdentity = parentIdentity
                        , dvJournal = journal
                        , dvModel = model
                        , dvEngine = engineVersion
                        , dvMade = (\(AddedAt at) -> at) <$> dcAdded config
                        , dvTrace = traceOf onParent (ldDatabase parent) (ldDatabase ld)
                        }
  where
    config :: DatabaseConfig
    config = ldConfig ld

{- | A database read from files, by digest: the files of the database owning
them, the patches its configuration applies, its own journal, and how it
reads their shares. Sources no longer on disk, as when only the cache was
shipped, are refused by name: the package could not say what it was read from.

The patches are digested as the engine reads them: they are declared in a
configuration, and no text of them is kept to digest instead.
-}
sourcesIdentity :: M.Map Text DatabaseConfig -> DatabaseConfig -> IO (Either Text Identity)
sourcesIdentity configs config = do
    let path = dcPath (filesOwner configs config)
    present <- (||) <$> doesFileExist path <*> doesDirectoryExist path
    if not present
        then pure (Left ("The sources of " <> dcName config <> " are not on disk (" <> T.pack path <> "): its package names them by their digest."))
        else do
            files <- sourcesDigest path
            journal <- journalDigest config
            pure $
                Right
                    Identity
                        { idFiles = files
                        , idPatches = patchesDigest config
                        , idJournal = journal
                        , idReading = allocationKeyText (readingKey (dcReading config))
                        }

{- | A database read from its journal, by digest: no file, so the files' digest
is that of nothing, and the journal that writes all of it.
-}
journalIdentity :: DatabaseConfig -> IO Identity
journalIdentity config = do
    journal <- journalDigest config
    pure
        Identity
            { idFiles = textDigest ""
            , idPatches = Nothing
            , idJournal = journal
            , idReading = allocationKeyText (readingKey (dcReading config))
            }

{- | This engine, as a package or a score names it: its version and the commit
it was built from.
-}
engineVersion :: Text
engineVersion = T.pack (Version.version <> " (" <> Version.gitHash <> ")")

-- | What a database's package for another Volca replays its journal on.
data PackageBase
    = -- | Nothing: its journal wrote it whole, or wrote the database it is a copy of.
      BaseNothing
    | -- | The files it was uploaded with, which its package carries.
      BaseItsFiles
    | -- | The files of the database it was copied or derived from.
      BaseOriginal !DatabaseConfig

{- | What a database's package replays on, or why it has none: its edits live
in memory only when the configuration declares it, and a division by a system
model is made again from its parent.
-}
packageBase :: M.Map Text DatabaseConfig -> DatabaseConfig -> Either Text PackageBase
packageBase configs config = case dcReading config of
    ByModel _ -> Left (dcDisplayName config <> " is divided from its parent by a system model: its package for any software names its parent and its model.")
    FromJournal -> uploaded BaseNothing
    FromFiles _ -> uploaded $ case dcReading owner of
        FromJournal -> BaseNothing
        FromFiles _ -> onFiles
        ByModel _ -> onFiles
  where
    uploaded :: PackageBase -> Either Text PackageBase
    uploaded base = if dcIsUploaded config then Right base else Left (declaredHere config)

    owner :: DatabaseConfig
    owner = filesOwner configs config

    onFiles :: PackageBase
    onFiles = if dcName owner == dcName config then BaseItsFiles else BaseOriginal owner

-- | Why a database this engine's configuration declares has no package.
declaredHere :: DatabaseConfig -> Text
declaredHere config = dcDisplayName config <> " is declared by this engine's configuration, not uploaded: it has no package for another Volca. Export it for any software, Volca reads it."

{- | A database's work package, for another Volca to make it again with its
history: its journal as written, empty when nothing was changed, what the
journal replays on, the relink mapping its home keeps, and whether saved
scenarios stay behind. A database that owns its files carries them. Refused
with the reason 'packageOffer' gives, or for files that cannot travel.
-}
workPackage :: M.Map Text DatabaseConfig -> DatabaseConfig -> IO (Either Text Replay)
workPackage configs config = runExceptT $ do
    base <- except (packageBase configs config)
    home <- maybe (throwE (declaredHere config)) pure =<< liftIO (editHome config)
    replays <- case base of
        BaseNothing -> pure OnNothing
        BaseItsFiles -> OnItsFiles <$> ExceptT (filesOf config)
        BaseOriginal original -> pure (OnOriginal FilesRead{frOriginal = dcName original, frRelease = dcRelease original, frReading = allocationKeyText (readingKey (dcReading config)), frPatches = patchesDigest config, frCarried = Nothing})
    journal <- liftIO (readIfPresent (Journal.journalPath home))
    relink <- liftIO (readIfPresent (supplierMappingPath home))
    scenarios <- liftIO (Journal.journalHasEntries (scenariosHome home))
    pure Replay{rpJournal = Shipped (fromMaybe "" journal) engineVersion replays, rpRelink = relink, rpScenariosLeft = scenarios}
  where
    readIfPresent :: FilePath -> IO (Maybe BL.ByteString)
    readIfPresent path = doesFileExist path >>= \present -> if present then Just . BL.fromStrict <$> BS.readFile path else pure Nothing

{- | A database's package for another Volca, as its status says it, by what
its journal replays on. A database that owns its files has a package only when
they can travel; the original of a copy says why its files cannot, when they
cannot.
-}
data PackageOffer
    = OfferJournalAlone
    | OfferItsFiles
    | OfferOriginal !PackageOriginal
    deriving (Show, Eq)

-- | Whether a database has a package, which carries the database's own files.
offersItsFiles :: Either Text PackageOffer -> Bool
offersItsFiles = (== Right OfferItsFiles)

-- | The original a database's package replays on, when it has one that does.
offeredOriginal :: Either Text PackageOffer -> Maybe PackageOriginal
offeredOriginal = \case
    Left _ -> Nothing
    Right OfferJournalAlone -> Nothing
    Right OfferItsFiles -> Nothing
    Right (OfferOriginal original) -> Just original

-- | The package a database has, or why it has none. Read without listing a file, for every database a listing shows.
packageOffer :: M.Map Text DatabaseConfig -> DatabaseConfig -> IO (Either Text PackageOffer)
packageOffer configs config = runExceptT $ do
    base <- except (packageBase configs config)
    case base of
        BaseNothing -> pure OfferJournalAlone
        BaseItsFiles -> OfferItsFiles <$ (mapM_ throwE =<< liftIO (carryRefusal config))
        BaseOriginal original -> OfferOriginal . PackageOriginal (dcName original) (dcDisplayName original) <$> liftIO (carryRefusal original)

{- | A package that also carries the files of the original it replays on, for
an engine that does not hold it. One that carries its own files is left as it
is; one that replays on nothing is refused, since there is nothing to add.
-}
carryingOriginal :: M.Map Text DatabaseConfig -> DatabaseConfig -> Replay -> IO (Either Text Replay)
carryingOriginal configs config replay = runExceptT $ case shReplays (rpJournal replay) of
    OnOriginal read' -> do
        files <- ExceptT (filesOf (filesOwner configs config))
        pure replay{rpJournal = (rpJournal replay){shReplays = OnOriginal read'{frCarried = Just files}}}
    OnItsFiles _ -> pure replay
    OnNothing -> throwE (dcDisplayName config <> " is written from its journal alone, on no original: its package already holds all it replays on.")

{- | Why a database's files cannot travel in a work package, if they cannot:
they are not on this disk, or this engine's configuration corrects what they
say, which another Volca would not do while the journal replays on the
corrected data.
-}
carryRefusal :: DatabaseConfig -> IO (Maybe Text)
carryRefusal owner = do
    present <- doesPathExist (dcPath owner)
    pure $
        if
            | not present -> Just (filesAbsent owner)
            | corrected -> Just (dcDisplayName owner <> " is corrected by this engine's configuration (its amounts, locations or geography), which another Volca would not do: its history replays on the corrected data, and its files would travel without the corrections.")
            | otherwise -> Nothing
  where
    corrected :: Bool
    corrected = not (null (dcPatches owner)) || not (M.null (dcLocationAliases owner)) || dcGeographyPolicy owner /= GeoGlobal

-- | Said of a database whose files are gone, a cache alone still holding what was read from them.
filesAbsent :: DatabaseConfig -> Text
filesAbsent owner = "The files of " <> dcDisplayName owner <> " are not on this engine's disk, only what was read from them: they cannot travel in its package."

{- | The files a database owns, for a package to carry them: refused with the
reason the status gives, when there is none, or for a link that leads out of
them. An uploaded database's travel as its home holds them, without the files
the engine keeps there; a configured one's as its path names them, with the
master data beside its datasets when there is any.
-}
filesOf :: DatabaseConfig -> IO (Either Text OriginalFiles)
filesOf owner = runExceptT $ do
    mapM_ throwE =<< liftIO (carryRefusal owner)
    Layout{lyRoot = root, lyDataPath = dataPath, lyTops = tops} <- liftIO (layout =<< editHome owner)
    files <- ExceptT (carriedUnder root tops)
    when (null files) (throwE (filesAbsent owner))
    mapM_ throwE (carriedNameRefusal files)
    -- Refused where it can be renamed, rather than by the engine the package arrives in.
    forM_ (find takesKeptName files) $ \kept ->
        throwE (T.pack kept <> " takes a name the engine keeps for itself: rename it, then package again.")
    pure
        OriginalFiles
            { ogRoot = root
            , ogFiles = files
            , ogDataPath = dataPath
            , ogDisplayName = dcDisplayName owner
            , ogReading = allocationKeyText (readingKey (dcReading owner))
            }
  where
    -- Both made absolute, so that one lies under the other whichever way the configuration spells them.
    layout :: Maybe FilePath -> IO Layout
    layout home = do
        path <- dropTrailingPathSeparator <$> makeAbsolute (dcPath owner)
        within <- traverse (fmap dropTrailingPathSeparator . makeAbsolute) home
        isFile <- doesFileExist path
        beside <- doesDirectoryExist (takeDirectory path </> "MasterData")
        pure $ case within of
            Just h
                | let under = makeRelative h path
                , isRelative under ->
                    Layout h (normalise under) ["."]
            _
                | isFile -> Layout (takeDirectory path) (takeFileName path) [takeFileName path]
                | beside && takeFileName path /= "MasterData" -> Layout (takeDirectory path) (takeFileName path) [takeFileName path, "MasterData"]
                | otherwise -> Layout path "." ["."]

-- | Where a database's files are named from, what it reads under that folder, and the places under it that travel.
data Layout = Layout
    { lyRoot :: !FilePath
    , lyDataPath :: !FilePath
    , lyTops :: ![FilePath]
    }

{- | Every file under these places of a folder, by its path under it, but the
files the engine keeps in a database's home. A link travels as the file it
leads to, when that file lies in the folder; any other refuses, since following
it would send a file that is not the original's.
-}
carriedUnder :: FilePath -> [FilePath] -> IO (Either Text [FilePath])
carriedUnder root tops = do
    within <- addTrailingPathSeparator <$> canonicalizePath root
    runExceptT (concat <$> traverse (walk within) tops)
  where
    walk :: FilePath -> FilePath -> ExceptT Text IO [FilePath]
    walk within place = do
        let full = root </> place
        link <- liftIO (pathIsSymbolicLink full)
        isDirectory <- liftIO (doesDirectoryExist full)
        if
            | link -> do
                target <- liftIO (canonicalizePath full)
                isFile <- liftIO (doesFileExist target)
                if isFile && within `isPrefixOf` target
                    then pure [place]
                    else throwE (T.pack place <> " is a link to a place outside the original's files, or to a folder: the package carries no link. Put the file itself there, then package again.")
            | isDirectory -> do
                entries <- liftIO (sort <$> listDirectory full)
                concat <$> traverse (walk within) (filter (not . engineKeeps) (map (normalise . (place </>)) entries))
            | otherwise -> pure [place]

{- | Whether a path under a database's home is a file the engine keeps there,
which is none of the database's own: it leaves in no package. A matrix cache
lies beside the data, at any depth, one for each database reading them, and
the flows of an ILCD folder are kept read in it; the others lie at the home
itself.
-}
engineKeeps :: FilePath -> Bool
engineKeeps path = any (\place -> "volca.cache." `isPrefixOf` place || isFlowCache place) places || any (`elem` keptAtHome) (take 1 places)
  where
    places :: [FilePath]
    places = splitDirectories (normalise path)

    keptAtHome :: [FilePath]
    keptAtHome = [UploadedDB.metaFileName, takeFileName (Journal.journalPath "."), takeFileName (Journal.appliedPath "."), arrivalFile, Upload.supplierMappingFile, "scenarios", ".upload"]

{- | Whether a path under a database's home would be written over a file the
engine keeps there, on a disk that takes two names for one: whatever their
case, and whatever the dots and spaces that end them.
-}
takesKeptName :: FilePath -> Bool
takesKeptName = engineKeeps . joinPath . map (dropWhileEnd (`elem` (". " :: String)) . map toLower) . splitDirectories

{- | What the work package a database was imported from asked for, and what
stands for it here. A record that no longer reads is said in the log, not taken
for a database made here.
-}
arrivalAt :: DatabaseConfig -> IO (Maybe Arrival)
arrivalAt config = editHome config >>= maybe (pure Nothing) (readArrival >=> either (\err -> Nothing <$ reportProgress Warning (T.unpack err)) pure)

-- | The digest of the patches a database's configuration applies to its files, when it applies any.
patchesDigest :: DatabaseConfig -> Maybe Text
patchesDigest config = if null (dcPatches config) then Nothing else Just (textDigest (T.pack (show (dcPatches config))))

-- | The digest of a database's journal, when it records a change.
journalDigest :: DatabaseConfig -> IO (Maybe Text)
journalDigest config =
    editHome config >>= \case
        Nothing -> pure Nothing
        Just home -> do
            edited <- Journal.journalHasEntries home
            if edited then Just <$> fileDigest (Journal.journalPath home) else pure Nothing

{- | How the files under a database are read: a child's are its parent's,
read whole.
-}
filesReading :: Reading -> FileReading
filesReading reading = case reading of
    FromFiles fr -> fr
    ByModel _ -> ReadWhole
    FromJournal -> ReadDeclared

{- | Save the replayed database to its matrix cache and stamp the cache with
the journal it now holds, so the next load reads it instead of replaying.
-}
recordReplayedCache :: DatabaseManager -> DatabaseConfig -> IO ()
recordReplayedCache manager dbConfig =
    editHome dbConfig >>= \case
        Nothing -> pure ()
        Just home -> do
            saved <- getDatabase manager (dcName dbConfig)
            mapM_ (Loader.saveCachedDatabaseWithMatrices (dcName dbConfig) (dcPath dbConfig) . ldDatabase) saved
            Journal.journalStamp home >>= Journal.writeAppliedStamp home

-- | Result of a relink operation (unresolved counts before/after).
data RelinkResult = RelinkResult
    { rresDbName :: !Text
    , rresUnresolvedBefore :: !Int
    , rresUnresolvedAfter :: !Int
    , rresCrossDBLinks :: !Int
    , rresDepsLoaded :: ![Text]
    , rresLinksChanged :: !Bool
    {- ^ True iff the relink actually changed 'dbCrossDBLinks' (as a set)
    versus the in-memory state before the call. Callers use this to skip
    redundant work, e.g. the explicit cache write in 'finalizeDatabase'
    is suppressed when the relink already saved.
    -}
    , rresModel :: !ModelLinks
    }
    deriving (Show, Eq)

{- | Order-insensitive equality for lists that are semantically sets
(cross-DB links, dependency names). Avoids spurious cache re-saves when
only the element order differs.
-}
sameSet :: (Ord a) => [a] -> [a] -> Bool
sameSet xs ys = S.fromList xs == S.fromList ys

{- | Everything a relink reads. Gathered because the caller has already pulled
all of it out of TVars, and the computation itself touches none.
-}
data RelinkInputs = RelinkInputs
    { riDbName :: !Text
    , riDatabase :: !Database
    , riContext :: !LinkingContext
    , riPersistedDeps :: !(Maybe [Text])
    -- ^ The dependency set the matrix cache on disk records, when it is known.
    , riPin :: !PinRule
    }

{- | Where a relink's dependencies come from: the ones settled, unchanged by
it; or, for a database nothing settled, the databases its links reach.
-}
data PinRule = KeepPin | PinFromLinks

{- | What a relink produced: the rewritten database, the report for the caller,
and whether the matrix cache on disk is now behind. Whether the links
themselves changed is 'rresLinksChanged' inside the report, not repeated here.
-}
data RelinkOutcome = RelinkOutcome
    { roDatabase :: !Database
    , roResult :: !RelinkResult
    , roCacheChanged :: !Bool
    }

{- | Recompute a loaded database's cross-database links. Pure, and its caller
forces the outcome before opening its STM transaction: none of this work may
land inside a transaction that can be retried.
-}
relinkPlan :: RelinkInputs -> RelinkOutcome
relinkPlan RelinkInputs{..} =
    RelinkOutcome
        { roDatabase = db'
        , roResult =
            RelinkResult
                { rresDbName = riDbName
                , rresUnresolvedBefore = unresolvedCount (dbLinkingStats riDatabase)
                , rresUnresolvedAfter = unresolvedCount newStats
                , rresCrossDBLinks = length newLinks
                , rresDepsLoaded = newDeps
                , rresLinksChanged = linksChanged
                , rresModel = modelLinks riContext (sdbActivities simple) (dbRecipes riDatabase)
                }
        , roCacheChanged = linksChanged || depsChanged
        }
  where
    simple :: SimpleDatabase
    simple = toSimpleDatabase riDatabase

    -- The units a parse could not read are found only by the parse: kept.
    linked :: CrossDBLinkingStats
    linked = (Loader.findLinksOf (dbBlocks riDatabase) riContext simple){cdlUnknownUnits = cdlUnknownUnits (dbLinkingStats riDatabase)}

    newLinks :: [CrossDBLink]
    newLinks = cdlLinks newStats

    -- Strict pin: settled dependencies are unchanged by relinking, only the
    -- links within them are refreshed. Unsettled ones are what the links
    -- carrying an amount reach, and the links are kept to them.
    newDeps :: [Text]
    newStats :: CrossDBLinkingStats
    (newDeps, newStats) = case riPin of
        KeepPin -> (dbDependsOn riDatabase, linked)
        PinFromLinks -> let found = M.keys (crossDBBySource linked) in (found, linksInto found linked)

    db' :: Database
    db' =
        riDatabase
            { dbCrossDBLinks = newLinks
            , dbDependsOn = newDeps
            , dbLinkingStats = newStats
            }

    -- Compare as sets: link order is not significant and must not trigger a
    -- redundant cache write.
    linksChanged :: Bool
    linksChanged = not (sameSet newLinks (dbCrossDBLinks riDatabase))

    -- A caller may have pinned a new dependency in-memory before this call.
    -- The cache holds 'dbDependsOn' too, so if the live pin diverges from what
    -- is on disk the cache is rewritten even when no new links were discovered.
    depsChanged :: Bool
    depsChanged = maybe False (not . sameSet newDeps) riPersistedDeps

{- | Re-run cross-DB linking for an already-loaded DB against its pinned
dependency set ('dbDependsOn'), not the full set of loaded DBs. Updates
'dbCrossDBLinks' and 'dbLinkingStats' in place in the LoadedDatabase record;
the dependency set itself is left untouched (strict pin: it changes only via
explicit add/remove-dependency). Does NOT rebuild the technosphere matrix or
invalidate the factorization: cross-DB links are consumed only at
solve time.

Side-effect: persists the updated 'Database' back to its matrix-cache file
('Loader.saveCachedDatabaseWithMatrices') whenever the relink actually
changed 'dbCrossDBLinks'. Without this, the next startup
would re-load the stale cache and re-run cross-DB linking from scratch
even though we already know the answer. The save is skipped when the
relink is a no-op (no change vs. the in-memory state).
-}
relinkDatabase :: DatabaseManager -> Text -> IO (Either Text RelinkResult)
relinkDatabase manager dbName = relinkDatabaseWith manager dbName Nothing

{- | Re-link a loaded DB across its full pinned dependency set, applying a
curated supplier-alias map. The aliases let a consumer's input flow name that
only matches a target supplier (typically in @depDb@) under the mapping still
link; links to the other pinned dependencies are re-resolved unchanged rather
than dropped. If @depDb@ is loaded but not yet in the database's declared
dependency set, it is pinned in-memory first, so an in-memory pipeline
(copy → delete → relink) composes without restaging (which would unload the
live database). Same persistence/no-op semantics as 'relinkDatabase'. Errors
(DB or dep not loaded) surface as 'Left'.

The mapping replaces the one the database held, and stays in force: every
later relink applies it, and a database with a home keeps it there for the
next load.
-}
relinkDatabaseWithMapping ::
    DatabaseManager ->
    -- | database to relink
    Text ->
    -- | dependency database to link against
    Text ->
    -- | consumer-flow → designated-supplier aliases, with the file they were read from
    SupplierMapping ->
    IO (Either Text RelinkResult)
relinkDatabaseWithMapping manager dbName depDb mapping = withLogScope dbName $ do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    loop <- refuseLoop manager (DependencyEdit dbName depDb)
    relinked <- case M.lookup dbName loadedDbs of
        Nothing -> relinkStaged manager dbName (Just (depDb, mapping))
        Just loaded
            | not (M.member depDb loadedDbs) ->
                return $ Left $ "Dependency database not loaded: " <> depDb <> " (load it first)"
            | Left refusal <- admission configs (ldConfig loaded) depDb -> return (Left refusal)
            | Left refusal <- loop -> return (Left refusal)
            | otherwise -> do
                -- Declare the dependency in-memory if it isn't already pinned, so an
                -- in-memory pipeline (copy → delete → relink) composes in one pass
                -- without restaging, which would unload the live database. The pin
                -- set on disk is the current one *before* this in-memory addition;
                -- pass it so 'relinkDatabaseWith' persists the cache when the pin
                -- diverges from disk even if no new links are discovered.
                let persistedDeps = dbDependsOn (ldDatabase loaded)
                atomically $
                    modifyTVar' (dmLoadedDbs manager) (M.adjust (withMapping . addPinnedDep depDb) dbName)
                relinkDatabaseWith manager dbName (Just persistedDeps)
    case relinked of
        Left err -> pure (Left err)
        Right result -> do
            storeSupplierMapping manager dbName mapping
            standing <- standingDependencies <$> readTVarIO (dmLoadedDbs manager) <*> readTVarIO (dmStagedDbs manager) <*> pure dbName
            recorded <- maybe (pure (Right ())) (recordDependencies manager dbName . Settled Clicked) standing
            pure (result <$ recorded)
  where
    withMapping :: LoadedDatabase -> LoadedDatabase
    withMapping ld = ld{ldSupplierMapping = Just mapping}

    -- Idempotent: a concurrent relink may have pinned the dep between the
    -- snapshot above and this transaction, so never prepend a duplicate.
    addPinnedDep :: Text -> LoadedDatabase -> LoadedDatabase
    addPinnedDep dep ld =
        let db = ldDatabase ld
         in if dep `elem` dbDependsOn db
                then ld
                else ld{ldDatabase = db{dbDependsOn = dep : dbDependsOn db}}

{- | Relink a *staged* (parsed-but-not-finalized) database, mirroring
'relinkDatabaseWith' on the staged 'SimpleDatabase'. This lets the relink
endpoint work from the setup page before a database is finalized. A mapping relink names the dependency it
retargets and the mapping, which replaces the staged one; a plain relink
applies the mapping the staged database already holds.
-}
relinkStaged :: DatabaseManager -> Text -> Maybe (Text, SupplierMapping) -> IO (Either Text RelinkResult)
relinkStaged manager dbName chosen = withLogScope dbName $ runExceptT $ do
    stagedDbs <- liftIO $ readTVarIO (dmStagedDbs manager)
    staged <- except $ maybe (Left ("Database not loaded: " <> dbName)) Right (M.lookup dbName stagedDbs)
    let maybeDepDb = fst <$> chosen
        mapping = maybe (sdSupplierMapping staged) (Just . snd) chosen
    indexedDbs <- liftIO $ readTVarIO (dmIndexedDbs manager)
    configs <- liftIO $ readTVarIO (dmAvailableDbs manager)
    forM_ maybeDepDb $ \dep -> do
        unless (M.member dep indexedDbs) $
            throwE ("Dependency database not loaded: " <> dep <> " (load it first)")
        except (admission configs (sdConfig staged) dep)
        ExceptT (refuseLoop manager (DependencyEdit dbName dep))
    let pinnedDeps = withChosenDep (sdSelectedDeps staged)
    context <- liftIO $ stagedContext manager mapping StagedRelink{srStaged = staged, srIndexedDbs = indexedDbs, srNewDeps = pinnedDeps}
    let newStats = stagedLinks context staged
    liftIO $
        atomically $
            modifyTVar'
                (dmStagedDbs manager)
                (M.insert dbName (withRelinkedDeps pinnedDeps mapping newStats staged))
    pure (relinkResult context staged pinnedDeps newStats)
  where
    -- A mapping relink pins the dependency it retargets, once.
    withChosenDep :: [Text] -> [Text]
    withChosenDep selected = case fst <$> chosen of
        Just dep | dep `notElem` selected -> dep : selected
        _ -> selected

    relinkResult :: LinkingContext -> StagedDatabase -> [Text] -> Loader.CrossDBLinkingStats -> RelinkResult
    relinkResult context staged pinnedDeps newStats =
        RelinkResult
            { rresDbName = dbName
            , rresUnresolvedBefore = unresolvedCount (sdLinkingStats staged)
            , rresUnresolvedAfter = unresolvedCount newStats
            , rresCrossDBLinks = length (Loader.cdlLinks newStats)
            , rresDepsLoaded = pinnedDeps
            , rresLinksChanged = not (sameSet (Loader.cdlLinks newStats) (sdCrossDBLinks staged))
            , rresModel = modelLinks context (sdbActivities (sdSimpleDB staged)) (sdRecipes staged)
            }

{- | Shared relink core. Candidates are the database's full declared pin
('dbDependsOn'); relink recomputes the links within it but never grows or
shrinks the set. The aliases are the mapping the database holds
('ldSupplierMapping'), so a relink after an edit, a reload or a restart keeps
the links a mapping relink made. The dependency set stored on the database is
never mutated here.

@persistedDeps@ is the dependency set as it stands in the matrix cache on disk
('Just' when the caller pinned a new dep in-memory before calling). A cache
that reads is loaded as it stands, so a pin that yields zero new links must
still be written to it; comparing the live pin against @persistedDeps@ surfaces
that divergence. 'Nothing' means the pin is unchanged from disk.
-}
relinkDatabaseWith ::
    DatabaseManager ->
    Text ->
    Maybe [Text] ->
    IO (Either Text RelinkResult)
relinkDatabaseWith manager dbName persistedDeps = do
    indexedDbs <- readTVarIO (dmIndexedDbs manager)
    relinkWithin manager dbName (M.elems indexedDbs) persistedDeps PinnedOnly

{- | How far a relink may look: within the database's dependencies, or, for a
database nothing settled, at every database loaded. Only a load looks that far,
as a load from its files would: a relink or an edit never adds a dependency.
-}
data LinkReach = PinnedOnly | LoadedToo

{- | 'relinkDatabaseWith' against the indexes given rather than those loaded
now: the startup links each level against the snapshot it started with.
-}
relinkWithin :: DatabaseManager -> Text -> [IndexedDatabase] -> Maybe [Text] -> LinkReach -> IO (Either Text RelinkResult)
relinkWithin manager dbName indexes persistedDeps reach = withLogScope dbName $ do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    maybe (relinkStaged manager dbName Nothing) relinkLoaded (M.lookup dbName loadedDbs)
  where
    relinkLoaded :: LoadedDatabase -> IO (Either Text RelinkResult)
    relinkLoaded loaded = do
        configs <- readTVarIO (dmAvailableDbs manager)
        {- Strict pin: the candidates are the database's dependency set
        ('dbDependsOn'), never the full set of loaded DBs; relink recomputes
        links *within* the whole pin (so a mapping relink against one
        dependency re-resolves the others unchanged instead of dropping them)
        but never expands or shrinks it. A load of a database nothing settled
        is the exception: the candidates are every database it links to, and
        its dependencies are what the links reach, recorded as found. The
        choice is read from the list, which a click made during a load has
        already reached. -}
        let config = fromMaybe (ldConfig loaded) (M.lookup dbName configs)
            pinnedDeps = dbDependsOn (ldDatabase loaded)
            (candidate, pin) = case (reach, dcDepends config) of
                (LoadedToo, Unsettled) -> (linksTo configs config, PinFromLinks)
                (LoadedToo, Settled _ _) -> ((`elem` pinnedDeps), KeepPin)
                (PinnedOnly, _) -> ((`elem` pinnedDeps), KeepPin)
            otherIndexes = [idb | idb <- indexes, idbName idb /= dbName, candidate (idbName idb)]
        inputs <- relinkInputs manager dbName loaded otherIndexes
        -- Forced here on purpose: the whole link computation must be done
        -- before the transaction below opens, never inside it.
        let !outcome = relinkPlan inputs{riPersistedDeps = persistedDeps, riPin = pin}
            db' = roDatabase outcome
            loaded' = loaded{ldDatabase = db'}
        atomically (publishRelinked manager dbName loaded')
        clearMethodMappingCacheForDb manager dbName
        {- Nothing more to do when the relink was a verification no-op: links
        and deps already matched the in-memory state, the cache on disk already
        holds them, and the log line would carry no information. This is the
        common case for a warm load. -}
        when (roCacheChanged outcome) $ do
            Loader.saveCachedDatabaseWithMatrices dbName (dcPath (ldConfig loaded')) db'
            reportProgress Info (relinkSummary (roResult outcome))
        recordFound manager dbName (case pin of PinFromLinks -> dbDependsOn db'; KeepPin -> [])
        return (Right (roResult outcome))

{- | The links of a database to its dependencies, computed as a relink computes
them and published nowhere: an edit shows its database once it has them.
-}
linkedAgain :: DatabaseManager -> Text -> LoadedDatabase -> IO RelinkOutcome
linkedAgain manager dbName loaded = do
    indexes <- readTVarIO (dmIndexedDbs manager)
    Control.Exception.evaluate . relinkPlan =<< relinkInputs manager dbName loaded [idb | name <- dbDependsOn (ldDatabase loaded), name /= dbName, Just idb <- [M.lookup name indexes]]

{- | A relink against these indexes, within settled dependencies that the cache
on disk already records. The indexes are taken in the order of their names: when
two databases can answer a line, the order decides, and an edit must not choose
otherwise than a load.
-}
relinkInputs :: DatabaseManager -> Text -> LoadedDatabase -> [IndexedDatabase] -> IO RelinkInputs
relinkInputs manager dbName loaded indexes = do
    synonymDB <- getMergedSynonymDB manager
    unitConfig <- getMergedUnitConfig manager
    pure
        RelinkInputs
            { riDbName = dbName
            , riDatabase = ldDatabase loaded
            , riContext =
                (linkingContext synonymDB unitConfig (dmLocationHierarchy manager) (dcGeographyPolicy (ldConfig loaded)))
                    { lcIndexedDatabases = sortOn idbName indexes
                    , lcSupplierAliases = mappingAliases (ldSupplierMapping loaded)
                    }
            , riPersistedDeps = Nothing
            , riPin = KeepPin
            }

relinkSummary :: RelinkResult -> String
relinkSummary result =
    "Re-linked "
        <> T.unpack (rresDbName result)
        <> ": "
        <> show (rresUnresolvedBefore result)
        <> " → "
        <> show (rresUnresolvedAfter result)
        <> " unresolved products ("
        <> show (rresCrossDBLinks result)
        <> " cross-DB links)"

{- | After a DB loads (or reloads), re-link every already-loaded DB that
declares it as a dependency. This makes cross-DB linking converge
automatically regardless of load order.
-}
relinkDependents :: DatabaseManager -> Text -> IO ()
relinkDependents manager newlyLoaded = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    let dependents =
            [ name
            | (name, ld) <- M.toList loadedDbs
            , name /= newlyLoaded
            , newlyLoaded `elem` dbDependsOn (ldDatabase ld)
            ]
    forM_ dependents $ \depName -> do
        result <- relinkDatabase manager depName
        case result of
            Right _ -> return ()
            Left err ->
                reportProgress Warning $
                    "Re-link of " <> T.unpack depName <> " failed: " <> T.unpack err

{- | The databases one needs loaded before it: those its configuration names,
those of the releases it requires, and those it was linked to if it is staged.
-}
neededBy :: Map Text DatabaseConfig -> Map Text StagedDatabase -> Text -> [Text]
neededBy configs stagedDbs name =
    maybe [] (\c -> dependsNames (dcDepends c) <> requiredDatabases configs c) (M.lookup name configs)
        <> maybe [] sdSelectedDeps (M.lookup name stagedDbs)

{- | The databases named and all that they need, each once and after those it
needs itself. Those to skip are neither listed nor followed: what is loaded
already, and the database they are loaded for, which one of them may need.
-}
inLoadOrder :: (Text -> [Text]) -> S.Set Text -> [Text] -> [Text]
inLoadOrder needsOf skipped = reverse . snd . foldl' visit (skipped, [])
  where
    visit :: (S.Set Text, [Text]) -> Text -> (S.Set Text, [Text])
    visit (seen, before) name
        | S.member name seen = (seen, before)
        | otherwise = (name :) <$> foldl' visit (S.insert name seen, before) (needsOf name)

{- | Load for one database those named that are not loaded, and all that they
need. One that needs a database that failed, or the one asked for, is refused
by 'loadDatabaseSingle'.
-}
autoLoadDeps :: DatabaseManager -> Text -> [Text] -> IO [DepLoadResult]
autoLoadDeps manager dbName deps = do
    needsOf <- neededBy <$> readTVarIO (dmAvailableDbs manager) <*> readTVarIO (dmStagedDbs manager)
    loaded <- M.keysSet <$> readTVarIO (dmLoadedDbs manager)
    mapM load (inLoadOrder needsOf (S.insert dbName loaded) deps)
  where
    load :: Text -> IO DepLoadResult
    load depName = do
        reportProgress Info $ "Auto-loading dependency: " <> T.unpack depName
        depResult <- loadDatabaseSingle manager depName
        case depResult of
            Right _ -> do
                reportProgress Info $ "  [OK] Auto-loaded: " <> T.unpack depName
                return (DepLoaded depName)
            Left err -> do
                reportProgress Error $ "  [FAIL] " <> T.unpack depName <> ": " <> T.unpack err
                return (DepLoadFailed depName err)

{- | Load a database on demand with automatic dependency loading
Loads first all that it needs, and what those need in turn, so cross-DB
linking works, then loads the target database.
-}
loadDatabase :: DatabaseManager -> Text -> IO (Either Text (LoadedDatabase, [DepLoadResult]))
loadDatabase manager dbName = fmap flattenLoad (try (withLogScope dbName go))
  where
    -- A fresh load parses/reads from disk and can throw. Fold any exception
    -- into the Left this function already returns, so every surface (REST,
    -- MCP, CLI) gets one total Either to handle instead of each having to
    -- remember its own catch.
    flattenLoad :: Either SomeException (Either Text a) -> Either Text a
    flattenLoad = either (Left . T.pack . show) id

    -- Why a dependency the engine holds did not load; one it does not hold is said by the requirement.
    failures :: M.Map Text DatabaseConfig -> [DepLoadResult] -> [Text]
    failures known results = [dep <> " did not load: " <> err | DepLoadFailed dep err <- results, M.member dep known]

    go = do
        -- Pre-load declared dependencies so they're available for cross-DB linking
        availableDbs <- readTVarIO (dmAvailableDbs manager)
        stagedDbs <- readTVarIO (dmStagedDbs manager)
        depResults1 <- autoLoadDeps manager dbName (neededBy availableDbs stagedDbs dbName)

        result <- loadDatabaseSingle manager dbName
        case result of
            Left err -> return (Left (T.unwords (err : failures availableDbs depResults1)))
            Right loaded -> do
                -- Also auto-load any runtime-discovered dependencies
                depResults2 <- autoLoadDeps manager dbName (dbDependsOn (ldDatabase loaded))
                -- Warm the method-table cache off the request path so the first
                -- score doesn't pay the (regional) build cost on demand.
                warmMethodTables manager dbName
                return (Right (loaded, depResults1 ++ depResults2))

{- | Stage an uploaded database (parse + cross-DB link, no matrices yet)
When a valid cache exists, reconstructs staged state from the cached Database
without re-parsing, turning a ~90s operation into ~7s.
-}
stageUploadedDatabase :: DatabaseManager -> DatabaseConfig -> IO (Either Text ())
stageUploadedDatabase manager dbConfig = withLogScope dbName $ runExceptT $ do
    liftIO $ reportProgress Info $ "[STARTING] Staging: " <> T.unpack (dcDisplayName dbConfig)
    -- Try cache first: if valid, reconstruct StagedDatabase without re-parsing
    configs <- liftIO $ readTVarIO (dmAvailableDbs manager)
    _ <- liftIO $ autoLoadDeps manager dbName (requiredDatabases configs dbConfig)
    inputs <- liftIO $ (`buildInputsOf` dbConfig) <$> getMergedUnitConfig manager
    mCachedDb <- liftIO $ Loader.loadCachedDatabaseWithMatrices dbName (dcPath dbConfig) inputs
    maybe (parseAndLink configs inputs) fromCache mCachedDb
  where
    dbName :: Text
    dbName = dcName dbConfig

    {- The cache holds the links of its last write: on dependencies settled
    since, the page would show links and gaps the database no longer has, so
    it is relinked within them. -}
    fromCache :: Database -> ExceptT Text IO ()
    fromCache cachedDb = liftIO $ do
        recordFound manager dbName (dbDependsOn cachedDb)
        configs <- readTVarIO (dmAvailableDbs manager)
        let config = fromMaybe dbConfig (M.lookup dbName configs)
            chosen = case dcDepends config of
                Settled _ names -> names
                Unsettled -> dbDependsOn cachedDb
        -- Cache hit: auto-load dependencies so cross-DB solving works
        _ <- autoLoadDeps manager dbName chosen
        mapping <- storedSupplierMapping manager dbConfig
        let cached =
                StagedDatabase
                    { sdSimpleDB = toSimpleDatabase cachedDb
                    , sdBlocks = dbBlocks cachedDb
                    , sdRecipes = dbRecipes cachedDb
                    , sdConfig = config
                    , sdMissingProducts = stagedMissingProducts (dbBlocks cachedDb) (toSimpleDatabase cachedDb) (dbLinkingStats cachedDb)
                    , sdSelectedDeps = dbDependsOn cachedDb
                    , sdCrossDBLinks = dbCrossDBLinks cachedDb
                    , sdLinkingStats = dbLinkingStats cachedDb
                    , sdBuiltWith = dbBuiltWith cachedDb
                    , sdCachedDB = Just cachedDb
                    , sdSupplierMapping = mapping
                    }
        staged <-
            if sameSet chosen (dbDependsOn cachedDb)
                then pure cached
                else do
                    indexedDbs <- readTVarIO (dmIndexedDbs manager)
                    stagedWithin manager StagedRelink{srStaged = cached, srIndexedDbs = indexedDbs, srNewDeps = chosen}
        stage "  [OK] Staged from cache: " staged

    {- Linked within its settled dependencies, loaded first and all kept
    selected, so the page shows the choice and the next click starts from it;
    settled on none, within every database loaded its requirements admit, and
    only those its links need are selected. -}
    parseAndLink :: Map Text DatabaseConfig -> BuildInputs -> ExceptT Text IO ()
    parseAndLink configs inputs = do
        let config = fromMaybe dbConfig (M.lookup dbName configs)
        forM_ (settledNames (dcDepends config)) (liftIO . autoLoadDeps manager dbName)
        -- Resolve nested directory structure (e.g. ZIP extracts with multiple subdirs)
        path <- liftIO $ Upload.findDataDirectory (dcPath dbConfig)
        indexedDbs <- liftIO $ M.filterWithKey (\name _ -> linksTo configs config name) <$> readTVarIO (dmIndexedDbs manager)
        {- A CSV export or a workbook names one file; the loader is handed that
        rather than the directory holding it. Either way the loader gets a
        path: a source that holds no file of its own format is left to produce
        the error it produces anyway. -}
        format <- liftIO $ Upload.detectDatabaseFormat path
        loadPath <- liftIO $ fromRight path <$> narrowToDataFile format path
        synonymDB <- liftIO $ getMergedSynonymDB manager
        let unitConfig = biUnitConfig inputs
        -- Parse and run cross-DB linking (but don't build matrices)
        (simpleDb, stats) <-
            ExceptT $
                Loader.loadDatabaseWithCrossDBLinking
                    inputs
                    (M.elems indexedDbs)
                    synonymDB
                    (dmLocationHierarchy manager)
                    (dcGeographyPolicy dbConfig)
                    loadPath
        (selected, (finalStats, finalDB)) <- liftIO $ case dcDepends config of
            Settled _ names -> pure (names, (stats, simpleDb))
            Unsettled ->
                let minimalDeps = computeMinimalSelectedDeps (Loader.cdlLinks stats)
                 in (minimalDeps,) . first (linksInto minimalDeps) <$> minimalCover indexedDbs synonymDB unitConfig minimalDeps simpleDb stats
        mapping <- liftIO $ storedSupplierMapping manager dbConfig
        liftIO $
            stage "  [OK] Staged: " $
                StagedDatabase
                    { sdSimpleDB = finalDB
                    , sdBlocks = M.empty
                    , sdRecipes = noRecipes
                    , sdConfig = config
                    , sdMissingProducts = stagedMissingProducts M.empty finalDB finalStats
                    , sdSelectedDeps = selected
                    , sdCrossDBLinks = Loader.cdlLinks finalStats
                    , sdLinkingStats = finalStats
                    , sdBuiltWith = inputs
                    , sdCachedDB = Nothing
                    , sdSupplierMapping = mapping
                    }

    settledNames :: Dependencies -> Maybe [Text]
    settledNames (Settled _ names) = Just names
    settledNames Unsettled = Nothing

    {- Drop the dependencies whose links are all substitutable by another at
    the same score. If that shrinks the set, linking runs again restricted to
    the chosen ones, so 'sdCrossDBLinks' stays consistent with 'sdSelectedDeps'
    and finalize sees no dangling supplier UUID. -}
    minimalCover ::
        Map Text IndexedDatabase ->
        SynonymDB ->
        UnitConversion.UnitConfig ->
        -- the dependencies the cover kept
        [Text] ->
        SimpleDatabase ->
        Loader.CrossDBLinkingStats ->
        IO (Loader.CrossDBLinkingStats, SimpleDatabase)
    minimalCover indexedDbs synonymDB unitConfig minimalDeps simpleDb stats
        | selectedSet == S.fromList contributingDeps = return (stats, simpleDb)
        | otherwise = do
            reportProgress Info $
                "  Minimal cover: dropping redundant deps "
                    <> show (S.toList (S.fromList contributingDeps `S.difference` selectedSet))
                    <> ", re-linking against "
                    <> show minimalDeps
            (simpleDb', stats') <-
                Loader.fixActivityLinksWithCrossDB
                    [idx | (n, idx) <- M.toList indexedDbs, S.member n selectedSet]
                    synonymDB
                    unitConfig
                    (dmLocationHierarchy manager)
                    (dcGeographyPolicy dbConfig)
                    simpleDb
            return (stats', simpleDb')
      where
        selectedSet :: S.Set Text
        selectedSet = S.fromList minimalDeps

        contributingDeps :: [Text]
        contributingDeps = M.keys (Loader.crossDBBySource stats)

    stage :: String -> StagedDatabase -> IO ()
    stage what staged = do
        atomically $ modifyTVar' (dmStagedDbs manager) (M.insert dbName staged)
        reportProgress Info $ what <> T.unpack (dcDisplayName dbConfig)

{- | How much memory the engine holds, 'Nothing' when it was given no limit.
The names are those of the loaded databases, of the ones being set up, and of
the loaded method collections: a change of any of them makes an earlier figure
of no use. The tables are those built for scoring, the most of what a database
takes after its load.
-}
memoryUse :: DatabaseManager -> IO (Maybe MemoryUse)
memoryUse manager = do
    loaded <-
        sequence
            [ M.keysSet <$> readTVarIO (dmLoadedDbs manager)
            , M.keysSet <$> readTVarIO (dmStagedDbs manager)
            , M.keysSet <$> readTVarIO (dmLoadedMethods manager)
            ]
    perMethod <- M.size <$> readTVarIO (vcBuilt (dmMethodTablesCache manager))
    perSet <- M.size <$> readTVarIO (vcBuilt (dmMethodSetTablesCache manager))
    settledMemoryUse (dmMemoryUse manager) loaded (perMethod + perSet)

{- | Unload a database from memory (keeps config for reloading).
Refuses to unload if any currently-loaded database declares this one as a
dependency: unloading would leave the dependent's cross-DB links dangling.
-}
unloadDatabase :: DatabaseManager -> Text -> IO (Either Text ())
unloadDatabase manager dbName = withLogScope dbName $ do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    case unloadRefusal dbName loadedDbs of
        Just refusal -> return (Left refusal)
        Nothing -> do
            -- Remove from loaded databases and IndexedDatabases (for cross-DB linking)
            atomically $ do
                modifyTVar' (dmLoadedDbs manager) (M.delete dbName)
                modifyTVar' (dmIndexedDbs manager) (M.delete dbName)

            -- Clear the flow mappings
            clearMethodMappingCacheForDb manager dbName

            -- Force garbage collection to release memory
            performGC

            reportProgress Info $ "Unloaded database: " <> T.unpack dbName
            return $ Right ()

{- | Why an unload cannot go ahead, when it cannot: the database is not loaded,
or another loaded one still declares it as a dependency and unloading would
leave that one's cross-database links dangling.
-}
unloadRefusal :: Text -> Map Text LoadedDatabase -> Maybe Text
unloadRefusal dbName loadedDbs
    | not (M.member dbName loadedDbs) = Just $ "Database not loaded: " <> dbName
    | not (null dependents) =
        Just $
            "Cannot unload "
                <> dbName
                <> ": still required by "
                <> T.intercalate ", " dependents
                <> ". Unload dependents first."
    | otherwise = Nothing
  where
    dependents :: [Text]
    dependents =
        [ name
        | (name, ld) <- M.toList loadedDbs
        , name /= dbName
        , dbName `elem` dbDependsOn (ldDatabase ld)
        ]

-- | Add a new database config to the manager (without loading)
addDatabase :: DatabaseManager -> DatabaseConfig -> IO ()
addDatabase manager dbConfig = do
    atomically $ modifyTVar' (dmAvailableDbs manager) (M.insert (dcName dbConfig) dbConfig)
    reportProgress Info $ "Added database config: " <> T.unpack (dcDisplayName dbConfig)

{- | Remove a database from the manager
Fails if database is loaded
-}
removeDatabase :: DatabaseManager -> Text -> IO (Either Text ())
removeDatabase manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    availableDbs <- readTVarIO (dmAvailableDbs manager)
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    case M.lookup dbName availableDbs of
        Nothing -> return $ Left $ "Database not found: " <> dbName
        Just dbConfig
            -- Honor the per-config deletable policy (defaults to dcIsUploaded).
            | not (dcDeletable dbConfig) ->
                return $ Left "Cannot delete configured database. Edit volca.toml to remove it."
            | M.member dbName loadedDbs ->
                return $ Left "Cannot delete loaded database. Close it first."
            | otherwise -> do
                -- A copy owns no data: it reads this database's files and keeps
                -- only its own edits, so taking the files would leave it unable
                -- to load at all.
                others <- filter ((/= dbName) . UploadedDB.ufSlug) <$> UploadedDB.databaseFolders
                case (mapMaybe copyOfIt others, mapMaybe maybeCopyOfIt others) of
                    ([], unread@(_ : _)) ->
                        return . Left $
                            "Cannot delete "
                                <> dbName
                                <> ": a database that does not read may be made from it and read its files. "
                                <> T.intercalate "; " unread
                                <> ". Repair it, or remove its folder, first."
                    ([], [])
                        | dependents@(_ : _) <- dependentsIn (M.union (stagedPin <$> stagedDbs) availableDbs) ->
                            return . Left $
                                "Cannot delete "
                                    <> dbName
                                    <> ": "
                                    <> T.intercalate ", " dependents
                                    <> " depend on it, and would no longer load. Take it out of their dependencies, or delete them, first."
                        | otherwise -> deleteUpload manager dbConfig
                    (names, _) ->
                        return $
                            Left $
                                "Cannot delete "
                                    <> dbName
                                    <> ": "
                                    <> T.intercalate ", " names
                                    <> " were made from it and read its files. Delete them first."
  where
    -- The databases that link to this one: none of them loads without it.
    dependentsIn :: M.Map Text DatabaseConfig -> [Text]
    dependentsIn known = [dcName c | c <- M.elems known, dbName `elem` dependsNames (dcDepends c)]
    -- A database copied from this one, which still reads its files.
    copyOfIt :: UploadedDB.UploadFolder -> Maybe Text
    copyOfIt folder = case UploadedDB.ufMeta folder of
        Right meta | UploadedDB.umSource meta == Just dbName, readsFiles (UploadedDB.umReading meta) -> Just (UploadedDB.ufSlug folder)
        Right _ -> Nothing
        Left UploadedDB.MetaAbsent -> Nothing
        Left (UploadedDB.MetaUnreadable _) -> Nothing
        Left (UploadedDB.MetaRefused _ _) -> Nothing
    -- Why a folder may hold such a copy all the same: it names this one as its
    -- source and is not taken, or nothing in it can be read.
    maybeCopyOfIt :: UploadedDB.UploadFolder -> Maybe Text
    maybeCopyOfIt folder = case UploadedDB.ufMeta folder of
        Left fault@(UploadedDB.MetaRefused source _) | source == Just dbName -> Just (UploadedDB.metaFaultText (UploadedDB.ufPath folder) fault)
        Left (UploadedDB.MetaRefused _ _) -> Nothing
        Left fault@(UploadedDB.MetaUnreadable _) -> Just (UploadedDB.metaFaultText (UploadedDB.ufPath folder) fault)
        Left UploadedDB.MetaAbsent -> Nothing
        Right _ -> Nothing
    -- A copy of a database read from its journal holds its own snapshot of it.
    readsFiles :: Reading -> Bool
    readsFiles = \case
        FromJournal -> False
        FromFiles _ -> True
        ByModel _ -> True

{- | Take an upload's home, its cache and its registry entry, asking nothing of
the databases that may read its files: 'removeDatabase' does. For a database
made a moment ago, which nothing was made from.
-}
deleteUpload :: DatabaseManager -> DatabaseConfig -> IO (Either Text ())
deleteUpload manager dbConfig = do
    uploadsDir <- UploadedDB.getDatabaseUploadsDir
    let uploadDir = uploadsDir </> T.unpack dbName
    pathExists <- doesDirectoryExist uploadDir
    if pathExists
        then
            tryIO (removeDirectoryRecursive uploadDir) >>= \case
                Left (e :: SomeException) -> return $ Left $ "Failed to delete: " <> T.pack (show e)
                Right () -> do
                    reportProgress Info $ "Deleted: " <> uploadDir
                    deleteMatrixCache dbName (dcPath dbConfig)
                    removeFromMemory manager dbName
        else do
            -- Directory already missing, just remove from memory
            reportProgress Info $ "Directory already missing: " <> uploadDir
            removeFromMemory manager dbName
  where
    dbName :: Text
    dbName = dcName dbConfig
    tryIO :: IO a -> IO (Either SomeException a)
    tryIO = Control.Exception.try

deleteMatrixCache :: Text -> FilePath -> IO ()
deleteMatrixCache name sourcePath = do
    let zstdFile = Loader.matrixCacheFile name sourcePath
    cacheExists <- doesFileExist zstdFile
    when cacheExists $ do
        removeFile zstdFile
        reportProgress Info $ "Deleted cache: " ++ zstdFile

{- | The solver for a database, over the technosphere triples it holds.
Factorization is lazy, so this costs nothing until the first query.
-}
solverFor :: Text -> Database -> IO SharedSolver
solverFor dbName db =
    createSharedSolver dbName (dbTechnosphereTriples db) (fromIntegral (dbActivityCount db))

{- | Run with the loaded database at these settings and a solver for it, or
say why the settings give none. The solver is the loaded one when no entry of
the technosphere moved, and the loaded one corrected by the columns that moved
when they are few enough for the correction to stay small. Otherwise, and when
the correction is refused, it is a solver of its own, factorised for this
action and dropped with it. A refused correction says the changed matrix is
singular, and only its factorisation tells which demands that leaves without
an answer, so that the others are answered. One such
action runs at a time: each holds a whole factorisation beside the loaded one.
-}
withSettings :: forall a. DatabaseManager -> Text -> (Database, SharedSolver) -> [Setting] -> (Database -> SharedSolver -> IO a) -> IO (Either Text a)
withSettings manager dbName (before, loaded) settings act = do
    unitConfig <- getMergedUnitConfig manager
    either (pure . Left) (uncurry solveAt) (parameterised unitConfig before settings)
  where
    solveAt :: M.Map ProcessId Activity -> Database -> IO (Either Text a)
    solveAt changed after = case technosphereChange (M.keysSet changed) before after of
        [] -> Right <$> act after loaded
        change
            | correctable (length change) ->
                correctedFor loaded change >>= maybe (factorised after) (fmap Right . act after)
            | otherwise -> factorised after

    factorised :: Database -> IO (Either Text a)
    factorised after = fmap Right . withMVar (dmFactorisationLock manager) $ \() -> solverFor dbName after >>= act after

    {- A correction beats a new factorisation while it stays small: its k dense
    columns under 64 MB, and k itself bounded, since its k×k elimination grows
    as k³ where a factorisation does not. -}
    correctable :: Int -> Bool
    correctable k = k <= 128 && k * fromIntegral (dbActivityCount before) * 8 <= 64 * 1024 * 1024

{- | Run with the loaded database at these settings, the same database with
its blocks of several products divided as an ILCD export writes them
('Child.dividedAsExported'), and a solver for the divided one; or say why the
settings give no database. The settings apply before the division, so a block
is divided as its amounts stand at those values. The division is factorised
once, under the lock 'withSettings' holds for its own: the action must not
take it again. 'Child.NoDivision' when there is nothing to divide, without
applying the settings. The action takes the database at the settings, then
the divided one with its solver.
-}
withBlocksDivided :: DatabaseManager -> Text -> Database -> [Setting] -> (Database -> (Database, SharedSolver) -> IO a) -> IO (Either Text (Child.ExportDivision a))
withBlocksDivided manager dbName before settings act = do
    unitConfig <- getMergedUnitConfig manager
    if not (any (isJust . dividedAsWritten unitConfig (dbUnits before)) (dbActivities before))
        then pure (Right Child.NoDivision)
        else case if null settings then Right before else snd <$> parameterised unitConfig before settings of
            Left why -> pure (Left why)
            Right at ->
                Child.dividedAsExported unitConfig at >>= \case
                    Child.NoDivision -> pure (Right Child.NoDivision)
                    Child.DivisionRefused why -> pure (Right (Child.DivisionRefused why))
                    Child.Divided divided -> do
                        synonymDB <- atomically (mergedSynonyms manager)
                        withMVar (dmFactorisationLock manager) $ \() -> do
                            Right . Child.Divided <$> (act at =<< withRuntime dbName synonymDB divided)

{- | The gap index of a database the engine does not hold under its name, such
as one an export divided for itself, built for the caller and kept nowhere: the
cache under the name keeps the index of the database loaded there.
-}
gapIndexOf :: DatabaseManager -> Text -> Database -> IO GapIndex
gapIndexOf manager dbName db = do
    gaps <- Control.Exception.evaluate (scannedGaps db)
    Control.Exception.evaluate =<< atomically (answeredGaps manager dbName db gaps)

-- | The gaps of a database, the links each answers to the databases it declares and the engine holds.
answeredGaps :: DatabaseManager -> Text -> Database -> GapIndex -> STM GapIndex
answeredGaps manager dbName db gaps = do
    declared <- maybe [] (dependsNames . dcDepends) . M.lookup dbName <$> readTVar (dmAvailableDbs manager)
    loaded <- readTVar (dmLoadedDbs manager)
    pure (withLinksAnswered (linkCheckIn (fmap ldDatabase . (`M.lookup` loaded))) declared db gaps)

{- | Install a loaded database and the index built from it under one name.

The two maps move together or not at all: a reader that finds the database
without its index gets one that cross-database linking cannot see into, and
nothing would report the gap. The index is built under the synonym sets read in
the same transaction, so a set loaded while the database was being read cannot
leave it numbered as the sets were before.
-}
publishLoaded :: DatabaseManager -> Text -> LoadedDatabase -> STM ()
publishLoaded manager dbName loaded = do
    synonymDB <- mergedSynonyms manager
    modifyTVar' (dmLoadedDbs manager) (M.insert dbName loaded)
    modifyTVar' (dmIndexedDbs manager) (M.insert dbName (indexOf dbName synonymDB loaded))

{- | The index cross-database linking reads a loaded database through. One read
from EcoSpold 1 is also indexed under the products openLCA made of its
processes, if it came from openLCA: an openLCA package built on it names them so.
-}
indexOf :: Text -> SynonymDB -> LoadedDatabase -> IndexedDatabase
indexOf dbName synonymDB loaded
    | dcFormat (ldConfig loaded) == Just Upload.EcoSpold1 = keyedAsOpenLca (productKeys processes) built
    | otherwise = built
  where
    db = ldDatabase loaded
    built = buildIndexedDatabaseFromDB dbName synonymDB db
    processes =
        [ (key, act)
        | (pid, key) <- zip [0 ..] (V.toList (dbProcessIdTable db))
        , Just act <- [getActivity db pid]
        ]

{- | Install a database a relink changed, beside the index already published
with it. A relink rewrites the links to other databases, the dependencies and
the linking counts ('relinkPlan'), none of which the index reads: it is built
from the processes, the flows and the synonyms, and 'reindexLoaded' builds it
again when the synonyms change. Building it here cost a load as much as the
relink itself. A database unloaded while it was being relinked stays unloaded.
-}
publishRelinked :: DatabaseManager -> Text -> LoadedDatabase -> STM ()
publishRelinked manager dbName loaded = modifyTVar' (dmLoadedDbs manager) (M.adjust (const loaded) dbName)

-- | Helper to remove database from in-memory maps only
removeFromMemory :: DatabaseManager -> Text -> IO (Either Text ())
removeFromMemory manager dbName = do
    -- What the engine kept for it goes with it: a database uploaded again
    -- under its name starts unsettled.
    withMVar (dmDependencyLock manager) $ \() -> do
        atomically $ do
            modifyTVar' (dmAvailableDbs manager) (M.delete dbName)
            modifyTVar' (dmStagedDbs manager) (M.delete dbName)
            modifyTVar' (dmStagingDbs manager) (S.delete dbName)
        configs <- readTVarIO (dmAvailableDbs manager)
        writeKept [dbName] (M.elems configs) >>= either (reportProgress Warning . notForgotten) pure
    reportProgress Info $ "Removed database: " <> T.unpack dbName
    return $ Right ()
  where
    notForgotten :: Text -> String
    notForgotten err = "The dependencies kept for " <> T.unpack dbName <> " stay in the file until its next change: " <> T.unpack err

--------------------------------------------------------------------------------
-- Staged Database Operations
--------------------------------------------------------------------------------

{- | A file a database ships with one of its literature entries, by the path
the entry lists it under. Only a path the documentation lists is read, and
only when the file it names, links resolved, lies inside the database's own
directory: an uploaded archive can hold a link pointing anywhere.
-}
readDocumentFile :: DatabaseManager -> Text -> Text -> IO (Either Text BS.ByteString)
readDocumentFile manager dbName path = runExceptT $ do
    (docs, config) <-
        ExceptT $
            loadedOrStaged
                (\ld -> (dbDocumentation (ldDatabase ld), ldConfig ld))
                (\sd -> (sdbDocumentation (sdSimpleDB sd), sdConfig sd))
                manager
                dbName
    unless (path `elem` concatMap documentFiles (dbdocLiterature docs)) $
        throwE ("The documentation of " <> dbName <> " lists no file " <> path)
    root <- ExceptT (resolveDataPath (dcPath config) >>= traverse Upload.findDataDirectory)
    let file = root </> T.unpack path
    present <- liftIO (doesFileExist file)
    unless present $
        throwE ("The documentation of " <> dbName <> " lists " <> path <> ", which its package does not hold")
    inside <- liftIO (isPrefixOf <$> (addTrailingPathSeparator <$> canonicalizePath root) <*> canonicalizePath file)
    unless inside $
        throwE ("The documentation of " <> dbName <> " lists " <> path <> ", which leads out of its package")
    liftIO (BS.readFile file)

{- | Supplier-gap report for a loaded or staged database: what is still
missing to fully supply its demands from the pinned dependencies, aggregated
per (product, location, unit) with the consumers that demand it.
-}
databaseGapReport :: DatabaseManager -> Text -> IO (Either Text Loader.GapReport)
databaseGapReport manager dbName =
    loadedOrStaged
        (Loader.gapReportForLoaded dbName . ldDatabase)
        (\staged -> Loader.gapReportInPreparation dbName (sdBlocks staged) (sdSimpleDB staged) (sdLinkingStats staged))
        manager
        dbName

{- | Dataset-soundness report for a loaded or staged database: the structural
defects a score can't reveal. Both phases reduce to the same pure scan, so a
maker gets the same answer before and after building the matrices.
-}
databaseQualityReport :: DatabaseManager -> Text -> IO (Either Text Quality.QualityReport)
databaseQualityReport manager dbName =
    loadedOrStaged
        (Quality.qualityReport dbName . toSimpleDatabase . ldDatabase)
        (Quality.qualityReport dbName . sdSimpleDB)
        manager
        dbName

-- | What the named database gives, read from it loaded when it is, else staged; refused when it is neither.
loadedOrStaged :: (LoadedDatabase -> r) -> (StagedDatabase -> r) -> DatabaseManager -> Text -> IO (Either Text r)
loadedOrStaged ofLoaded ofStaged manager dbName = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    pure $ case (M.lookup dbName loadedDbs, M.lookup dbName stagedDbs) of
        (Just loaded, _) -> Right (ofLoaded loaded)
        (Nothing, Just staged) -> Right (ofStaged staged)
        (Nothing, Nothing) -> Left ("Database not loaded: " <> dbName)

{- | Characterization-coverage report: the database flows a method collection
scores only through a name bridge (synonym/CAS), which an exact-name consumer
would score as zero. One entry per loaded collection when @mCollection@ is
'Nothing'; a single named collection otherwise (an error if it isn't loaded).

Needs a built database (the coverage probe reads the method tables), so unlike
the quality report it is loaded-only: no staged answer. Computed per request
on top of the per-method table and mapping caches; if it proves slow at
ecoinvent scale, the upgrade path is a @(db, collection)@-keyed cache beside
'mapMethodToTablesCached'.
-}

{- | Replay the CF cascade for one flow under one method, so a caller can say
why that flow scores with the factor it does.

The flow is looked up in the merged metadata, not the one database, because
that is what scoring reads: a flow arriving from a dependency is characterized
by the same tables and must be explainable by them too.
-}
explainFlowFactor ::
    DatabaseManager ->
    Text ->
    CollectionName ->
    Database ->
    Method ->
    UUID ->
    IO (Either Text (BiosphereFlow, Explain.CFExplanation))
explainFlowFactor manager dbName collection db method fid = do
    (mFlows, mUnits) <- getMergedFlowMetadata manager dbName
    unitCfg <- getMergedUnitConfig manager
    tables <- mapMethodToTablesCached manager dbName collection db method
    pure $ case M.lookup fid mFlows of
        Nothing -> Left ("No such flow in " <> dbName <> ": " <> T.pack (show fid))
        Just flow -> Right (flow, Explain.explainFlowCF unitCfg mUnits tables fid flow)

-- | What every collection asked about makes of one flow of a database.
data FlowFactors = FlowFactors
    { ffFlow :: !BiosphereFlow
    , ffCollections :: ![CollectionExplanation]
    }

-- | One collection's methods, each with what its factor lookup made of the flow.
data CollectionExplanation = CollectionExplanation
    { cxCollection :: !CollectionName
    , cxMethods :: ![MethodExplanation]
    }

data MethodExplanation = MethodExplanation
    { mxMethod :: !Method
    , mxExplanation :: !Explain.CFExplanation
    }

{- | 'explainFlowFactor' for every method of every loaded collection, or of the
one named: the answer to "does this flow count anywhere?" without first knowing
which method to ask. The tables are the cached ones scoring reads, built one
method at a time when a collection arrives after the database, as the warm-up
builds them.
-}
flowFactors :: DatabaseManager -> Text -> Database -> Maybe Text -> UUID -> IO (Either Text FlowFactors)
flowFactors manager dbName db mCollection fid = do
    loadedMethods <- readTVarIO (dmLoadedMethods manager)
    (mFlows, mUnits) <- getMergedFlowMetadata manager dbName
    unitCfg <- getMergedUnitConfig manager
    let explainIn :: BiosphereFlow -> (Text, MethodCollection) -> IO CollectionExplanation
        explainIn flow (collName, mc) =
            CollectionExplanation (CollectionName collName)
                <$> mapM (explainOne flow (CollectionName collName)) (mcMethods mc)
        explainOne :: BiosphereFlow -> CollectionName -> Method -> IO MethodExplanation
        explainOne flow collection method =
            MethodExplanation method . (\tables -> Explain.explainFlowCF unitCfg mUnits tables fid flow)
                <$> mapMethodToTablesCached manager dbName collection db method
    traverse
        (\(flow, cols) -> FlowFactors flow <$> mapM (explainIn flow) cols)
        ((,) <$> knownFlow mFlows <*> loadedCollectionsNamed mCollection loadedMethods)
  where
    knownFlow :: BioFlowDB -> Either Text BiosphereFlow
    knownFlow = maybe (Left ("No such flow in " <> dbName <> ": " <> T.pack (show fid))) Right . M.lookup fid

-- | Those of the loaded databases a database draws suppliers from.
loadedDependencies :: Map Text LoadedDatabase -> Database -> [Database]
loadedDependencies loadedDbs db = [ldDatabase ld | name <- dbDependsOn db, Just ld <- [M.lookup name loadedDbs]]

{- | Everything an edit is judged against: the database it applies to, the
dependencies its suppliers may live in, and the units its amounts are stated
in. The same context serves a live edit and a replay, which is what keeps the
two from disagreeing about what is valid.
-}
authorContext :: DatabaseManager -> Database -> IO AuthorContext
authorContext manager db = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    unitConfig <- getMergedUnitConfig manager
    pure (editingContext unitConfig db (loadedDependencies loadedDbs db))

-- | Emissions or resources asked about before any line holds them, in a process at this place.
data Announcement = Announcement
    { anFlows :: ![Either Text NewFlow]
    -- ^ One that could not be read keeps its position, with the reason.
    , anPlace :: !Location
    -- ^ Empty when the process states none.
    , anCollection :: !(Maybe Text)
    -- ^ One collection, or every loaded one.
    }

-- | Why none of the flows is answered, in a sentence for whoever asked.
data AnnouncementFailure
    = UnknownCollection !Text
    | -- | A database changed between the reading of a flow and that of its tables: the same request can succeed.
      ChangedMeanwhile !Text
    deriving (Eq, Show)

-- | What each loaded collection would make of a flow.
data AnnouncedFlow = AnnouncedFlow
    { afFlow :: !NamedFlow
    , afCollections :: ![CollectionReach]
    }

data CollectionReach = CollectionReach
    { crCollection :: !CollectionName
    , crMethods :: ![MethodReach]
    , crWouldCountIn :: ![VT.Compartment]
    {- ^ For an emission no category counts, the other compartments where at
    least one would. Empty as soon as one counts it where it is.
    -}
    }

data MethodReach = MethodReach
    { mrMethod :: !Method
    , mrReach :: !Explain.CategoryReach
    }

{- | Which impact categories would count flows the database may not hold yet,
and for how much: what a write of them all followed by a score would say,
without the write.

The outer 'Left' is a request that is not answered at all; an inner one is a
flow that could not be read, or that the write would refuse, in its words.

As soon as one flow is new, all of them are matched together over the database
as the write would leave it. That leaves nothing in the caches
and says nothing in the log. When the database or a dependency holds them all,
the tables scoring keeps answer, built, kept and said in the log if they were
not yet; they read the synonyms the database was loaded with, where a write
reads those of now.

The flows no category of a collection counts are then matched once more, as
they were asked but for the compartment, in each one the collection names them
in ('writtenIn'). They are matched there all at once, with the others of the
request: the answer is for all of them moved. When a method has an exception
limited to one sub-compartment, the copies matched together can change each
other's list.
-}
announceFlows :: DatabaseManager -> LoadedDatabase -> Announcement -> IO (Either AnnouncementFailure [Either Text AnnouncedFlow])
announceFlows manager loaded asked = do
    methods <- readTVarIO (dmLoadedMethods manager)
    -- Read once: the flows are judged and matched among the same databases.
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    unitConfig <- getMergedUnitConfig manager
    synonyms <- getMergedSynonymDB manager
    cmap <- getMergedCompartmentMap manager
    let db = ldDatabase loaded
        ctx = withStatedUnits (map nfUnit (rights (anFlows asked))) (editingContext unitConfig db (loadedDependencies loadedDbs db))
        judged = map (>>= flowNamed ctx) (anFlows asked)
        flows = flowsWritten (rights judged)
        units = M.unions (map dbUnits (acDb ctx : metadataSources dbName loadedDbs))
        reading = Explain.PlaceReading{Explain.prUnits = unitConfig, Explain.prUnitDB = units, Explain.prHierarchy = dmLocationHierarchy manager, Explain.prPlace = place}

        -- The tables over the database as a write of these flows would leave it.
        tablesWith :: BioFlowDB -> CollectionName -> Method -> IO MethodTables
        tablesWith added =
            let written = withFlows added (acDb ctx){dbSynonymDB = Just synonyms}
                closure = flowClosure written (dependencyClosure loadedDbs dbName)
             in \collection -> tablesKeptNowhere manager MatchBasis{mbCollection = collection, mbDatabase = written, mbClosure = closure, mbFlows = added, mbUnits = units}

        tablesNow :: CollectionName -> Method -> IO MethodTables
        tablesNow
            | all alreadyHeld (rights judged) = \collection -> mapMethodToTablesCached manager dbName collection db
            | otherwise = tablesWith flows

        -- A flow as it was asked but for the compartment, in each other one the collection names it in.
        movesIn :: MethodCollection -> NewFlow -> BiosphereFlow -> [Move]
        movesIn collection new flow =
            [ Move{mvFrom = bfId flow, mvTo = there, mvFlow = moved}
            | there <- nubOrd (writtenIn cmap synonyms Substance{suName = nfName new, suNumbers = catMaybes [validCas (bfCAS flow), nfCas new]} (concatMap methodFactors (mcMethods collection)))
            , Right moved <- [flowNamed ctx new{nfCompartment = there}]
            , bfId (flowOf moved) /= bfId flow
            ]

        reachesIn :: (Text, MethodCollection) -> IO CollectionReaches
        reachesIn (name, collection) = do
            here <- flowsReached reading (tablesNow (CollectionName name)) flows collection
            let moves = concat [movesIn collection (numberedAs written new) flow | (Right new, Right named) <- zip (anFlows asked) judged, let written = asWritten flows named, let flow = flowOf written, not (countedAmong here (bfId flow))]
                moved = M.union flows (flowsWritten (map mvFlow moves))
            there <- if null moves then pure [] else flowsReached reading (tablesWith moved (CollectionName name)) moved collection
            pure
                CollectionReaches
                    { csName = CollectionName name
                    , csHere = here
                    , csElsewhere = groupInOrder [(mvFrom move, mvTo move) | move <- moves, countedAmong there (bfId (flowOf (mvFlow move)))]
                    }
    case loadedCollectionsNamed (anCollection asked) methods of
        Left notLoaded -> pure (Left (UnknownCollection notLoaded))
        Right collections -> do
            reaches <- mapM reachesIn (if M.null flows then [] else collections)
            pure (traverse (traverse (announcedIn reaches . asWritten flows)) judged)
  where
    dbName :: Text
    dbName = dcName (ldConfig loaded)

    -- Trimmed, as the write trims the place of a process.
    place :: Location
    place = let Location typed = anPlace asked in Location (T.strip typed)

    alreadyHeld :: NamedFlow -> Bool
    alreadyHeld (Held _) = True
    alreadyHeld (Introduced _) = False

    -- With the CAS number the other entries of the same new flow leave it; a held flow's is not the write's to give.
    numberedAs :: NamedFlow -> NewFlow -> NewFlow
    numberedAs (Held _) new = new
    numberedAs (Introduced flow) new = new{nfCas = validCas (bfCAS flow)}

    countedAmong :: [FlowsReached] -> UUID -> Bool
    countedAmong reached fid = not (null [() | FlowsReached{frByFlow = byFlow} <- reached, Just (Explain.Counts _) <- [M.lookup fid byFlow]])

    announcedIn :: [CollectionReaches] -> NamedFlow -> Either AnnouncementFailure AnnouncedFlow
    announcedIn reaches named = AnnouncedFlow named <$> mapM (collectionReach (flowOf named)) reaches

    collectionReach :: BiosphereFlow -> CollectionReaches -> Either AnnouncementFailure CollectionReach
    collectionReach flow reaches = do
        found <- forM (csHere reaches) $ \reached -> maybe (Left (changedMeanwhile flow)) (Right . MethodReach (frMethod reached)) (M.lookup (bfId flow) (frByFlow reached))
        pure CollectionReach{crCollection = csName reaches, crMethods = found, crWouldCountIn = nubOrd (foldMap toList (M.lookup (bfId flow) (csElsewhere reaches)))}

    changedMeanwhile :: BiosphereFlow -> AnnouncementFailure
    changedMeanwhile flow =
        ChangedMeanwhile ("the loaded databases changed while \"" <> bfName flow <> "\" was looked up, so the impact categories were read without it; ask again")

-- | What a method makes of each flow its tables were read with.
data FlowsReached = FlowsReached
    { frMethod :: !Method
    , frByFlow :: !(Map UUID Explain.CategoryReach)
    }

-- | An emission put in another compartment than its own.
data Move = Move
    { mvFrom :: !UUID
    -- ^ The flow where it was asked.
    , mvTo :: !VT.Compartment
    , mvFlow :: !NamedFlow
    }

-- | What a collection makes of the flows of a request, and where it would count those it does not.
data CollectionReaches = CollectionReaches
    { csName :: !CollectionName
    , csHere :: ![FlowsReached]
    , csElsewhere :: !(Map UUID (NonEmpty VT.Compartment))
    }

flowsReached :: Explain.PlaceReading -> (Method -> IO MethodTables) -> BioFlowDB -> MethodCollection -> IO [FlowsReached]
flowsReached reading tablesOf flows collection =
    acrossCapabilities (\method -> FlowsReached method <$> reachedBy method) (mcMethods collection)
  where
    reachedBy :: Method -> IO (Map UUID Explain.CategoryReach)
    reachedBy method = do
        tables <- tablesOf method
        -- Forced, or the answer holds the tables of every method until it is read.
        mapM (Control.Exception.evaluate . Explain.reachAt reading tables) (M.restrictKeys flows (mtJudged tables))

-- | The tables of a method over a basis no cache may hold.
tablesKeptNowhere :: DatabaseManager -> MatchBasis -> Method -> IO MethodTables
tablesKeptNowhere manager basis method = do
    matched <- matchedOn manager basis method
    expanded <- effectiveOn manager basis method (mlLines matched)
    ftTables <$> flowTablesOn manager basis expanded method

flowOf :: NamedFlow -> BiosphereFlow
flowOf (Held found) = fbFlow found
flowOf (Introduced flow) = flow

{- | The flows a write of all these would leave. Two entries of one name,
compartment and unit are one flow, with the CAS number the last to state one gives.
-}
flowsWritten :: [NamedFlow] -> BioFlowDB
flowsWritten named = M.fromListWith keepNumber [(bfId flow, flow) | flow <- map flowOf named]
  where
    keepNumber :: BiosphereFlow -> BiosphereFlow -> BiosphereFlow
    keepNumber later earlier
        | bfCAS later == CasAbsent = earlier
        | otherwise = later

-- | The flow as the others of its request leave it ('flowsWritten').
asWritten :: BioFlowDB -> NamedFlow -> NamedFlow
asWritten _ (Held found) = Held found
asWritten flows (Introduced flow) = Introduced (M.findWithDefault flow (bfId flow) flows)

-- | The database with these flows, found by name and by CAS as a write leaves them.
withFlows :: BioFlowDB -> Database -> Database
withFlows added db = db{dbBioFlows = flows, dbFlowsByName = buildFlowNameIndex flows, dbFlowsByCAS = buildFlowCASIndex flows}
  where
    flows :: BioFlowDB
    flows = M.union added (dbBioFlows db)

-- | The named collection, which must be loaded, or every loaded one, by name.
loadedCollectionsNamed :: Maybe Text -> Map Text MethodCollection -> Either Text [(Text, MethodCollection)]
loadedCollectionsNamed sel loaded = case sel of
    Just name -> maybe (Left ("Method collection not loaded: " <> name)) (\mc -> Right [(name, mc)]) (M.lookup name loaded)
    Nothing -> Right (M.toList loaded)

databaseCoverageReport :: DatabaseManager -> Text -> Maybe Text -> IO (Either Text Coverage.CoverageReport)
databaseCoverageReport manager dbName mCollection = do
    mLoaded <- getDatabase manager dbName
    loadedMethods <- readTVarIO (dmLoadedMethods manager)
    case mLoaded of
        Nothing -> pure (Left ("Database not loaded: " <> dbName))
        Just loaded -> do
            let db = ldDatabase loaded
            case loadedCollectionsNamed mCollection loadedMethods of
                Left err -> pure (Left err)
                Right cols -> do
                    bridges <- mapM (collectionBridgesFor db) cols
                    pure (Right (Coverage.CoverageReport dbName bridges))
  where
    collectionBridgesFor :: Database -> (Text, MethodCollection) -> IO Coverage.CollectionBridges
    collectionBridgesFor db (collName, mc) = do
        let methods = mcMethods mc
        tables <- mapM (mapMethodToTablesCached manager dbName (CollectionName collName) db) methods
        mappings <- mapM (readMethodMappings manager dbName (CollectionName collName) db) methods
        let characterized = S.size (S.unions (map (\t -> characterizedFlowIds (dbUnits db) t (dbBioFlows db)) tables))
            total = length (biosphereFlowIds db)
        pure (Coverage.collectionBridges collName total characterized mappings)

{- | Outcome of the atomic staging decision; 'NeedToStage' carries the config
read inside the same transaction, so no later (racy) re-lookup is needed.
-}
data StageAction = AlreadyDone | NeedToStage DatabaseConfig

{- | Get setup info for a database (for the setup page)
Works for both staged and loaded databases
Auto-stages uploaded databases if they're not yet staged
Uses STM to prevent concurrent staging of the same database
-}
getDatabaseSetupInfo :: DatabaseManager -> Text -> IO (Either SetupError DatabaseSetupInfo)
getDatabaseSetupInfo manager dbName = do
    action <- atomically decide
    case action of
        Left err -> return $ Left err
        Right AlreadyDone -> buildSetupResult manager dbName
        Right (NeedToStage dbConfig) -> do
            -- Do the slow work, ensuring we always unmark on exception
            stageResult <-
                Control.Exception.finally
                    (stageFromFiles dbConfig)
                    (atomically $ modifyTVar' (dmStagingDbs manager) (S.delete dbName))
            case stageResult of
                Left (SetupFailed err) -> do
                    reportProgress Error $ "Setup staging failed for " <> T.unpack dbName <> ": " <> T.unpack err
                    return $ Left $ SetupFailed err
                Left err -> return (Left err)
                Right () -> buildSetupResult manager dbName
  where
    {- Its files are all there is to a database nobody has worked on. One that
    was edited, relinked by a mapping or divided by a system model is more
    than them, and staged from them it would come back without that work: it
    is loaded instead, which replays it. -}
    stageFromFiles :: DatabaseConfig -> IO (Either SetupError ())
    stageFromFiles dbConfig = do
        worked <- moreThanItsFiles manager dbConfig
        if worked
            then pure (Left (SetupNotLoaded dbName))
            else first SetupFailed <$> stageUploadedDatabase manager dbConfig

    {- Already staged? already staging? need to stage? One transaction, so the
    answer cannot go stale between the reads, and the name is reserved in the
    same breath as the decision to stage it. -}
    decide :: STM (Either SetupError StageAction)
    decide = do
        stagedDbs <- readTVar (dmStagedDbs manager)
        loadedDbs <- readTVar (dmLoadedDbs manager)
        if M.member dbName stagedDbs || M.member dbName loadedDbs
            then pure (Right AlreadyDone)
            else do
                stagingDbs <- readTVar (dmStagingDbs manager)
                -- Another thread holds the name: block until it is done, then
                -- read again and find the database staged.
                when (S.member dbName stagingDbs) retry
                availableDbs <- readTVar (dmAvailableDbs manager)
                maybe notFound reserve (M.lookup dbName availableDbs)

    notFound :: STM (Either SetupError StageAction)
    notFound = pure (Left (SetupNotFound ("Database not found: " <> dbName)))

    -- Only an upload is staged on demand; a configured database is loaded or
    -- it is nothing.
    reserve :: DatabaseConfig -> STM (Either SetupError StageAction)
    reserve dbConfig
        | not (dcIsUploaded dbConfig) = pure (Left (SetupNotLoaded dbName))
        | otherwise = do
            modifyTVar' (dmStagingDbs manager) (S.insert dbName)
            pure (Right (NeedToStage dbConfig))

-- | Read current state and build setup info for a database
buildSetupResult :: DatabaseManager -> Text -> IO (Either SetupError DatabaseSetupInfo)
buildSetupResult manager dbName = do
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    availableDbs <- readTVarIO (dmAvailableDbs manager)
    indexedDbs <- readTVarIO (dmIndexedDbs manager)
    case M.lookup dbName stagedDbs of
        Just staged -> do
            let info = buildStagedSetupInfo staged availableDbs indexedDbs
            -- Populate available paths for uploaded databases
            if dcIsUploaded (sdConfig staged)
                then do
                    candidates <- discoverCandidatePaths (sdConfig staged)
                    return $ Right info{dsiAvailablePaths = candidates}
                else return $ Right info
        Nothing -> case M.lookup dbName loadedDbs of
            Just loaded ->
                return $ Right $ buildLoadedSetupInfo (ldConfig loaded) (ldDatabase loaded) availableDbs indexedDbs
            Nothing -> return $ Left $ SetupFailed $ "Failed to stage database: " <> dbName

{- | Link-resolution tally shared by the setup page and the finalize gate.
Both derive readiness from this one record, so "ready" and "can be finalized"
can never drift apart.
-}
data LinkCounts = LinkCounts
    { lcActivityCount :: !Int
    , lcTotalInputs :: !Int
    , lcUnlinked :: !Int
    , lcCrossDBLinks :: !Int
    {- ^ Demands a dependency answered, never the links made
    ('Loader.countAnsweredDemands').
    -}
    , lcLostSuppliers :: !Int
    {- ^ Demands whose supplier was recorded and that no database holds any more
    ('Loader.lostDemands'). Writing the recipes again repairs them, which takes
    an open database: they keep none from opening, and refuse the scores.
    -}
    }

-- | Inputs resolved inside the database itself.
lcInternalLinks :: LinkCounts -> Int
lcInternalLinks lc = max 0 (lcTotalInputs lc - lcUnlinked lc)

{- | Inputs no link, internal or cross-DB, resolves, a supplier that is gone
apart. The subtraction needs no floor: a lost supplier is a demand no link
answers, so 'Loader.countAnsweredDemands' leaves it out, and both read the same
inputs 'Loader.countUnlinkedExchanges' counts.
-}
lcUnresolvedLinks :: LinkCounts -> Int
lcUnresolvedLinks lc = lcUnlinked lc - lcCrossDBLinks lc - lcLostSuppliers lc

{- | A staged database's config on the dependencies it was linked within,
which finalizing keeps: settled or not, those are the ones it needs.
-}
stagedPin :: StagedDatabase -> DatabaseConfig
stagedPin staged = (sdConfig staged){dcDepends = Settled Found (sdSelectedDeps staged)}

-- | Tally for a staged database, from its parsed activities and linking stats.
stagedLinkCounts :: StagedDatabase -> LinkCounts
stagedLinkCounts staged =
    LinkCounts
        { lcActivityCount = M.size (sdbActivities (sdSimpleDB staged))
        , lcTotalInputs = Loader.countTotalTechInputs sdb
        , lcUnlinked = Loader.countUnlinkedExchanges sdb
        , lcCrossDBLinks = Loader.countAnsweredDemands sdb (Loader.cdlLinks (sdLinkingStats staged))
        , lcLostSuppliers = length (Loader.lostDemandsInPreparation (sdBlocks staged) (sdSimpleDB staged) (sdLinkingStats staged))
        }
  where
    sdb :: SimpleDatabase
    sdb = Loader.demandsOnce (sdBlocks staged) (sdSimpleDB staged)

{- | Tally for a loaded database. Counts are recomputed from the activity set
via the same predicate as the staged path ('Loader.countUnlinkedExchanges'),
not read from 'dbLinkingStats': the stats only track nil-link / cross-DB
resolution and are blind to dangling internal links (non-nil 'activityLinkId'
pointing at an activity the database doesn't ship). A database bulk-loaded
from config bypasses the finalize gate, so without this it would report a
partial EcoSpold2 import as 100% ready while the matrix silently drops those
inputs.
-}
loadedLinkCounts :: Database -> LinkCounts
loadedLinkCounts db =
    LinkCounts
        { lcActivityCount = fromIntegral (dbActivityCount db)
        , lcTotalInputs = Loader.countTotalTechInputs sdb
        , lcUnlinked = Loader.countUnlinkedExchanges sdb
        , lcCrossDBLinks = Loader.countAnsweredDemands sdb (dbCrossDBLinks db)
        , lcLostSuppliers = length (Loader.lostDemands db)
        }
  where
    sdb :: SimpleDatabase
    sdb = Loader.demandsOnce (dbBlocks db) (toSimpleDatabase db)

{- | Percentage of resolved inputs (0-100); an inputless database is complete.
No ceiling is needed: every count here is a count of inputs, and the two
resolved ones split the inputs rather than overlap.
-}
lcCompleteness :: LinkCounts -> Double
lcCompleteness lc
    | lcTotalInputs lc > 0 =
        100.0 * fromIntegral (lcInternalLinks lc + lcCrossDBLinks lc) / fromIntegral (lcTotalInputs lc)
    | otherwise = 100.0

{- | Why a database cannot be finalized: 'Nothing' means ready. The setup
page's 'dsiIsReady' is the 'isNothing' of this, so the ready badge and the
finalize gate always agree. A database read from its journal holds the processes
written into it, none when it was just created: that empty is no failed read.
-}
notReadyReason :: Reading -> LinkCounts -> Maybe Text
notReadyReason reading lc
    | lcActivityCount lc == 0
    , reading /= FromJournal =
        Just "database contains 0 processes. The data file may be corrupted or in an unsupported format."
    | lcUnresolvedLinks lc > 0 =
        Just $
            T.pack (show (lcUnresolvedLinks lc))
                <> " unresolved inputs. Add dependencies to resolve them first."
    | otherwise = Nothing

{- | One product no dependency supplied: each request made for it, and the
demands it left unsupplied. A product is the unit a list is capped by, so a
product asked for at twelve locations cannot push every other one off it.
-}
newtype MissingProduct = MissingProduct (NonEmpty (SupplierRequest, Map BlockerReason Int))

-- | What a database asks for and does not find, however it was looked for.
data Unanswered = Unanswered
    { uaRefused :: !(Map SupplierRequest UnresolvedProduct)
    -- ^ Looked for by what the input says, with the reasons the matcher gave.
    , uaDangling :: !(Map Text Int)
    -- ^ Products bought from an identifier that no database holds.
    , uaLost :: ![Loader.GapEdge]
    -- ^ Bought from a supplier that was recorded, and is gone.
    }

{- | Rank missing products by the demands all their requests left unsupplied,
and each product's requests by their own. Nil-link gaps carry the rich blockers
the attribute matcher produced; dangling non-nil gaps are tagged 'NoNameMatch'
and name neither an activity nor a location: a reference by identifier names
no activity, and the per-triple subtraction cannot say which location is the
covered one. A supplier that is gone names none either, and no name is looked
for in its place.
-}
rankMissingProducts :: Unanswered -> [MissingProduct]
rankMissingProducts unanswered =
    sortOn (Down . productDemands) (MissingProduct . NE.sortWith (Down . sum . snd) <$> M.elems byProduct)
  where
    requests :: Map SupplierRequest (Map BlockerReason Int)
    requests =
        M.unionsWith
            (M.unionWith (+))
            [ reasonCounts <$> uaRefused unanswered
            , M.fromList [(byIdentifier name Nothing, M.singleton (blockerReason NoNameMatch) count) | (name, count) <- M.toList (uaDangling unanswered)]
            , M.fromListWith (M.unionWith (+)) [(byIdentifier (Loader.gapFlowName lost) (Loader.gapRecorded lost), M.fromList [(reason, 1) | reason <- NE.toList (Loader.gapReasons (Loader.gapReason lost))]) | lost <- uaLost unanswered]
            ]
    byIdentifier :: Text -> Maybe RecordedSupplier -> SupplierRequest
    byIdentifier name recorded = SupplierRequest{srProduct = name, srActivity = Nothing, srLocation = LocationNone, srRecorded = recorded}
    byProduct :: Map Text (NonEmpty (SupplierRequest, Map BlockerReason Int))
    byProduct = groupInOrder [(srProduct request, entry) | entry@(request, _) <- M.toList requests]
    productDemands :: MissingProduct -> Int
    productDemands (MissingProduct entries) = sum (sum . snd <$> entries)

{- | Project one ranked missing product onto its wire shape: one row per
activity asked for and reason it was refused for, biggest first, so an activity
blocked two ways is read as two and never as one of them carrying the other's
demands. The locations are listed on the row rather than split into rows of
their own, for the reason 'reasonsOf' gives.
-}
missingSuppliersOf :: MissingProduct -> [MissingSupplier]
missingSuppliersOf (MissingProduct entries) =
    concatMap rowsOf (sortOn (Down . sum . fmap (sum . snd)) (M.elems byActivity))
  where
    byActivity :: Map (Maybe Text) (NonEmpty (SupplierRequest, Map BlockerReason Int))
    byActivity = groupInOrder [(srActivity request, entry) | entry@(request, _) <- NE.toList entries]

    rowsOf :: NonEmpty (SupplierRequest, Map BlockerReason Int) -> [MissingSupplier]
    rowsOf requests =
        [ MissingSupplier
            { msProductName = srProduct asked
            , msSupplierActivity = srActivity asked
            , msCount = n
            , msLocation = Nothing
            , msLocations = locationsRefusedFor (brReason reason) requests
            , msReason = brReason reason
            , msDetail = brDetail reason
            }
        | (reason, n) <- reasonsOf (M.unionsWith (+) (snd <$> NE.toList requests))
        ]
      where
        asked :: SupplierRequest
        asked = fst (NE.head requests)

    locationsRefusedFor :: Text -> NonEmpty (SupplierRequest, Map BlockerReason Int) -> [Text]
    locationsRefusedFor code requests =
        [ loc
        | (request, reasons) <- NE.toList requests
        , any ((== code) . brReason) (M.keys reasons)
        , Just loc <- [statedCode (srLocation request)]
        ]

{- | Missing-supplier list for a staged database: rich blockers from the
linking stats, dangling background links a partial import leaves behind
('Loader.collectStagedDanglingProductNames') and recorded suppliers that are
gone, ranked by demand.
-}
stagedMissingProducts :: Map UUID Block -> SimpleDatabase -> CrossDBLinkingStats -> [MissingProduct]
stagedMissingProducts blocks sdb stats =
    rankMissingProducts
        Unanswered
            { uaRefused = cdlUnresolvedRequests stats
            , uaDangling = Loader.collectStagedDanglingProductNames (Loader.demandsOnce blocks sdb) (cdlLinks stats)
            , uaLost = Loader.lostDemandsInPreparation blocks sdb stats
            }

{- | Assemble the wire record from the shared tally, the single place the
completeness, readiness, and linking-stats fields are filled, for both the
staged and the loaded builder. availablePaths is filled in by
'buildSetupResult' for uploaded databases (requires IO).
-}

-- | Which of the two builders below is asking.
data SetupOrigin = FromStaged | FromLoaded

-- | The tally one setup record is assembled from.
data SetupSource = SetupSource
    { ssConfig :: !DatabaseConfig
    , ssCounts :: !LinkCounts
    , ssStats :: !CrossDBLinkingStats
    , ssMissing :: ![MissingProduct]
    , ssDependencies :: ![DependencyChoice]
    , ssOrigin :: !SetupOrigin
    , ssDocumentation :: !DatabaseDocumentation
    , ssLicence :: !Licence
    , ssSystemModels :: ![Text]
    , ssConfigs :: !(Map Text DatabaseConfig)
    }

setupInfoFrom :: SetupSource -> DatabaseSetupInfo
setupInfoFrom SetupSource{..} =
    DatabaseSetupInfo
        { dsiName = dcName ssConfig
        , dsiDisplayName = dcDisplayName ssConfig
        , dsiActivityCount = lcActivityCount ssCounts
        , dsiInputCount = lcTotalInputs ssCounts
        , dsiCompleteness = lcCompleteness ssCounts
        , dsiInternalLinks = lcInternalLinks ssCounts
        , dsiCrossDBLinks = lcCrossDBLinks ssCounts
        , dsiUnresolvedLinks = lcUnresolvedLinks ssCounts
        , dsiLostSuppliers = lcLostSuppliers ssCounts
        , -- The ten worst products, every activity and reason each was refused
          -- for: capping the rows instead would drop the later activities of the
          -- last product, which is the collapse this list exists to avoid.
          dsiMissingSuppliers = concatMap missingSuppliersOf (take 10 ssMissing)
        , dsiDependencies = ssDependencies
        , dsiIsReady = isNothing (notReadyReason (dcReading ssConfig) ssCounts)
        , dsiUnknownUnits = S.toList (cdlUnknownUnits ssStats)
        , dsiLocationFallbacks = deduplicateFallbacks (cdlLocationFallbacks ssStats)
        , dsiLocationUnresolved = deduplicateUnresolved (cdlLocationUnresolved ssStats)
        , dsiAttributeFallbacks = deduplicateAttributeFallbacks (cdlAttributeFallbacks ssStats)
        , dsiSupplierAmbiguities = deduplicateSupplierAmbiguities (cdlSupplierAmbiguities ssStats)
        , dsiDataPath = T.pack (dcPath ssConfig)
        , dsiAvailablePaths = []
        , dsiIsLoaded = case ssOrigin of
            FromStaged -> False
            FromLoaded -> True
        , dsiDocumentation = ssDocumentation
        , dsiLicence = ssLicence
        , dsiRelease = dcRelease ssConfig
        , dsiSystemModels = ssSystemModels
        , dsiRequiredReleases = requiredReleases ssConfigs ssConfig
        }

{- | The five fields a relink writes back onto a staged database. One place,
because the staged relink and the two dependency mutators all write exactly
these and would otherwise drift apart.
-}
withRelinkedDeps :: [Text] -> Maybe SupplierMapping -> CrossDBLinkingStats -> StagedDatabase -> StagedDatabase
withRelinkedDeps newDeps mapping newStats staged =
    staged
        { sdSelectedDeps = newDeps
        , sdSupplierMapping = mapping
        , sdCrossDBLinks = Loader.cdlLinks newStats
        , sdLinkingStats = newStats
        , sdMissingProducts = stagedMissingProducts (sdBlocks staged) (sdSimpleDB staged) newStats
        }

-- | Build setup info from a staged database
buildStagedSetupInfo :: StagedDatabase -> Map Text DatabaseConfig -> Map Text IndexedDatabase -> DatabaseSetupInfo
buildStagedSetupInfo staged configs indexedDbs =
    let stats = sdLinkingStats staged
     in setupInfoFrom
            SetupSource
                { ssConfig = sdConfig staged
                , ssCounts = stagedLinkCounts staged
                , ssStats = stats
                , ssMissing = sdMissingProducts staged
                , ssDependencies =
                    buildDependencyChoices
                        (dcName (sdConfig staged))
                        (sdSelectedDeps staged)
                        (crossDBRedundantSources (cdlLinks stats) (sdSelectedDeps staged))
                        configs
                        indexedDbs
                , ssOrigin = FromStaged
                , ssDocumentation = sdbDocumentation (sdSimpleDB staged)
                , ssLicence = licenceOf configs (sdConfig staged)
                , ssSystemModels = systemModelsRead (sdbActivities (sdSimpleDB staged))
                , ssConfigs = configs
                }

{- | Build setup info from a loaded database (already finalized). Counts come
from 'loadedLinkCounts' (see its note on recomputing rather than trusting
'dbLinkingStats'); rich blocker reasons still come from the stats, dangling
links are ranked in with them.
-}
buildLoadedSetupInfo :: DatabaseConfig -> Database -> Map Text DatabaseConfig -> Map Text IndexedDatabase -> DatabaseSetupInfo
buildLoadedSetupInfo config db configs indexedDbs =
    setupInfoFrom
        SetupSource
            { ssConfig = config
            , ssCounts = loadedLinkCounts db
            , ssStats = dbLinkingStats db
            , ssMissing =
                rankMissingProducts
                    Unanswered
                        { uaRefused = cdlUnresolvedRequests (dbLinkingStats db)
                        , uaDangling = Loader.collectDanglingProductNames db
                        , uaLost = Loader.lostDemands db
                        }
            , ssDependencies = buildDependencyChoices (dcName config) (dbDependsOn db) [] configs indexedDbs
            , ssOrigin = FromLoaded
            , ssDocumentation = dbDocumentation db
            , ssLicence = licenceOf configs config
            , ssSystemModels = systemModelsRead (dbActivities db)
            , ssConfigs = configs
            }

{- | Discover candidate data paths within an uploaded database's root directory.
Returns one 'PathCandidate' per candidate directory.
-}
discoverCandidatePaths :: DatabaseConfig -> IO [PathCandidate]
discoverCandidatePaths dbConfig = do
    uploadsDir <- UploadedDB.getDatabaseUploadsDir
    let uploadRoot = uploadsDir </> T.unpack (dcName dbConfig)
    candidates <- Upload.findAllDataDirectories uploadRoot
    forM candidates $ \dir -> do
        format <- Upload.detectDatabaseFormat dir
        count <- Upload.countDataFilesIn dir
        let rel = makeRelativePath uploadRoot dir
            -- The candidate list has always said "Unknown" where the stored format says "".
            label = fromMaybe "Unknown" (detectedFormatLabel format)
        return PathCandidate{pcPath = T.pack rel, pcFormat = label, pcFileCount = count}
  where
    -- Simple relative path: strip upload root prefix
    makeRelativePath :: FilePath -> FilePath -> FilePath
    makeRelativePath base path
        | base `isPrefixOf` path =
            let r = drop (length base + 1) path
             in if null r then "." else r
        | otherwise = path

{- | Where an upload's data sits under its own directory. Its own type
because the only other argument it travels with is a database name, and
'Text' cannot tell a caller which way round they go.
-}
newtype RelativeDataPath = RelativeDataPath {unRelativeDataPath :: Text}

{- | Change the data path for an uploaded (staged) database.
Validates path, updates config + meta.toml, clears staged DB to force re-stage.
-}
setDataPath :: DatabaseManager -> Text -> RelativeDataPath -> IO (Either Text DatabaseSetupInfo)
setDataPath manager dbName (RelativeDataPath newRelPath) = runExceptT $ do
    availableDbs <- liftIO $ readTVarIO (dmAvailableDbs manager)
    dbConfig <-
        except $
            maybe (Left $ "Database not found: " <> dbName) Right (M.lookup dbName availableDbs)
    unless (dcIsUploaded dbConfig) $ throwE "Cannot change data path for configured databases"

    {- A closed upload that is more than its files is not staged from them, so
    the setup this answers with would say "not loaded" once the path had
    already moved. Refuse before anything is written. -}
    loaded <- liftIO $ M.member dbName <$> readTVarIO (dmLoadedDbs manager)
    worked <- liftIO $ moreThanItsFiles manager dbConfig
    when (worked && not loaded) $ throwE (setupErrorMessage (SetupNotLoaded dbName))

    uploadsDir <- liftIO UploadedDB.getDatabaseUploadsDir
    let uploadRoot = uploadsDir </> T.unpack dbName
        newFullPath = uploadRoot </> T.unpack newRelPath

    hasData <- liftIO $ Upload.anyDataFilesIn newFullPath
    unless hasData $ throwE $ "No data files found in: " <> newRelPath

    {- meta.toml carries the same two fields, and it is the only durable copy:
    the in-memory config is rebuilt from it at every start. Read it before
    changing anything, so one that gives no upload refuses the whole call rather
    than leaving a new path that lasts until the next restart. -}
    meta <-
        withExceptT (\fault -> UploadedDB.metaFaultText uploadRoot fault <> "; the data path would live in memory only and be lost at restart") $
            ExceptT (UploadedDB.readUploadMeta uploadRoot)

    newFormat <- liftIO $ Upload.detectDatabaseFormat newFullPath
    liftIO $ do
        UploadedDB.writeUploadMeta
            uploadRoot
            meta
                { UploadedDB.umDataPath = T.unpack newRelPath
                , UploadedDB.umFormat = newFormat
                }
        atomically $ do
            modifyTVar'
                (dmAvailableDbs manager)
                (M.insert dbName dbConfig{dcPath = newFullPath, dcFormat = Just newFormat})
            -- Clear staged DB to force re-staging with new path
            modifyTVar' (dmStagedDbs manager) (M.delete dbName)

    -- Re-stage and return fresh setup info
    withExceptT setupErrorMessage $ ExceptT (getDatabaseSetupInfo manager dbName)

{- | Build the combined list of dependency choices.
Excludes the current database, tags each remaining DB as selected,
redundant, or available, and sorts the result alphabetically.
Selected takes precedence over redundant if a name appears in both sets.
-}
buildDependencyChoices ::
    -- | Current database name (excluded from the result)
    Text ->
    -- | Names currently selected as dependencies
    [Text] ->
    -- | Names that match links but are redundant under the minimal cover
    [Text] ->
    Map Text DatabaseConfig ->
    Map Text IndexedDatabase ->
    [DependencyChoice]
buildDependencyChoices currentName selected redundant configs indexedDbs =
    let selectedSet = S.fromList selected
        redundantSet = S.fromList redundant
        statusOf name
            | S.member name selectedSet = SelectedDep
            | S.member name redundantSet = RedundantDep
            | otherwise = AvailableDep
        mkChoice (name, idx) =
            DependencyChoice
                { dchStatus = statusOf name
                , dchDatabaseName = name
                , dchDisplayName = maybe name dcDisplayName (M.lookup name configs)
                , dchMatchCount = M.size (Database.CrossLinking.idbByProductName idx)
                }
     in sortOn
            dchDatabaseName
            [ mkChoice (name, idx)
            | (name, idx) <- M.toList indexedDbs
            , name /= currentName
            , -- One its requirements do not admit would only be refused when picked.
            all (\current -> admits configs current name) (M.lookup currentName configs)
            ]

{- | Re-stage a loaded database for dependency editing
Moves from dmLoadedDbs → dmStagedDbs, cleans up solver
-}
restageLoadedDatabase :: DatabaseManager -> Text -> LoadedDatabase -> IO StagedDatabase
restageLoadedDatabase manager dbName ld = do
    let db = ldDatabase ld
        stats = dbLinkingStats db
        staged =
            StagedDatabase
                { sdSimpleDB = toSimpleDatabase db
                , sdBlocks = dbBlocks db
                , sdRecipes = dbRecipes db
                , sdConfig = ldConfig ld
                , sdMissingProducts = stagedMissingProducts (dbBlocks db) (toSimpleDatabase db) stats
                , sdSelectedDeps = dbDependsOn db
                , sdCrossDBLinks = dbCrossDBLinks db
                , sdLinkingStats = stats
                , sdBuiltWith = dbBuiltWith db
                , sdCachedDB = Nothing
                , sdSupplierMapping = ldSupplierMapping ld
                }
    atomically $ do
        modifyTVar' (dmLoadedDbs manager) (M.delete dbName)
        modifyTVar' (dmStagedDbs manager) (M.insert dbName staged)
    clearMethodMappingCacheForDb manager dbName
    return staged

-- | Get or create staged database (re-stages loaded DBs on the fly)
getOrStageDatabase :: DatabaseManager -> Text -> IO (Either Text StagedDatabase)
getOrStageDatabase manager dbName = do
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    case M.lookup dbName stagedDbs of
        Just staged -> return $ Right staged
        Nothing -> do
            loadedDbs <- readTVarIO (dmLoadedDbs manager)
            case M.lookup dbName loadedDbs of
                Just ld -> Right <$> restageLoadedDatabase manager dbName ld
                Nothing -> return $ Left $ "Database not found: " <> dbName

{- | Which database's dependency set is being changed, and which name is
being added to or removed from it. Both are database names, so no type can
tell them apart: only the field names can.
-}
data DependencyEdit = DependencyEdit
    { deDatabase :: !Text
    , deDependency :: !Text
    }

{- | Add a dependency to a staged (or partially-linked loaded) database
Runs cross-DB linking against the new dependency
-}
addDependencyToStaged :: DatabaseManager -> DependencyEdit -> IO (Either Text DatabaseSetupInfo)
addDependencyToStaged manager edit@DependencyEdit{deDatabase = dbName, deDependency = depName} = do
    stagedResult <- getOrStageDatabase manager dbName
    {- Read after staging, as the removal path does. Staging is the slow step
    here, and a snapshot taken before it judges whether the dependency is
    loaded on state that may be older than the answer. -}
    indexedDbs <- readTVarIO (dmIndexedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    loop <- refuseLoop manager edit
    case stagedResult of
        Left err -> return $ Left err
        Right staged
            | not (M.member depName indexedDbs) ->
                return $ Left $ "Dependency database not loaded: " <> depName
            | Left refusal <- admission configs (sdConfig staged) depName ->
                return (Left refusal)
            | Left refusal <- loop ->
                return (Left refusal)
            | otherwise ->
                applyStagedDeps
                    manager
                    dbName
                    StagedRelink
                        { srStaged = staged
                        , srIndexedDbs = indexedDbs
                        , srNewDeps =
                            if depName `elem` sdSelectedDeps staged
                                then sdSelectedDeps staged
                                else depName : sdSelectedDeps staged
                        }

{- | Refuse the dependency an edit adds when it would close a loop. The
configuration file refuses a loop for the same reason: a database is solved
after the ones it depends on, and in a loop none comes first. Every route that
adds a dependency asks this, the mapping relink as well as @add-dependency@.
-}
refuseLoop :: DatabaseManager -> DependencyEdit -> IO (Either Text ())
refuseLoop manager edit = do
    loadedDbs <- readTVarIO (dmLoadedDbs manager)
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    configs <- readTVarIO (dmAvailableDbs manager)
    {- A database neither loaded nor staged stands on what its configuration
    records, which is what it will load with. -}
    let dependenciesOf name = fromMaybe (maybe [] (dependsNames . dcDepends) (M.lookup name configs)) (standingDependencies loadedDbs stagedDbs name)
    pure (maybe (Right ()) (Left . loopRefusal edit) (loopClosedBy dependenciesOf edit))

{- | The databases from the dependency back to the database being changed, when
the edit would close that loop; that database alone when the two are one. A
database an edit has staged is walked through its staged dependencies, since
it is no longer loaded.
-}
loopClosedBy :: (Text -> [Text]) -> DependencyEdit -> Maybe [Text]
loopClosedBy dependenciesOf DependencyEdit{deDatabase = dbName, deDependency = depName} = walk S.empty depName
  where
    walk :: S.Set Text -> Text -> Maybe [Text]
    walk seen name
        | name == dbName = Just [name]
        | S.member name seen = Nothing
        | otherwise = (name :) <$> asum (map (walk (S.insert name seen)) (dependenciesOf name))

-- | The sentence refusing a dependency that would close a loop.
loopRefusal :: DependencyEdit -> [Text] -> Text
loopRefusal DependencyEdit{deDatabase = dbName, deDependency = depName} loop
    | depName == dbName = dbName <> " cannot depend on itself"
    | otherwise =
        dbName
            <> " cannot depend on "
            <> depName
            <> ": "
            <> T.intercalate " depends on " loop
            <> ", so they would form a loop, which cannot be solved: a database is solved after the ones it depends on"

-- | Remove a dependency from a staged (or partially-linked loaded) database
removeDependencyFromStaged :: DatabaseManager -> DependencyEdit -> IO (Either Text DatabaseSetupInfo)
removeDependencyFromStaged manager DependencyEdit{deDatabase = dbName, deDependency = depName} = do
    stagedResult <- getOrStageDatabase manager dbName

    case stagedResult of
        Left err -> return $ Left err
        Right staged -> do
            indexedDbs <- readTVarIO (dmIndexedDbs manager)
            applyStagedDeps
                manager
                dbName
                StagedRelink
                    { srStaged = staged
                    , srIndexedDbs = indexedDbs
                    , srNewDeps = filter (/= depName) (sdSelectedDeps staged)
                    }

{- | A staged database, the dependency pin it should now carry, and the indexes
available to link within it.
-}
data StagedRelink = StagedRelink
    { srStaged :: !StagedDatabase
    , srIndexedDbs :: !(Map Text IndexedDatabase)
    , srNewDeps :: ![Text]
    }

{- | Record the dependencies clicked for a staged database, relink it within
them, and report the setup as it now stands. The two mutators above differ
only in how they compute the pin. A click that cannot be recorded changes
nothing: it would hold until the restart only.
-}
applyStagedDeps :: DatabaseManager -> Text -> StagedRelink -> IO (Either Text DatabaseSetupInfo)
applyStagedDeps manager dbName relink = do
    let deps = Settled Clicked (srNewDeps relink)
    restaged <- stagedWithin manager relink
    recordDependencies manager dbName deps >>= \case
        Left err -> pure (Left err)
        Right () -> do
            atomically $
                modifyTVar' (dmStagedDbs manager) (M.insert dbName restaged{sdConfig = settledOn deps (sdConfig restaged)})
            first setupErrorMessage <$> getDatabaseSetupInfo manager dbName

-- | A staged database relinked within a new dependency pin.
stagedWithin :: DatabaseManager -> StagedRelink -> IO StagedDatabase
stagedWithin manager relink@StagedRelink{..} = do
    -- The mapping a relink applied stays in force when the dependencies change.
    let mapping = sdSupplierMapping srStaged
    context <- stagedContext manager mapping relink
    pure (withRelinkedDeps srNewDeps mapping (stagedLinks context srStaged) srStaged)

-- | What the links of a staged database to the dependencies of a relink are looked for with, under this mapping.
stagedContext :: DatabaseManager -> Maybe SupplierMapping -> StagedRelink -> IO LinkingContext
stagedContext manager mapping StagedRelink{..} = do
    synonymDB <- getMergedSynonymDB manager
    unitConfig <- getMergedUnitConfig manager
    pure
        (linkingContext synonymDB unitConfig (dmLocationHierarchy manager) (dcGeographyPolicy (sdConfig srStaged)))
            { lcIndexedDatabases = [idx | (name, idx) <- M.toList srIndexedDbs, name `elem` srNewDeps]
            , lcSupplierAliases = mappingAliases mapping
            }

stagedLinks :: LinkingContext -> StagedDatabase -> CrossDBLinkingStats
stagedLinks context staged = Loader.findLinksOf (sdBlocks staged) context (sdSimpleDB staged)

{- | A database ready to be made live, and whether this finalize introduced
something the matrix cache on disk does not hold yet.
-}
data FinalizedBuild = FinalizedBuild
    { fbDatabase :: !Database
    , fbNeedsSave :: !Bool
    }

-- | Finalize a staged database (build matrices and make it ready for queries)
finalizeDatabase :: DatabaseManager -> Text -> IO (Either Text LoadedDatabase)
finalizeDatabase manager dbName = withLogScope dbName $ do
    stagedDbs <- readTVarIO (dmStagedDbs manager)
    case M.lookup dbName stagedDbs of
        Nothing -> finalizeLoaded
        Just staged -> runExceptT (finalizeStaged staged)
  where
    {- Not staged: an already-loaded database finalizes as a no-op, but only
    through the same readiness gate the setup page reports. A partial import
    bulk-loaded from config must not get a success where the setup says not
    ready. -}
    finalizeLoaded :: IO (Either Text LoadedDatabase)
    finalizeLoaded = do
        loadedDbs <- readTVarIO (dmLoadedDbs manager)
        pure $ case M.lookup dbName loadedDbs of
            Nothing -> Left $ "Staged database not found: " <> dbName
            Just loaded -> case notReadyReason (dcReading (ldConfig loaded)) (loadedLinkCounts (ldDatabase loaded)) of
                Just reason -> Left ("Cannot finalize: " <> reason)
                Nothing -> Right loaded

    finalizeStaged :: StagedDatabase -> ExceptT Text IO LoadedDatabase
    finalizeStaged staged = do
        maybe (pure ()) (throwE . ("Cannot finalize: " <>)) (notReadyReason (dcReading (sdConfig staged)) (stagedLinkCounts staged))
        liftIO $ reportProgress Info $ "[STARTING] Finalizing database: " <> T.unpack dbName
        synonymDB <- liftIO (getMergedSynonymDB manager)
        build <- buildFinal staged synonymDB
        liftIO (publish staged build)

    -- Use the pre-built database from the cache, or build the matrices.
    buildFinal :: StagedDatabase -> SynonymDB -> ExceptT Text IO FinalizedBuild
    buildFinal staged synonymDB = case sdCachedDB staged of
        {- The on-disk cache is cachedDb. Carrying the (possibly edited) staged
        pin onto the loaded database is what makes the pin authoritative, and a
        re-save is due when either half of it diverges from what is on disk. -}
        Just cachedDb ->
            pure
                FinalizedBuild
                    { fbDatabase = readyToServe synonymDB (withStagedPin staged cachedDb)
                    , fbNeedsSave =
                        not (sameSet (dbDependsOn cachedDb) (sdSelectedDeps staged))
                            || not (sameSet (dbCrossDBLinks cachedDb) (sdCrossDBLinks staged))
                    }
        Nothing -> do
            db <-
                ExceptT $
                    buildDatabaseWithMatrices
                        (sdBuiltWith staged)
                        (sdSimpleDB staged)
            -- Freshly built matrices: always persist.
            pure
                FinalizedBuild
                    { fbDatabase = readyToServe synonymDB (withStagedPin staged db)
                    , fbNeedsSave = True
                    }

    -- The staged pin, the links recomputed under it, the whole processes and the
    -- process model win over whatever the built or cached database carries.
    withStagedPin :: StagedDatabase -> Database -> Database
    withStagedPin staged db =
        db
            { dbCrossDBLinks = sdCrossDBLinks staged
            , dbDependsOn = sdSelectedDeps staged
            , dbLinkingStats = sdLinkingStats staged
            , dbBlocks = sdBlocks staged
            , dbRecipes = sdRecipes staged
            }

    readyToServe :: SynonymDB -> Database -> Database
    readyToServe synonymDB db = BM25.addBM25Index (initializeRuntimeFields db synonymDB)

    publish :: StagedDatabase -> FinalizedBuild -> IO LoadedDatabase
    publish staged FinalizedBuild{..} = do
        sharedSolver <- solverFor dbName fbDatabase
        let loaded =
                LoadedDatabase
                    { ldDatabase = fbDatabase
                    , ldSharedSolver = sharedSolver
                    , ldConfig = sdConfig staged
                    , ldSupplierMapping = sdSupplierMapping staged
                    }
        -- Move from staged to loaded
        atomically $ do
            modifyTVar' (dmStagedDbs manager) (M.delete dbName)
            publishLoaded manager dbName loaded
        clearMethodMappingCacheForDb manager dbName
        -- Finalizing a database nothing settled keeps what its linking found.
        recordFound manager dbName (sdSelectedDeps staged)

        {- Self-relink first against the current dep set: a cached or staged
        build can carry cross-DB links that do not match the deps now in
        'dmIndexedDbs'. The mapping the staged relink applied is applied again,
        or the links it made would be dropped. The relink rewrites both the
        in-memory state and (when the links changed) the matrix cache. -}
        linksChangedAfter <-
            relinkDatabaseWith manager dbName Nothing
                >>= either relinkFailed (pure . rresLinksChanged)

        {- Persist when this finalize introduced a change (fresh build, or an
        edited pin on a cache hit) that the relink did not already write: relink
        owns the save whenever it actually changed the in-memory links. -}
        when (fbNeedsSave && not linksChangedAfter) $
            Loader.saveCachedDatabaseWithMatrices dbName (dcPath (sdConfig staged)) fbDatabase

        reportProgress Info $ "  [OK] Finalized: " <> T.unpack dbName
        -- What callers get is the database as the relink left it.
        fromMaybe loaded . M.lookup dbName <$> readTVarIO (dmLoadedDbs manager)

    -- A failed relink wrote nothing, so the explicit save above must still fire.
    relinkFailed :: Text -> IO Bool
    relinkFailed err = warnSelfRelinkFailed dbName err >> pure False

--------------------------------------------------------------------------------
-- Method Collection Management
--------------------------------------------------------------------------------

{- | What a method path turned out to hold: one file carrying its own
factors, or a directory to scan. The two are read differently and only the
directory has flow definitions beside it.
-}
data MethodSource
    = BareMethodFile FilePath
    | MethodDirectory FilePath

{- | The method files found under one directory, split by what parses them.
Three lists of paths, so they are named rather than positional.
-}
data MethodFiles = MethodFiles
    { mfDirectory :: !FilePath
    , mfXml :: ![FilePath]
    , mfCsv :: ![FilePath]
    , mfJson :: ![FilePath]
    }

-- | What came back from parsing them, before the collection is assembled.
data ParsedMethodFiles = ParsedMethodFiles
    { pmfXmlMethods :: ![Method]
    , pmfCsvCollections :: ![SimaProMethodFile]
    -- ^ SimaPro method exports, which are whole collections
    , pmfCsvMethods :: ![Method]
    -- ^ tabular CSVs, which are loose methods
    , pmfCsvFileCount :: !Int
    , pmfJsonMethods :: ![Method]
    , pmfErrors :: ![String]
    , pmfEncodings :: ![Text]
    -- ^ the tabular CSVs whose characters were converted, which their text cannot confirm
    }

-- | Load the methods a MethodConfig names, from the binary or from disk.
loadMethodCollectionFromConfig :: CachePolicy -> MethodConfig -> IO (Either Text MethodRead)
loadMethodCollectionFromConfig policy mc = (>>= \reading -> reading <$ namedOnce (mrCollection reading)) <$> parsed
  where
    parsed :: IO (Either Text MethodRead)
    parsed = case mcOrigin mc of
        MethodBuiltIn builtin -> pure (builtinMethodCollection builtin)
        MethodFromFile path -> loadMethodCollectionFromPath (methodCacheStamp policy) (mcPackageMethod mc) path
        MethodFromJournal -> pure (Right (MethodRead (MethodCollection [] [] [] noFlowUnits noPackageFlows) [] Nothing))

{- | The stamp method caches are kept under, for a run that keeps caches. A
database with a journal reads its cache and writes none; no method is loaded
under that policy, and one that were would get no cache at all.
-}
methodCacheStamp :: CachePolicy -> Maybe BinaryStamp
methodCacheStamp UseCache = binaryStamp Version.version Version.gitHash
methodCacheStamp ReadCache = Nothing
methodCacheStamp NoCache = Nothing

{- | Scores are reported by set name, so two sets of one name read from the
method files would hide each other; the load stops and names them. A check on
the files, so it holds whatever is folded in after them.
-}
namedOnce :: MethodCollection -> Either Text MethodCollection
namedOnce collection = case repeated (Method.Types.mcScoringSets collection) of
    [] -> Right collection
    twice ->
        Left ("scoring set " <> T.intercalate ", " (map (\n -> "'" <> n <> "'") twice) <> " is read twice from the method files; a set is named once")

{- | A built-in collection is a columnar method CSV, with no flow definitions
beside it. It cannot fail to parse unless the build did (BuiltinSpec compares
it with its file), so a failure says so.
-}
builtinMethodCollection :: BuiltinMethod -> Either Text MethodRead
builtinMethodCollection builtin =
    bimap unreadable (\methods -> MethodRead (MethodCollection methods [] [] noFlowUnits noPackageFlows) [] Nothing) $
        parseMethodCSVBytes (BL.toStrict (builtinMethodContent builtin))
  where
    unreadable :: String -> Text
    unreadable err = "The built-in method collection " <> builtinMethodName builtin <> " could not be read, this binary was built wrong: " <> T.pack err

{- | Load methods from a path (directory or archive), and say what the reading
found wrong in them. An openLCA package gives the method @packageMethod@
names, or its only one.

An archive is read once per binary: what its files come to is kept beside its
extraction ("Method.Cache") and taken from there by the next start, before
anything looks into the extracted directory. The stamp is that of the binary;
without one, every load reads the files.
-}
loadMethodCollectionFromPath :: Maybe BinaryStamp -> Maybe Text -> FilePath -> IO (Either Text MethodRead)
loadMethodCollectionFromPath stamp packageMethod path = do
    extraction <- archiveExtraction path
    outcome <- case (,) <$> stamp <*> extraction of
        Nothing -> readMethodPath packageMethod path
        Just (binary, extractDir) -> do
            let file = methodCacheFile extractDir packageMethod
            readMethodCache binary packageMethod file >>= \case
                Right reading -> Right reading <$ reportCacheOperation ("Method cache loaded: " <> file)
                Left why -> do
                    reportCacheOperation ("No method cache to load, " <> why <> ": " <> file)
                    fresh <- readMethodPath packageMethod path
                    forM_ fresh (saveReading binary file)
                    pure fresh
    forM_ outcome (mapM_ (reportProgress Warning . T.unpack) . mrWarnings)
    pure outcome
  where
    -- A directory that cannot be written to costs the next start a reading,
    -- not this one its method. Only that is caught: writing works the
    -- candidate synonyms out, seconds during which an interrupt must stop
    -- the engine, not be taken for a failed write.
    saveReading :: BinaryStamp -> FilePath -> MethodRead -> IO ()
    saveReading binary file reading =
        try @IOException (writeMethodCache binary packageMethod file reading) >>= \case
            Right () -> reportCacheOperation ("Method cache saved: " <> file)
            Left err -> reportCacheOperation ("Method cache not saved: " <> show err)

{- | Read the methods a path holds, from its files. Handles ZIP/7z archives via
resolveDataPath, finds method XMLs, and enriches CFs from ILCD flow XMLs when
available. The warnings come back in the reading, for the caller to report.
-}
readMethodPath :: Maybe Text -> FilePath -> IO (Either Text MethodRead)
readMethodPath packageMethod path = runExceptT $ do
    {- Resolve archives (ZIP to extracted directory). Single .json (openLCA
    JSON-LD ImpactCategory) and .csv (SimaPro method export) files are accepted
    directly without a wrapping directory or archive. -}
    resolvedPath <- ExceptT (resolveDataPath path)
    source <- ExceptT $ methodSourceAt resolvedPath
    package <- liftIO $ packageIn source
    case package of
        Just root -> ExceptT (readOlcaPackageMethod packageMethod root)
        Nothing -> do
            forM_ packageMethod $ \named ->
                throwE ("package-method names \"" <> named <> "\", but " <> T.pack path <> " is not an openLCA method package")
            fromMethodFiles source
  where
    -- A package is read whole, never as the directory of its categories.
    packageIn :: MethodSource -> IO (Maybe FilePath)
    packageIn (BareMethodFile _) = pure Nothing
    packageIn (MethodDirectory root) = do
        dir <- findMethodDirectory root
        (\package -> if package then Just dir else Nothing) <$> Upload.isOlcaMethodPackage dir

    fromMethodFiles :: MethodSource -> ExceptT Text IO MethodRead
    fromMethodFiles source = do
        files <- liftIO $ methodFilesOf source
        fromFiles source files

    fromFiles :: MethodSource -> MethodFiles -> ExceptT Text IO MethodRead
    fromFiles source files = do
        when (noMethodFiles files) $
            throwE ("No method files (.xml/.csv/.json) found in: " <> T.pack (mfDirectory files))
        flows <- ExceptT $ flowDefinitionsFor source (mfDirectory files)
        properties <- ExceptT $ propertyUnitsFor source (mfDirectory files)
        parsed <- liftIO $ parseMethodFiles (cfByUUID flows) files
        let leftOut = cfSuperseded flows <> ixSuperseded properties <> maybeToList (unreadLine (cfUnread flows <> ixUnread properties))
        (read', scoringWarnings) <- ExceptT $ sayingOnFailure leftOut (pure (collectionOf parsed))
        let collection =
                read'
                    { mcFlowUnits = flowUnitsOf parsed (cfByUUID flows) (ixByUUID properties)
                    , mcPackageFlows = packageFlows (M.map (described (ixByUUID properties)) (cfByUUID flows)) (S.fromList (map methodId (pmfXmlMethods parsed)))
                    }
        liftIO $ reportProgress Info (parseCounts parsed)
        liftIO $ mapM_ (reportProgress Info) (nwCounts collection)
        pure
            MethodRead
                { mrCollection = collection
                , mrWarnings = leftOut <> map ("  " <>) scoringWarnings <> pmfEncodings parsed <> map T.pack (parseFailures parsed)
                , mrSynonyms = synonymCandidate (extractFromILCDFlows (cfByUUID flows))
                }
    {- What the path turned out to hold. A bare method file carries its own CFs
    and has no ILCD flows/ sibling; only a real directory does. -}
    methodSourceAt :: FilePath -> IO (Either Text MethodSource)
    methodSourceAt resolvedPath = do
        isDir <- doesDirectoryExist resolvedPath
        isFile <- doesFileExist resolvedPath
        let ext = map toLower (takeExtension resolvedPath)
        pure $ case (isDir, isFile, ext) of
            (True, _, _) -> Right (MethodDirectory resolvedPath)
            (_, True, ".json") -> Right (BareMethodFile resolvedPath)
            (_, True, ".csv") -> Right (BareMethodFile resolvedPath)
            _ -> Left (unusableMethodPath isFile)

    {- An archive that would not extract never reaches here: 'resolveDataPath'
    refuses it with the reason, rather than handing back the archive path for
    this to guess at from the extension. -}
    unusableMethodPath :: Bool -> Text
    unusableMethodPath isFile
        | not isFile = "Method path not found: " <> T.pack path
        | otherwise =
            "Unsupported method file type (expected a directory, archive, .csv, or .json): "
                <> T.pack path

    methodFilesOf :: MethodSource -> IO MethodFiles
    methodFilesOf (BareMethodFile file) =
        pure
            MethodFiles
                { mfDirectory = takeDirectory file
                , mfXml = []
                , mfCsv = [takeFileName file | isExt ".csv" file]
                , mfJson = [takeFileName file | isExt ".json" file]
                }
    methodFilesOf (MethodDirectory root) = do
        -- Find method directory (handles nested ILCD structures)
        dir <- findMethodDirectory root
        {- listDirectory order is filesystem-dependent; sort so a collection
        loads its methods in the same order on every machine (and a re-export
        of it is byte-stable). -}
        entries <- sort <$> visibleEntries dir
        pure
            MethodFiles
                { mfDirectory = dir
                , mfXml = filter (isExt ".xml") entries
                , mfCsv = filter (isExt ".csv") entries
                , mfJson = filter (isExt ".json") entries
                }

    isExt :: String -> FilePath -> Bool
    isExt ext f = map toLower (takeExtension f) == ext

    noMethodFiles :: MethodFiles -> Bool
    noMethodFiles files = null (mfXml files) && null (mfCsv files) && null (mfJson files)

    {- Scanning a coincidental neighbouring flows/ would parse unrelated flow
    XMLs and register foreign synonyms under this collection's name, so only a
    real ILCD directory is looked at. Gives the definitions, the lines about
    the files a newer version superseded, and the files that do not read: a
    method scores without them, so they are named, not refused. -}
    flowDefinitionsFor :: MethodSource -> FilePath -> IO (Either Text CachedFlows)
    flowDefinitionsFor (BareMethodFile _) _ = pure (Right (CachedFlows M.empty [] []))
    flowDefinitionsFor (MethodDirectory _) dir =
        FlowResolver.resolveFlowDirectory dir >>= \case
            Nothing -> do
                reportProgress Info "  No flows/ directory found, using shortDescription fallback"
                pure (Right (CachedFlows M.empty [] []))
            Just flowsDir -> do
                reportProgress Info $ "  Loading ILCD flow XMLs from: " <> flowsDir
                outcome <- FlowResolver.readFlowDirectory flowsDir
                mapM_ (\flows -> reportProgress Info $ "  Loaded " <> show (M.size (cfByUUID flows)) <> " flow definitions") outcome
                pure outcome

    -- Each flow property's reference unit, from the package that holds the flows/ read.
    propertyUnitsFor :: MethodSource -> FilePath -> IO (Either Text (Indexed Text))
    propertyUnitsFor (BareMethodFile _) _ = pure (Right (Indexed M.empty [] []))
    propertyUnitsFor (MethodDirectory _) dir =
        FlowResolver.resolveFlowDirectory dir >>= maybe (pure (Right (Indexed M.empty [] []))) (propertyReferenceUnits . takeDirectory)

    -- An elementary flow as its file states it, its unit through its
    -- reference flow property; a product or waste flow is not described.
    described :: M.Map UUID Text -> ILCDFlowInfo -> Maybe PackageFlow
    described propertyUnits info = case classifyFlowType (ilcdFlowType info) of
        BioClass -> Just (PackageFlow (ilcdBaseName info) (ilcdCompartment info) (ilcdCAS info) (ilcdFlowPropertyRef info >>= (`M.lookup` propertyUnits)))
        TechClass -> Nothing
        WasteClass -> Nothing

    {- A factor read from ILCD is stated in its indicator's unit, so each flow an
    ILCD method charges takes its reference property's unit, or none when the
    package does not state it. -}

    flowUnitsOf :: ParsedMethodFiles -> M.Map UUID ILCDFlowInfo -> M.Map UUID Text -> FlowUnits
    flowUnitsOf parsed flowInfo propertyUnits =
        FlowUnits . M.fromList $
            [ (mcfFlowRef cf, M.lookup (mcfFlowRef cf) flowInfo >>= ilcdFlowPropertyRef >>= (`M.lookup` propertyUnits))
            | m <- pmfXmlMethods parsed
            , cf <- methodFactors m
            ]

    parseMethodFiles :: M.Map UUID ILCDFlowInfo -> MethodFiles -> IO ParsedMethodFiles
    parseMethodFiles flowInfo files = do
        let dir = mfDirectory files
        -- Parse method files with flow enrichment
        xmlResults <- forM (mfXml files) $ \f ->
            first (namedBy f) <$> Method.Parser.parseMethodFileWithFlows flowInfo (dir </> f)
        -- Split CSV files into SimaPro method exports and tabular CSVs
        csvFiles <- forM (mfCsv files) $ \f -> (,) f . stripBOM <$> BS.readFile (dir </> f)
        {- openLCA JSON-LD ImpactCategory files (carries optional regionalized
        CFs). Only files that actually carry @type=ImpactCategory are parsed;
        others are skipped silently since arbitrary .json files can sit
        alongside method data (e.g. metadata or other openLCA entity types). -}
        jsonResults <- forM (mfJson files) $ \f -> do
            bytes <- BS.readFile (dir </> f)
            pure $
                if OlcaSchema.isOlcaImpactCategoryJson bytes
                    then Just (first (namedBy f) (OlcaSchema.parseOlcaImpactCategoryBytes bytes))
                    else Nothing
        let (xmlErrs, xmlMethods) = partitionEithers xmlResults
            (simaProFiles, tableFiles) = partition (isSimaProMethodCSV . snd) csvFiles
            (simaProErrs, simaProMethods) = partitionEithers [first (namedBy f) (parseSimaProMethodCSVBytes bytes) | (f, bytes) <- simaProFiles]
            (tableErrs, tables) = partitionEithers [first (namedBy f) (parseMethodCSVBytes (ensureUtf8 bytes)) | (f, bytes) <- tableFiles]
            (jsonErrs, jsonMethods) = partitionEithers (catMaybes jsonResults)
        pure
            ParsedMethodFiles
                { pmfXmlMethods = xmlMethods
                , pmfCsvCollections = simaProMethods
                , pmfCsvMethods = concat tables
                , pmfCsvFileCount = length simaProMethods + length tables
                , pmfJsonMethods = jsonMethods
                , pmfErrors = xmlErrs ++ simaProErrs ++ tableErrs ++ jsonErrs
                , pmfEncodings =
                    [ "  " <> T.pack f <> " holds Windows-1252 characters, which are converted: check the accented letters and the dashes of its names"
                    | (f, bytes) <- tableFiles
                    , ensureUtf8 bytes /= bytes
                    ]
                }

    {- Merge: SimaPro CSVs are whole method files, tabular CSVs are [Method].
    The single score is translated once over the merged collection, since a
    damage in one file may group impact categories another file declares. -}
    collectionOf :: ParsedMethodFiles -> Either Text (MethodCollection, [Text])
    collectionOf parsed = case (allMethods, pmfErrors parsed) of
        ([], firstErr : _) -> Left ("All method files failed to parse: " <> T.pack firstErr)
        _ ->
            -- One translation of all the files merged: a damage may group
            -- the categories of another file.
            Right . simaProCollection $
                SimaProMethodFile
                    allMethods
                    (concatMap smfDamages (pmfCsvCollections parsed))
                    (concatMap smfNWSets (pmfCsvCollections parsed))
      where
        allMethods :: [Method]
        allMethods =
            pmfXmlMethods parsed
                ++ pmfCsvMethods parsed
                ++ pmfJsonMethods parsed
                ++ concatMap smfMethods (pmfCsvCollections parsed)

    parseCounts :: ParsedMethodFiles -> String
    parseCounts parsed =
        "  Parsed "
            <> show (length (pmfXmlMethods parsed))
            <> " XML, "
            <> show (pmfCsvFileCount parsed)
            <> " CSV, "
            <> show (length (pmfJsonMethods parsed))
            <> " JSON file(s)"

    nwCounts :: MethodCollection -> Maybe String
    nwCounts collection
        | null (Method.Types.mcScoringSets collection) = Nothing
        | otherwise =
            Just $
                "  "
                    <> show (length (Method.Types.mcScoringSets collection))
                    <> " scoring set(s) read from the file's damage categories"

    -- One line per file, so a file refused beside others that load says why.
    parseFailures :: ParsedMethodFiles -> [String]
    parseFailures parsed = ["  Method file failed to parse: " <> err | err <- pmfErrors parsed]

    namedBy :: FilePath -> String -> String
    namedBy f err = f <> ": " <> err

{- | Read one method of an openLCA package: its impact categories, and its
normalization and weighting sets as scoring sets. A category the method names
and the package does not hold, or one that does not parse, stops the load: a
method short of a category would score as if it were whole.
-}
loadOlcaPackageMethod :: Maybe Text -> FilePath -> IO (Either Text MethodCollection)
loadOlcaPackageMethod wanted root = do
    outcome <- readOlcaPackageMethod wanted root
    forM_ outcome (mapM_ (reportProgress Warning . T.unpack) . mrWarnings)
    pure (mrCollection <$> outcome)

-- | 'loadOlcaPackageMethod' handing back its warnings where it reports them.
readOlcaPackageMethod :: Maybe Text -> FilePath -> IO (Either Text MethodRead)
readOlcaPackageMethod wanted root = do
    PackageMethods unreadable methods <- readPackageMethods root
    let leftOut = map ("  method file left out, " <>) unreadable
    sayingOnFailure leftOut . runExceptT $ do
        method <- except (OlcaSchema.choosePackageMethod wanted unreadable methods)
        categories <- forM (OlcaSchema.oimCategories method) $ \c -> do
            let file = root </> "lcia_categories" </> T.unpack c <> ".json"
                named = "\"" <> OlcaSchema.oimName method <> "\" names category " <> c
            present <- liftIO (doesFileExist file)
            unless present $ throwE (named <> ", which the package does not hold")
            bytes <- liftIO (BS.readFile file)
            except (first (\e -> named <> ", which could not be read: " <> T.pack e) (OlcaSchema.parseOlcaImpactCategoryBytes bytes))
        (unreadFlows, cas) <- liftIO $ fmap (partitionEithers . catMaybes) . forM (OlcaSchema.flowsWithoutCas categories) $ \u -> do
            let name = UUID.toString u <> ".json"
                file = root </> "flows" </> name
            present <- doesFileExist file
            if present
                then Just . bimap (\e -> T.pack (name <> ": " <> e)) (u,) . OlcaSchema.parseOlcaFlowCas <$> BS.readFile file
                else pure Nothing
        let (collection, warnings) = simaProCollection (SimaProMethodFile (map (OlcaSchema.withFlowCas (M.fromList cas)) categories) [] (OlcaSchema.oimNWSets method))
        liftIO . reportProgress Info $
            "  Read \""
                <> T.unpack (OlcaSchema.oimName method)
                <> "\" from the openLCA package: "
                <> show (length categories)
                <> " categories, "
                <> show (length (Method.Types.mcScoringSets collection))
                <> " scoring set(s)"
        pure (MethodRead collection (leftOut <> map ("  flow file not read, so its factors carry no CAS number: " <>) unreadFlows <> map ("  " <>) warnings) Nothing)

-- | The method files of an openLCA package.
data PackageMethods = PackageMethods
    { pmUnreadable :: [Text]
    -- ^ What is wrong with each file that could not be read, by its name.
    , pmMethods :: [OlcaSchema.OlcaImpactMethod]
    }

readPackageMethods :: FilePath -> IO PackageMethods
readPackageMethods root = do
    names <- sort . filter ((== ".json") . map toLower . takeExtension) <$> visibleEntries (root </> "lcia_methods")
    uncurry PackageMethods . partitionEithers <$> forM names (\f -> first (\e -> T.pack (f <> ": " <> e)) . OlcaSchema.parseOlcaImpactMethodBytes <$> BS.readFile (root </> "lcia_methods" </> f))

{- | A reading that fails hands back no warnings, and what it had found wrong
by then is often why it failed: a method file left out is the method the
package is then said not to hold. So a failure says them here.
-}
sayingOnFailure :: [Text] -> IO (Either Text a) -> IO (Either Text a)
sayingOnFailure found reading = do
    outcome <- reading
    when (isLeft outcome) $ mapM_ (reportProgress Warning . T.unpack) found
    pure outcome

-- | List all method collections with their status
listMethodCollections :: DatabaseManager -> IO [MethodCollectionStatus]
listMethodCollections manager = do
    available <- readTVarIO (dmAvailableMethods manager)
    loaded <- readTVarIO (dmLoadedMethods manager)
    return
        [ MethodCollectionStatus
            { mcsName = name
            , mcsDisplayName = mcName mc
            , mcsDescription = mcDescription mc
            , mcsStatus = if M.member name loaded then Loaded else Unloaded
            , mcsIsUploaded = isJust (mcHome mc)
            , mcsSource = mcSource mc
            , mcsPath = T.pack (describeMethodOrigin (mcOrigin mc))
            , mcsMethodCount = maybe 0 (length . mcMethods) (M.lookup name loaded)
            , mcsFormat = fromMaybe (formatOf (mcOrigin mc)) (mcFormat mc)
            , mcsAdded = mcAdded mc
            }
        | (name, mc) <- M.toList available
        ]
  where
    formatOf :: MethodOrigin -> Text
    formatOf (MethodBuiltIn _) = "Columnar CSV"
    formatOf (MethodFromFile path) = detectFormatFromPath path
    formatOf MethodFromJournal = "Journal"

    detectFormatFromPath :: FilePath -> Text
    detectFormatFromPath p
        | T.isInfixOf ".csv" (T.toLower (T.pack p)) = "SimaPro CSV"
        | T.isInfixOf ".json" (T.toLower (T.pack p)) = "Regionalized LCIA JSON"
        | otherwise = "ILCD"

{- | The collection the configuration offers a reader first, and scores with
when a call names none, if it marks one.
'validateConfig' lets one entry carry the mark, and a copy or an upload never
does.
-}
defaultMethodCollection :: DatabaseManager -> IO (Maybe Text)
defaultMethodCollection manager =
    fmap fst . find (mcDefault . snd) . M.toList <$> readTVarIO (dmAvailableMethods manager)

{- | Load a method collection on demand. It takes the edit lock, as unloading
and deleting do: a collection loaded while a change was being written would
read the journal without the change's line, and then install itself over it.
-}
loadMethodCollection :: DatabaseManager -> Text -> IO (Either Text ())
loadMethodCollection manager name = withMVar (dmMethodEditLock manager) $ \() -> loadMethodCollectionLocked manager name

-- | 'loadMethodCollection' for a caller already holding the edit lock.
loadMethodCollectionLocked :: DatabaseManager -> Text -> IO (Either Text ())
loadMethodCollectionLocked manager name = do
    available <- readTVarIO (dmAvailableMethods manager)
    case M.lookup name available of
        Nothing -> return $ Left $ "Method collection not found: " <> name
        Just mc -> do
            already <- M.member name <$> readTVarIO (dmLoadedMethods manager)
            if already
                then return $ Right ()
                else do
                    reportProgress Info $ "[STARTING] Loading method: " <> T.unpack name
                    result <- loadConfiguredCollection (dmCachePolicy manager) mc
                    case result of
                        Left err -> do
                            reportProgress Error $ "  [FAIL] " <> T.unpack name <> ": " <> T.unpack err
                            return $ Left err
                        Right ((collection, patchStats), synonyms) -> do
                            atomically $ modifyTVar' (dmLoadedMethods manager) (M.insert name collection)
                            clearMethodMappingCache manager
                            let methods = mcMethods collection
                                totalCFs = sum $ map (length . methodFactors) methods
                            reportProgress Info $
                                "  [OK] Loaded: "
                                    <> T.unpack name
                                    <> " ("
                                    <> show (length methods)
                                    <> " impact categories, "
                                    <> show totalCFs
                                    <> " characterization factors)"
                            warnZeroTouchPatches name patchStats
                            -- Auto-extract synonyms from ILCD flow definitions
                            registerSynonymCandidate manager name (SynonymOrigin ("Auto-extracted from " <> name)) synonyms
                            return $ Right ()

-- | Unload a method collection from memory
unloadMethodCollection :: DatabaseManager -> Text -> IO (Either Text ())
unloadMethodCollection manager name = withMVar (dmMethodEditLock manager) $ \() -> do
    loaded <- readTVarIO (dmLoadedMethods manager)
    if M.member name loaded
        then do
            atomically $ modifyTVar' (dmLoadedMethods manager) (M.delete name)
            clearMethodMappingCache manager
            reportProgress Info $ "Unloaded method: " <> T.unpack name
            return $ Right ()
        else return $ Left $ "Method collection not loaded: " <> name

-- | Get all loaded methods (flattened across all collections)
getLoadedMethods :: DatabaseManager -> IO [(Text, Method)]
getLoadedMethods manager = do
    loaded <- readTVarIO (dmLoadedMethods manager)
    return [(collName, m) | (collName, coll) <- M.toList loaded, m <- mcMethods coll]

-- | Look up one loaded method collection by name.
getMethodCollection :: DatabaseManager -> Text -> IO (Maybe MethodCollection)
getMethodCollection manager name = M.lookup name <$> readTVarIO (dmLoadedMethods manager)

-- | Add a new method collection to the available list
addMethodCollection :: DatabaseManager -> MethodConfig -> IO ()
addMethodCollection manager mc =
    atomically $ modifyTVar' (dmAvailableMethods manager) (M.insert (mcName mc) mc)

-- | Remove an uploaded method collection (delete files + remove from memory)
removeMethodCollection :: DatabaseManager -> Text -> IO (Either Text ())
removeMethodCollection manager name = withMVar (dmMethodEditLock manager) $ \() -> do
    available <- readTVarIO (dmAvailableMethods manager)
    loaded <- readTVarIO (dmLoadedMethods manager)
    readers <- maybe (pure (Right [])) (`readersOf` M.elems available) (M.lookup name available)
    case M.lookup name available of
        Nothing -> return $ Left $ "Method collection not found: " <> name
        Just mc
            | Left err <- readers -> return (Left err)
            | Right (copy : _) <- readers ->
                return $ Left $ name <> " holds the files " <> copy <> " reads. Delete " <> copy <> " first."
            | Nothing <- mcHome mc
            , MethodBuiltIn _ <- mcOrigin mc ->
                return $ Left $ "Cannot delete a method collection built into this engine. Switch it off in volca.toml: [[methods]] name = \"" <> name <> "\", active = false."
            | Nothing <- mcHome mc ->
                return $ Left "Cannot delete configured method collection. Edit volca.toml to remove it."
            | M.member name loaded ->
                return $ Left "Cannot delete loaded method collection. Close it first."
            | Just uploadDir <- mcHome mc -> do
                pathExists <- doesDirectoryExist uploadDir
                if pathExists
                    then do
                        result <- Control.Exception.try $ do
                            package <- packageReadByAlone mc (M.elems available)
                            unread <- unreadReaders uploadDir package mc available
                            -- The package goes first: a failure then leaves the collection in the list, to delete again.
                            when (null unread) $ mapM_ removeDirectoryRecursive package >> removeDirectoryRecursive uploadDir
                            pure unread
                        case result of
                            Left (e :: SomeException) ->
                                return $ Left $ "Failed to delete: " <> T.pack (show e)
                            Right unread@(_ : _) ->
                                return . Left $
                                    "Cannot delete "
                                        <> name
                                        <> ": a method collection left out when the engine started may read its files. "
                                        <> T.intercalate "; " unread
                                        <> ". Repair it and start the engine again, or remove its folder, first."
                            Right [] -> do
                                reportProgress Info $ "Deleted method: " <> uploadDir
                                atomically $ modifyTVar' (dmAvailableMethods manager) (M.delete name)
                                return $ Right ()
                    else do
                        -- Directory already missing, just remove from memory
                        atomically $ modifyTVar' (dmAvailableMethods manager) (M.delete name)
                        return $ Right ()

{- | The other collections that read their files from under a collection's
home. A copy reads its source's files where they lie and keeps a journal of
its own, so a copy of a copy reads the first source's files, and the copy in
between holds nothing anyone reads.
-}
readersOf :: MethodConfig -> [MethodConfig] -> IO (Either Text [Text])
readersOf mc others = case mcHome mc of
    Nothing -> pure (Right [])
    Just home -> first unreadable <$> Control.Exception.try (othersReading home mc others)
  where
    unreadable :: SomeException -> Text
    unreadable err = "could not tell which method collections read the files of " <> mcName mc <> ": " <> T.pack (show err)

-- | The collections other than this one that read their files from under a directory.
othersReading :: FilePath -> MethodConfig -> [MethodConfig] -> IO [Text]
othersReading dir mc others = map mcName <$> filterM (readsUnder dir . mcOrigin) [o | o <- others, mcName o /= mcName mc]

readsUnder :: FilePath -> MethodOrigin -> IO Bool
readsUnder dir origin = do
    root <- splitDirectories <$> canonicalizePath dir
    files <- traverse canonicalizePath (methodFiles origin)
    pure (maybe False (isPrefixOf root . splitDirectories) files)

{- | Why each upload left out of the collections may read what deleting this one
takes: its home, and the package it is the last to read. A copy names the copy
it was made from, not the collection whose files it reads: so a source the
engine does not know may lead here, while a known one was asked already. An
upload that names no source holds its own files, or reads a package. One
repaired since the engine started says itself what it reads.
-}
unreadReaders :: FilePath -> Maybe FilePath -> MethodConfig -> M.Map Text MethodConfig -> IO [Text]
unreadReaders home package mc available = do
    ownFiles <- readsUnder home (mcOrigin mc)
    folders <- UploadedDB.methodFolders
    if ownFiles || isJust package then catMaybes <$> traverse mayRead (filter leftOut folders) else pure []
  where
    leftOut :: UploadedDB.UploadFolder -> Bool
    leftOut folder = UploadedDB.ufPath folder `notElem` mapMaybe mcHome (M.elems available)

    mayRead :: UploadedDB.UploadFolder -> IO (Maybe Text)
    mayRead folder = case UploadedDB.ufMeta folder of
        Right meta -> do
            reading <- either (const (pure False)) (readsWhatGoes . fst) =<< originOf (UploadedDB.ufPath folder) meta
            pure (if reading then Just (T.pack (UploadedDB.ufPath folder) <> " can be read now") else Nothing)
        Left UploadedDB.MetaAbsent -> pure Nothing
        Left fault@(UploadedDB.MetaUnreadable _) -> pure (Just (UploadedDB.metaFaultText (UploadedDB.ufPath folder) fault))
        Left fault@(UploadedDB.MetaRefused source _)
            | maybe (isJust package) mayLeadHere source -> pure (Just (UploadedDB.metaFaultText (UploadedDB.ufPath folder) fault))
            | otherwise -> pure Nothing

    readsWhatGoes :: MethodOrigin -> IO Bool
    readsWhatGoes origin = or <$> traverse (`readsUnder` origin) (home : maybeToList package)

    mayLeadHere :: Text -> Bool
    mayLeadHere source = source == mcName mc || M.notMember source available

{- | The uploaded package a collection reads one method of, when no other
collection reads it any more. Only a directory under @uploads/methods/@ marked
as a shared package counts: a configured package is not the engine's to
delete, and an archive may hold a file named as the mark is.
-}
packageReadByAlone :: MethodConfig -> [MethodConfig] -> IO (Maybe FilePath)
packageReadByAlone mc others = do
    uploads <- canonicalizePath =<< UploadedDB.getMethodUploadsDir
    files <- traverse canonicalizePath (methodFiles (mcOrigin mc))
    case splitDirectories . makeRelative uploads <$> files of
        Just (entry : _)
            | isJust (mcPackageMethod mc)
            , entry `notElem` ["/", "..", "."] -> do
                let package = uploads </> entry
                shared <- doesFileExist (package </> UploadedDB.sharedPackageMarker)
                readers <- if shared then othersReading package mc others else pure []
                pure (if shared && null readers then Just package else Nothing)
        _ -> pure Nothing

--------------------------------------------------------------------------------
-- Merged reference data helpers
--------------------------------------------------------------------------------

-- | Get the merged SynonymDB from all loaded synonym databases.
getMergedSynonymDB :: DatabaseManager -> IO SynonymDB
getMergedSynonymDB = atomically . mergedSynonyms

{- | The loaded synonym sets merged, read in the caller's transaction: an index
built from it in the same transaction numbers its groups as the sets loaded at
that moment do. Merged once per change of the sets, when first asked.
-}
mergedSynonyms :: DatabaseManager -> STM SynonymDB
mergedSynonyms manager = do
    cached <- readTVar (dmMergedSynonymCache manager)
    case cached of
        Just merged -> pure merged
        Nothing -> do
            loaded <- readTVar (dmLoadedFlowSyns manager)
            let merged = if M.null loaded then emptySynonymDB else mergeSynonymDBs (M.elems loaded)
            writeTVar (dmMergedSynonymCache manager) (Just merged)
            pure merged

{- | Surface one-way synonym bridges whose direction constraint is void in the
(merged) set, re-linked in the opposite view by an untyped transitive chain or
a contradictory row ('reopenedBridges'). 'demoteDuplicates' only drops the exact
duplicate pair, so this residue would otherwise silently widen a curated
one-way bridge back to both directions. Called where the merged set is about to
drive a database load, not on the request-path getters, so it fires once per
load rather than per query.
-}
warnReopenedBridges :: SynonymDB -> IO ()
warnReopenedBridges synDB =
    forM_ (reopenedBridges synDB) $ \e ->
        reportProgress Warning $
            "Flow synonyms: one-way bridge "
                <> show (seA e)
                <> " = "
                <> show (seB e)
                <> " ("
                <> dirLabel (seDir e)
                <> ") is re-linked in the opposite direction's view by other rows; its direction restriction is void"
  where
    dirLabel :: BridgeDirection -> String
    dirLabel BridgeBoth = "both"
    dirLabel BridgeInput = "input"
    dirLabel BridgeOutput = "output"

{- | The table registered under the built-in synonym table's name, alone: an
export renaming its flows reads the curated table, not the uploaded or
extracted ones merged with it. That is the engine's own table unless the
operator named a file of their own in its place; empty when they switched it
off.
-}
getBuiltinSynonymDB :: DatabaseManager -> IO SynonymDB
getBuiltinSynonymDB manager = fromMaybe emptySynonymDB . M.lookup (builtinName BuiltinFlowSynonyms) <$> readTVarIO (dmLoadedFlowSyns manager)

-- | The configured list of flows of that name.
flowListNamed :: DatabaseManager -> Text -> Maybe FlowListConfig
flowListNamed manager name = find ((== name) . flName) (dmFlowLists manager)

-- | Get the merged CompartmentMap from all loaded compartment mappings.
getMergedCompartmentMap :: DatabaseManager -> IO CompartmentMap
getMergedCompartmentMap manager = do
    loaded <- readTVarIO (dmLoadedCompMaps manager)
    return $ mconcat (M.elems loaded)

{- | Get the merged 'EnergyDensityMap' from all loaded energy-density sets.
First-wins union over active CSVs, mirroring 'getMergedCompartmentMap'.
-}
getMergedEnergyDensities :: DatabaseManager -> IO EnergyDensityMap
getMergedEnergyDensities manager = do
    loaded <- readTVarIO (dmLoadedEnergyDensities manager)
    return $ M.unions (M.elems loaded)

{- | Get the merged UnitConfig from all loaded unit definitions.
Memoized: pure over the loaded-unit-def set, invalidated on mutation.
-}
getMergedUnitConfig :: DatabaseManager -> IO UnitConversion.UnitConfig
getMergedUnitConfig manager = do
    cached <- readTVarIO (dmMergedUnitConfigCache manager)
    case cached of
        Just cfg -> pure cfg
        Nothing -> do
            loaded <- readTVarIO (dmLoadedUnitDefs manager)
            let !cfg =
                    if M.null loaded
                        then UnitConversion.defaultUnitConfig
                        else UnitConversion.mergeUnitConfigs (M.elems loaded)
            atomically $ writeTVar (dmMergedUnitConfigCache manager) (Just cfg)
            pure cfg

{- | What a database of this configuration is parsed under, given the merged
unit table. Every load from files goes through here, and a cache is trusted
only if it records the same inputs.
-}
buildInputsOf :: UnitConversion.UnitConfig -> DatabaseConfig -> BuildInputs
buildInputsOf unitConfig dbConfig =
    BuildInputs
        { biUnitConfig = unitConfig
        , biLocationAliases = dcLocationAliases dbConfig
        , biAllocation = filesReading (dcReading dbConfig)
        , biPatches = dcPatches dbConfig
        }

{- | The parsed geographies in the shape every consumer reads them: a
@Map ChildLocation [ParentLocation]@, walked by the LCIA regionalized scoring
path (see 'Method.Mapping.computeRegionalizedLCIAScore') and by supplier
resolution. Fills 'dmLocationHierarchy'; the spec reads it too, so the shape
under test is the shape the matcher gets.
-}
hierarchyFromGeographies :: M.Map Text (Text, [Text]) -> M.Map Location [Location]
hierarchyFromGeographies = M.map (map Location . snd) . M.mapKeysMonotonic Location

{- | The same table in the shape a geography filter reads it. Read here rather
than at each of the dozen call sites, so a filter and the count beside it cannot
end up reading the same table two different ways.
-}
managerGeographies :: DatabaseManager -> Geographies
managerGeographies = readGeographies . dmLocationHierarchy

{- | The biosphere flows and units of every loaded database, read for a
calculation rooted at one of them: a cross-database inventory carries flows of
any of them, and read through the root's alone it would lose the others
without a word. A UUID two databases declare is the root's flow, then its
dependencies', as in 'flowClosure': a flow corrected in the root is the one its
scores read, whatever another loaded database says of it.

Memoized, since a calculation asks for it once per method. Two databases that
describe one UUID differently are named in the log rather than hidden.
Technosphere flows are not merged here because characterization (the only
consumer of this cache) targets biosphere flows exclusively.
-}
getMergedFlowMetadata :: DatabaseManager -> Text -> IO (BioFlowDB, UnitDB)
getMergedFlowMetadata manager root = do
    (snap, toCompare) <- atomically $ do
        cached <- readTVar (dmMergedFlowMetadataCache manager)
        case M.lookup root cached of
            Just snap -> pure (snap, [])
            Nothing -> do
                -- Built inside the transaction that publishes it, as a flow closure is.
                loaded <- readTVar (dmLoadedDbs manager)
                let dbs = metadataSources root loaded
                    !snap = mergedMetadata dbs
                modifyTVar' (dmMergedFlowMetadataCache manager) (M.insert root snap)
                pure (snap, if M.null cached then dbs else [])
    warnCollisions "BioFlowDB" "biosphere flow" (collisions bioFingerprint (map dbBioFlows toCompare))
    warnCollisions "UnitDB" "unit" (collisions unitFingerprint (map dbUnits toCompare))
    pure snap
  where
    bioFingerprint :: BiosphereFlow -> (Text, Text, Maybe Text)
    bioFingerprint f = (bfName f, bfCompartmentName f, bfCompartmentSub f)

    unitFingerprint :: Unit -> Text
    unitFingerprint = unitName

    warnCollisions :: String -> String -> [UUID] -> IO ()
    warnCollisions table kind hits =
        unless (null hits) $
            reportProgress Warning $
                "[merged "
                    <> table
                    <> "] "
                    <> show (length hits)
                    <> " UUID collision(s) with divergent "
                    <> kind
                    <> " metadata; keeping the asked database's, then its dependencies'. Samples: "
                    <> show (take 3 hits)

    collisions :: (Ord fp) => (v -> fp) -> [Map UUID v] -> [UUID]
    collisions fp ms =
        let step = M.foldlWithKey' (insertFp fp)
            insertFp f acc k v = M.insertWith S.union k (S.singleton (f v)) acc
            merged = foldl step (M.empty :: Map UUID (S.Set fp)) ms
         in [u | (u, fps) <- M.toList merged, S.size fps > 1]

-- | The loaded databases in the order their flows and units are read for a calculation rooted at one of them.
metadataSources :: Text -> Map Text LoadedDatabase -> [Database]
metadataSources root loaded = mapMaybe (fmap ldDatabase . (`M.lookup` loaded)) (nubOrd (root : dependencyNames loaded root <> M.keys loaded))

mergedMetadata :: [Database] -> (BioFlowDB, UnitDB)
mergedMetadata dbs = (bios, units)
  where
    !bios = M.unions (map dbBioFlows dbs)
    !units = M.unions (map dbUnits dbs)

-- | Status of a reference data resource for API responses
data RefDataStatus = RefDataStatus
    { rdsName :: !Text
    , rdsDisplayName :: !Text
    , rdsDescription :: !(Maybe Text)
    , rdsStatus :: !DatabaseLoadStatus
    , rdsIsUploaded :: !Bool
    , rdsIsAuto :: !Bool
    , rdsEntryCount :: !Int
    , rdsAdded :: !(Maybe AddedAt) -- When an upload made it; none for a built-in or extracted table
    }
    deriving (Show, Eq, Generic)

instance ToJSON RefDataStatus where
    toJSON RefDataStatus{..} =
        A.object
            [ "rdsName" .= rdsName
            , "rdsDisplayName" .= rdsDisplayName
            , "rdsDescription" .= rdsDescription
            , "rdsStatus" .= rdsStatus
            , "rdsIsUploaded" .= rdsIsUploaded
            , "rdsIsAuto" .= rdsIsAuto
            , "rdsEntryCount" .= rdsEntryCount
            , "rdsAdded" .= rdsAdded
            ]

instance FromJSON RefDataStatus where
    parseJSON = A.withObject "RefDataStatus" $ \v ->
        RefDataStatus
            <$> v .: "rdsName"
            <*> v .: "rdsDisplayName"
            <*> v .:? "rdsDescription"
            <*> v .: "rdsStatus"
            <*> v .: "rdsIsUploaded"
            <*> v .: "rdsIsAuto"
            <*> v .: "rdsEntryCount"
            <*> v .:? "rdsAdded"

--------------------------------------------------------------------------------
-- Generic ref-data operations (shared by flow synonyms, compartment maps, units)
--------------------------------------------------------------------------------

-- | Operations for a ref-data kind: everything that varies between the three.
data RefDataOps a = RefDataOps
    { rdoAvailableVar :: !(DatabaseManager -> TVar (Map Text RefDataConfig))
    , rdoLoadedVar :: !(DatabaseManager -> TVar (Map Text a))
    , rdoParse :: !(BL.ByteString -> Either Text a)
    , rdoCount :: !(a -> Int)
    , rdoLabel :: !String
    , rdoUploadSubdir :: !FilePath -- under the data directory's uploads/
    , rdoCanDelete :: !(RefDataConfig -> Bool)
    }

flowSynOps :: RefDataOps SynonymDB
flowSynOps =
    RefDataOps
        { rdoAvailableVar = dmAvailableFlowSyns
        , rdoLoadedVar = dmLoadedFlowSyns
        , rdoParse = first T.pack . buildFromCSV
        , rdoCount = synonymCount
        , rdoLabel = "flow synonyms"
        , rdoUploadSubdir = "flow-synonyms"
        , rdoCanDelete = \rd -> rdIsUploaded rd || rdIsAuto rd
        }

compMapOps :: RefDataOps CompartmentMap
compMapOps =
    RefDataOps
        { rdoAvailableVar = dmAvailableCompMaps
        , rdoLoadedVar = dmLoadedCompMaps
        , rdoParse = first T.pack . buildCompartmentMapFromCSV
        , rdoCount = compartmentMapSize
        , rdoLabel = "compartment mapping"
        , rdoUploadSubdir = "compartment-mappings"
        , rdoCanDelete = rdIsUploaded
        }

unitDefOps :: RefDataOps UnitConversion.UnitConfig
unitDefOps =
    RefDataOps
        { rdoAvailableVar = dmAvailableUnitDefs
        , rdoLoadedVar = dmLoadedUnitDefs
        , rdoParse = UnitConversion.buildFromCSV
        , rdoCount = UnitConversion.unitCount
        , rdoLabel = "units"
        , rdoUploadSubdir = "units"
        , rdoCanDelete = rdIsUploaded
        }

energyDensityOps :: RefDataOps EnergyDensityMap
energyDensityOps =
    RefDataOps
        { rdoAvailableVar = dmAvailableEnergyDensities
        , rdoLoadedVar = dmLoadedEnergyDensities
        , rdoParse = first T.pack . buildEnergyDensityMapFromCSV
        , rdoCount = energyDensityMapSize
        , rdoLabel = "energy densities"
        , rdoUploadSubdir = "energy-densities"
        , rdoCanDelete = rdIsUploaded
        }

listRefDataG :: RefDataOps a -> DatabaseManager -> IO [RefDataStatus]
listRefDataG ops manager = do
    available <- readTVarIO (rdoAvailableVar ops manager)
    loaded <- readTVarIO (rdoLoadedVar ops manager)
    return
        [ RefDataStatus
            { rdsName = rdName rd
            , rdsDisplayName = rdName rd
            , rdsDescription = rdDescription rd
            , rdsStatus = if M.member (rdName rd) loaded then Loaded else Unloaded
            , rdsIsUploaded = rdIsUploaded rd
            , rdsIsAuto = rdIsAuto rd
            , rdsEntryCount = maybe 0 (rdoCount ops) (M.lookup (rdName rd) loaded)
            , rdsAdded = rdAdded rd
            }
        | rd <- M.elems available
        ]

loadRefDataG :: RefDataOps a -> DatabaseManager -> Text -> IO (Either Text ())
loadRefDataG ops manager name = do
    available <- readTVarIO (rdoAvailableVar ops manager)
    case M.lookup name available of
        Nothing -> return $ Left $ T.pack (rdoLabel ops) <> " not found: " <> name
        Just rd -> do
            loaded <- readTVarIO (rdoLoadedVar ops manager)
            if M.member name loaded
                then return $ Right ()
                else do
                    result <- readRefDataSource (rdSource rd)
                    case result of
                        Left err -> return $ Left err
                        Right csvData -> case rdoParse ops csvData of
                            Left err -> return $ Left err
                            Right val -> do
                                atomically $ do
                                    modifyTVar' (rdoLoadedVar ops manager) (M.insert name val)
                                    invalidateMergedRefCaches manager
                                keepForNextStart UploadedDB.LoadAtStart rd
                                reportProgress Info $ "Loaded " <> rdoLabel ops <> ": " <> T.unpack name
                                return $ Right ()

unloadRefDataG :: RefDataOps a -> DatabaseManager -> Text -> IO (Either Text ())
unloadRefDataG ops manager name = do
    loaded <- readTVarIO (rdoLoadedVar ops manager)
    if M.member name loaded
        then do
            atomically $ do
                modifyTVar' (rdoLoadedVar ops manager) (M.delete name)
                invalidateMergedRefCaches manager
            available <- readTVarIO (rdoAvailableVar ops manager)
            forM_ (M.lookup name available) (keepForNextStart UploadedDB.LeaveAtStart)
            reportProgress Info $ "Unloaded " <> rdoLabel ops <> ": " <> T.unpack name
            return $ Right ()
        else return $ Left $ T.pack (rdoLabel ops) <> " not loaded: " <> name

-- | Only for an upload: what the configuration names, it also says whether to load.
keepForNextStart :: UploadedDB.AtStart -> RefDataConfig -> IO ()
keepForNextStart atStart rd = case rdSource rd of
    FromFile csvPath | rdIsUploaded rd -> UploadedDB.recordAtStart (takeDirectory csvPath) atStart
    _ -> pure ()

{- | Drop the merged-ref-data caches. Conservatively clears both: the
flow-metadata and unit-config snapshots are cheap to rebuild lazily, and
ref-data changes (units, flow synonyms, compartment maps) are rare enough
that per-kind dispatch adds no observable value.
-}
invalidateMergedRefCaches :: DatabaseManager -> STM ()
invalidateMergedRefCaches manager = do
    writeTVar (dmMergedSynonymCache manager) Nothing
    writeTVar (dmMergedFlowMetadataCache manager) M.empty
    writeTVar (dmMergedUnitConfigCache manager) Nothing

addRefDataG :: RefDataOps a -> DatabaseManager -> RefDataConfig -> IO ()
addRefDataG ops manager rd =
    atomically $ modifyTVar' (rdoAvailableVar ops manager) (M.insert (rdName rd) rd)

removeRefDataG :: RefDataOps a -> DatabaseManager -> Text -> IO (Either Text ())
removeRefDataG ops manager name = do
    available <- readTVarIO (rdoAvailableVar ops manager)
    case M.lookup name available of
        Nothing -> return $ Left $ T.pack (rdoLabel ops) <> " not found: " <> name
        Just rd | not (rdoCanDelete ops rd) -> return $ Left $ "Cannot delete preinstalled " <> T.pack (rdoLabel ops)
        Just rd -> do
            loaded <- readTVarIO (rdoLoadedVar ops manager)
            if M.member name loaded
                then return $ Left "Unload before deleting"
                else do
                    removeUploadedRefData rd
                    atomically $ modifyTVar' (rdoAvailableVar ops manager) (M.delete name)
                    return $ Right ()

-- | Auto-load active flow synonyms using binary cache for speed
autoLoadFlowSynonyms :: TVar (Map Text SynonymDB) -> [RefDataConfig] -> IO ()
autoLoadFlowSynonyms loadedVar configs =
    forM_ (filter rdActive configs) $ \rd -> do
        -- The binary cache pays for a registry of 161K pairs; the built-in
        -- table holds a thousand and parses in milliseconds.
        result <- case rdSource rd of
            FromFile path -> loadFromCSVFileWithCache path
            BuiltIn t -> pure (buildFromCSV (builtinContent t))
        case result of
            Right synDB -> do
                atomically $ modifyTVar' loadedVar (M.insert (rdName rd) synDB)
                reportProgress Info $
                    "  [OK] Loaded flow synonyms: "
                        <> T.unpack (rdName rd)
                        <> " ("
                        <> show (synonymCount synDB)
                        <> " entries)"
            Left err ->
                reportError $ "  [FAIL] Failed to load flow synonyms " <> T.unpack (rdName rd) <> ": " <> err

-- | Auto-load active reference data at startup
autoLoadRefData :: RefDataOps a -> TVar (Map Text a) -> [RefDataConfig] -> IO ()
autoLoadRefData ops loadedVar configs =
    forM_ (filter rdActive configs) $ \rd -> do
        result <- readRefDataSource (rdSource rd)
        case result of
            Right csvData -> case rdoParse ops csvData of
                Right val -> do
                    atomically $ modifyTVar' loadedVar (M.insert (rdName rd) val)
                    reportProgress Info $
                        "  [OK] Loaded "
                            <> rdoLabel ops
                            <> ": "
                            <> T.unpack (rdName rd)
                            <> " ("
                            <> show (rdoCount ops val)
                            <> " entries)"
                Left err ->
                    reportError $ "  [FAIL] Failed to parse " <> rdoLabel ops <> " " <> T.unpack (rdName rd) <> ": " <> T.unpack err
            Left err -> reportError $ "  [FAIL] Failed to read " <> T.unpack (rdName rd) <> ": " <> T.unpack err

-- Public API: delegates to generic ops

listFlowSynonyms :: DatabaseManager -> IO [RefDataStatus]
listFlowSynonyms = listRefDataG flowSynOps

loadFlowSynonyms :: DatabaseManager -> Text -> IO (Either Text ())
loadFlowSynonyms manager name = reindexingIfChanged manager (loadRefDataG flowSynOps manager name)

unloadFlowSynonyms :: DatabaseManager -> Text -> IO (Either Text ())
unloadFlowSynonyms manager name = reindexingIfChanged manager (unloadRefDataG flowSynOps manager name)

-- | A change of the synonym sets, then 'reindexLoaded' if it changed which sets are loaded.
reindexingIfChanged :: DatabaseManager -> IO a -> IO a
reindexingIfChanged manager change = do
    let loadedSets = M.keysSet <$> readTVarIO (dmLoadedFlowSyns manager)
    before <- loadedSets
    outcome <- change
    after <- loadedSets
    outcome <$ when (before /= after) (reindexLoaded manager)

{- | The supplier index of every loaded database, built again under the
synonym sets loaded now. An index files suppliers by synonym group, and the
groups are numbered anew whenever a set is loaded or unloaded: an index built
before would answer a group's number with the suppliers of another group.

Each index comes from the database and the synonym sets the same transaction
reads. The transaction installs it unbuilt, and the build runs just after,
outside it.
-}
reindexLoaded :: DatabaseManager -> IO ()
reindexLoaded manager = do
    indexes <- atomically $ do
        synonymDB <- mergedSynonyms manager
        loaded <- readTVar (dmLoadedDbs manager)
        let unbuilt = ML.mapWithKey (`indexOf` synonymDB) loaded
        modifyTVar' (dmIndexedDbs manager) (ML.union unbuilt)
        pure unbuilt
    mapM_ Control.Exception.evaluate indexes

addFlowSynonyms :: DatabaseManager -> RefDataConfig -> IO ()
addFlowSynonyms = addRefDataG flowSynOps

removeFlowSynonyms :: DatabaseManager -> Text -> IO (Either Text ())
removeFlowSynonyms = removeRefDataG flowSynOps

flowSynonymsUploadsDir :: IO FilePath
flowSynonymsUploadsDir = refDataUploadsDir flowSynOps

-- | Get synonym groups for a specific loaded flow synonyms resource.
getFlowSynonymGroups :: DatabaseManager -> Text -> IO (Either Text [[Text]])
getFlowSynonymGroups manager name = do
    loaded <- readTVarIO (dmLoadedFlowSyns manager)
    case M.lookup name loaded of
        Nothing -> return $ Left $ "Flow synonyms not loaded: " <> name
        Just synDB -> return $ Right $ M.elems (synIdToNames synDB)

listCompartmentMappings :: DatabaseManager -> IO [RefDataStatus]
listCompartmentMappings = listRefDataG compMapOps

loadCompartmentMappings :: DatabaseManager -> Text -> IO (Either Text ())
loadCompartmentMappings = loadRefDataG compMapOps

unloadCompartmentMappings :: DatabaseManager -> Text -> IO (Either Text ())
unloadCompartmentMappings = unloadRefDataG compMapOps

addCompartmentMappings :: DatabaseManager -> RefDataConfig -> IO ()
addCompartmentMappings = addRefDataG compMapOps

removeCompartmentMappings :: DatabaseManager -> Text -> IO (Either Text ())
removeCompartmentMappings = removeRefDataG compMapOps

compartmentMappingsUploadsDir :: IO FilePath
compartmentMappingsUploadsDir = refDataUploadsDir compMapOps

listUnitDefs :: DatabaseManager -> IO [RefDataStatus]
listUnitDefs = listRefDataG unitDefOps

loadUnitDefs :: DatabaseManager -> Text -> IO (Either Text ())
loadUnitDefs = loadRefDataG unitDefOps

unloadUnitDefs :: DatabaseManager -> Text -> IO (Either Text ())
unloadUnitDefs = unloadRefDataG unitDefOps

addUnitDefs :: DatabaseManager -> RefDataConfig -> IO ()
addUnitDefs = addRefDataG unitDefOps

removeUnitDefs :: DatabaseManager -> Text -> IO (Either Text ())
removeUnitDefs = removeRefDataG unitDefOps

unitDefsUploadsDir :: IO FilePath
unitDefsUploadsDir = refDataUploadsDir unitDefOps

-- | Where uploads of a kind are written and found again at the next start.
refDataUploadsDir :: RefDataOps a -> IO FilePath
refDataUploadsDir = UploadedDB.getRefDataUploadsDir . rdoUploadSubdir

--------------------------------------------------------------------------------
-- Reference data helpers
--------------------------------------------------------------------------------

{- | Parse a geographies CSV file (code,display_name,parents) into a lookup map.
Parents field uses '|' as separator. display_name is optional (falls back to code).
Comment lines start with '#', and the header row starts with "code".

Quoting is the reason this goes through a real CSV reader rather than splitting
on commas: several location codes carry one -- @Europe, Western@,
@IAI Area, EU27 & EFTA@ -- and a hand-split would cut them in half, turning a
region into two codes that match nothing.
-}
parseGeographiesCSV :: FilePath -> IO (Either Text (Map Text (Text, [Text])))
parseGeographiesCSV path = do
    exists <- doesFileExist path
    if not exists
        then do
            reportProgress Warning $ "Geographies file not found: " <> path <> " (running with no hierarchy)"
            return (Right M.empty)
        else parseGeographies (T.pack path) <$> BS.readFile path

-- | Load CSV file content from path.
loadRefDataCSV :: FilePath -> IO (Either Text BL.ByteString)
loadRefDataCSV path = do
    exists <- doesFileExist path
    if not exists
        then return $ Left $ "File not found: " <> T.pack path
        else Right <$> BL.readFile path

-- | The bytes of a reference table, wherever it comes from.
readRefDataSource :: RefDataSource -> IO (Either Text BL.ByteString)
readRefDataSource (BuiltIn t) = pure (Right (builtinContent t))
readRefDataSource (FromFile path) = loadRefDataCSV path

{- | Discover uploaded reference data from a directory.
Each subdirectory should contain a data.csv and optional meta.toml.
-}
discoverUploadedRefData :: FilePath -> IO [RefDataConfig]
discoverUploadedRefData baseDir = do
    exists <- doesDirectoryExist baseDir
    if not exists
        then return []
        else do
            entries <- listDirectory baseDir
            fmap catMaybes $ forM entries $ \entry -> do
                let dirPath = baseDir </> entry
                    csvPath = dirPath </> "data.csv"
                csvExists <- doesFileExist csvPath
                if csvExists
                    then do
                        UploadedDB.TableMeta{UploadedDB.tmDisplayName = given, UploadedDB.tmDescription = description, UploadedDB.tmAdded = added, UploadedDB.tmAtStart = atStart} <- UploadedDB.readTableMeta dirPath
                        let folder = T.pack entry
                            name = fromMaybe folder given
                            isAuto = "auto-" `T.isPrefixOf` folder
                        reportProgress Info $ "Discovered uploaded ref data: " <> T.unpack name
                        return $
                            Just
                                RefDataConfig
                                    { rdName = name
                                    , rdSource = FromFile csvPath
                                    , rdActive = maybe (not isAuto) (== UploadedDB.LoadAtStart) atStart -- Extracted synonyms are noisy: only on request
                                    , rdIsUploaded = True
                                    , rdIsAuto = isAuto
                                    , rdDescription = description
                                    , rdAdded = added
                                    }
                    else return Nothing

{- | Remove the directory an uploaded table was read from. Its name can differ
from the table's: an upload is registered under the name the user typed and
written under a slug of it.
-}
removeUploadedRefData :: RefDataConfig -> IO ()
removeUploadedRefData rd = case rdSource rd of
    BuiltIn _ -> pure ()
    FromFile csvPath -> removeUploadDir (takeDirectory csvPath)

removeUploadDir :: FilePath -> IO ()
removeUploadDir uploadDir = do
    exists <- doesDirectoryExist uploadDir
    when exists $ do
        result <- try $ removeDirectoryRecursive uploadDir
        case result of
            Left (e :: SomeException) ->
                reportError $ "Failed to delete " <> uploadDir <> ": " <> show e
            Right () ->
                reportProgress Info $ "Deleted: " <> uploadDir

-- | The sentence a candidate synonym set carries about where it came from.
newtype SynonymOrigin = SynonymOrigin Text

{- | Persist auto-extracted synonym pairs as an opt-in candidate set.
Writes CSV to <data dir>/uploads/flow-synonyms/auto-{source}/data.csv and registers it
inactive. The pairs never enter the matching: flow matching trusts only the
curated registry (data/flows.csv) plus sources the user explicitly activates
(activation is kept across starts and reaches the databases already loaded);
DB-embedded synonyms are a bootstrap input for offline curation, not a runtime
one. To regenerate a stale candidate, remove the source and reload.
-}
autoCreateFlowSynonyms :: DatabaseManager -> Text -> SynonymOrigin -> [(Text, Text)] -> IO ()
autoCreateFlowSynonyms manager sourceName origin pairs =
    registerSynonymCandidate manager sourceName origin (synonymCandidate pairs)

{- | 'autoCreateFlowSynonyms' for a candidate set already worked out, or one
held unevaluated: a method read from its cache brings its own.
-}
registerSynonymCandidate :: DatabaseManager -> Text -> SynonymOrigin -> Maybe SynonymCandidate -> IO ()
registerSynonymCandidate manager sourceName (SynonymOrigin description) candidate = do
    -- A source named with a path separator would be written outside this folder.
    let slug = "auto-" <> T.map (\c -> if isPathSeparator c then '-' else c) sourceName
    -- Skip if already registered (persisted candidate from a previous run,
    -- discovered at startup, or extracted earlier this session). Asked before
    -- anything looks at the candidate: it takes seconds to work out from a
    -- large method, which a start that already holds it must not pay. Asked of
    -- the folder too: a table uploaded as "Auto EF" is written in auto-ef.
    path <- (\dir -> dir </> T.unpack slug </> "data.csv") <$> flowSynonymsUploadsDir
    alreadyExtracted <- atomically $ (\tables -> M.member slug tables || any ((== FromFile path) . rdSource) tables) <$> readTVar (dmAvailableFlowSyns manager)
    if alreadyExtracted
        then reportProgress Info $ "  [AUTO] " <> T.unpack slug <> ": candidate already extracted"
        else forM_ candidate $ \SynonymCandidate{scCsv = csv, scPairCount = pairCount, scJunkTokens = junkTokens, scOverFrequent = excludedSyns, scFusedClasses = fusedClasses} -> do
            unless (null junkTokens) $
                reportProgress Info $
                    "  [AUTO] "
                        <> T.unpack slug
                        <> ": dropped "
                        <> show (length junkTokens)
                        <> " placeholder/non-substance synonym tokens: "
                        <> T.unpack (T.intercalate ", " (take 8 junkTokens))
            unless (null excludedSyns) $
                reportProgress Info $
                    "  [AUTO] "
                        <> T.unpack slug
                        <> ": excluded "
                        <> show (length excludedSyns)
                        <> " over-frequent synonym tokens (class labels/stop-words): "
                        <> T.unpack
                            ( T.intercalate ", " $
                                map (\(tok, n) -> tok <> "(" <> T.pack (show n) <> ")") (take 8 excludedSyns)
                            )
            let dir = takeDirectory path
            createDirectoryIfMissing True dir
            BS.writeFile path csv
            UploadedDB.writeTableMeta dir UploadedDB.TableMeta{UploadedDB.tmDisplayName = Just slug, UploadedDB.tmDescription = Just description, UploadedDB.tmAdded = Nothing, UploadedDB.tmAtStart = Just UploadedDB.LeaveAtStart}
            let rd =
                    RefDataConfig
                        { rdName = slug
                        , rdSource = FromFile path
                        , rdActive = False -- auto-extracted synonyms inactive by default (noisy, use curated data/flows.csv)
                        , rdIsUploaded = True
                        , rdIsAuto = True
                        , rdDescription = Just description
                        , rdAdded = Nothing
                        }
            addFlowSynonyms manager rd
            -- An oversized class means the transitive closure fused unrelated
            -- substances through an ambiguous bridge (a junk hub): surface it
            -- so the curator sees it before ever activating the source.
            forM_ fusedClasses $ \(size, names) ->
                reportProgress Warning $
                    "  [AUTO] "
                        <> T.unpack slug
                        <> ": synonym closure fused "
                        <> show size
                        <> " names into one class (possible junk hub); e.g. "
                        <> T.unpack (T.intercalate ", " names)
            reportProgress Info $
                "  [AUTO] "
                    <> T.unpack slug
                    <> ": "
                    <> show pairCount
                    <> " candidate synonym pairs (opt-in, not loaded)"
