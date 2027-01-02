{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

{- |
Module      : API.DatabaseHandlers
Description : Database management API handlers

Extracted from API.Routes to reduce module size and improve organization.
Contains handlers for database listing, loading, unloading, uploading, and deletion.
-}
module API.DatabaseHandlers (
    -- * Handlers
    getDatabases,
    loadDatabaseHandler,
    unloadDatabaseHandler,
    relinkDatabaseHandler,
    relinkResponse,
    gapReportHandler,
    gapReportToAPI,
    gapReportOn,
    editReportToAPI,
    writeReportToAPI,
    qualityReportHandler,
    qualityReportToAPI,
    qualityReportOn,
    computedQualityReportToAPI,
    coverageReportHandler,
    coverageReportToAPI,
    explainCFToAPI,
    explainedFlowAPI,
    copyDatabaseHandler,
    deriveDatabaseHandler,
    createDatabaseHandler,
    systemModelHandler,
    deleteDatabaseHandler,
    deleteActivitiesHandler,
    createActivitiesHandler,
    replaceActivityHandler,
    editExchangesHandler,
    editActivitiesHandler,
    supplyMissingHandler,
    activitiesReportToAPI,
    editDatabaseParametersHandler,
    editFlowsHandler,
    readRecipesHandler,
    sheetOfRecipesHandler,
    askedSheet,
    recipesFromHandler,
    askedFrom,
    writeRecipesHandler,
    recipesToAPI,
    flowsReportToAPI,
    databaseHistoryHandler,
    databaseHistoryToAPI,
    parametersReportToAPI,
    listScenariosHandler,
    saveScenarioHandler,
    dropScenarioHandler,
    exportDatabaseHandler,
    packageDatabaseHandler,
    packageRequirements,
    flowListsHandler,
    softwareHandler,
    documentFileHandler,
    setLicenceHandler,
    setReleaseHandler,
    setDisplayNameHandler,
    setDescriptionHandler,
    acceptSubstitutionHandler,
    geographiesHandler,
    refuseUnlessGranted,
    servedLicence,
    exportMethodHandler,
    HeaderItems (..),
    exportHeaders,
    encodeExportReport,
    uploadDatabaseHandler,
    uploadMethodHandler,
    availableMethodCollectionsHandler,
    installMethodCollectionHandler,
    deleteMethodHandler,
    refusalStatus,

    -- * Setup Page Handlers
    getDatabaseSetupHandler,
    addDependencyHandler,
    removeDependencyHandler,
    setDataPathHandler,
    finalizeDatabaseHandler,
    faultSentence,

    -- * Reference data handlers
    RefDataKind (..),
    listRefData,
    loadRefData,
    unloadRefData,
    deleteRefData,
    uploadRefData,
    getFlowSynonymGroupsHandler,
    downloadRefDataHandler,
    refDataRowsHandler,
    refDataRows,

    -- * Helpers
    convertDbStatus,
    guardMutation,
    refuseWrite,
    uploadRefusal,
    memoryRefusal,
    loadRefusal,
    copyRefusal,
    quotaCounts,
    loadQuotaRefusal,
    copyQuotaRefusal,
    simpleAction,
    formatToText,
    namedMasterData,
    MasterList (..),
    OwnMasterData (..),
    ownMasterData,
    uploadSizeCap,
    uploadBodyCeiling,
    streamToTempFile,
    UploadRejection (..),
) where

import Codec.Archive.Zip.Conduit.Zip (ZipData (..))
import Conduit (sourceLazy, yieldMany)
import Control.Applicative ((<|>))
import Control.Exception (IOException, SomeException, onException, try)
import Control.Monad (filterM, forM_, mfilter, unless, void, when)
import Control.Monad.Catch (finally)
import Control.Monad.IO.Class (liftIO)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Csv as Csv
import Data.Either (lefts, rights)
import Data.List (find, isPrefixOf, sortOn, unsnoc)
import qualified Data.Map as M
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Word (Word64)
import Database.ExportNote (ExportNote (..), ExportReport (..), NoteLevel (..), changed, itemized, summary)
import Network.HTTP.Types.URI (urlEncode)
import Progress (ProgressLevel (Warning), reportProgress)
import Servant (Header, Headers, ServerError, SourceIO, addHeader, err400, err403, err404, err409, err413, err422, err500, err502, errBody, throwError)
import qualified Servant.Types.SourceT as S
import System.Directory (doesDirectoryExist)
import qualified System.Directory
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO (hClose, openBinaryTempFile)

-- Flow synonyms

-- Compartment mappings

-- Unit definitions

import qualified Database.ComputedQuality as CQ

import API.Types (
    ActivateResponse (..),
    ActivitiesEditRequest (..),
    ActivitiesEditResponse (..),
    ActivityInput (..),
    ActivityWriteRequest (..),
    ActivityWriteResponse (..),
    AggregatesRequest (..),
    AvailableMethodCollection (..),
    BinaryContent (..),
    BlockedAPI (..),
    BridgeGroupAPI (..),
    BridgedFlowAPI (..),
    ChangedRowAPI (..),
    CollectionBridgesAPI (..),
    ComputedQualityReportAPI (..),
    CoverageReportAPI (..),
    CreateRequest (..),
    DatabaseExportHeaders,
    DatabaseExportRequest (..),
    DatabaseHistoryEntry (..),
    DatabaseListResponse (..),
    DatabaseStatusAPI (..),
    DeleteClassFilter (..),
    DeleteSelectionRequest (..),
    DeleteSelectionResponse (..),
    DepLoadResult,
    DeriveRequest (..),
    DroppedFactors (..),
    ExchangeEditRequest (..),
    ExchangeEditResponse (..),
    ExplainCFResult (..),
    ExplainedFlowAPI (..),
    ExplainedMatchAPI (..),
    ExplainedStepAPI (..),
    ExportHeaders,
    ExportRequest (..),
    FlowListInfo (..),
    FlowsEditRequest (..),
    FlowsEditResponse (..),
    FlowsLike (..),
    FlowsLikeTargets (..),
    GapConsumerAPI (..),
    GapEntryAPI (..),
    GapReportAPI (..),
    GeographyAPI (..),
    LoadDatabaseResponse (..),
    MadeVariantAPI (..),
    ModelExceptionAPI (..),
    ModelParameterAPI (..),
    ModelSubstitutionAPI (..),
    ModelsRequest (..),
    ParametersEditRequest (..),
    ParametersEditResponse (..),
    ProcessChange (..),
    QualityCheckAPI (..),
    QualityOffenderAPI (..),
    QualityReportAPI (..),
    RecipesAPI (..),
    RecipesFromAPI (..),
    RecipesFromRequest (..),
    RecipesSheetAPI,
    RecipesSheetRequest (..),
    RecipesWriteRequest (..),
    RefDataListResponse (..),
    RefDataRowsResponse (..),
    RefDataStatusAPI (..),
    RelinkRequest (..),
    RelinkResponse (..),
    RestatedLineAPI (..),
    ScenarioAPI (..),
    ScenarioSaveRequest (..),
    SoftwareInfo (..),
    StreamedContent (..),
    SupplierElsewhere (..),
    SupplierInSeveral (..),
    SupplyMissingRequest (..),
    SynonymGroupsResponse (..),
    SystemModelAPI (..),
    TakenProcessAPI (..),
    UncountedAPI (..),
    UploadChunk (..),
    UploadResponse (..),
    UploadedFamily (..),
    VariantAPI (..),
    WholeWritten (..),
    toActivityEdits,
    toAuthoredActivities,
    toFlowEdits,
    toParameterEdits,
    toProcessChange,
 )
import App.Env (AppEnv (..), AppM, countedEach, httpOrigin, withScoringSlot)
import Config (DatabaseConfig (..), Dependencies (..), FlowListConfig (..), HostingConfig (..), MethodConfig (..), MethodOrigin (..), ReadOnly (..), RefDataConfig (..), RefDataSource (..), SoftwareConfig (..), hostingReadOnly, licenceOf, messageOr, readOnlyRefusalFor)
import qualified Config
import Control.Concurrent.STM (readTVarIO)
import Control.Monad.Reader (asks)
import Data.Aeson (Value)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import Data.Foldable (fold, toList)
import Data.Indexing (repeated)
import Data.Int (Int32)
import Data.JournalFile (Author (..), Origin, Source, channelCode, withoutAuthors)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Time (Day)
import Data.Time.Clock (getCurrentTime, utctDay)
import Data.Traversable (for)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Data.VisibleFiles (visibleEntries, visibleFiles)
import Database.Allocation (AllocatedActivity, AllocationRefusal, asAllocated)
import Database.Arrival (replacements)
import Database.Author (RestatedLine (..))
import qualified Database.Child as Child
import Database.Crate (Changes (..), CrateInput (..), DownloadName (..), Flat (..), Opened (..), Package (..), Packaging (..), Payload (..), RenamedFlows (..), Replay (..), Required (..), Shape (..), Shipped (..), Work, exportName, openPackage, packageExport, packageWork, packagingAsked, payloadOf, requiredReleases, saveCarried, savePayload, saveWork, workName)
import Database.CrossLinking (IndexedDatabase (..), ModelLinks (..))
import Database.Cutoffs (ChainRefusal, CheckedSolution, chainRefusalSentence)
import Database.Edit (
    DeleteOutcome (..),
    DeleteRequest (..),
    DeleteRun (..),
    EditReport (..),
    FlowsReport (..),
    ImportRefusal (..),
    Imported (..),
    Intake (..),
    MissingRequest (..),
    MutationOutcome (..),
    Naming (..),
    NewDatabase (..),
    ParametersReport (..),
    ProcessesOf (..),
    RecipesSent (..),
    SeveralWritten (..),
    SpareChoice (..),
    WriteRefusal (..),
    WriteReport (..),
    WriteVerb (..),
    copyDatabase,
    createDatabase,
    createDatabaseHolding,
    databaseHistory,
    databaseProvenance,
    databaseRecipes,
    deleteActivitiesInDB,
    derivationOf,
    deriveDatabase,
    editActivities,
    editDatabaseParameters,
    editExchanges,
    editFlows,
    importRefusalText,
    importWork,
    recipesFrom,
    recipesSheet,
    refusalMessage,
    setProducts,
    supplyMissing,
    writeActivities,
    writeRecipes,
 )
import Database.Export (AggregatedDatasets (..), Beyond (..), Exported (..), ExportedAs (..), bytesOf, extentOf, parseMethodExportFormat, serializeDatabase, serializeMethodCollection)
import Database.ExportSupplier (dependenciesOf)
import Database.FlowRenaming (RenamingTables (..), renameContext, renamingFile, renamingReportCSV)
import Database.FlowTarget (FlowTarget (..), flowTargetFromDatabase, flowTargetFromMaster, flowTargetFromPackage, flowTargetFromSimaPro, flowTargetsFromCollection, inAskingOrder, readPackageFactors)
import Database.History (Carried, HistoryLine (..), Journal (..), Provenance (..), changesReport, unsignedBy)
import Database.Journal (Stated, noteText, statedFrom)
import qualified Database.Loader as Loader
import Database.Manager (
    CollectionName (..),
    DatabaseLoadStatus (..),
    DatabaseManager (..),
    DatabaseSetupInfo (..),
    DatabaseStatus (..),
    DependencyEdit (..),
    LoadedDatabase (..),
    MethodCollectionStatus (..),
    PackageMethods (..),
    RefDataStatus (..),
    RelativeDataPath (..),
    RelinkResult (..),
    SettingRefusal (..),
    SetupError (..),
    acceptSubstitution,
    addCompartmentMappings,
    addDatabase,
    addDependencyToStaged,
    addFlowSynonyms,
    addMethodCollection,
    addUnitDefs,
    buildMethodTablesFor,
    carryingOriginal,
    compartmentMappingsUploadsDir,
    databaseCoverageReport,
    databaseGapReport,
    databaseLicence,
    databaseModification,
    databaseQualityReport,
    databaseStatus,
    finalizeDatabase,
    flowListNamed,
    flowSynonymsUploadsDir,
    gapIndexOf,
    getBuiltinSynonymDB,
    getDatabase,
    getDatabaseSetupInfo,
    getFlowSynonymGroups,
    getGapIndex,
    getMergedCompartmentMap,
    getMergedEnergyDensities,
    getMergedFlowMetadata,
    getMergedUnitConfig,
    getMethodCollection,
    listCompartmentMappings,
    listDatabases,
    listFlowSynonyms,
    listMethodCollections,
    listUnitDefs,
    loadCompartmentMappings,
    loadDatabase,
    loadFlowSynonyms,
    loadMethodCollection,
    loadOlcaPackageMethod,
    loadUnitDefs,
    madeFrom,
    mapMethodSetToTablesCached,
    mapMethodToTablesCached,
    mkDepSolverLookup,
    offeredOriginal,
    offersItsFiles,
    packagingRefusal,
    readDocumentFile,
    readPackageMethods,
    readRefDataSource,
    relinkDatabase,
    relinkDatabaseWithMapping,
    removeCompartmentMappings,
    removeDatabase,
    removeDependencyFromStaged,
    removeFlowSynonyms,
    removeMethodCollection,
    removeUnitDefs,
    setDataPath,
    setUploadDescription,
    setUploadDisplayName,
    setUploadLicence,
    setUploadRelease,
    setupErrorMessage,
    sharingRefusal,
    systemModelOf,
    unitDefsUploadsDir,
    unloadCompartmentMappings,
    unloadDatabase,
    unloadFlowSynonyms,
    unloadUnitDefs,
    withBlocksDivided,
    withExtracted,
    withSettings,
    workPackage,
 )
import qualified Database.Quality as Quality
import Database.Recipe (Blocking (..), Uncounted (..), notCountedText)
import Database.RecipeFile (DatabaseName (..), FileName (..), FlowKey (..), LineName (..), RecipeName (..), RowKey (..), SupplierKey (..), Variant (..))
import Database.RecipeFrom (Proposal (..))
import Database.RecipeWrite (Changed (chAfter, chBefore, chDatabase, chKey), RecipesAsked (..), RecipesReport (..))
import Database.RelinkMapping (readSupplierMapping)
import Database.Requirements (ReleaseSubstitution)
import Database.Scenarios (ScenarioName (..), dropScenario, listScenarios, saveScenario, savedForExport)
import Database.SystemModel (ModelOnParent (..), NamedSubstitution (..))
import Database.Upload (
    DatabaseFormat (..),
    UploadContent (..),
    UploadData (..),
    UploadResult (..),
    WritableFormat,
    detectMethodFormat,
    detectedFormatLabel,
    findMethodDirectory,
    formatDisplayText,
    handleUpload,
    isOlcaMethodPackage,
    parseWritableFormat,
    slugify,
    writableKeyword,
    writtenAs,
 )
import qualified Database.UploadedDatabase as UploadedDB
import EcoSpold.Common (acrossCapabilities)
import EcoSpold.Parser2 (MasterFlow, parseElementaryExchanges)
import qualified ILCD.Writer as ILCD
import qualified Impact
import Matrix (accumulateDepDemandsWith, activityNormalizationFactor)
import Matrix.Biosphere (biosphereEntries)
import Matrix.Triples (SparseTriple (..), entriesOfColumn)
import Method.Catalog (CatalogEntry (..), FetchFailure (..), fetchEntry, methodCatalog)
import qualified Method.Coverage as Coverage
import Method.Edit (MethodEditRefusal (..), MethodPackage (..), PackageCollection (..), refusalText, splitMethodPackage)
import qualified Method.Explain as Explain
import Method.Mapping (BuildProvenance (..), CF (..), CFUnit (..), LongTermMode (..), MethodTables, provenanceStrategyText, rowFactorsOf, strategyToText)
import Method.ParserFactorTable (Dropped (..), FactorTable, FlowIdentity (..), checkMasterFlows, contradictedFlows, familyCollections, isFactorTable, missingFlows, readFactorTable, statedFlows, tableRelease)
import Method.Types (Method (..), MethodCF (..), MethodCollection (mcMethods))
import Method.WriterCSV (serializeColumnarMethodCSV)
import OlcaSchema.Package (isOlcaPackage, readPackage)
import Parametric (Setting, recorded)
import Service (Exclusions (..))
import qualified Service
import Service.RecipeLines (sheetToAPI)
import qualified SharedSolver
import SimaPro.Substances (parseSimaProSubstances, shippedSimaProSpelling)
import SubstanceRegistry (statedCas)
import Types (
    Activity (activityName),
    AddedAt,
    BiosphereFlow (..),
    BlockerReason (..),
    ClassificationFilters (..),
    ClassificationMode (..),
    Database (..),
    DisplayName,
    FileReading (..),
    GeographyPolicy (..),
    Licence (..),
    ModedFilter (..),
    ModelException (..),
    ModelParameter (..),
    ModelSubstitution (..),
    Modification (..),
    Permission (..),
    ProcessId,
    ProcessRef (..),
    Reading (..),
    Release (..),
    Requirement (..),
    SystemModel (..),
    UUID,
    addedNow,
    addedText,
    allocationKeyText,
    bfCompartmentName,
    bfCompartmentSub,
    getActivity,
    getUnitNameForBioFlow,
    isModified,
    licenceRefusal,
    nonBlankText,
    processRefText,
    ratioValue,
    readClassificationMode,
    reasonText,
    spdxId,
    splitByMode,
 )
import UnitConversion (UnitConfig)
import Usage (ProcessKey (..), UsageKind (..))
import Xlsx (Workbook, openWorkbook)
import Zip (zipStreamed)

-- | List all databases
getDatabases :: AppM DatabaseListResponse
getDatabases = do
    dbManager <- asks aeDbManager
    dbStatuses <- liftIO $ listDatabases dbManager
    let statusList = map convertDbStatus dbStatuses
    return $ DatabaseListResponse statusList

-- | Load a database on demand
loadDatabaseHandler :: Text -> AppM LoadDatabaseResponse
loadDatabaseHandler dbName = do
    guardMutation
    dbManager <- asks aeDbManager
    hostingConfig <- asks aeHostingConfig
    liftIO (loadQuotaRefusal dbManager hostingConfig dbName) >>= mapM_ (failWith err403)
    (loadedDb, depResults) <- ioEither400 (loadDatabase dbManager dbName)
    status <- liftIO (loadedStatus dbManager loadedDb)
    pure (LoadSucceeded status depResults Nothing)

-- | Unload a database from memory
unloadDatabaseHandler :: Text -> AppM ActivateResponse
unloadDatabaseHandler dbName = do
    dbManager <- asks aeDbManager
    simpleAction (unloadDatabase dbManager dbName) ("Unloaded database: " <> dbName)

{- | Re-run cross-DB linking for a loaded database. An empty @{}@ body
re-resolves links within the existing dependency pin (plain relink), letting
the user recover from loads that happened in a suboptimal order without
reloading. A body carrying both @depDb@ and @mappingCsv@ switches to mapping
mode: relink against that one dependency using an inline supplier-alias CSV
(source and target by name or identity, with optional locations and a unit
conversion, see "Database.RelinkMapping"),
so inputs named after one background database resolve against a
differently-named dependency. A loaded-but-undeclared dependency is
auto-pinned in-memory rather than rejected. Supplying exactly one of the two
is a client error. Parse/validation failures surface as 4xx rather than a
silent no-op; the only 404 from this path is an unloaded database or
dependency.
-}
relinkDatabaseHandler :: Text -> RelinkRequest -> AppM RelinkResponse
relinkDatabaseHandler dbName req = do
    guardMutation
    dbManager <- asks aeDbManager
    case (rmrDepDb req, rmrMappingCsv req) of
        (Nothing, Nothing) ->
            runRelink (relinkDatabase dbManager dbName)
        (Just depDb, Just csv) -> do
            units <- liftIO (getMergedUnitConfig dbManager)
            case readSupplierMapping units csv of
                Left err -> throwError err400{errBody = BSL.fromStrict $ T.encodeUtf8 err}
                Right mapping -> runRelink (relinkDatabaseWithMapping dbManager dbName depDb mapping)
        (Just _, Nothing) -> incomplete
        (Nothing, Just _) -> incomplete
  where
    incomplete =
        throwError err400{errBody = "relink: depDb and mappingCsv must be supplied together"}
    runRelink :: IO (Either Text RelinkResult) -> AppM RelinkResponse
    runRelink act = do
        res <- liftIO act
        case res of
            Left err -> throwError err404{errBody = BSL.fromStrict $ T.encodeUtf8 err}
            Right result -> pure (relinkResponse result)

relinkResponse :: RelinkResult -> RelinkResponse
relinkResponse result =
    RelinkResponse
        { rrDbName = rresDbName result
        , rrUnresolvedBefore = rresUnresolvedBefore result
        , rrUnresolvedAfter = rresUnresolvedAfter result
        , rrCrossDBLinks = rresCrossDBLinks result
        , rrDependsOn = rresDepsLoaded result
        , rrKept = map supplierText (mlKept model)
        , rrElsewhere = [SupplierElsewhere (supplierText key) name | (key, DatabaseName name) <- M.toList (mlElsewhere model)]
        , rrSeveral = [SupplierInSeveral (supplierText key) [name | DatabaseName name <- toList names] | (key, names) <- M.toList (mlSeveral model)]
        , rrLost = map supplierText (mlLost model)
        }
  where
    model :: ModelLinks
    model = rresModel result

supplierText :: SupplierKey -> Text
supplierText (SupplierKey key) = key

-- | Every change made to a database, oldest first, with its reason.
databaseHistoryHandler :: Text -> AppM [DatabaseHistoryEntry]
databaseHistoryHandler dbName = do
    refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    liftIO (databaseHistory dbManager dbName) >>= \case
        Right carried -> pure (databaseHistoryToAPI carried)
        Left err -> do
            -- A database that is there with a journal the engine cannot read is the engine's failure, not the caller's.
            known <- M.member dbName <$> liftIO (readTVarIO (dmAvailableDbs dbManager))
            throwError (if known then err500 else err404){errBody = BSL.fromStrict (T.encodeUtf8 err)}

-- | Each line of a database's history, with the database it was made on: its parent's, or its own.
databaseHistoryToAPI :: Carried (Journal DatabaseConfig) -> [DatabaseHistoryEntry]
databaseHistoryToAPI carried =
    [ DatabaseHistoryEntry (hlAt line) (dcName (journalOf journal)) (authorHandle <$> hlBy line) (channelCode <$> hlVia line) (noteText <$> hlNote line) (hlSource line) (hlSummary line) (hlDetails line)
    | journal <- toList carried
    , line <- journalLines journal
    ]

{- | Supplier-gap report for a loaded or staged database: everything still
unsupplied after internal resolution and cross-DB linking. The natural
follow-up read after a relink: POST relink, then GET gap-report.
-}
gapReportHandler :: Text -> Maybe Int -> AppM GapReportAPI
gapReportHandler = reportHandler gapReportOn

-- | The supplier-gap report of a database, cut to the limit, in the shape REST and MCP both send.
gapReportOn :: DatabaseManager -> Text -> Maybe Int -> IO (Either Text GapReportAPI)
gapReportOn dbManager dbName mLimit = fmap (gapReportToAPI mLimit) <$> databaseGapReport dbManager dbName

{- | Project the domain gap report onto its wire shape, keeping at most
@limit@ gap entries (they are ranked by demanding edges, so a cap keeps the
biggest gaps). The header counts always cover the full report, so a truncated
list stays countable, never a silent cap.
-}
gapReportToAPI :: Maybe Int -> Loader.GapReport -> GapReportAPI
gapReportToAPI mLimit r =
    GapReportAPI
        { graDbName = Loader.grDbName r
        , graTotalInputs = Loader.grTotalInputs r
        , graInternalLinks = Loader.grInternalLinks r
        , graCrossDBLinks = Loader.grCrossDBLinks r
        , graUnresolvedEdges = Loader.grUnresolvedEdges r
        , graUnresolvedProducts = Loader.grUnresolvedProducts r
        , graCompleteness = Loader.grCompleteness r
        , graGaps = map entryToAPI (maybe id take mLimit (Loader.grGaps r))
        }
  where
    entryToAPI e =
        let first :| others = Loader.gapReasons (Loader.geReason e)
         in GapEntryAPI
                { gaeName = Loader.geFlowName e
                , gaeSupplierActivity = Loader.geSupplierActivity e
                , gaeLocation = Loader.geLocation e
                , gaeUnit = Loader.geUnit e
                , gaeReasons = first : others
                , gaeReason = brReason first
                , gaeDetail = brDetail first
                , gaeEdges = Loader.geEdges e
                , gaeConsumers = Loader.geConsumers e
                , gaeDemandSum = Loader.geDemandSum e
                , gaeTopConsumers = map consumerToAPI (Loader.geTopConsumers e)
                }
    consumerToAPI c =
        GapConsumerAPI
            { gcaProcessId = Loader.gcProcessId c
            , gcaActivityName = Loader.gcActivityName c
            , gcaProductName = Loader.gcProductName c
            , gcaLocation = Loader.gcLocation c
            , gcaEdges = Loader.gcEdges c
            }

{- | Dataset-soundness report for a loaded or staged database: the structural
defects a score can't reveal. The methodological counterpart of the
supplier-gap report: that one says what a database is missing, this one says
what is malformed in it.
-}
qualityReportHandler :: Text -> Maybe Int -> AppM QualityReportAPI
qualityReportHandler = reportHandler qualityReportOn

-- | The quality report of a database, cut to the limit, in the shape REST and MCP both send.
qualityReportOn :: DatabaseManager -> Text -> Maybe Int -> IO (Either Text QualityReportAPI)
qualityReportOn dbManager dbName mLimit = fmap (qualityReportToAPI mLimit) <$> databaseQualityReport dbManager dbName

-- | A report on a database the caller may read; a database that is not there is a 404.
reportHandler :: (DatabaseManager -> Text -> Maybe Int -> IO (Either Text a)) -> Text -> Maybe Int -> AppM a
reportHandler report dbName mLimit = do
    refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    liftIO (report dbManager dbName mLimit) >>= either (failWith err404) pure

{- | Project the domain quality report onto its wire shape, keeping at most
@limit@ findings per check (they are sorted worst-first, so a cap keeps the
worst ones). Each check's @offenderCount@ always covers its full list, so a
truncated list stays countable, never a silent cap.
-}
qualityReportToAPI :: Maybe Int -> Quality.QualityReport -> QualityReportAPI
qualityReportToAPI mLimit r =
    QualityReportAPI
        { qraDbName = Quality.qrDbName r
        , qraProcessCount = Quality.qrProcessCount r
        , qraReferenceProduct = checkToAPI mLimit (Quality.qrReferenceProduct r)
        , qraAllocationSums = checkToAPI mLimit (Quality.qrAllocationSums r)
        , qraDuplicateActivities = checkToAPI mLimit (Quality.qrDuplicateActivities r)
        , qraDuplicateProducts = checkToAPI mLimit (Quality.qrDuplicateProducts r)
        , qraSuspiciousAmounts = checkToAPI mLimit (Quality.qrSuspiciousAmounts r)
        , qraMissingMetadata = checkToAPI mLimit (Quality.qrMissingMetadata r)
        , qraUndeclaredGeography = checkToAPI mLimit (Quality.qrUndeclaredGeography r)
        , qraFormulaConsistency = checkToAPI mLimit (Quality.qrFormulaConsistency r)
        , qraTruncatedNameCollisions = checkToAPI mLimit (Quality.qrTruncatedNameCollisions r)
        , qraMissingPedigree = checkToAPI mLimit (Quality.qrMissingPedigree r)
        , qraUnconsumedProducts = checkToAPI mLimit (Quality.qrUnconsumedProducts r)
        , qraUnsuppliedInputs = checkToAPI mLimit (Quality.qrUnsuppliedInputs r)
        , qraObsoleteInputs = checkToAPI mLimit (Quality.qrObsoleteInputs r)
        , qraLandTransformationBalance = checkToAPI mLimit (Quality.qrLandTransformationBalance r)
        , qraOxygenDemandOrder = checkToAPI mLimit (Quality.qrOxygenDemandOrder r)
        , qraInvalidCas = checkToAPI mLimit (Quality.qrInvalidCas r)
        , qraResourcesWithoutSubcompartment = checkToAPI mLimit (Quality.qrResourcesWithoutSubcompartment r)
        , qraAllocationOutOfRange = checkToAPI mLimit (Quality.qrAllocationOutOfRange r)
        , qraUnallocated = checkToAPI mLimit (Quality.qrUnallocated r)
        , qraUnmeasurableAmounts = checkToAPI mLimit (Quality.qrUnmeasurableAmounts r)
        , qraWaterBalance = checkToAPI mLimit (Quality.qrWaterBalance r)
        }

{- | Same projection for the computed report: one wire cap, one offender
shape, shared with the structural report via 'checkToAPI'.
-}
computedQualityReportToAPI :: Maybe Int -> CQ.ComputedQualityReport -> ComputedQualityReportAPI
computedQualityReportToAPI mLimit r =
    ComputedQualityReportAPI
        { cqaDbName = CQ.cqDbName r
        , cqaCollection = CQ.cqCollection r
        , cqaProcessCount = CQ.cqProcessCount r
        , cqaScoreOutliers = checkToAPI mLimit (CQ.cqScoreOutliers r)
        , cqaZeroScores = checkToAPI mLimit (CQ.cqZeroScores r)
        , cqaNegativeScores = checkToAPI mLimit (CQ.cqNegativeScores r)
        , cqaUnsolvable = checkToAPI mLimit (CQ.cqUnsolvable r)
        }

-- | Project one domain check onto the wire, capping its list at @limit@.
checkToAPI :: Maybe Int -> Quality.QualityCheck -> QualityCheckAPI
checkToAPI mLimit c =
    QualityCheckAPI
        { qcaApplicable = Quality.qcApplicable c
        , qcaOffenderCount = length (Quality.qcOffenders c)
        , qcaOffenders = map offenderToAPI (maybe id take mLimit (Quality.qcOffenders c))
        }
  where
    offenderToAPI o =
        QualityOffenderAPI
            { qoaSeverity = Quality.qoSeverity o
            , qoaProcessId = Quality.qoProcessId o
            , qoaActivityName = Quality.qoActivityName o
            , qoaLocation = Quality.qoLocation o
            , qoaProductName = Quality.qoProductName o
            , qoaDetail = Quality.qoDetail o
            }

{- | Characterization-coverage report for a loaded database: the flows each
loaded method collection scores only through a name bridge. Loaded-only (the
coverage probe reads the built method tables), so a missing database or an
unloaded named collection is a 404.
-}
coverageReportHandler :: Text -> Maybe Text -> Maybe Int -> AppM CoverageReportAPI
coverageReportHandler dbName mCollection mLimit = do
    dbManager <- asks aeDbManager
    res <- liftIO $ databaseCoverageReport dbManager dbName mCollection
    case res of
        Left err -> throwError err404{errBody = BSL.fromStrict $ T.encodeUtf8 err}
        Right report -> return (coverageReportToAPI mLimit report)

{- | Project the domain coverage report onto its wire shape, keeping at most
@limit@ bridge groups per collection (sorted by rename target, so a cap is
stable). Each collection's @bridgeGroupCount@ always covers the full list, so a
truncated list stays countable, never a silent cap.
-}
coverageReportToAPI :: Maybe Int -> Coverage.CoverageReport -> CoverageReportAPI
coverageReportToAPI mLimit r =
    CoverageReportAPI
        { cvrDbName = Coverage.crDbName r
        , cvrCollections = map collectionToAPI (Coverage.crCollections r)
        }
  where
    collectionToAPI c =
        CollectionBridgesAPI
            { cvcCollection = Coverage.cbCollection c
            , cvcTotalFlows = Coverage.cbTotalFlows c
            , cvcCharacterizedFlows = Coverage.cbCharacterizedFlows c
            , cvcBridgeGroupCount = length (Coverage.cbGroups c)
            , cvcBridgeGroups = map groupToAPI (maybe id take mLimit (Coverage.cbGroups c))
            }
    groupToAPI g =
        BridgeGroupAPI
            { cvgCas = Coverage.bgCas g
            , cvgMethodName = Coverage.bgMethodName g
            , cvgBridgedFlows = map flowToAPI (Coverage.bgBridged g)
            }
    flowToAPI f =
        BridgedFlowAPI
            { cvfFlowName = Coverage.brfFlowName f
            , cvfStrategy = strategyToText (Coverage.brfStrategy f)
            }

{- | Copy a loaded database under a new name. The copy is an independent
in-memory database registered under the slug of @newName@, which the status
answered names; the source is untouched.
-}
copyDatabaseHandler :: Text -> Text -> AppM ActivateResponse
copyDatabaseHandler dbName newName = do
    guardMutation
    dbManager <- asks aeDbManager
    hostingConfig <- asks aeHostingConfig
    -- A copy produces another database of the user's own, already loaded, so
    -- it spends both budgets; without this, the quota is one rename away from
    -- meaningless.
    liftIO (copyQuotaRefusal dbManager hostingConfig) >>= mapM_ (failWith err403)
    -- The status names the copy as registered, which is the slug of the name asked.
    copied <- ioEither400 (copyDatabase dbManager dbName newName)
    status <- liftIO (loadedStatus dbManager copied)
    pure (ActivateResponse True ("Copied database: " <> dbName <> " -> " <> dcName (ldConfig copied)) (Just status))

{- | Make a parent of a database read from its files, or a child of a parent
divided by a system model, and register it under @newName@.

Answers with what a load answers with, not with what a copy answers with: it
is a load, of tens of seconds on a large source, and the page that asks for it
is the one that already waits on that answer and shows the progress lines
underneath it.

A request asking for both or neither is a 400, as is a system model that does
not read, does not fit the parent or divides nothing, like every other reason
a load produced no database.
-}
deriveDatabaseHandler :: Text -> Text -> DeriveRequest -> AppM LoadDatabaseResponse
deriveDatabaseHandler dbName newName request = do
    guardMutation
    derivation <- either badRequest pure (derivationOf (fromMaybe False (drParent request)) (drSystemModel request))
    dbManager <- asks aeDbManager
    hostingConfig <- asks aeHostingConfig
    -- A derived database is another database of the user's own, already
    -- loaded, so it spends both budgets exactly as a copy does.
    liftIO (copyQuotaRefusal dbManager hostingConfig) >>= mapM_ (failWith err403)
    (loadedDb, depResults) <- ioEither400 (deriveDatabase dbManager dbName newName derivation)
    status <- liftIO (loadedStatus dbManager loadedDb)
    pure (LoadSucceeded status depResults Nothing)
  where
    badRequest :: Text -> AppM a
    badRequest err = throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 err)}

{- | Create an empty database of one's own under @newName@, its suppliers taken
from the loaded databases @depends@ names, if any. It answers as a load does, and
spends both budgets as a copy does: what comes out is another loaded database
of the user's own.

Asked with @write@, it writes those first processes too and answers what
'createActivitiesHandler' would. A process refused leaves no database behind,
and the refusal has the status that route gives it.
-}
createDatabaseHandler :: Text -> CreateRequest -> AppM LoadDatabaseResponse
createDatabaseHandler newName request = do
    guardMutation
    dbManager <- asks aeDbManager
    hostingConfig <- asks aeHostingConfig
    liftIO (copyQuotaRefusal dbManager hostingConfig) >>= mapM_ (failWith err403)
    case crWrite request of
        Nothing -> ioEither400 (createDatabase dbManager newName (crDepends request)) >>= uncurry (answer dbManager Nothing)
        Just write -> do
            made <- writeHandler (toAuthoredActivities (awrActivities write)) (statedFrom (awrNote write) (awrSource write)) (\m -> createDatabaseHolding m newName (crDepends request)) id
            answer dbManager (Just (writeReportToAPI (ndFilled made))) (ndDatabase made) (ndDependencies made)
  where
    answer :: DatabaseManager -> Maybe ActivityWriteResponse -> LoadedDatabase -> [DepLoadResult] -> AppM LoadDatabaseResponse
    answer dbManager written loadedDb depResults = do
        status <- liftIO (loadedStatus dbManager loadedDb)
        pure (LoadSucceeded status depResults written)

-- | Every place the engine's table holds, in the order of the codes.
geographiesHandler :: AppM [GeographyAPI]
geographiesHandler = asks (map place . M.toList . dmGeographies . aeDbManager)
  where
    place :: (Text, (Text, [Text])) -> GeographyAPI
    place (code, (name, _)) = GeographyAPI{geoCode = code, geoName = name}

{- | A child's system model, each exception with the processes it takes from
the parent as loaded. A database read from its files has none: a 400 that says
so, like a parent not loaded.
-}
systemModelHandler :: Text -> AppM SystemModelAPI
systemModelHandler dbName = do
    dbManager <- asks aeDbManager
    onParent <- ioEither400 (systemModelOf dbManager dbName)
    pure
        SystemModelAPI
            { smaText = smText (mopModel onParent)
            , smaExceptions =
                [ ModelExceptionAPI
                    { meaKey = exKey ex
                    , meaReason = reasonText (exReason ex)
                    , meaProcesses = [TakenProcessAPI{tpaActivity = UUID.toText u, tpaName = name} | (u, name) <- processes]
                    }
                | (ex, processes) <- mopExceptions onParent
                ]
            , smaSubstitutions =
                [ ModelSubstitutionAPI
                    { msaCoproduct = processRefText (subCoproduct (nsRule ns))
                    , msaBlock = nsBlock ns
                    , msaCoproductName = nsCoproduct ns
                    , msaReplaces = processRefText (subReplaces (nsRule ns))
                    , msaReplacedProcess = nsReplaced ns
                    , msaReplacedProduct = nsReplacedProduct ns
                    , msaRatio = ratioValue (subRatio (nsRule ns))
                    , msaReason = reasonText (subReason (nsRule ns))
                    }
                | ns <- mopSubstitutions onParent
                ]
            , smaParameters =
                [ ModelParameterAPI
                    { mpaName = mpName mp
                    , mpaValue = mpValue mp
                    , mpaReason = reasonText (mpReason mp)
                    , mpaProcesses = [TakenProcessAPI{tpaActivity = processRefText (uncurry ProcessRef k), tpaName = name} | (k, name) <- processes]
                    }
                | (mp, processes) <- mopParameters onParent
                ]
            }

-- | Delete an uploaded database (move to trash)
deleteDatabaseHandler :: Text -> AppM ActivateResponse
deleteDatabaseHandler dbName = do
    dbManager <- asks aeDbManager
    simpleAction (removeDatabase dbManager dbName) ("Deleted database: " <> dbName)

{- | Delete the whole filtered set of activities from a loaded database, in
place. The filter selects the full matching set (pagination ignored), less what
the exclusions name; the keep/extra lists adjust the set individually. Rebuilds
matrices and unlinks surviving references; returns the count removed and the
count spared. A dry run answers the same counts and changes nothing.
-}
deleteActivitiesHandler :: Text -> DeleteSelectionRequest -> AppM DeleteSelectionResponse
deleteActivitiesHandler dbName req = do
    guardMutation
    dbManager <- asks aeDbManager
    origin <- httpOrigin
    ClassificationFilters{cfKept = classFilters, cfLeftOut = leftOut} <-
        either (failWith err400) pure (readFilters (dsqClassifications req))
    let
        -- A present-but-blank filter (e.g. JSON "name":"") is no filter at all.
        -- Collapse it to Nothing so name candidates fall back to "all activities"
        -- instead of a BM25/full-scan path that yields zero (index present) or all
        -- (index absent), an index-dependent ALL-vs-NONE divergence.
        nonBlank = mfilter (not . T.null . T.strip)
        run = if fromMaybe False (dsqDryRun req) then DryRun else RealRun
    result <-
        liftIO $
            deleteActivitiesInDB
                dbManager
                dbName
                origin
                DeleteRequest
                    { drName = nonBlank (dsqName req)
                    , drLocation = nonBlank (dsqLocation req)
                    , drProduct = nonBlank (dsqProduct req)
                    , drClassifications = classFilters
                    , drExactName = fromMaybe False (dsqExact req)
                    , drKeep = dsqKeep req
                    , drExtra = dsqExtra req
                    , drIds = dsqIds req
                    , drExcluded =
                        Exclusions
                            { exNames = fromMaybe [] (dsqExcludeName req)
                            , exLocations = fromMaybe [] (dsqExcludeLocation req)
                            , exClassifications = leftOut
                            }
                    , drSpare = if dsqSpare req then SpareSuppliers else CutSuppliers
                    , drRun = run
                    , drStated = statedFrom (dsqNote req) (dsqSource req)
                    }
    case result of
        -- A failed delete is a client error (bad filter, unknown DB, loaded
        -- dependents). Surface it as 4xx so a raw HTTP client can't read the
        -- 200 envelope as success.
        Left err -> throwError err400{errBody = BSL.fromStrict $ T.encodeUtf8 err}
        Right outcome ->
            return $
                DeleteSelectionResponse
                    { dsrSuccess = True
                    , dsrMessage = deleteSentence run dbName outcome
                    , dsrDeleted = doRemoved outcome
                    , dsrSpared = doSpared outcome
                    , dsrTransient = not (doPersisted outcome)
                    , dsrWarnings = doWarnings outcome
                    }
  where
    {- A mode word the engine does not know refuses the whole request: reading
    it as contains would turn an exclusion into the opposite. A blank exclusion
    is refused too, where a search drops it: dropped, it would widen the delete
    (no filter, one process kept and a blank name would delete all the others). -}
    readFilters :: [DeleteClassFilter] -> Either Text ClassificationFilters
    readFilters entries = do
        parsed <- traverse entry entries
        refuseBlank
            [ ("excludeName", fromMaybe [] (dsqExcludeName req))
            , ("excludeLocation", fromMaybe [] (dsqExcludeLocation req))
            , ("classifications", [mfValue f | f@ModedFilter{mfMode = Excluding _} <- parsed])
            ]
        pure (splitByMode parsed)

    refuseBlank :: [(Text, [Text])] -> Either Text ()
    refuseBlank fields = case [field | (field, values) <- fields, any (T.null . T.strip) values] of
        [] -> Right ()
        field : _ -> Left (field <> " has a blank entry. Remove it: a blank exclusion is refused rather than ignored, because ignoring it would widen the delete.")

    entry :: DeleteClassFilter -> Either Text ModedFilter
    entry f = do
        mode <- readClassificationMode (dcfMode f)
        pure ModedFilter{mfSystem = dcfSystem f, mfValue = dcfValue f, mfMode = mode}

-- | What a delete did, or in a dry run would do, in a sentence a person reads.
deleteSentence :: DeleteRun -> Text -> DeleteOutcome -> Text
deleteSentence run dbName outcome =
    (if run == DryRun then "Would delete " else "Deleted ") <> count (doRemoved outcome) <> " processes from " <> dbName <> spared
  where
    spared :: Text
    spared
        | doSpared outcome == 0 = ""
        | otherwise = (if run == DryRun then " and spare " else " and spared ") <> count (doSpared outcome) <> " that the remaining ones use"

    count :: Int -> Text
    count = T.pack . show

{- | Write new activities into a loaded database.

The domain decides what is allowed ('Database.Edit.writeActivities'); this
turns each refusal into the status a client can act on. A key that already
exists is a 409 (the author is re-describing a row the database holds and
wants the PUT) and a batch a caller can fix is a 400 carrying every complaint
at once, so a ten-line inventory is fixed in one round trip.
-}
createActivitiesHandler :: Text -> ActivityWriteRequest -> AppM ActivityWriteResponse
createActivitiesHandler dbName req = runWrite dbName (statedFrom (awrNote req) (awrSource req)) CreateActivities (awrActivities req)

{- | Rewrite one activity the database already holds, keeping its identity. A
@process_id@ the database does not hold is a 404.
-}
replaceActivityHandler :: Text -> Text -> Maybe Text -> Maybe Source -> ActivityInput -> AppM ActivityWriteResponse
replaceActivityHandler dbName processId note source body =
    runWrite dbName (statedFrom note source) (ReplaceActivity processId) [body]

runWrite :: Text -> Stated -> WriteVerb -> [ActivityInput] -> AppM ActivityWriteResponse
runWrite dbName stated verb inputs =
    writeHandler (toAuthoredActivities inputs) stated (\m o s -> writeActivities m dbName o s verb) writeReportToAPI

writeReportToAPI :: WriteReport -> ActivityWriteResponse
writeReportToAPI report =
    ActivityWriteResponse
        { awpWritten = wrWritten report
        , awpWholeProcesses = [WholeWritten{wwrProcessId = swProcess whole, wwrProducts = swProducts whole} | whole <- wrWholes report]
        , awpTransient = not (wrPersisted report)
        , awpWarnings = wrWarnings report
        }

{- | A write asked over HTTP: refused on a read-only engine, refused with every
complaint when the request does not read, else applied by its author as one
change and answered in its wire shape.
-}
writeHandler :: Either [Text] e -> Stated -> (DatabaseManager -> Origin -> Stated -> e -> IO (Either WriteRefusal r)) -> (r -> a) -> AppM a
writeHandler parsed stated apply toAPI = do
    guardMutation
    dbManager <- asks aeDbManager
    origin <- httpOrigin
    edits <- either (writeErr err400 . T.intercalate "\n") pure parsed
    outcome <- liftIO (apply dbManager origin stated edits)
    either refuseWrite (pure . toAPI) outcome

{- | Change the inventory of one activity the database already holds, or give
it other products.

The operation a PUT cannot do: the activity keeps its identity and everything
a description would not carry, and only the lines the edit names change. An
activity the database does not hold is a 404; a selector that reaches nothing
is a 400, listing every complaint at once.
-}
editExchangesHandler :: Text -> Text -> ExchangeEditRequest -> AppM ExchangeEditResponse
editExchangesHandler dbName processId req =
    writeHandler (toProcessChange req) (statedFrom (eerNote req) (eerSource req)) change editReportToAPI
  where
    change :: DatabaseManager -> Origin -> Stated -> ProcessChange -> IO (Either WriteRefusal EditReport)
    change manager origin stated = \case
        GivenProducts products -> setProducts manager dbName origin stated processId products
        ChangedLines edits -> editExchanges manager dbName origin stated processId edits

{- | Change the inventories of several activities as one change. Refused whole
when one edit is, with the codes 'editExchangesHandler' answers.
-}
editActivitiesHandler :: Text -> ActivitiesEditRequest -> AppM ActivitiesEditResponse
editActivitiesHandler dbName req =
    writeHandler (toActivityEdits req) (statedFrom (aqNote req) (aqSource req)) (`editActivities` dbName) activitiesReportToAPI

{- | Give a missing product a supplier wherever the database asks for it, as
one change of the activities holding those lines. Refused with the codes
'editExchangesHandler' answers.
-}
supplyMissingHandler :: Text -> SupplyMissingRequest -> AppM ActivitiesEditResponse
supplyMissingHandler dbName req =
    writeHandler
        (Right (MissingRequest (smrProduct req) (smrSupplierActivity req) (smrProvider req)))
        (statedFrom (smrNote req) (smrSource req))
        (`supplyMissing` dbName)
        activitiesReportToAPI

-- | What an edit of several activities answers, on every surface that offers one.
activitiesReportToAPI :: (NonEmpty EditReport, MutationOutcome) -> ActivitiesEditResponse
activitiesReportToAPI (reports, done) =
    ActivitiesEditResponse
        { aesEdited = map editReportToAPI (NE.toList reports)
        , aesTransient = not (moPersisted done)
        , aesWarnings = moWarnings done
        }

{- | What an edit answers, on every surface that offers one, so an assistant
and a person reading the API reference are told the same thing.
-}
editReportToAPI :: EditReport -> ExchangeEditResponse
editReportToAPI report =
    ExchangeEditResponse
        { eepRemoved = erRemoved report
        , eepAmountsSet = erAmountsSet report
        , eepAdded = erAdded report
        , eepTextsSet = erTextsSet report
        , eepFormulasSet = erFormulasSet report
        , eepPricesSet = erPricesSet report
        , eepDryMassesSet = erDryMassesSet report
        , eepWetMassesSet = erWetMassesSet report
        , eepSuppliersSet = erSuppliersSet report
        , eepCommentsSet = erCommentsSet report
        , eepParametersSet = erParametersSet report
        , eepParametersRemoved = erParametersRemoved report
        , eepRestated = [RestatedLineAPI{rsPosition = rlPosition line, rsFrom = rlFrom line, rsTo = rlTo line} | line <- erRestated report]
        , eepProducts = erProducts report
        , eepTransient = not (erPersisted report)
        , eepWarnings = erWarnings report
        }

-- | Set or remove a database's parameters, and restate the processes that read them.
editDatabaseParametersHandler :: Text -> ParametersEditRequest -> AppM ParametersEditResponse
editDatabaseParametersHandler dbName req =
    writeHandler (toParameterEdits req) (statedFrom (pqNote req) (pqSource req)) (`editDatabaseParameters` dbName) parametersReportToAPI

parametersReportToAPI :: ParametersReport -> ParametersEditResponse
parametersReportToAPI report =
    ParametersEditResponse
        { prsParametersSet = prSet report
        , prsParametersRemoved = prRemoved report
        , prsRestatedProcesses = prRestated report
        , prsTransient = not (prPersisted report)
        , prsWarnings = prWarnings report
        }

-- | Give flows of a database a CAS number, or file them at a subcompartment.
editFlowsHandler :: Text -> FlowsEditRequest -> AppM FlowsEditResponse
editFlowsHandler dbName req =
    writeHandler (toFlowEdits req) (statedFrom (fqNote req) (fqSource req)) (`editFlows` dbName) flowsReportToAPI

flowsReportToAPI :: FlowsReport -> FlowsEditResponse
flowsReportToAPI report =
    FlowsEditResponse
        { fosCasSet = map UUID.toText (frCasSet report)
        , fosCasUnchanged = map UUID.toText (frCasUnchanged report)
        , fosSubcompartmentSet = map UUID.toText (frSubcompartmentSet report)
        , fosSubcompartmentUnchanged = map UUID.toText (frSubcompartmentUnchanged report)
        , fosModelMoved = frModelMoved report
        , fosTransient = not (frPersisted report)
        , fosWarnings = frWarnings report
        }

-- | The process model of a database, and what a write of the same files would do now.
readRecipesHandler :: Text -> AppM RecipesAPI
readRecipesHandler dbName = do
    refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    either refuseWrite (pure . recipesToAPI) =<< liftIO (databaseRecipes dbManager dbName)

-- | A process model line by line, as the files sent would make it. Nothing is written.
sheetOfRecipesHandler :: Text -> RecipesSheetRequest -> AppM RecipesSheetAPI
sheetOfRecipesHandler dbName req = do
    refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    either refuseWrite pure =<< liftIO (askedSheet dbManager dbName req)

askedSheet :: DatabaseManager -> Text -> RecipesSheetRequest -> IO (Either WriteRefusal RecipesSheetAPI)
askedSheet manager dbName req =
    (>>= either (Left . Malformed . NE.toList) Right . sheetToAPI (rsqRecipe req))
        <$> recipesSheet manager dbName RecipesAsked{raFiles = M.mapKeysMonotonic FileName (rsqFiles req), raTakeOver = fold (rsqTakeOver req), raKeep = fold (rsqKeep req)}

{- | The files of the variants that make processes already written. They hold the
amounts of these, and what the model of the database holds: both must be granted.
-}
recipesFromHandler :: Text -> RecipesFromRequest -> AppM RecipesFromAPI
recipesFromHandler dbName req =
    countedEach Reading (fromMaybe dbName (rfqOtherDatabase req)) (const (map ProcessKey (NE.toList (rfqProcessIds req)))) $ do
        mapM_ (refuseUnlessGranted ReadInventory) (dbName : maybeToList (rfqOtherDatabase req))
        dbManager <- asks aeDbManager
        either refuseWrite pure =<< liftIO (askedFrom dbManager dbName req)

askedFrom :: DatabaseManager -> Text -> RecipesFromRequest -> IO (Either WriteRefusal RecipesFromAPI)
askedFrom manager dbName req = fmap told <$> recipesFrom manager dbName ProcessesOf{poProcesses = rfqProcessIds req, poElsewhere = rfqOtherDatabase req}
  where
    told :: Proposal -> RecipesFromAPI
    told proposal =
        RecipesFromAPI
            { rfrFiles = M.mapKeysMonotonic (\(FileName name) -> name) (prFiles proposal)
            , rfrTakeOver = map processRefText (prTakeOver proposal)
            , rfrUnstated = M.mapKeysMonotonic processRefText (prLost proposal)
            }

{- | Write files of a process model. The answer gives every file back, whose
tables hold the amounts, so it is refused where the reading is.
-}
writeRecipesHandler :: Text -> RecipesWriteRequest -> AppM RecipesAPI
writeRecipesHandler dbName req = do
    guardMutation
    refuseUnlessGranted ReadInventory dbName
    writeHandler (Right (rwqFiles req)) (statedFrom (rwqNote req) (rwqSource req)) (\manager origin stated files -> writeRecipes manager dbName origin RecipesSent{stStated = stated, stAsked = RecipesAsked{raFiles = M.mapKeysMonotonic FileName files, raTakeOver = fold (rwqTakeOver req), raKeep = fold (rwqKeep req)}}) recipesToAPI

recipesToAPI :: RecipesReport -> RecipesAPI
recipesToAPI told =
    RecipesAPI
        { rcaFiles = M.mapKeysMonotonic (\(FileName name) -> name) (rtFiles told)
        , rcaMade = map processOf (M.toAscList (rtMade told))
        , rcaRemoved = map processOf (M.toAscList (rtRemoved told))
        , rcaTakenOver = map processOf (M.toAscList (rtTaken told))
        , rcaKept = map processOf (M.toAscList (rtKept told))
        , rcaReady = map variantOf (rtReady told)
        , rcaBlocked = [BlockedAPI (blockingText reason) (map variantOf (NE.toList variants)) | (reason, variants) <- M.toAscList (rtBlocked told)]
        , rcaUncounted = map uncountedOf (rtUncounted told)
        , rcaLost = map supplierText (rtLost told)
        , rcaElsewhere = [SupplierElsewhere (supplierText key) name | (key, DatabaseName name) <- M.toAscList (rtElsewhere told)]
        , rcaSeveral = [SupplierInSeveral (supplierText key) [name | DatabaseName name <- NE.toList names] | (key, names) <- M.toAscList (rtSeveral told)]
        , rcaChanged = map changedOf (rtChanged told)
        , rcaWarnings = rtWarnings told
        }
  where
    variantOf :: Variant -> VariantAPI
    variantOf (Variant (RecipeName recipe) (RowKey key)) = VariantAPI recipe key

    processOf :: (Variant, ProcessRef) -> MadeVariantAPI
    processOf (Variant (RecipeName recipe) (RowKey key), ref) = MadeVariantAPI recipe key (processRefText ref)

    uncountedOf :: Uncounted -> UncountedAPI
    uncountedOf one =
        let Variant (RecipeName recipe) (RowKey key) = ucVariant one
            LineName line = ucLine one
         in UncountedAPI{ucaRecipe = recipe, ucaVariant = key, ucaLine = line, ucaReason = notCountedText (ucWhy one), ucaAmount = ucAmount one, ucaUnit = ucUnit one}

    changedOf :: Changed -> ChangedRowAPI
    changedOf row =
        ChangedRowAPI
            { craSupplier = either (Just . supplierText) (const Nothing) (chKey row)
            , craFlow = either (const Nothing) (\(FlowKey key) -> Just key) (chKey row)
            , craBefore = chBefore row
            , craAfter = chAfter row
            , craDatabase = (\(DatabaseName name) -> name) <$> chDatabase row
            }

-- | The scenarios saved on a database.
listScenariosHandler :: Text -> AppM [ScenarioAPI]
listScenariosHandler dbName = do
    dbManager <- asks aeDbManager
    either refuseWrite pure =<< liftIO (listScenarios dbManager dbName)

-- | Save a scenario under a name, replacing what it held, and answer the scenarios saved.
saveScenarioHandler :: Text -> Text -> ScenarioSaveRequest -> AppM [ScenarioAPI]
saveScenarioHandler dbName name req = do
    guardMutation
    dbManager <- asks aeDbManager
    origin <- httpOrigin
    either refuseWrite pure =<< liftIO (saveScenario dbManager dbName origin (ScenarioName name) (ssrParameters req))
    listScenariosHandler dbName

-- | Drop a saved scenario, and answer the scenarios left.
dropScenarioHandler :: Text -> Text -> AppM [ScenarioAPI]
dropScenarioHandler dbName name = do
    guardMutation
    dbManager <- asks aeDbManager
    origin <- httpOrigin
    either refuseWrite pure =<< liftIO (dropScenario dbManager dbName origin (ScenarioName name))
    listScenariosHandler dbName

-- | A refused write, answered with its status and its message.
refuseWrite :: WriteRefusal -> AppM a
refuseWrite refusal = writeErr (statusFor refusal) (refusalMessage refusal)

-- | One status per refusal, so a client never has to read the message to branch.
statusFor :: WriteRefusal -> ServerError
statusFor = \case
    NotLoaded _ -> err404
    NotWritable _ -> err400
    Malformed _ -> err400
    AlreadyPresent _ -> err409
    NotPresent _ -> err404
    WriteFailed _ -> err400

writeErr :: ServerError -> Text -> AppM a
writeErr status message = throwError status{errBody = BSL.fromStrict (T.encodeUtf8 message)}

{- | Export a loaded database as a raw octet-stream body, streamed as it is
written: the same shape the upload endpoint reads, and the only response cheap
enough for a multi-hundred-MB archive. By default the body is a zip holding the
export beside its metadata: its RO-Crate description, every note in
@EXPORT-REPORT.json@ and a page to read first. With @metadata@ @false@ it is the
export alone (EcoSpold 2, ILCD and openLCA trees zipped), refused for a database
whose data modify an original's, whose changes report travels in the package;
one written from an empty database modifies no one's data. The notes also ride the
@X-Volca-Export-Report@ header: from a package each note's sentence and count,
its items left to @EXPORT-REPORT.json@; from the file alone,
the first ten items of each note too. @software@, one the engine
lists, names the download (@Content-Disposition@) and the page; it renames no
flow. With @flowsLike@, its elementary flows are written under the names of the
targets, asked in order, and the report on every flow ('renamingFile') goes with
the export: in the package, or else in a zip holding the two. Failures surface
as HTTP errors: 400 for an unknown format or software, a format the
software does not read, declarations asked of another format than ILCD,
data the target format cannot represent,
or a configured flow list whose file cannot be read, 403 for a database whose
licence, or that of data it holds, keeps it from being shared, and for a target
database whose licence keeps its inventory, 404 for a database, a flow list or
a method collection the engine does not hold, never a 200 with a failure flag.
-}
exportDatabaseHandler :: Text -> DatabaseExportRequest -> AppM (Headers DatabaseExportHeaders StreamedContent)
exportDatabaseHandler dbName req = do
    refuseUnlessShared dbName
    dbManager <- asks aeDbManager
    written <- either (failWith err400) pure (parseWritableFormat (derFormat req))
    let fmt = writtenAs written
    software <- either (failWith err400) pure (traverse (softwareFor (dmSoftware dbManager) written) (derSoftware req))
    -- One day for the package's date, the export's own and the download's name.
    today <- liftIO (utctDay <$> getCurrentTime)
    mLoaded <- liftIO (getDatabase dbManager dbName)
    ld <- maybe (failWith err404 ("Database not loaded: " <> dbName)) pure mLoaded
    configs <- liftIO (readTVarIO (dmAvailableDbs dbManager))
    modification <- liftIO (databaseModification configs (ldConfig ld))
    crate <- case packagingAsked (derMetadata req) of
        Plain
            | Just original <- modificationOriginal modification -> failWith err400 ("This database modifies the data of " <> maybe original dcDisplayName (M.lookup original configs) <> ": export it with its metadata, which carry its changes report, rather than with \"metadata\": false.")
            | otherwise -> pure Nothing
        RoCrate -> do
            history <- either (failWith err400) pure =<< liftIO (changesMade dbManager ld modification)
            input <- liftIO (crateInput dbManager ld today history)
            made <- either (failWith err400) pure =<< liftIO (madeFrom dbManager ld)
            pure (Just (input, made))
    units <- liftIO (getMergedUnitConfig dbManager)
    -- Named in the report by its kind too: a flow list, a database and a method collection may share a name.
    targets <- traverse (fmap inAskingOrder . traverse (\like -> fmap (kindNamed like) <$> flowTargetOf dbManager configs units like) . unFlowsLikeTargets) (derFlowsLike req)
    tables <- liftIO (RenamingTables units <$> getMergedEnergyDensities dbManager <*> getMergedCompartmentMap dbManager <*> getBuiltinSynonymDB dbManager)
    (aggregated, aggregateNotes) <- case derAggregates req of
        Nothing -> pure (Nothing, [])
        Just asked
            | fmt /= ILCDProcess -> failWith err400 "Aggregated datasets are written by the ILCD export only."
            | otherwise -> (\a -> (Just (AggregatedDatasets (agnMade a) (agnScenario a) (agnUnitScores a)), agnNotes a)) <$> aggregatesFor dbManager dbName ld asked
    let beyond = Beyond (fmap (renameContext tables) <$> targets) aggregated
    scenarios <- liftIO (listScenarios dbManager dbName)
    let (saved, problems) = either (const (M.empty, [])) (savedForExport (ldDatabase ld)) scenarios
    indexed <- liftIO (readTVarIO (dmIndexedDbs dbManager))
    Exported bytes warnings report <- either (failWith err400) pure (serializeDatabase tables today fmt saved (dependenciesOf indexed (ldDatabase ld)) (ExportedAs dbName (dcRelease (ldConfig ld)) (licenceOf configs (ldConfig ld)) beyond (derDeclarations req) (maybe M.empty idbOpenLcaProducts (M.lookup dbName indexed))) (ldDatabase ld))
    let renamed = RenamedFlows <$> fmap (T.intercalate ", then " . map likeSentence . NE.toList . unFlowsLikeTargets) (derFlowsLike req) <*> fmap (T.decodeUtf8 . BSL.toStrict . renamingReportCSV) report
        (shape, body) = case (crate, renamed) of
            (Just (input, made), _) -> (Zipped, packageExport dbName input (Flat fmt made renamed notes (swName <$> software)) (extentOf bytes) (bytesOf bytes))
            (Nothing, Just flows) -> (Zipped, zipStreamed today (extentOf bytes) (yieldMany [(payloadFile (payloadOf dbName fmt), ZipDataSource (sourceLazy (bytesOf bytes))), (renamingFile, ZipDataByteString (BSL.fromStrict (T.encodeUtf8 (rfReport flows))))]))
            (Nothing, Nothing) -> (FileAlone, sourceLazy (bytesOf bytes))
        notes = map changed (foldMap (foldMap ftLeftOut) targets) <> aggregateNotes <> warnings <> either unread (scenariosLeftOut fmt problems) scenarios
        named = exportName (DownloadName dbName today written software shape)
    pure (addHeader ("attachment; filename=\"" <> T.pack named <> "\"") (exportHeaders (maybe FirstTen (const InTheReport) crate) notes (StreamedContent body)))
  where
    likeSentence :: FlowsLike -> Text
    likeSentence = ("the " <>) . likeLabel

    kindNamed :: FlowsLike -> FlowTarget -> FlowTarget
    kindNamed like t = t{ftName = likeKind like <> " " <> ftName t}

    -- 400 for a software the engine does not list, or one that does not read the format asked.
    softwareFor :: [SoftwareConfig] -> WritableFormat -> Text -> Either Text SoftwareConfig
    softwareFor [] _ name = Left ("The engine lists no software: an export cannot be for " <> name <> ".")
    softwareFor listed format name = case find ((== name) . swName) listed of
        Nothing -> Left ("The engine lists no software named " <> name <> ": it lists " <> T.intercalate ", " (map swName listed) <> ".")
        Just sw
            | format `elem` swFormats sw -> Right sw
            | otherwise -> Left (name <> " does not read " <> writableKeyword format <> ": it reads " <> T.intercalate ", " (map writableKeyword (NE.toList (swFormats sw))) <> ".")

    likeLabel :: FlowsLike -> Text
    likeLabel like = likeKind like <> " " <> likeName like

    likeKind :: FlowsLike -> Text
    likeKind = \case
        LikeFlowList _ -> "flow list"
        LikeDatabase _ -> "database"
        LikeMethodCollection _ -> "method collection"

    likeName :: FlowsLike -> Text
    likeName = \case
        LikeFlowList name -> name
        LikeDatabase name -> name
        LikeMethodCollection name -> name

    unread :: WriteRefusal -> [ExportNote]
    unread refusal = [changed $ "the saved scenarios could not be read (" <> refusalMessage refusal <> "): any there are not in the export"]

    -- An openLCA package keeps the scenarios on its product systems, and says itself which it could not; no other format keeps one.
    scenariosLeftOut :: DatabaseFormat -> [Text] -> [ScenarioAPI] -> [ExportNote]
    scenariosLeftOut fmt problems scenarios = case fmt of
        OpenLcaPackage -> [itemized Changed (T.pack (show (length problems)) <> " saved scenarios have a problem and are not in the export:") problems | not (null problems)]
        SimaProCSV -> notKept
        EcoSpold1 -> notKept
        EcoSpold2 -> notKept
        ILCDProcess -> notKept
        OpenLcaImpactCategory -> notKept
        BrightwayExcel -> notKept
        ColumnarCSV -> notKept
        UnknownFormat -> notKept
      where
        notKept :: [ExportNote]
        notKept =
            [ changed (T.pack (show n) <> " " <> kind <> " are not in the export")
            | (kind, n) <- [("scenarios shipped with the database", length (filter saShipped scenarios)), ("saved scenarios", length (filter (not . saShipped) scenarios))]
            , n > 0
            ]

{- | What the whole chain of each process asked computes, for its aggregated
dataset: the emissions and resources for one unit of its product, and the
scores of the collection's methods when one is named; and a note naming the
processes refused. A process whose chain buys from another database is
refused, since the package holds this database alone. 404 for a process or a
collection the engine does not hold; 500 for a score the collection's tables
cannot compute, which a zero would hide.
-}
aggregatesFor :: DatabaseManager -> Text -> LoadedDatabase -> AggregatesRequest -> AppM Aggregation
aggregatesFor manager dbName ld asked = do
    -- Before any lookup, like the other scoring surfaces: a request this instance will not run gets the same answer whatever it names.
    hosting <- asks aeHostingConfig
    forM_ (Config.scoringRefusal hosting (length (agrProcesses asked)) Nothing) (failWith err403)
    found <- traverse resolved (NE.toList (agrProcesses asked))
    let pids = nubOrd (rights found)
    detail <- detailOf
    units <- liftIO (getMergedUnitConfig manager)
    -- Unit scores solve nothing: they do not count against the batch limit above.
    OwnScores{osScored = unitScores, osUnallocated = unscored} <- case (fromMaybe False (agrUnitScores asked), scoringOf detail) of
        (False, _) -> pure (OwnScores M.empty [])
        (True, Nothing) -> failWith err400 "Scores on the unit processes need the method collection that gives them."
        (True, Just (collection, methods)) -> do
            (flows, unitDB) <- liftIO (getMergedFlowMetadata manager dbName)
            set <- liftIO (mapMethodSetToTablesCached manager dbName collection db methods)
            factorsAt <- either (failWith err500) pure (rowFactorsOf units unitDB flows IncludeLongTerm db set (set :| []) (map methodId methods))
            pure (ownLineScores db factorsAt methods)
    -- One process at a time, as the batch scoring does: a request holds one solution per core, whatever it asks.
    let computeOn :: Solving -> IO (Either Text [Aggregated])
        computeOn solving = sequence <$> acrossCapabilities (computeOne solving) pids
        computeOne :: Solving -> ProcessId -> IO (Either Text Aggregated)
        computeOne solving pid = case M.lookup (dbProcessIdTable db V.! fromIntegral pid) (dbProcessIdLookup (svOn solving)) of
            Just at -> SharedSolver.computeInventoryMatrixWithDepsCached units (mkDepSolverLookup manager) (svOn solving) dbName (svSolver solving) at >>= aggregate detail solving pid
            Nothing -> pure (Right (Unaggregated (named pid <> ": it is divided into the processes of its products, none of which is it")))
        asLoaded :: Database -> SharedSolver.SharedSolver -> Solving
        asLoaded at solver =
            Solving
                { svOn = at
                , svSolver = solver
                , svCheck = Impact.checkSolution manager SeeDetailedScores
                , svTables = \collection m -> mapMethodToTablesCached manager dbName collection db m
                , svScore = Impact.scoreSolution manager
                }
        settings :: [Setting]
        settings = case detail of
            Modelled _ _ asked' -> asked'
            Scored _ _ -> []
            InventoryOnly -> []
        scenarioOf :: Database -> Maybe Database
        scenarioOf at = if null settings then Nothing else Just (recorded settings at)
        unDivided :: Maybe Text -> IO (Either Text (Either Text Computed))
        unDivided why
            | null settings = Right . fmap (\c -> Computed c Nothing why) <$> computeOn (asLoaded db (ldSharedSolver ld))
            | otherwise = withSettings manager dbName (db, ldSharedSolver ld) settings (\at solver -> fmap (\c -> Computed c (scenarioOf at) why) <$> computeOn (asLoaded at solver))
    outcome <- withScoringSlot manager $ liftIO $ do
        divided <- withBlocksDivided manager dbName db settings $ \at (view, solver) -> do
            solving <- dividedSolving detail view solver
            fmap (\c -> Computed c (scenarioOf at) Nothing) <$> computeOn solving
        case divided of
            Left why -> pure (Left why)
            Right (Child.Divided computed) -> pure (Right computed)
            Right Child.NoDivision -> unDivided Nothing
            Right (Child.DivisionRefused why) -> unDivided (Just why)
    Computed computed scenario undivided <- either (failWith err400) (either (failWith err500) pure) outcome
    let made = M.fromList [(dbProcessIdTable db V.! fromIntegral pid, a) | (pid, Made a) <- zip pids computed]
        refused = lefts found <> [why | Unaggregated why <- computed]
        -- A collection may hold no method: then no unit process states a score.
        unitsScored = not (all null unitScores)
    pure
        Aggregation
            { agnMade = made
            , agnScenario = scenario
            , agnUnitScores = unitScores
            , agnNotes =
                [itemized Refused (T.pack (show (length refused)) <> " processes are not written as aggregated datasets:") refused | not (null refused)]
                    <> [changed ("The datasets that state scores refer to the impact categories of the method collection " <> name <> " by their identifiers, and the package does not hold them.") | not (M.null made) || unitsScored, Just (CollectionName name, _ : _) <- [scoringOf detail]]
                    <> [changed "The aggregated datasets and their life cycle models are computed at the parameter values asked, and the processes are written at their own." | not (M.null made), Just _ <- [scenario]]
                    <> [changed "The unit processes state the scores of the emissions and resources they write themselves, for their reference amount as written; the scores of each chain are in its aggregated dataset." | unitsScored]
                    <> [itemized Refused (T.pack (show (length unscored)) <> " processes state no scores, since they are not allocated:") unscored | not (null unscored)]
                    <> [changed ("The blocks of several products are not divided to compute the chains through them, which are refused: " <> why) | Just why <- [undivided]]
            }
  where
    {- The database with its blocks divided as the export writes them, solved
    by the solver given: its chains are checked against its own gaps and
    scored with tables built for it, since those of the database loaded
    under this name index another set of processes. -}
    dividedSolving :: Detail -> Database -> SharedSolver.SharedSolver -> IO Solving
    dividedSolving detail view solver = do
        tables <- case scoringOf detail of
            Nothing -> pure M.empty
            Just (collection, methods) -> M.fromList <$> traverse (\m -> (,) (methodId m) <$> buildMethodTablesFor manager dbName collection view m) methods
        licences <- Impact.licencesFor manager SeeDetailedScores
        -- Scanned once for the export, where each chain checked would scan the whole database again.
        gaps <- gapIndexOf manager dbName view
        let tablesOf collection m = maybe (buildMethodTablesFor manager dbName collection view m) pure (M.lookup (methodId m) tables)
        pure
            Solving
                { svOn = view
                , svSolver = solver
                , svCheck = Impact.checkUnder (\name d -> if name == dbName then pure gaps else getGapIndex manager name d) licences
                , svTables = tablesOf
                , svScore = \collection m own checked -> Impact.scoreSolutionWith manager (\name d m' -> if name == dbName then tablesOf collection m' else mapMethodToTablesCached manager name collection d m') m own checked
                }

    db :: Database
    db = ldDatabase ld

    -- A model states the scores of its aggregated dataset, so it needs the collection that gives them.
    detailOf :: AppM Detail
    detailOf = do
        scoring <- for (agrCollection asked) $ \name ->
            maybe (failWith err404 ("Method collection not loaded: " <> name)) (pure . (,) (CollectionName name) . mcMethods) =<< liftIO (getMethodCollection manager name)
        case (scoring, agrModels asked) of
            (Nothing, Nothing) -> pure InventoryOnly
            (Just (collection, methods), Nothing) -> pure (Scored collection methods)
            (Nothing, Just _) -> failWith err400 "A life cycle model needs the method collection its aggregated dataset is scored with."
            (Just (collection, methods), Just models) -> Modelled collection methods <$> either settingRefusal pure (Service.settingsOf db (mdrParameters models))

    settingRefusal :: Service.ServiceError -> AppM a
    settingRefusal = \case
        Service.ActivityNotFound text -> failWith err404 ("No process " <> text <> " in " <> dbName <> ".")
        other@(Service.InvalidUUID _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.InvalidProcessId _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.AmbiguousActivity _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.FlowNotFound _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.NotScorable _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.MatrixError _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.Withheld _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.ParameterRefused _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.NoSuchLine _) -> failWith err400 (Service.serviceMessage other)
        other@(Service.ChainRefused _) -> failWith err400 (Service.serviceMessage other)

    -- A process the allocation gate gives no column is refused with the others; an identifier naming none is the caller's error.
    resolved :: Text -> AppM (Either Text ProcessId)
    resolved text = case Service.resolveScorable db text of
        Right (pid, _) -> pure (Right pid)
        Left (Service.NotScorable why) -> pure (Left why)
        Left (Service.ActivityNotFound _) -> failWith err404 ("No process " <> text <> " in " <> dbName <> ".")
        Left other@(Service.InvalidUUID _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.InvalidProcessId _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.AmbiguousActivity _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.FlowNotFound _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.MatrixError _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.Withheld _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.ParameterRefused _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.NoSuchLine _) -> failWith err400 (Service.serviceMessage other)
        Left other@(Service.ChainRefused _) -> failWith err400 (Service.serviceMessage other)

    named :: ProcessId -> Text
    named pid = maybe (T.pack (show pid)) activityName (getActivity db pid)

    -- Left for a score that cannot be computed, which fails the export. The process is named in the database it was asked in.
    aggregate :: Detail -> Solving -> ProcessId -> Either Text SharedSolver.CrossDBSolution -> IO (Either Text Aggregated)
    aggregate detail solving pid = \case
        Left err -> pure (Right (Unaggregated (named pid <> ": " <> err)))
        Right sol
            | not (M.null (accumulateDepDemandsWith at [] (scaling sol))) ->
                pure (Right (Unaggregated (named pid <> ": its chain buys from other databases, which the package does not hold")))
            | otherwise ->
                svCheck solving sol >>= \case
                    Left refusal -> pure (Right (Unaggregated (chainRefusalSentence (named pid) refusal)))
                    Right checked -> do
                        scores <- case scoringOf detail of
                            Nothing -> pure []
                            Just (collection, methods) -> traverse (\m -> fmap (ILCD.ImpactResult (methodId m) (methodName m)) <$> (svTables solving collection m >>= \tables -> svScore solving collection m tables checked)) methods
                        pure ((\results -> Made (ILCD.Aggregate (SharedSolver.inventoryByRow (dbBioFlows at) sol) results (factorsWhenModelled detail at sol))) <$> sequence scores)
      where
        at :: Database
        at = svOn solving

    scaling :: SharedSolver.CrossDBSolution -> U.Vector Double
    scaling = SharedSolver.reachedScaling . NE.head . SharedSolver.csScalings

    -- How many times each process of the chain, as its dataset writes it, takes part: its scaling over its reference amount.
    factorsWhenModelled :: Detail -> Database -> SharedSolver.CrossDBSolution -> Maybe (M.Map (UUID, UUID) Double)
    factorsWhenModelled detail at sol = case detail of
        InventoryOnly -> Nothing
        Scored _ _ -> Nothing
        Modelled{} -> Just (factorsOf at sol)

    factorsOf :: Database -> SharedSolver.CrossDBSolution -> M.Map (UUID, UUID) Double
    factorsOf at sol = M.fromList [(dbProcessIdTable at V.! j, x / activityNormalizationFactor at (fromIntegral j)) | (j, x) <- zip [0 ..] (U.toList (scaling sol)), x /= 0]

{- | What the chains of an export are solved on, and how they are checked and
scored there: the database as loaded, at the values asked when any, or with
its blocks of several products divided as the export writes them.
-}
data Solving = Solving
    { svOn :: !Database
    , svSolver :: !SharedSolver.SharedSolver
    , svCheck :: SharedSolver.CrossDBSolution -> IO (Either ChainRefusal CheckedSolution)
    , svTables :: CollectionName -> Method -> IO MethodTables
    , svScore :: CollectionName -> Method -> MethodTables -> CheckedSolution -> IO (Either Text Double)
    }

-- | The aggregated datasets computed, the database at the values asked when any, and why the blocks were not divided when they were not.
data Computed = Computed ![Aggregated] !(Maybe Database) !(Maybe Text)

-- | The aggregated datasets an export writes, the database at the values their models set when they set any, and the notes.
data Aggregation = Aggregation
    { agnMade :: !(M.Map (UUID, UUID) ILCD.Aggregate)
    , agnScenario :: !(Maybe Database)
    , agnUnitScores :: !(M.Map (UUID, UUID) [ILCD.ImpactResult])
    -- ^ The scores each unit process states, when they are asked
    , agnNotes :: ![ExportNote]
    }

{- | The scores of the elementary lines each process writes itself, for its
reference amount as written: what a unit process's own inventory scores, not
what its chain does. A process with no elementary line scores zero; one the
allocation gate gives no column has none, and is named apart.
-}
ownLineScores :: Database -> (Int32 -> Int32 -> [Double]) -> [Method] -> OwnScores
ownLineScores db factorsAt methods =
    OwnScores
        { osScored = M.fromList [(dbProcessIdTable db V.! fromIntegral pid, results pid) | (pid, _, Right _) <- gated]
        , -- A block of several products is one activity, named once.
          osUnallocated = M.elems (M.fromList [(fst (dbProcessIdTable db V.! fromIntegral pid), activityName act) | (pid, act, Left _) <- gated])
        }
  where
    gated :: [(ProcessId, Activity, Either AllocationRefusal AllocatedActivity)]
    gated = [(pid, act, asAllocated act) | (pid, act) <- zip [0 ..] (V.toList (dbActivities db))]

    results :: ProcessId -> [ILCD.ImpactResult]
    results pid = zipWith (\m s -> ILCD.ImpactResult (methodId m) (methodName m) (activityNormalizationFactor db pid * s)) methods (U.toList (columnSums pid))

    -- A column holds one unit of reference: the lines as written are it times the normalization factor.
    columnSums :: ProcessId -> U.Vector Double
    columnSums pid =
        let column = dbActivityIndex db V.! fromIntegral pid
         in U.foldl' (\acc (SparseTriple row _ v) -> U.zipWith (+) acc (U.fromList (map (* v) (factorsAt row column)))) (U.replicate (length methods) 0) (entriesOfColumn (biosphereEntries (dbBiosphere db)) (fromIntegral column))

-- | The scores each unit process states, and the activities that state none since they are not allocated.
data OwnScores = OwnScores
    { osScored :: !(M.Map (UUID, UUID) [ILCD.ImpactResult])
    , osUnallocated :: ![Text]
    }

-- | What became of a process asked as an aggregated dataset.
data Aggregated
    = Made ILCD.Aggregate
    | -- | Refused, with the sentence naming the process and saying why: a note of the export.
      Unaggregated Text

-- | What the aggregated datasets state beside their inventory.
data Detail
    = InventoryOnly
    | Scored CollectionName [Method]
    | -- | And a life cycle model of each, its processes set to these values; a model states its scores, so it is always scored.
      Modelled CollectionName [Method] [Setting]

scoringOf :: Detail -> Maybe (CollectionName, [Method])
scoringOf = \case
    InventoryOnly -> Nothing
    Scored collection methods -> Just (collection, methods)
    Modelled collection methods _ -> Just (collection, methods)

{- | The flows an export names its own after, with the sentences saying which
flows of the source were left out of them. 404 for a target the engine does
not hold; 403 for a database whose licence keeps its inventory, since its
flows are what an export would carry away; 400 naming the file of a flow list
that cannot be read.
-}
flowTargetOf :: DatabaseManager -> M.Map Text DatabaseConfig -> UnitConfig -> FlowsLike -> AppM (NonEmpty FlowTarget)
flowTargetOf manager configs units like = case like of
    LikeFlowList name -> do
        list <- maybe (failWith err404 ("No flow list is named " <> name <> " in this engine's configuration.")) pure (flowListNamed manager name)
        alone <$> flowsAt name (flPath list)
    LikeDatabase name -> do
        refuseUnlessGranted ReadInventory name
        master <- liftIO (maybe (pure Nothing) masterDataOf (M.lookup name configs))
        case master of
            Just path -> alone <$> flowsAt name path
            Nothing -> do
                loaded <- liftIO (getDatabase manager name)
                maybe (failWith err404 ("Database not loaded: " <> name)) (pure . alone . flowTargetFromDatabase name . ldDatabase) loaded
    LikeMethodCollection name -> do
        collection <- liftIO (getMethodCollection manager name)
        cmap <- liftIO (getMergedCompartmentMap manager)
        maybe (failWith err404 ("Method collection not loaded: " <> name)) (pure . flowTargetsFromCollection units cmap name) collection
  where
    alone :: FlowTarget -> NonEmpty FlowTarget
    alone = (:| [])
    {- A master data file, an openLCA package of reference flows (a zip, or
    its extracted folder), or SimaPro's substance list (a CSV, alone or in a
    zip, or the folder holding it).
    -}
    flowsAt :: Text -> FilePath -> AppM FlowTarget
    flowsAt name path = either unreadable pure =<< liftIO (withExtracted path readFlows)
      where
        readFlows :: FilePath -> IO (Either Text FlowTarget)
        readFlows resolved = do
            package <- isOlcaPackage resolved
            folder <- doesDirectoryExist resolved
            if
                | package -> do
                    factors <- readPackageFactors resolved
                    pkg <- readPackage resolved
                    pure (flowTargetFromPackage name <$> factors <*> pkg)
                | folder -> do
                    csvs <- filter ((== ".csv") . map toLower . takeExtension) <$> visibleEntries resolved
                    case csvs of
                        [one] -> readFile' (resolved </> one)
                        _ -> pure (Left "a folder of flows holds an openLCA package, or one CSV SimaPro wrote")
                | otherwise -> readFile' resolved
        readFile' :: FilePath -> IO (Either Text FlowTarget)
        readFile' file = do
            read' <- try (BS.readFile file)
            pure $ case read' of
                Left e -> Left (T.pack (show (e :: SomeException)))
                Right bytes
                    | "{SimaPro" `BS.isPrefixOf` bytes || map toLower (takeExtension file) == ".csv" ->
                        flowTargetFromSimaPro shippedSimaProSpelling name <$> parseSimaProSubstances bytes
                    | otherwise -> either (Left . T.pack) (Right . flowTargetFromMaster name) (parseElementaryExchanges bytes)
        unreadable :: Text -> AppM a
        unreadable why = failWith err400 ("The flows of " <> name <> " cannot be read from " <> T.pack path <> ": " <> why)

{- | A loaded database's work package, streamed: the journal another Volca
makes the database again from, with its history, its changes report and its
relink mapping. No data written in a format, and nothing to ask: a format, a
software or a renaming would make data for another software, which the export
gives. The package of an uploaded database carries the files it was uploaded
with. Asked with @original@, the package of a copy carries the files of the
original its journal replays on, as they were read, and that of a database
owning its files is the same as without. 400, with the reason, for a database
the configuration declares, one divided by a system model, or files that
cannot travel; 403 for one that a licence keeps from being shared; 404 for a
database the engine does not hold loaded.

The journal and its report say who made each change. Names given in
@leftOut@ are in neither, nor are their accounts, nor the other names these
signed with; a name nobody signed with is a 400.
-}
packageDatabaseHandler :: Text -> Bool -> [Text] -> AppM (Headers '[Header "Content-Disposition" Text] StreamedContent)
packageDatabaseHandler dbName withOriginal leftOut = do
    dbManager <- asks aeDbManager
    liftIO (packagingRefusal dbManager dbName) >>= either (failWith err500) (mapM_ (failWith err403))
    today <- liftIO (utctDay <$> getCurrentTime)
    ld <- maybe (failWith err404 ("Database not loaded: " <> dbName)) pure =<< liftIO (getDatabase dbManager dbName)
    configs <- liftIO (readTVarIO (dmAvailableDbs dbManager))
    replay <- either (failWith err400) pure =<< liftIO (workPackage configs (ldConfig ld))
    told <- either (failWith err400) pure (withoutAuthors names (shLines (rpJournal replay)))
    let unsigned = replay{rpJournal = (rpJournal replay){shLines = told}}
    packaged <-
        if withOriginal
            then either (failWith err400) pure =<< liftIO (carryingOriginal configs (ldConfig ld) unsigned)
            else pure unsigned
    history <- either (failWith err400) pure =<< liftIO (changesMade dbManager ld =<< databaseModification configs (ldConfig ld))
    input <- liftIO (crateInput dbManager ld today (fmap (fmap withoutNames) history))
    pure (addHeader ("attachment; filename=\"" <> T.pack (workName dbName today) <> "\"") (StreamedContent (packageWork input packaged)))
  where
    names :: Set.Set Text
    names = Set.fromList leftOut

    withoutNames :: Journal a -> Journal a
    withoutNames journal = journal{journalLines = unsignedBy names (journalLines journal)}

-- | The lists of flows the configuration names, for an export to name its flows after.
flowListsHandler :: AppM [FlowListInfo]
flowListsHandler = asks (map (\l -> FlowListInfo (flName l) (flDescription l)) . dmFlowLists . aeDbManager)

-- | The software the configuration names, for the export page to ask which one will open the file.
softwareHandler :: AppM [SoftwareInfo]
softwareHandler = asks (map info . dmSoftware . aeDbManager)
  where
    info :: SoftwareConfig -> SoftwareInfo
    info sw = SoftwareInfo (swName sw) (swDescription sw) (map writableKeyword (NE.toList (swFormats sw))) (swFlowList sw)

-- | The changes a package reports, none for a database nobody modified.
changesMade :: DatabaseManager -> LoadedDatabase -> Modification -> IO (Either Text (Maybe (Carried (Journal DatabaseConfig))))
changesMade manager ld modification
    | isModified modification = fmap Just <$> databaseHistory manager (dcName (ldConfig ld))
    | otherwise = pure (Right Nothing)

{- | What the package of a loaded database says of it: the licence it is served
under, the releases of the databases it links to, and the changes made to it.
-}
crateInput :: DatabaseManager -> LoadedDatabase -> Day -> Maybe (Carried (Journal DatabaseConfig)) -> IO CrateInput
crateInput manager ld today history = do
    configs <- readTVarIO (dmAvailableDbs manager)
    licence <- fromMaybe LicenceUnstated <$> databaseLicence manager (dcName config)
    pure
        CrateInput
            { ciName = dcDisplayName config
            , ciDescription = dcDescription config
            , ciPublished = today
            , ciLicence = licence
            , ciRequires = requiredReleases configs (dbDependsOn (ldDatabase ld))
            , ciChanges = changesOf (databaseProvenance configs config) <$> history
            }
  where
    config :: DatabaseConfig
    config = ldConfig ld

    changesOf :: Provenance -> Carried (Journal DatabaseConfig) -> Changes
    changesOf provenance carried = Changes (changesReport provenance (fmap dcDisplayName <$> carried)) (pvOriginal provenance)

{- | A file a database ships with one of its literature entries, as an
attachment named after it. 404 for a database not loaded, a path its
documentation does not list, or one its package does not hold.
-}
documentFileHandler :: Text -> [Text] -> AppM (Headers '[Header "Content-Disposition" Text] BinaryContent)
documentFileHandler dbName segments = do
    refuseUnlessGranted Download dbName
    dbManager <- asks aeDbManager
    bytes <- liftIO (readDocumentFile dbManager dbName path) >>= either (failWith err404) pure
    pure (addHeader (attachment (last' segments)) (BinaryContent (BSL.fromStrict bytes)))
  where
    path :: Text
    path = T.intercalate "/" segments

    last' :: [Text] -> Text
    last' = maybe path snd . unsnoc

    -- RFC 6266: the UTF-8 name, percent-encoded, beside a plain fallback.
    attachment :: Text -> Text
    attachment name =
        "attachment; filename=\"" <> T.filter (\c -> c /= '"' && c >= ' ' && c < '\DEL') name <> "\"; filename*=UTF-8''" <> T.decodeUtf8 (urlEncode False (T.encodeUtf8 name))

{- | 403 when the licence of a database refuses what the handler is about to
serve. A name the engine does not know passes, so the handler answers it with
its own 404.
-}
refuseUnlessGranted :: Permission -> Text -> AppM ()
refuseUnlessGranted p dbName = do
    dbManager <- asks aeDbManager
    liftIO (databaseLicence dbManager dbName) >>= mapM_ (mapM_ (failWith err403) . licenceRefusal p dbName)

-- | 403 when a licence keeps a database from leaving the engine: its own, or that of data it holds.
refuseUnlessShared :: Text -> AppM ()
refuseUnlessShared dbName = do
    dbManager <- asks aeDbManager
    liftIO (sharingRefusal dbManager dbName) >>= mapM_ (failWith err403)

{- | The licence a database is served under, for the handlers that trim their
answer to it. Read after the handler has resolved the database, so a name the
engine does not know has already been answered with a 404.
-}
servedLicence :: Text -> AppM Licence
servedLicence dbName = do
    dbManager <- asks aeDbManager
    fromMaybe LicenceUnstated <$> liftIO (databaseLicence dbManager dbName)

{- | Replace the licence of an uploaded database. 404 for a name the engine does
not know, 409 for a database whose licence is written elsewhere: in the
configuration file, or on the source a copy reads, 500 for an upload whose
meta.toml cannot be read.
-}
setLicenceHandler :: Text -> Licence -> AppM Licence
setLicenceHandler dbName licence = do
    guardMutation
    dbManager <- asks aeDbManager
    liftIO (setUploadLicence dbManager dbName licence) >>= either settingRefused pure

{- | Declare, or clear with @null@, which published database an uploaded
database is. 404 for a name the engine does not know, 409 for a database the
configuration file declares, 500 for an upload whose meta.toml cannot be read.
-}
setReleaseHandler :: Text -> Maybe Release -> AppM (Maybe Release)
setReleaseHandler dbName release = do
    guardMutation
    dbManager <- asks aeDbManager
    liftIO (setUploadRelease dbManager dbName release) >>= either settingRefused pure

{- | Rename an uploaded database, and answer with the name kept: the one sent
without the spaces around it. 404 for a name the engine does not know, 409
for a database the configuration file declares, 500 for an upload whose
meta.toml cannot be read. A blank name is refused before it gets here.
-}
setDisplayNameHandler :: Text -> DisplayName -> AppM DisplayName
setDisplayNameHandler dbName name = do
    guardMutation
    dbManager <- asks aeDbManager
    liftIO (setUploadDisplayName dbManager dbName name) >>= either settingRefused pure

{- | Describe an uploaded database, or clear its description with @null@ or a
blank text, and answer with the description kept. 404 for a name the engine
does not know, 409 for a database the configuration file declares, 500 for an
upload whose meta.toml cannot be read.
-}
setDescriptionHandler :: Text -> Maybe Text -> AppM (Maybe Text)
setDescriptionHandler dbName description = do
    guardMutation
    dbManager <- asks aeDbManager
    liftIO (setUploadDescription dbManager dbName description) >>= either settingRefused pure

{- | Accept a database in place of a release an uploaded database requires,
and answer with its setup as it now links. 404 for a name the engine does not
know or a release it does not require, 409 for a database loaded with the
links it has, 500 for an upload whose meta.toml cannot be read.
-}
acceptSubstitutionHandler :: Text -> ReleaseSubstitution -> AppM DatabaseSetupInfo
acceptSubstitutionHandler dbName substitution = do
    guardMutation
    dbManager <- asks aeDbManager
    liftIO (acceptSubstitution dbManager dbName substitution) >>= either settingRefused pure
    -- Staged again apart: a failure there is the setup's, answered as the setup route answers it.
    getDatabaseSetupHandler dbName

-- | The status a refused setting answers with.
settingRefused :: SettingRefusal -> AppM a
settingRefused (SettingUnknown msg) = failWith err404 msg
settingRefused (SettingHeldElsewhere msg) = failWith err409 msg
settingRefused (SettingUnrecordable msg) = failWith err500 msg

{- | Export a loaded method collection over the same transport as the database
export: raw octet-stream body, projection notes in the
@X-Volca-Export-Report@ header, 400 for a format without a method writer,
404 for a collection that is not loaded.
-}
exportMethodHandler :: Text -> ExportRequest -> AppM (Headers ExportHeaders BinaryContent)
exportMethodHandler name req = do
    dbManager <- asks aeDbManager
    fmt <- either (failWith err400) pure (parseMethodExportFormat (exrFormat req))
    mColl <- liftIO (getMethodCollection dbManager name)
    coll <- maybe (failWith err404 ("Method collection not loaded: " <> name)) pure mColl
    (bytes, warnings) <- either (failWith err400) pure (serializeMethodCollection fmt name coll)
    pure (exportHeaders FirstTen warnings (BinaryContent bytes))

-- | Where the reader of an export's header finds the items of its notes.
data HeaderItems
    = -- | In the header, the first ten of each note: nothing else in the answer names them.
      FirstTen
    | -- | In the package's @EXPORT-REPORT.json@: the header says each note's sentence and how many items it names.
      InTheReport

-- | The header of an export, from its notes.
exportHeaders :: HeaderItems -> [ExportNote] -> a -> Headers ExportHeaders a
exportHeaders items = addHeader . encodeExportReport . map shown
  where
    shown :: ExportNote -> ExportNote
    shown = case items of
        FirstTen -> \note -> note{enItems = take 10 (enItems note)}
        InTheReport -> summary

{- | The notes of an export as the JSON report a client sorts by level:
@{"notes": [...], "omitted": k}@, percent-encoded, within
'reportHeaderBudget'. The notes a reader may refuse the file over come first,
then the flows left unlinked, then the rest. Every note gets its level,
sentence and count before any note gets its items: a note that does not fit
even so is counted in @omitted@, and the notes after it still go in. The items
then go back, note by note in the same order, as many of each as still fit.
-}
encodeExportReport :: [ExportNote] -> Text
encodeExportReport notes = encode (ExportReport (withItems [] kept) (length notes - length kept))
  where
    kept :: [ExportNote]
    kept = foldl' (\taken note -> if fits (map bare (taken <> [note])) then taken <> [note] else taken) [] (sortOn enLevel notes)

    withItems :: [ExportNote] -> [ExportNote] -> [ExportNote]
    withItems done [] = done
    withItems done (note : rest) = withItems (done <> [fromMaybe (bare note) (find (\shown -> fits (done <> [shown] <> map bare rest)) (longestFirst note))]) rest

    longestFirst :: ExportNote -> [ExportNote]
    longestFirst note = [note{enItems = take k (enItems note)} | k <- [length (enItems note), length (enItems note) - 1 .. 1]]

    bare :: ExportNote -> ExportNote
    bare note = note{enItems = []}

    -- Measured with the most notes the report could leave out, so the count written never pushes it past the budget.
    fits :: [ExportNote] -> Bool
    fits shown = T.length (encode (ExportReport shown (length notes))) <= reportHeaderBudget

    encode :: ExportReport -> Text
    encode = T.decodeUtf8 . urlEncode False . BSL.toStrict . A.encode

{- | How much encoded text the report header may hold: an ILCD export of a full
database has a note for every process it approximated, and a header that long
is refused by every proxy and HTTP client on the way back, the export lost with
it. This stays well under the 4 kB a reverse proxy typically allows all the
headers of an answer.
-}
reportHeaderBudget :: Int
reportHeaderBudget = 2000

-- | Fail with this status, the sentence as the body a client shows.
failWith :: ServerError -> Text -> AppM a
failWith status msg = throwError status{errBody = BSL.fromStrict (T.encodeUtf8 msg)}

{- | The message to refuse with when a hosting quota is already met, or
'Nothing' when the operation is within budget.

A negative limit is unlimited and an absent hosting config is local/CLI use,
where no quota applies. The count is read before the action rather than
transactionally with it, so two concurrent requests can each take a last
remaining slot, an off-by-one acceptable for the single-caller instances
this guards.

Pure so the policy can be tested without a server, and shared so the storage
and memory budgets cannot drift into different rules.
-}
hostingQuotaRefusal ::
    (HostingConfig -> Int) ->
    (HostingConfig -> Text) ->
    Text ->
    Int ->
    Maybe HostingConfig ->
    Maybe Text
hostingQuotaRefusal limitOf messageOf fallback current mHosting = case mHosting of
    Nothing -> Nothing
    Just hc
        | limitOf hc < 0 -> Nothing
        | current < limitOf hc -> Nothing
        | otherwise -> Just (messageOr fallback (messageOf hc))

-- | Refuse a new upload once the plan's stored-database budget is used up.
uploadRefusal :: [Text] -> Maybe HostingConfig -> Maybe Text
uploadRefusal = roomRefusal 1

-- | Refuse that many more stored databases when the plan's budget has no room for them all.
roomRefusal :: Int -> [Text] -> Maybe HostingConfig -> Maybe Text
roomRefusal count uploaded =
    hostingQuotaRefusal
        hcMaxUploads
        hcUpgradeUpload
        ( if count > 1
            then "This package brings its original with it: it makes " <> T.pack (show count) <> " databases, and this plan has room for fewer. Delete one to import it."
            else "You have reached the number of databases this plan can store. Delete one to add another."
        )
        (length uploaded + count - 1)

-- | Refuse a load once the plan's in-memory budget for uploads is used up.
memoryRefusal :: [Text] -> Maybe HostingConfig -> Maybe Text
memoryRefusal loadedUploads =
    hostingQuotaRefusal
        hcMaxLoadedUploads
        hcUpgradeVmSize
        "This plan cannot hold more uploaded databases in memory. Unload one first."
        (length loadedUploads)

{- | Whether loading @dbName@ would overrun the in-memory budget.

Only a database the user uploaded spends that budget: the databases the
config declares are what an uploaded inventory links against, so gating their
loads would make the quota forbid the very thing uploading is for. Re-loading
an uploaded database already in memory is never refused by its own presence.
-}
loadRefusal :: [Text] -> [Text] -> Text -> Maybe HostingConfig -> Maybe Text
loadRefusal uploaded loadedUploads dbName
    | dbName `notElem` uploaded = const Nothing
    | dbName `elem` loadedUploads = const Nothing
    | otherwise = memoryRefusal loadedUploads

{- | Whether a copy would overrun either budget. A copy lands as a new
uploaded database that is already loaded, so it spends both: the stored
budget an upload does, and the memory budget a load does.
-}
copyRefusal :: [Text] -> [Text] -> Maybe HostingConfig -> Maybe Text
copyRefusal uploaded loadedUploads mHosting =
    uploadRefusal uploaded mHosting <|> memoryRefusal loadedUploads mHosting

{- | The databases the user brought (as opposed to those the config declares),
and those of them currently held in memory: the two counts every quota above
is judged against.
-}
quotaCounts :: DatabaseManager -> IO ([Text], [Text])
quotaCounts dbManager = do
    uploaded <- M.keys . M.filter dcIsUploaded <$> readTVarIO (dmAvailableDbs dbManager)
    loaded <- readTVarIO (dmLoadedDbs dbManager)
    pure (uploaded, filter (`M.member` loaded) uploaded)

{- | 'loadRefusal' read off the manager's current state. Every surface that
loads a database, REST and MCP alike, goes through this, so the budget
cannot be sidestepped by picking another door.
-}
loadQuotaRefusal :: DatabaseManager -> Maybe HostingConfig -> Text -> IO (Maybe Text)
loadQuotaRefusal dbManager mHosting dbName = do
    (uploaded, loadedUploads) <- quotaCounts dbManager
    pure (loadRefusal uploaded loadedUploads dbName mHosting)

{- | 'copyRefusal' read off the manager's current state, for every door that
makes another loaded database of the user's own: a copy, a derivation, a
created database, over REST and MCP alike.
-}
copyQuotaRefusal :: DatabaseManager -> Maybe HostingConfig -> IO (Maybe Text)
copyQuotaRefusal dbManager mHosting = do
    (uploaded, loadedUploads) <- quotaCounts dbManager
    pure (copyRefusal uploaded loadedUploads mHosting)

{- | Resolve the hosting upload-size policy into a streaming byte cap.
Local/CLI mode (no hosting config) is unlimited. A configured limit of 0
disables uploads; a negative limit is unlimited; a positive limit caps the
size in megabytes. 'Left' rejects the upload outright (disabled plan); 'Right
Nothing' means no cap; 'Right (Just n)' caps the streamed body at n bytes.
-}
uploadSizeCap :: Maybe HostingConfig -> Either Text (Maybe Int)
uploadSizeCap Nothing = Right Nothing
uploadSizeCap (Just hc) =
    case hcMaxUploadMb hc of
        0 -> Left "Uploads are disabled on this plan."
        limitMb
            | limitMb < 0 -> Right Nothing
            | otherwise -> Right (Just (limitMb * 1024 * 1024))

{- | The WAI-level request-body ceiling (in bytes) for a request path, or
'Nothing' for no limit. This is the outer, hard backstop for the in-handler
streaming size check ('withStreamedUpload'): only the database and method upload
routes are bounded, and only when the hosting config sets a positive cap. The
body is now a raw octet-stream (no base64 inflation, no JSON envelope), so we
admit the policy limit plus 1 MiB of slack: files between the real limit and
that ceiling still reach the handler, which streams and returns the precise
rejection. Unlimited (-1), disabled (0), and local/CLI (no config) are left
unbounded here: neither unlimited nor disabled is a size bound, and the handler
still rejects disabled uploads.
-}
uploadBodyCeiling :: Maybe HostingConfig -> [Text] -> Maybe Word64
uploadBodyCeiling hostingConfig path
    | not (isPolicyUploadPath path) = Nothing
    | otherwise = case hostingConfig of
        Nothing -> Nothing
        Just hc
            | hcMaxUploadMb hc > 0 -> Just ((fromIntegral (hcMaxUploadMb hc) + 1) * 1024 * 1024)
            | otherwise -> Nothing

{- | The upload routes governed by the size policy. These mirror the @db/upload@
and @method-collections/upload@ endpoints in "API.Routes"; the reference-data CSV
upload routes are intentionally excluded (small files, outside the policy).
-}
isPolicyUploadPath :: [Text] -> Bool
isPolicyUploadPath path =
    path
        `elem` [ ["api", "v1", "db", "upload"]
               , ["api", "v1", "method-collections", "upload"]
               ]

{- | Stream an octet-stream upload body to a temp file, enforcing the hosting
size policy as the bytes arrive, then hand @(name, description, file)@ to
the continuation. Shared by the database and method upload handlers so both
gate on one rule and never buffer the whole payload in memory. The name is
required (it travels as the @?name=@ query parameter).
-}
withStreamedUpload ::
    Maybe Text ->
    Maybe Text ->
    SourceIO UploadChunk ->
    (Text -> Maybe Text -> FilePath -> AppM UploadResponse) ->
    AppM UploadResponse
withStreamedUpload mName mDesc src k = do
    guardMutation
    name <- maybe (failWith err400 "Missing upload name. Pass it as the ?name= query parameter.") pure (mfilter (not . T.null) (T.strip <$> mName))
    mCap <- asks aeHostingConfig >>= either (failWith err403) pure . uploadSizeCap
    tmpPath <- liftIO (streamToTempFile mCap src) >>= either (uncurry failWith . rejectionAnswer) pure
    -- The continuation reads the file lazily, so an uncapped (local/desktop)
    -- upload is never buffered whole; 'finally' guarantees the temp file is
    -- deleted even if the extract/detect continuation throws.
    k name (nonBlankText =<< mDesc) tmpPath
        `finally` liftIO (removeQuietly tmpPath)

-- | Why a streamed upload body was not kept.
data UploadRejection
    = -- | The body passed the plan's cap, in bytes.
      TooLarge Int
    | StreamFailed Text
    deriving (Eq, Show)

-- | The status and sentence a rejected upload answers with.
rejectionAnswer :: UploadRejection -> (ServerError, Text)
rejectionAnswer = \case
    TooLarge cap ->
        ( err413
        , "File too large. The upload limit on this plan is "
            <> T.pack (show (cap `div` (1024 * 1024)))
            <> " MB."
        )
    StreamFailed reason -> (err400, "Upload stream error: " <> reason)

{- | Fold a streamed octet-stream body into a fresh temp file, aborting with a
rejection if the running byte count exceeds the cap. Returns the temp file
path on success (the caller deletes it). Bytes are written chunk-by-chunk and
never held whole in memory.
-}
streamToTempFile :: Maybe Int -> SourceIO UploadChunk -> IO (Either UploadRejection FilePath)
streamToTempFile mCap src = do
    tmpDir <- System.Directory.getTemporaryDirectory
    (tmpPath, h) <- openBinaryTempFile tmpDir "volca-upload-.bin"
    result <- try (S.unSourceT src (go h 0)) :: IO (Either SomeException (Either UploadRejection ()))
    hClose h
    case result of
        Left e -> removeQuietly tmpPath >> return (Left (StreamFailed (T.pack (show e))))
        Right (Left rejection) -> removeQuietly tmpPath >> return (Left rejection)
        Right (Right ()) -> return (Right tmpPath)
  where
    go h !n step = case step of
        S.Stop -> return (Right ())
        S.Error e -> return (Left (StreamFailed (T.pack e)))
        S.Skip s -> go h n s
        S.Effect ms -> ms >>= go h n
        S.Yield chunk s ->
            let !n' = n + BS.length (unUploadChunk chunk)
             in case mCap of
                    Just cap | n' > cap -> return (Left (TooLarge cap))
                    _ -> BS.hPut h (unUploadChunk chunk) >> go h n' s

-- | Delete a file, swallowing any error: best-effort temp-file cleanup.
removeQuietly :: FilePath -> IO ()
removeQuietly p = void (try (System.Directory.removeFile p) :: IO (Either SomeException ()))

{- | Upload a new database (streamed octet-stream body; metadata in query params).

The stored-database quota is checked before the body is read, like the size
cap: there is no point receiving a hundred megabytes only to refuse them.
-}
uploadDatabaseHandler :: Maybe Text -> Maybe Text -> SourceIO UploadChunk -> AppM UploadResponse
uploadDatabaseHandler mName mDesc src = do
    guardMutation -- read-only outranks any quota message
    dbManager0 <- asks aeDbManager
    hostingConfig <- asks aeHostingConfig
    refusal <- liftIO $ do
        (uploaded, _) <- quotaCounts dbManager0
        pure (uploadRefusal uploaded hostingConfig)
    mapM_ (failWith err403) refusal
    withStreamedUpload mName mDesc src $ \name mDescription upload ->
        liftIO (openPackage upload)
            >>= either
                (failWith err400)
                ( \case
                    Just (WorkPackage work) -> importUploaded (Naming name mDescription) upload work
                    Just (DataPackage package) -> uploadUnpacked name mDescription upload (Just package)
                    Nothing -> uploadUnpacked name mDescription upload Nothing
                )
  where
    -- A work package makes its database again, with its history, on what this engine holds; nothing is loaded.
    importUploaded :: Naming -> FilePath -> Work -> AppM UploadResponse
    importUploaded naming upload work = do
        dbManager <- asks aeDbManager
        hosting <- asks aeHostingConfig
        let room :: Int -> IO (Maybe Text)
            room count = (\(uploaded, _) -> roomRefusal count uploaded hosting) <$> quotaCounts dbManager
            intake = Intake{inRoom = room, inSaveWork = saveWork upload work, inSaveOriginal = saveCarried upload}
        Imported{imName = slug, imArrival = arrival, imOriginal = original} <-
            either (\refusal -> failWith (case refusal of NoRoom _ -> err403; CannotImport _ -> err400) (importRefusalText refusal)) pure
                =<< liftIO (importWork dbManager naming intake work)
        configs <- liftIO (readTVarIO (dmAvailableDbs dbManager))
        pure $
            UploadResponse
                True
                (T.unwords ("Database imported as it was packaged: load it to use it." : replacements configs arrival <> ["Its original's files came with it, as the database " <> o <> "." | Just o <- [original]]))
                (Just slug)
                Nothing
                []
                Nothing

    -- A package brings its export, the licence it was published under and
    -- the releases it was built on; anything else is the export itself.
    uploadUnpacked :: Text -> Maybe Text -> FilePath -> Maybe Package -> AppM UploadResponse
    uploadUnpacked name mDescription upload package = do
        dbManager <- asks aeDbManager
        content <- liftIO (maybe (UploadedBytes <$> BSL.readFile upload) (pure . WrittenBy . savePayload upload) package)
        let uploadData =
                UploadData
                    { udName = name
                    , udDescription = mDescription
                    , udContent = content
                    }
            licence = maybe LicenceUnstated pkLicence package
            (requires, message) = packageRequirements (foldMap pkRequires package)
        -- Handle the upload (extract, detect format)
        uploadsDir <- liftIO UploadedDB.getDatabaseUploadsDir
        result <- liftIO $ handleUpload uploadsDir uploadData (\_ -> return ())

        case result of
            Left err -> failWith err400 err
            Right uploadResult -> do
                let uploadDir = uploadsDir </> T.unpack (urSlug uploadResult)
                added <- liftIO addedNow

                -- Create meta.toml for self-describing upload
                let meta =
                        UploadedDB.UploadMeta
                            { UploadedDB.umVersion = UploadedDB.metaVersion
                            , UploadedDB.umDisplayName = name
                            , UploadedDB.umDescription = mDescription
                            , UploadedDB.umFormat = urFormat uploadResult -- Types are now unified
                            , UploadedDB.umDataPath = makeRelative uploadDir (urPath uploadResult)
                            , UploadedDB.umDepends = []
                            , UploadedDB.umSource = Nothing
                            , UploadedDB.umReading = FromFiles ReadDeclared
                            , UploadedDB.umBuiltIn = Nothing
                            , UploadedDB.umLicence = licence
                            , UploadedDB.umRelease = Nothing
                            , UploadedDB.umRequires = requires
                            , UploadedDB.umPackageMethod = Nothing
                            , UploadedDB.umAdded = Just added
                            }
                liftIO $ UploadedDB.writeUploadMeta uploadDir meta

                -- Create database config for in-memory manager
                let dbConfig =
                        DatabaseConfig
                            { dcName = urSlug uploadResult
                            , dcDisplayName = name
                            , dcPath = urPath uploadResult
                            , dcDescription = mDescription
                            , dcLoad = False -- Don't auto-load
                            , dcDefault = False
                            , dcDepends = Unsettled
                            , dcLocationAliases = M.empty
                            , dcFormat = Just (urFormat uploadResult)
                            , dcIsUploaded = True -- Freshly uploaded database
                            , dcDeletable = True
                            , dcGeographyPolicy = GeoGlobal
                            , dcReading = FromFiles ReadDeclared
                            , dcPatches = []
                            , dcSource = Nothing
                            , dcLicence = licence
                            , dcRelease = Nothing
                            , dcRequires = requires
                            , dcAdded = Just added
                            }

                -- Add to manager
                liftIO $ addDatabase dbManager dbConfig

                return $
                    UploadResponse
                        True
                        message
                        (Just $ urSlug uploadResult)
                        (Just $ formatToText $ urFormat uploadResult)
                        []
                        Nothing

{- | What an uploaded package requires that the engine can check, and the
upload's message, which names once each database the package links to
without declaring its release. A database that requires some releases links
only to those, so a package naming one dependency without its release
requires none: it links to every database loaded, as the file alone would,
rather than never to that dependency.
-}
packageRequirements :: [Required] -> ([Requirement], Text)
packageRequirements required = (requires, message)
  where
    requires :: [Requirement]
    requires
        | null undeclared = [Requirement release Nothing | Declared release <- required]
        | otherwise = []

    undeclared :: [Text]
    undeclared = [name | Undeclared name <- required]

    message :: Text
    message
        | null undeclared = "Database uploaded successfully"
        | otherwise = "Database uploaded successfully. Its package links to " <> T.intercalate ", " undeclared <> ", whose release it does not declare: its links cannot be checked, and it links to every database loaded, as the file alone would."

-- | Convert DatabaseManager.DatabaseStatus to API.DatabaseStatusAPI
convertDbStatus :: DatabaseStatus -> DatabaseStatusAPI
convertDbStatus ds =
    DatabaseStatusAPI
        { dsaName = dsName ds
        , dsaDisplayName = dsDisplayName ds
        , dsaDescription = dsDescription ds
        , dsaLoadAtStartup = dsLoadAtStartup ds
        , dsaStatus = statusText (dsStatus ds)
        , dsaIsUploaded = dsIsUploaded ds
        , dsaPath = dsPath ds
        , dsaFormat = formatDisplayText <$> dsFormat ds
        , dsaActivityCount = dsActivityCount ds
        , dsaDependsOn = dsDependsOn ds
        , dsaAllocation = allocationKeyText (dsAllocation ds)
        , dsaSystemModel = dsSystemModel ds
        , dsaSource = dsSource ds
        , dsaLicence = dsLicence ds
        , dsaCopiedFrom = dsCopiedFrom ds
        , dsaSharingRefusal = dsSharingRefusal ds
        , dsaRelease = dsRelease ds
        , dsaModification = dsModification ds
        , dsaPackageRefusal = either Just (const Nothing) (dsPackage ds)
        , dsaPackageItsFiles = offersItsFiles (dsPackage ds)
        , dsaPackageOriginal = offeredOriginal (dsPackage ds)
        , dsaAdded = addedText <$> dsAdded ds
        , dsaArrival = dsArrival ds
        }

-- | A database's status as the wire names it.
statusText :: DatabaseLoadStatus -> Text
statusText = \case
    Unloaded -> "unloaded"
    PartiallyLinked -> "partially_linked"
    Loaded -> "loaded"

-- | The status of a database just loaded, under the terms in force now.
loadedStatus :: DatabaseManager -> LoadedDatabase -> IO DatabaseStatusAPI
loadedStatus manager loaded = do
    configs <- readTVarIO (dmAvailableDbs manager)
    convertDbStatus <$> databaseStatus manager configs (ldConfig loaded) (Just (ldDatabase loaded))

-- uploadFormatToMeta removed - types are now unified (UploadedDB re-exports from Upload)

-- | Make a path relative to a base directory
makeRelative :: FilePath -> FilePath -> FilePath
makeRelative base path
    | base `isPrefixOf` path = drop (length base + 1) path -- +1 for separator
    | otherwise = path

-- | Convert DatabaseFormat to API slug text
formatToText :: DatabaseFormat -> Text
formatToText SimaProCSV = "simapro-csv"
formatToText EcoSpold1 = "ecospold1"
formatToText EcoSpold2 = "ecospold2"
formatToText ILCDProcess = "ilcd"
formatToText OpenLcaImpactCategory = "openlca-jsonld"
formatToText OpenLcaPackage = "openlca-package"
formatToText BrightwayExcel = "brightway-excel"
formatToText ColumnarCSV = "columnar-csv"
formatToText UnknownFormat = "unknown"

--------------------------------------------------------------------------------
-- Setup Page Handlers
--------------------------------------------------------------------------------

{- | What to tell the user of a fault a handler caught, after a word on what
failed. Running out of the memory the engine may use reaches a handler as the
kill its server sends while stopping, wrapped around the overflow, so it is
recognised by how it shows, whatever wraps it.
-}
faultSentence :: Text -> SomeException -> Text
faultSentence what ex
    | "heap overflow" `T.isInfixOf` shown =
        "This database needs more memory than the engine may use on this machine. \
        \The engine is stopping: restart it, and open this database on a machine with more memory."
    | otherwise = what <> ": " <> shown
  where
    shown = T.pack (show ex)

{- | Get database setup info
Returns completeness, missing suppliers, and dependency suggestions
-}
getDatabaseSetupHandler :: Text -> AppM DatabaseSetupInfo
getDatabaseSetupHandler dbName = do
    dbManager <- asks aeDbManager
    eitherResult <- liftIO $ try $ getDatabaseSetupInfo dbManager dbName
    case eitherResult of
        Left (ex :: SomeException) ->
            throwError $ err500{errBody = BSL.fromStrict $ T.encodeUtf8 $ faultSentence "Setup failed" ex}
        Right (Left (SetupNotFound msg)) -> throwError $ err404{errBody = BSL.fromStrict $ T.encodeUtf8 msg}
        -- Same 404 + "Database not loaded: " body as a read route asked about an
        -- unloaded database, so typed-error recovery on the client keeps working.
        Right (Left e@(SetupNotLoaded _)) -> throwError $ err404{errBody = BSL.fromStrict $ T.encodeUtf8 (setupErrorMessage e)}
        Right (Left (SetupFailed msg)) -> throwError $ err500{errBody = BSL.fromStrict $ T.encodeUtf8 msg}
        Right (Right setupInfo) -> return setupInfo

{- | Add a dependency to a staged database
Runs cross-DB linking and returns updated setup info
-}
addDependencyHandler :: Text -> Text -> AppM DatabaseSetupInfo
addDependencyHandler dbName depName = do
    guardMutation
    dbManager <- asks aeDbManager
    ioEither400 (addDependencyToStaged dbManager (DependencyEdit dbName depName))

{- | Remove a dependency from a staged database
Re-runs cross-DB linking and returns updated setup info
-}
removeDependencyHandler :: Text -> Text -> AppM DatabaseSetupInfo
removeDependencyHandler dbName depName = do
    guardMutation
    dbManager <- asks aeDbManager
    ioEither400 (removeDependencyFromStaged dbManager (DependencyEdit dbName depName))

-- | Change the data path for an uploaded (staged) database
setDataPathHandler :: Text -> Value -> AppM DatabaseSetupInfo
setDataPathHandler dbName body = do
    guardMutation
    dbManager <- asks aeDbManager
    -- Extract "path" from JSON body
    let mPath = case body of
            A.Object obj -> case KM.lookup "path" obj of
                Just (A.String p) -> Just p
                _ -> Nothing
            _ -> Nothing
    case mPath of
        Nothing -> throwError $ err400{errBody = "Missing \"path\" field in request body"}
        Just newPath -> ioEither400 (setDataPath dbManager dbName (RelativeDataPath newPath))

{- | Finalize a staged database
Builds matrices and makes it ready for queries
-}
finalizeDatabaseHandler :: Text -> AppM ActivateResponse
finalizeDatabaseHandler dbName = do
    guardMutation
    dbManager <- asks aeDbManager
    loaded <-
        liftIO (try (finalizeDatabase dbManager dbName)) >>= \case
            Left (ex :: SomeException) -> failWith err500 (faultSentence "Server exception" ex)
            Right result -> either (failWith err400) pure result
    status <- liftIO (loadedStatus dbManager loaded)
    pure (ActivateResponse True ("Finalized database: " <> dcDisplayName (ldConfig loaded)) (Just status))

{- | Upload a new method collection
Same flow as database upload but creates MethodConfig entry
-}
uploadMethodHandler :: Maybe Text -> Maybe Text -> Maybe Text -> SourceIO UploadChunk -> AppM UploadResponse
uploadMethodHandler mName mDesc flowsFrom src =
    withStreamedUpload mName mDesc src $ \name mDescription upload -> do
        dbManager <- asks aeDbManager
        zipBytes <- liftIO (BSL.readFile upload)
        let uploadData =
                UploadData
                    { udName = name
                    , udDescription = mDescription
                    , udContent = UploadedBytes zipBytes
                    }
        uploadsDir <- liftIO UploadedDB.getMethodUploadsDir
        -- No collection listed bears the package's name, so the user is told what holds it.
        packageKept <- liftIO (System.Directory.doesFileExist (uploadsDir </> T.unpack (slugify name) </> UploadedDB.sharedPackageMarker))
        when packageKept $
            failWith err409 ("The openLCA package uploaded as " <> name <> " is still stored, since method collections made from it remain. Delete them first, or give another name.")
        result <- liftIO $ handleUpload uploadsDir uploadData (\_ -> return ())
        case result of
            Left err -> failWith err400 err
            Right uploadResult -> do
                let uploadDir = uploadsDir </> T.unpack (urSlug uploadResult)
                factorTable <- liftIO (findFactorTable uploadDir)
                case factorTable of
                    -- The table is read once, into collections of their own, and then let go.
                    Right workbook -> uploadFactorTable dbManager uploadsDir name mDescription flowsFrom workbook `finally` liftIO (removeTreeQuietly uploadDir)
                    Left unopened -> do
                        let refuse :: Text -> AppM ()
                            refuse why = do
                                liftIO (removeTreeQuietly uploadDir)
                                failWith err400 (T.unwords (why : unopened))
                        when (isJust flowsFrom) $
                            refuse "flows_from applies to a table of characterization factors only, and this upload holds none."
                        methodDir <- liftIO (findMethodDirectory uploadDir)
                        methodFormat <- liftIO (detectMethodFormat methodDir)
                        when (methodFormat == UnknownFormat && not (null unopened)) $
                            refuse "This upload holds no method file that can be read."
                        package <- liftIO (isOlcaMethodPackage methodDir)
                        PackageMethods unreadable methods <- if package then liftIO (readPackageMethods methodDir) else pure (PackageMethods [] [])
                        -- A method file that cannot be read counts: the split names it and refuses.
                        if length unreadable + length methods > 1
                            then uploadMethodPackage dbManager (MethodPackage name mDescription uploadDir methodDir)
                            else uploadMethodFiles dbManager uploadDir name mDescription

-- | One status per refusal, so a client never has to read the message to branch.
refusalStatus :: MethodEditRefusal -> ServerError
refusalStatus = \case
    CollectionNotFound _ -> err404
    CollectionNotLoaded _ -> err404
    NotEditable _ -> err409
    NameTaken _ -> err409
    EditRefused _ -> err400

{- | Upload an openLCA package of several methods: each becomes a collection
of its own, listed under @families@. Refused, it leaves nothing behind.
-}
uploadMethodPackage :: DatabaseManager -> MethodPackage -> AppM UploadResponse
uploadMethodPackage dbManager package =
    liftIO (splitMethodPackage dbManager package `onException` removeTreeQuietly (pkgHome package)) >>= \case
        Left refusal -> do
            liftIO (removeTreeQuietly (pkgHome package))
            failWith (refusalStatus refusal) (refusalText refusal)
        Right made ->
            pure
                UploadResponse
                    { uprSuccess = True
                    , uprMessage = "The package holds several method collections, each now listed under a name of its own"
                    , uprSlug = Nothing
                    , uprFormat = Just (formatToText OpenLcaImpactCategory)
                    , uprFamilies = [UploadedFamily (pcName c) (slugify (pcName c)) (pcFactors c) | c <- made]
                    , uprDropped = Nothing
                    }

-- | The method collections the catalogue offers, each saying whether the engine already knows it.
availableMethodCollectionsHandler :: AppM [AvailableMethodCollection]
availableMethodCollectionsHandler = do
    entries <- either (failWith err500) pure methodCatalog
    known <- knownMethodCollections
    pure
        [ AvailableMethodCollection
            { amcName = ceName e
            , amcPublisher = cePublisher e
            , amcVersion = ceVersion e
            , amcLicence = spdxId <$> ceLicence e
            , amcSourceUrl = ceSourceUrl e
            , amcSize = ceSize e
            , amcDescription = ceDescription e
            , amcInstalled = ceName e `elem` known
            }
        | e <- entries
        ]

{- | Download a method collection of the catalogue, keep it only if it is the
file the catalogue states, then store and load it as an upload of that name.
A collection the engine already knows under that name, uploaded or
configured, is not downloaded again. The plan's upload cap applies, as to a
file sent.
-}
installMethodCollectionHandler :: Text -> AppM ActivateResponse
installMethodCollectionHandler name = do
    guardMutation
    entries <- either (failWith err500) pure methodCatalog
    entry <- maybe (failWith err404 ("The catalogue offers no method collection named " <> name <> ".")) pure (find ((== name) . ceName) entries)
    known <- knownMethodCollections
    when (name `elem` known) $ failWith err409 ("A method collection named " <> name <> " is already installed.")
    mCap <- asks aeHostingConfig >>= either (failWith err403) pure . uploadSizeCap
    forM_ mCap $ \cap -> when (ceSize entry > cap) (uncurry failWith (rejectionAnswer (TooLarge cap)))
    dbManager <- asks aeDbManager
    tmpPath <- liftIO $ do
        tmpDir <- System.Directory.getTemporaryDirectory
        (path, h) <- openBinaryTempFile tmpDir "volca-method-.bin"
        hClose h
        pure path
    ( do
            liftIO (fetchEntry entry tmpPath) >>= either (uncurry failWith . fetchAnswer) pure
            bytes <- liftIO (BSL.readFile tmpPath)
            uploadsDir <- liftIO UploadedDB.getMethodUploadsDir
            let description = Just (ceDescription entry)
            uploaded <- liftIO $ handleUpload uploadsDir (UploadData name description (UploadedBytes bytes)) (\_ -> pure ())
            uploadResult <- either (failWith err400) pure uploaded
            void (uploadMethodFiles dbManager (uploadsDir </> T.unpack (urSlug uploadResult)) name description)
            ioEither400 (loadMethodCollection dbManager name)
        )
        `finally` liftIO (removeQuietly tmpPath)
    pure (ActivateResponse True ("Installed and loaded method collection: " <> name) Nothing)
  where
    fetchAnswer :: FetchFailure -> (ServerError, Text)
    fetchAnswer (Unreachable why) = (err502, why)
    fetchAnswer (NotAsCatalogued why) = (err422, why)

knownMethodCollections :: AppM [Text]
knownMethodCollections = asks aeDbManager >>= liftIO . fmap (map mcsName) . listMethodCollections

{- | Upload a method collection as its files: ILCD, openLCA, SimaPro or
columnar CSV, read again at each activation.
-}
uploadMethodFiles :: DatabaseManager -> FilePath -> Text -> Maybe Text -> AppM UploadResponse
uploadMethodFiles dbManager uploadDir name mDescription = do
    -- Find the actual method XML directory (e.g. ILCD/lciamethods/)
    methodDir <- liftIO $ findMethodDirectory uploadDir
    -- Format comes from the method directory, not from the database
    -- detector: companion spreadsheets shipped alongside a method
    -- package would otherwise read as a Brightway Excel inventory.
    methodFormat <- liftIO $ detectMethodFormat methodDir
    -- One name was asked for, so a package of several is refused here rather than at activation.
    package <- liftIO $ isOlcaMethodPackage methodDir
    when package $
        liftIO (loadOlcaPackageMethod Nothing methodDir) >>= \case
            Right _ -> pure ()
            Left err -> do
                liftIO (removeTreeQuietly uploadDir)
                failWith err400 ("The openLCA package could not be read as one method collection: " <> err)

    added <- liftIO addedNow
    liftIO $ registerUploadedMethod dbManager name mDescription methodFormat uploadDir methodDir added
    return $
        UploadResponse
            True
            "Method uploaded successfully"
            (Just name) -- the name it is registered under, as a database answers its slug
            (Just $ formatToText methodFormat)
            []
            Nothing

{- | Record a method collection uploaded into a directory of its own: its
meta.toml, so a restart finds it again, and its place among the collections,
inactive.
-}
registerUploadedMethod :: DatabaseManager -> Text -> Maybe Text -> DatabaseFormat -> FilePath -> FilePath -> AddedAt -> IO ()
registerUploadedMethod dbManager name mDescription methodFormat uploadDir methodDir added = do
    UploadedDB.writeUploadMeta
        uploadDir
        UploadedDB.UploadMeta
            { UploadedDB.umVersion = UploadedDB.metaVersion
            , UploadedDB.umDisplayName = name
            , UploadedDB.umDescription = mDescription
            , UploadedDB.umFormat = methodFormat
            , UploadedDB.umDataPath = makeRelative uploadDir methodDir
            , UploadedDB.umDepends = []
            , UploadedDB.umSource = Nothing
            , UploadedDB.umReading = FromFiles ReadDeclared
            , UploadedDB.umBuiltIn = Nothing
            , UploadedDB.umLicence = LicenceUnstated
            , UploadedDB.umRelease = Nothing
            , UploadedDB.umRequires = []
            , UploadedDB.umPackageMethod = Nothing
            , UploadedDB.umAdded = Just added
            }
    addMethodCollection
        dbManager
        MethodConfig
            { mcName = name
            , mcOrigin = MethodFromFile methodDir
            , mcActive = False
            , mcDefault = False
            , mcHome = Just uploadDir
            , mcSource = Nothing
            , mcDescription = mDescription
            , mcAdded = Just added
            , mcFormat = detectedFormatLabel methodFormat
            , mcScoringSets = []
            , mcGlobalMethods = []
            , mcPatches = []
            , mcPackageMethod = Nothing
            }

{- | The first workbook of the upload that is a table of characterization
factors, or a sentence on each workbook that does not open, which may be one.
-}
findFactorTable :: FilePath -> IO (Either [Text] Workbook)
findFactorTable uploadDir = do
    files <- visibleFiles uploadDir
    firstFactorTable [f | f <- files, map toLower (takeExtension f) == ".xlsx"]
  where
    firstFactorTable :: [FilePath] -> IO (Either [Text] Workbook)
    firstFactorTable [] = pure (Left [])
    firstFactorTable (f : rest) = do
        -- Read whole: a workbook that does not open would stay held, and Windows removes no file in use.
        workbook <- openWorkbook . BSL.fromStrict <$> BS.readFile f
        case workbook of
            Right wb | isFactorTable wb -> pure (Right wb)
            Right _ -> firstFactorTable rest
            Left err -> do
                reportProgress Warning (T.unpack (notOpened f err))
                either (Left . (notOpened f err :)) Right <$> firstFactorTable rest

    notOpened :: FilePath -> Text -> Text
    notOpened f err = T.pack (makeRelative uploadDir f) <> " does not open as a workbook: " <> err <> "."

{- | Upload a table of characterization factors: each method family it holds
becomes a columnar CSV collection of its own, named "<name> · <family>". The
units and CAS numbers of its flows come from the EcoSpold 2 master data of a
database, the one the table was made for ('ownMasterData') unless the caller
names another. Nothing is written unless every family can be.
-}
uploadFactorTable :: DatabaseManager -> FilePath -> Text -> Maybe Text -> Maybe Text -> Workbook -> AppM UploadResponse
uploadFactorTable dbManager uploadsDir name mDescription flowsFrom workbook = do
    databases <- liftIO (readTVarIO (dmAvailableDbs dbManager))
    candidates <- liftIO $ traverse (\(db, cfg) -> (,) db <$> masterDataOf cfg) (M.toList databases)
    table <- either (failWith err400) pure (readFactorTable workbook)
    let flowsAt :: FilePath -> IO (Either Text [MasterFlow])
        flowsAt path = either unopened (either (Left . T.pack) checkMasterFlows . parseElementaryExchanges) <$> try (BS.readFile path)

        unopened :: IOException -> Either Text [MasterFlow]
        unopened = Left . T.pack . show

        listOf :: Text -> FilePath -> IO MasterList
        listOf db path = MasterList db <$> flowsAt path
    own <-
        either (failWith err400) pure =<< case flowsFrom of
            Just db -> liftIO $ either (pure . Left) (fmap onlyList . listOf db) (namedMasterData db candidates)
            Nothing -> liftIO $ ownMasterData (tableRelease workbook) table <$> sequence [listOf db path | (db, Just path) <- candidates]
    (families, dropped) <- either (failWith err400) pure (familyCollections (omFlows own) table)
    let named = [(name <> " · " <> family, collection) | (family, collection) <- families]
        dirOf collectionName = uploadsDir </> T.unpack (slugify collectionName)
    -- Two families whose names differ only in punctuation would share one folder.
    case repeated (map (slugify . fst) named) of
        [] -> pure ()
        clashing -> failWith err400 ("Several families of this table would be stored under the same folder: " <> T.intercalate ", " clashing <> ".")
    available <- liftIO (readTVarIO (dmAvailableMethods dbManager))
    taken <- liftIO $ filterM (\(n, _) -> (M.member n available ||) <$> System.Directory.doesPathExist (dirOf n)) named
    unless (null taken) $
        failWith err409 ("These method collections already exist: " <> T.intercalate ", " (map fst taken) <> ". Delete them, or upload under another name.")
    written <- either (failWith err400) pure (traverse (\(n, c) -> (,,) n c . fst <$> serializeColumnarMethodCSV c) named)
    added <- liftIO addedNow
    liftIO $ forM_ written $ \(n, _, bytes) -> do
        let dir = dirOf n
        System.Directory.createDirectoryIfMissing True dir
        BS.writeFile (dir </> "methods.csv") bytes
        registerUploadedMethod dbManager n mDescription ColumnarCSV dir dir added
    pure
        UploadResponse
            { uprSuccess = True
            , uprMessage = "Method families uploaded, with the units and CAS numbers of " <> T.intercalate ". " (omDatabase own : omUnused own)
            , uprSlug = Nothing
            , uprFormat = Just (formatToText ColumnarCSV)
            , uprFamilies = [UploadedFamily n (slugify n) (sum (map (length . methodFactors) (mcMethods c))) | (n, c, _) <- written]
            , uprDropped = Just (DroppedFactors (dropCount dropped) (dropExamples dropped))
            }

{- | Where a database keeps its EcoSpold 2 master data, if it does: in a
@MasterData@ directory within the directory it names, or beside it.
-}
masterDataOf :: DatabaseConfig -> IO (Maybe FilePath)
masterDataOf cfg = firstExisting [dir </> "MasterData" </> "ElementaryExchanges.xml" | dir <- [dcPath cfg, takeDirectory (dcPath cfg)]]
  where
    firstExisting [] = pure Nothing
    firstExisting (p : rest) = System.Directory.doesFileExist p >>= \found -> if found then pure (Just p) else firstExisting rest

-- | The master data of the database a caller names, whatever it defines.
namedMasterData :: Text -> [(Text, Maybe FilePath)] -> Either Text FilePath
namedMasterData db candidates = case lookup db candidates of
    Nothing -> Left ("No database is named " <> db <> "." <> offered)
    Just Nothing -> Left (db <> " has no EcoSpold 2 master data (MasterData/ElementaryExchanges.xml)." <> offered)
    Just (Just path) -> Right path
  where
    withMasterData :: [Text]
    withMasterData = [name | (name, Just _) <- candidates]

    offered :: Text
    offered = if null withMasterData then "" else " Databases with EcoSpold 2 master data: " <> T.intercalate ", " withMasterData <> "."

-- | The flows a database's master data defines, or why it gives none.
data MasterList = MasterList
    { mlDatabase :: !Text
    , mlFlows :: !(Either Text [MasterFlow])
    }

-- | The database a table takes its units and CAS numbers from.
data OwnMasterData = OwnMasterData
    { omDatabase :: !Text
    , omFlows :: ![MasterFlow]
    , omUnused :: ![Text]
    -- ^ The databases that could not be considered, each with the reason.
    }

onlyList :: MasterList -> Either Text OwnMasterData
onlyList list = case mlFlows list of
    Left _ -> Left (T.concat (unusedLists [list]))
    Right flows -> Right (OwnMasterData (mlDatabase list) flows [])

unusedLists :: [MasterList] -> [Text]
unusedLists lists = [db <> " could not be used: " <> reason | MasterList db (Left reason) <- lists]

-- | A database's master data held against the flows of one table.
data Candidate = Candidate
    { cdDatabase :: !Text
    , cdFlows :: ![MasterFlow]
    , cdStated :: !(M.Map (Text, Text, Text) FlowIdentity)
    , cdMissing :: ![Text]
    }

{- | The database a table of factors was made for: the one whose master data
defines every flow the table names. No EcoSpold 2 file says which release of
its database it belongs to, but a release adds and withdraws flows, so another
one's list falls short.

Several can define them all: two system models of a release, or a custom export
that lacks the CAS numbers the release gives. When they agree on these flows
the one that gives most CAS numbers is taken; when they do not, only the caller
can tell which is right.

A list that falls short is refused rather than used, since each flow it lacks
would lose its factors and score zero.
-}
ownMasterData :: Maybe Text -> FactorTable -> [MasterList] -> Either Text OwnMasterData
ownMasterData release table lists = case sortOn (Down . casNumbers) (filter (null . cdMissing) candidates) of
    [] -> refuse (needed : nearest)
    own : others -> case [(cdDatabase other, flows) | other <- others, flows@(_ : _) <- [contradictedFlows (cdStated own) (cdStated other)]] of
        [] -> Right (OwnMasterData (cdDatabase own) (cdFlows own) (unusedLists lists))
        (other, flows) : _ ->
            refuse [cdDatabase own <> " and " <> other <> " both fit this table but differ on " <> T.intercalate ", " (take 3 flows) <> ". Keep only the one it was made for."]
  where
    candidates :: [Candidate]
    candidates = [Candidate db flows stated (missingFlows table stated) | MasterList db (Right flows) <- lists, let stated = statedFlows table flows]

    casNumbers :: Candidate -> Int
    casNumbers = M.size . M.mapMaybe stCas . cdStated

    refuse :: [Text] -> Either Text OwnMasterData
    refuse reasons = Left (T.unwords (reasons <> map (<> ".") (unusedLists lists)))

    needed :: Text
    needed = case release of
        Just r -> "This table needs the database of release " <> r <> ": upload its EcoSpold 2 archive first."
        Nothing -> "This table needs the EcoSpold 2 database it was made for: upload it first."

    nearest :: [Text]
    nearest = case sortOn (length . cdMissing) candidates of
        near : _ -> ["The nearest here, " <> cdDatabase near <> ", lacks " <> T.pack (show (length (cdMissing near))) <> " of its flows."]
        [] -> []

-- | Remove a directory and what it holds, whatever is left of it.
removeTreeQuietly :: FilePath -> IO ()
removeTreeQuietly p = void (try (System.Directory.removeDirectoryRecursive p) :: IO (Either SomeException ()))

-- | Delete an uploaded method collection
deleteMethodHandler :: Text -> AppM ActivateResponse
deleteMethodHandler name = do
    dbManager <- asks aeDbManager
    simpleAction (removeMethodCollection dbManager name) ("Deleted method collection: " <> name)

{- | Refuse the caller when this instance is configured read-only.

Every operation that changes state shared by all callers of the server calls
this first. The refusal is a 403 rather than a silent no-op so a client can
tell the difference between "done" and "not allowed here".
-}
guardMutation :: AppM ()
guardMutation = do
    hosting <- asks aeHostingConfig
    when (isReadOnly (hostingReadOnly hosting)) $
        throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 (readOnlyRefusalFor hosting))}

{- | Common pattern: run an IO action that returns Either Text (), a failure
answered as a 400 with its sentence.

Every caller performs a state change, so the read-only guard lives here rather
than being repeated at each of them.
-}
simpleAction :: IO (Either Text ()) -> Text -> AppM ActivateResponse
simpleAction action successMsg = do
    guardMutation
    ioEither400 action
    pure (ActivateResponse True successMsg Nothing)

{- | @ioEither400 m@ runs an IO action that returns @Either Text a@; on
@Left@ throws a 400 with the message body, on @Right@ propagates. Used
to compress the @do result <- liftIO ...; case result of Left … Right …@
ladder that recurs across every handler returning a typed payload.
-}
ioEither400 :: IO (Either Text a) -> AppM a
ioEither400 action = do
    result <- liftIO action
    case result of
        Left err -> throwError err400{errBody = BSL.fromStrict $ T.encodeUtf8 err}
        Right v -> return v

--------------------------------------------------------------------------------
-- Reference Data Handlers (flow synonyms, compartment mappings, units)
--------------------------------------------------------------------------------

-- | Which kind of reference data we're operating on
data RefDataKind = FlowSynonyms | CompartmentMappings | UnitDefs

-- | Dispatch to the right Manager functions based on kind
rdOps ::
    RefDataKind ->
    ( DatabaseManager -> IO [RefDataStatus]
    , DatabaseManager -> Text -> IO (Either Text ())
    , DatabaseManager -> Text -> IO (Either Text ())
    , DatabaseManager -> RefDataConfig -> IO ()
    , DatabaseManager -> Text -> IO (Either Text ())
    , IO FilePath -- where uploads go
    )
rdOps FlowSynonyms =
    (listFlowSynonyms, loadFlowSynonyms, unloadFlowSynonyms, addFlowSynonyms, removeFlowSynonyms, flowSynonymsUploadsDir)
rdOps CompartmentMappings =
    (listCompartmentMappings, loadCompartmentMappings, unloadCompartmentMappings, addCompartmentMappings, removeCompartmentMappings, compartmentMappingsUploadsDir)
rdOps UnitDefs =
    (listUnitDefs, loadUnitDefs, unloadUnitDefs, addUnitDefs, removeUnitDefs, unitDefsUploadsDir)

convertRefDataStatus :: RefDataStatus -> RefDataStatusAPI
convertRefDataStatus s =
    RefDataStatusAPI
        { rdaName = rdsName s
        , rdaDisplayName = rdsDisplayName s
        , rdaDescription = rdsDescription s
        , rdaStatus = case rdsStatus s of Loaded -> "loaded"; _ -> "unloaded"
        , rdaIsUploaded = rdsIsUploaded s
        , rdaIsAuto = rdsIsAuto s
        , rdaEntryCount = rdsEntryCount s
        , rdaAdded = addedText <$> rdsAdded s
        }

listRefData :: RefDataKind -> AppM RefDataListResponse
listRefData kind = do
    dbManager <- asks aeDbManager
    let (listFn, _, _, _, _, _) = rdOps kind
    statuses <- liftIO $ listFn dbManager
    return $ RefDataListResponse (map convertRefDataStatus statuses)

loadRefData :: RefDataKind -> Text -> AppM ActivateResponse
loadRefData kind name = do
    dbManager <- asks aeDbManager
    let (_, loadFn, _, _, _, _) = rdOps kind
    simpleAction (loadFn dbManager name) ("Loaded: " <> name)

unloadRefData :: RefDataKind -> Text -> AppM ActivateResponse
unloadRefData kind name = do
    dbManager <- asks aeDbManager
    let (_, _, unloadFn, _, _, _) = rdOps kind
    simpleAction (unloadFn dbManager name) ("Unloaded: " <> name)

deleteRefData :: RefDataKind -> Text -> AppM ActivateResponse
deleteRefData kind name = do
    dbManager <- asks aeDbManager
    let (_, _, _, _, removeFn, _) = rdOps kind
    simpleAction (removeFn dbManager name) ("Deleted: " <> name)

uploadRefData :: RefDataKind -> Maybe Text -> Maybe Text -> SourceIO UploadChunk -> AppM UploadResponse
uploadRefData kind mName mDesc src =
    withStreamedUpload mName mDesc src $ \name mDescription upload -> do
        dbManager <- asks aeDbManager
        let (listFn, _, _, addFn, _, uploadsDirOf) = rdOps kind
            slug = slugify name
        when (T.null slug) $
            failWith err400 ("Invalid table name (no usable characters): " <> name)
        uploadsDir <- liftIO uploadsDirOf
        let uploadDir = uploadsDir </> T.unpack slug
            csvPath = uploadDir </> "data.csv"
        -- Compared by folder: two names can share one.
        holding <- liftIO $ find ((== slug) . slugify . rdsName) <$> listFn dbManager
        forM_ holding $ \table ->
            failWith err409 ("The table " <> rdsName table <> " already has this name or its folder. Delete it, or upload under another name.")
        csvBytes <- liftIO (BSL.readFile upload)
        added <- liftIO addedNow
        liftIO $ do
            System.Directory.createDirectoryIfMissing True uploadDir
            BSL.writeFile csvPath csvBytes
            UploadedDB.writeTableMeta uploadDir UploadedDB.TableMeta{UploadedDB.tmDisplayName = Just name, UploadedDB.tmDescription = mDescription, UploadedDB.tmAdded = Just added, UploadedDB.tmAtStart = Just UploadedDB.LeaveAtStart}
        let rd =
                RefDataConfig
                    { rdName = name
                    , rdSource = FromFile csvPath
                    , rdActive = False
                    , rdIsUploaded = True
                    , rdIsAuto = False
                    , rdDescription = mDescription
                    , rdAdded = Just added
                    }
        liftIO $ addFn dbManager rd
        return $ UploadResponse True "Uploaded successfully" (Just name) Nothing [] Nothing

getFlowSynonymGroupsHandler :: Text -> AppM SynonymGroupsResponse
getFlowSynonymGroupsHandler name = do
    dbManager <- asks aeDbManager
    result <- liftIO $ getFlowSynonymGroups dbManager name
    case result of
        Left err -> throwError $ err404{errBody = BSL.fromStrict $ T.encodeUtf8 err}
        Right groups -> return $ SynonymGroupsResponse groups

downloadRefDataHandler :: RefDataKind -> Text -> AppM (Headers '[Header "Content-Disposition" Text] BinaryContent)
downloadRefDataHandler kind name = do
    content <- refDataSource kind name
    let disposition = "attachment; filename=\"" <> name <> ".csv\""
    return $ addHeader disposition (BinaryContent content)

-- | A reference table's rows as its CSV says them, loaded or not.
refDataRowsHandler :: RefDataKind -> Text -> AppM RefDataRowsResponse
refDataRowsHandler kind name = do
    content <- refDataSource kind name
    either (\err -> throwError err422{errBody = BSL.fromStrict (T.encodeUtf8 err)}) pure (refDataRows content)

{- | The header and rows of a reference CSV, all as wide as the widest of
them: a short row ends in empty cells (the compartments' @kind@ column is
optional), and a row wider than its header widens the header with empty
titles, since the synonym and compartment loaders never compare a row to the
header and take such a table.
-}
refDataRows :: BSL.ByteString -> Either Text RefDataRowsResponse
refDataRows content =
    either (Left . ("CSV parse error: " <>) . T.pack) (Right . table . V.toList) (Csv.decode Csv.NoHeader content)
  where
    table :: [[Text]] -> RefDataRowsResponse
    table [] = RefDataRowsResponse [] []
    table (header : rows) = RefDataRowsResponse (fitTo header) (map fitTo rows)
      where
        width = foldr (max . length) 0 (header : rows)
        fitTo :: [Text] -> [Text]
        fitTo cells = cells <> replicate (width - length cells) ""

-- | The CSV a reference table was read from, the built-in one included.
refDataSource :: RefDataKind -> Text -> AppM BSL.ByteString
refDataSource kind name = do
    dbManager <- asks aeDbManager
    let tvar = case kind of
            FlowSynonyms -> dmAvailableFlowSyns dbManager
            CompartmentMappings -> dmAvailableCompMaps dbManager
            UnitDefs -> dmAvailableUnitDefs dbManager
    available <- liftIO $ readTVarIO tvar
    case M.lookup name available of
        Nothing -> throwError $ err404{errBody = "Not found"}
        Just rd ->
            liftIO (readRefDataSource (rdSource rd))
                >>= either (const (throwError err404{errBody = "CSV file not found"})) pure

-- | The flow an explanation is about, as the cascade sees it.
explainedFlowAPI :: Database -> BiosphereFlow -> ExplainedFlowAPI
explainedFlowAPI db flow =
    ExplainedFlowAPI
        { eflId = UUID.toText (bfId flow)
        , eflName = bfName flow
        , eflUnit = getUnitNameForBioFlow (dbUnits db) flow
        , eflCategory = bfCompartmentName flow
        , eflCompartment = bfCompartmentSub flow
        , eflCas = statedCas (bfCAS flow)
        }

{- | Project an explanation onto the wire. One encoder for both surfaces: the
sentences come from the engine, the structured fields carry the same decision
in a form a client can compare or link on.
-}
explainCFToAPI :: Database -> Method -> BiosphereFlow -> Explain.CFExplanation -> ExplainCFResult
explainCFToAPI db method flow explanation =
    ExplainCFResult
        { ecrMethodId = methodId method
        , ecrMethod = methodName method
        , ecrMethodUnit = methodUnit method
        , ecrFlow = explainedFlowAPI db flow
        , ecrOutcome = Explain.outcomeName resolution
        , ecrExplanation = Explain.renderExplanation explanation
        , ecrMatch = matchAPI resolution
        , ecrStepsTried = map stepAPI (Explain.ceTrail explanation)
        , ecrRegionalFactorCount = length (Explain.cePlaced explanation)
        }
  where
    resolution = Explain.ceResolution explanation

    matchAPI = \case
        Explain.Uncharacterized -> Nothing
        Explain.Characterized m bridge -> Just (baseMatch m){emaUnitConversion = Just (Explain.bridgeName bridge)}
        Explain.ConversionRefused m reason -> Just (baseMatch m){emaRefusal = Just (Explain.refusalName reason)}

    baseMatch m =
        let CF value (CFUnit unit) = Explain.cmCF m
            provenance = Explain.cmProvenance m
         in ExplainedMatchAPI
                { emaRung = Explain.rungName (Explain.cmRung m)
                , emaCfValue = value
                , emaCfUnit = unit
                , emaMethodFlowName = mcfFlowName (bpSource provenance)
                , emaMethodCas = statedCas (mcfCAS (bpSource provenance))
                , emaMatchStrategy = provenanceStrategyText provenance
                , emaUnitConversion = Nothing
                , emaRefusal = Nothing
                }

    stepAPI step =
        ExplainedStepAPI
            { estRung = Explain.rungName (Explain.stRung step)
            , estResult = Explain.stepName (Explain.stResult step)
            , estVeto = Nothing
            }
