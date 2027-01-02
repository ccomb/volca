{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}

module API.Types.Database where

import API.JsonOptions (Stripped (..), parseClosed, stripLowerPrefix)
import API.Types.Activity (ParameterValue)
import API.Types.Authoring (ActivityWriteRequest, ActivityWriteResponse)
import Control.Lens ((&), (?~))
import Data.Aeson
import Data.Char (toLower)
import Data.JournalFile (Source)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.OpenApi (NamedSchema (..), ToSchema (..), declareSchemaRef, fromAesonOptions, genericDeclareNamedSchema, oneOf)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Database.Arrival (Arrival)
import Database.Crate (PackageOriginal)
import GHC.Generics
import ILCD.Declarations (Declarations)
import Types (
    AllocationProperty,
    BlockerReason (..),
    CopiedFrom,
    Licence,
    ModelTitle,
    Modification,
    Release (..),
    Severity,
 )

-- | One change made to a database, oldest first, in the words its reader uses.
data DatabaseHistoryEntry = DatabaseHistoryEntry
    { dheAt :: Text
    , dheDatabase :: Text
    -- ^ The database the change was made on: this one, or the parent it is divided from
    , dheBy :: Maybe Text
    -- ^ The public name of the account that made it; absent when the engine was not told
    , dheVia :: Maybe Text
    -- ^ The surface it came through, "mcp" or "http"; absent on a line older than the record of it
    , dheNote :: Maybe Text
    -- ^ Why, in its author's words; absent when they gave no reason
    , dheSource :: Maybe Source
    -- ^ Where its figures come from, as its author cited them
    , dheSummary :: Text
    , dheDetails :: [Text]
    -- ^ Each line the change touched, with its value before when it was kept
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DatabaseHistoryEntry)

-- | Reference data list response (flow synonyms, compartment mappings, units)
newtype RefDataListResponse = RefDataListResponse
    { rdlItems :: [RefDataStatusAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RefDataListResponse)

-- | Reference data status for API responses
data RefDataStatusAPI = RefDataStatusAPI
    { rdaName :: Text
    , rdaDisplayName :: Text
    , rdaDescription :: Maybe Text
    , rdaStatus :: Text -- "loaded" | "unloaded"
    , rdaIsUploaded :: Bool
    , rdaIsAuto :: Bool
    , rdaEntryCount :: Int
    , rdaAdded :: Maybe Text -- When an upload made it, as 2026-10-28T13:30:59Z (UTC, to the second); none for a built-in or extracted table
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RefDataStatusAPI)

-- | Synonym groups response
newtype SynonymGroupsResponse = SynonymGroupsResponse
    { sgrGroups :: [[Text]]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SynonymGroupsResponse)

-- | A reference table as its CSV says it: the header, then rows as wide as it.
data RefDataRowsResponse = RefDataRowsResponse
    { rdrHeader :: [Text]
    , rdrRows :: [[Text]]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RefDataRowsResponse)

-- | A place of the engine's own table: the code a process is located with, and its name.
data GeographyAPI = GeographyAPI
    { geoCode :: Text
    , geoName :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped GeographyAPI)

-- | Database list response
newtype DatabaseListResponse = DatabaseListResponse
    { dlrDatabases :: [DatabaseStatusAPI] -- All available databases
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DatabaseListResponse)

-- | Database status for API responses
data DatabaseStatusAPI = DatabaseStatusAPI
    { dsaName :: Text -- Internal identifier (slug)
    , dsaDisplayName :: Text -- Human-readable name for UI
    , dsaDescription :: Maybe Text
    , dsaLoadAtStartup :: Bool -- Configured to load at startup
    , dsaStatus :: Text -- "unloaded" | "partially_linked" | "loaded"
    , dsaIsUploaded :: Bool -- True if path starts with "uploads/"
    , dsaPath :: Text -- Data path
    , dsaFormat :: Maybe Text -- Database format (EcoSpold 2, EcoSpold 1, SimaPro CSV)
    , dsaActivityCount :: Int -- Number of activities (0 if unloaded)
    , dsaDependsOn :: [Text] -- Names of databases this one depends on (for cross-DB linking)
    , dsaAllocation :: Text
    {- ^ The key its multi-output blocks were divided under: @declared@, @dry
    mass@, @wet mass@, @price@, or @none@ for a block kept whole. On the wire because a reader looking at a column of
    shares has no other way to tell whether the source stated them or a
    property recomputed them, and a column headed @declared@ over recomputed
    shares says something untrue.
    -}
    , dsaSystemModel :: Maybe ModelTitle -- The system model a child was divided by; its default is dsaAllocation
    , dsaSource :: Maybe Text -- The database whose files it reads, when it owns none (a copy, or the parent of a child)
    , dsaLicence :: Licence -- What it is served under, its source's for a copy
    , dsaCopiedFrom :: Maybe [CopiedFrom]
    {- ^ The databases its variants were made from, each with its licence: the
    one it has today, or the one recorded when it is gone. None until the
    database is loaded, which is when its files are read.
    -}
    , dsaSharingRefusal :: Maybe Text
    {- ^ Why a licence keeps it from being exported or packaged: its own, or
    that of a database of @copiedFrom@. None when nothing does, and what an
    unloaded database holds of others is not known.
    -}
    , dsaRelease :: Maybe Release -- Which published database it is, as its owner declared
    , dsaModification :: Modification -- How its data differs from the files it reads
    , dsaPackageRefusal :: Maybe Text
    {- ^ Why the database has no package for another Volca (@POST /db/{name}/package@):
    the engine's configuration declares it, it is divided by a system model,
    or its files are not on the engine's disk. None when it has one.
    -}
    , dsaPackageItsFiles :: Bool
    {- ^ Whether the package always carries the files the database was uploaded
    with, which are its own. False when it replays on the files of another
    database (@packageOriginal@), on nothing, and when there is no package.
    -}
    , dsaPackageOriginal :: Maybe PackageOriginal
    {- ^ The original the database's package replays on: its name, the name it
    is shown by, and why its files cannot travel in the package
    (@?original@), when they cannot. None when the package replays on nothing
    and when there is no package.
    -}
    , dsaAdded :: Maybe Text
    {- ^ When the engine made it, as @2026-10-28T13:30:59Z@ (UTC, to the
    second, so the text sorts in the order of time). None for a database the
    configuration declares and for one made before the engine kept the
    moment: it is not guessed from the age of a file, which every edit renews.
    -}
    , dsaArrival :: Maybe Arrival
    {- ^ For a database imported from a work package: each database the
    package asked for (its name where it was packaged, and its release when
    declared) and the one of this engine that stands for it, the original
    whose files its journal replays on apart. None for a database made here.
    -}
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DatabaseStatusAPI)

{- | Response for database activation. A failure is an HTTP error, so
@arSuccess@ is always true: it stays on the wire for clients that still read
it, until 0.16.0.
-}
data ActivateResponse = ActivateResponse
    { arSuccess :: Bool
    , arMessage :: Text
    , arDatabase :: Maybe DatabaseStatusAPI
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ActivateResponse)

{- | What @GET /api/v1/hosting@ answers: the hosting limits a client may want
to explain before running into them. One type rather than an inline object so
the wire shape has a name a golden test can pin. Keys are written by hand
because this endpoint's wire is snake_case.
-}
data HostingInfo = HostingInfo
    { hiIsHosted :: Bool
    , hiMaxUploads :: Int
    , hiMaxUploadMb :: Int
    , hiMaxLoadedUploads :: Int
    , hiApiAccess :: Bool
    , hiReadOnly :: Bool
    , hiReadOnlyMessage :: Text
    , hiUpgradeUpload :: Text
    , hiUpgradeApi :: Text
    , hiUpgradeVmSize :: Text
    , hiMaxBatchActivities :: Maybe Int -- null when there is no limit
    , hiMaxTopFlows :: Maybe Int
    }
    deriving (Show, Eq, Generic)

instance ToJSON HostingInfo where
    toJSON hi =
        object
            [ "is_hosted" .= hiIsHosted hi
            , "max_uploads" .= hiMaxUploads hi
            , "max_upload_mb" .= hiMaxUploadMb hi
            , "max_loaded_uploads" .= hiMaxLoadedUploads hi
            , "api_access" .= hiApiAccess hi
            , "read_only" .= hiReadOnly hi
            , "read_only_message" .= hiReadOnlyMessage hi
            , "upgrade_upload" .= hiUpgradeUpload hi
            , "upgrade_api" .= hiUpgradeApi hi
            , "upgrade_vm_size" .= hiUpgradeVmSize hi
            , "max_batch_activities" .= hiMaxBatchActivities hi
            , "max_top_flows" .= hiMaxTopFlows hi
            ]

{- | Response for the re-link endpoint: fresh cross-DB link stats after a
second-pass linking against the currently-loaded databases.
-}
data RelinkResponse = RelinkResponse
    { rrDbName :: Text
    , rrUnresolvedBefore :: Int
    , rrUnresolvedAfter :: Int
    , rrCrossDBLinks :: Int
    , rrDependsOn :: [Text]
    , rrKept :: [Text]
    {- ^ Suppliers of the process model that the mapping names and does not
    move: one found once is found again by its identifier alone, and changed
    in @suppliers.csv@.
    -}
    , rrElsewhere :: [SupplierElsewhere]
    -- ^ Suppliers of the process model found in another database than the one recorded, whose amounts may differ
    , rrSeveral :: [SupplierInSeveral]
    -- ^ Suppliers of the process model that several databases hold and the one recorded does not: none is linked
    , rrLost :: [Text]
    -- ^ Suppliers of the process model that no database holds any more
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RelinkResponse)

-- | A row of @suppliers.csv@ whose process another database than the one recorded holds.
data SupplierElsewhere = SupplierElsewhere
    { selSupplier :: Text
    , selDatabase :: Text
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierElsewhere)

-- | A row of @suppliers.csv@ whose process several databases hold, the one recorded not among them.
data SupplierInSeveral = SupplierInSeveral
    { sisSupplier :: Text
    , sisDatabases :: [Text]
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SupplierInSeveral)

{- | Request body for the relink endpoint. Both fields absent (an empty @{}@
body) means a plain relink – re-resolve links within the existing pin. Both
present switches to mapping mode: relink against @rmrDepDb@ using the inline
supplier-alias CSV in @rmrMappingCsv@ (sent inline so the client can
forward a local file without the server needing filesystem access). Supplying
exactly one is rejected – they are only meaningful together.
-}
data RelinkRequest = RelinkRequest
    { rmrDepDb :: Maybe Text
    -- ^ Dependency database to link against (must be a declared dependency)
    , rmrMappingCsv :: Maybe Text
    -- ^ Mapping CSV content (header row + source/target columns, see "Database.RelinkMapping")
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped RelinkRequest)

{- | One consuming process of a supplier-gap entry. A process of several products
is one consumer: its bare identifier, and its products separated by commas.
-}
data GapConsumerAPI = GapConsumerAPI
    { gcaProcessId :: Text
    , gcaActivityName :: Text
    , gcaProductName :: Text
    , gcaLocation :: Text
    , gcaEdges :: Int
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped GapConsumerAPI)

{- | One supplier gap, aggregated per (product name, supplier activity,
location, unit) so @demandSum@ never mixes units, and per supplier where one was
recorded: two suppliers of one product make two gaps, which nothing here tells
apart but their consumers. @supplierActivity@ is the activity the demands
named, @null@ where they named none by name.
@reasons@ carries every stable blocker code the request was refused under ('Types.blockerReason'), plus
@dangling_source_identity@ for inputs whose named source activity no dependency
ships, @supplier_lost@ for a supplier that was found once and that no database
holds any more, with the database it was found in, and @unlinked_waste_input@
for treatment-side waste inputs with no internal producer. @reason@ and @detail@ are the first of them, kept so a client
written before @reasons@ still decodes; what they answer moves all the same, and
they cannot be made not to. @reason@ used to name whichever blocker the linking
runs merged first and now names the most demanded, and @detail@ is left out
where the refusals under one code disagree on it, having carried one of them
before. A product refused two ways is the ordinary case: read @reasons@.
-}
data GapEntryAPI = GapEntryAPI
    { gaeName :: Text
    , gaeSupplierActivity :: Maybe Text
    , gaeLocation :: Text
    , gaeUnit :: Text
    , gaeReasons :: [BlockerReason]
    , gaeReason :: Text
    , gaeDetail :: Maybe Text
    , gaeEdges :: Int
    , gaeConsumers :: Int
    , gaeDemandSum :: Double
    , gaeTopConsumers :: [GapConsumerAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped GapEntryAPI)

{- | Supplier-gap report of a database: everything still unsupplied after
internal resolution and cross-DB linking, aggregated and ranked by demanding
edges – the work list for switching or completing a background dependency.
-}
data GapReportAPI = GapReportAPI
    { graDbName :: Text
    , graTotalInputs :: Int
    , graInternalLinks :: Int
    , graCrossDBLinks :: Int
    , graUnresolvedEdges :: Int
    , graUnresolvedProducts :: Int
    , graCompleteness :: Double
    , graGaps :: [GapEntryAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped GapReportAPI)

-- | One dataset-soundness finding: where it was found, and what is wrong.
data QualityOffenderAPI = QualityOffenderAPI
    { qoaSeverity :: Severity
    , qoaProcessId :: Text -- "activityUUID_productUUID" – usable as API process_id
    , qoaActivityName :: Text
    , qoaLocation :: Text
    , qoaProductName :: Maybe Text
    , qoaDetail :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped QualityOffenderAPI)

{- | One check of the quality report. @offenderCount@ always covers the whole
finding list, so a list capped by @limit@ stays countable – never a silent cap.
@applicable@ is 'False' when the database carries nothing the check could judge,
which is not the same as passing it.
-}
data QualityCheckAPI = QualityCheckAPI
    { qcaApplicable :: Bool
    , qcaOffenderCount :: Int
    , qcaOffenders :: [QualityOffenderAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped QualityCheckAPI)

{- | Dataset-soundness report of a database: the structural defects a score
can't reveal, one named field per check. The methodological counterpart of
'GapReportAPI', which reports what a database is missing rather than what is
malformed in it.
-}
data QualityReportAPI = QualityReportAPI
    { qraDbName :: Text
    , qraProcessCount :: Int
    , qraReferenceProduct :: QualityCheckAPI
    , qraAllocationSums :: QualityCheckAPI
    , qraDuplicateActivities :: QualityCheckAPI
    , qraDuplicateProducts :: QualityCheckAPI
    , qraSuspiciousAmounts :: QualityCheckAPI
    , qraMissingMetadata :: QualityCheckAPI
    , qraUndeclaredGeography :: QualityCheckAPI
    , qraFormulaConsistency :: QualityCheckAPI
    , qraTruncatedNameCollisions :: QualityCheckAPI
    , qraMissingPedigree :: QualityCheckAPI
    , qraUnconsumedProducts :: QualityCheckAPI
    , qraUnsuppliedInputs :: QualityCheckAPI
    , qraObsoleteInputs :: QualityCheckAPI
    , qraLandTransformationBalance :: QualityCheckAPI
    , qraOxygenDemandOrder :: QualityCheckAPI
    , qraInvalidCas :: QualityCheckAPI
    , qraResourcesWithoutSubcompartment :: QualityCheckAPI
    , qraAllocationOutOfRange :: QualityCheckAPI
    , qraUnallocated :: QualityCheckAPI
    , qraUnmeasurableAmounts :: QualityCheckAPI
    , qraWaterBalance :: QualityCheckAPI
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped QualityReportAPI)

{- | Computed-checks report of a loaded database: what the data computes,
judged against the catalogue's own norms. Same check and offender shape as
'QualityReportAPI', so consumers render both reports alike; a separate
report because these checks need matrices and a method collection, which
the structural report deliberately does not.
-}
data ComputedQualityReportAPI = ComputedQualityReportAPI
    { cqaDbName :: Text
    , cqaCollection :: Text
    , cqaProcessCount :: Int
    , cqaScoreOutliers :: QualityCheckAPI
    , cqaZeroScores :: QualityCheckAPI
    , cqaNegativeScores :: QualityCheckAPI
    , cqaUnsolvable :: QualityCheckAPI
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ComputedQualityReportAPI)

-- | One database flow a method scores only through a name bridge.
data BridgedFlowAPI = BridgedFlowAPI
    { cvfFlowName :: Text
    , cvfStrategy :: Text -- how the match was reached: 'Method.Mapping.strategyToText'
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped BridgedFlowAPI)

{- | The database flows that bridge to one factor. @methodName@ is the name the
method carries for the substance – the name each bridged flow should be renamed
to for the database to score in an exact-name tool.
-}
data BridgeGroupAPI = BridgeGroupAPI
    { cvgCas :: Maybe Text
    , cvgMethodName :: Text
    , cvgBridgedFlows :: [BridgedFlowAPI]
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped BridgeGroupAPI)

{- | One collection's coverage of the database. @characterizedFlows@ of
@totalFlows@ is the honest reach; @bridgeGroups@ is the subset reached only
through a bridge (empty means every scored flow matches by its exact name).
@bridgeGroupCount@ always covers the whole list, so a list capped by @limit@
stays countable – never a silent cap.
-}
data CollectionBridgesAPI = CollectionBridgesAPI
    { cvcCollection :: Text
    , cvcTotalFlows :: Int
    , cvcCharacterizedFlows :: Int
    , cvcBridgeGroupCount :: Int
    , cvcBridgeGroups :: [BridgeGroupAPI]
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CollectionBridgesAPI)

{- | Characterization-coverage report of a database against the loaded method
collections: the flows each collection scores only through a synonym/CAS bridge,
which an exact-name consumer would score as zero. One entry
per loaded collection, so two method versions can be compared side by side.
-}
data CoverageReportAPI = CoverageReportAPI
    { cvrDbName :: Text
    , cvrCollections :: [CollectionBridgesAPI]
    }
    deriving (Eq, Show, Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped CoverageReportAPI)

-- | Result of auto-loading a single dependency
data DepLoadResult
    = DepLoaded {dlrName :: Text}
    | DepLoadFailed {dlfName :: Text, dlfError :: Text}
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DepLoadResult)

{- | What a derivation makes: a parent of a database read from its files
(@parent: true@), or a child of a parent divided by a system model, given as
the text of its TOML file (@systemModel@). Exactly one of the two.
-}
data DeriveRequest = DeriveRequest
    { drParent :: Maybe Bool
    , drSystemModel :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DeriveRequest)

{- | What a database of one's own is created with: the loaded databases its
processes take their suppliers from (@depends@), possibly none, and the first
processes to write in it (@write@), if any. The database is not created when
one of them is refused.
-}
data CreateRequest = CreateRequest
    { crDepends :: [Text]
    , crWrite :: Maybe ActivityWriteRequest
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped CreateRequest)

-- Closed: a misspelt @write@ would be read as absent, and the database created empty.
instance FromJSON CreateRequest where
    parseJSON = parseClosed

{- | A child's system model: its file as written, each exception with the
processes of the parent it takes, each substitution with the processes it
names, and each method parameter with the processes it moves, so a reader can
check a rule took what its reason says.
-}
data SystemModelAPI = SystemModelAPI
    { smaText :: Text
    , smaExceptions :: [ModelExceptionAPI]
    , smaSubstitutions :: [ModelSubstitutionAPI]
    , smaParameters :: [ModelParameterAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SystemModelAPI)

data ModelExceptionAPI = ModelExceptionAPI
    { meaKey :: AllocationProperty
    , meaReason :: Text
    , meaProcesses :: [TakenProcessAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ModelExceptionAPI)

-- | A process of the parent an exception takes: its activity and its name.
data TakenProcessAPI = TakenProcessAPI
    { tpaActivity :: Text
    , tpaName :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped TakenProcessAPI)

{- | An input parameter of the parent's processes a model sets, its value, why,
and the processes of the parent whose amounts it moves: by their process
identifier, since a block and a process of one product may share an activity.
-}
data ModelParameterAPI = ModelParameterAPI
    { mpaName :: Text
    , mpaValue :: Double
    , mpaReason :: Text
    , mpaProcesses :: [TakenProcessAPI]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ModelParameterAPI)

{- | A coproduct a model substitutes rather than divides, named: its block and
product, the process of the parent it displaces and that process's product,
how much of that product one unit of the coproduct displaces, and why.
-}
data ModelSubstitutionAPI = ModelSubstitutionAPI
    { msaCoproduct :: Text
    , msaBlock :: Text
    , msaCoproductName :: Text
    , msaReplaces :: Text
    , msaReplacedProcess :: Text
    , msaReplacedProduct :: Text
    , msaRatio :: Double
    , msaReason :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ModelSubstitutionAPI)

{- | Where one process of a child comes from, as its delivery sheet says: the
parent's process it was cut from, in the parent named by its slug and the name
it is shown under; its share, absent for a block left whole; and the rule.
-}
data ProcessDivisionAPI = ProcessDivisionAPI
    { pdaParentDatabase :: Text
    , pdaParentName :: Text
    , pdaParentProcessId :: Text
    , pdaParentActivity :: Text
    , pdaShare :: Maybe Double
    , pdaRule :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ProcessDivisionAPI)

{- | Response for the load database endpoint. A failure is an HTTP error. The
@"tag": "LoadSucceeded"@ the answer carried when it could also be a failure
stays on the wire for clients that still read it, until 0.16.0.

@write@ is there only for a database created with its first processes: what
writing them alone would answer.
-}
data LoadDatabaseResponse = LoadSucceeded {ldrDatabase :: DatabaseStatusAPI, ldrDeps :: [DepLoadResult], ldrWrite :: Maybe ActivityWriteResponse}
    deriving (Generic)
    deriving (ToSchema) via (Stripped LoadDatabaseResponse)

instance ToJSON LoadDatabaseResponse where
    toJSON = genericToJSON stripLowerPrefix{tagSingleConstructors = True, omitNothingFields = True}

instance FromJSON LoadDatabaseResponse where
    parseJSON = genericParseJSON stripLowerPrefix{tagSingleConstructors = True}

{- | One classification filter in a delete request: the @system@ to match, the
@value@ to look for, and the @mode@ it is matched in (@contains@, @exact@,
@starts-with@, @not-contains@, @not-exact@ or @not-starts-with@, as a search address spells them), so the deleted
set is exactly the searched set. The mode is required and no other field is
accepted: an entry a client misspelt would otherwise delete something other
than what it meant.
-}
data DeleteClassFilter = DeleteClassFilter
    { dcfSystem :: Text
    , dcfValue :: Text
    , dcfMode :: Text
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DeleteClassFilter)

instance FromJSON DeleteClassFilter where
    parseJSON = parseClosed

{- | A delete by selection. @spare@ has no default: the client says whether the
processes it deletes may take with them the ones the remaining processes still
use, so the engine never guesses that for it. The body is read closed, for the
reason its classification entries are.
-}
data DeleteSelectionRequest = DeleteSelectionRequest
    { dsqName :: Maybe Text -- Filter by activity name
    , dsqLocation :: Maybe Text -- Filter by location
    , dsqProduct :: Maybe Text -- Filter by reference product
    , dsqClassifications :: [DeleteClassFilter] -- Classification filters (AND across systems)
    , dsqExact :: Maybe Bool -- Exact name match (default False)
    , dsqKeep :: [Text] -- Process-id strings to spare from deletion
    , dsqExtra :: [Text] -- Process-id strings to add to deletion
    , dsqIds :: Maybe [Text] -- Delete exactly these process ids (no filter fields allowed); a whole process by its activity id alone
    , dsqNote :: Maybe Text -- Why, kept in the database's history
    , dsqSource :: Maybe Source -- Where its figures come from, kept beside the reason
    , dsqExcludeName :: Maybe [Text] -- Names whose processes the delete leaves out
    , dsqExcludeLocation :: Maybe [Text] -- Places whose processes the delete leaves out
    , dsqSpare :: Bool -- Keep the matched processes the remaining ones still use
    , dsqDryRun :: Maybe Bool -- Say what would go and what would be spared, and change nothing
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped DeleteSelectionRequest)

instance FromJSON DeleteSelectionRequest where
    parseJSON = parseClosed

{- | Response for delete-by-selection: how many processes went (in a dry run,
would go), and how many were spared.
-}
data DeleteSelectionResponse = DeleteSelectionResponse
    { dsrSuccess :: Bool
    , dsrMessage :: Text
    , dsrDeleted :: Int
    , dsrSpared :: Int
    -- ^ Matched processes kept because the remaining ones use them; zero when the request cuts.
    , dsrTransient :: Bool
    {- ^ True when the deletion lives in memory only, because the database is
    one the engine reads from configuration rather than owns. Reloading it
    brings the removed activities back, and a caller has to be able to say
    so rather than let the user assume the change stuck.
    -}
    , dsrWarnings :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DeleteSelectionResponse)

{- | Request for database export. @exrFormat@ is the target-format keyword
(@simapro|ecospold1|ecospold2|ilcd|brightway|openlca@), matching the CLI.
-}
newtype ExportRequest = ExportRequest
    { exrFormat :: Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped ExportRequest)

{- | Request for a database export: the format, @metadata@ @false@ to receive
the file alone rather than packaged with the description of its licence, of
the releases it links to and of its notes, @software@ to name the download
after the software it is for, @flowsLike@ to receive its elementary flows
under the names of a target, with the report on every flow, and, for ILCD,
@aggregates@ to receive processes a second time as aggregated datasets and
@declarations@ for what every process declares: its owner, and the profile of
the Environmental Footprint it meets ('Declarations'). A method collection has
no package, so it keeps 'ExportRequest'.
-}
data DatabaseExportRequest = DatabaseExportRequest
    { derFormat :: Text
    , derMetadata :: Maybe Bool
    -- ^ @false@ for the export alone, without the files that describe it
    , derSoftware :: Maybe Text
    -- ^ The software the export is for, one the engine lists, which names the download and the page; it renames no flow, which @flowsLike@ does
    , derFlowsLike :: Maybe FlowsLikeTargets
    , derAggregates :: Maybe AggregatesRequest
    -- ^ ILCD only; with @flowsLike@, its inventories and models name the flows as the unit processes do, and its scores are the source flows'
    , derDeclarations :: Maybe Declarations
    {- ^ ILCD only: @{"owner": {"name", "email"?}, "profile": {"supporting": {"ef"}}}@,
    or @{"primary": {"ef", "rules", "review"}}@ as the profile; written on
    every process and aggregated dataset, with the contacts and sources cited
    -}
    }
    deriving (Generic)
    deriving (ToSchema) via (Stripped DatabaseExportRequest)

{- | The processes an ILCD export writes a second time as aggregated datasets,
each holding its whole chain's emissions and resources for one unit of its
product, and the scores of a method collection's methods when one is named.
-}
data AggregatesRequest = AggregatesRequest
    { agrProcesses :: NonEmpty Text
    -- ^ Process identifiers, as the activity routes take them
    , agrCollection :: Maybe Text
    , agrModels :: Maybe ModelsRequest
    -- ^ A life cycle model of each aggregated dataset; needs the collection, whose scores the model's result states
    , agrUnitScores :: Maybe Bool
    {- ^ Each unit process states the scores of the elementary flows it writes
    itself, for its reference amount as written; needs the collection
    -}
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped AggregatesRequest)

{- | The life cycle model written beside each aggregated dataset: every process
of its chain, as many times as it takes part, set to these parameter values,
which the aggregated datasets are computed at too.
-}
newtype ModelsRequest = ModelsRequest
    { mdrParameters :: [ParameterValue]
    }
    deriving (Generic)
    deriving (ToJSON, ToSchema) via (Stripped ModelsRequest)

-- Closed: a misspelt @parameters@ would be read as none, and the models written at the defaults.
instance FromJSON ModelsRequest where
    parseJSON = parseClosed

-- Closed: a misspelt @collection@ would be read as absent, and the datasets written without their scores.
instance FromJSON AggregatesRequest where
    parseJSON = parseClosed

-- An absent field is left out: an engine of an earlier revision reads the request closed, and refuses a key it does not know even when null.
instance ToJSON DatabaseExportRequest where
    toJSON = genericToJSON stripLowerPrefix{omitNothingFields = True}

-- Closed: a misspelt @flowsLike@ would be read as absent, and the export sent with its flows under their own names.
instance FromJSON DatabaseExportRequest where
    parseJSON = parseClosed

{- | What an export names its elementary flows after: a list of flows the
configuration names (@{"flowList": name}@), a database (@{"database": name}@)
or a method collection (@{"methodCollection": name}@). Exactly one key, so a
misspelt one is refused rather than read as no target.
-}
data FlowsLike
    = LikeFlowList Text
    | LikeDatabase Text
    | LikeMethodCollection Text
    deriving (Eq, Show, Generic)

flowsLikeOptions :: Options
flowsLikeOptions = defaultOptions{sumEncoding = ObjectWithSingleField, constructorTagModifier = lowerFirst . drop (length ("Like" :: String))}
  where
    lowerFirst (c : cs) = toLower c : cs
    lowerFirst [] = []

instance ToJSON FlowsLike where
    toJSON = genericToJSON flowsLikeOptions

instance FromJSON FlowsLike where
    parseJSON = genericParseJSON flowsLikeOptions

instance ToSchema FlowsLike where
    declareNamedSchema = genericDeclareNamedSchema (fromAesonOptions flowsLikeOptions)

{- | The targets an export names its flows after, asked in order: a flow takes
the first that gives it exactly one candidate it can be written in. One object
names one target, an array several. A request of one target is written as one
object, which an engine of revision 131 or 132 still reads.
-}
newtype FlowsLikeTargets = FlowsLikeTargets {unFlowsLikeTargets :: NonEmpty FlowsLike}
    deriving (Eq, Show)

instance ToJSON FlowsLikeTargets where
    toJSON (FlowsLikeTargets (one :| [])) = toJSON one
    toJSON (FlowsLikeTargets many) = toJSON many

instance FromJSON FlowsLikeTargets where
    parseJSON v = case v of
        Array _ -> parseJSON v >>= maybe (fail "flowsLike: an empty list names no target") (pure . FlowsLikeTargets) . NE.nonEmpty
        _ -> FlowsLikeTargets . (:| []) <$> parseJSON v

instance ToSchema FlowsLikeTargets where
    declareNamedSchema _ = do
        one <- declareSchemaRef (Proxy :: Proxy FlowsLike)
        many <- declareSchemaRef (Proxy :: Proxy [FlowsLike])
        pure (NamedSchema (Just "FlowsLikeTargets") (mempty & oneOf ?~ [one, many]))

-- | A list of flows the configuration names, as @GET /flow-lists@ lists it.
data FlowListInfo = FlowListInfo
    { fliName :: Text
    , fliDescription :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped FlowListInfo)

{- | A piece of software the configuration names, as @GET /software@ lists it:
the formats it reads, by the keyword an export names them by, the first being
the one proposed, and the list of flows it links to, when one is configured.
-}
data SoftwareInfo = SoftwareInfo
    { siName :: Text
    , siDescription :: Maybe Text
    , siFormats :: [Text]
    , siFlowList :: Maybe Text
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped SoftwareInfo)

{- | Response for database upload. A failure is an HTTP error, so
@uprSuccess@ is always true: it stays on the wire for clients that still read
it, until 0.16.0.
-}
data UploadResponse = UploadResponse
    { uprSuccess :: Bool
    , uprMessage :: Text
    , uprSlug :: Maybe Text
    -- ^ The name later calls take: a database's slug, the own name of a method collection or a reference table.
    , uprFormat :: Maybe Text -- Detected format (if successful)
    , uprFamilies :: [UploadedFamily]
    -- ^ The collections an upload was split into: one per method family of a table of factors, one per method of an openLCA package of several; empty for any other upload.
    , uprDropped :: Maybe DroppedFactors
    -- ^ The factors of that table left out; 'Nothing' for any other upload.
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped UploadResponse)

-- | One method family of an uploaded table of factors, or one method of an uploaded package, saved as a collection of its own.
data UploadedFamily = UploadedFamily
    { ufName :: Text
    , ufSlug :: Text
    , ufFactors :: Int
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped UploadedFamily)

-- | Factors left out of an uploaded table because no flow of the master data carries their name and compartment.
data DroppedFactors = DroppedFactors
    { dfCount :: Int
    , dfExamples :: [Text]
    }
    deriving (Generic)
    deriving (ToJSON, FromJSON, ToSchema) via (Stripped DroppedFactors)
