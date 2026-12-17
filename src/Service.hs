{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Service where

import API.Types (ActivityForAPI (..), ActivityInfo (..), ActivityLinks (..), ActivityMetadata (..), ActivityStats (..), ActivitySummary (..), ApiFlow (..), ChainConsumer (..), ChainConsumers (..), ClassificationSystem (..), ConsumerResult (..), ConsumersResponse (..), CutoffWasteFlow (..), EdgeType (..), EditionAPI (..), ExchangeDetail (..), ExchangeName (..), ExchangeWithUnit (..), ExportNode (..), FlowDetail (..), FlowInfo (..), FlowRole (..), FlowSearchResult (..), FlowSummary (..), FormulaCheckRequest (..), FormulaCheckResponse (..), FunctionalUnit (..), GraphEdge (..), GraphExport (..), GraphNode (..), InventoryExport (..), InventoryFlowDetail (..), InventoryMetadata (..), InventoryStatistics (..), LCIABatchResult (..), LCIAResult (..), NodeType (..), ParameterAPI (..), ParameterValue (..), Perturbation (..), ProbableMissEntry (..), ProbableMisses (..), ProducerFilter (..), RootDb (..), SearchResults (..), Substitution (..), SubstitutionScope (..), SupplyChainEdge (..), SupplyChainEntry (..), SupplyChainResponse (..), ThisDb (..), TreeEdge (..), TreeExport (..), TreeMetadata (..), Unexplained (..), WithheldExchanges (..), WithheldInput (..), WithheldProcesses (..), WithheldShare (..), apiFlowOfKind, parseSubRef, selectorAPI, subAnchorRef, unresolvedFlowName)
import CLI.Types (DebugMatricesOptions (..))
import Control.Applicative ((<|>))
import Control.Concurrent.Async (mapConcurrently)
import Control.Monad (foldM, guard, mfilter)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.Bifunctor (first)
import Data.Either (fromRight, lefts, rights)
import Data.Indexing (groupInOrder)
import Data.Int (Int32)
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.List as L
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq (..), (|>))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Database (FlowQuery, Geographies, IdentifierReach (..), activitiesIdentifiedBy, applyStructuredFilters, bm25DocsMatchingName, filterByName, findActivitiesByFields, findFlowsBySynonym, flowFieldsOf, flowQueryIn, flowRelevance, locationAnswers, locationIs)
import Database.ActivityEntry (EntryText (..), entryText, qualityEntries)
import Database.Allocation (asAllocated, describeRefusal, propertyShares)
import Database.Author (lineSelector)
import Database.Cutoffs (Cutoffs (..), GapIndex, cutoffsOf, cutoffsReached, gapIndexOf)
import Database.MatrixBuild (findProducer, linkedProducer)
import Impact (PartScore (..))
import Matrix (Demand (..), DepDemands, Solve, SupplierDemands, accumulateDepDemandsWith, activityNormalizationFactor, applyBiosphereMatrix, buildDemandVector, carriedBy, depDemandsToVector, inSupplierUnit, linkConsumer, perturbABatch, processScaling, rankOneCarry, toList)
import qualified Matrix.Export as MatrixExport
import Method.ChemSynonyms (ChemSynonyms, shippedChemSynonyms)
import Method.Mapping (LongTermMode (..))
import qualified Method.Mapping as Mapping
import Method.Types (Subcompartment (..))
import Parametric (Check (..), Setting (..), checkFormula, databaseParametersRead)
import qualified Progress
import qualified Search.BM25 as BM25
import qualified Search.Fuzzy as Fuzzy
import qualified Search.Normalize as Normalize
import SharedSolver (SharedSolver, solveMultiWithSharedSolver, solveWithSharedSolver)
import qualified SharedSolver
import SubstanceRegistry (statedCas)
import Tree (childTarget)
import Types
import UnitConversion (UnitConfig, convertUnit)

{- | Which way a listing runs: the way its comparator orders it, or the other
way round. 'Forward' is not always ascending: with no column named, a supply
chain lists its largest amount first, and 'Reversed' its smallest.
-}
data SortOrder = Forward | Reversed

{- | The order a request's @order@ word asks for. Only @desc@ reverses: an
absent word and any other one leave the listing as it is.
-}
sortOrderOf :: Maybe Text -> SortOrder
sortOrderOf (Just "desc") = Reversed
sortOrderOf _ = Forward

-- | A comparator, run the way the order says.
inOrder :: SortOrder -> (a -> a -> Ordering) -> a -> a -> Ordering
inOrder Forward = id
inOrder Reversed = flip

{- | Fields shared by every activity-oriented endpoint (search, supply chain,
consumers). Split out from the endpoint-specific filters so each filter
type carries exactly the knobs it can act on – no more "ignored in this
mode" comments.
-}
data ActivityFilterCore = ActivityFilterCore
    { afcName :: Maybe Text
    , afcLocation :: Maybe Text
    , afcProduct :: Maybe Text
    , afcClassifications :: [ClassificationFilter]
    , afcExcluded :: Exclusions
    , afcLimit :: Maybe Int
    , afcOffset :: Maybe Int
    , afcSort :: Maybe Text
    , afcOrder :: SortOrder
    }

{- | What a query leaves out, on top of what it asks for. Each exclusion
removes the rows it matches, whatever the others remove: unlike the positive
classification filters, which are alternatives within one system, two
exclusions on one system both apply.

A name removes what a search for that name alone finds, so a name that is only
the identifier of a source block removes the block. A place removes every
place that answers for it.
-}
data Exclusions = Exclusions
    { exNames :: [Text]
    , exLocations :: [Text]
    , exClassifications :: [ClassificationFilter]
    }
    deriving (Eq, Show)

-- | Leaves nothing out.
noExclusions :: Exclusions
noExclusions = Exclusions{exNames = [], exLocations = [], exClassifications = []}

{- | What a request leaves out, its blanks dropped. A blank name, place or classification value is
dropped: a blank name means no filter, so kept as an exclusion it would remove
every row, and a blank value would remove every row classified on its system.
-}
withoutBlanks :: Exclusions -> Exclusions
withoutBlanks ex =
    Exclusions
        { exNames = nonBlank (exNames ex)
        , exLocations = nonBlank (exLocations ex)
        , exClassifications = filter (not . isBlank . clfValue) (exClassifications ex)
        }
  where
    nonBlank :: [Text] -> [Text]
    nonBlank = filter (not . isBlank)

    isBlank :: Text -> Bool
    isBlank = T.null . T.strip

{- | Filter for activity search (/activities). Carries the shared core plus
the search-only 'sfExactMatch' toggle that switches between token-contains
and exact-equality name matching.
-}
data SearchFilter = SearchFilter
    { sfCore :: !ActivityFilterCore
    , sfExactMatch :: !Bool
    }

{- | Whether the answer carries every technosphere edge of the chain. The
edges are collected either way, since each entry's consumer count is read from
them; only the answer leaves them out.
-}
data Edges = WithEdges | EntriesOnly

{- | Filter for supply-chain walks. Adds the depth cap and the magnitude
cut-off that only make sense downstream from a root activity.
-}
data SupplyChainFilter = SupplyChainFilter
    { scfCore :: !ActivityFilterCore
    , scfMaxDepth :: !(Maybe Int)
    , scfMinQuantity :: !(Maybe Double)
    , scfEdges :: !Edges
    , scfWithheld :: !(S.Set Text)
    {- ^ The databases whose licence keeps the amounts of their exchanges:
    reached as a dependency, their processes come back as one line each.
    -}
    }

{- | Filter for reverse-walk (/consumers). Adds a depth cap but no
'minQuantity' – scaling factors are meaningless in the reverse direction.
-}
data ConsumerFilter = ConsumerFilter
    { cnfCore :: !ActivityFilterCore
    , cnfMaxDepth :: !(Maybe Int)
    , cnfEdges :: !Edges -- 'WithEdges' emits every technosphere edge inside the reachable consumer subgraph
    }

{- | Filter for flow search. 'ffQuery' is required; callers that have no
query at all should short-circuit and return 'emptyFlowSearchResults'
before building this record.
-}
data FlowFilter = FlowFilter
    { ffQuery :: Text
    , ffLang :: Maybe Text
    , ffKind :: KindFilter
    , ffLimit :: Maybe Int
    , ffOffset :: Maybe Int
    , ffSort :: Maybe Text
    , ffOrder :: SortOrder
    }

{- | A case-blind substring a name is searched for, as opposed to a name, a
process reference or a database name. Compared with
'Normalize.caseInsensitiveInfixOf', never parsed.
-}
newtype NamePattern = NamePattern {unNamePattern :: Text}
    deriving (Eq, Show)

-- | Empty flow-search response used by callers that have no query to run.
emptyFlowSearchResults :: Value
emptyFlowSearchResults = toJSON (SearchResults ([] :: [FlowSearchResult]) 0 0 50 False 0.0)

{- | Match an activity against classification filters.
Semantics: OR within the same classification system, AND across different systems.
This matches the documented behaviour in volca.toml classification-presets.
-}
matchClassifications :: Activity -> [ClassificationFilter] -> Bool
matchClassifications activity filters =
    let groups = M.fromListWith (++) [(sys, [(val, match)]) | ClassificationFilter{clfSystem = sys, clfValue = val, clfMatch = match} <- filters]
        matchOne v (q, match) = valueMatches match q v
        applyGroup acc (sys, pairs) =
            acc && case M.lookup sys (activityClassification activity) of
                Just v -> any (matchOne v) pairs
                Nothing -> False
     in foldl applyGroup True (M.toList groups)

-- | Domain service errors
data ServiceError
    = InvalidUUID Text
    | InvalidProcessId Text
    | {- | A bare activity UUID naming an activity written as several rows. The
      activity exists, so this is not a not-found; it is under-specified, and
      the caller has to name the product too.
      -}
      AmbiguousActivity Text
    | ActivityNotFound Text
    | FlowNotFound Text
    | {- | The activity is there and can be read, but the allocation gate
      refused it a matrix column, so it has no score. The text says why and
      what would repair it.
      -}
      NotScorable Text
    | MatrixError Text -- Generic error from matrix computations
    | -- | A licence keeps what the answer would read; the text says whose.
      Withheld Text
    | -- | The parameter values a request states give no database; the text says why.
      ParameterRefused Text
    | -- | A request names a line by a position the activity does not have.
      NoSuchLine Text
    | -- | The chain summed reaches inputs only a database not loaded would supply; the text names them.
      ChainRefused Text
    deriving (Show)

{- | A formula checked where it would be written, at the defaults. A formula
that gives nothing is answered with the reason: that is a check's answer, not a
refusal of the request.
-}
checkFormulaAt :: UnitConfig -> Database -> FormulaCheckRequest -> Either ServiceError FormulaCheckResponse
checkFormulaAt unitCfg db FormulaCheckRequest{fcqFormula = formula, fcqProcess = process, fcqExchange = position} = do
    at <- case (process, position) of
        (Nothing, Nothing) -> Right Nothing
        (Nothing, Just _) -> Left (NoSuchLine "A line is named by its position in a process: name the process too.")
        (Just processText, _) -> do
            (_, act) <- resolveActivityAndProcessId db processText
            line <- traverse (lineAt act) position
            Right (Just (act, line))
    pure $ case checkFormula unitCfg db at formula of
        Right Check{checkValue = value, checkReads = names, checkWarnings = warnings} ->
            FormulaCheckResponse{fcrValue = Just value, fcrReads = names, fcrWarnings = warnings, fcrProblem = Nothing}
        Left problem -> FormulaCheckResponse{fcrValue = Nothing, fcrReads = [], fcrWarnings = [], fcrProblem = Just problem}
  where
    lineAt :: Activity -> Int -> Either ServiceError Exchange
    lineAt act i = case drop i (exchanges act) of
        ex : _ | i >= 0 -> Right ex
        _ -> Left (NoSuchLine ("No exchange at position " <> T.pack (show i) <> ": the process has " <> T.pack (show (length (exchanges act))) <> "."))

{- | Validate UUID format, returning the parsed UUID so callers do not have to
re-parse the text afterwards.
-}
validateUUID :: Text -> Either ServiceError UUID.UUID
validateUUID uuidText = case UUID.fromText uuidText of
    Just uuid -> Right uuid
    Nothing -> Left $ InvalidUUID $ "Invalid UUID format: " <> uuidText

-- | Find activity by ProcessId using direct Vector access
findActivityByProcessId :: Database -> ProcessId -> Maybe Activity
findActivityByProcessId db processId =
    if processId >= 0 && fromIntegral processId < V.length (dbActivities db)
        then Just $ dbActivities db V.! fromIntegral processId
        else Nothing

{- | A refusal to score and a licence's refusal are sentences written for the
caller and travel as is; every other error renders as before.
-}
serviceMessage :: ServiceError -> Text
serviceMessage = \case
    NotScorable msg -> msg
    Withheld msg -> msg
    ParameterRefused msg -> msg
    NoSuchLine msg -> msg
    ChainRefused msg -> msg
    e@(InvalidUUID _) -> T.pack (show e)
    e@(InvalidProcessId _) -> T.pack (show e)
    e@(AmbiguousActivity _) -> T.pack (show e)
    e@(ActivityNotFound _) -> T.pack (show e)
    e@(FlowNotFound _) -> T.pack (show e)
    e@(MatrixError _) -> T.pack (show e)

{- | A request's parameter values as settings, each naming its process by the
matrix column the database gives it.
-}
settingsOf :: Database -> [ParameterValue] -> Either ServiceError [Setting]
settingsOf db = traverse $ \ParameterValue{pvProcess = process, pvName = name, pvValue = value} ->
    (\pid -> Setting pid name value) <$> traverse (fmap fst . resolveActivityAndProcessId db) process

-- | Resolve activity query using ProcessId format with UUID fallback for compatibility
resolveActivityByProcessId :: Database -> Text -> Either ServiceError Activity
resolveActivityByProcessId db = fmap snd . resolveActivityAndProcessId db

{- | Resolve an activity that is about to be scored. One the allocation gate
refused resolves for inspection, never for a score: the refusal names what is
missing, and 'Database.MatrixBuild' left its column empty on the same verdict.
-}
resolveScorable :: Database -> Text -> Either ServiceError (ProcessId, Activity)
resolveScorable db queryText = do
    (pid, act) <- resolveActivityAndProcessId db queryText
    case asAllocated act of
        Right _ -> Right (pid, act)
        Left refusal ->
            Left . NotScorable $
                "Process \"" <> activityName act <> "\" (" <> queryText <> ") cannot be scored: " <> describeRefusal refusal

{- | Resolve activity and get both ProcessId and Activity, for reading.
Anything that scores goes through 'resolveScorable', which adds the
allocation gate; a matrix operation reached from here bypasses it.
-}
resolveActivityAndProcessId :: Database -> Text -> Either ServiceError (ProcessId, Activity)
resolveActivityAndProcessId db queryText =
    findPid >>= resolveActivity
  where
    notFound = ActivityNotFound queryText
    -- A syntactically valid identifier that does not resolve is not-found, not
    -- a format error. Only genuinely malformed input is 'InvalidProcessId'.
    -- An activity written as several rows is neither: it is there, and the
    -- query names it without saying which of its products is meant.
    findPid
        | Just ref <- parseProcessRef queryText = maybe (Left notFound) Right (findProcessId db (prActivity ref) (prProduct ref))
        -- Bare activity UUID fallback (EcoInvent compatibility).
        | Just uuid <- UUID.fromText queryText = case M.lookup uuid (dbActivityUUIDIndex db) of
            Just (pid NE.:| []) -> Right pid
            Just rows -> Left (AmbiguousActivity (ambiguous rows))
            Nothing -> Left notFound
        | otherwise =
            Left $ InvalidProcessId $ "Query must be a ProcessId (activityUUID_productUUID) or a valid UUID: " <> queryText
    resolveActivity pid =
        maybe (Left notFound) (\act -> Right (pid, act)) (findActivityByProcessId db pid)
    ambiguous rows =
        queryText
            <> " names an activity written as "
            <> T.pack (show (NE.length rows))
            <> " processes, one per product it makes. Name one of them as activityUUID_productUUID."

{- | Validate that a ProcessId exists in the matrix activity index
This check ensures we fail fast with clear error messages before expensive matrix operations
The activity index is required for building demand vectors and performing inventory calculations
-}
validateProcessIdInMatrixIndex :: Database -> ProcessId -> Either ServiceError ()
validateProcessIdInMatrixIndex db processId =
    if processId >= 0 && fromIntegral processId < V.length (dbActivityIndex db)
        then Right ()
        else
            Left $
                MatrixError $
                    "ProcessId not available for matrix calculations: "
                        <> T.pack (show processId)
                        <> ". This process may exist in the database but is not indexed for inventory calculations."

{- | The demand vector that puts the functional unit on @processId@, with the
builder's refusal carried as the matrix error it is. A process id that reached
here without being resolved is the only way to get a 'Left'.
-}
demandFor :: Database -> ProcessId -> Either ServiceError Demand
demandFor db processId =
    either (Left . MatrixError) Right (buildDemandVector db processId)

{- | What a demand asks of every activity of a database. A demand the solver
refuses is an error of the request, which names the database and the process
in the way.
-}
supplyFor :: Database -> SharedSolver -> Demand -> IO (Either ServiceError (U.Vector Double))
supplyFor db solver demand = first (MatrixError . SharedSolver.refusal db solver) <$> solveWithSharedSolver solver demand

-- | The same for several demands at once, the refusal in words: what a rank-one update solves with.
suppliesFor :: Database -> SharedSolver -> Solve
suppliesFor db solver = fmap (first (SharedSolver.refusal db solver)) . solveMultiWithSharedSolver solver . map Demand

-- | Rich activity info (returns same format as API)
getActivityInfo :: Database -> Text -> Either ServiceError Value
getActivityInfo db queryText = do
    (processId, activity) <- resolveActivityAndProcessId db queryText
    let activityForAPI = convertActivityForAPI db processId activity
        metadata = calculateActivityMetadata db activity
        stats = calculateActivityStats activity
        -- Use ProcessId (which encodes both activityUUID and productUUID) for links
        activityIdForLinks = processIdToText db processId
        links = generateActivityLinks activityIdForLinks
        activityInfo =
            ActivityInfo
                { piActivity = activityForAPI
                , piMetadata = metadata
                , piStatistics = stats
                , piLinks = links
                }
     in Right $ toJSON activityInfo

{- | The flows of an inventory whose name answers @query@, read the way
search_flows reads it, synonyms included, with only its closest match kept.
-}
inventoryFlowsNamed :: FlowQuery -> [InventoryFlowDetail] -> [InventoryFlowDetail]
inventoryFlowsNamed query = filterByName query (flowFieldsOf . BioKind . ifdFlow)

{- | The inventory with only the flows whose name answers @query@ and, with
@limit@, only that many of them, largest in absolute quantity first. The
totals and statistics still cover the whole inventory; 'imMatchedFlows' counts
the flows the name kept, so a caller can tell 50 shown of 50 matched from 50
of 300.
-}
keepInventoryFlows :: Maybe FlowQuery -> Maybe Int -> InventoryExport -> InventoryExport
keepInventoryFlows query limit inv =
    inv
        { ieMetadata = (ieMetadata inv){imMatchedFlows = length named}
        , ieFlows = maybe id (\n -> take n . L.sortOn (Down . abs . ifdQuantity)) limit named
        }
  where
    named = maybe id inventoryFlowsNamed query (ieFlows inv)

{- | Core inventory calculation logic using matrix-based LCA calculations
| Convert raw inventory to structured export format.

The 'BioFlowDB'/'UnitDB' arguments are independent of the root DB so that
cross-DB-merged inventories (whose flow UUIDs can originate in any loaded
dep DB) can be decoded against a merged metadata snapshot. For single-DB
callers, pass @dbBioFlows db@ / @dbUnits db@ directly. The cut-offs are those
the solution behind the inventory met.
-}
convertToInventoryExport :: Database -> BioFlowDB -> UnitDB -> ProcessId -> Activity -> Cutoffs -> M.Map BioRow Double -> InventoryExport
convertToInventoryExport db bioFlowDB unitDB processId rootActivity cutoffs inventory =
    let
        -- Inventory flows are biosphere by construction (rows of B matrix).
        inventoryList = M.toList inventory

        !flowDetails =
            [ InventoryFlowDetail flow quantity uName isEmission category (brPlace row)
            | (row, quantity) <- inventoryList
            , quantity /= 0
            , Just flow <- [M.lookup (brFlow row) bioFlowDB]
            , let !uName = getUnitNameForBioFlow unitDB flow
                  !isEmission = not (isResourceExtraction flow)
                  !category = bfCompartmentName flow
            ]

        !emissionFlows = length [f | f <- flowDetails, ifdIsEmission f]
        !resourceFlows = length [f | f <- flowDetails, not (ifdIsEmission f)]

        !totalQuantity = sum [abs (ifdQuantity f) | f <- flowDetails]
        !emissionQuantity = sum [ifdQuantity f | f <- flowDetails, ifdIsEmission f, ifdQuantity f > 0]
        !resourceQuantity = sum [abs (ifdQuantity f) | f <- flowDetails, not (ifdIsEmission f)]

        !categoryStats =
            take 10 $
                M.toList $
                    M.fromListWith (+) [(ifdCategory f, 1) | f <- flowDetails]

        !rootProduct = summaryProduct (referenceProductOf (dbTechFlows db) unitDB rootActivity)
        !rootBlock = sourceBlockOf db processId

        !metadata =
            InventoryMetadata
                { imRootActivity =
                    ActivitySummary
                        { prsProcessId = processIdToText db processId
                        , prsActivityName = activityName rootActivity
                        , prsLocation = activityLocation rootActivity
                        , prsProductName = rpName rootProduct
                        , prsProductAmount = rpAmount rootProduct
                        , prsProductUnit = rpUnit rootProduct
                        , prsAllocationPercent = dsPercent <$> activityReferenceShare rootActivity
                        , prsAllocationBy = dsBy =<< activityReferenceShare rootActivity
                        , prsAllocationFormula = dsFormula =<< activityReferenceShare rootActivity
                        , prsMassAllocationPercent = Nothing
                        , prsNativeType = activityNativeType rootActivity
                        , prsBlock = sbName rootBlock
                        , prsBlockProducts = sbProducts rootBlock
                        }
                , imTotalFlows = length flowDetails
                , imMatchedFlows = length flowDetails
                , imEmissionFlows = emissionFlows
                , imResourceFlows = resourceFlows
                }

        !statistics =
            InventoryStatistics
                { isTotalQuantity = totalQuantity
                , isEmissionQuantity = emissionQuantity
                , isResourceQuantity = resourceQuantity
                , isTopCategories = categoryStats
                }
     in
        InventoryExport
            { ieMetadata = metadata
            , ieFunctionalUnit = functionalUnitIn db rootActivity
            , ieFlows = flowDetails
            , ieStatistics = statistics
            , ieCutoffInputs = cutoffShown cutoffs
            , ieWithheldCutoffs = cutoffWithheld cutoffs
            }

{- | Determine if a biosphere flow represents resource extraction based on its
compartment. Now type-restricted to BiosphereFlow – technosphere can't reach
this code path at compile time.
-}
isResourceExtraction :: BiosphereFlow -> Bool
isResourceExtraction flow = (compartmentName <$> bfCompartment flow) == Just NaturalResource

{- | The nodes and edges a tree walk has reached so far. Threaded through the
walk in visit order and never combined out of it: a node id can be inserted
twice (two branches looping to the same row give two 'TreeLoop' nodes, and one
row reached under two consumers gives two nodes with different parents), and
the walk order is what decides which one the export carries.
-}
data TreeBuild = TreeBuild
    { tbNodes :: M.Map Text ExportNode
    , tbEdges :: [TreeEdge]
    }

{- | Helper to find ProcessId for an activity by searching the database
This is needed because activities don't store their own ProcessId/UUID
Strategy: match activities by name, location, unit, and first reference product flow
-}
findProcessIdForActivity :: Database -> Activity -> Maybe ProcessId
findProcessIdForActivity db activity =
    let actName = activityName activity
        actLoc = activityLocation activity
        actUnit = activityUnit activity
        refFlowId = exchangeFlowId <$> L.find exchangeIsReference (nonPlainExchanges activity)

        matchesActivity dbActivity =
            let dbRefFlowId = exchangeFlowId <$> L.find exchangeIsReference (nonPlainExchanges dbActivity)
             in activityName dbActivity == actName
                    && activityLocation dbActivity == actLoc
                    && activityUnit dbActivity == actUnit
                    && dbRefFlowId == refFlowId

        matchingIndex = V.findIndex matchesActivity (dbActivities db)
     in fmap fromIntegral matchingIndex

{- | Node id of a tree node, in ProcessId format. Every node but one names the
row it was built from; a declared link no row satisfies has none to name, so it
answers with the UUID it carries under a prefix no process id can wear.
-}
getTreeNodeId :: Database -> LoopAwareTree -> Text
getTreeNodeId db = \case
    TreeLeaf pid _ -> processIdToText db pid
    TreeNode pid _ _ -> processIdToText db pid
    TreeLoop pid _ _ -> processIdToText db pid
    TreeMissing uuid _ _ -> "missing:" <> UUID.toText uuid

{- | Count potential children for navigation (technosphere inputs that could be
expanded). It counts what the traversal descends into, 'Tree.childTarget', so a
node's count and the edges leaving it in the same export agree: an input whose
declared supplier is in no loaded database is a child too, the one the export
names a missing node.
-}
countPotentialChildren :: Database -> Activity -> Int
countPotentialChildren db activity =
    length
        [ ex
        | ex <- nonPlainExchanges activity
        , isTechnosphereExchange ex
        , exchangeIsInput ex
        , not (exchangeIsReference ex)
        , Just _ <- [childTarget db ex]
        ]

{- | Cap on biosphere flows shown per activity. System processes can declare
hundreds; we keep the top-N by |amount| to keep graphs renderable.
-}
maxBiosphereFlows :: Int
maxBiosphereFlows = 50

-- | ExportNode for a single biosphere flow attached to a parent activity.
mkBiosphereExportNode :: UnitDB -> BiosphereFlow -> Text -> Int -> BioDirection -> ExportNode
mkBiosphereExportNode units flow parentPid depth direction =
    let compartmentTxt = bfCompartmentName flow
     in ExportNode
            { enId = UUID.toText (bfId flow)
            , enName = bfName flow
            , enDescription = [compartmentTxt]
            , enLocation = ""
            , enUnit = getUnitNameForBioFlow units flow
            , enNodeType = case direction of
                Emission -> BiosphereEmissionNode
                Resource -> BiosphereResourceNode
            , enDepth = depth
            , enLoopTarget = Nothing
            , enParentId = Just parentPid
            , enChildrenCount = 0
            , enCompartment = Just compartmentTxt
            }

{- | Edge linking an activity to a biosphere flow. Direction depends on whether
the exchange is an emission (activity -> flow) or a resource (flow -> activity).
-}
mkBiosphereTreeEdge :: UnitDB -> BiosphereFlow -> Text -> BioDirection -> Exchange -> TreeEdge
mkBiosphereTreeEdge units flow activityPid direction ex =
    let flowIdText = UUID.toText (bfId flow)
        (edgeFrom, edgeTo, edgeType) = case direction of
            Emission -> (activityPid, flowIdText, BiosphereEmissionEdge)
            Resource -> (flowIdText, activityPid, BiosphereResourceEdge)
     in TreeEdge
            { teFrom = edgeFrom
            , teTo = edgeTo
            , teFlow = FlowInfo (bfId flow) (bfName flow) (bfCompartmentName flow)
            , teQuantity = exchangeAmount ex
            , teUnit = getUnitNameForBioFlow units flow
            , teEdgeType = edgeType
            }

-- | Extract biosphere exchanges from an activity and create nodes and edges.
extractBiosphereNodesAndEdges :: Database -> Activity -> Text -> Int -> TreeBuild -> TreeBuild
extractBiosphereNodesAndEdges db activity activityProcessId depth acc0 =
    foldr step acc0 topBiosphereExchanges
  where
    units :: UnitDB
    units = dbUnits db
    -- The generator both selects the biosphere rows and reads the direction off
    -- the constructor that carries it, so no later step has to recover it.
    topBiosphereExchanges :: [(BioDirection, Exchange)]
    topBiosphereExchanges =
        take maxBiosphereFlows $
            L.sortBy (\a b -> compare (abs (exchangeAmount (snd b))) (abs (exchangeAmount (snd a)))) $
                [(dir, ex) | ex@BiosphereExchange{bioDirection = dir} <- exchanges activity]
    step :: (BioDirection, Exchange) -> TreeBuild -> TreeBuild
    step (direction, ex) acc = case M.lookup (exchangeFlowId ex) (dbBioFlows db) of
        Nothing -> acc
        Just flow ->
            let node = mkBiosphereExportNode units flow activityProcessId depth direction
                edge = mkBiosphereTreeEdge units flow activityProcessId direction ex
             in TreeBuild (M.insert (UUID.toText (bfId flow)) node (tbNodes acc)) (edge : tbEdges acc)

-- | ExportNode for an activity-bearing tree node (TreeLeaf or TreeNode).
mkActivityExportNode :: Database -> Activity -> Text -> Int -> Maybe Text -> ExportNode
mkActivityExportNode db activity nodeId depth parentId =
    ExportNode
        { enId = nodeId
        , enName = activityName activity
        , enDescription = activityDescription activity
        , enLocation = activityLocation activity
        , enUnit = activityUnit activity
        , enNodeType = ActivityNode
        , enDepth = depth
        , enLoopTarget = Nothing
        , enParentId = parentId
        , enChildrenCount = countPotentialChildren db activity
        , enCompartment = Nothing
        }

{- | ExportNode for a TreeLoop. Reads the row it points at for its real unit
and location; falls back to "N/A" sentinels when the referent is missing.
-}
mkLoopExportNode :: Database -> ProcessId -> Text -> Text -> Int -> Maybe Text -> ExportNode
mkLoopExportNode db pid nodeId name loopDepth parentId =
    let (actualLocation, actualUnit) = case getActivity db pid of
            Just act -> (activityLocation act, activityUnit act)
            Nothing -> ("N/A", "N/A")
     in ExportNode
            { enId = nodeId
            , enName = name
            , enDescription = ["Loop reference"]
            , enLocation = actualLocation
            , enUnit = actualUnit
            , enNodeType = LoopNode
            , enDepth = loopDepth
            , enLoopTarget = Just (processIdToText db pid)
            , enParentId = parentId
            , enChildrenCount = 0
            , enCompartment = Nothing
            }

{- | ExportNode for a TreeMissing: a link the source declares that no row in
this database satisfies. It gets a node of its own so the branch stays visible,
and no loop target, having no row to point at.
-}
mkMissingExportNode :: Text -> Text -> Int -> Maybe Text -> ExportNode
mkMissingExportNode nodeId name missingDepth parentId =
    ExportNode
        { enId = nodeId
        , enName = name
        , enDescription = ["Declared link, not loaded"]
        , enLocation = ""
        , enUnit = ""
        , enNodeType = MissingNode
        , enDepth = missingDepth
        , enLoopTarget = Nothing
        , enParentId = parentId
        , enChildrenCount = 0
        , enCompartment = Nothing
        }

{- | Attach biosphere nodes/edges to the accumulator when we're at the root of
the tree (depth == 0). Below the root we leave the accumulator untouched to
keep the graph readable.
-}
withRootBiosphere :: Database -> Activity -> Text -> Int -> TreeBuild -> TreeBuild
withRootBiosphere db activity pid depth acc
    | depth == 0 = extractBiosphereNodesAndEdges db activity pid depth acc
    | otherwise = acc

-- | Technosphere edge from the current node to a child subtree.
mkTechnosphereTreeEdge :: UnitDB -> Text -> Text -> Double -> TechnosphereFlow -> TreeEdge
mkTechnosphereTreeEdge units fromPid toPid quantity flow =
    TreeEdge
        { teFrom = fromPid
        , teTo = toPid
        , teFlow = FlowInfo (tfId flow) (tfName flow) ""
        , teQuantity = quantity
        , teUnit = getUnitNameForTechFlow units flow
        , teEdgeType = TechnosphereEdge
        }

-- | Extract nodes and edges from a 'LoopAwareTree'.
extractNodesAndEdges :: Database -> LoopAwareTree -> Int -> Maybe Text -> TreeBuild -> TreeBuild
extractNodesAndEdges db tree depth parentId acc = case tree of
    TreeLeaf _ activity ->
        let nodeId = getTreeNodeId db tree
         in withRootBiosphere db activity nodeId depth $
                insertNode nodeId (mkActivityExportNode db activity nodeId depth parentId) acc
    TreeLoop pid name loopDepth ->
        let nodeId = getTreeNodeId db tree
         in insertNode nodeId (mkLoopExportNode db pid nodeId name loopDepth parentId) acc
    TreeMissing _ name missingDepth ->
        let nodeId = getTreeNodeId db tree
         in insertNode nodeId (mkMissingExportNode nodeId name missingDepth parentId) acc
    TreeNode _ activity children ->
        let nodeId = getTreeNodeId db tree
            withSelf = insertNode nodeId (mkActivityExportNode db activity nodeId depth parentId) acc
         in withRootBiosphere db activity nodeId depth $
                foldr (processChild nodeId) withSelf children
  where
    insertNode :: Text -> ExportNode -> TreeBuild -> TreeBuild
    insertNode nodeId node built = built{tbNodes = M.insert nodeId node (tbNodes built)}
    processChild :: Text -> TreeChild -> TreeBuild -> TreeBuild
    processChild parentPid TreeChild{childAmount = quantity, childFlow = flow, childSubtree = subtree} built =
        let childBuilt = extractNodesAndEdges db subtree (depth + 1) (Just parentPid) built
            edge = mkTechnosphereTreeEdge (dbUnits db) parentPid (getTreeNodeId db subtree) quantity flow
         in childBuilt{tbEdges = edge : tbEdges childBuilt}

-- | Convert LoopAwareTree to TreeExport format for JSON serialization
convertToTreeExport :: Database -> Int -> LoopAwareTree -> TreeExport
convertToTreeExport db maxDepth tree =
    let TreeBuild nodes edges = extractNodesAndEdges db tree 0 Nothing (TreeBuild M.empty [])
        -- The tree's own root, so tmRootId always names a key in the nodes map.
        actualRootId = getTreeNodeId db tree
        metadata =
            TreeMetadata
                { tmRootId = actualRootId -- Use actual computed root ID
                , tmMaxDepth = maxDepth
                , tmTotalNodes = M.size nodes
                , tmLoopNodes = length [() | (_, node) <- M.toList nodes, enNodeType node == LoopNode]
                , tmLeafNodes = length [() | (_, node) <- M.toList nodes, null [e | e <- edges, teFrom e == enId node]]
                , tmExpandableNodes = length [() | (_, node) <- M.toList nodes, enChildrenCount node > 0]
                }
     in TreeExport metadata nodes edges

{- | Post-filter a TreeExport by name: keep matching nodes plus all their ancestors up to root.
Uses the enParentId chain already stored in each ExportNode – no extra graph traversal.
-}
filterTreeExport :: NamePattern -> TreeExport -> TreeExport
filterTreeExport pat export =
    let nodes = teNodes export
        matchingIds = M.keysSet $ M.filter (Normalize.caseInsensitiveInfixOf (unNamePattern pat) . enName) nodes
        ancestorsOf nId = case enParentId =<< M.lookup nId nodes of
            Nothing -> S.empty
            Just pid -> S.insert pid (ancestorsOf pid)
        allKept =
            S.union
                matchingIds
                (S.unions (map ancestorsOf (S.toList matchingIds)))
        filteredNodes = M.filterWithKey (\k _ -> S.member k allKept) nodes
        filteredEdges =
            filter
                ( \e ->
                    S.member (teFrom e) allKept
                        && S.member (teTo e) allKept
                )
                (teEdges export)
        meta = (teTree export){tmTotalNodes = M.size filteredNodes}
     in export{teTree = meta, teNodes = filteredNodes, teEdges = filteredEdges}

{- | Activities whose absolute cumulative value clears the threshold. The root
activity is always surfaced: above threshold it keeps its natural position;
otherwise it is prepended (becoming node 0) with its actual supply value, or
0 when out of bounds.
-}
selectSignificantActivities :: Double -> ProcessId -> [Double] -> [(ProcessId, Double)]
selectSignificantActivities threshold rootPid supplyList =
    let aboveThreshold =
            [ (fromIntegral idx :: ProcessId, val)
            | (idx, val) <- zip [(0 :: Int) ..] supplyList
            , abs val > threshold
            ]
        rootValue = fromMaybe 0.0 (lookup (fromIntegral rootPid :: Int) (zip [0 ..] supplyList))
     in if any ((== rootPid) . fst) aboveThreshold
            then aboveThreshold
            else (rootPid, rootValue) : aboveThreshold

{- | True iff the exchange is a technosphere @Input@ whose link points at the
given target activity. Waste exchanges aren't traversed by the graph builder
(they don't form upstream tech edges).
-}
isInputLinkTo :: UUID -> Exchange -> Bool
isInputLinkTo targetUUID ex@TechnosphereExchange{techRole = Input} =
    exchangeActivityLinkId ex == Just targetUUID
isInputLinkTo _ TechnosphereExchange{} = False
isInputLinkTo _ BiosphereExchange{} = False
isInputLinkTo _ WasteExchange{} = False

{- | Build one 'GraphEdge' from a sparse technosphere triple. Returns 'Nothing'
when either endpoint is outside the projected subgraph (i.e. below cutoff) or
the triple itself is zero. When the supplier flow can't be resolved we still
emit the edge – with sentinel name/unit – so the gap is debuggable instead of
silently dropped.
-}
mkGraphEdgeFromTriple ::
    Database ->
    M.Map ProcessId Int ->
    SparseTriple ->
    Maybe GraphEdge
mkGraphEdgeFromTriple db nodeIdMap (SparseTriple row col value)
    | value == 0.0 = Nothing
    | otherwise = do
        let sourcePid = fromIntegral row :: ProcessId
            targetPid = fromIntegral col :: ProcessId
        src <- M.lookup sourcePid nodeIdMap
        tgt <- M.lookup targetPid nodeIdMap
        let matchingExchange = do
                srcAct <- dbActivities db V.!? fromIntegral row
                targetUUID <- prActivity <$> processIdToRef db targetPid
                L.find (isInputLinkTo targetUUID) (nonPlainExchanges srcAct)
            flowInfo = matchingExchange >>= \ex -> M.lookup (exchangeFlowId ex) (dbTechFlows db)
            uName = maybe "<unresolved unit>" (getUnitNameForTechFlow (dbUnits db)) flowInfo
            flowName = case (flowInfo, matchingExchange) of
                (Just f, _) -> tfName f
                (Nothing, Just ex) -> unresolvedFlowName (exchangeFlowId ex)
                (Nothing, Nothing) -> "<unresolved flow>"
        pure $ GraphEdge src tgt (realToFrac value) uName flowName

{- | 'GraphNode' for one significant activity. Out-of-bounds 'ProcessId's get a
sentinel node rather than crashing – preserves the project's "no silent
errors, no silent successes" stance.
-}
mkGraphNode :: Database -> Int -> (ProcessId, Double) -> GraphNode
mkGraphNode db nodeId (pid, cumulativeVal) =
    let processIdText = processIdToText db pid
     in case dbActivities db V.!? fromIntegral pid of
            Just activity ->
                GraphNode
                    { gnNodeId = nodeId
                    , gnLabel = activityName activity
                    , gnValue = cumulativeVal
                    , gnUnit = activityUnit activity
                    , gnProcessId = processIdText
                    , gnLocation = activityLocation activity
                    }
            Nothing ->
                GraphNode
                    { gnNodeId = nodeId
                    , gnLabel = "<unresolved process " <> processIdText <> ">"
                    , gnValue = cumulativeVal
                    , gnUnit = ""
                    , gnProcessId = processIdText
                    , gnLocation = ""
                    }

{- | Build activity network graph from factorized matrix column.
Uses efficient sparse matrix operations to extract connections.
-}
buildActivityGraph :: Database -> SharedSolver -> Text -> Double -> IO (Either ServiceError GraphExport)
buildActivityGraph db sharedSolver queryText cutoffPercent =
    case asked of
        Left err -> pure (Left err)
        Right (processId, demandVec, functionalUnit) -> fmap (graphOf functionalUnit processId) <$> supplyFor db sharedSolver demandVec
  where
    asked :: Either ServiceError (ProcessId, Demand, FunctionalUnit)
    asked = do
        (pid, activity) <- resolveActivityAndProcessId db queryText
        demand <- demandFor db pid
        pure (pid, demand, functionalUnitIn db activity)

    graphOf :: FunctionalUnit -> ProcessId -> U.Vector Double -> GraphExport
    graphOf functionalUnit processId supplyVec =
        let supplyList = toList supplyVec
            threshold = sum (map abs supplyList) * (cutoffPercent / 100.0)
            significantActivities = selectSignificantActivities threshold processId supplyList
            nodeIdMap = M.fromList [(pid, idx) | (idx, (pid, _)) <- zip [0 ..] significantActivities]
            edges =
                mapMaybe
                    (mkGraphEdgeFromTriple db nodeIdMap)
                    (U.toList (dbTechnosphereTriples db))
            nodes = zipWith (mkGraphNode db) [0 ..] significantActivities
            unitGroups = buildUnitGroups (map gnUnit nodes)
         in GraphExport nodes edges unitGroups functionalUnit

-- | Classify units into groups for edge width normalization
buildUnitGroups :: [Text] -> M.Map Text Text
buildUnitGroups units =
    M.fromList [(unit, classifyUnit unit) | unit <- L.nub units]
  where
    classifyUnit u
        | u `elem` ["kg", "g", "t", "ton", "metric ton", "Mg"] = "mass"
        | u `elem` ["m3", "l", "L", "litre", "liter", "dm3"] = "volume"
        | u `elem` ["MJ", "kWh", "J", "kJ", "GJ", "Wh"] = "energy"
        | u `elem` ["Bq", "kBq", "MBq"] = "radioactivity"
        | u `elem` ["m2", "ha", "km2", "m2*a", "m2*year"] = "area"
        | u `elem` ["m", "km", "mm", "tkm", "vkm", "pkm"] = "distance"
        | u `elem` ["h", "hr", "hour", "hours", "person*hour"] = "time"
        | otherwise = "other"

-- | Get flow usage count across all activities
getFlowUsageCount :: Database -> UUID -> Int
getFlowUsageCount db flowUUID =
    maybe 0 U.length (M.lookup flowUUID (idxByFlow $ dbIndexes db))

{- | Get flows used by an activity as lightweight summaries. Each exchange
lookup is resolved against the appropriate side (tech vs bio) and wrapped
in 'ApiFlow' to preserve the discriminator for downstream JSON encoders.
An exchange whose flow UUID resolves on neither side becomes an
'ApiUnresolvedFlow' entry rather than being silently dropped – so the
consumer never sees a shorter list than the activity actually carries.
-}
getActivityFlowSummaries :: Database -> Activity -> [FlowSummary]
getActivityFlowSummaries db activity = map mkSummary (exchanges activity)
  where
    mkSummary ex =
        let role = determineFlowRole ex
            exUnit = getUnitNameForExchange (dbUnits db) ex
            fid = exchangeFlowId ex
         in case ex of
                TechnosphereExchange{} -> case M.lookup fid (dbTechFlows db) of
                    Just f -> FlowSummary (ApiTechFlow f) (getUnitNameForTechFlow (dbUnits db) f) (getFlowUsageCount db (tfId f)) role
                    Nothing -> FlowSummary (ApiUnresolvedFlow fid) exUnit 0 role
                BiosphereExchange{} -> case M.lookup fid (dbBioFlows db) of
                    Just f -> FlowSummary (ApiBioFlow f) (getUnitNameForBioFlow (dbUnits db) f) (getFlowUsageCount db (bfId f)) role
                    Nothing -> FlowSummary (ApiUnresolvedFlow fid) exUnit 0 role
                WasteExchange{} -> case M.lookup fid (dbWasteFlows db) of
                    Just f -> FlowSummary (ApiWasteFlow f) (getUnitNameForWasteFlow (dbUnits db) f) (getFlowUsageCount db (wfId f)) role
                    Nothing -> FlowSummary (ApiUnresolvedFlow fid) exUnit 0 role

    determineFlowRole ex
        | exchangeIsReference ex = ReferenceProductFlow
        | exchangeIsInput ex = InputFlow
        | otherwise = OutputFlow

{- | Project matched flows into API results, in the order the filter asks for.

Sorting on the requested column alone leaves flows that share that column in
whatever order the database yields them (their UUID). Seven @Deltamethrin@
flows then arrive interleaved and, since a row shows its medium but not its
sub-compartment, read as duplicates. Every sort key therefore continues with
the remaining displayed fields, so equal-looking rows end up adjacent and
ordered.

With no column asked for, the flows whose name answers the query best come
first ('flowRelevance'), because matching word by word returns far more
than the exact name and a client often reads only the first page. Asking for
a column is asking for that column alone, so the ranking steps aside: a
table sorted by name must stay alphabetical.

Shared by the REST and MCP/CLI search paths, which differ only in how they
paginate.
-}
flowSearchResults :: UnitDB -> (FlowKind -> Maybe Int) -> FlowQuery -> FlowFilter -> [FlowKind] -> [FlowSearchResult]
flowSearchResults units producersOfFlow query FlowFilter{ffKind = kindParam, ffSort = sortParam, ffOrder = orderParam} =
    map snd . L.sortBy (inOrder orderParam (\a b -> compare (sortKey a) (sortKey b))) . map ranked . filter askedFor
  where
    ranked flow = (flowRelevance query (flowFieldsOf flow), toResult flow)
    askedFor flow = kindFilterKeeps kindParam (kindOfFlow flow)
    -- Parsers turn an absent sub-compartment into 'Nothing', never @""@, so
    -- the empty string sorts where 'Nothing' would: ahead of every named one.
    sub = fromMaybe "" . fsrCompartment
    -- A column asked for orders on that column alone, so its key carries a
    -- constant rank; only the default arm ranks.
    sortKey (rank, r) = case sortParam of
        Just "category" -> (0, fsrCategory r, sub r, fsrName r, fsrUnitName r)
        Just "unit" -> (0, fsrUnitName r, fsrName r, fsrCategory r, sub r)
        Just "name" -> (0, fsrName r, fsrCategory r, sub r, fsrUnitName r)
        _ -> (rank, fsrName r, fsrCategory r, sub r, fsrUnitName r)
    -- Three-arm projections from Types are total over FlowKind.
    toResult flow =
        FlowSearchResult
            { fsrId = flowKindId flow
            , fsrName = flowKindName flow
            , fsrKind = kindOfFlow flow
            , fsrCategory = flowKindCategory flow
            , fsrCompartment = flowKindCompartmentSub flow
            , fsrUnitName = flowKindUnitName units flow
            , fsrCas = statedCas (flowKindCAS flow)
            , fsrSynonyms = M.map S.toList (flowKindSynonyms flow)
            , fsrProducerCount = producersOfFlow flow
            }

{- | Search flows (returns same format as API). The query is required by the
type; callers with no query return 'emptyFlowSearchResults' directly.
-}
searchFlows :: ChemSynonyms -> Database -> FlowFilter -> IO (Either ServiceError Value)
searchFlows chemicals db ff@FlowFilter{ffQuery = query, ffLimit = limitParam, ffOffset = offsetParam} = do
    startTime <- getCurrentTime
    let limit = maybe 50 (min 1000) limitParam
        offset = maybe 0 (max 0) offsetParam
        flowQ = flowQueryIn chemicals db query
        allResults = flowSearchResults (dbUnits db) (producerCount db) flowQ ff (findFlowsBySynonym db flowQ)
        total = length allResults
        taken = take (limit + 1) (drop offset allResults)
        hasMore = length taken > limit
    endTime <- getCurrentTime
    let searchTimeMs = realToFrac (diffUTCTime endTime startTime) * 1000 :: Double
    return $ Right $ toJSON $ SearchResults (take limit taken) total offset limit hasMore searchTimeMs

{- | Retrieve activities by BM25 score. Returns pairs already ordered best
first (see 'BM25.ranked'), keeping only the names that hold every word
typed or a close spelling of it: the set a search sorted by name returns.
Scoring alone keeps any name holding one word, so "soft wheat" also listed
every wheat flour, pasta and tortilla, and the count of hundreds that came
with them read as hundreds of candidates.
Returns Nothing when the query tokenizes to nothing (e.g. pure punctuation),
signalling the caller to fall back to the non-BM25 path.
-}
bm25Retrieve :: Database -> Text -> Maybe [(ProcessId, Activity)]
bm25Retrieve db queryText = do
    idx <- dbBM25Index db
    let tokens = Normalize.tokenize queryText
        query = zip tokens (Fuzzy.expandTokensGrouped idx tokens)
        holdsEveryWord = bm25DocsMatchingName idx (map snd query)
    if all (null . snd) query
        then Nothing
        else Just [(fromIntegral i, dbActivities db V.! i) | (i, _) <- BM25.ranked idx query, IS.member i holdsEveryWord]

{- | Set of ProcessIds whose name fuzzy-matches the query, using the same
semantics as @/activities@ BM25 search. @Nothing@ means the retrieval could
not run – no BM25 index (only bare test fixtures; production DBs always
carry one) or a query whose fuzzy expansion is empty. What that means is
the caller's call: 'nameFilterSet' treats a present-but-unmatchable query
as \"reject every pid\", never as \"no filter\".
-}
bm25MatchingPids :: Database -> Text -> Maybe IS.IntSet
bm25MatchingPids db =
    fmap (IS.fromList . map (fromIntegral . fst)) . bm25Retrieve db

{- | BM25/fuzzy membership set for the optional @name@ filter carried on any
activity-oriented filter. Blank/absent queries and DBs without a BM25 index
both collapse to @Nothing@ (⇒ predicate accepts every pid). A present query
whose fuzzy expansion matches nothing yields @Just IS.empty@ (⇒ reject every
pid): a non-matching name must return an empty result, never silently
disable the filter.
-}
nameFilterSet :: Database -> Maybe Text -> Maybe IS.IntSet
nameFilterSet db mq = do
    q <- mq
    guard (not (T.null (T.strip q)))
    _ <- dbBM25Index db
    pure (fromMaybe IS.empty (bm25MatchingPids db q))

{- | BM25 retrieval applies only when the user provided a non-empty name
query, didn't request exact matching, and didn't pick an explicit sort
column. Returns 'Nothing' otherwise so the caller falls back to lex-sorted
field matching.
-}
tryBm25Retrieve :: Database -> SearchFilter -> Maybe [(ProcessId, Activity)]
tryBm25Retrieve db (SearchFilter core exactMatch) = do
    q <- afcName core
    guard (not exactMatch)
    guard (afcSort core /= Just "name" && afcSort core /= Just "location")
    guard (not (T.null (T.strip q)))
    bm25Retrieve db q

{- | Lex-comparator for activity rows. Defaults to name; 'Just "location"'
picks the location key.
-}
activityRowComparator :: Maybe Text -> (ProcessId, Activity) -> (ProcessId, Activity) -> Ordering
activityRowComparator (Just "location") (_, a) (_, b) = compare (activityLocation a) (activityLocation b)
activityRowComparator _ (_, a) (_, b) = compare (activityName a) (activityName b)

{- | Apply pagination (offset / limit, defaulting limit to 20) and emit a
'SearchResults' wrapping the projected page. Pure modulo the supplied
@searchTimeMs@.
-}
paginateSearchResults :: Maybe Int -> Maybe Int -> Double -> ((ProcessId, Activity) -> a) -> [(ProcessId, Activity)] -> SearchResults a
paginateSearchResults offsetParam limitParam searchTimeMs project xs =
    let offset = maybe 0 (max 0) offsetParam
        limit = fromMaybe 20 limitParam
        total = length xs
        page = map project (take limit (drop offset xs))
        hasMore = offset + limit < total
     in SearchResults page total offset limit hasMore searchTimeMs

{- | Search activities (returns same format as API). The exact-match toggle is
carried on 'SearchFilter' itself, so there is no separate positional flag.
-}
searchActivities :: Geographies -> Database -> SearchFilter -> IO (Either ServiceError Value)
searchActivities geographies db sFilter@(SearchFilter core _) = do
    startTime <- getCurrentTime
    let allResults = activityMatches geographies db sFilter
    endTime <- getCurrentTime
    let searchTimeMs = realToFrac (diffUTCTime endTime startTime) * 1000 :: Double
        results = paginateSearchResults (afcOffset core) (afcLimit core) searchTimeMs (uncurry (mkActivitySummary db)) allResults
    pure $ Right $ toJSON results

{- | Every activity row a filter matches, in the order the search presents
them.

Split out of 'searchActivities' so a caller that only wants how many there
are counts the same rows the list would show. Two matchers would drift, and a
tab counter disagreeing with the tab it labels is worse than no counter.
-}
activityMatches :: Geographies -> Database -> SearchFilter -> [(ProcessId, Activity)]
activityMatches geographies db sFilter@(SearchFilter core exactMatch) =
    filter (survivesExclusions geographies db (placeReading exactMatch) (afcExcluded core)) (positiveMatches geographies db sFilter)

{- | The rows a filter asks for, before its exclusions take any away, in the
order the search presents them.

A name exclusion is answered by this, never by 'activityMatches', so an
exclusion cannot be asked to exclude.
-}
positiveMatches :: Geographies -> Database -> SearchFilter -> [(ProcessId, Activity)]
positiveMatches geographies db sFilter@(SearchFilter core exactMatch) =
    identified ++ filter (not . alreadyIdentified) searched
  where
    -- The blocks the query names by identifier, ahead of the search rather than
    -- instead of it: a database whose identifiers are bare numbers would
    -- otherwise let one of them swallow a perfectly ordinary query for that
    -- number. Their own order is the answer (named outright, then named in
    -- part), so the caller's sort no more applies here than on the BM25 branch.
    identified :: [(ProcessId, Activity)]
    identified = structured exactMatch (foldMap (activitiesIdentifiedBy reach (dbActivities db)) (afcName core))

    reach :: IdentifierReach
    reach = if exactMatch then WholeIdentifier else WholeOrFragment

    alreadyIdentified :: (ProcessId, Activity) -> Bool
    alreadyIdentified (pid, _) = IS.member (fromIntegral pid) identifiedPids

    identifiedPids :: IS.IntSet
    identifiedPids = IS.fromList [fromIntegral pid | (pid, _) <- identified]

    searched :: [(ProcessId, Activity)]
    searched = case tryBm25Retrieve db sFilter of
        -- BM25 path: ranked candidates → structured filters → preserve score order.
        Just ranked -> structured False ranked
        -- Non-BM25 path: AND-of-tokens name filter + lex sort.
        Nothing ->
            L.sortBy ordered (findActivitiesByFields geographies db (afcName core) (afcLocation core) (afcProduct core) (afcClassifications core) exactMatch)

    structured :: Bool -> [(ProcessId, Activity)] -> [(ProcessId, Activity)]
    structured = applyStructuredFilters geographies db (afcLocation core) (afcProduct core) (afcClassifications core)

    ordered :: (ProcessId, Activity) -> (ProcessId, Activity) -> Ordering
    ordered = inOrder (afcOrder core) (activityRowComparator (afcSort core))

{- | Whether a row stays once the exclusions have taken theirs away.

Partly applied to the exclusions, it works out once which rows the names
remove, then answers for as many rows as it is asked about.
-}
survivesExclusions :: Geographies -> Database -> PlaceReading -> Exclusions -> (ProcessId, Activity) -> Bool
survivesExclusions geographies db reading ex = \(pid, activity) ->
    not (IS.member (fromIntegral pid) namedOut || excludedByPlaceOrClass geographies reading ex activity)
  where
    namedOut :: IS.IntSet
    namedOut = excludedByName geographies db (exNames ex)

{- | How an excluded place is read: as that place alone, the way an exact
search reads its place, or with every place that answers for it.
-}
data PlaceReading = PlaceAlone | PlaceAndWithin
    deriving (Eq, Show)

-- | The reading of a place that a search's @exact@ flag asks for.
placeReading :: Bool -> PlaceReading
placeReading exact = if exact then PlaceAlone else PlaceAndWithin

-- | Whether an excluded place takes an activity's place.
inPlace :: Geographies -> PlaceReading -> Text -> Text -> Bool
inPlace geographies = \case
    PlaceAlone -> locationIs
    PlaceAndWithin -> locationAnswers geographies

-- | Whether a place or a classification exclusion removes an activity.
excludedByPlaceOrClass :: Geographies -> PlaceReading -> Exclusions -> Activity -> Bool
excludedByPlaceOrClass geographies reading ex activity =
    any (\place -> inPlace geographies reading place (activityLocation activity)) (exLocations ex)
        || any (`classificationMatches` activityClassification activity) (exClassifications ex)

{- | The exclusions that leave out no process of the database at all, each in
words a person can find in the request. A delete refuses them: an exclusion
with a misspelt name or place removes nothing, so the delete takes what it was
meant to keep.
-}
idleExclusions :: Geographies -> Database -> PlaceReading -> Exclusions -> [Text]
idleExclusions geographies db reading ex =
    ["the name '" <> name <> "'" | name <- exNames ex, IS.null (excludedByName geographies db [name])]
        <> ["the location '" <> place <> "'" | place <- exLocations ex, not (any (inPlace geographies reading place . activityLocation) activities)]
        <> [ "the classification " <> clfSystem f <> " '" <> clfValue f <> "'"
           | f <- exClassifications ex
           , not (any (classificationMatches f . activityClassification) activities)
           ]
  where
    activities :: [Activity]
    activities = V.toList (dbActivities db)

-- | The processes a search for each of the names, taken alone, finds.
excludedByName :: Geographies -> Database -> [Text] -> IS.IntSet
excludedByName geographies db names =
    IS.fromList
        [ fromIntegral pid
        | name <- names
        , (pid, _) <- positiveMatches geographies db (SearchFilter (nameAlone name) False)
        ]

-- | A filter that asks for a name and nothing else.
nameAlone :: Text -> ActivityFilterCore
nameAlone name =
    ActivityFilterCore
        { afcName = Just name
        , afcLocation = Nothing
        , afcProduct = Nothing
        , afcClassifications = []
        , afcExcluded = noExclusions
        , afcLimit = Nothing
        , afcOffset = Nothing
        , afcSort = Nothing
        , afcOrder = Forward
        }

{- | The processes a caller names, in the order named, through the search's
place, product and classification filters, read as exactly as the search
reads them, and through its exclusions.

The name filter does not apply, nor the sort: a caller that already knows
which processes it wants (ranked by some measure of its own) asks for their
rows, and the order it gives is the answer. A name to leave out still does:
it removes rows, it does not choose them. A process the database does not
hold is left out, the way a search leaves out what it does not find.
-}
activitiesNamed :: Geographies -> Database -> SearchFilter -> [ProcessId] -> [(ProcessId, Activity)]
activitiesNamed geographies db (SearchFilter core exactMatch) =
    filter (survivesExclusions geographies db (placeReading exactMatch) (afcExcluded core))
        . applyStructuredFilters geographies db (afcLocation core) (afcProduct core) (afcClassifications core) exactMatch
        . mapMaybe (\pid -> (,) pid <$> findActivityByProcessId db pid)

{- | The processes a list of identifiers names, for 'activitiesNamed'. One the
database does not hold is left out; one that is malformed, or names an
activity without saying which of its products, is refused, since the caller
asked for something that cannot be answered.
-}
processesNamed :: Database -> [Text] -> Either ServiceError [ProcessId]
processesNamed db = fmap catMaybes . traverse named
  where
    named :: Text -> Either ServiceError (Maybe ProcessId)
    named ref = case resolveActivityAndProcessId db ref of
        Right (pid, _) -> Right (Just pid)
        Left (ActivityNotFound _) -> Right Nothing
        Left refused -> Left refused

-- | One page of 'activitiesNamed', for the identifiers a caller gave.
searchNamed :: Geographies -> Database -> SearchFilter -> [Text] -> Either ServiceError (SearchResults ActivitySummary)
searchNamed geographies db sf@(SearchFilter core _) refs = do
    pids <- processesNamed db refs
    pure (paginateSearchResults (afcOffset core) (afcLimit core) 0 (uncurry (mkActivitySummary db)) (activitiesNamed geographies db sf pids))

{- | How many of each thing one query finds, for the three tabs of a search
box.

The three are disjoint and together cover the database: a process is an
activity row, a product is a technosphere flow, and a flow is what is
exchanged with nature or discarded. Answered in one call because three tabs
should not cost three round trips per keystroke.
-}
data SearchCounts = SearchCounts
    { scProcesses :: !Int
    , scProducts :: !Int
    , scFlows :: !Int
    }
    deriving (Eq, Show)

{- | How a caller is going to list the processes it is about to count.

Exactness decides which rows match: an exact search compares whole names,
any other keeps the names holding every word. The sort only orders those rows,
ranked or by name, so it no longer changes the count; it is still carried
because the HTTP route takes it alongside the search it counts.
-}
data CountAs = CountAs
    { caSort :: !(Maybe Text)
    , caExact :: !Bool
    }

-- | Counted the way the default listing lists.
countAsListed :: CountAs
countAsListed = CountAs{caSort = Nothing, caExact = False}

-- | The counts one query finds. The query is required: an empty box has nothing to count.
searchCounts :: Geographies -> ChemSynonyms -> Database -> CountAs -> Text -> SearchCounts
searchCounts geographies chemicals db listedAs query =
    SearchCounts
        { scProcesses = length (activityMatches geographies db (nameOnly query))
        , scProducts = count KindTechnosphere
        , scFlows = length matchedFlows - count KindTechnosphere
        }
  where
    matchedFlows :: [FlowKind]
    matchedFlows = findFlowsBySynonym db (flowQueryIn chemicals db query)

    count :: ExchangeKind -> Int
    count kind = length (filter ((== kind) . kindOfFlow) matchedFlows)

    -- The tab counters describe one search box, so only the name is filtered
    -- on; the sort and exactness come from the caller because they decide
    -- which matcher runs.
    nameOnly :: Text -> SearchFilter
    nameOnly q =
        SearchFilter
            { sfCore = (nameAlone q){afcSort = caSort listedAs}
            , sfExactMatch = caExact listedAs
            }

-- | List all classification systems and their distinct values for a database
getClassifications :: Database -> [ClassificationSystem]
getClassifications db =
    let activities = V.toList (dbActivities db)
        -- Collect all (system, value) pairs
        allPairs = concatMap (M.toList . activityClassification) activities
        -- Group by system: system -> [value]
        bySystem = M.fromListWith (++) [(sys, [val]) | (sys, val) <- allPairs]
     in [ ClassificationSystem sys (L.sort $ L.nub vals) (length vals)
        | (sys, vals) <- L.sortOn fst (M.toList bySystem)
        ]

{- | Consumer-side flow UUIDs on @activity@ that the load-time cross-DB linker
has explicitly resolved via 'dbCrossDBLinks'. Used to distinguish a *true*
cut-off / orphan from an exchange whose demand is routed to a supplier in
another loaded database (and therefore contributes to the score via the
matrix path). Empty when the activity has no entry in the process-id table.
-}
crossDBResolvedFlowIds :: Database -> Activity -> S.Set UUID
crossDBResolvedFlowIds db activity =
    case prActivity <$> (findProcessIdForActivity db activity >>= processIdToRef db) of
        Nothing -> S.empty
        Just actUUID ->
            S.fromList
                [ cdlConsumerFlowId link
                | link <- dbCrossDBLinks db
                , cdlConsumerActUUID link == actUUID
                , cdlConsumerFlowId link /= UUID.nil
                ]

{- | Build the list of orphan waste exchanges on an activity – waste flows the
dataset author left unmodelled (no in-database link to a treatment activity,
and no explicit cross-DB match either). These contribute 0 to LCIA scores;
surfacing them lets consumers see what is excluded rather than silently
undercounting. Waste exchanges already routed to another database via
'dbCrossDBLinks' are excluded – they do contribute to the score and are
therefore not cut-offs.
-}
buildCutoffWaste :: Database -> Activity -> [CutoffWasteFlow]
buildCutoffWaste db activity =
    let resolved = crossDBResolvedFlowIds db activity
     in [ CutoffWasteFlow
            { cwfFlowId = fid
            , cwfFlowName = maybe (unresolvedName fid) wfName mFlow
            , cwfAmount = amt
            , cwfUnit = maybe "" (lookupUnitName . wfUnitId) mFlow
            }
        | WasteExchange{waActivityLinkId = lid, waIsInput = False, waFlowId = fid, waAmount = amt} <- nonPlainExchanges activity
        , isNothing lid
        , not (S.member fid resolved)
        , let mFlow = M.lookup fid (dbWasteFlows db)
        ]
  where
    unresolvedName fid = "<unresolved waste " <> UUID.toText fid <> ">"
    lookupUnitName uid = maybe "" unitName (M.lookup uid (dbUnits db))

{- | Extended metadata for an activity. Cross-DB-resolved waste exchanges count
as @pmWasteExchangesLinked@, not @pmWasteExchangesOrphan@, so the metric
matches what the score actually consumes.
-}
calculateActivityMetadata :: Database -> Activity -> ActivityMetadata
calculateActivityMetadata db activity =
    let allExchanges = exchanges activity
        uniqueFlows = S.size (S.fromList [exchangeFlowId ex | ex <- allExchanges])
        techInputs = length [ex | ex <- allExchanges, isTechnosphereExchange ex, exchangeIsInput ex, not (exchangeIsReference ex)]
        bioExchanges = length [ex | ex <- allExchanges, isBiosphereExchange ex]
        resolved = crossDBResolvedFlowIds db activity
        wasteExchanges = [(fid, linkId) | WasteExchange{waFlowId = fid, waActivityLinkId = linkId} <- allExchanges]
        wasteLinked = length [() | (fid, linkId) <- wasteExchanges, isJust linkId || S.member fid resolved]
        wasteOrphan = length wasteExchanges - wasteLinked
        refProduct = exchangeFlowId <$> L.find exchangeIsReference allExchanges
     in ActivityMetadata
            { pmTotalFlows = uniqueFlows
            , pmTechnosphereInputs = techInputs
            , pmBiosphereExchanges = bioExchanges
            , pmWasteExchangesLinked = wasteLinked
            , pmWasteExchangesOrphan = wasteOrphan
            , pmHasReferenceProduct = isJust refProduct
            , pmReferenceProductFlow = refProduct
            }

-- | Generate links to sub-resources for an activity
generateActivityLinks :: Text -> ActivityLinks
generateActivityLinks uuid =
    ActivityLinks
        { plFlowsUrl = "/api/v1/activity/" <> uuid <> "/flows"
        , plInputsUrl = "/api/v1/activity/" <> uuid <> "/inputs"
        , plOutputsUrl = "/api/v1/activity/" <> uuid <> "/outputs"
        , plReferenceProductUrl = Just ("/api/v1/activity/" <> uuid <> "/reference-product")
        }

-- | Calculate activity statistics
calculateActivityStats :: Activity -> ActivityStats
calculateActivityStats activity =
    ActivityStats
        { psInputCount = length $ filter exchangeIsInput (exchanges activity)
        , psOutputCount = length $ filter (not . exchangeIsInput) (exchanges activity)
        , psTotalExchanges = length (exchanges activity)
        , psLocation = activityLocation activity
        }

{- | Convert Activity to ActivityForAPI with unit names
Note: This function requires the ProcessId to get the activity UUID
-}
convertActivityForAPI :: Database -> ProcessId -> Activity -> ActivityForAPI
convertActivityForAPI db processId activity =
    let allProducts = case processIdToRef db processId of
            Just ref -> getAllProductsForActivity db (prActivity ref)
            Nothing -> []
        -- A reference whose flow is unknown has no name, and is reported as absent.
        namedProduct = mfilter (not . T.null . rpName) (referenceProductOf (dbTechFlows db) (dbUnits db) activity)
        linkMap = buildCrossDBLinkMap db processId
     in ActivityForAPI
            { pfaProcessId = processIdToText db processId
            , pfaActivityName = activityName activity
            , pfaDescription = activityDescription activity
            , pfaDocumentation = activityDocumentation activity
            , pfaDates = activityDates activity
            , pfaEdition = editionForAPI (activityEdition activity)
            , pfaQualityRating = qualityRatingForAPI (activityQuality activity)
            , pfaSynonyms = activitySynonyms activity
            , pfaClassifications = activityClassification activity
            , pfaLocation = activityLocation activity
            , pfaUnit = activityUnit activity
            , pfaProductName = rpName <$> namedProduct
            , pfaProductAmount = rpAmount <$> namedProduct
            , pfaProductUnit = rpUnit <$> namedProduct
            , pfaAllProducts = allProducts
            , pfaExchanges = zipWith (toExchangeWithUnit db linkMap) [0 ..] (exchanges activity)
            , pfaNativeType = activityNativeType activity
            , pfaWithheld = Nothing
            , pfaParameters = parametersForAPI (activityParameters activity)
            , pfaDatabaseParameters = parametersForAPI (databaseParametersRead activity (dbParameters db))
            , pfaNativeId = activityNativeId activity
            }

-- | Each criterion rated, in the words a request sets it in.
qualityRatingForAPI :: QualityRating -> M.Map Text Text
qualityRatingForAPI q = M.fromList [(etName stated, value) | stated <- map entryText (qualityEntries q), Just value <- [etValue stated]]

editionForAPI :: Edition -> EditionAPI
editionForAPI edition =
    EditionAPI
        { edaReferenceYear = yearNumber <$> edReferenceYear edition
        , edaValidUntil = yearNumber <$> edValidUntil edition
        , edaVersion = writtenDatasetVersion <$> edVersion edition
        }

-- | Parameters by name, as the API shows them.
parametersForAPI :: M.Map Text Parameter -> [ParameterAPI]
parametersForAPI = map shown . M.toList
  where
    shown :: (Text, Parameter) -> ParameterAPI
    shown (name, Parameter{parameterDefinition = definition, parameterUnit = unit, parameterDescription = told}) =
        let shell = ParameterAPI{prmName = name, prmValue = Nothing, prmFormula = Nothing, prmUnit = unit, prmDescription = told, prmUncertainty = Nothing}
         in case definition of
                InputParameter value spread -> shell{prmValue = Just value, prmUncertainty = spread}
                CalculatedParameter formula value -> shell{prmValue = value, prmFormula = Just formula}

{- | An activity as its database's licence lets it be read. Under a licence that
keeps the amounts of its exchanges, the exchanges are named without them, which
says what the process is made of without handing out the recipe. Its
parameters are left out too, since their values give the amounts away. The reference
line is left out: the product names it already, and read as an input it would
count a treatment's waste among what the process consumes.

Applied by each surface after its own filters, which read the full exchanges.
-}
withholdExchangeAmounts :: Text -> Licence -> ActivityInfo -> ActivityInfo
withholdExchangeAmounts dbName licence info
    | granted licence ReadInventory = info
    | otherwise =
        info
            { piActivity =
                activity
                    { pfaExchanges = []
                    , pfaParameters = []
                    , pfaDatabaseParameters = []
                    , pfaWithheld = Just (WithheldExchanges (withheldSentence dbName ReadInventory) (map exchangeNameOf (filter (not . exchangeIsReference . ewuExchange) (pfaExchanges activity))))
                    }
            }
  where
    activity = piActivity info

{- | A score as its database's licence lets it be read: under a licence that
keeps what weighs in its scores, the score stays and its contributors go.
-}
withholdContributors :: Text -> Licence -> LCIAResult -> LCIAResult
withholdContributors dbName licence result
    | granted licence SeeDetailedScores = result
    | otherwise = result{lrTopContributors = [], lrWithheldDatabases = [], lrWithheld = Just (withheldSentence dbName SeeDetailedScores)}

{- | A score's probable misses under its database's licence: a miss carries an
amount of the inventory, so a licence keeping those keeps the misses.
-}
withholdMisses :: Text -> Licence -> LCIAResult -> LCIAResult
withholdMisses dbName licence result
    | granted licence ReadInventory = result
    | otherwise = result{lrProbableMisses = withheldToo <$> lrProbableMisses result}
  where
    -- The database asked comes first, before the dependencies already keeping theirs.
    withheldToo misses = missesWithheld (dbName : pmsWithheld misses)

-- | The probable misses of a score as a reply carries them: the ten biggest worth saying.
missesShown :: UnitDB -> Double -> [Mapping.ProbableMiss] -> ProbableMisses
missesShown units score misses =
    ProbableMisses
        { pmsShown = map entry shown
        , pmsMore = length rest
        , pmsWithheld = []
        }
  where
    (shown, rest) = splitAt 10 (Mapping.missesWorthSaying score misses)
    entry m =
        let flow = Mapping.pmFlow m
         in ProbableMissEntry
                { pmeFlowId = UUID.toText (bfId flow)
                , pmeFlowName = bfName flow
                , pmeCategory = bfCompartmentName flow
                , pmeCompartment = bfCompartmentSub flow
                , pmeQuantity = Mapping.pmQuantity m
                , pmeUnit = getUnitNameForBioFlow units flow
                , pmeWrittenAs = Mapping.slWrittenAs (Mapping.pmLines m)
                , pmeWrittenAt = [sub | Subcompartment sub <- Mapping.slWrittenAt (Mapping.pmLines m)]
                , pmeFactor = Mapping.slFactor (Mapping.pmLines m)
                , pmeUpTo = Mapping.pmUpTo m
                , pmeUpToSharePct = if score /= 0 then Mapping.pmUpTo m / score * 100 else 0
                }

-- | No probable miss shown, the databases named keeping the amounts of their exchanges.
missesWithheld :: [Text] -> ProbableMisses
missesWithheld names = ProbableMisses{pmsShown = [], pmsMore = 0, pmsWithheld = [withheldSentence name ReadInventory | name <- names]}

{- | The line each dependency that keeps its detail is answered as, its share
taken of the score its part belongs to.
-}
withheldShares :: Double -> [PartScore] -> [WithheldShare]
withheldShares total parts =
    [ WithheldShare
        { wsDatabase = name
        , wsContribution = c
        , wsSharePct = if total /= 0 then c / total * 100 else 0
        , wsReason = withheldSentence name SeeDetailedScores
        }
    | PartScore{psDatabase = name, psScore = c} <- parts
    ]

{- | Every score of a batch trimmed the same way, and its unlinked waste, whose
amounts are exchange amounts, gone under a licence that keeps those. What each
line adds to a score goes under either: divided by its supplier's public score,
it gives the line's amount.
-}
withholdBatch :: Text -> Licence -> LCIABatchResult -> LCIABatchResult
withholdBatch dbName licence batch =
    batch
        { lbrResults = map (withholdLines . withholdMisses dbName licence . withholdContributors dbName licence) (lbrResults batch)
        , lbrCutoffWaste = if amountsShown then lbrCutoffWaste batch else []
        , lbrWithheld = [withheldSentence dbName p | p <- [SeeDetailedScores, ReadInventory], not (granted licence p)]
        }
  where
    amountsShown :: Bool
    amountsShown = granted licence ReadInventory

    withholdLines :: LCIAResult -> LCIAResult
    withholdLines result
        | amountsShown && granted licence SeeDetailedScores = result
        | otherwise = result{lrExchangeContributions = []}

exchangeNameOf :: ExchangeWithUnit -> ExchangeName
exchangeNameOf ewu =
    ExchangeName
        { xnFlowName = ewuFlowName ewu
        , xnUnitName = ewuUnitName ewu
        , xnKind = exchangeKindOf (ewuExchange ewu)
        , xnIsInput = exchangeIsInput (ewuExchange ewu)
        , xnCompartment = ewuCompartment ewu
        , xnTargetActivityName = ewuTargetActivityName ewu
        , xnTargetLocation = ewuTargetLocation ewu
        , xnTargetProcessId = ewuTargetProcessId ewu
        }

{- | Resolved target activity for a technosphere or waste exchange. Either all
three fields are present (Just TargetRef) or none (Nothing) – the formerly
correlated triple of Maybes can no longer drift apart.
-}
data TargetRef = TargetRef
    { trName :: !Text
    , trLocation :: !Text
    , trProcessId :: !Text
    }

activityToTarget :: Database -> ProcessId -> Activity -> TargetRef
activityToTarget db pid act =
    TargetRef (activityName act) (activityLocation act) (processIdToText db pid)

crossDBLinkToTarget :: CrossDBLink -> TargetRef
crossDBLinkToTarget link =
    TargetRef
        (cdlFlowName link)
        (cdlLocation link)
        (supplierRefText link)

-- | The target one row names, when that row is in the database.
targetOf :: Database -> ProcessId -> Maybe TargetRef
targetOf db pid = activityToTarget db pid <$> getActivity db pid

{- | SimaPro path: resolve a target by product flow UUID. The index answers a
flow one row produces; a flow several rows produce names none of them, and the
caller says so rather than electing one. It used to elect the one whose unit
was dimensionally compatible with the input, a rule written when the unit was
part of a flow identifier and two spellings of one product were two flows.
-}
resolveByProductFlow :: Database -> UUID -> Maybe TargetRef
resolveByProductFlow db fId = findProcessIdByProductFlow db fId >>= targetOf db

-- | Cross-database link resolution (orphan waste outputs, missing tech links).
resolveByCrossDBLink :: M.Map UUID CrossDBLink -> UUID -> Maybe TargetRef
resolveByCrossDBLink links fId = crossDBLinkToTarget <$> M.lookup fId links

{- | The producer the matrix routes this exchange through: 'findProducer' is the
same function the triples are built with, so a target named here is the row the
score charged. The activity UUID alone would answer with an arbitrary product of
a multi-product activity, and would name a treatment for a pair the matrix never
routed.
-}
resolveByRoutedProducer :: Database -> Exchange -> Maybe TargetRef
resolveByRoutedProducer db ex = findProducer (dbProcessIdLookup db) ex >>= targetOf db

{- | The target an incoming link names: the routed row, else the row its
activity UUID alone names ('linkedProducer'). An input's link is a statement
about where the flow comes from, so answering it with a row of the right
activity but the wrong product is what this replaces.
-}
resolveByLinkedProducer :: Database -> Exchange -> Maybe TargetRef
resolveByLinkedProducer db ex = linkedProducer db ex >>= targetOf db

{- | Resolve the target activity (if any) for one exchange. Technosphere broken
links (linkId set but unresolvable here) do NOT fall through to the
product-flow path, only to the cross-DB link the loader charged for them.
Every linked arm resolves the way the matrix
routes it; a waste output is the one that stops there, with no fallback to the
activity UUID, because a link it cannot route is a treatment this database does
not hold and reporting a row for it would hide that.
-}
resolveTarget ::
    Database ->
    M.Map UUID CrossDBLink ->
    Exchange ->
    Maybe TargetRef
resolveTarget db links = \case
    ex@TechnosphereExchange{techRole = role, techActivityLinkId = lid, techFlowId = fid}
        | role /= Input && role /= ReferenceInput -> Nothing
        -- A named activity this database does not hold was linked by its product in another.
        | isJust lid -> resolveByLinkedProducer db ex <|> resolveByCrossDBLink links fid
        | otherwise -> resolveByProductFlow db fid <|> resolveByCrossDBLink links fid
    BiosphereExchange{} -> Nothing
    -- A named treatment this database does not hold was linked in another, as an input's supplier is.
    ex@WasteExchange{waIsInput = True, waActivityLinkId = lid, waFlowId = fid}
        | isJust lid -> resolveByLinkedProducer db ex <|> resolveByCrossDBLink links fid
        | otherwise -> Nothing
    -- An output's link names the activity that treats the waste, exactly as an
    -- input's names the one that supplies it. Reading it as no target at all
    -- makes a linked waste output indistinguishable from a final waste flow,
    -- which is what a consumer reports when nothing treats a waste. A named
    -- treatment this database does not hold falls through to the cross-DB link
    -- the loader built for it, for the same reason as everywhere here: the row
    -- named must be the row the score charged, and that link is charged.
    ex@WasteExchange{waIsInput = False, waActivityLinkId = lid, waFlowId = fid}
        | isJust lid -> resolveByRoutedProducer db ex <|> resolveByCrossDBLink links fid
        | otherwise -> resolveByCrossDBLink links fid

{- | What a waste line does, given the target 'resolveTarget' found for it.
'Nothing' on every other kind, which is what makes the field a statement about
waste rather than a target-shaped restatement of the three fields next to it.

The distinction the caller cannot make for itself is the last two: an output
naming no treatment describes an end-of-life flow completely, while an output
whose named treatment resolved to nothing is a gap in what was loaded. Both
arrive with no target.
-}
wasteRoleOf :: Maybe TargetRef -> Exchange -> Maybe WasteRole
wasteRoleOf target = \case
    TechnosphereExchange{} -> Nothing
    BiosphereExchange{} -> Nothing
    -- EcoSpold 2 writes the waste it sends as an input of the treatment's own
    -- negative product, so an input naming a treatment is sent, as an output is.
    WasteExchange{waSupplierClaim = claim, waIsInput = isInput}
        | isJust target -> Just SentToTreatment
        | namesATreatment claim -> Just TreatmentNotLoaded
        | isInput -> Just TreatsWaste
        | otherwise -> Just FinalWasteFlow
  where
    -- What the source said, not what linking made of it: a treatment named and
    -- since deleted still leaves a row that named one.
    namesATreatment :: SupplierClaim -> Bool
    namesATreatment = \case
        ClaimById _ -> True
        ClaimByName _ -> True
        ClaimByNameAlone _ -> True
        ClaimByDatasetNumber _ -> True
        ClaimByProduct -> False

{- | Flow name + (biosphere-only) compartment. Each variant has exactly one
flow side by construction, so no Maybe-merge is needed downstream.
-}
resolveFlow :: Database -> Exchange -> Maybe (Text, Maybe Compartment)
resolveFlow db exchange = do
    fk <- lookupExchangeFlow db exchange
    pure (flowKindName fk, flowKindCompartment fk)

{- | Build the cross-DB link map for one activity, keyed by consumer flow UUID.
UUIDs are unique across flow kinds, so a tech and a waste link on the same
activity cannot collide here.
-}
buildCrossDBLinkMap :: Database -> ProcessId -> M.Map UUID CrossDBLink
buildCrossDBLinkMap db pid = case prActivity <$> processIdToRef db pid of
    Just actUUID ->
        M.fromList
            [ (cdlConsumerFlowId link, link)
            | link <- dbCrossDBLinks db
            , cdlConsumerActUUID link == actUUID
            , cdlConsumerFlowId link /= UUID.nil
            ]
    Nothing -> M.empty

{- | Every activity's cross-DB links, keyed by consumer activity UUID, then by
consumer flow UUID. Built once by a caller that reads many activities, where
'buildCrossDBLinkMap' would walk every link for each of them.
-}
crossDBLinkIndex :: Database -> M.Map UUID (M.Map UUID CrossDBLink)
crossDBLinkIndex db =
    M.fromListWith
        M.union
        [ (cdlConsumerActUUID link, M.singleton (cdlConsumerFlowId link) link)
        | link <- dbCrossDBLinks db
        , cdlConsumerFlowId link /= UUID.nil
        ]

-- | One activity's links, read from 'crossDBLinkIndex'.
crossDBLinksOf :: Database -> M.Map UUID (M.Map UUID CrossDBLink) -> ProcessId -> M.Map UUID CrossDBLink
crossDBLinksOf db index pid = fromMaybe M.empty (processIdToRef db pid >>= \ref -> M.lookup (prActivity ref) index)

toExchangeWithUnit ::
    Database ->
    M.Map UUID CrossDBLink ->
    Int ->
    Exchange ->
    ExchangeWithUnit
toExchangeWithUnit db links position exchange =
    -- Surface the raw UUID when the flow does not resolve – a clear failure
    -- the consumer can debug, not a silent "unknown".
    let unresolvedName = unresolvedFlowName (exchangeFlowId exchange)
        (flowName, compartment) = fromMaybe (unresolvedName, Nothing) (resolveFlow db exchange)
        target = resolveTarget db links exchange
     in ExchangeWithUnit
            { ewuPosition = position
            , ewuExchange = exchange
            , ewuUnitName = getUnitNameForExchange (dbUnits db) exchange
            , ewuFlowName = flowName
            , ewuCompartment = compartment
            , ewuCas = lookupExchangeFlow db exchange >>= statedCas . flowKindCAS
            , ewuTargetActivityName = trName <$> target
            , ewuTargetLocation = trLocation <$> target
            , ewuTargetProcessId = trProcessId <$> target
            , ewuWasteRole = wasteRoleOf target exchange
            , ewuExComment = exchangeComment exchange
            , ewuPedigree = exchangePedigree exchange
            , ewuSelector = selectorAPI <$> lineSelector exchange
            }

{- | Get reference product name from activity exchanges. Reference products
are always technosphere.
-}
getReferenceProductName :: TechFlowDB -> Activity -> Maybe Text
getReferenceProductName flows activity = do
    ex <- L.find exchangeIsReference (nonPlainExchanges activity)
    tfName <$> M.lookup (exchangeFlowId ex) flows

{- | The product an activity's reference exchange declares: what it makes, how
much of it the source states, in which unit.
-}
data ReferenceProductInfo = ReferenceProductInfo
    { rpName :: !Text
    -- ^ Empty when the reference exchange names a flow the tech-flow table does not hold.
    , rpAmount :: !Double
    , rpUnit :: !Text
    }

-- | 'Nothing' when no exchange of the activity is its reference.
referenceProductOf :: TechFlowDB -> UnitDB -> Activity -> Maybe ReferenceProductInfo
referenceProductOf flows units activity = describe <$> L.find exchangeIsReference (nonPlainExchanges activity)
  where
    describe :: Exchange -> ReferenceProductInfo
    describe ex =
        ReferenceProductInfo
            { rpName = maybe "" tfName (M.lookup (exchangeFlowId ex) flows)
            , rpAmount = exchangeAmount ex
            , rpUnit = getUnitNameForExchange units ex
            }

{- | What a wire record whose product fields are not optional ('ActivitySummary',
'ConsumerResult') says of an activity with no reference product: an unnamed
product, one of it, in no unit.
-}
summaryProduct :: Maybe ReferenceProductInfo -> ReferenceProductInfo
summaryProduct = fromMaybe (ReferenceProductInfo "" 1.0 "")

{- | The functional unit a score is reported against: one unit of the
activity's reference product.

Never the amount the source declared. "Database.MatrixBuild" divides every
coefficient of a column by that amount, so a coproduct a source states at
0.0686462 kg is still scored per kilogram, and a reference product ingested
as 3.6 mj is still scored per megajoule. Reporting the declared amount here
described the block, not the number beside it.

A reference product the tech-flow table does not name takes the activity's
name. A reference exchange whose unit the table lacks, or holds only as an
empty name or the placeholder a parser writes for a blank one, takes the
activity's own reference unit, which is all the source gave and may itself be
empty or that placeholder. A score is never refused for lacking a unit.
-}
functionalUnitOf :: TechFlowDB -> UnitDB -> Activity -> FunctionalUnit
functionalUnitOf flows units activity =
    FunctionalUnit
        { fuUnit = fromMaybe (activityUnit activity) referenceUnit
        , fuProduct = fromMaybe (activityName activity) (getReferenceProductName flows activity >>= unlessEmpty)
        }
  where
    referenceUnit :: Maybe Text
    referenceUnit = do
        ex <- L.find exchangeIsReference (nonPlainExchanges activity)
        unit <- getUnitForExchange units ex
        guard (not (isPlaceholderUnit unit))
        unlessEmpty (unitName unit)

    unlessEmpty :: Text -> Maybe Text
    unlessEmpty text = text <$ guard (not (T.null text))

-- | The functional unit of an activity of a database.
functionalUnitIn :: Database -> Activity -> FunctionalUnit
functionalUnitIn db = functionalUnitOf (dbTechFlows db) (dbUnits db)

{- | Build an 'ActivitySummary' from a (ProcessId, Activity) pair. Encapsulates
the reference-product + allocation + native-type projection shared by
search results, supply-chain entries, inventory metadata, and exchange-target
navigation. Uses @dbUnits db@ for the unit DB – callers needing a merged
cross-DB unit DB build the record by hand.
-}
mkActivitySummary :: Database -> ProcessId -> Activity -> ActivitySummary
mkActivitySummary db processId activity =
    let refProduct = summaryProduct (referenceProductOf (dbTechFlows db) (dbUnits db) activity)
        block = sourceBlockOf db processId
     in ActivitySummary
            { prsProcessId = processIdToText db processId
            , prsActivityName = activityName activity
            , prsLocation = activityLocation activity
            , prsProductName = rpName refProduct
            , prsProductAmount = rpAmount refProduct
            , prsProductUnit = rpUnit refProduct
            , prsAllocationPercent = dsPercent <$> activityReferenceShare activity
            , prsAllocationBy = dsBy =<< activityReferenceShare activity
            , prsAllocationFormula = dsFormula =<< activityReferenceShare activity
            , prsMassAllocationPercent = Nothing
            , prsNativeType = activityNativeType activity
            , prsBlock = sbName block
            , prsBlockProducts = sbProducts block
            }

{- | Placeholder summary surfaced when the products index points at a
ProcessId that no longer resolves to an Activity. Carries the raw pid so the
consumer can debug, rather than silently dropping the entry.
-}
unknownActivitySummary :: Database -> ProcessId -> ActivitySummary
unknownActivitySummary db pid =
    ActivitySummary
        { prsProcessId = processIdToText db pid
        , prsActivityName = "Unknown"
        , prsLocation = ""
        , prsProductName = "Unknown"
        , prsProductAmount = 1.0
        , prsProductUnit = ""
        , prsAllocationPercent = Nothing
        , prsAllocationBy = Nothing
        , prsAllocationFormula = Nothing
        , prsMassAllocationPercent = Nothing
        , prsNativeType = Nothing
        , prsBlock = processIdToText db pid
        , prsBlockProducts = 1
        }

{- | The coproducts of one source dataset block, as 'ActivitySummary'. Keyed on
the activity, which is what a block is: its rows differ by their product.
-}
getAllProductsForActivity :: Database -> UUID -> [ActivitySummary]
getAllProductsForActivity db actUUID =
    case M.lookup actUUID (dbActivityUUIDIndex db) of
        Nothing -> []
        Just processIds ->
            withMassAllocationPercent (biUnitConfig (dbBuiltWith db)) (dbUnits db) (map described (NE.toList processIds))
  where
    {- Each product with the row it was split from, because what a mass key
    would give this block is read from that row: the property it states if it
    states one, its amount if the amount is already a mass. Reading the amount
    alone would answer a different question from the one an @allocation@ key
    answers, and the two numbers sit next to each other. -}
    described :: ProcessId -> (ActivitySummary, Maybe Exchange)
    described pid = case findActivityByProcessId db pid of
        Nothing -> (unknownActivitySummary db pid, Nothing)
        Just act -> (mkActivitySummary db pid act, L.find exchangeIsReference (nonPlainExchanges act))

{- | Fill in what each product of one block would carry under a mass key, to be
read beside the share its source declared.

Only a block of several products, each carrying a share its source stated,
gets one. That condition is what says these amounts are the joint outputs of
one run: a database whose datasets arrive already allocated declares no share
and normalises each product to one of its own unit, so summing those amounts
would compare quantities that never occurred together. And a lone product has
nothing to be compared against.

Left as it is again when the mass cannot serve as a key. The comparison is one
extra column, so a block whose products are not all stated in a mass has none.
-}
withMassAllocationPercent :: UnitConfig -> UnitDB -> [(ActivitySummary, Maybe Exchange)] -> [ActivitySummary]
withMassAllocationPercent unitCfg unitDB entries
    | length entries < 2 = summaries
    | not (all (isJust . prsAllocationPercent) summaries) = summaries
    | otherwise = fromMaybe summaries attached
  where
    summaries :: [ActivitySummary]
    summaries = map fst entries

    attached :: Maybe [ActivitySummary]
    attached = do
        block <- NE.nonEmpty entries
        rows <- traverse snd block
        shares <- either (const Nothing) Just (propertyShares WetMass unitDB unitCfg rows)
        pure (NE.toList (NE.zipWith attach (NE.map fst block) shares))

    attach :: ActivitySummary -> Double -> ActivitySummary
    attach s percent = s{prsMassAllocationPercent = Just percent}

-- | Get target activity for technosphere navigation.
getTargetActivity :: Database -> Exchange -> Maybe ActivitySummary
getTargetActivity db exchange = do
    pid <- linkedProducer db exchange
    act <- getActivity db pid
    pure (mkActivitySummary db pid act)

{- | Get reference product as FlowDetail (if exists). Reference products are
technosphere by definition.
-}
getActivityReferenceProductDetail :: Database -> Activity -> Maybe FlowDetail
getActivityReferenceProductDetail db activity = do
    refExchange <- L.find exchangeIsReference (nonPlainExchanges activity)
    flow <- M.lookup (exchangeFlowId refExchange) (dbTechFlows db)
    let usageCount = getFlowUsageCount db (tfId flow)
    let uName = getUnitNameForTechFlow (dbUnits db) flow
    return $ FlowDetail (ApiTechFlow flow) uName usageCount

{- | The activities on one side of a flow: those that make it, those that use
it, or both.

'EitherSide' is what this answered before the side could be asked, so the
route's default is unchanged. It is wider than the two sides put together: an
avoided product is an exchange on the flow that neither makes it for sale nor
consumes it, so it appears under 'EitherSide' alone. Adding the two sides is
therefore not the same as asking for both.

An emission has no reference product to make it: its making side is the
processes that release it, as its using side is those that take it in, which
for a resource is an extraction.
-}
getActivitiesUsingFlow :: Database -> ProducerFilter -> UUID -> [ActivitySummary]
getActivitiesUsingFlow db side flowUUID = case side of
    ProducersOnly
        | M.member flowUUID (dbBioFlows db) -> touching (any releases . exchanges)
        | otherwise -> [mkActivitySummary db pid act | (pid, act) <- producingRows db flowUUID]
    ConsumersOnly -> touching (any consumes . exchanges)
    EitherSide -> touching (const True)
  where
    touching :: (Activity -> Bool) -> [ActivitySummary]
    touching keep = [mkActivitySummary db pid act | (pid, act) <- activitiesTouching db flowUUID, keep act]

    consumes :: Exchange -> Bool
    consumes ex = exchangeFlowId ex == flowUUID && exchangeIsInput ex

    releases :: Exchange -> Bool
    releases ex = exchangeFlowId ex == flowUUID && not (exchangeIsInput ex)

{- | The rows that make a flow, as the matrix sees them.

Read from the product index rather than judged exchange by exchange, because
that index /is/ the answer: it holds one entry per process row keyed by the
flow that row produces, built from 'exchangeIsReference'. That matters beyond
saving a scan. A waste treatment activity's reference is an /input/, so
'exchangeIsProductOutput' says no to it and would hide every treatment
activity from "what makes this flow" - the same mistake 'Database.hs' records
having already made once with product filters.

Each coproduct of an allocated block is its own row with its own reference
product, so they are in here too. A block the allocation gate refused has no
row and no honest column either, so it is absent from both.
-}
producingRows :: Database -> UUID -> [(ProcessId, Activity)]
producingRows db flowUUID =
    [ (pid, act)
    | pid <- maybe [] NE.toList (M.lookup flowUUID (piByUUID (dbProductIndex db)))
    , Just act <- [getActivity db pid]
    ]

{- | How many activities make this flow.

'Nothing' where it is not counted, never 0 as a stand-in: a zero here is the
true statement that no row produces the flow. A waste has no producing side;
an emission has one, its emitters, but counting them would read every
exchange of every flow a search finds, before the page is cut, so
'getActivitiesUsingFlow' counts them for one flow when asked.
-}
producerCount :: Database -> FlowKind -> Maybe Int
producerCount db flow = case flow of
    TechKind tf -> Just (maybe 0 NE.length (M.lookup (tfId tf) (piByUUID (dbProductIndex db))))
    BioKind _ -> Nothing
    WasteKind _ -> Nothing

-- | The activities the flow index names for one flow, each with its id, once.
activitiesTouching :: Database -> UUID -> [(ProcessId, Activity)]
activitiesTouching db flowUUID =
    [ (pid, act)
    | pid <- maybe [] (S.toList . S.fromList . U.toList) (M.lookup flowUUID (idxByFlow (dbIndexes db)))
    , Just act <- [getActivity db pid]
    ]

{- | Sentinel returned only when an exchange's unit UUID failed to resolve.
The exchange unit-name field already surfaces the same gap via
'getUnitNameForExchange', so consumers see the missing unit in both the
structured 'Unit' and the unit-name string.
-}
unresolvedUnit :: Unit
unresolvedUnit = Unit{unitId = UUID.nil, unitName = "<unresolved unit>", unitSymbol = "", unitComment = ""}

{- | 'ActivitySummary' form of a cross-DB link target. Mirrors
'crossDBLinkToTarget' but produces the richer wire shape consumed by the
exchange-details endpoint.
-}
crossDBLinkToSummary :: CrossDBLink -> ActivitySummary
crossDBLinkToSummary link =
    ActivitySummary
        { prsProcessId = supplierRefText link
        , prsActivityName = cdlFlowName link
        , prsLocation = cdlLocation link
        , prsProductName = cdlFlowName link
        , prsProductAmount = 1.0
        , prsProductUnit = cdlExchangeUnit link
        , prsAllocationPercent = Nothing
        , prsAllocationBy = Nothing
        , prsAllocationFormula = Nothing
        , prsMassAllocationPercent = Nothing
        , prsNativeType = Nothing
        , prsBlock = supplierRefText link
        , prsBlockProducts = 1
        }

{- | Resolve an exchange's target as 'ActivitySummary', falling back to the
cross-DB link map for unresolved technosphere/waste links. Biosphere flows
have no target by definition.
-}
resolveTargetSummary ::
    Database ->
    M.Map UUID CrossDBLink ->
    Exchange ->
    Maybe ActivitySummary
resolveTargetSummary db links exchange = case exchange of
    BiosphereExchange{} -> Nothing
    TechnosphereExchange{} -> resolved
    WasteExchange{} -> resolved
  where
    resolved =
        getTargetActivity db exchange
            <|> (crossDBLinkToSummary <$> M.lookup (exchangeFlowId exchange) links)

{- | Detailed exchanges with filtering. Resolves cross-DB technosphere inputs
(SimaPro pattern: no @activityLinkId@, the supplier lives in a dep DB
via 'dbCrossDBLinks') by synthesizing an 'ActivitySummary' with a qualified
pid @"dbName::actUUID_prodUUID"@ – same convention the @/activity/{pid}@
endpoint uses.

A missing flow row used to drop the exchange entirely. We now surface an
unresolved-flow entry instead, so the returned list always has one element
per matching exchange and the gap is reportable.
-}
getActivityExchangeDetails :: Database -> Activity -> (Exchange -> Bool) -> [ExchangeDetail]
getActivityExchangeDetails db activity filterFn =
    let linkMap = case findProcessIdForActivity db activity of
            Just pid -> buildCrossDBLinkMap db pid
            Nothing -> M.empty
     in map (toExchangeDetail db linkMap) (filter filterFn (exchanges activity))

toExchangeDetail :: Database -> M.Map UUID CrossDBLink -> Exchange -> ExchangeDetail
toExchangeDetail db links exchange =
    let unitForExchange = M.findWithDefault unresolvedUnit (exchangeUnitId exchange) (dbUnits db)
        exUnitName = getUnitNameForExchange (dbUnits db) exchange
        target = resolveTargetSummary db links exchange
     in case lookupExchangeFlow db exchange of
            Just fk ->
                ExchangeDetail exchange (apiFlowOfKind fk) (flowKindUnitName (dbUnits db) fk) unitForExchange exUnitName target
            Nothing ->
                ExchangeDetail exchange (ApiUnresolvedFlow (exchangeFlowId exchange)) "" unitForExchange exUnitName Nothing

-- | Get detailed input exchanges
getActivityInputDetails :: Database -> Activity -> [ExchangeDetail]
getActivityInputDetails db activity = getActivityExchangeDetails db activity exchangeIsInput

-- | Get detailed output exchanges
getActivityOutputDetails :: Database -> Activity -> [ExchangeDetail]
getActivityOutputDetails db activity = getActivityExchangeDetails db activity (not . exchangeIsInput)

-- | Get flow info as JSON (for CLI). Resolves against either flow side.
getFlowInfo :: Database -> Text -> Either ServiceError Value
getFlowInfo db flowIdText = do
    case UUID.fromText flowIdText of
        Nothing -> Left $ InvalidUUID $ "Invalid flow UUID: " <> flowIdText
        Just fId ->
            let usageCount = getFlowUsageCount db fId
             in case M.lookup fId (dbTechFlows db) of
                    Just flow ->
                        Right $ toJSON $ FlowDetail (ApiTechFlow flow) (getUnitNameForTechFlow (dbUnits db) flow) usageCount
                    Nothing -> case M.lookup fId (dbBioFlows db) of
                        Just flow ->
                            Right $ toJSON $ FlowDetail (ApiBioFlow flow) (getUnitNameForBioFlow (dbUnits db) flow) usageCount
                        Nothing -> Left $ FlowNotFound flowIdText

{- | Get activities that use a specific flow as JSON (for CLI). Resolves
against either flow side so biosphere flow IDs work too.
-}
getFlowActivities :: Database -> ProducerFilter -> Text -> Either ServiceError Value
getFlowActivities db side flowIdText = do
    case UUID.fromText flowIdText of
        Nothing -> Left $ InvalidUUID $ "Invalid flow UUID: " <> flowIdText
        Just fId
            | M.member fId (dbTechFlows db) || M.member fId (dbBioFlows db) ->
                Right $ toJSON (getActivitiesUsingFlow db side fId)
            | otherwise -> Left $ FlowNotFound flowIdText

{- | Compute the supply chain for an activity using the scaling vector.
Returns all upstream activities with their scaling factors and subgraph edges.
-}
getSupplyChain ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    -- | the supplier-gap index of a database, as the manager keeps it
    (Text -> Database -> IO GapIndex) ->
    Database ->
    Text ->
    SharedSolver ->
    Text ->
    SupplyChainFilter ->
    IO (Either ServiceError SupplyChainResponse)
getSupplyChain unitCfg geographies depLookup indexFor db dbName sharedSolver processIdText af =
    case resolveScorable db processIdText of
        Left err -> return $ Left err
        Right (processId, _rootActivity) ->
            -- Building the demand vector is the matrix-index check: an id with
            -- no column is refused here, by name.
            case demandFor db processId of
                Left err -> return $ Left err
                Right demandVec ->
                    supplyFor db sharedSolver demandVec >>= \case
                        Left err -> return $ Left err
                        Right supplyVec ->
                            buildSupplyChainFromScalingVectorCrossDB
                                unitCfg
                                geographies
                                depLookup
                                indexFor
                                db
                                dbName
                                processId
                                (unswapped db supplyVec)
                                af

{- | The process a path leads to: the first whose name holds a pattern, or
one process exactly, by the id the supply chain gives it (bare in the
database asked, @db::@ qualified in a dependency).
-}
data PathTarget
    = TargetNamed NamePattern
    | TargetProcess Text
    deriving (Eq, Show)

{- | The shortest supply chain path from a root process to its target, across
the dependency databases the chain buys from.
Returns path steps ordered root → target, each with its quantity per unit of the
root's reference product (the scaling factor) and localStepRatio (upstream ÷
downstream scaling factors). The unit is one of the product, not the amount the
root declares, so a root written for 10 does not inflate its suppliers tenfold.
The path is read from the chain the supply-chain route lists, under the same
swaps and with the databases in @refusing@ withheld, so it never runs through
a link that listing does not draw.
-}
getPathTo ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    -- | the databases whose licence keeps their amounts
    S.Set Text ->
    Database ->
    Text ->
    SharedSolver ->
    Text ->
    -- | the swaps the chain is read under, none for the published process
    [Substitution] ->
    PathTarget ->
    IO (Either ServiceError Value)
getPathTo unitCfg geographies depLookup refusing db dbName solver pidText subs target =
    (>>= path) <$> wholeChainOf unitCfg geographies depLookup refusing Nothing db dbName solver pidText subs
  where
    path :: WholeChain -> Either ServiceError Value
    path wc = pathAnswer (wcFunctionalUnit wc) <$> pathIn target (stepOf (wcRoot wc)) (wcWithheld wc) (map stepOf (cEntries (wcCollected wc))) (cEdges (wcCollected wc))

{- | The consumers of one process inside a root's chain, across the dependency
databases it buys from, each with its part of the process's quantity and the
lines it buys it on. Read from the same chain as the supply-chain route, under
the same swaps and at the same minimum quantity, so the consumers listed are
those its consumer count counts. The lines are the database's: what a swap
moved onto the process is in the part but on no line. The databases in @refusing@ are withheld: their consumers are not
listed. What they and the consumers under the minimum account for is given as
unexplained.
-}
getChainConsumers ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    -- | the databases whose licence keeps their amounts
    S.Set Text ->
    -- | the minimum quantity per unit of the root a process needs to be listed
    Maybe Double ->
    Database ->
    Text ->
    SharedSolver ->
    Text ->
    -- | the swaps the chain is read under, none for the published process
    [Substitution] ->
    -- | the process asked about, by the id the supply chain gives it
    Text ->
    IO (Either ServiceError ChainConsumers)
getChainConsumers unitCfg geographies depLookup refusing minQuantity db dbName solver pidText subs target =
    wholeChainOf unitCfg geographies depLookup refusing minQuantity db dbName solver pidText subs >>= \case
        Left err -> pure (Left err)
        Right wc -> case consumersIn target (wcRoot wc) (wcWithheld wc) (wcCollected wc) of
            Left err -> pure (Left err)
            Right attributed -> do
                indexed <- M.fromList . catMaybes <$> traverse withIndex (S.toList (S.fromList (map (sceDatabaseName . fst) (atParts attributed))))
                pure $ do
                    consumers <- traverse (\(consumer, amount) -> ChainConsumer consumer amount <$> linesToward indexed target consumer) (atParts attributed)
                    Right (ChainConsumers (atAsked attributed) consumers (atUnexplained attributed))
  where
    -- A database of the consumers, with its links between databases indexed once for all of them.
    withIndex :: Text -> IO (Maybe (Text, (Database, M.Map UUID (M.Map UUID CrossDBLink))))
    withIndex name = do
        mDb <- if name == dbName then pure (Just db) else fmap fst <$> depLookup name
        pure ((\found -> (name, (found, crossDBLinkIndex found))) <$> mDb)

{- | The root solved and its whole chain collected, across the dependencies it
buys from, the refusing databases withheld: what a path and the consumers of a
process are read from. No filter and no page; a minimum quantity only when one
is given.
-}
data WholeChain = WholeChain
    { wcRoot :: !SupplyChainEntry
    -- ^ the root as an entry at depth 0, with its consumers in the chain when a loop buys it back
    , wcFunctionalUnit :: !FunctionalUnit
    , wcCollected :: !Collected
    , wcWithheld :: ![Text]
    }

wholeChainOf ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    S.Set Text ->
    Maybe Double ->
    Database ->
    Text ->
    SharedSolver ->
    Text ->
    -- | the swaps the chain is read under, none for the published process
    [Substitution] ->
    IO (Either ServiceError WholeChain)
wholeChainOf unitCfg geographies depLookup refusing minQuantity db dbName solver pidText subs =
    case resolveScorable db pidText of
        Left err -> pure (Left err)
        Right (rootPid, rootAct) ->
            computeScalingVectorWithSubstitutionsCrossDB unitCfg depLookup db dbName solver rootPid subs >>= \case
                Left err -> pure (Left err)
                Right root -> do
                    eChain <- collectChain unitCfg geographies depLookup db dbName rootPid root wholeChain
                    pure $ do
                        (collected, withheld, _) <- eChain
                        Right
                            WholeChain
                                { wcRoot = rootEntry rootPid rootAct (rsScaling root) collected
                                , wcFunctionalUnit = functionalUnitIn db rootAct
                                , wcCollected = collected
                                , wcWithheld = map wprDatabase withheld
                                }
  where
    wholeChain :: SupplyChainFilter
    wholeChain =
        SupplyChainFilter
            { scfCore = ActivityFilterCore Nothing Nothing Nothing [] noExclusions Nothing Nothing Nothing Forward
            , scfMaxDepth = Nothing
            , scfMinQuantity = minQuantity
            , scfEdges = WithEdges
            , scfWithheld = refusing
            }

    rootEntry :: ProcessId -> Activity -> U.Vector Double -> Collected -> SupplyChainEntry
    rootEntry rootPid rootAct supplyVec collected =
        let rootId = processIdToText db rootPid
            scaling = processScaling db supplyVec rootPid
         in SupplyChainEntry
                { sceProcessId = rootId
                , sceDatabaseName = dbName
                , sceActivityName = activityName rootAct
                , sceLocation = activityLocation rootAct
                , sceQuantityPerUnit = scaling
                , sceUnit = activityUnit rootAct
                , sceScalingFactor = scaling
                , sceClassifications = activityClassification rootAct
                , sceDepth = 0
                , sceUpstreamCount = length (filter ((== rootId) . sceEdgeFrom) (cEdges collected))
                }

-- | A listed process as a step of a path.
stepOf :: SupplyChainEntry -> PathStep
stepOf e =
    PathStep
        { pstId = sceProcessId e
        , pstName = sceActivityName e
        , pstLocation = sceLocation e
        , pstUnit = sceUnit e
        , pstScaling = sceScalingFactor e
        }

{- | The process asked about, its consumers in the chain with the part of its
quantity each one accounts for, and what they leave unexplained.
-}
data Attributed = Attributed
    { atAsked :: !SupplyChainEntry
    , atParts :: ![(SupplyChainEntry, Double)]
    -- ^ each consumer, with its quantity times the amount the edge says it buys per unit of its product
    , atUnexplained :: !(Maybe Unexplained)
    }

{- | The consumers of a listed process, attributed their parts.

Without a withheld database or a minimum quantity, the parts add up to the
quantity, up to rounding, to links in different units to one supplier, and to
a swap for a supplier that buys the one swapped out: that supplier then buys
itself, a link the chain does not draw. The rest is returned when it exceeds a
millionth of the parts, never dropped.
-}
consumersIn :: Text -> SupplyChainEntry -> [Text] -> Collected -> Either ServiceError Attributed
consumersIn target root withheld collected
    | target == sceProcessId root = Left (ActivityNotFound ("The process " <> target <> " is the root the upstream processes are read for, not one of them: ask for the consumers of a process it lists"))
    | otherwise = case M.lookup target listed of
        Nothing -> Left (ActivityNotFound ("The process " <> target <> " is not among the listed upstream processes of " <> sceProcessId root))
        Just asked -> Right (Attributed asked parts (unexplainedOf asked))
  where
    listed :: M.Map Text SupplyChainEntry
    listed = M.fromList [(sceProcessId e, e) | e <- root : cEntries collected]

    parts :: [(SupplyChainEntry, Double)]
    parts =
        [ (consumer, sceQuantityPerUnit consumer * sceEdgeAmount e)
        | e <- cEdges collected
        , sceEdgeFrom e == target
        , Just consumer <- [M.lookup (sceEdgeTo e) listed]
        ]

    unexplainedOf :: SupplyChainEntry -> Maybe Unexplained
    unexplainedOf asked =
        let rest = sceQuantityPerUnit asked - sum (map snd parts)
         in if abs rest > 1e-6 * sum (map (abs . snd) parts)
                then Just (Unexplained rest withheld)
                else Nothing

{- | A consumer's lines buying one supplier, as the consumer's own page shows
them, comment and pedigree included. A line's supplier is named bare in its own
database and qualified in another; a consumer listed in a dependency is
qualified, and so must be the suppliers its lines name in that database.
-}
linesToward :: M.Map Text (Database, M.Map UUID (M.Map UUID CrossDBLink)) -> Text -> SupplyChainEntry -> Either ServiceError [ExchangeWithUnit]
linesToward indexed target consumer =
    case M.lookup consumerDb indexed of
        Nothing -> Left (MatrixError ("The database " <> consumerDb <> " of a listed consumer is no longer loaded"))
        Just (db, index) -> do
            (pid, act) <- resolveActivityAndProcessId db bare
            Right
                [ line
                | line <- zipWith (toExchangeWithUnit db (crossDBLinksOf db index pid)) [0 ..] (exchanges act)
                , fmap named (ewuTargetProcessId line) == Just target
                ]
  where
    consumerDb :: Text
    consumerDb = sceDatabaseName consumer

    prefix :: Text
    prefix = qualifyRef consumerDb ""

    bare :: Text
    bare = fromMaybe (sceProcessId consumer) (T.stripPrefix prefix (sceProcessId consumer))

    named :: Text -> Text
    named supplier
        | prefix `T.isPrefixOf` sceProcessId consumer && not ("::" `T.isInfixOf` supplier) = qualifyRef consumerDb supplier
        | otherwise = supplier

-- | One process on a path, as the chain lists it.
data PathStep = PathStep
    { pstId :: !Text
    , pstName :: !Text
    , pstLocation :: !Text
    , pstUnit :: !Text
    , pstScaling :: !Double
    }

{- | The shortest path, in edges, from the root to the first listed process
the target names.

A listed process can have no path: the edges of a withheld database are
withheld with it, so a process reached only through one is cut off. The
answer then names those databases rather than deny the process is listed.
-}
pathIn :: PathTarget -> PathStep -> [Text] -> [PathStep] -> [SupplyChainEdge] -> Either ServiceError [PathStep]
pathIn target root withheld steps edges =
    maybe (Left notFound) Right (traverse stepAt =<< bfsToPattern (pstId root) (\i -> maybe False aimed (M.lookup i listed)) suppliers)
  where
    listed :: M.Map Text PathStep
    listed = M.fromList [(pstId e, e) | e <- steps]

    suppliers :: M.Map Text [Text]
    suppliers = NE.toList <$> groupInOrder [(sceEdgeTo e, sceEdgeFrom e) | e <- edges, M.member (sceEdgeFrom e) listed]

    stepAt :: Text -> Maybe PathStep
    stepAt i
        | i == pstId root = Just root
        | otherwise = M.lookup i listed

    aimed :: PathStep -> Bool
    aimed step = case target of
        TargetNamed part -> Normalize.caseInsensitiveInfixOf (unNamePattern part) (pstName step)
        TargetProcess pid -> pstId step == pid

    notFound :: ServiceError
    notFound
        | not (null withheld), any aimed (M.elems listed) = ActivityNotFound (aimedAt <> ", but every route to it from " <> pstId root <> " runs through " <> T.intercalate ", " withheld <> ", whose licence keeps its amounts")
        | otherwise = ActivityNotFound $ case target of
            TargetNamed part -> "No listed upstream process of " <> pstId root <> " has a name holding '" <> unNamePattern part <> "'"
            TargetProcess pid -> "The process " <> pid <> " is not among the listed upstream processes of " <> pstId root

    aimedAt :: Text
    aimedAt = case target of
        TargetNamed part -> "An upstream process of " <> pstId root <> " has a name holding '" <> unNamePattern part <> "'"
        TargetProcess pid -> "The process " <> pid <> " is listed"

-- | A path as the route answers it: each step's quantity, and the ratio from the step before.
pathAnswer :: FunctionalUnit -> [PathStep] -> Value
pathAnswer unit steps =
    object
        [ "functionalUnit" .= unit
        , "path" .= zipWith stepJson (Nothing : map Just steps) steps
        , "path_length" .= length steps
        , "total_ratio" .= product [pstScaling c / pstScaling p | (p, c) <- links, pstScaling p /= 0]
        ]
  where
    links :: [(PathStep, PathStep)]
    links = zip steps (drop 1 steps)

    stepJson :: Maybe PathStep -> PathStep -> Value
    stepJson before step =
        object $
            [ "processId" .= pstId step
            , "activityName" .= pstName step
            , "location" .= pstLocation step
            , "unit" .= pstUnit step
            , "cumulativeQuantityPerUnit" .= pstScaling step
            , "scalingFactor" .= pstScaling step
            ]
                ++ ["localStepRatio" .= ratio p step | Just p <- [before]]

    ratio :: PathStep -> PathStep -> Double
    ratio p c = if pstScaling p == 0 then 0 else pstScaling c / pstScaling p

{- | Where a supply-chain collection stands.

At the root the root row is left out of its own chain, process ids stay bare,
and depth counts from zero. In a dependency database nothing is excluded, ids
are qualified with @db::@, and depth continues from the
level that reached it. The two are one fact, so they travel as one value: as
four separate parameters they admitted sixteen combinations, of which the code
only ever built these two.

A level states its quantities for one unit of the root's reference product,
whatever amount the root declares: a scaling is already per unit, in the root's
database and in every dependency alike.
-}
data WalkLevel
    = -- | The process asked, and the links of its database as its swaps left them.
      RootLevel {rlRoot :: !ProcessId, rlTriples :: !(U.Vector SparseTriple)}
    | -- | The matrix columns the dependency is bought at, each one deeper than the process buying it.
      DepLevel {dlEntered :: !(IM.IntMap Int)}

-- | Every process's depth in the chain, from where a level is entered.
levelDepths :: IM.IntMap [Int] -> WalkLevel -> IM.IntMap Int
levelDepths adjacency RootLevel{rlRoot = r} = bfsDepth (fromIntegral r) adjacency
levelDepths adjacency DepLevel{dlEntered = entered} = bfsDepthFrom entered adjacency

-- | The links a level walks: the root's as its swaps left them, a dependency's as loaded.
levelTriples :: Database -> WalkLevel -> U.Vector SparseTriple
levelTriples _ RootLevel{rlTriples = triples} = triples
levelTriples db DepLevel{} = dbTechnosphereTriples db

-- | How a supply chain names a process: bare in the requested database, qualified in a dependency.
nameAt :: WalkLevel -> Text -> Database -> ProcessId -> Text
nameAt RootLevel{} _ db pid = processIdToText db pid
nameAt DepLevel{} dbName db pid = qualifyRef dbName (processIdToText db pid)

-- | A level of the walk that buys from dependencies: its database, its name, where it sits, and its scaling.
data Consumer = Consumer
    { coName :: !Text
    , coDb :: !Database
    , coLevel :: !WalkLevel
    , coScaling :: !(U.Vector Double)
    }

{- | One process of a consumer taking one supplier of a dependency: what one
unit of the process takes, in the unit of the exchange that asks for it.
-}
data ConsumerLink = ConsumerLink
    { clConsumer :: !Text -- as the chain names it
    , clConsumerDb :: !Text
    , clSupplier :: !ProcessRef
    , clPerUnit :: !StatedAmount
    }

-- | A dependency a level reaches: its name, what it is asked for, and the links that ask.
data DepCall = DepCall
    { dcName :: !Text
    , dcDemands :: !SupplierDemands
    , dcLinks :: ![ConsumerLink]
    , dcEntered :: !(M.Map ProcessRef Int)
    -- ^ Each supplier bought, at one more than the depth of the shallowest process buying it
    }

{- | The depth each dependency is entered at, by dependency and supplier: one
more than the shallowest process of the level that buys it.
-}
enteredDepths :: Consumer -> [CrossDBLink] -> M.Map Text (M.Map ProcessRef Int)
enteredDepths consumer extras =
    M.fromListWith
        (M.unionWith min)
        [ (cdlSourceDatabase link, M.singleton (linkSupplier link) (depth + 1))
        | link <- dbCrossDBLinks db ++ extras
        , Just (pid, _) <- [linkConsumer db link]
        , processScaling db (coScaling consumer) pid /= 0
        , Just depth <- [IM.lookup (fromIntegral (dbActivityIndex db V.! fromIntegral pid)) depths]
        ]
  where
    db :: Database
    db = coDb consumer

    depths :: IM.IntMap Int
    depths = levelDepths (buildAdjacencyFromTriples (levelTriples db (coLevel consumer))) (coLevel consumer)

{- | The links of a level, by dependency, from the processes the chain reaches:
the requested process itself, and any whose scaling is not zero. The minimum
quantity is read later, on the whole chain ('settled').
-}
consumerLinks :: Consumer -> [CrossDBLink] -> M.Map Text [ConsumerLink]
consumerLinks consumer extras =
    M.fromListWith
        (++)
        [ (cdlSourceDatabase link, [linkOf pid normFactor link])
        | link <- dbCrossDBLinks db ++ extras
        , Just (pid, normFactor) <- [linkConsumer db link]
        , kept pid
        ]
  where
    linkOf :: ProcessId -> Double -> CrossDBLink -> ConsumerLink
    linkOf pid normFactor link =
        ConsumerLink
            { clConsumer = nameAt (coLevel consumer) (coName consumer) db pid
            , clConsumerDb = coName consumer
            , clSupplier = linkSupplier link
            , clPerUnit = StatedAmount{saUnit = cdlExchangeUnit link, saAmount = cdlCoefficient link / normFactor}
            }

    db :: Database
    db = coDb consumer

    kept :: ProcessId -> Bool
    kept pid = isRoot (coLevel consumer) || processScaling db (coScaling consumer) pid /= 0
      where
        isRoot :: WalkLevel -> Bool
        isRoot RootLevel{rlRoot = r} = r == pid
        isRoot DepLevel{} = False

{- | The edges from a dependency's suppliers to the processes that buy from
them, one per pair: a substitution's cancelling link and the static one it
cancels sum to their net, and a pair netting to zero is no edge, nor is one
from a supplier the dependency does not need.
-}
crossEdges :: UnitConfig -> DepCall -> Consumer -> Either Text [SupplyChainEdge]
crossEdges unitCfg call Consumer{coName = depDbName, coDb = depDb, coScaling = depScaling} = do
    resolved <- traverse inUnit (dcLinks call)
    pure
        [ SupplyChainEdge
            { sceEdgeFrom = qualifyRef depDbName (processIdToText depDb pid)
            , sceEdgeFromDb = depDbName
            , sceEdgeTo = consumer
            , sceEdgeToDb = consumerDb
            , sceEdgeAmount = amount
            }
        | (EdgeEnds consumer consumerDb pid, amount) <- M.toList (M.fromListWith (+) (catMaybes resolved))
        , amount /= 0
        , processScaling depDb depScaling pid /= 0
        ]
  where
    inUnit :: ConsumerLink -> Either Text (Maybe (EdgeEnds, Double))
    inUnit l =
        fmap (first (EdgeEnds (clConsumer l) (clConsumerDb l)))
            <$> inSupplierUnit unitCfg depDbName depDb (clSupplier l) (clPerUnit l)

-- | The two ends of an edge between databases, which its amounts are summed by.
data EdgeEnds = EdgeEnds
    { eeConsumer :: !Text
    , eeConsumerDb :: !Text
    , eeSupplier :: !ProcessId
    }
    deriving (Eq, Ord)

{- | What one database contributes to a supply chain: the amount of every
process it reaches, the entries that passed the filter, and the edges. Summed
across levels, pointwise, nearer level first; a database walked by two routes
sums its amounts.
-}
data Collected = Collected
    { cAmounts :: !(M.Map Text Double)
    -- ^ every process reached with a non-zero amount, by the id it is listed under, filter or not
    , cEntries :: ![SupplyChainEntry]
    , cEdges :: ![SupplyChainEdge]
    , cReached :: ![SharedSolver.Reached]
    -- ^ Each database walked, at the scaling the walk solved it: what its cut-offs are read from
    }

instance Semigroup Collected where
    Collected a1 es1 ed1 r1 <> Collected a2 es2 ed2 r2 =
        Collected (M.unionWith (+) a1 a2) (es1 ++ es2) (ed1 ++ ed2) (r1 ++ r2)

instance Monoid Collected where
    mempty = Collected M.empty [] [] []

{- | Collect filtered supply-chain entries + edges from a single DB's scaling
vector. Applies the name/location/product/class filters and the BFS depth
assignment, but neither the minimum quantity nor the depth cap: a process
reached by two routes is only known whole once the routes are summed, so
'settled' applies those. Nor does it count consumers ('countConsumers'), sort,
limit, or offset: callers merge collections from multiple databases first.

Entry @sceProcessId@ is qualified with @dbName::@ at a dep level only; root
entries stay bare for callers that navigate on bare root PIDs.
-}
collectSupplyChainEntries ::
    -- | the declared location table, which is what a geography filter reads
    Geographies ->
    Database ->
    -- | DB name
    Text ->
    WalkLevel ->
    -- | scaling vector
    U.Vector Double ->
    SupplyChainFilter ->
    Collected
collectSupplyChainEntries geographies db dbName level supplyVec scf =
    let core = scfCore scf

        mRootPid = case level of
            RootLevel{rlRoot = r} -> Just r
            DepLevel{} -> Nothing
        n = U.length supplyVec

        allEntries =
            [ (fromIntegral i :: ProcessId, supplyVec U.! i)
            | i <- [0 .. n - 1]
            , let v = supplyVec U.! i
            , v /= 0
            , Just (fromIntegral i) /= mRootPid
            ]

        triples = levelTriples db level
        adjacency = buildAdjacencyFromTriples triples

        depthMap = levelDepths adjacency level

        textMatches = Normalize.caseInsensitiveInfixOf

        -- BM25/fuzzy membership set for afcName, computed once per request so
        -- /supply-chain matches whatever /activities already found for the
        -- same query. Nothing ⇒ no effective filter (absent, blank, or DB
        -- without a BM25 index – only bare test fixtures hit that last case).
        mNameSet = nameFilterSet db (afcName core)
        nameMatchesPid pid = maybe True (IS.member (fromIntegral pid)) mNameSet

        getProductNames activity =
            [ tfName flow
            | ex <- nonPlainExchanges activity
            , exchangeIsReference ex
            , not (exchangeIsInput ex)
            , Just flow <- [M.lookup (exchangeFlowId ex) (dbTechFlows db)]
            ]

        stays = survivesExclusions geographies db PlaceAndWithin (afcExcluded core)

        matchesFilters activity pid =
            let nameOk = nameMatchesPid pid
                locOk = maybe True (\pat -> locationAnswers geographies pat (activityLocation activity)) (afcLocation core)
                productOk = maybe True (\pat -> any (textMatches pat) (getProductNames activity)) (afcProduct core)
                classOk = matchClassifications activity (afcClassifications core)
             in nameOk && locOk && productOk && classOk && stays (pid, activity)

        qualify = nameAt level dbName db

        mkEntry (pid, scalingFactor) =
            let activity = dbActivities db V.! fromIntegral pid
             in SupplyChainEntry
                    { sceProcessId = qualify pid
                    , sceDatabaseName = dbName
                    , sceActivityName = activityName activity
                    , sceLocation = activityLocation activity
                    , sceQuantityPerUnit = scalingFactor
                    , sceUnit = activityUnit activity
                    , sceScalingFactor = scalingFactor
                    , sceClassifications = activityClassification activity
                    , sceDepth = IM.findWithDefault (-1) (fromIntegral pid) depthMap
                    , sceUpstreamCount = 0
                    }

        filteredEntries =
            [ mkEntry (pid, val)
            | (pid, val) <- allEntries
            , matchesFilters (dbActivities db V.! fromIntegral pid) pid
            ]

        allIdxSet = S.fromList (maybe [] ((: []) . fromIntegral) mRootPid ++ map (fromIntegral . fst) allEntries)
        -- One edge per pair: a consumer buying one supplier on two lines buys the sum.
        edges =
            [ SupplyChainEdge (qualify (fromIntegral row)) dbName (qualify (fromIntegral col)) dbName amount
            | ((row, col), amount) <- M.toList pairAmounts
            , amount /= 0
            ]
        pairAmounts :: M.Map (Int, Int) Double
        pairAmounts =
            U.foldl'
                ( \acc (SparseTriple row col val) ->
                    let r = fromIntegral row
                        c = fromIntegral col
                     in if S.member r allIdxSet && S.member c allIdxSet
                            then M.insertWith (+) (r, c) val acc
                            else acc
                )
                M.empty
                triples
        amounts = M.fromList [(qualify pid, v) | (pid, v) <- allEntries]
     in Collected amounts filteredEntries edges [SharedSolver.Reached dbName db supplyVec]

{- | Sort, offset, and limit a list of supply-chain entries using the shared
filter core's @afcSort@ / @afcOrder@ / @afcLimit@ / @afcOffset@. All
comparison fields (@sceDepth@, @sceUpstreamCount@, @sceQuantityPerUnit@…) live on
the entry itself, so this works uniformly for single- and cross-DB lists.
-}
sortAndPaginate :: ActivityFilterCore -> [SupplyChainEntry] -> [SupplyChainEntry]
sortAndPaginate core entries =
    let limit = fromMaybe 100 (afcLimit core)
        offset = fromMaybe 0 (afcOffset core)
        comparator = case afcSort core of
            Just "name" -> \a b -> compare (sceActivityName a) (sceActivityName b)
            Just "location" -> \a b -> compare (sceLocation a) (sceLocation b)
            Just "unit" -> \a b -> compare (sceUnit a) (sceUnit b)
            Just "depth" -> \a b -> compare (sceDepth a) (sceDepth b)
            Just "consumers" -> \a b -> compare (sceUpstreamCount a) (sceUpstreamCount b)
            Just "amount" -> \a b -> compare (abs (sceQuantityPerUnit a)) (abs (sceQuantityPerUnit b))
            _ -> \a b -> compare (abs (sceQuantityPerUnit b)) (abs (sceQuantityPerUnit a))
     in take limit . drop offset $ L.sortBy (inOrder (afcOrder core) comparator) entries

{- | Pure function: build a SupplyChainResponse from a scaling vector.
Used by both GET (normal) and POST (with substitutions) supply-chain endpoints.
-}
buildSupplyChainFromScalingVector ::
    Geographies ->
    Database ->
    Text ->
    ProcessId ->
    U.Vector Double ->
    SupplyChainFilter ->
    SupplyChainResponse
buildSupplyChainFromScalingVector geographies db dbName processId supplyVec scf =
    let rootActivity = dbActivities db V.! fromIntegral processId
        rootRefAmount = getReferenceProductAmount rootActivity
        Collected amounts entries edges _ =
            countConsumers
                ( settled (processIdToText db processId) scf $
                    collectSupplyChainEntries
                        geographies
                        db
                        dbName
                        (RootLevel processId (dbTechnosphereTriples db))
                        supplyVec
                        scf
                )
        rootBlock = sourceBlockOf db processId
        rootSummary =
            ActivitySummary
                { prsProcessId = processIdToText db processId
                , prsActivityName = activityName rootActivity
                , prsLocation = activityLocation rootActivity
                , prsProductName =
                    fromMaybe
                        (activityName rootActivity)
                        (getReferenceProductName (dbTechFlows db) rootActivity)
                , prsProductAmount = rootRefAmount
                , prsProductUnit = activityUnit rootActivity
                , prsAllocationPercent = dsPercent <$> activityReferenceShare rootActivity
                , prsAllocationBy = dsBy =<< activityReferenceShare rootActivity
                , prsAllocationFormula = dsFormula =<< activityReferenceShare rootActivity
                , prsMassAllocationPercent = Nothing
                , prsNativeType = activityNativeType rootActivity
                , prsBlock = sbName rootBlock
                , prsBlockProducts = sbProducts rootBlock
                }
     in SupplyChainResponse
            { scrRoot = rootSummary
            , scrFunctionalUnit = functionalUnitIn db rootActivity
            , scrTotalActivities = M.size amounts
            , scrFilteredActivities = length entries
            , scrSupplyChain = sortAndPaginate (scfCore scf) entries
            , scrEdges = case scfEdges scf of
                WithEdges -> edges
                EntriesOnly -> []
            , scrWithheldDatabases = []
            , scrWithheldInputs = []
            , scrCutoffInputs = cutoffShown cutoffs
            , scrWithheldCutoffs = cutoffWithheld cutoffs
            }
  where
    -- One database, and one walk of it that follows no link: the index is scanned here rather than cached.
    cutoffs :: Cutoffs
    cutoffs = cutoffsReached (const (gapIndexOf db)) S.empty [SharedSolver.Reached dbName db supplyVec]

{- | Cross-DB supply-chain expansion: starts with the root DB walk, then for
every cross-DB link whose consumer carries non-zero scaling, solves the
induced demand in the dep DB and walks its upstream too. Dep-DB entries
get qualified process IDs (@"depName::actUUID_prodUUID"@) and are tagged
with their own @sceDatabaseName@. Recursion is bounded by
'SharedSolver.maxDepsDepth' to match the LCIA path.

The root solution carries the swaps already applied: the amounts, the root's
links as they moved them, and the virtual cross-DB links they synthesised.
-}
buildSupplyChainFromScalingVectorCrossDB ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    -- | the supplier-gap index of a database, as the manager keeps it
    (Text -> Database -> IO GapIndex) ->
    Database ->
    -- | root DB + name
    Text ->
    ProcessId ->
    RootSolution ->
    SupplyChainFilter ->
    IO (Either ServiceError SupplyChainResponse)
buildSupplyChainFromScalingVectorCrossDB unitCfg geographies depLookup indexFor rootDb rootDbName rootPid root scf =
    fmap fst <$> supplyChainWithCutoffs unitCfg geographies depLookup indexFor rootDb rootDbName rootPid root scf

{- | 'buildSupplyChainFromScalingVectorCrossDB' with all the chain reaches,
the processes the allocation gate refused included, which the response does
not carry: what a calculation summing the chain is refused on.
-}
supplyChainWithCutoffs ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    (Text -> Database -> IO GapIndex) ->
    Database ->
    Text ->
    ProcessId ->
    RootSolution ->
    SupplyChainFilter ->
    IO (Either ServiceError (SupplyChainResponse, Cutoffs))
supplyChainWithCutoffs unitCfg geographies depLookup indexFor rootDb rootDbName rootPid root scf = do
    let rootActivity = dbActivities rootDb V.! fromIntegral rootPid
        rootRefAmount = getReferenceProductAmount rootActivity
        rootBlock = sourceBlockOf rootDb rootPid
        rootSummary =
            ActivitySummary
                { prsProcessId = processIdToText rootDb rootPid
                , prsActivityName = activityName rootActivity
                , prsLocation = activityLocation rootActivity
                , prsProductName =
                    fromMaybe
                        (activityName rootActivity)
                        (getReferenceProductName (dbTechFlows rootDb) rootActivity)
                , prsProductAmount = rootRefAmount
                , prsProductUnit = activityUnit rootActivity
                , prsAllocationPercent = dsPercent <$> activityReferenceShare rootActivity
                , prsAllocationBy = dsBy =<< activityReferenceShare rootActivity
                , prsAllocationFormula = dsFormula =<< activityReferenceShare rootActivity
                , prsMassAllocationPercent = Nothing
                , prsNativeType = activityNativeType rootActivity
                , prsBlock = sbName rootBlock
                , prsBlockProducts = sbProducts rootBlock
                }
    eChain <- collectChain unitCfg geographies depLookup rootDb rootDbName rootPid root scf
    case eChain of
        Left err -> pure (Left err)
        Right (Collected amounts entries edges reached, withheld, withheldInputs) -> do
            cutoffs <- cutoffsOf indexFor (refusingFor rootDbName scf) reached
            let response =
                    SupplyChainResponse
                        { scrRoot = rootSummary
                        , scrFunctionalUnit = functionalUnitIn rootDb rootActivity
                        , scrTotalActivities = M.size amounts
                        , scrFilteredActivities = length entries
                        , scrSupplyChain = sortAndPaginate (scfCore scf) entries
                        , scrEdges = edges
                        , scrWithheldDatabases = withheld
                        , scrWithheldInputs = withheldInputs
                        , scrCutoffInputs = cutoffShown cutoffs
                        , scrWithheldCutoffs = cutoffWithheld cutoffs
                        }
            pure (Right (response, cutoffs))

{- | The chain a root reaches, in its own database and in every dependency it
buys from, with the edges when the filter asks for them, and what the refusing
databases withhold already taken out. Neither sorted nor cut into a page.

Each process is listed once and each pair of processes linked once: a
dependency reached by two routes is walked twice, each walk with its part of
the scaling, and the minimum quantity and the depth cap are read once the
walks are summed. Each entry counts its consumers from those edges, so the
count crosses databases and leaves out what a refusing database withholds.
The edges are always collected for that count, and dropped afterwards when
the filter did not ask for them.
-}
collectChain ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    Database ->
    Text ->
    ProcessId ->
    RootSolution ->
    SupplyChainFilter ->
    IO (Either ServiceError (Collected, [WithheldProcesses], [WithheldInput]))
collectChain unitCfg geographies depLookup rootDb rootDbName rootPid root scf =
    fmap (asked . withholdEntries (refusingFor rootDbName scf) . settled (processIdToText rootDb rootPid) scf . (rootCollected <>))
        <$> walkDepLevels unitCfg geographies depLookup (Consumer rootDbName rootDb level (rsScaling root)) (rsExtraLinks root) scf 1 S.empty
  where
    level :: WalkLevel
    level = RootLevel rootPid (rsTriples root)

    rootCollected :: Collected
    rootCollected = collectSupplyChainEntries geographies rootDb rootDbName level (rsScaling root) scf

    asked :: (Collected, [WithheldProcesses], [WithheldInput]) -> (Collected, [WithheldProcesses], [WithheldInput])
    asked (c, withheld, inputs) =
        let counted = countConsumers c
         in case scfEdges scf of
                WithEdges -> (counted, withheld, inputs)
                EntriesOnly -> (counted{cEdges = []}, withheld, [])

{- | The chain at the filter's minimum quantity and depth cap, read on each
process's whole quantity: one entry per process and one edge per pair, both
ends of an edge above the minimum or the root. The amounts keep the processes
above the minimum, filter or not, which the chain's total counts.
-}
settled :: Text -> SupplyChainFilter -> Collected -> Collected
settled rootId scf collected =
    merged
        { cAmounts = above
        , cEntries = filter kept (cEntries merged)
        , cEdges = filter linked (cEdges merged)
        }
  where
    merged :: Collected
    merged = oncePerProcess collected

    above :: M.Map Text Double
    above = M.filter ((> fromMaybe 0 (scfMinQuantity scf)) . abs) (cAmounts merged)

    kept :: SupplyChainEntry -> Bool
    kept e = M.member (sceProcessId e) above && maybe True (\cap -> sceDepth e >= 0 && sceDepth e <= cap) (scfMaxDepth scf)

    linked :: SupplyChainEdge -> Bool
    linked e = M.member (sceEdgeFrom e) above && (sceEdgeTo e == rootId || M.member (sceEdgeTo e) above)

{- | One entry per process, its quantities summed over the routes that reached
it, and one edge per pair: two walks of a database give a pair the same amount.
-}
oncePerProcess :: Collected -> Collected
oncePerProcess c =
    c
        { cEntries = M.elems (M.fromListWith joined [(sceProcessId e, e) | e <- cEntries c])
        , cEdges = M.elems (M.fromList [((sceEdgeFrom e, sceEdgeTo e), e) | e <- cEdges c])
        }
  where
    joined :: SupplyChainEntry -> SupplyChainEntry -> SupplyChainEntry
    joined a b =
        a
            { sceQuantityPerUnit = sceQuantityPerUnit a + sceQuantityPerUnit b
            , sceScalingFactor = sceScalingFactor a + sceScalingFactor b
            , sceDepth = min (sceDepth a) (sceDepth b)
            }

-- | Each entry's consumers in the chain, one per edge it supplies: edges are one per pair.
countConsumers :: Collected -> Collected
countConsumers c = c{cEntries = [e{sceUpstreamCount = M.findWithDefault 0 (sceProcessId e) counts} | e <- cEntries c]}
  where
    counts :: M.Map Text Int
    counts = M.fromListWith (+) [(sceEdgeFrom e, 1) | e <- cEdges c]

-- | The databases a chain withholds: those the filter names, never the one asked.
refusingFor :: Text -> SupplyChainFilter -> S.Set Text
refusingFor rootDbName scf = S.delete rootDbName (scfWithheld scf)

{- | Take the entries of the refusing databases out of a chain, and the edges
touching them: each of those databases leaves one line counting its
processes, and each listed process buying from one is named with it. The
total stays, a count of what the chain reaches; the entries are filtered
before a page is cut, so no page comes out short.
-}
withholdEntries :: S.Set Text -> Collected -> (Collected, [WithheldProcesses], [WithheldInput])
withholdEntries refusing (Collected amounts entries edges reached) =
    ( Collected amounts shown (filter (not . touches) edges) reached
    , [ WithheldProcesses{wprDatabase = name, wprProcesses = n, wprReason = withheldSentence name ReadInventory}
      | (name, n) <- M.toList (M.fromListWith (+) [(sceDatabaseName e, 1) | e <- hidden])
      ]
    , S.toList
        ( S.fromList
            [ WithheldInput{wiConsumer = sceEdgeTo e, wiDatabase = sceEdgeFromDb e}
            | e <- edges
            , sceEdgeFromDb e `S.member` refusing
            , not (sceEdgeToDb e `S.member` refusing)
            ]
        )
    )
  where
    hidden, shown :: [SupplyChainEntry]
    (hidden, shown) = L.partition ((`S.member` refusing) . sceDatabaseName) entries

    touches :: SupplyChainEdge -> Bool
    touches e = sceEdgeFromDb e `S.member` refusing || sceEdgeToDb e `S.member` refusing

{- | Recursive helper: for every cross-DB link emerging from @consumerScaling@,
solve the induced dep demand and collect entries\/edges from the dep DB
(filtered by the same 'SupplyChainFilter' as the root). Returns
@(total_active_count, filtered_entries, edges)@ summed across all reached
dep DBs at this depth and deeper. No pagination here – that's applied once
at the top level on the merged list.
-}
walkDepLevels ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    Consumer ->
    -- | extra virtual links visible at this level
    [CrossDBLink] ->
    SupplyChainFilter ->
    -- | levels of dependency crossed, bounding the recursion
    Int ->
    -- | visited DB names (cycle guard)
    S.Set Text ->
    IO (Either ServiceError Collected)
walkDepLevels unitCfg geographies depLookup consumer extras scf depth visited
    | depth >= SharedSolver.maxDepsDepth = pure (Right mempty)
    | otherwise = do
        let links = consumerLinks consumer extras
            entered = enteredDepths consumer extras
            calls =
                [ DepCall
                    { dcName = name
                    , dcDemands = demands
                    , dcLinks = M.findWithDefault [] name links
                    , -- A substitution's cancelling link nets a supplier's demand to zero: not bought, not an entry.
                      dcEntered = M.restrictKeys (M.findWithDefault M.empty name entered) (M.keysSet (M.filter ((/= 0) . saAmount) demands))
                    }
                | (name, demands) <- M.toList (accumulateDepDemandsWith (coDb consumer) extras (coScaling consumer))
                ]
        results <- mapM (resolveOneDep unitCfg geographies depLookup scf depth visited) calls
        pure $ case lefts results of
            (err : _) -> Left err
            [] -> Right (mconcat (rights results))

{- | For a single dep DB: solve its induced demand, collect filtered entries
using the shared 'collectSupplyChainEntries' helper (so it gets the same
minQuantity/maxDepth pruning as the root walk), then recurse.
-}
resolveOneDep ::
    UnitConfig ->
    Geographies ->
    SharedSolver.DepSolverLookup ->
    SupplyChainFilter ->
    -- | levels of dependency crossed, bounding the recursion
    Int ->
    -- | visited
    S.Set Text ->
    DepCall ->
    IO (Either ServiceError Collected)
resolveOneDep unitCfg geographies depLookup scf depth visited call
    | depDbName `S.member` visited = pure (Right mempty)
    | otherwise = do
        mDep <- depLookup depDbName
        case mDep of
            Nothing -> pure (Right mempty) -- unloaded dep DB: silent skip (matches LCIA path)
            Just (depDb, depSolver) -> case depDemandsToVector unitCfg depDbName depDb (dcDemands call) of
                Left err -> pure (Left (MatrixError err))
                Right demandVec -> supplyFor depDb depSolver demandVec >>= either (pure . Left) (reached depDb)
  where
    depDbName :: Text
    depDbName = dcName call

    -- What the dependency holds at the scaling the call asks of it, and whatever it reaches in turn.
    reached :: Database -> U.Vector Double -> IO (Either ServiceError Collected)
    reached depDb depScaling = do
        eDeeper <-
            walkDepLevels
                unitCfg
                geographies
                depLookup
                supplier
                []
                scf
                (depth + 1)
                (S.insert depDbName visited)
        pure $ case crossEdges unitCfg call supplier of
            Left err -> Left (MatrixError err)
            Right edges -> ((local <> Collected M.empty [] edges []) <>) <$> eDeeper
      where
        level :: WalkLevel
        level = DepLevel (enteredAt depDb)

        local :: Collected
        local =
            collectSupplyChainEntries
                geographies
                depDb
                depDbName
                level
                depScaling
                scf

        supplier :: Consumer
        supplier = Consumer depDbName depDb level depScaling

    enteredAt :: Database -> IM.IntMap Int
    enteredAt depDb =
        IM.fromListWith
            min
            [ (fromIntegral (dbActivityIndex depDb V.! fromIntegral pid), d)
            | (supplier, d) <- M.toList (dcEntered call)
            , Just pid <- [findProcessId depDb (prActivity supplier) (prProduct supplier)]
            ]

{- | Build reverse adjacency (consumer -> [supplier]) from a vector of
technosphere sparse triplets. Each triplet @(row=supplier, col=consumer)@
contributes one edge into @col@'s neighbour list, which a breadth-first
search reads depths from.
-}
buildAdjacencyFromTriples :: U.Vector SparseTriple -> IM.IntMap [Int]
buildAdjacencyFromTriples =
    U.foldl'
        ( \acc (SparseTriple row col _) ->
            IM.insertWith (++) (fromIntegral col) [fromIntegral row] acc
        )
        IM.empty

{- | Every node's shortest distance from one start, by a plain breadth-first
search: the root level has a single start, and the general search below pays
a log factor it does not need.
-}
bfsDepth :: Int -> IM.IntMap [Int] -> IM.IntMap Int
bfsDepth root adj = go (Empty |> root) (IM.singleton root 0)
  where
    go :: Seq Int -> IM.IntMap Int -> IM.IntMap Int
    go Empty depths = depths
    go (node :<| queue) depths =
        let d = IM.findWithDefault 0 node depths
            fresh = [n | n <- IM.findWithDefault [] node adj, not (IM.member n depths)]
         in go (L.foldl' (|>) queue fresh) (L.foldl' (\m n -> IM.insert n (d + 1) m) depths fresh)

{- | Every node's shortest distance from a set of starting nodes, each
starting at its own depth: a dependency is entered at several suppliers, each
one deeper than the process buying it.
-}
bfsDepthFrom :: IM.IntMap Int -> IM.IntMap [Int] -> IM.IntMap Int
bfsDepthFrom starts adj = go (S.fromList [(d, node) | (node, d) <- IM.toList starts]) starts
  where
    go :: S.Set (Int, Int) -> IM.IntMap Int -> IM.IntMap Int
    go frontier depths = case S.minView frontier of
        Nothing -> depths
        Just ((d, node), rest)
            | IM.findWithDefault maxBound node depths < d -> go rest depths
            | otherwise ->
                let closer = [n | n <- IM.findWithDefault [] node adj, maybe True (> d + 1) (IM.lookup n depths)]
                 in go
                        (foldr (\n -> S.insert (d + 1, n)) rest closer)
                        (foldr (\n -> IM.insert n (d + 1)) depths closer)

{- | BFS from root; stop at the first node (other than root) satisfying a predicate.
Returns the path from root to that node (inclusive), or Nothing.
-}
bfsToPattern :: (Ord k) => k -> (k -> Bool) -> M.Map k [k] -> Maybe [k]
bfsToPattern from matches adj = go (Empty |> from) (M.singleton from from)
  where
    go Empty _ = Nothing
    go (node :<| queue) parents
        | node /= from && matches node = Just (reconstruct node parents)
        | otherwise =
            let neighbors = M.findWithDefault [] node adj
                (queue', parents') =
                    L.foldl'
                        ( \(q, p) n ->
                            if M.member n p
                                then (q, p)
                                else (q |> n, M.insert n node p)
                        )
                        (queue, parents)
                        neighbors
             in go queue' parents'
    reconstruct n ps
        | n == from = [n]
        | otherwise = reconstruct (ps M.! n) ps ++ [n]

-- | Get reference product amount for an activity (defaults to 1.0)
getReferenceProductAmount :: Activity -> Double
getReferenceProductAmount activity =
    maybe 1.0 exchangeAmount (L.find exchangeIsReference (nonPlainExchanges activity))

{- | Run sensitivity analysis on a process: compute the baseline scaling
vector @x₀@ once, then resolve every 'Perturbation' to a (consumer column,
sparse perturbation) spec and dispatch all valid specs to 'perturbABatch'
in a __single__ solve of all their right-hand sides.

The 'perDelta' is __relative__: the resolved coefficient @a@ is multiplied
by @(1 + delta)@, so the absolute Δ passed to the kernel is @a * delta@.
A positive entry in @perturb@ adds @u·e_col^T@ to @(I-A)@, which decreases
@A_ij@; we negate to flip the convention so @delta=+0.05@ means \"+5%\".

Per-perturbation errors (missing technosphere link, singular update,
cross-DB qualified id in V1) are returned alongside the perturbation –
they do not abort the sweep. Only the baseline solve and the global
process-id resolution can fail at the outer 'ServiceError' level.

V1: @perConsumer@ and @perSupplier@ must live in the root DB (no
@\"dbName::pid\"@ form). Cross-DB perturbations require generalizing
'applySubstitutionsAt' and are out of scope here.
-}
computeSensitivities ::
    Database ->
    SharedSolver ->
    ProcessId ->
    [Perturbation] ->
    IO (Either ServiceError (U.Vector Double, [(Perturbation, Either Text (U.Vector Double))]))
computeSensitivities db sharedSolver processId perts = case demandFor db processId of
    Left err -> pure (Left err)
    Right demandVec ->
        supplyFor db sharedSolver demandVec >>= \case
            Left err -> pure (Left err)
            Right baselineX -> do
                -- Resolve each perturbation up-front. Resolution errors graft onto
                -- the final result; resolved specs go to the batch (a Left becomes
                -- a no-op empty spec so the batch preserves indexing).
                let resolved = map (resolveSpec db) perts
                smResults <-
                    perturbABatch (suppliesFor db sharedSolver) baselineX (map (fromRight (0, [])) resolved)
                let combined = zipWith3 step perts resolved smResults
                    step p (Left e) _ = (p, Left e)
                    step p (Right _) sm = (p, sm)
                pure $ Right (baselineX, combined)

resolveSpec :: Database -> Perturbation -> Either Text (Int, [(Int, Double)])
resolveSpec db p = do
    consumerPid <- resolveRootOnly db (perConsumer p)
    supplierPid <- resolveRootOnly db (perSupplier p)
    case findTechCoefficient db (TechLink consumerPid supplierPid) of
        Nothing ->
            Left $
                "no link from consumer "
                    <> perConsumer p
                    <> " to supplier "
                    <> perSupplier p
        Just a ->
            let deltaAbs = -(a * perDelta p)
             in Right (fromIntegral consumerPid, [(fromIntegral supplierPid, deltaAbs)])

-- V1: root-DB only – qualified "db::pid" is rejected per perturbation
resolveRootOnly :: Database -> Text -> Either Text ProcessId
resolveRootOnly db t
    | "::" `T.isInfixOf` t =
        Left ("cross-DB perturbation not supported in V1: " <> t)
    | otherwise =
        case resolveScorable db t of
            Right (pid, _) -> Right pid
            Left (InvalidProcessId msg) -> Left msg
            Left (AmbiguousActivity msg) -> Left msg
            Left (ActivityNotFound msg) -> Left ("process not found: " <> msg)
            Left (NotScorable msg) -> Left msg
            Left e -> Left (T.pack (show e))

{- | A global ('AllConsumers') substitution enumerates the replaced supplier's
consumers from the __root__ technosphere row, so @from@ must live in the
root DB. Reject a dep-qualified @from@ up front rather than letting the
per-level filter route it to a dep level (or silently drop it when that dep
is never visited). Per-edge ('OneEdge') subs are unaffected – they keep
their existing cross-DB freedom.
-}
globalFromMustLiveInRoot :: RootDb -> [Substitution] -> Either ServiceError ()
globalFromMustLiveInRoot rootDb subs =
    case [ fromDb
         | sub <- subs
         , let (fromDb, _) = parseSubRef rootDb (subFrom sub)
         , fromDb /= unRootDb rootDb
         , AllConsumers <- [subScope sub]
         ] of
        [] -> Right ()
        (d : _) ->
            Left $
                MatrixError $
                    "a global swap requires the supplier swapped out (from) to live in the root database (got: " <> d <> ")"

{- | What-if inventory with substitutions applied at every DB level of the
dep graph. Substitutions are filtered at each level by
'applySubstitutionsAt' – a sub whose consumer lives in a dep DB is
applied when the recursion reaches that dep DB's solver, not at root.

This generalizes the root-only path: substitutions in @subFrom@/@subTo@
may live in any loaded database (qualified as @"dbName::pid"@), and a
'OneEdge' consumer may also be qualified – the filter finds the right
level. Global ('AllConsumers') subs are anchored at their root @from@.
-}
inventoryWithSubsAndDeps ::
    UnitConfig ->
    SharedSolver.DepSolverLookup ->
    Database ->
    -- | root DB name (for qualified-PID parsing)
    Text ->
    SharedSolver ->
    ProcessId ->
    [Substitution] ->
    IO (Either ServiceError SharedSolver.CrossDBSolution)
inventoryWithSubsAndDeps unitCfg depLookup db rootDbName solver pid subs =
    case globalFromMustLiveInRoot rootDb subs of
        Left e -> pure (Left e)
        Right () -> do
            eValid <- validateAnchorDbs depLookup db rootDb subs
            case eValid of
                Left e -> pure (Left e)
                Right () -> case demandFor db pid of
                    Left e -> pure (Left e)
                    Right demand -> do
                        res <- goWithSubsAndDeps unitCfg depLookup db (ThisDb rootDbName) rootDb solver [demand] subs 0
                        pure $ case res of
                            Left err -> Left err
                            Right (sol : _) -> Right sol
                            Right [] ->
                                -- unreachable: K=1 single-demand always yields one solution.
                                -- Surface as Left rather than fabricate an empty solution
                                -- with no 'csScalings' (NonEmpty forbids it).
                                Left $ MatrixError "inventoryWithSubsAndDeps: empty result for single demand"
  where
    rootDb = RootDb rootDbName

{- | Reject substitutions whose anchor DB (the 'OneEdge' consumer, or the
'AllConsumers' replaced supplier) is qualified to a DB that is either
unloaded or not reachable from @rootDbName@ via 'dbCrossDBLinks'. Such
subs would otherwise be silently filtered at every level of the
recursion (because the anchor DB never appears as @thisDbName@),
which violates the no-silent-errors invariant.
-}
validateAnchorDbs ::
    SharedSolver.DepSolverLookup ->
    Database ->
    RootDb ->
    [Substitution] ->
    IO (Either ServiceError ())
validateAnchorDbs depLookup rootDbObj rootDb subs = do
    let rootDbName = unRootDb rootDb
        externalAnchorDbs =
            S.delete rootDbName $
                S.fromList
                    [ cDb
                    | sub <- subs
                    , let (cDb, _) = parseSubRef rootDb (subAnchorRef sub)
                    ]
    if S.null externalAnchorDbs
        then pure (Right ())
        else do
            reachable <- reachableDepDbs depLookup rootDbName rootDbObj
            maybe (pure (Right ())) refuse (S.lookupMin (externalAnchorDbs `S.difference` reachable))
  where
    refuse :: Text -> IO (Either ServiceError ())
    refuse d = do
        mLoad <- depLookup d
        pure $ Left $ MatrixError $ case mLoad of
            Nothing -> "swap consumer references unloaded database: " <> d
            Just _ ->
                "swap consumer database '"
                    <> d
                    <> "' is not reachable from root database's dep-graph"

{- | BFS the loaded portion of the dep-DB DAG from @rootDbName@. Returns
the set of DB names that are statically reachable via 'dbCrossDBLinks'
chains (including unloaded leaves – 'validateAnchorDbs' distinguishes
loaded-but-unreachable from unloaded).
-}
reachableDepDbs ::
    SharedSolver.DepSolverLookup ->
    Text ->
    Database ->
    IO (S.Set Text)
reachableDepDbs depLookup rootDbName rootDb = go (S.singleton rootDbName) [rootDb]
  where
    go visited [] = pure visited
    go visited (cur : queue) = do
        let childNames = S.fromList [cdlSourceDatabase l | l <- dbCrossDBLinks cur]
            unvisited = S.toList (childNames `S.difference` visited)
            visited' = visited `S.union` childNames
        mPairs <- mapM depLookup unvisited
        let loadedChildren = [cdb | Just (cdb, _) <- mPairs]
        go visited' (loadedChildren ++ queue)

{- | Recursive what-if inventory with per-level substitution application.
Mirrors 'SharedSolver.goWithDepsFromScalings' but inserts
'applySubstitutionsAt' between the solve and the dep-demand accumulation
at every DB level, letting substitutions target consumers in any DB.
-}
goWithSubsAndDeps ::
    UnitConfig ->
    SharedSolver.DepSolverLookup ->
    -- | THIS DB
    Database ->
    -- | THIS DB's name
    ThisDb ->
    -- | ROOT DB's name (default for bare consumer/from/to refs)
    RootDb ->
    -- | THIS DB's cached solver
    SharedSolver ->
    -- | demand vectors at this level
    [Demand] ->
    -- | full sub list (filtered per level)
    [Substitution] ->
    -- | recursion depth
    Int ->
    IO (Either ServiceError [SharedSolver.CrossDBSolution])
goWithSubsAndDeps unitCfg depLookup thisDb thisDbName rootDb solver demands allSubs depth =
    solveMultiWithSharedSolver solver demands >>= \case
        Left why -> pure (Left (MatrixError (SharedSolver.refusal thisDb solver why)))
        Right scalings ->
            applySubstitutionsAt unitCfg depLookup thisDb thisDbName rootDb solver scalings allSubs >>= \case
                Left e -> pure (Left e)
                Right (Swapped scalings' virtualLks _) -> propagate scalings' virtualLks
  where
    propagate scalings' virtualLks = do
        let localInvs = map (applyBiosphereMatrix thisDb) scalings'
            baseSolutions =
                zipWith
                    (\inv s -> SharedSolver.CrossDBSolution inv (NE.singleton (SharedSolver.Reached (unThisDb thisDbName) thisDb s)) IncludeLongTerm)
                    localInvs
                    scalings'
        if depth >= SharedSolver.maxDepsDepth
            then pure (Right baseSolutions)
            else do
                let perRootDepDemands = map (accumulateDepDemandsWith thisDb virtualLks) scalings'
                    allDepDbs = S.toList $ S.unions $ map M.keysSet perRootDepDemands
                if null allDepDbs
                    then pure (Right baseSolutions)
                    else do
                        depResults <-
                            mapConcurrently
                                (resolveDepWithSubs unitCfg depLookup rootDb perRootDepDemands allSubs depth)
                                allDepDbs
                        pure $ case sequence depResults of
                            Left err -> Left err
                            Right depSolsByDb ->
                                -- Absent dep DBs contribute 'Nothing'; drop
                                -- them before the merge (see 'mergeSolutions').
                                let perRootDepSols = map catMaybes (L.transpose depSolsByDb)
                                 in Right $
                                        zipWith
                                            SharedSolver.mergeSolutions
                                            baseSolutions
                                            perRootDepSols

{- | Dep resolver variant that threads the substitution list into the
recursion. Matches 'SharedSolver.resolveDep' but delegates to
'goWithSubsAndDeps' instead of the plain path.
-}
resolveDepWithSubs ::
    UnitConfig ->
    SharedSolver.DepSolverLookup ->
    -- | ROOT DB's name (default for bare consumer/from/to refs)
    RootDb ->
    [DepDemands] ->
    [Substitution] ->
    Int ->
    Text ->
    IO (Either ServiceError [Maybe SharedSolver.CrossDBSolution])
resolveDepWithSubs unitCfg depLookup rootDb perRootDepDemands allSubs depth depDbName = do
    depM <- depLookup depDbName
    case depM of
        Nothing ->
            -- Same shape as 'SharedSolver.resolveDep': absent dep DB
            -- contributes 'Nothing' at every root; dropped before merge.
            pure (Right (replicate (length perRootDepDemands) Nothing))
        Just (depDb, depSolver) ->
            case SharedSolver.prepareDepDemandVecs unitCfg depDbName depDb perRootDepDemands of
                Left err -> pure (Left (MatrixError err))
                Right depDemandVecs -> do
                    sols <- goWithSubsAndDeps unitCfg depLookup depDb (ThisDb depDbName) rootDb depSolver depDemandVecs allSubs (depth + 1)
                    pure $ fmap (map Just) sols

{- | A root's solved amounts with the links they were solved with: its own
database's, as the swaps moved them, and the links to other databases the
swaps add or cancel. One value, so a chain never draws amounts against links
they were not solved with.
-}
data RootSolution = RootSolution
    { rsScaling :: !(U.Vector Double)
    , rsTriples :: !(U.Vector SparseTriple)
    , rsExtraLinks :: ![CrossDBLink]
    }
    deriving (Show)

-- | A root solved with no swap: its database's links as loaded.
unswapped :: Database -> U.Vector Double -> RootSolution
unswapped db x = RootSolution x (dbTechnosphereTriples db) []

{- | Cross-DB substitution resolver (root-only path, used by supply-chain).

Solves the root scaling vector then delegates to 'applySubstitutionsAt'
against the root DB. Keeps the \"consumer must live in root\" guard
because supply-chain renders only the root technosphere graph – a
dep-DB consumer sub would be silently ignored here, so we surface it as
an error (the inventory/LCIA path lifts this restriction via
'goWithSubsAndDeps').
-}
computeScalingVectorWithSubstitutionsCrossDB ::
    UnitConfig ->
    SharedSolver.DepSolverLookup ->
    Database ->
    -- | root DB name
    Text ->
    SharedSolver ->
    ProcessId ->
    [Substitution] ->
    IO (Either ServiceError RootSolution)
computeScalingVectorWithSubstitutionsCrossDB unitCfg depLookup db rootDbName solver pid subs =
    -- A global @from@ outside root is reported as such (not as a "consumer"
    -- error); the per-edge consumer guard below then applies only to 'OneEdge'.
    case globalFromMustLiveInRoot rootDb subs of
        Left e -> pure (Left e)
        Right () -> case firstNonRootAnchor of
            Just cDb ->
                pure $
                    Left $
                        MatrixError $
                            "swap consumer must live in root database (got: " <> cDb <> ")"
            Nothing -> case demandFor db pid of
                Left e -> pure (Left e)
                Right demandVec ->
                    supplyFor db solver demandVec >>= \case
                        Left e -> pure (Left e)
                        Right originalX -> do
                            res <- applySubstitutionsAt unitCfg depLookup db (ThisDb rootDbName) rootDb solver [originalX] subs
                            pure $ case res of
                                Left e -> Left e
                                Right (Swapped (x' : _) links moves) -> Right (RootSolution x' (movedTriples moves (dbTechnosphereTriples db)) links)
                                Right (Swapped [] _ _) -> Right (unswapped db originalX) -- unreachable: K=1
  where
    rootDb = RootDb rootDbName
    firstNonRootAnchor =
        case [ cDb
             | sub <- subs
             , let (cDb, _) = parseSubRef rootDb (subAnchorRef sub)
             , cDb /= rootDbName
             ] of
            (d : _) -> Just d
            [] -> Nothing

{- | A substitution endpoint resolved against the loaded databases.
'Here' means the activity lives in @thisDb@ (no cross-DB plumbing
needed); 'Elsewhere' carries the dep-DB descriptor required to look up
static cross-DB links and synthesise virtual ones.

The ADT replaces a @(Bool, Bool)@ dispatch on @(fromDb == thisDbName,
toDb == thisDbName)@: each constructor names what the boolean meant.
-}
data Endpoint
    = Here !ProcessId
    | Elsewhere !DepRef

-- | An endpoint that lives in a dependency database.
data DepRef = DepRef
    { drDbName :: !Text
    , drDb :: !Database
    , drPid :: !ProcessId
    , drRef :: !ProcessRef
    }

{- | A planned rank-1 update @(I-A) + u·vᵀ@ for one swap, plus the virtual
cross-DB links it introduces or cancels. @ruU@ is the supplier-axis
perturbation; @ruV@ the consumer-axis projection: @e_consumer@ for a swap at
one consumer ('planUpdate'), the replaced supplier's technosphere row for a
swap at every consumer ('planGlobalWithinDB'). Planned purely from resolved
endpoints, applied by 'rankOneCarry'.
-}
data RankOneUpdate = RankOneUpdate
    { ruU :: ![(Int, Double)]
    , ruV :: ![(Int, Double)]
    , ruLinks :: ![CrossDBLink]
    }

{- | The two ends of one technosphere coefficient @A[supplier, consumer]@.
Named because the ends are both a 'ProcessId': read the matrix at
@A[consumer, supplier]@ and you get a well-formed answer about the wrong
edge, which no test would notice.
-}
data TechLink = TechLink
    { tlConsumer :: !ProcessId
    , tlSupplier :: !ProcessId
    }
    deriving (Eq, Ord, Show)

{- | What the swaps of one level did: the scalings they lead to, the links to
other databases they add or cancel, and what they added to the level's own
coefficients, summed per link. The last is read from the very updates the
solve applied, so the links drawn are the ones the amounts were solved with.
-}
data Swapped = Swapped
    { swScalings :: ![U.Vector Double]
    , swLinks :: ![CrossDBLink]
    , swMoves :: !(M.Map TechLink Double)
    }
    deriving (Show)

-- | What an update adds to the coefficients: it takes @u_i·v_j@ off @A_ij@ ('rankOneCarry').
movesOf :: RankOneUpdate -> M.Map TechLink Double
movesOf upd =
    M.fromListWith (+) [(TechLink (fromIntegral j) (fromIntegral i), negate (ui * vj)) | (i, ui) <- ruU upd, (j, vj) <- ruV upd]

{- | A database's links as swaps moved them. An untouched pair keeps its
triples as stored. A touched pair becomes one triple, its stored coefficients
summed and then its moves added, and none when that nets to nothing, or when
it would link a process to itself, which a loaded database never does.
-}
movedTriples :: M.Map TechLink Double -> U.Vector SparseTriple -> U.Vector SparseTriple
movedTriples moves triples
    | M.null moves = triples
    | otherwise = U.filter (not . touched) triples U.++ U.fromList (M.elems (M.mapMaybeWithKey moved moves))
  where
    linkOf :: SparseTriple -> TechLink
    linkOf (SparseTriple row col _) = TechLink (fromIntegral col) (fromIntegral row)

    touched :: SparseTriple -> Bool
    touched t = linkOf t `M.member` moves

    stored :: M.Map TechLink Double
    stored = M.fromListWith (flip (+)) [(linkOf t, v) | t@(SparseTriple _ _ v) <- U.toList triples, touched t]

    moved :: TechLink -> Double -> Maybe SparseTriple
    moved link@(TechLink consumer supplier) move
        | consumer == supplier = Nothing
        -- Moves that cancel a coefficient leave rounding behind, not a link.
        | abs net <= 1e-12 * max (abs before) (abs move) = Nothing
        | otherwise = Just (SparseTriple (fromIntegral supplier) (fromIntegral consumer) net)
      where
        before = M.findWithDefault 0 link stored
        net = before + move

{- | A global substitution within one database: every consumer of @swapFrom@
buys @swapTo@ instead. Two 'ProcessId's again, and swapping them inverts the
unit factor κ rather than failing.
-}
data Swap = Swap
    { swapFrom :: !ProcessId
    , swapTo :: !ProcessId
    }

{- | The replaced supplier's technosphere row: every consumer that sources
from @supplier@, paired with the (normalized) coefficient. Index space
matches 'rankOneCarry' / 'findTechCoefficient' (ProcessId == matrix index).
Empty when the supplier is consumed nowhere.
-}
technosphereRow :: Database -> ProcessId -> [(Int, Double)]
technosphereRow db supplier =
    let supplierIdx = fromIntegral supplier :: Int32
     in [ (fromIntegral col, val)
        | SparseTriple row col val <- U.toList (dbTechnosphereTriples db)
        , row == supplierIdx
        ]

{- | The replaced supplier's row, or 'Left' when it is consumed nowhere – a
global substitution on such an activity is vacuous, never a silent no-op.
-}
requireConsumers :: Database -> ProcessId -> Either ServiceError [(Int, Double)]
requireConsumers db supplier = case technosphereRow db supplier of
    [] -> Left $ MatrixError $ "global swap: process is consumed nowhere: " <> processIdToText db supplier
    row -> Right row

{- | The reference exchange a substitution reads, which is the produced one.
Deliberately narrower than 'exchangeIsReference' alone: an activity that
treats a waste has a reference input, and no unit to normalize a column to.
-}
isReferenceOutput :: Exchange -> Bool
isReferenceOutput ex = exchangeIsReference ex && not (exchangeIsInput ex)

-- | Reference-product unit an activity's technosphere column is normalized to.
referenceProductUnit :: Database -> ProcessId -> Maybe Text
referenceProductUnit db pid =
    getUnitNameForExchange (dbUnits db)
        <$> L.find isReferenceOutput (nonPlainExchanges (dbActivities db V.! fromIntegral pid))

{- | Unit-conversion factor κ for a within-DB substitution @from → to@: how
many reference units of @to@'s product equal one of @from@'s, so the
coefficient @a@ (in @from@'s unit) becomes @a·κ@ on @to@. Identical units
give @κ = 1@ (matching the per-edge path, which assumes same-unit
suppliers). 'Left' when the two reference products are dimensionally
incompatible – never a silently wrong coefficient.
-}
substitutionUnitFactor :: UnitConfig -> Database -> Swap -> Either ServiceError Double
substitutionUnitFactor unitCfg db (Swap fromPid toPid) = do
    fromUnit <- maybe (Left $ noRefUnit fromPid) Right $ referenceProductUnit db fromPid
    toUnit <- maybe (Left $ noRefUnit toPid) Right $ referenceProductUnit db toPid
    -- Identical units are κ = 1 by definition, independent of the conversion
    -- table (which may not list every unit). Only differing units need a lookup.
    if fromUnit == toUnit
        then Right 1.0
        else maybe (Left $ incompatible fromUnit toUnit) Right $ convertUnit unitCfg fromUnit toUnit 1.0
  where
    noRefUnit pid = MatrixError $ "swap endpoint has no reference product unit: " <> processIdToText db pid
    incompatible fu tu =
        MatrixError $ "global swap units are incompatible: " <> fu <> " -> " <> tu <> " (no conversion factor)"

{- | Plan a within-DB global swap @from → to@ as a two-sided rank-1 update:
@u = e_from - κ·e_to@, @v = from@'s technosphere row. The +1 at @from@
removes it from every consumer; the @-κ@ at @to@ adds the unit-converted
demand. No virtual links (both suppliers live in this DB).
-}
planGlobalWithinDB :: UnitConfig -> Database -> Swap -> Either ServiceError RankOneUpdate
planGlobalWithinDB unitCfg db swap@(Swap fromPid toPid) = do
    v <- requireConsumers db fromPid
    kappa <- substitutionUnitFactor unitCfg db swap
    Right $ RankOneUpdate [(fromIntegral fromPid, 1.0), (fromIntegral toPid, negate kappa)] v []

-- | A supplier, by its database and its process.
data Supplier = Supplier !Text !ProcessId
    deriving (Eq)

-- | Where a swap applies, once its consumer is resolved.
data SwapAt = AtEveryConsumer | AtConsumer !ProcessId

-- | One substitution, resolved and planned: the supplier it swaps out, where, and its update.
data PlannedSwap = PlannedSwap
    { psSub :: !Substitution
    , psSwappedOut :: !Supplier
    , psAt :: !SwapAt
    , psUpdate :: !RankOneUpdate
    }

{- | Two swaps of one supplier at one consumer would each remove the
coefficient the database lists there, leaving a negative amount of it. A swap
at every consumer meets any other swap of its supplier.
-}
refuseOverlaps :: [PlannedSwap] -> Either ServiceError ()
refuseOverlaps planned = case [(a, b) | (a : rest) <- L.tails planned, b <- rest, meet a b] of
    [] -> Right ()
    (a, b) : _ ->
        Left . MatrixError $
            "The swaps of "
                <> subFrom (psSub a)
                <> " by "
                <> subTo (psSub a)
                <> " and by "
                <> subTo (psSub b)
                <> " swap it out at the same consumer: keep one"
  where
    meet :: PlannedSwap -> PlannedSwap -> Bool
    meet a b = psSwappedOut a == psSwappedOut b && sameConsumer (psAt a) (psAt b)

    sameConsumer :: SwapAt -> SwapAt -> Bool
    sameConsumer (AtConsumer x) (AtConsumer y) = x == y
    sameConsumer AtEveryConsumer _ = True
    sameConsumer _ AtEveryConsumer = True

-- | What the swaps applied so far did, and the solver of the system they leave.
data Carried = Carried
    { crSwapped :: !Swapped
    , crSolve :: !Solve
    }

{- | Apply all substitutions whose consumer lives in @thisDbName@ to the
given scaling vectors. Substitutions whose consumer lives elsewhere are
skipped at this level – they'll match at the DB where their consumer
lives during the recursive traversal in 'goWithSubsAndDeps'.

Classifies each sub by where its old/new suppliers live relative to
@thisDbName@:

* Case A – both in this DB: symmetric rank-1 update @[(old,+a),(new,-a)]@.
* Case B – old in this DB, new elsewhere: asymmetric root update
  @[(old,+a)]@ plus a virtual @CrossDBLink@ routing demand @+a@ to the
  other-DB supplier.
* Case C – old elsewhere, new in this DB: asymmetric root update
  @[(new,-a_norm)]@ plus a virtual @CrossDBLink@ with negative coefficient
  that cancels the existing static link.
* Case D – both elsewhere: no matrix change; two virtual @CrossDBLink@
  entries (@-a@ on the old supplier, @+a@ on the new).

Missing dep DBs, unresolved qualified PIDs, and Case-C without a matching
static link surface as 'MatrixError' (no silent fallback – the caller
maps to 422).
-}
applySubstitutionsAt ::
    -- | unit config (κ for within-DB global swaps)
    UnitConfig ->
    SharedSolver.DepSolverLookup ->
    -- | THIS DB
    Database ->
    -- | THIS DB's name (the level the walker currently visits)
    ThisDb ->
    -- | ROOT DB (default for bare consumer/from/to refs, per 'Substitution')
    RootDb ->
    -- | THIS DB's cached solver
    SharedSolver ->
    -- | K scalings at this level
    [U.Vector Double] ->
    -- | full sub list (filtered to anchor==this)
    [Substitution] ->
    IO (Either ServiceError Swapped)
applySubstitutionsAt unitCfg depLookup thisDb thisDbObj rootDb solver scalings allSubs =
    case filter anchorLivesHere allSubs of
        [] -> pure $ Right (Swapped scalings [] M.empty)
        localSubs -> runExceptT $ do
            planned <- traverse plan localSubs
            hoistEither (refuseOverlaps planned)
            crSwapped <$> foldM apply (Carried (Swapped scalings [] M.empty) (suppliesFor thisDb solver)) planned
  where
    thisDbName = unThisDb thisDbObj

    -- Bare consumer/from/to refs all default to the root DB (per the
    -- 'Substitution' docstring), not whichever DB the recursive walker
    -- happens to be visiting. Using 'thisDb' instead would cause a bare
    -- consumer to be retried in every dep DB and fail with a spurious
    -- 'ActivityNotFound' on the first dep where the activity does not
    -- exist, and would also misroute bare suppliers in dep-level
    -- recursion. The 'RootDb' newtype on 'parseSubRef' makes the
    -- argument-swap unrepresentable.
    anchorLivesHere sub =
        let (aDb, _) = parseSubRef rootDb (subAnchorRef sub)
         in aDb == thisDbName

    -- Resolve and plan one substitution. 'from' is resolved before 'to' so a
    -- failing 'from' wins when both refs are unresolvable. A 'OneEdge' sub
    -- swaps the supplier on its single consumer column; an 'AllConsumers'
    -- sub swaps it on every consumer at once via one global rank-1 update.
    plan :: Substitution -> ExceptT ServiceError IO PlannedSwap
    plan sub = case subScope sub of
        OneEdge cRef -> do
            let (_, cPidText) = parseSubRef rootDb cRef
            (cPid, _) <- hoistEither $ resolveScorable thisDb cPidText
            (fromEp, toEp) <- resolveFromTo sub
            PlannedSwap sub (supplierOf fromEp) (AtConsumer cPid) <$> hoistEither (planUpdate sub cPid fromEp toEp)
        AllConsumers -> do
            (fromEp, toEp) <- resolveFromTo sub
            PlannedSwap sub (supplierOf fromEp) AtEveryConsumer <$> hoistEither (planGlobalUpdate fromEp toEp)

    supplierOf :: Endpoint -> Supplier
    supplierOf (Here pid) = Supplier thisDbName pid
    supplierOf (Elsewhere ref) = Supplier (drDbName ref) (drPid ref)

    -- Each update is solved by the system the earlier ones left, and hands
    -- the next one the system it leaves: a second swap reaching a consumer
    -- the first one changed reads that consumer's new supplier.
    apply :: Carried -> PlannedSwap -> ExceptT ServiceError IO Carried
    apply (Carried (Swapped xs links moves) solve) ps = do
        let upd = psUpdate ps
        carry <- ExceptT $ first (singularAt (psSub ps)) <$> rankOneCarry solve (fromIntegral (dbActivityCount thisDb)) (ruU upd) (ruV upd)
        pure (Carried (Swapped (map carry xs) (links ++ ruLinks upd) (M.unionWith (+) moves (movesOf upd))) (carriedBy carry solve))

    -- Name the swap a refusal comes from: a singular system can depend on
    -- the swaps listed before it.
    singularAt :: Substitution -> Text -> ServiceError
    singularAt sub why = MatrixError $ "The swap of " <> subFrom sub <> " by " <> subTo sub <> ", after the swaps listed before it: " <> why

    resolveFromTo sub = do
        let (fromDb, fromPidText) = parseSubRef rootDb (subFrom sub)
            (toDb, toPidText) = parseSubRef rootDb (subTo sub)
        fromEp <- ExceptT $ resolveEndpoint fromDb fromPidText
        toEp <- ExceptT $ resolveEndpoint toDb toPidText
        pure (fromEp, toEp)

    hoistEither = ExceptT . pure

    planUpdate ::
        Substitution ->
        ProcessId ->
        Endpoint ->
        Endpoint ->
        Either ServiceError RankOneUpdate
    -- Case A: both suppliers in this DB. Symmetric rank-1 on the consumer column.
    planUpdate sub cPid (Here fromPid) (Here toPid) = do
        a <- requireTech sub cPid fromPid
        Right $
            RankOneUpdate
                [(fromIntegral fromPid, a), (fromIntegral toPid, -a)]
                (atConsumer cPid)
                []
    -- Case B: drop this-DB oldSup, route demand to other-DB newSup.
    -- aRaw = aNorm * normFactor (the cross-DB link stores *raw* coefficients).
    planUpdate sub cPid (Here fromPid) (Elsewhere toRef) = do
        a <- requireTech sub cPid fromPid
        let aRaw = a * activityNormalizationFactor thisDb cPid
            newLk = virtualLinkTo cPid toRef aRaw
        Right $ RankOneUpdate [(fromIntegral fromPid, a)] (atConsumer cPid) [newLk]
    -- Case C: cancel existing cross-DB link, pull new this-DB supplier.
    planUpdate sub cPid (Elsewhere fromRef) (Here toPid) = do
        s <- requireStatic sub cPid fromRef
        let aRaw = cdlCoefficient s
            aNorm = aRaw / activityNormalizationFactor thisDb cPid
            cancel = s{cdlCoefficient = -aRaw}
        Right $ RankOneUpdate [(fromIntegral toPid, -aNorm)] (atConsumer cPid) [cancel]
    -- Case D: re-route demand between two other DBs; this-DB x unchanged.
    -- Unlike Case B, the new-link coefficient is the *raw* static value,
    -- not aNorm*normFactor – we're forwarding what the cancelled link carried.
    planUpdate sub cPid (Elsewhere fromRef) (Elsewhere toRef) = do
        s <- requireStatic sub cPid fromRef
        let aRaw = cdlCoefficient s
            cancel = s{cdlCoefficient = -aRaw}
            newLk = virtualLinkTo cPid toRef aRaw
        Right $ RankOneUpdate [] (atConsumer cPid) [cancel, newLk]

    -- Global swap @from → to@ over every consumer of @from@. @from@ must
    -- live in this (root) DB; @to@ either lives here (within-DB, two-sided
    -- rank-1 with unit factor κ) or in a dep DB (one-sided removal of @from@
    -- plus one virtual link per consumer carrying its raw demand to @to@).
    -- The projection of a swap at one consumer: that consumer's column.
    atConsumer :: ProcessId -> [(Int, Double)]
    atConsumer cPid = [(fromIntegral cPid, 1.0)]

    planGlobalUpdate :: Endpoint -> Endpoint -> Either ServiceError RankOneUpdate
    planGlobalUpdate fromEp toEp = case fromEp of
        Elsewhere _ ->
            Left $ MatrixError "a global swap requires the supplier swapped out (from) to live in the root database"
        Here fromPid -> case toEp of
            Here toPid -> planGlobalWithinDB unitCfg thisDb (Swap fromPid toPid)
            Elsewhere toRef -> do
                v <- requireConsumers thisDb fromPid
                let links =
                        [ virtualLinkTo (fromIntegral j) toRef (a * activityNormalizationFactor thisDb (fromIntegral j))
                        | (j, a) <- v
                        ]
                Right $ RankOneUpdate [(fromIntegral fromPid, 1.0)] v links

    virtualLinkTo :: ProcessId -> DepRef -> Double -> CrossDBLink
    virtualLinkTo = mkVirtualLink thisDb

    requireTech sub cPid fromPid =
        maybe (Left $ noTechLink sub cPid) Right $
            findTechCoefficient thisDb (TechLink cPid fromPid)

    requireStatic sub cPid fromRef =
        maybe (Left $ noStaticLink sub cPid (drDbName fromRef) (drPid fromRef)) Right $
            findStaticCrossDBLink thisDb cPid (drDbName fromRef) (drRef fromRef)

    noTechLink sub cPid =
        MatrixError $
            "No link from "
                <> processIdToText thisDb cPid
                <> " to supplier "
                <> subFrom sub

    noStaticLink sub cPid fromDb fromPid =
        MatrixError $
            "no cross-DB link from "
                <> processIdToText thisDb cPid
                <> " to "
                <> fromDb
                <> "::"
                <> T.pack (show fromPid)
                <> " (requested by swap "
                <> subFrom sub
                <> " -> "
                <> subTo sub
                <> ")"

    resolveEndpoint :: Text -> Text -> IO (Either ServiceError Endpoint)
    resolveEndpoint refDb pidText
        | refDb == thisDbName =
            pure $ Here . fst <$> resolveScorable thisDb pidText
        | otherwise = do
            mPair <- depLookup refDb
            pure $ case mPair of
                Nothing ->
                    Left $
                        MatrixError $
                            "swap references unloaded database: " <> refDb
                Just (depDb, _) -> case resolveScorable depDb pidText of
                    Left _ ->
                        Left $
                            MatrixError $
                                "swap PID not found in " <> refDb <> ": " <> pidText
                    Right (p, _) ->
                        Right $
                            Elsewhere
                                DepRef
                                    { drDbName = refDb
                                    , drDb = depDb
                                    , drPid = p
                                    , drRef = uncurry ProcessRef (dbProcessIdTable depDb V.! fromIntegral p)
                                    }

{- | Build a synthesized 'CrossDBLink' for a what-if substitution targeting a
dep-DB supplier. Mirrors the fields a real (load-time) link would have so
'accumulateDepDemandsWith' handles it identically – including the raw→refUnit
conversion in 'depDemandsToVector' (we set the exchange unit to the supplier's
own reference-product unit so no conversion is needed).
-}
mkVirtualLink ::
    -- | root DB (consumer side)
    Database ->
    -- | consumer's root ProcessId
    ProcessId ->
    -- | the supplier, in its own dependency database
    DepRef ->
    -- | raw exchange coefficient (pre-normalization)
    Double ->
    CrossDBLink
mkVirtualLink rootDb consumerPid DepRef{drDbName = depDbName, drDb = depDb, drPid = supPid, drRef = supRef} coef =
    let consumerRef = uncurry ProcessRef (dbProcessIdTable rootDb V.! fromIntegral consumerPid)
        supAct = dbActivities depDb V.! fromIntegral supPid
        refUnit = maybe "" (getUnitNameForExchange (dbUnits depDb)) (L.find isReferenceOutput (nonPlainExchanges supAct))
     in CrossDBLink
            { cdlConsumerActUUID = prActivity consumerRef
            , cdlConsumerProdUUID = prProduct consumerRef
            , -- Substitution links never enter 'dbCrossDBLinks' and the API
              -- surface only indexes load-time links by 'cdlConsumerFlowId',
              -- so the discriminator is unused for synthetic links.
              cdlConsumerFlowId = UUID.nil
            , cdlSupplierActUUID = prActivity supRef
            , cdlSupplierProdUUID = prProduct supRef
            , cdlCoefficient = coef
            , cdlExchangeUnit = refUnit
            , cdlFlowName = activityName supAct
            , cdlLocation = activityLocation supAct
            , cdlSourceDatabase = depDbName
            , cdlTiedAlternatives = []
            , cdlAnswers = Nothing
            }

{- | Find the static 'CrossDBLink' matching @(rootConsumer, depDbName, depSupplierUUIDs)@.
Returns 'Nothing' if no link exists – caller surfaces as 422 rather than
silently no-op.
-}
findStaticCrossDBLink :: Database -> ProcessId -> Text -> ProcessRef -> Maybe CrossDBLink
findStaticCrossDBLink rootDb consumerPid depDbName depSupRef =
    let consumerRef = uncurry ProcessRef (dbProcessIdTable rootDb V.! fromIntegral consumerPid)
        matches lk =
            cdlSourceDatabase lk == depDbName
                && cdlConsumerActUUID lk == prActivity consumerRef
                && cdlConsumerProdUUID lk == prProduct consumerRef
                && linkSupplier lk == depSupRef
     in case filter matches (dbCrossDBLinks rootDb) of
            (lk : _) -> Just lk
            [] -> Nothing

-- | Find the technosphere coefficient A[supplier, consumer] from the sparse triples
findTechCoefficient :: Database -> TechLink -> Maybe Double
findTechCoefficient db link =
    coefficient <$> U.find isWanted (dbTechnosphereTriples db)
  where
    consumerIdx, supplierIdx :: Int32
    consumerIdx = fromIntegral (tlConsumer link)
    supplierIdx = fromIntegral (tlSupplier link)
    isWanted :: SparseTriple -> Bool
    isWanted (SparseTriple row col _) = row == supplierIdx && col == consumerIdx
    coefficient :: SparseTriple -> Double
    coefficient (SparseTriple _ _ val) = val

{- | Find all activities that transitively depend on a given supplier.
BFS through the technosphere matrix tracking depth; optional max-depth cap.
When 'cnfEdges' is 'WithEdges', every technosphere coefficient whose endpoints
are both reachable from the supplier is emitted alongside the paginated
result list, mirroring SupplyChainResponse.scrEdges.
-}
getConsumers :: Geographies -> Database -> Text -> Text -> ConsumerFilter -> Either ServiceError ConsumersResponse
getConsumers geographies db dbName processIdText cnf = do
    (processId, _) <- resolveActivityAndProcessId db processIdText
    let core = cnfCore cnf
        -- Build adjacency list: supplier → [direct consumers]
        adj =
            M.fromListWith
                (++)
                [ (fromIntegral row :: ProcessId, [fromIntegral col :: ProcessId])
                | SparseTriple row col _ <- U.toList (dbTechnosphereTriples db)
                , row /= col -- skip self-loops
                ]

        -- BFS tracking depth per node (Map ProcessId depth)
        bfs depthMap [] = depthMap
        bfs depthMap frontier =
            let next =
                    [ (c, d + 1)
                    | (pid, d) <- frontier
                    , c <- M.findWithDefault [] pid adj
                    , not (M.member c depthMap)
                    ]
                -- deduplicate: keep minimum depth for nodes seen in this wave
                nextDeduped = M.toList $ M.fromListWith min next
                nextFiltered = filter (\(_, d) -> maybe True (d <=) (cnfMaxDepth cnf)) nextDeduped
                depthMap' = L.foldl' (\m (c, d) -> M.insert c d m) depthMap nextFiltered
             in bfs depthMap' nextFiltered

        allConsumers =
            M.delete processId $
                bfs (M.singleton processId 0) [(processId, 0)]

        mNameSet = nameFilterSet db (afcName core)
        nameMatches pid = maybe True (IS.member (fromIntegral pid)) mNameSet

        locationMatches activity = case afcLocation core of
            Nothing -> True
            Just pat -> locationAnswers geographies pat (activityLocation activity)

        productMatches prodName = case afcProduct core of
            Nothing -> True
            Just pat -> Normalize.caseInsensitiveInfixOf pat prodName

        classMatches activity = matchClassifications activity (afcClassifications core)

        stays = survivesExclusions geographies db PlaceAndWithin (afcExcluded core)

        limit = fromMaybe 1000 (afcLimit core)
        offset = fromMaybe 0 (afcOffset core)

        rawResults =
            [ ConsumerResult
                (processIdToText db pid)
                (activityName activity)
                (activityLocation activity)
                (rpName refProduct)
                (rpAmount refProduct)
                (rpUnit refProduct)
                depth
                (activityClassification activity)
            | (pid, depth) <- M.toAscList allConsumers
            , nameMatches pid
            , let activity = dbActivities db V.! fromIntegral pid
            , locationMatches activity
            , classMatches activity
            , stays (pid, activity)
            , let refProduct = summaryProduct (referenceProductOf (dbTechFlows db) (dbUnits db) activity)
            , productMatches (rpName refProduct)
            ]

        crCmp = case afcSort core of
            Just "name" -> \a b -> compare (crActivityName a) (crActivityName b)
            Just "location" -> \a b -> compare (crLocation a) (crLocation b)
            Just "amount" -> \a b -> compare (crProductAmount a) (crProductAmount b)
            Just "unit" -> \a b -> compare (crProductUnit a) (crProductUnit b)
            Just "product" -> \a b -> compare (crProductName a) (crProductName b)
            _ -> \a b -> compare (crDepth a) (crDepth b)
        allResults = L.sortBy (inOrder (afcOrder core) crCmp) rawResults

        total = length allResults
        page = take limit $ drop offset allResults
        hasMore = offset + limit < total

        -- Every (supplier, consumer) technosphere coefficient whose endpoints
        -- are both reachable from the queried supplier. Populated only when
        -- the caller asks for edges; keeps the default payload identical to
        -- the pre-edges wire shape.
        visitedSet = M.insert processId 0 allConsumers
        edges = case cnfEdges cnf of
            EntriesOnly -> []
            WithEdges ->
                [ SupplyChainEdge
                    { sceEdgeFrom = processIdToText db (fromIntegral row :: ProcessId)
                    , sceEdgeFromDb = dbName
                    , sceEdgeTo = processIdToText db (fromIntegral col :: ProcessId)
                    , sceEdgeToDb = dbName
                    , sceEdgeAmount = val
                    }
                | SparseTriple row col val <- U.toList (dbTechnosphereTriples db)
                , row /= col
                , M.member (fromIntegral row :: ProcessId) visitedSet
                , M.member (fromIntegral col :: ProcessId) visitedSet
                ]

    Right $ ConsumersResponse (SearchResults page total offset limit hasMore 0.0) edges

{- | Export matrix debug data (delegates to Matrix.Export). The row's own
reference is read up front rather than defaulted later: the summary states the
activity it exported, and a row the process id table cannot name is a broken
database, not an empty field.
-}
exportMatrixDebugData :: Database -> Text -> DebugMatricesOptions -> IO (Either ServiceError Value)
exportMatrixDebugData database processIdText opts = do
    case resolveScorable database processIdText >>= withRef of
        Left err -> return $ Left err
        Right (processId, targetActivity, ref) -> do
            -- The command line reads no configuration: the built-in chemical names.
            let flowFilter = flowQueryIn shippedChemSynonyms database <$> debugFlowFilter opts
            matrixDataE <- MatrixExport.extractMatrixDebugInfo database processId flowFilter
            case matrixDataE of
                Left err -> return $ Left $ MatrixError err
                Right matrixData -> do
                    let inventoryList = MatrixExport.mdInventoryVector matrixData
                        bioFlowUUIDs = MatrixExport.mdBioFlowUUIDs matrixData
                        inventory = M.fromList $ zip (V.toList bioFlowUUIDs) inventoryList

                    Progress.reportProgress Progress.Info $ "DEBUG: Starting CSV export to " ++ debugOutput opts
                    MatrixExport.exportMatrixDebugCSVs (debugOutput opts) matrixData
                    Progress.reportProgress Progress.Info "DEBUG: CSV export completed"

                    let summary =
                            M.fromList
                                [ ("activity_uuid" :: Text, UUID.toText (prActivity ref))
                                , ("activity_name" :: Text, activityName targetActivity)
                                , ("total_inventory_flows" :: Text, T.pack $ show $ M.size inventory)
                                , ("matrix_debug_exported" :: Text, "CSV_EXPORTED")
                                , ("supply_chain_file" :: Text, T.pack $ debugOutput opts ++ "_supply_chain.csv")
                                , ("biosphere_matrix_file" :: Text, T.pack $ debugOutput opts ++ "_biosphere_matrix.csv")
                                ]
                    return $ Right $ toJSON summary
  where
    withRef (pid, act) =
        maybe
            (Left (InvalidUUID ("No process reference for " <> processIdText)))
            (\ref -> Right (pid, act, ref))
            (processIdToRef database pid)

-- | Export matrices in universal matrix format (delegates to Matrix.Export)
exportUniversalMatrixFormat :: FilePath -> Database -> IO ()
exportUniversalMatrixFormat = MatrixExport.exportUniversalMatrixFormat
