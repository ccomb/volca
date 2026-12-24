{-# LANGUAGE OverloadedStrings #-}

{- | Generic SQL-group-by-style aggregation over exchanges, supply chain
entries, or biosphere flows. One small primitive that composes over
existing services.

No database-specific knowledge lives here: all filter/group-by keys are
generic and database-agnostic (flow names, units, classifications). Callers
supply database-specific semantics (e.g. "Heat + MJ means heat input") as
filter strings.
-}
module Service.Aggregate (
    AggregateParams (..),
    AggScope (..),
    AggregateFn (..),
    exchangeTypeScopeError,
    emptyAggregateParams,
    aggregate,
) where

import qualified Data.List as L
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU

import API.Types (
    ActivitySummary (..),
    Aggregation (..),
    AggregationGroup (..),
    ExchangeDetail (..),
    FunctionalUnit,
    InventoryExport (..),
    InventoryFlowDetail (..),
    SupplyChainEntry (..),
    SupplyChainResponse (..),
    WithheldProcesses (..),
    apiFlowName,
 )
import Database (Geographies)
import Database.Cutoffs (Cutoffs (..), GapIndex, chainRefusalOf, chainRefusalSentence, cutoffsOf, noCutoffs)
import Matrix (activityNormalizationFactor, linkConsumer)
import Service (
    ActivityFilterCore (..),
    Edges (..),
    ServiceError (..),
    SortOrder (..),
    SupplyChainFilter (..),
    convertToInventoryExport,
    demandFor,
    functionalUnitIn,
    getActivityExchangeDetails,
    getReferenceProductName,
    noExclusions,
    resolveScorable,
    supplyChainWithCutoffs,
    supplyFor,
    unswapped,
 )
import SharedSolver (DepSolverLookup, Reached (..), SharedSolver, computeInventoryMatrixWithDepsCached)
import qualified SharedSolver
import Types (
    Activity,
    BioFlowDB,
    BiosphereFlow (..),
    ClassificationFilter (..),
    CrossDBLink (..),
    Database (..),
    ExchangeKind (..),
    Permission (..),
    ProcessId,
    SparseTriple (..),
    UnitDB,
    activityClassification,
    activityLocation,
    activityName,
    activityUnit,
    classificationMatches,
    exchangeAmount,
    exchangeFlowId,
    exchangeIsInput,
    exchangeIsReference,
    exchangeKindOf,
    includedSentence,
    processIdToText,
    qualifyRef,
    supplierRefText,
    valuesUnder,
    withheldSentence,
 )
import UnitConversion (UnitConfig)

-- ---------------------------------------------------------------------------
-- Parameters
-- ---------------------------------------------------------------------------

data AggScope = ScopeDirect | ScopeSupplyChain | ScopeBiosphere | ScopeConsumption
    deriving (Eq, Show)

{- | Why a filter_exchange_type value cannot be combined with the given
scope – 'Nothing' when the combination is legal. Shared by the REST and
MCP surfaces so both reject identically instead of one silently
no-opping the filter.
-}
exchangeTypeScopeError :: AggScope -> Maybe ExchangeKind -> Maybe Text
exchangeTypeScopeError scope mKind = case mKind of
    Nothing -> Nothing
    Just _ -> case scope of
        ScopeDirect -> Nothing
        ScopeBiosphere -> Just "filter_exchange_type is redundant with scope=biosphere"
        ScopeSupplyChain -> Just "filter_exchange_type is not supported with scope=supply_chain (all entries are consumed products)"
        ScopeConsumption -> Just "filter_exchange_type is not supported with scope=consumption (every edge links a supplier to its consumer)"

data AggregateFn = AggSum | AggCount | AggShare
    deriving (Eq, Show)

data AggregateParams = AggregateParams
    { apScope :: AggScope
    , apIsInput :: Maybe Bool -- only for ScopeDirect
    , apMaxDepth :: Maybe Int -- only for ScopeSupplyChain
    , apFilterName :: Maybe Text -- case-insensitive substring
    , apFilterNameNot :: [Text] -- case-insensitive substrings (exclude-list)
    , apFilterUnit :: Maybe Text -- exact unit name
    , apFilterClassifications :: [ClassificationFilter]
    , apFilterTargetName :: Maybe Text -- ScopeDirect technosphere / ScopeConsumption (supplier)
    , apFilterConsumer :: Maybe Text -- only ScopeConsumption – case-insensitive substring
    , apFilterConsumerNot :: [Text] -- only ScopeConsumption – exclude-list
    , apFilterExchangeType :: Maybe ExchangeKind -- only ScopeDirect
    , apFilterIsReference :: Maybe Bool
    , apGroupBy :: Maybe Text
    , apAggregate :: AggregateFn
    , apWithheld :: S.Set Text
    {- ^ The databases whose licence keeps the amounts of their exchanges.
    Reached as a dependency, they leave one line each, or refuse the
    biosphere, which sums their exchanges into the root's.
    -}
    }
    deriving (Show)

emptyAggregateParams :: AggScope -> AggregateParams
emptyAggregateParams s =
    AggregateParams
        { apScope = s
        , apIsInput = Nothing
        , apMaxDepth = Nothing
        , apFilterName = Nothing
        , apFilterNameNot = []
        , apFilterUnit = Nothing
        , apFilterClassifications = []
        , apFilterTargetName = Nothing
        , apFilterConsumer = Nothing
        , apFilterConsumerNot = []
        , apFilterExchangeType = Nothing
        , apFilterIsReference = Nothing
        , apGroupBy = Nothing
        , apAggregate = AggSum
        , apWithheld = S.empty
        }

-- ---------------------------------------------------------------------------
-- Intermediate row, populated from each scope
-- ---------------------------------------------------------------------------

data AggRow = AggRow
    { rowName :: !Text
    , rowFlowId :: !Text -- UUID text or activity processId
    , rowUnit :: !Text
    , rowQuantity :: !Double
    , rowIsInput :: !(Maybe Bool)
    , rowIsReference :: !(Maybe Bool)
    , rowTargetName :: !(Maybe Text) -- direct technosphere / consumption (supplier)
    , rowConsumerName :: !(Maybe Text) -- only consumption
    , rowLocation :: !(Maybe Text) -- supply_chain / consumption, or the place a biosphere line is read at when it has one of its own (the one it states, its process's included, else the one its flow's name ends in)
    , rowExchangeType :: !(Maybe ExchangeKind) -- only direct / biosphere
    , rowClassifications :: !(M.Map Text Text)
    }

-- ---------------------------------------------------------------------------
-- Public entry point
-- ---------------------------------------------------------------------------

aggregate ::
    UnitConfig ->
    Geographies ->
    BioFlowDB -> -- merged (root + deps) for biosphere scope
    UnitDB -> -- merged (root + deps) for biosphere scope
    Database ->
    Text -> -- root DB name (for tagging supply-chain entries)
    SharedSolver ->
    DepSolverLookup -> -- cross-DB lookup for ScopeBiosphere
    (Text -> Database -> IO GapIndex) -> -- the supplier-gap index of a database, as the manager keeps it
    Text -> -- processId text
    AggregateParams ->
    IO (Either ServiceError Aggregation)
aggregate unitConfig geographies flowDB unitDB db dbName solver depLookup indexFor pidText params =
    case resolveScorable db pidText of
        Left err -> return (Left err)
        Right (processId, activity) ->
            let functionalUnit = functionalUnitIn db activity
             in case apScope params of
                    ScopeDirect ->
                        -- Nothing is solved: the exchanges are read as the dataset writes them, put per unit.
                        return $ Right $ reduce params functionalUnit noCutoffs (rowsFromDirect db processId)
                    ScopeSupplyChain -> case demandFor db processId of
                        Left err -> return (Left err)
                        Right demandVec -> do
                            eSupply <- supplyFor db solver demandVec
                            case eSupply of
                                Left err -> return (Left err)
                                Right supplyVec -> do
                                    let af = emptyFilter (apMaxDepth params)
                                    eResp <-
                                        supplyChainWithCutoffs
                                            unitConfig
                                            geographies
                                            depLookup
                                            indexFor
                                            db
                                            dbName
                                            processId
                                            (unswapped db supplyVec)
                                            af
                                    return $ do
                                        (resp, cutoffs) <- eResp
                                        summedOver activity cutoffs (reduce params functionalUnit cutoffs (rowsFromSupplyChain resp)){aggWithheldDatabases = scrWithheldDatabases resp}
                    ScopeBiosphere -> do
                        solE <- computeInventoryMatrixWithDepsCached unitConfig depLookup db dbName solver processId
                        case solE of
                            Left err -> return (Left (MatrixError err))
                            Right sol
                                | dep : _ <- withheldOf (SharedSolver.csScalings sol) -> return (Left (Withheld (includedSentence dbName dep)))
                                | otherwise -> do
                                    cutoffs <- cutoffsOf indexFor S.empty (NE.toList (SharedSolver.csScalings sol))
                                    let export = convertToInventoryExport db flowDB unitDB processId activity cutoffs (SharedSolver.inventoryByRow flowDB sol)
                                    return $ summedOver activity cutoffs (reduce params functionalUnit cutoffs (rowsFromBiosphere export))
                    ScopeConsumption -> do
                        -- ponytail: reuses the biosphere solve, whose inventory half is
                        -- discarded here; a scaling-only cross-DB walk is the upgrade
                        -- path if profiling ever complains.
                        solE <- computeInventoryMatrixWithDepsCached unitConfig depLookup db dbName solver processId
                        case solE of
                            Left err -> return (Left (MatrixError err))
                            Right sol -> do
                                let (root :| deps) = SharedSolver.csScalings sol
                                    (hidden, shown) = L.partition (withholds . reachedName) deps
                                cutoffs <- cutoffsOf indexFor (S.fromList (map reachedName hidden)) (root : deps)
                                return $
                                    summedOver
                                        activity
                                        cutoffs
                                        (reduce params functionalUnit cutoffs (rowsFromConsumption (root :| shown)))
                                            { aggWithheldDatabases = consumptionLines hidden
                                            }
  where
    -- Every scope but the direct one sums the chain: refused when it reaches inputs no loaded database supplies, or a process the allocation gate refused.
    summedOver :: Activity -> Cutoffs -> Aggregation -> Either ServiceError Aggregation
    summedOver activity cutoffs answer = maybe (Right answer) (Left . ChainRefused . chainRefusalSentence (activityName activity)) (chainRefusalOf cutoffs)

    withholds :: Text -> Bool
    withholds name = name /= dbName && name `S.member` apWithheld params

    withheldOf :: NonEmpty Reached -> [Text]
    withheldOf scalings = filter withholds (map reachedName (NE.toList scalings))

    -- A process counts when the chain reaches it, its scaling not zero.
    consumptionLines :: [Reached] -> [WithheldProcesses]
    consumptionLines hidden =
        [ WithheldProcesses{wprDatabase = name, wprProcesses = n, wprReason = withheldSentence name ReadInventory}
        | (name, n) <- M.toList (M.fromListWith (+) [(name, VU.length (VU.filter (/= 0) s)) | Reached name _ s <- hidden])
        ]

    emptyFilter maxD =
        SupplyChainFilter
            { scfCore =
                ActivityFilterCore
                    { afcName = Nothing
                    , afcLocation = Nothing
                    , afcProduct = Nothing
                    , afcClassifications = []
                    , afcExcluded = noExclusions
                    , afcLimit = Just maxBound
                    , afcOffset = Nothing
                    , afcSort = Nothing
                    , afcOrder = Forward
                    }
            , scfMaxDepth = maxD
            , scfMinQuantity = Nothing
            , scfEdges = EntriesOnly
            , scfWithheld = apWithheld params
            }

-- ---------------------------------------------------------------------------
-- Scope → AggRow conversions
-- ---------------------------------------------------------------------------

{- | The exchanges of a process for one unit of its product, divided as its
matrix column is: by what it makes net of what it consumes of its own product,
so a process feeding itself reads here as it does in every other scope. Only the
size divides; a treatment's reference row stays negative.
-}
rowsFromDirect :: Database -> ProcessId -> [AggRow]
rowsFromDirect db processId =
    map mkRow (getActivityExchangeDetails db (dbActivities db V.! fromIntegral processId) (const True))
  where
    divisor :: Double
    divisor = abs (activityNormalizationFactor db processId)
    mkRow (ExchangeDetail ex flow _flowUnit _unit exUnitName target) =
        AggRow
            { rowName = apiFlowName flow
            , rowFlowId = UUID.toText (exchangeFlowId ex)
            , rowUnit = exUnitName
            , rowQuantity = exchangeAmount ex / divisor
            , rowIsInput = Just (exchangeIsInput ex)
            , rowIsReference = Just (exchangeIsReference ex)
            , rowTargetName = fmap prsActivityName target
            , rowConsumerName = Nothing
            , rowLocation = fmap prsLocation target
            , rowExchangeType = Just (exchangeKindOf ex)
            , rowClassifications = M.empty
            }

rowsFromSupplyChain :: SupplyChainResponse -> [AggRow]
rowsFromSupplyChain response =
    map mkRow (scrSupplyChain response)
  where
    mkRow e =
        AggRow
            { rowName = sceActivityName e
            , rowFlowId = sceProcessId e
            , rowUnit = sceUnit e
            , rowQuantity = sceQuantityPerUnit e
            , rowIsInput = Nothing
            , rowIsReference = Nothing
            , rowTargetName = Nothing
            , rowConsumerName = Nothing
            , rowLocation = Just (sceLocation e)
            , rowExchangeType = Nothing
            , rowClassifications = sceClassifications e
            }

rowsFromBiosphere :: InventoryExport -> [AggRow]
rowsFromBiosphere export =
    map mkRow (ieFlows export)
  where
    mkRow (InventoryFlowDetail flow qty uName isEmission _cat place) =
        AggRow
            { rowName = bfName flow
            , rowFlowId = UUID.toText (bfId flow)
            , rowUnit = uName
            , rowQuantity = qty
            , rowIsInput = Just (not isEmission)
            , rowIsReference = Nothing
            , rowTargetName = Nothing
            , rowConsumerName = Nothing
            , rowLocation = place
            , rowExchangeType = Just KindBiosphere
            , rowClassifications = M.empty
            }

{- | One row per scaled technosphere edge across the whole chain: for each
coefficient A[supplier, consumer] whose consumer has a non-zero scaling
s_consumer, the quantity is @coefficient × s_consumer@ – the total amount of
the supplier's product consumed by that consumer for one unit of the root's
product. Summing filtered edges never double-counts a
transformation chain the way summing cumulative supply-chain productions
does, because each consumption event is one row.

Signs pass through untouched: inputs are stored positive, byproduct
outputs negative, and a treatment-convention column flips both its
coefficient and its scaling, so their product stays sign-correct. The
dependencies' scalings are already per unit of the root's product, so their
rows are counted the same way as the root's.
Filtering on positive values here would silently drop real inputs of
treatment activities.

Cross-DB bridge edges (consumer in one DB, supplier in a dependency) are
not matrix triples; they are folded in from 'dbCrossDBLinks' with the
same demand formula as 'Matrix.accumulateDepDemandsWith'. Their
supplier-side fields that live in the dependency database (target name,
classifications) are left empty rather than resolved – a classification
or target-name filter therefore never matches a bridge edge.
-}
rowsFromConsumption :: NonEmpty Reached -> [AggRow]
rowsFromConsumption (Reached rootDbName rootDb rootScaling :| deps) =
    dbRows False rootDbName rootDb rootScaling
        <> concatMap (\(Reached depName depDb depScaling) -> dbRows True depName depDb depScaling) deps
  where
    dbRows qualifyPids dbN db' s =
        internalEdges qualifyPids dbN db' s <> bridgeEdges db' s

    -- Matrix indices double as ProcessIds, same convention as
    -- 'Service.collectSupplyChainEntries'.
    internalEdges qualifyPids dbN db' s =
        VU.foldr step [] (dbTechnosphereTriples db')
      where
        step (SparseTriple supplierIdx consumerIdx v) acc =
            let sj = s VU.! fromIntegral consumerIdx
             in if sj == 0 then acc else mkEdge supplierIdx consumerIdx v sj : acc
        mkEdge supplierIdx consumerIdx v sj =
            let supplier = dbActivities db' V.! fromIntegral supplierIdx
                consumer = dbActivities db' V.! fromIntegral consumerIdx
                pidText = processIdToText db' (fromIntegral supplierIdx)
             in AggRow
                    { rowName = fromMaybe (activityName supplier) (getReferenceProductName (dbTechFlows db') supplier)
                    , rowFlowId = if qualifyPids then qualifyRef dbN pidText else pidText
                    , rowUnit = activityUnit supplier
                    , rowQuantity = v * sj
                    , rowIsInput = Nothing
                    , rowIsReference = Nothing
                    , rowTargetName = Just (activityName supplier)
                    , rowConsumerName = Just (activityName consumer)
                    , rowLocation = Just (activityLocation supplier)
                    , rowExchangeType = Nothing
                    , rowClassifications = activityClassification supplier
                    }

    bridgeEdges db' s =
        mapMaybe bridgeRow (dbCrossDBLinks db')
      where
        bridgeRow link = do
            (consumerPid, normFactor) <- linkConsumer db' link
            let consumerIdx = fromIntegral (dbActivityIndex db' V.! fromIntegral consumerPid)
                sj = s VU.! consumerIdx
                consumer = dbActivities db' V.! fromIntegral consumerPid
            if sj == 0
                then Nothing
                else
                    Just
                        AggRow
                            { rowName = cdlFlowName link
                            , rowFlowId = supplierRefText link
                            , rowUnit = cdlExchangeUnit link
                            , rowQuantity = cdlCoefficient link * sj / normFactor
                            , rowIsInput = Nothing
                            , rowIsReference = Nothing
                            , rowTargetName = Nothing
                            , rowConsumerName = Just (activityName consumer)
                            , rowLocation = Just (cdlLocation link)
                            , rowExchangeType = Nothing
                            , rowClassifications = M.empty
                            }

-- ---------------------------------------------------------------------------
-- Filter / group / reduce pipeline
-- ---------------------------------------------------------------------------

filterRow :: AggregateParams -> AggRow -> Bool
filterRow p r =
    checkMaybe apIsInput rowIsInput
        && checkMaybe apFilterIsReference rowIsReference
        && nameOk
        && nameNotOk
        && unitOk
        && targetOk
        && consumerOk
        && consumerNotOk
        && exchangeTypeOk
        && classOk
  where
    checkMaybe getter rowGet = case getter p of
        Nothing -> True
        Just want -> case rowGet r of
            Nothing -> True -- row lacks the attribute → don't exclude
            Just actual -> actual == want
    ci = T.toLower
    contains needle hay = ci needle `T.isInfixOf` ci hay
    nameOk = case apFilterName p of
        Nothing -> True
        Just q -> contains q (rowName r)
    nameNotOk = not $ any (`contains` rowName r) (apFilterNameNot p)
    -- A unit is matched whole, not as a substring: "kg" must not take "kgm".
    -- Case and surrounding space are ignored, because the caller writes the
    -- unit the way their database spells it ("MJ") while a row carries the
    -- reference spelling ("mj"), and an exact compare would answer zero rows
    -- rather than say the two are the same unit.
    unitOk = case apFilterUnit p of
        Nothing -> True
        Just u -> ci (T.strip u) == ci (T.strip (rowUnit r))
    targetOk = case apFilterTargetName p of
        Nothing -> True
        Just q -> case rowTargetName r of
            Just t -> contains q t
            Nothing -> False
    consumerOk = case apFilterConsumer p of
        Nothing -> True
        Just q -> case rowConsumerName r of
            Just c -> contains q c
            Nothing -> False
    consumerNotOk = case rowConsumerName r of
        Nothing -> True -- row lacks the attribute → the exclude-list can't hit it
        Just c -> not (any (`contains` c) (apFilterConsumerNot p))
    exchangeTypeOk = case apFilterExchangeType p of
        Nothing -> True
        Just want -> case rowExchangeType r of
            Just actual -> actual == want
            Nothing -> True -- row lacks the attribute → don't exclude
    classOk = all (`classificationMatches` rowClassifications r) (apFilterClassifications p)

-- | Extract the group key for one row.
groupKey :: Text -> AggRow -> Text
groupKey key r = case key of
    "name" -> rowName r
    "flow_id" -> rowFlowId r
    "name_prefix" -> prefixOf (rowName r)
    "unit" -> rowUnit r
    "location" -> fromMaybe "" (rowLocation r)
    "target_name" -> fromMaybe "" (rowTargetName r)
    "consumer_name" -> fromMaybe "" (rowConsumerName r)
    other
        | Just sys <- T.stripPrefix "classification." other ->
            T.intercalate "; " (valuesUnder sys (rowClassifications r))
        | otherwise -> ""
  where
    prefixOf n = case T.findIndex (\c -> c == ',' || c == '{' || c == '(') n of
        Just i -> T.strip (T.take i n)
        Nothing -> n

-- | Combine rows into an Aggregation.
reduce :: AggregateParams -> FunctionalUnit -> Cutoffs -> [AggRow] -> Aggregation
reduce p functionalUnit cutoffs rowsAll =
    let matched = filter (filterRow p) rowsAll
        total = sum (map rowQuantity matched)
        fnCount = length matched
        unit = homogeneousUnit matched
        groups = case apGroupBy p of
            Nothing -> []
            Just key ->
                let pairs = [(groupKey key r, r) | r <- matched]
                    grouped = groupByKey pairs
                 in map (mkGroup total) grouped
     in Aggregation
            { aggScope = scopeText (apScope p)
            , aggFunctionalUnit = functionalUnit
            , aggFilteredTotalPerUnit = total
            , aggFilteredUnit = unit
            , aggFilteredCount = fnCount
            , aggGroups = sortGroups groups
            , aggWithheldDatabases = []
            , aggCutoffInputs = cutoffShown cutoffs
            , aggWithheldCutoffs = cutoffWithheld cutoffs
            }
  where
    mkGroup total (key, rs) =
        let gqty = sum (map rowQuantity rs)
            gunit = homogeneousUnit rs
         in AggregationGroup
                { aggKey = key
                , aggQuantityPerUnit = gqty
                , aggUnit = gunit
                , aggShare = case apAggregate p of
                    AggShare -> if total == 0 then Just 0 else Just (gqty / total)
                    _ -> Nothing
                , aggCount = length rs
                }
    sortGroups = L.sortBy (\a b -> compare (abs (aggQuantityPerUnit b)) (abs (aggQuantityPerUnit a)))

scopeText :: AggScope -> Text
scopeText ScopeDirect = "direct"
scopeText ScopeSupplyChain = "supply_chain"
scopeText ScopeBiosphere = "biosphere"
scopeText ScopeConsumption = "consumption"

homogeneousUnit :: [AggRow] -> Maybe Text
homogeneousUnit [] = Nothing
homogeneousUnit (r : rs) =
    if all (\x -> rowUnit x == rowUnit r) rs
        then Just (rowUnit r)
        else Nothing

-- | Group rows by the first element of the pair, preserving insertion order.
groupByKey :: [(Text, AggRow)] -> [(Text, [AggRow])]
groupByKey pairs =
    let m = L.foldl' step M.empty pairs
     in M.toList m
  where
    step acc (k, v) = M.insertWith (++) k [v] acc
