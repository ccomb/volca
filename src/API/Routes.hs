{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeOperators #-}

module API.Routes where

import API.Auth (sessionCookie)
import API.Csv (CSV)
import API.DatabaseHandlers (explainCFToAPI, explainedFlowAPI, simpleAction)
import qualified API.DatabaseHandlers as DBHandlers
import qualified API.MethodEditHandlers as MethodEdit
import qualified API.OpenApi
import API.RecipeTrial (trialToAPI)
import API.Types (ActivateResponse (..), ActivitiesEditRequest, ActivitiesEditResponse, ActivityComparison, ActivityContribution (..), ActivityInfo (..), ActivityInput (..), ActivitySummary (..), ActivityWriteRequest (..), ActivityWriteResponse (..), Aggregation (..), AvailableMethodCollection, BatchImpactsEntry (..), BatchImpactsRequest (..), BatchImpactsResponse (..), BinaryContent (..), CatalogueEntry, CatalogueFingerprint (..), CataloguePage, CategoryEditRequest, ChainConsumers, ChangesApplied, ChangesPresence, ChangesQuery (..), CharacterizationEntry (..), CharacterizationResult (..), ClassificationEntryInfo (..), ClassificationPresetInfo (..), ClassificationSystem (..), CollectionCoverage (..), CollectionFactors (..), CollectionReachAPI (..), ComputedQualityReportAPI (..), ConsumersResponse (..), ContributingActivitiesResult (..), ContributingFlowsResult (..), CountedIn (..), CoverageReportAPI (..), CreateRequest (..), CutoffWasteFlow (..), DatabaseComparison, DatabaseExportHeaders, DatabaseExportRequest (..), DatabaseHistoryEntry, DatabaseListResponse, DeleteSelectionRequest (..), DeleteSelectionResponse (..), DeriveRequest (..), ExchangeContribution (..), ExchangeDetail (..), ExchangeEditRequest (..), ExchangeEditResponse (..), ExplainCFResult (..), ExportHeaders, ExportRequest (..), FactorEditRequest, FactorReading, FlowCFEntry (..), FlowCFMapping (..), FlowCompartment (..), FlowContributionEntry (..), FlowDetail (..), FlowFactorsResult (..), FlowListInfo (..), FlowSearchResult (..), FlowSummary (..), FlowsEditRequest, FlowsEditResponse, FormulaCheckRequest, FormulaCheckResponse, FormulaLanguage, FreeParameter (..), FunctionalUnit, GapReportAPI (..), GeographyAPI, GraphExport (..), GroupCandidate (..), GroupCandidates (..), GroupCandidatesRequest (..), GroupClassification (..), GroupContributions (..), GroupFilterSpec (..), GroupFlowSpec (..), GroupMembersRequest (..), GroupPart (..), GroupSet (..), GroupSpec (..), GroupSubstancePart (..), GroupSubstances (..), GroupsRequest (..), HostingInfo (..), InventoryExport (..), LCIABatchResult (..), LCIAResult (..), LoadDatabaseResponse (..), MappingStatus (..), MethodCollectionComparison (..), MethodCollectionListResponse (..), MethodCollectionProfile (..), MethodCollectionStatusAPI (..), MethodDetail (..), MethodEditResponse, MethodFactorAPI (..), MethodFlowAPI, MethodHistoryEntry, MethodSummary (..), ModelBinding (..), ModelEmission (..), ModelInput (..), ModelLine (..), ModelProcess (..), ModelReference (..), ModelScoringSet (..), ModelSupplier (..), NamedCategory (..), NewFlowFactors (..), NewFlowsFactors (..), NewFlowsRequest (..), NoFactorHere (..), NotConverted (..), PairRefusal, ParameterAPI, ParameterName (..), ParameterValue, ParametersEditRequest, ParametersEditResponse, PerturbedEntry (..), ProcessDivisionAPI (..), QualityReportAPI (..), Quantity (..), RecipeLinesAPI, RecipesAPI, RecipesFromAPI, RecipesFromRequest, RecipesSheetAPI, RecipesSheetRequest, RecipesTrialAPI, RecipesTryRequest (..), RecipesWriteRequest, ReducedMethod (..), ReducedModel (..), ReducedModelRequest (..), RefDataListResponse (..), RefDataRowsResponse (..), RefusedEntry (..), RelinkRequest (..), RelinkResponse (..), RootDb (..), ScenarioAPI, ScenarioSaveRequest, ScoreBasis, ScorePairs, ScoreUnits, ScoreUnitsRequest (..), ScoringEditRequest, ScoringIndicator (..), ScoringSetAPI, SearchCountsAPI (..), SearchResults (..), SensitivityRequest (..), SensitivityResponse (..), SoftwareInfo (..), StreamedContent, SubstanceCell (..), SubstanceContributionEntry (..), SubstanceNamed (..), SubstancePart (..), SubstitutionRequest (..), SupplyChainResponse (..), SupplyMissingRequest, SynonymGroupsResponse (..), SystemModelAPI (..), TreeExport (..), UnmappedFlowAPI (..), UnsolvableEntry (..), UploadChunk (..), UploadResponse (..), VariantsComparison, VariantsRequest (..), WithheldScores (..), WithheldShare (..), apiFlowOfKind, formulaLanguage, parseProducerFilter, parseSubRef, toNewFlow)
import qualified API.Types.MonteCarlo as MC
import qualified API.Types.ScoreDifference as SD
import App.Env (AppEnv (..), AppM, counted, countedEach, httpOrigin, runApp, withScoringSlot)
import qualified Builtin
import Config (DatabaseConfig (..))
import qualified Config
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (readTVarIO)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, mfilter, unless, void, when, zipWithM, (>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Aeson
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isAscii, isControl)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (lefts, partitionEithers)
import Data.Foldable (asum, fold, toList, traverse_)
import Data.Indexing (groupInOrder)
import Data.Int (Int32)
import qualified Data.JournalFile as JournalFile (Source)
import Data.List (find, intercalate, nub, partition, sortOn, transpose, zipWith4, (!?))
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.OpenApi (OpenApi, ToSchema)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (diffUTCTime, getCurrentTime)
import qualified Data.UUID as UUID
import qualified Data.Validation as V
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Database
import qualified Database.Author as Author
import qualified Database.ComputedQuality as CQ
import Database.Cutoffs (ChainRefusal (..), CheckedSolution, Cutoffs (..), GapIndex, chainRefusalSentence, checkedCutoffs, checkedSolution, refusalCount, reshaped)
import Database.Edit (authorContext, editExchanges)
import Database.Journal (statedFrom)
import Database.Manager (DatabaseManager (..), DatabaseSetupInfo (..), LoadedDatabase (..), getDatabase, getMergedUnitConfig)
import qualified Database.Manager as DM
import Database.Quality (QualityOffender (..))
import Database.RecipeFile (FileName (..))
import Database.RecipeWrite (RecipesAsked (..))
import Database.Requirements (ReleaseSubstitution)
import Database.SystemModel (Traced (..), tracedRule)
import Draw (Iteration (..), LineKey (..), Seed (..))
import EcoSpold.Common (acrossCapabilities)
import qualified Expr
import GHC.Conc (numCapabilities)
import GHC.Generics
import qualified GHC.Stats
import qualified Groups
import qualified Impact
import Impact.Ranking (Ranked (..), RowCut (..), listsNoRow, rankRows, rowCut)
import Impact.Score (ScoreRef (..), Source (..))
import qualified Impact.Score as Score
import Impact.Substances (PartRow (..), Spelling (..), SubstanceContribution (..), SubstanceGrid (..), bySubstance, substanceCompartments, substanceFlowIds, substanceGrid, substancesNamed)
import Matrix (Inventory)
import qualified Matrix
import MemoryUse (MemoryUse (..), closeToLimit)
import qualified Method.Explain as Explain
import Method.Mapping (BuildProvenance (..), CF (..), FlowContribution (..), LongTermMode (..), MappingStats (..), MethodTables (..), Participant (..), Resolution (..), TableEntry (..), characterizedFlowIds, computeLCIAScoreSetFromTables, computeMappingStats, longTermModeFromExclude, lookupEntryForFlow, provenanceStrategyText, strategyToText)
import qualified Method.Mapping
import Method.Scoring (ScoringRow (..), readingNotice, rowsOf)
import Method.SimaProScoring (LegacyEntry, LegacyReading (..), legacyReading, legacyReadings, legacySet, legacySetNames)
import Method.Types (Method (..), MethodCF (..), MethodCollection (..), ScoringEvaluation (..), ScoringSet (..), computeFormulaScores)
import qualified Method.Types as MT
import MonteCarlo (Base, Coverage (..), IterationOutcome (..), Run (..), RunOutcome (..), Validity (..), baseDatabase, baseOf, coverageOf, largestExactInteger, runIterations, summaryOf)
import qualified MonteCarlo
import Numeric (showFFloat)
import Parametric (Input (..), Moving (..), describeParameterRefusal)
import Progress (ProgressLevel (Info, Warning), getLogLines, reportProgress)
import RecipeTrial (TrialAsked (..), TrialRefusal (..), tryModel)
import qualified ReducedModel as RM
import qualified Search.Normalize as Normalize
import Servant
import Servant.OpenApi (toOpenApi)
import qualified Service
import qualified Service.Aggregate as Agg
import Service.Catalogue (PageWindow (..), catalogueDefaultLimit, catalogueEntries, catalogueFingerprint, cataloguePage)
import qualified Service.Compare as Compare
import qualified Service.CompareMethods as CompareMethods
import Service.CompareVariants (answeredFor, compareVariants, variantsRefusal)
import Service.RecipeLines (recipeLinesOf)
import qualified Service.ScoreDifference as Diff
import SharedSolver (Reached (..), SharedSolver)
import qualified SharedSolver
import SubstanceRegistry (casText, validCas)
import Tree (buildLoopAwareTree)
import Types
import UnitConversion (UnitConfig)
import Usage (BootId, ProcessKey (..), UsageKind (..), UsageLog, UsagePage, forgetUsage, readUsage)
import qualified Version

-- | API type definition - RESTful design with focused endpoints
type LCAAPI =
    "api"
        :> "v1"
        :> ( "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> Get '[JSON] ActivityInfo
                -- Where a process of a child comes from: its row of the delivery sheet, or null
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "division" :> Get '[JSON] (Maybe ProcessDivisionAPI)
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "flows" :> Get '[JSON] [FlowSummary]
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "inputs" :> Get '[JSON] [ExchangeDetail]
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "outputs" :> Get '[JSON] [ExchangeDetail]
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "reference-product" :> Get '[JSON] FlowDetail
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "tree" :> Get '[JSON] TreeExport
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "inventory" :> QueryParam "flow" Text :> QueryParam "limit" Int :> Get '[JSON] InventoryExport
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "graph" :> QueryParam "cutoff" Double :> Get '[JSON] GraphExport
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "supply-chain" :> QueryParam "name" Text :> QueryParam "limit" Int :> QueryParam "min-quantity" Double :> QueryParam "offset" Int :> QueryParam "max-depth" Int :> QueryParam "location" Text :> QueryParam "product" Text :> QueryParam "preset" Text :> QueryParams "classification" Text :> QueryParams "classification-value" Text :> QueryParams "classification-mode" Text :> QueryParam "sort" Text :> QueryParam "order" Text :> QueryParam "include-edges" Bool :> Get '[JSON] SupplyChainResponse
                :<|> "db"
                    :> Capture "dbName" Text
                    :> "activity"
                    :> Capture "processId" Text
                    :> "aggregate"
                    :> QueryParam "scope" Text
                    :> QueryParam "is_input" Bool
                    :> QueryParam "max_depth" Int
                    :> QueryParam "filter_name" Text
                    :> QueryParam "filter_name_not" Text
                    :> QueryParam "filter_unit" Text
                    :> QueryParam "preset" Text
                    :> QueryParams "filter_classification" Text
                    :> QueryParam "filter_target_name" Text
                    :> QueryParam "filter_consumer" Text
                    :> QueryParam "filter_consumer_not" Text
                    :> QueryParam "filter_exchange_type" Text
                    :> QueryParam "filter_is_reference" Bool
                    :> QueryParam "group_by" Text
                    :> QueryParam "aggregate" Text
                    :> Get '[JSON] Aggregation
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "impacts" :> Capture "collection" DM.CollectionName :> QueryParam "exclude-long-term" Bool :> QueryParam "exchange-contributions" Bool :> QueryParam "top-flows" Int :> Get '[JSON] LCIABatchResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "impacts" :> Capture "collection" DM.CollectionName :> QueryParam "exclude-long-term" Bool :> QueryParam "exchange-contributions" Bool :> QueryParam "top-flows" Int :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] LCIABatchResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "impacts" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "top-flows" Int :> Get '[JSON] LCIAResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "impacts" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] LCIAResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "sensitivity" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> ReqBody '[JSON] SensitivityRequest :> Post '[JSON] SensitivityResponse
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "groups" :> Capture "collection" DM.CollectionName :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] GroupsRequest :> Post '[JSON] GroupContributions
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "group-members" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] GroupMembersRequest :> Post '[JSON] ContributingActivitiesResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "group-flows" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] GroupMembersRequest :> Post '[JSON] ContributingFlowsResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "group-substances" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] GroupsRequest :> Post '[JSON] GroupSubstances
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "group-candidates" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] GroupCandidatesRequest :> Post '[JSON] GroupCandidates
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "reduced-model" :> Capture "collection" DM.CollectionName :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] ReducedModelRequest :> Post '[JSON] ReducedModel
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "inventory" :> QueryParam "flow" Text :> QueryParam "limit" Int :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] InventoryExport
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "supply-chain" :> QueryParam "name" Text :> QueryParam "limit" Int :> QueryParam "min-quantity" Double :> QueryParam "offset" Int :> QueryParam "max-depth" Int :> QueryParam "location" Text :> QueryParam "product" Text :> QueryParam "preset" Text :> QueryParams "classification" Text :> QueryParams "classification-value" Text :> QueryParams "classification-mode" Text :> QueryParam "sort" Text :> QueryParam "order" Text :> QueryParam "include-edges" Bool :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] SupplyChainResponse
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "consumers" :> QueryParam "name" Text :> QueryParam "location" Text :> QueryParam "product" Text :> QueryParam "preset" Text :> QueryParams "classification" Text :> QueryParams "classification-value" Text :> QueryParams "classification-mode" Text :> QueryParam "limit" Int :> QueryParam "offset" Int :> QueryParam "max-depth" Int :> QueryParam "sort" Text :> QueryParam "order" Text :> QueryParam "include-edges" Bool :> Get '[JSON] ConsumersResponse
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "path-to" :> QueryParam "target" Text :> QueryParam "target-id" Text :> Get '[JSON] Value
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "supply-chain" :> "consumers" :> QueryParam "of" Text :> QueryParam "min-quantity" Double :> Get '[JSON] ChainConsumers
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "supply-chain" :> "consumers" :> QueryParam "of" Text :> QueryParam "min-quantity" Double :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] ChainConsumers
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "path-to" :> QueryParam "target" Text :> QueryParam "target-id" Text :> ReqBody '[JSON] SubstitutionRequest :> Post '[JSON] Value
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "compare" :> QueryParam "other_process_id" Text :> QueryParam "other_database" Text :> Get '[JSON] ActivityComparison
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "score-difference" :> QueryParam "other_process_id" Text :> QueryParam "other_database" Text :> QueryParam "collection" Text :> QueryParam "method" Text :> QueryParam "limit" Int :> QueryParam "exclude-long-term" Bool :> QueryParam "open_database" Text :> QueryParam "open_process_id" Text :> QueryParam "other_open_database" Text :> QueryParam "other_open_process_id" Text :> Get '[JSON] SD.ScoreDifference
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "changes-present" :> ReqBody '[JSON] ChangesQuery :> Post '[JSON] ChangesPresence
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "apply-changes" :> ReqBody '[JSON] ChangesQuery :> Post '[JSON] ChangesApplied
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "contributing-flows" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "by_substance" Bool :> QueryParam "limit" Int :> QueryParam "cover_percent" Double :> QueryParam "exclude-long-term" Bool :> Get '[JSON] ContributingFlowsResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "contributing-activities" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "limit" Int :> QueryParam "cover_percent" Double :> QueryParam "exclude-long-term" Bool :> Get '[JSON] ContributingActivitiesResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "contributing-flows" :> Capture "collection" DM.CollectionName :> "score" :> Capture "scoringSet" Text :> Capture "score" Text :> QueryParam "limit" Int :> QueryParam "exclude-long-term" Bool :> Get '[JSON] ContributingFlowsResult
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "contributing-activities" :> Capture "collection" DM.CollectionName :> "score" :> Capture "scoringSet" Text :> Capture "score" Text :> QueryParam "limit" Int :> QueryParam "exclude-long-term" Bool :> Get '[JSON] ContributingActivitiesResult
                :<|> "db" :> Capture "dbName" Text :> "flow" :> Capture "flowId" Text :> Get '[JSON] FlowDetail
                :<|> "db" :> Capture "dbName" Text :> "flow" :> Capture "flowId" Text :> "activities" :> QueryParam "role" Text :> Get '[JSON] [ActivitySummary]
                :<|> "db" :> Capture "dbName" Text :> "flow" :> Capture "flowId" Text :> "factors" :> QueryParam "collection" Text :> Get '[JSON] FlowFactorsResult
                :<|> "db" :> Capture "dbName" Text :> "new-flows" :> "factors" :> ReqBody '[JSON] NewFlowsRequest :> Post '[JSON] NewFlowsFactors
                :<|> "methods" :> Get '[JSON] [MethodSummary]
                :<|> "method" :> Capture "methodId" Text :> QueryParam "collection" Text :> Get '[JSON] MethodDetail
                :<|> "method" :> Capture "methodId" Text :> "factors" :> QueryParam "collection" Text :> Get '[JSON] [MethodFactorAPI]
                :<|> "db" :> Capture "dbName" Text :> "method" :> Capture "methodId" Text :> "mapping" :> QueryParam "collection" Text :> Get '[JSON] MappingStatus
                :<|> "db" :> Capture "dbName" Text :> "method" :> Capture "methodId" Text :> "flow-mapping" :> QueryParam "collection" Text :> Get '[JSON] FlowCFMapping
                :<|> "db" :> Capture "dbName" Text :> "method-collection" :> Capture "collection" DM.CollectionName :> "coverage" :> Get '[JSON] CollectionCoverage
                :<|> "db" :> Capture "dbName" Text :> "method" :> Capture "methodId" Text :> "characterization" :> QueryParam "flow" Text :> QueryParam "limit" Int :> QueryParam "collection" Text :> Get '[JSON] CharacterizationResult
                :<|> "db" :> Capture "dbName" Text :> "method" :> Capture "methodId" Text :> "explain-cf" :> Capture "flowId" Text :> QueryParam "collection" Text :> Get '[JSON] ExplainCFResult
                :<|> "db" :> Capture "dbName" Text :> "flows" :> QueryParam "q" Text :> QueryParam "lang" Text :> QueryParam "kind" Text :> QueryParam "limit" Int :> QueryParam "offset" Int :> QueryParam "sort" Text :> QueryParam "order" Text :> Get '[JSON] (SearchResults FlowSearchResult)
                :<|> "db" :> Capture "dbName" Text :> "search-counts" :> QueryParam "q" Text :> QueryParam "sort" Text :> QueryParam "exact" Bool :> Get '[JSON] SearchCountsAPI
                :<|> "db" :> Capture "dbName" Text :> "activities" :> QueryParam "name" Text :> QueryParam "geo" Text :> QueryParam "product" Text :> QueryParam "exact" Bool :> QueryParam "preset" Text :> QueryParams "classification" Text :> QueryParams "classification-value" Text :> QueryParams "classification-mode" Text :> QueryParams "exclude-name" Text :> QueryParams "exclude-location" Text :> QueryParams "process" Text :> QueryParam "limit" Int :> QueryParam "offset" Int :> QueryParam "sort" Text :> QueryParam "order" Text :> Get '[JSON] (SearchResults ActivitySummary)
                :<|> "db" :> Capture "dbName" Text :> "classifications" :> Get '[JSON] [ClassificationSystem]
                :<|> "db" :> Capture "dbName" Text :> "group-sets" :> Get '[JSON] [GroupSet]
                :<|> "db" :> Capture "dbName" Text :> "catalogue" :> QueryParam "offset" Int :> QueryParam "limit" Int :> Get '[JSON] CataloguePage
                :<|> "db" :> Capture "dbName" Text :> "catalogue" :> "fingerprint" :> Get '[JSON] CatalogueFingerprint
                :<|> "db" :> Capture "dbName" Text :> "compare" :> QueryParam "other_database" Text :> QueryParam "limit" Int :> Get '[JSON] DatabaseComparison
                :<|> "db" :> Capture "dbName" Text :> "score-pairs" :> QueryParam "other_database" Text :> Get '[JSON] ScorePairs
                :<|> "db" :> Capture "dbName" Text :> "score-units" :> ReqBody '[JSON] ScoreUnitsRequest :> Post '[JSON] ScoreUnits
                :<|> "db" :> Capture "dbName" Text :> "variants" :> ReqBody '[JSON] VariantsRequest :> Post '[JSON] VariantsComparison
                :<|> "db" :> Capture "dbName" Text :> "impacts" :> Capture "collection" DM.CollectionName :> QueryParam "top-flows" Int :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] BatchImpactsRequest :> Post '[JSON] BatchImpactsResponse
                :<|> "db" :> Capture "dbName" Text :> "impacts" :> Capture "collection" DM.CollectionName :> Capture "methodId" Text :> QueryParam "top-flows" Int :> QueryParam "exclude-long-term" Bool :> ReqBody '[JSON] BatchImpactsRequest :> Post '[JSON] BatchImpactsResponse
                :<|> "db" :> Capture "dbName" Text :> "monte-carlo" :> Capture "collection" DM.CollectionName :> ReqBody '[JSON] MC.MonteCarloRequest :> Post '[JSON] MC.MonteCarloResponse
                -- Database management endpoints
                :<|> "db" :> Get '[JSON] DatabaseListResponse
                -- Load/Unload/Delete endpoints
                :<|> "db" :> Capture "dbName" Text :> "load" :> Post '[JSON] LoadDatabaseResponse
                :<|> "db" :> Capture "dbName" Text :> "unload" :> Post '[JSON] ActivateResponse
                -- Relink: empty {} body = plain relink; {depDb,mappingCsv} = mapping relink
                :<|> "db" :> Capture "dbName" Text :> "relink" :> ReqBody '[JSON] RelinkRequest :> Post '[JSON] RelinkResponse
                -- Supplier-gap report: what is still unsupplied after linking (read-only relink companion)
                :<|> "db" :> Capture "dbName" Text :> "gap-report" :> QueryParam "limit" Int :> Get '[JSON] GapReportAPI
                -- Dataset-soundness report: what is malformed in the database itself
                :<|> "db" :> Capture "dbName" Text :> "quality-report" :> QueryParam "limit" Int :> Get '[JSON] QualityReportAPI
                -- The same report as a file: one row per finding, for a spreadsheet or a shell
                :<|> "db" :> Capture "dbName" Text :> "quality-report.csv" :> QueryParam "limit" Int :> Get '[CSV] (Headers '[Header "Content-Disposition" Text] QualityReportAPI)
                -- Computed checks: what a loaded database computes, judged against its own norms
                :<|> "db" :> Capture "dbName" Text :> "computed-quality-report" :> QueryParam "collection" Text :> QueryParam "limit" Int :> Get '[JSON] ComputedQualityReportAPI
                :<|> "db" :> Capture "dbName" Text :> "computed-quality-report.csv" :> QueryParam "collection" Text :> QueryParam "limit" Int :> Get '[CSV] (Headers '[Header "Content-Disposition" Text] ComputedQualityReportAPI)
                -- Characterization-coverage report: flows a method collection scores only through a name bridge
                :<|> "db" :> Capture "dbName" Text :> "characterization-coverage" :> QueryParam "collection" Text :> QueryParam "limit" Int :> Get '[JSON] CoverageReportAPI
                :<|> "db" :> Capture "dbName" Text :> "copy" :> Capture "newName" Text :> Post '[JSON] ActivateResponse
                -- A parent of a database read from its files, or a child of a parent
                -- divided by a system model. A load, not a copy: it answers as a load does
                :<|> "db" :> Capture "dbName" Text :> "derive" :> Capture "newName" Text :> ReqBody '[JSON] DeriveRequest :> Post '[JSON] LoadDatabaseResponse
                -- A database of one's own, for an author to write into, empty or with
                -- its first processes. A load, it answers as one
                :<|> "db" :> Capture "newName" Text :> "create" :> ReqBody '[JSON] CreateRequest :> Post '[JSON] LoadDatabaseResponse
                -- A child's system model, each exception with the parent's processes it takes
                :<|> "db" :> Capture "dbName" Text :> "system-model" :> Get '[JSON] SystemModelAPI
                :<|> "db" :> Capture "dbName" Text :> Delete '[JSON] ActivateResponse
                -- Delete the whole filtered set of activities (selection in JSON body)
                :<|> "db" :> Capture "dbName" Text :> "delete" :> ReqBody '[JSON] DeleteSelectionRequest :> Post '[JSON] DeleteSelectionResponse
                -- Write activities. POST adds to the collection, PUT rewrites the one
                -- addressed – never both, so a mistyped identity fails instead of
                -- quietly becoming a duplicate of the row it meant to correct.
                :<|> "db" :> Capture "dbName" Text :> "activities" :> ReqBody '[JSON] ActivityWriteRequest :> Post '[JSON] ActivityWriteResponse
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> QueryParam "note" Text :> QueryParam "source" JournalFile.Source :> ReqBody '[JSON] ActivityInput :> Put '[JSON] ActivityWriteResponse
                -- Change the inventory of one activity, keeping everything else it
                -- carries – the operation a PUT cannot do for a row that came in
                -- from a database file rather than from a description
                :<|> "db" :> Capture "dbName" Text :> "activity" :> Capture "processId" Text :> "exchanges" :> ReqBody '[JSON] ExchangeEditRequest :> Post '[JSON] ExchangeEditResponse
                -- The same for several activities, applied as one change
                :<|> "db" :> Capture "dbName" Text :> "activities" :> "exchanges" :> ReqBody '[JSON] ActivitiesEditRequest :> Post '[JSON] ActivitiesEditResponse
                -- Give a missing product a supplier wherever the database asks for it
                :<|> "db" :> Capture "dbName" Text :> "missing-suppliers" :> "supply" :> ReqBody '[JSON] SupplyMissingRequest :> Post '[JSON] ActivitiesEditResponse
                -- Export a loaded database, with its metadata unless asked without, streamed;
                -- its notes travel percent-encoded in a response header too
                :<|> "db" :> Capture "dbName" Text :> "export" :> ReqBody '[JSON] DatabaseExportRequest :> StreamPost NoFraming OctetStream (Headers DatabaseExportHeaders StreamedContent)
                -- Package a database for another Volca, which makes it again with its history;
                -- with ?original, the package carries the files of the original it replays on;
                -- each ?without-author names someone whose signature is left out
                :<|> "db" :> Capture "dbName" Text :> "package" :> QueryFlag "original" :> QueryParams "without-author" Text :> StreamPost NoFraming OctetStream (Headers '[Header "Content-Disposition" Text] StreamedContent)
                -- A file a database ships with a literature entry, by the path
                -- the entry lists it under
                :<|> "db" :> Capture "dbName" Text :> "files" :> CaptureAll "path" Text :> Get '[OctetStream] (Headers '[Header "Content-Disposition" Text] BinaryContent)
                -- The licence an uploaded database is published under; the export
                -- and the files above obey its refusal to be downloaded
                :<|> "db" :> Capture "dbName" Text :> "licence" :> ReqBody '[JSON] Licence :> Put '[JSON] Licence
                -- Which published database an uploaded database is, or null for none
                :<|> "db" :> Capture "dbName" Text :> "release" :> ReqBody '[JSON] (Maybe Release) :> Put '[JSON] (Maybe Release)
                -- The name an uploaded database is shown under; its slug stays
                :<|> "db" :> Capture "dbName" Text :> "display-name" :> ReqBody '[JSON] DisplayName :> Put '[JSON] DisplayName
                -- What an uploaded database is about, or null for nothing
                :<|> "db" :> Capture "dbName" Text :> "description" :> ReqBody '[JSON] (Maybe Text) :> Put '[JSON] (Maybe Text)
                -- A database accepted in place of a release a packaged database requires
                :<|> "db" :> Capture "dbName" Text :> "accept-substitution" :> ReqBody '[JSON] ReleaseSubstitution :> Post '[JSON] DatabaseSetupInfo
                -- Upload endpoint (streamed octet-stream body; metadata in query params)
                :<|> "db" :> "upload" :> QueryParam "name" Text :> QueryParam "description" Text :> StreamBody NoFraming OctetStream (SourceIO UploadChunk) :> Post '[JSON] UploadResponse
                -- Database setup endpoints (for cross-DB linking configuration)
                :<|> "db" :> Capture "dbName" Text :> "setup" :> Get '[JSON] DatabaseSetupInfo
                :<|> "db" :> Capture "dbName" Text :> "add-dependency" :> Capture "depName" Text :> Post '[JSON] DatabaseSetupInfo
                :<|> "db" :> Capture "dbName" Text :> "remove-dependency" :> Capture "depName" Text :> Post '[JSON] DatabaseSetupInfo
                :<|> "db" :> Capture "dbName" Text :> "set-data-path" :> ReqBody '[JSON] Value :> Post '[JSON] DatabaseSetupInfo
                :<|> "db" :> Capture "dbName" Text :> "finalize" :> Post '[JSON] ActivateResponse
                -- Method collection endpoints
                :<|> "method-collections" :> Get '[JSON] MethodCollectionListResponse
                :<|> "method-collections" :> "available" :> Get '[JSON] [AvailableMethodCollection]
                :<|> "method-collections" :> "available" :> Capture "name" Text :> "install" :> Post '[JSON] ActivateResponse
                :<|> "method-collections" :> Capture "name" Text :> "load" :> Post '[JSON] ActivateResponse
                :<|> "method-collections" :> Capture "name" Text :> "unload" :> Post '[JSON] ActivateResponse
                :<|> "method-collections" :> Capture "name" Text :> Delete '[JSON] ActivateResponse
                :<|> "method-collections" :> "upload" :> QueryParam "name" Text :> QueryParam "description" Text :> QueryParam "flows_from" Text :> StreamBody NoFraming OctetStream (SourceIO UploadChunk) :> Post '[JSON] UploadResponse
                -- Export a loaded method collection as raw bytes (SimaPro CSV);
                -- projection warnings travel percent-encoded in a response header
                :<|> "method-collections" :> Capture "name" Text :> "export" :> ReqBody '[JSON] ExportRequest :> Post '[OctetStream] (Headers ExportHeaders BinaryContent)
                :<|> "method-collections" :> Capture "collection" DM.CollectionName :> "compare" :> QueryParam "other_collection" DM.CollectionName :> QueryParams "pairs" Text :> QueryParam "category" Text :> QueryParam "limit" Int :> Get '[JSON] MethodCollectionComparison
                :<|> "method-collections" :> Capture "collection" DM.CollectionName :> "profile" :> Get '[JSON] MethodCollectionProfile
                -- Change a method collection of one's own through its journal; one
                -- the configuration declares is copied first
                :<|> "method-collections" :> Capture "collection" Text :> "copy" :> Capture "newName" Text :> Post '[JSON] MethodCollectionStatusAPI
                -- An empty collection of one's own, its journal alone, answered as a copy
                :<|> "method-collections" :> Capture "newName" Text :> "create" :> Post '[JSON] MethodCollectionStatusAPI
                :<|> "method-collections" :> Capture "collection" Text :> "factors" :> ReqBody '[JSON] FactorEditRequest :> Post '[JSON] MethodEditResponse
                :<|> "method-collections" :> Capture "collection" Text :> "categories" :> ReqBody '[JSON] CategoryEditRequest :> Post '[JSON] MethodEditResponse
                :<|> "method-collections" :> Capture "collection" Text :> "scoring-sets" :> Get '[JSON] [ScoringSetAPI]
                :<|> "method-collections" :> Capture "collection" Text :> "scoring-sets" :> ReqBody '[JSON] ScoringEditRequest :> Post '[JSON] MethodEditResponse
                :<|> "method-collections" :> Capture "collection" Text :> "undo" :> QueryParam "line" Int :> Post '[JSON] MethodEditResponse
                :<|> "method-collections" :> Capture "collection" Text :> "history" :> Get '[JSON] [MethodHistoryEntry]
                :<|> "method-collections" :> Capture "collection" Text :> "flows" :> QueryParam "q" Text :> QueryParam "limit" Int :> Get '[JSON] [MethodFlowAPI]
                -- Reference data endpoints (flow synonyms, compartment mappings, units)
                :<|> "flow-synonyms" :> Get '[JSON] RefDataListResponse
                :<|> "flow-synonyms" :> Capture "name" Text :> "load" :> Post '[JSON] ActivateResponse
                :<|> "flow-synonyms" :> Capture "name" Text :> "unload" :> Post '[JSON] ActivateResponse
                :<|> "flow-synonyms" :> Capture "name" Text :> Delete '[JSON] ActivateResponse
                :<|> "flow-synonyms" :> "upload" :> QueryParam "name" Text :> QueryParam "description" Text :> StreamBody NoFraming OctetStream (SourceIO UploadChunk) :> Post '[JSON] UploadResponse
                :<|> "flow-synonyms" :> Capture "name" Text :> "groups" :> Get '[JSON] SynonymGroupsResponse
                :<|> "flow-synonyms" :> Capture "name" Text :> "download" :> Get '[OctetStream] (Headers '[Header "Content-Disposition" Text] BinaryContent)
                :<|> "flow-synonyms" :> Capture "name" Text :> "rows" :> Get '[JSON] RefDataRowsResponse
                :<|> "compartment-mappings" :> Get '[JSON] RefDataListResponse
                :<|> "compartment-mappings" :> Capture "name" Text :> "load" :> Post '[JSON] ActivateResponse
                :<|> "compartment-mappings" :> Capture "name" Text :> "unload" :> Post '[JSON] ActivateResponse
                :<|> "compartment-mappings" :> Capture "name" Text :> Delete '[JSON] ActivateResponse
                :<|> "compartment-mappings" :> "upload" :> QueryParam "name" Text :> QueryParam "description" Text :> StreamBody NoFraming OctetStream (SourceIO UploadChunk) :> Post '[JSON] UploadResponse
                :<|> "compartment-mappings" :> Capture "name" Text :> "download" :> Get '[OctetStream] (Headers '[Header "Content-Disposition" Text] BinaryContent)
                :<|> "compartment-mappings" :> Capture "name" Text :> "rows" :> Get '[JSON] RefDataRowsResponse
                :<|> "units" :> Get '[JSON] RefDataListResponse
                :<|> "units" :> Capture "name" Text :> "load" :> Post '[JSON] ActivateResponse
                :<|> "units" :> Capture "name" Text :> "unload" :> Post '[JSON] ActivateResponse
                :<|> "units" :> Capture "name" Text :> Delete '[JSON] ActivateResponse
                :<|> "units" :> "upload" :> QueryParam "name" Text :> QueryParam "description" Text :> StreamBody NoFraming OctetStream (SourceIO UploadChunk) :> Post '[JSON] UploadResponse
                :<|> "units" :> Capture "name" Text :> "download" :> Get '[OctetStream] (Headers '[Header "Content-Disposition" Text] BinaryContent)
                :<|> "units" :> Capture "name" Text :> "rows" :> Get '[JSON] RefDataRowsResponse
                -- Log endpoint
                :<|> "logs" :> QueryParam "since" Int :> Get '[JSON] Value
                -- Usage log: what was computed, for the operator to collect
                :<|> "usage" :> QueryParam "after" Int :> Get '[JSON] UsagePage
                :<|> "usage" :> QueryParam' '[Required, Strict] "boot" BootId :> QueryParam' '[Required, Strict] "through" Int :> Delete '[JSON] NoContent
                -- Auth endpoint (login)
                :<|> "auth" :> ReqBody '[JSON] LoginRequest :> Post '[JSON] (Headers '[Header "Set-Cookie" String] Value)
                -- Version endpoint
                :<|> "version" :> Get '[JSON] Value
                -- Hosting config (for managed instances)
                :<|> "hosting" :> Get '[JSON] Value
                -- Runtime stats (memory usage)
                :<|> "stats" :> Get '[JSON] Value
                -- Classification presets (from TOML config)
                :<|> "classification-presets" :> Get '[JSON] [ClassificationPresetInfo]
                -- The lists of flows the configuration names, for an export to name its flows after
                :<|> "flow-lists" :> Get '[JSON] [FlowListInfo]
                -- The software the configuration names, for an export to be written for
                :<|> "software" :> Get '[JSON] [SoftwareInfo]
                -- The standard licences a database can be published under, as the engine reads them
                :<|> "licences" :> Get '[JSON] [Licence]
                -- The places a process can be in, from the table the engine reads locations with
                :<|> "geographies" :> Get '[JSON] [GeographyAPI]
                -- The formula language, from the table the engine reads formulas with
                :<|> "formula-language" :> Get '[JSON] FormulaLanguage
                :<|> "db" :> Capture "dbName" Text :> "formula-check" :> ReqBody '[JSON] FormulaCheckRequest :> Post '[JSON] FormulaCheckResponse
                -- Every change made to the database, and why
                :<|> "db" :> Capture "dbName" Text :> "history" :> Get '[JSON] [DatabaseHistoryEntry]
                -- The database's own parameters, and their edit
                :<|> "db" :> Capture "dbName" Text :> "parameters" :> Get '[JSON] [ParameterAPI]
                :<|> "db" :> Capture "dbName" Text :> "parameters" :> ReqBody '[JSON] ParametersEditRequest :> Post '[JSON] ParametersEditResponse
                -- A correction of the database's flows
                :<|> "db" :> Capture "dbName" Text :> "flows" :> ReqBody '[JSON] FlowsEditRequest :> Post '[JSON] FlowsEditResponse
                -- The recipes and tables the database makes processes from
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> Get '[JSON] RecipesAPI
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> ReqBody '[JSON] RecipesWriteRequest :> Post '[JSON] RecipesAPI
                -- Where the numbers of a process that the model computes come from
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> "lines" :> QueryParam' '[Required, Strict] "process_id" Text :> Get '[JSON] RecipeLinesAPI
                -- What a write of these files would change, scored and not written
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> "try" :> ReqBody '[JSON] RecipesTryRequest :> Post '[JSON] RecipesTrialAPI
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> "sheet" :> ReqBody '[JSON] RecipesSheetRequest :> Post '[JSON] RecipesSheetAPI
                -- The files of a model that makes processes already written
                :<|> "db" :> Capture "dbName" Text :> "recipes" :> "from" :> ReqBody '[JSON] RecipesFromRequest :> Post '[JSON] RecipesFromAPI
                -- Scenarios: named sets of parameter values saved on a database
                :<|> "db" :> Capture "dbName" Text :> "scenarios" :> Get '[JSON] [ScenarioAPI]
                :<|> "db" :> Capture "dbName" Text :> "scenarios" :> Capture "name" Text :> ReqBody '[JSON] ScenarioSaveRequest :> Put '[JSON] [ScenarioAPI]
                :<|> "db" :> Capture "dbName" Text :> "scenarios" :> Capture "name" Text :> Delete '[JSON] [ScenarioAPI]
                -- OpenAPI spec, enriched with operationId/description from API.Resources.
                -- pyvolca's runtime dispatcher reads this to route operation_id → HTTP.
                :<|> "openapi.json" :> Get '[JSON] Value
           )

{- | Standard prefix for "database not loaded" 404 bodies. Exported so that
'API.BatchImpacts.translateError' can recover a typed 'DatabaseNotLoaded'
from the wire body without the two ends silently drifting apart.
-}
databaseNotLoadedPrefix :: Text
databaseNotLoadedPrefix = "Database not loaded: "

-- | Same idea for "method collection not loaded" bodies and messages.
collectionNotLoadedPrefix :: Text
collectionNotLoadedPrefix = "Method collection not loaded: "

-- | What a tool says of a database that is not loaded: the name asked for, then the ones that are.
databaseNotLoadedMessage :: Text -> [Text] -> Text
databaseNotLoadedMessage name loaded =
    databaseNotLoadedPrefix <> name <> ". " <> if null loaded then "None is loaded." else "Loaded databases: " <> T.intercalate ", " loaded <> "."

-- | Build the 404 body for a database that is not loaded.
databaseNotLoadedBody :: Text -> BSL.ByteString
databaseNotLoadedBody name = BSL.fromStrict (T.encodeUtf8 (databaseNotLoadedPrefix <> name))

{- | What every surface says when a collection is not loaded: the name asked
for, then the ones that are, since a caller cannot guess names that come from
the operator's configuration file. The one wording, used by the HTTP body
below and by the MCP messages ('API.MCP.batchErrorMsg',
'API.MCP.callListScoringSets'), so a single refusal does not read three ways.

The names go on a second line because 'API.BatchImpacts.translateError' reads
the first one back as the requested name; 'BatchImpactsSpec' builds a message
here and parses it there, which is what keeps the two halves honest.
-}
collectionNotLoadedMessage :: Text -> [Text] -> Text
collectionNotLoadedMessage name loaded =
    collectionNotLoadedPrefix <> name <> "\nAvailable method collections: " <> available
  where
    available
        | null loaded = "none loaded"
        | otherwise = T.intercalate ", " loaded

-- | The same message as a 404 body.
collectionNotLoadedBody :: Text -> [Text] -> BSL.ByteString
collectionNotLoadedBody name = BSL.fromStrict . T.encodeUtf8 . collectionNotLoadedMessage name

-- | Get database by name, throw 404 if not loaded
requireDatabaseByName :: Text -> AppM (Database, SharedSolver)
requireDatabaseByName dbName = do
    dbManager <- asks aeDbManager
    maybeLoaded <- liftIO $ getDatabase dbManager dbName
    case maybeLoaded of
        Just loaded -> return (ldDatabase loaded, ldSharedSolver loaded)
        Nothing -> throwError err404{errBody = databaseNotLoadedBody dbName}

{- | Cross-DB inventory + per-DB scaling vectors. The scalings are needed by
the regionalized LCIA path (per-DB dot products summed across all DBs
reached at request time); the inventory alone is enough for non-regional
methods.
-}
solutionWithDeps :: Text -> Database -> SharedSolver -> ProcessId -> AppM SharedSolver.CrossDBSolution
solutionWithDeps dbName db solver pid = do
    dbManager <- asks aeDbManager
    unitCfg <- liftIO $ getMergedUnitConfig dbManager
    res <-
        liftIO $
            SharedSolver.computeInventoryMatrixWithDepsCached
                unitCfg
                (DM.mkDepSolverLookup dbManager)
                db
                dbName
                solver
                pid
    case res of
        Right sol -> pure sol
        Left err -> throwError err422{errBody = BSL.fromStrict $ T.encodeUtf8 err}

{- | Per-method static context, prepared ONCE per batch request and reused
across every pid in that request. Carries the precomputed mapping stats
and total mapped-flow count; combined with the precomputed broadcast
(and regionalized activity weights) on 'MethodTables', this is enough
to build an LCIAResult per pid in O(1) per method – no TVar reads, no
per-pid cache lookups, no inventoryContributions walk.
-}
data MethodCtx = MethodCtx
    { mctxMethod :: !Method
    , mctxMappedFlows :: !Int
    }

{- | Build an 'ActivityContribution' row from a cross-DB contribution key
@(depDbName, pid)@. For dep-DB rows the process ID is qualified as
@"dbName::actUUID_prodUUID"@ – same convention as
'Service.hs' (activity-detail endpoint) so the UI's existing
cross-DB navigation handles it. Root-DB rows keep the bare @pid@ form.
-}
mkCrossDBContrib ::
    DatabaseManager ->
    -- | root DB name
    Text ->
    -- | merged biosphere flow DB
    BioFlowDB ->
    -- | merged unitDB
    UnitDB ->
    -- | total score (for share %)
    Double ->
    Ranked ((Text, ProcessId), Double) ->
    IO ActivityContribution
mkCrossDBContrib dbManager rootDbName _flowDB unitDB score Ranked{rkRow = ((depDbName, pid), c), rkAbsolutePercent = absolute, rkCumulativePercent = cumulative} = do
    mLd <- DM.getDatabase dbManager depDbName
    pure $ case mLd of
        Just ld ->
            let d = ldDatabase ld
                mAct = Service.findActivityByProcessId d pid
                pidText =
                    if depDbName == rootDbName
                        then processIdToText d pid
                        else qualifyRef depDbName (processIdToText d pid)
                -- Reference products are technosphere; pull from the dep DB's tech flows.
                prodName = maybe "" Service.rpName (mAct >>= Service.referenceProductOf (dbTechFlows d) unitDB)
             in ActivityContribution
                    { acProcessId = pidText
                    , acActivityName = maybe "" activityName mAct
                    , acProductName = prodName
                    , acLocation = maybe "" activityLocation mAct
                    , acContribution = c
                    , acSharePct = if score /= 0 then c / score * 100 else 0
                    , acAbsoluteSharePct = absolute
                    , acCumulativeSharePct = cumulative
                    }
        Nothing ->
            ActivityContribution
                { acProcessId = depDbName <> "::<unloaded>"
                , acActivityName = ""
                , acProductName = ""
                , acLocation = ""
                , acContribution = c
                , acSharePct = if score /= 0 then c / score * 100 else 0
                , acAbsoluteSharePct = absolute
                , acCumulativeSharePct = cumulative
                }

-- | Helper function to validate ProcessId and lookup activity
withValidatedActivity :: Database -> Text -> (Activity -> AppM a) -> AppM a
withValidatedActivity db processId action =
    either throwServiceError action (Service.resolveActivityByProcessId db processId)

{- | Helper function to validate UUID and lookup flow. Returns a tagged sum
so callers can dispatch on tech vs bio.
-}
withValidatedFlow :: Database -> Text -> (FlowKind -> AppM a) -> AppM a
withValidatedFlow db uuid action = do
    validUuid <- either throwServiceError pure (Service.validateUUID uuid)
    case lookupFlow db validUuid of
        Just flow -> action flow
        Nothing -> throwError err404{errBody = "Flow not found"}

-- | Login request body
newtype LoginRequest = LoginRequest
    { lrCode :: Text
    }
    deriving (Generic)

instance FromJSON LoginRequest where
    parseJSON = withObject "LoginRequest" $ \v ->
        LoginRequest <$> v .: "code"

-- ToSchema orphan for the login request – lives here (not in API.OpenApi)
-- to avoid a circular dependency.
instance ToSchema LoginRequest

{- | The complete OpenAPI 3.0 specification for the Volca REST API.

Built in two steps:
  1. 'toOpenApi' derives the structural spec from the 'LCAAPI' Servant type.
  2. 'API.OpenApi.enrichWithResources' stamps @operationId@, @summary@, and
     the long @description@ onto each operation with a matching entry in
     'API.Resources'. This makes pyvolca's runtime dispatcher able to key
     on @operationId@ (e.g. @"get_impacts"@).
-}
volcaOpenApi :: OpenApi
volcaOpenApi = API.OpenApi.stampInfo (API.OpenApi.enrichWithResources (toOpenApi (Proxy :: Proxy LCAAPI)))

-- ============================================================================
-- Hoisted helpers – previously in lcaServer's `where`. Lifted to top level so
-- non-Servant callers (notably src/API/BatchImpacts.hs and any client of the
-- LCIA batch pipeline outside the Servant AppM stack) can reuse them.
--
-- Behavior is byte-identical to the original where-bound versions.
-- ============================================================================

-- | Fill the fields kept until 0.16.0 from the set read from the method file. Pure.
enrichWithNW :: M.Map Text LegacyEntry -> LCIAResult -> LCIAResult
enrichWithNW index result = case legacyReading index (lrMethodName result) (lrScore result) of
    Nothing -> result
    Just r -> result{lrDamageCategory = lgDamage r, lrNormalizedScore = lgNormalized r, lrWeightedScore = lgWeighted r}

-- | What 'enrichWithNW' reads, built once per response from a collection's sets.
legacyIndex :: [ScoringSet] -> M.Map Text LegacyEntry
legacyIndex = maybe M.empty legacyReadings . legacySet

-- | Assemble an LCIABatchResult from the post-characterization parts. Pure.
mkLCIABatchResult ::
    FunctionalUnit ->
    [LCIAResult] ->
    ScoredSets ->
    [ScoringSet] ->
    [CutoffWasteFlow] ->
    Cutoffs ->
    LCIABatchResult
mkLCIABatchResult functionalUnit results ScoredSets{scComputed = evaluated, scFailed = failed} scoringSets cutoffWaste cutoffs =
    LCIABatchResult
        { lbrResults = results
        , lbrSingleScore = Nothing
        , lbrSingleScoreUnit = Nothing
        , lbrNormWeightSetName = listToMaybe (legacySetNames scoringSets)
        , lbrAvailableNWsets = legacySetNames scoringSets
        , lbrScoringResults = scoresOf evaluated
        , lbrScoringUnits = M.fromList [(ssName ss, ssUnit ss) | ss <- scoringSets]
        , lbrScoringIndicators = M.fromList [(ssName ss, scoringIndicators ss e) | (ss, e) <- evaluated]
        , lbrScoringRows = M.fromList [(ssName ss, scoringRows ss e) | (ss, e) <- evaluated]
        , lbrScoringErrors = failed
        , lbrWithheld = []
        , lbrCutoffWaste = cutoffWaste
        , lbrCutoffInputs = cutoffShown cutoffs
        , lbrWithheldCutoffs = cutoffWithheld cutoffs
        , lbrBasis = Nothing
        , lbrFunctionalUnit = functionalUnit
        }

{- | What the score of one activity rests on: the databases its solution
reached, which a substitution may take beyond the dependencies, and what the
request substituted and set.
-}
activityBasis :: DatabaseManager -> DM.CollectionName -> SharedSolver.CrossDBSolution -> Maybe SubstitutionRequest -> IO ScoreBasis
activityBasis dbManager collection sol mSub =
    DM.solutionBasis
        dbManager
        sol
        collection
        (DM.Asked (foldMap srSubstitutions mSub) (filter (not . null) (map srParameters (maybeToList mSub))))

-- | Per-category single-line log within a batch.
logBatchCategory :: Int -> LCIAResult -> IO ()
logBatchCategory _invSize result = do
    let scoreTxt = showFFloat (Just 4) (lrScore result) ""
    reportProgress Info $
        "  "
            <> T.unpack (lrMethodName result)
            <> ": "
            <> scoreTxt
            <> " "
            <> T.unpack (lrUnit result)
            <> " ("
            <> show (lrMappedFlows result)
            <> " CFs mapped)"

-- | Single-method LCIA log line.
logLCIAResult :: LCIAResult -> Method -> IO ()
logLCIAResult result method = do
    let mapped = lrMappedFlows result
    reportProgress Info $
        "[LCIA] "
            <> T.unpack (methodName method)
            <> ": "
            <> showFFloat (Just 4) (lrScore result) ""
            <> " "
            <> T.unpack (methodUnit method)
    reportProgress Info $ "  Flow mapping: " <> show mapped <> " CFs mapped"

{- | Resolve a process_id text against a database, throwing the appropriate
HTTP status. Validates the resolved ProcessId against the technosphere
matrix index too – see Service.validateProcessIdInMatrixIndex.
-}
resolveOrThrow :: Database -> Text -> AppM (ProcessId, Activity)
resolveOrThrow db processIdText = do
    (pid, act) <- either throwServiceError pure (Service.resolveScorable db processIdText)
    either throwServiceError pure (Service.validateProcessIdInMatrixIndex db pid)
    pure (pid, act)

{- | Pure mapping from a domain 'Service.ServiceError' to the HTTP error it
surfaces as. Every constructor is a client-supplied invariant breakage, so all
map to 4xx/422 – never 5xx. Kept pure (and separate from 'throwServiceError')
so the status contract is unit-testable without booting a server.
-}
serviceErrorToServerError :: Service.ServiceError -> ServerError
serviceErrorToServerError = \case
    Service.InvalidUUID msg -> err400{errBody = utf8Body msg}
    Service.InvalidProcessId msg -> err400{errBody = utf8Body msg}
    -- The activity is there; the query does not say which of its products.
    -- A 404 would send the caller looking for data that is present.
    Service.AmbiguousActivity msg -> err400{errBody = utf8Body msg}
    Service.ActivityNotFound _ -> err404{errBody = "Process not found"}
    Service.FlowNotFound _ -> err404{errBody = "Flow not found"}
    -- The activity exists and reads fine; it has no column to score. The
    -- message says why, so the caller can repair the dataset or pick another.
    Service.NotScorable msg -> err422{errBody = utf8Body msg}
    -- MatrixError covers singular Sherman-Morrison, missing technosphere links,
    -- and cross-DB unit-conversion failures – all client-submitted invariant
    -- breakages. Surface as 422 like the rest of the cross-DB pipeline.
    Service.MatrixError msg -> err422{errBody = utf8Body msg}
    Service.Withheld msg -> err403{errBody = utf8Body msg}
    Service.ParameterRefused msg -> err400{errBody = utf8Body msg}
    Service.NoSuchLine msg -> err400{errBody = utf8Body msg}
    Service.ChainRefused msg -> err422{errBody = utf8Body msg}
  where
    utf8Body = BSL.fromStrict . T.encodeUtf8

throwServiceError :: Service.ServiceError -> AppM a
throwServiceError = throwError . serviceErrorToServerError

-- | Answer 400 with a message the caller can act on, rather than a body-less status.
badRequest :: Text -> AppM a
badRequest msg = throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 msg)}

-- | Load a method collection by name from the live DatabaseManager state.
loadCollection :: DM.CollectionName -> AppM ([Method], [ScoringSet])
loadCollection collectionName = do
    dbManager <- asks aeDbManager
    loadedCollections <- liftIO $ readTVarIO (dmLoadedMethods dbManager)
    case M.lookup (DM.unCollectionName collectionName) loadedCollections of
        Just mc -> return (mcMethods mc, mcScoringSets mc)
        Nothing ->
            throwError
                err404
                    { errBody =
                        collectionNotLoadedBody
                            (DM.unCollectionName collectionName)
                            (M.keys loadedCollections)
                    }

{- | Cross-DB inventory solution for an activity. No substitution takes the
cached path; substitutions are applied through the uncached one.
-}
crossDBSolutionFor :: Text -> Database -> SharedSolver -> ProcessId -> Maybe SubstitutionRequest -> AppM SharedSolver.CrossDBSolution
crossDBSolutionFor dbName db solver pid mSub = case maybe [] srSubstitutions mSub of
    [] -> solutionWithDeps dbName db solver pid
    subs -> do
        dbManager <- asks aeDbManager
        unitCfg <- liftIO $ getMergedUnitConfig dbManager
        eSol <-
            liftIO $
                Service.inventoryWithSubsAndDeps
                    unitCfg
                    (DM.mkDepSolverLookup dbManager)
                    db
                    dbName
                    solver
                    pid
                    subs
        either throwServiceError pure eSol

{- | Run with the database a request reads: the loaded one, or, when the request
states parameter values, the loaded one at those values with a solver for it
that lives as long as the run. Only the database asked is read at those
values: a dependency that links back to it reads it at its defaults.
-}
withRequestDatabase :: Text -> Maybe SubstitutionRequest -> (Database -> SharedSolver -> AppM a) -> AppM a
withRequestDatabase dbName mSub run = do
    loaded <- requireDatabaseByName dbName
    withValues id dbName loaded (maybe [] srParameters mSub) run

{- | Run with the loaded database at these values and a solver for it, as
'withRequestDatabase' does. A refusal of the values passes through @refused@,
which lets a batch say which of its sets was refused; what @run@ throws does
not.
-}
withValues :: (ServerError -> ServerError) -> Text -> (Database, SharedSolver) -> [ParameterValue] -> (Database -> SharedSolver -> AppM a) -> AppM a
withValues _ _ (db, solver) [] run = run db solver
withValues refused dbName loaded@(db, _) values run = do
    settings <- either (throwError . refused . serviceErrorToServerError) pure (Service.settingsOf db values)
    env <- asks id
    outcome <- liftIO (DM.withSettings (aeDbManager env) dbName loaded settings (\db' solver' -> runHandler (runApp env (run db' solver'))))
    either (throwError . refused . err400Of) (either throwError pure) outcome
  where
    err400Of :: Text -> ServerError
    err400Of msg = err400{errBody = BSL.fromStrict (T.encodeUtf8 msg)}

{- | Look up MethodSetTables for every (DB, scaling) pair in the cross-DB
solution. Cache-keyed by (dbName, methods).
-}
buildPerDbSetTables ::
    DatabaseManager ->
    DM.CollectionName ->
    NE.NonEmpty Reached ->
    [Method] ->
    IO (NE.NonEmpty (Participant Method.Mapping.MethodSetTables))
buildPerDbSetTables dbManager collection scalings methods =
    traverse
        ( \(Reached n d sv) -> do
            mst <- DM.mapMethodSetToTablesCached dbManager n collection d methods
            pure (Participant n d sv mst)
        )
        scalings

{- | Score every method in 'methods' against the inventory in 'sol' in a
single dense matvec (non-regional) plus per-method passes (regional).
-}
batchedScoresFor ::
    DatabaseManager ->
    Text ->
    DM.CollectionName ->
    Database ->
    CheckedSolution ->
    [Method] ->
    IO (M.Map UUID (Either Text Double))
batchedScoresFor dbManager dbName collection _db checkedSol methods = do
    let sol = checkedSolution checkedSol
    perDb <- buildPerDbSetTables dbManager collection (SharedSolver.csScalings sol) methods
    unitCfg <- getMergedUnitConfig dbManager
    (mFlows, mUnits) <- DM.getMergedFlowMetadata dbManager dbName
    let hier = DM.dmLocationHierarchy dbManager
    pure $
        M.fromList $
            computeLCIAScoreSetFromTables
                unitCfg
                mUnits
                mFlows
                (SharedSolver.csLongTerm sol)
                (SharedSolver.csInventory sol)
                hier
                perDb

{- | Resolve a method's precomputed batched score. A 'Left' here is a scoring
integrity error (mismatched table lengths, absent weights – never a mere
coverage gap, see 'computeRegionalizedLCIAScore'): it must reach the caller
as an error, never collapse to a 0 the consumer cannot tell from a real
score. A method missing from the map is the same kind of error – the map is
built from the very method list being scored.
-}
resolveBatchedScore :: Method -> M.Map UUID (Either Text Double) -> Either Text Double
resolveBatchedScore method scoreMap =
    case M.lookup (methodId method) scoreMap of
        Nothing -> Left ("[LCIA " <> methodName method <> "] missing from the batched score set")
        Just (Left err) -> Left ("[LCIA " <> methodName method <> "] " <> err)
        Just (Right s) -> Right s

{- | Surface a scoring integrity error as a 500: the collection's tables are
inconsistent and the score is not computable – a silent 0 would be worse
than the failure.
-}
scoringError :: Text -> AppM a
scoringError err = throwError err500{errBody = BSL.fromStrict (T.encodeUtf8 err)}

{- | A solution checked for a calculation that sums its chain, read under the
licences for one permission, or the request refused: a score of a chain that
reaches inputs only a database not loaded would supply would count them as
zero. @what@ names the process, as the refusal does.
-}
checkedFor :: Text -> Permission -> SharedSolver.CrossDBSolution -> AppM CheckedSolution
checkedFor what permission sol = do
    dbManager <- asks aeDbManager
    liftIO (Impact.checkSolution dbManager permission sol) >>= either (refuseChain what) pure

-- | Refuse a calculation whose chain reaches inputs only a database not loaded would supply.
refuseChain :: Text -> ChainRefusal -> AppM a
refuseChain what refusal = throwError err422{errBody = BSL.fromStrict (T.encodeUtf8 (chainRefusalSentence what refusal))}

{- | Pre-warm per-(db, method) cached tables so subsequent 'batchedScoresFor'
and 'inventoryContributions' calls hit a warm cache.
-}
prepMethodCtx :: DatabaseManager -> Text -> DM.CollectionName -> Database -> Method -> IO MethodCtx
prepMethodCtx dbManager dbName collection db method = do
    mappings <- DM.mapMethodToFlowsCached dbManager dbName collection db method
    _ <- DM.mapMethodToTablesCached dbManager dbName collection db method
    let stats = computeMappingStats mappings
    pure MethodCtx{mctxMethod = method, mctxMappedFlows = msTotal stats - msUnmatched stats}

{- | Compute LCIA result for a single method against a cross-DB inventory
solution. 'precomputedScore' short-circuits the per-method scoring loop
when a batched matvec result is already available.
-}
computeCategoryResult ::
    DatabaseManager ->
    Text ->
    DM.CollectionName ->
    Database ->
    Impact.LicencedSolution ->
    FunctionalUnit ->
    Int ->
    Maybe (Either Text Double) ->
    Method ->
    IO (Either Text LCIAResult)
computeCategoryResult dbManager dbName collection db ls functionalUnit topFlows precomputedScore method = do
    (mFlows, mUnits) <- DM.getMergedFlowMetadata dbManager dbName
    mappings <- DM.mapMethodToFlowsCached dbManager dbName collection db method
    tables <- DM.mapMethodToTablesCached dbManager dbName collection db method
    let sol = Impact.lsWhole ls
        whole = checkedSolution sol
        cutoffs = checkedCutoffs sol
        inventory = SharedSolver.csInventory whole
        stats = computeMappingStats mappings
    warnUnknownInventoryFlows ("LCIA " <> methodName method) mFlows inventory
    -- A Left is a scoring integrity error (see 'resolveBatchedScore') – it
    -- propagates instead of collapsing to a 0 the consumer can't tell from a
    -- real score. A precomputed Left arrives already labeled by
    -- 'resolveBatchedScore'; only the locally computed one is labeled here.
    scoreE <- case precomputedScore of
        Just e -> traverse evaluate e
        Nothing -> Impact.scoreSolution dbManager collection method tables sol
    case scoreE of
        Left err -> pure (Left err)
        Right score -> do
            contribsE <- licencedTopFlows dbManager collection method tables ls score (FirstRows topFlows)
            -- A miss carries an amount of the inventory: read from the part the
            -- licences let be detailed, and kept whole by a dependency keeping its amounts.
            inventoryWithheld <- Impact.withheldDatabases dbManager ReadInventory whole
            let misses
                    | null inventoryWithheld = Service.missesShown mUnits score (Method.Mapping.probableMisses mFlows tables (SharedSolver.csInventory (checkedSolution (Impact.lsShown ls))))
                    | otherwise = Service.missesWithheld inventoryWithheld
                result :: TopFlows -> LCIAResult
                result TopFlows{tfRows = topContributors, tfWithheld = withheld} =
                    LCIAResult
                        { lrMethodId = methodId method
                        , lrMethodName = methodName method
                        , lrCategory = methodCategory method
                        , lrDamageCategory = methodCategory method
                        , lrScore = score
                        , lrUnit = methodUnit method
                        , lrNormalizedScore = Nothing
                        , lrWeightedScore = Nothing
                        , lrMappedFlows = msTotal stats - msUnmatched stats
                        , lrFunctionalUnit = functionalUnit
                        , lrTopContributors = topContributors
                        , lrWithheld = Nothing
                        , lrWithheldDatabases = withheld
                        , lrCutoffInputs = cutoffShown cutoffs
                        , lrWithheldCutoffs = cutoffWithheld cutoffs
                        , lrExchangeContributions = []
                        , lrProbableMisses = Just misses
                        , lrBasis = Nothing
                        }
            pure (fmap result contribsE)

-- | The flows a score publishes, and the line of each dependency that keeps its detail.
data TopFlows = TopFlows
    { tfRows :: [FlowContributionEntry]
    , tfWithheld :: [WithheldShare]
    }

{- | The biggest flows of a score as the licences of the databases it reads let
them be read. The rows come from the same path as the score, so their shares
sum to it with the dependencies' lines. A regionalized method has no other way
to say which flow made which part of its score: read region-blind from the
merged inventory, the shares add up to something else entirely.

When no flow is asked for, nothing is walked and no line is given either: the
lines stand beside the rows they complete.
-}
licencedTopFlows ::
    DatabaseManager ->
    DM.CollectionName ->
    Method ->
    MethodTables ->
    Impact.LicencedSolution ->
    Double ->
    RowCut ->
    IO (Either Text TopFlows)
licencedTopFlows dbManager collection method tables ls score cut
    | listsNoRow cut = pure (Right (TopFlows [] []))
    | otherwise = fmap toTop <$> Impact.licencedContributionsOf dbManager collection method tables ls
  where
    toTop :: Impact.LicencedContributions -> TopFlows
    toTop lc =
        TopFlows
            { tfRows = topContributorRows (Explain.flowMatchKind tables) score (rankRows fcContribution (map Impact.psScore (Impact.lcWithheld lc)) cut (Impact.lcRows lc))
            , tfWithheld = Service.withheldShares score (Impact.lcWithheld lc)
            }

-- | Say which flows of an inventory the merged metadata has no record of.
warnUnknownInventoryFlows :: Text -> BioFlowDB -> Inventory -> IO ()
warnUnknownInventoryFlows label mFlows =
    Impact.warnUnknownFlowIds label . Impact.unknownInventoryFlows mFlows

{- | The rows one method publishes under a score, ranked and cut by 'rankRows'.

The factor a row carries is the one the score applied to that flow. A
regionalized method applies one per location, so the row carries the effective
factor its contribution divided by its quantity – see
'Method.Mapping.regionalizedContributionsCrossDB'.
-}
topContributorRows :: (BiosphereFlow -> Maybe Text) -> Double -> [Ranked FlowContribution] -> [FlowContributionEntry]
topContributorRows matchKind score ranked =
    [ FlowContributionEntry
        { fcoFlowName = bfName f
        , fcoContribution = c
        , fcoSharePct = if score /= 0 then c / score * 100 else 0
        , fcoAbsoluteSharePct = absolute
        , fcoCumulativeSharePct = cumulative
        , fcoFlowId = UUID.toText (bfId f)
        , fcoCategory = bfCompartmentName f
        , fcoCompartment = bfCompartmentSub f
        , fcoCfValue = cfVal
        , fcoMatchKind = matchKind f
        }
    | Ranked{rkRow = FlowContribution{fcFlow = f, fcFactor = cfVal, fcContribution = c}, rkAbsolutePercent = absolute, rkCumulativePercent = cumulative} <- ranked
    ]

-- | The rows of a list of flows gathered by substance, ranked and cut by 'rankRows'.
substanceRows :: Double -> [Ranked SubstanceContribution] -> [SubstanceContributionEntry]
substanceRows score ranked =
    [ SubstanceContributionEntry
        { sceName = scName s
        , sceContribution = scContribution s
        , sceSharePct = if score /= 0 then scContribution s / score * 100 else 0
        , sceAbsoluteSharePct = absolute
        , sceCumulativeSharePct = cumulative
        , sceCategory = maybe "" mediumText (scMedium s)
        , sceCompartments = substanceCompartments s
        , sceFlowIds = substanceFlowIds s
        }
    | Ranked{rkRow = s, rkAbsolutePercent = absolute, rkCumulativePercent = cumulative} <- ranked
    ]

{- | Batch fast path: scores via 'batchedScoresFor', then build LCIAResult
records straight from the precomputed contexts. Skips the per-pid
'mapConcurrently' over methods entirely. When 'topFlows' is 0
(the default) 'lrTopContributors' is left empty and the contribution
walk is skipped; when >0, asks 'Impact.contributionsOf' per method, which
reads the rows by the path that scored the method.
-}
buildLCIABatchResultCached ::
    DatabaseManager ->
    Text ->
    DM.CollectionName ->
    Database ->
    ProcessId ->
    Activity ->
    MethodCollection ->
    CheckedSolution ->
    [MethodCtx] ->
    Int ->
    IO (Either Text LCIABatchResult)
buildLCIABatchResultCached dbManager dbName collectionName db actPid activity collection sol ctxs topFlows = do
    let index = legacyIndex (mcScoringSets collection)
        functionalUnit = Service.functionalUnitIn db activity
        methods = map mctxMethod ctxs
        inventory = SharedSolver.csInventory (checkedSolution sol)
        cutoffs = checkedCutoffs sol
    scoreMap <- batchedScoresFor dbManager dbName collectionName db sol methods
    -- Split once: the licences divide the solution, not each method's score.
    ls <- Impact.licencedSolution dbManager SeeDetailedScores sol
    (mFlows, _) <- DM.getMergedFlowMetadata dbManager dbName
    warnUnknownInventoryFlows ("LCIA batch pid=" <> T.pack (show actPid)) mFlows inventory
    let mkResultIO ctx = do
            let method = mctxMethod ctx
            case resolveBatchedScore method scoreMap of
                Left err -> pure (Left (err <> " (pid=" <> T.pack (show actPid) <> ")"))
                Right score -> do
                    tables <- DM.mapMethodToTablesCached dbManager dbName collectionName db method
                    rowsE <- licencedTopFlows dbManager collectionName method tables ls score (FirstRows topFlows)
                    pure (fmap (mkResultForScore ctx method score) rowsE)
        mkResultForScore ctx method score TopFlows{tfRows = topContributors, tfWithheld = withheld} =
            enrichWithNW index $
                LCIAResult
                    { lrMethodId = methodId method
                    , lrMethodName = methodName method
                    , lrCategory = methodCategory method
                    , lrDamageCategory = methodCategory method
                    , lrScore = score
                    , lrUnit = methodUnit method
                    , lrNormalizedScore = Nothing
                    , lrWeightedScore = Nothing
                    , lrMappedFlows = mctxMappedFlows ctx
                    , lrFunctionalUnit = functionalUnit
                    , lrTopContributors = topContributors
                    , lrWithheld = Nothing
                    , lrWithheldDatabases = withheld
                    , lrCutoffInputs = cutoffShown cutoffs
                    , lrWithheldCutoffs = cutoffWithheld cutoffs
                    , lrExchangeContributions = []
                    , lrProbableMisses = Nothing
                    , lrBasis = Nothing
                    }
    resultsE <- sequence <$> traverse mkResultIO ctxs
    case resultsE of
        Left err -> pure (Left err)
        Right results -> do
            let rawScoreMap = rawScoreMapByName results
            evaluated <- computeAllScoringSets (mcScoringSets collection) rawScoreMap
            licence <- fromMaybe LicenceUnstated <$> DM.databaseLicence dbManager dbName
            pure (Right (Service.withholdBatch dbName licence (mkLCIABatchResult functionalUnit results evaluated (mcScoringSets collection) (Service.buildCutoffWaste db activity) cutoffs)))

-- | Whether a score also says what each line of the activity adds to it.
data ScoreLines = WithoutLines | WithLines
    deriving (Eq, Show)

-- | What a panel request asks beyond the process and the collection.
data PanelAsk = PanelAsk
    { paSubstitutions :: Maybe SubstitutionRequest
    , paLongTerm :: LongTermMode
    , paLines :: ScoreLines
    , paTopFlows :: Maybe Int
    -- ^ How many top contributing flows each category lists; 5 when not asked, or the instance's cap when lower
    }

{- | Top-level LCIA batch entry point – AppM-returning. Used by the Servant
routes (via thin where-aliases) and by API.BatchImpacts.
-}
activityLCIABatchH ::
    Text ->
    Text ->
    DM.CollectionName ->
    PanelAsk ->
    AppM LCIABatchResult
activityLCIABatchH dbName processIdText collectionName PanelAsk{paSubstitutions = mSub, paLongTerm = ltMode, paLines = scoreLines, paTopFlows = topFlowsParam} = do
    -- Before any lookup, as for a batch: a request this instance will not run
    -- gets the same answer whether or not its names resolve.
    hosting <- asks aeHostingConfig
    forM_ (Config.scoringRefusal hosting 1 topFlowsParam) $ \msg ->
        throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 msg)}
    dbManager <- asks aeDbManager
    when (scoreLines == WithLines && not (all (null . srSubstitutions) mSub)) $
        badRequest "What each line adds to the score is given without swaps: a swapped supplier answers no line of the process."
    withRequestDatabase dbName mSub $ \db sharedSolver -> do
        (actProcessId, activity) <- resolveOrThrow db processIdText
        let functionalUnit = Service.functionalUnitIn db activity
        (methods, scoringSets) <- loadCollection collectionName
        t0 <- liftIO getCurrentTime
        sol <- crossDBSolutionFor dbName db sharedSolver actProcessId mSub >>= liftIO . Impact.withLongTermPolicy dbManager ltMode
        t1 <- liftIO getCurrentTime
        let inventory = SharedSolver.csInventory sol
            !invSize = M.size inventory
        when (isNothing mSub) $
            liftIO $ do
                reportProgress Info $
                    "[LCIA batch] " <> T.unpack (DM.unCollectionName collectionName) <> " for " <> T.unpack (activityName activity)
                reportProgress Info $
                    "  Inventory: "
                        <> show invSize
                        <> " flows ("
                        <> showFFloat (Just 2) (realToFrac (diffUTCTime t1 t0) :: Double) ""
                        <> "s)"
                when (invSize == 0) $
                    reportProgress Info "  WARNING: inventory is empty – check matrix computation"
                when (invSize > 0 && invSize <= 5) $
                    reportProgress Info $
                        "  Inventory UUIDs: " <> intercalate ", " (map UUID.toString $ M.keys inventory)
        checkedSol <- checkedFor (activityName activity) SeeDetailedScores sol
        let cutoffs = checkedCutoffs checkedSol
        scoreMap <- liftIO $ batchedScoresFor dbManager dbName collectionName db checkedSol methods
        ls <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores checkedSol)
        rawResultsE <-
            liftIO $
                mapConcurrently
                    (\m -> computeCategoryResult dbManager dbName collectionName db ls functionalUnit (max 0 (fromMaybe (maybe 5 (min 5) (Config.hcMaxTopFlows =<< hosting)) topFlowsParam)) (Just (resolveBatchedScore m scoreMap)) m)
                    methods
        rawResults <- either scoringError pure (sequence rawResultsE)
        licence <- DBHandlers.servedLicence dbName
        lines' <-
            if scoreLines == WithLines && all (granted licence) [SeeDetailedScores, ReadInventory]
                then lineScores SupplierFrame{sfName = dbName, sfRootName = dbName, sfDatabase = db, sfSolver = sharedSolver, sfCollection = collectionName, sfMethods = methods, sfLongTerm = ltMode, sfRoot = sol} actProcessId
                else pure (map (const []) methods)
        let results = zipWith withLines lines' (map (enrichWithNW (legacyIndex scoringSets)) rawResults)
            rawScoreMap = rawScoreMapByName rawResults
        evaluated <- liftIO $ computeAllScoringSets scoringSets rawScoreMap
        when (isNothing mSub) $
            liftIO $ do
                t2 <- getCurrentTime
                mapM_ (logBatchCategory invSize) results
                reportProgress Info $
                    "  Total: "
                        <> show (length results)
                        <> " categories ("
                        <> showFFloat (Just 2) (realToFrac (diffUTCTime t2 t0) :: Double) ""
                        <> "s)"
                forM_ (M.toList (scoresOf (scComputed evaluated))) $ \(name, scores) ->
                    reportProgress Info $
                        "  Scoring '"
                            <> T.unpack name
                            <> "': "
                            <> intercalate ", " [T.unpack k <> "=" <> showFFloat (Just 6) v "" | (k, v) <- M.toList scores]
        basis <- liftIO (activityBasis dbManager collectionName sol mSub)
        pure (Service.withholdBatch dbName licence (mkLCIABatchResult functionalUnit results evaluated scoringSets (Service.buildCutoffWaste db activity) cutoffs)){lbrBasis = Just basis}

{- | What each line of a process adds to each method's score, by method, each
line by its position. One more unit of the process's product puts each line's
amount in, divided by the reference amount and signed as the demand is; a
supplier's line is scored as one more unit of that supplier, an emission by the
method's factor on it. A link that answers no line has no position to give, so
this refuses a process that holds one, where 'linePlaces' places it.
-}
lineScores :: SupplierFrame -> ProcessId -> AppM [[(Int, Double)]]
lineScores frame@SupplierFrame{sfMethods = methods} process = do
    places <- linePlaces <$> lineWeights frame process
    rows <- either unprocessable pure (traverse atLine (M.toList places))
    pure (foldr (\(n, cs) -> zipWith (:) (map (n,) cs)) (map (const []) methods) rows)
  where
    atLine :: (LinePlace, [Double]) -> Either Text (Int, [Double])
    atLine = \case
        (AtLine n, scores) -> Right (n, scores)
        (LinkOnly _, _) -> Left "A link to another database answers no line of the process."

-- | Where a share of a score is put: at a line of the process, or, for a link that answers no line, at its supplier.
data LinePlace = AtLine !Int | LinkOnly !RM.Supplier
    deriving (Eq, Ord, Show)

{- | What each place of a process adds to each method's score. Every line is a place, and a link that answers none is placed as its
supplier, so that the places add up to the score.
-}
linePlaces :: [LineWeight] -> M.Map LinePlace [Double]
linePlaces lines' = M.fromListWith (zipWith (+)) [(lwPlace l, map (* lwAmount l) (lwWeights l)) | l <- lines']

-- | A line of a process as its score reads it.
data LineWeight = LineWeight
    { lwPlace :: LinePlace
    , lwAmount :: Double
    -- ^ Its stored amount per unit of the process's product, signed as the demand is
    , lwWeights :: [Double]
    -- ^ What one unit of it adds to each method's score
    }

-- | The lines of a process, each weighed as the frame scores it.
lineWeights :: SupplierFrame -> ProcessId -> AppM [LineWeight]
lineWeights frame@SupplierFrame{sfDatabase = db, sfMethods = methods} process = do
    unitCfg <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    column <- either unprocessable pure (RM.column unitCfg db process >>= emissionsOnLines)
    factorsAt <- emissionFactors frame
    -- A line of zero adds nothing whatever its supplier gives, so its supplier is neither solved nor checked.
    let (zeroLines, lines') = partition ((== 0) . RM.entryStored . snd) (RM.columnTechnosphere column)
        nothingAdded = M.fromList [(s, SupplierAnswer 1 (map (const 0) methods) []) | (s, _) <- zeroLines]
    answered <- supplierAnswers frame [] (S.toList (S.fromList (map fst lines')))
    let perUnit = Matrix.referenceSign db process / Matrix.activityNormalizationFactor db process
    pure (weighedLines perUnit column (M.fromList answered `M.union` nothingAdded) (`factorsAt` process))

{- | The column, or why a share of its score would have no place: an emission
is placed at its line, and has no supplier to stand for it. 'RM.column' gives
each a line, so this refuses what it would otherwise drop.
-}
emissionsOnLines :: RM.Column -> Either Text RM.Column
emissionsOnLines column
    | any (isNothing . RM.entryLine . snd) (RM.columnBiosphere column) = Left "An emission of the process has no line."
    | otherwise = Right column

{- | Each line of a column: its stored amount times @perUnit@, weighed by what
one unit of it adds to the column times the score of one unit of what it
feeds. A line whose supplier no loaded database holds is left out.
-}
weighedLines :: Double -> RM.Column -> M.Map RM.Supplier SupplierAnswer -> (Int32 -> [Double]) -> [LineWeight]
weighedLines perUnit column answers factorsOf = technosphere <> biosphere
  where
    technosphere = [weighed (maybe (LinkOnly s) AtLine (RM.entryLine e)) e (map (* saConversion a) (saScores a)) | (s, e) <- RM.columnTechnosphere column, Just a <- [M.lookup s answers]]
    -- The emissions' lines are checked by 'emissionsOnLines'.
    biosphere = [weighed (AtLine n) e (factorsOf row) | (row, e) <- RM.columnBiosphere column, Just n <- [RM.entryLine e]]

    weighed :: LinePlace -> RM.Entry -> [Double] -> LineWeight
    weighed place e perAmount = LineWeight place (perUnit * RM.entryStored e) (map (* RM.entryFactor e) perAmount)

-- | A score with what each line adds to it, largest first.
withLines :: [(Int, Double)] -> LCIAResult -> LCIAResult
withLines lines' result =
    result
        { lrExchangeContributions =
            sortOn
                (Down . abs . ecContribution)
                [ExchangeContribution{ecPosition = n, ecContribution = c, ecSharePct = if lrScore result /= 0 then c / lrScore result * 100 else 0} | (n, c) <- lines']
        }

{- | Why two processes' scores differ for one impact category, split onto their
lines; with a pair to open, why two of their suppliers' scores differ, weighed
on the two roots' paths. Each root is solved as the batch route solves it, so
the two ends are the scores a batch gives.
-}
scoreDifferenceH :: Text -> Text -> DifferenceAsk -> AppM SD.ScoreDifference
scoreDifferenceH dbName processIdText ask = do
    toOpen <- either badRequest pure (pairToOpen (daOpen ask))
    -- A limit under one lists no part (a negative one is no count): the whole gap would sit in 'others'.
    when (maybe False (< 1) (daLimit ask)) (badRequest "limit must be one or more")
    let otherDb = fromMaybe dbName (daOtherDatabase ask)
        opened = maybe (Compare.Sides Nothing Nothing) (fmap Just) toOpen
        roots =
            Compare.Sides
                LevelAsk{laRoot = Diff.ProcessAt dbName processIdText, laOpened = Compare.baseSide opened}
                LevelAsk{laRoot = Diff.ProcessAt otherDb (daOtherProcess ask), laOpened = Compare.otherSide opened}
    counted Scoring dbName (ProcessKey processIdText) . counted Scoring otherDb (ProcessKey (daOtherProcess ask)) $ do
        refuseScoringTotal (daCollection ask) (daCategory ask)
        (collectionName, method) <- loadMethodByUUID (daCollection ask) (daCategory ask)
        resolved <- traverse (\r -> (r,) <$> levelProcess r) roots
        unitCfg <- liftIO . getMergedUnitConfig =<< asks aeDbManager
        -- Before any solve: two processes with no common basis have no gap to split.
        scale <- either unprocessable pure (commonBasis unitCfg (fmap (uncurry levelName) resolved) (fmap snd resolved))
        levels <- traverse (uncurry (levelAt collectionName method (daLongTerm ask))) resolved
        sides <- traverse (uncurry sideAt) (Compare.Sides (1, Compare.baseSide levels) (scale, Compare.otherSide levels))
        scaleOf <- supplierScales unitCfg sides
        let ends = Diff.Ends (lvEnd (Compare.baseSide levels)) (scale * lvEnd (Compare.otherSide levels)) scale
        pure (differenceAnswer collectionName method levels (Diff.summarise (fromMaybe 20 (daLimit ask)) ends (Diff.explain scaleOf sides)))
  where
    levelName :: LevelAsk -> Compare.ProcessIn -> Text
    levelName level p = activityName (Compare.inActivity p) <> " in " <> Diff.paDatabase (splitProcess level)

-- | The score-difference route's query, its two required parameters checked.
getScoreDifference :: Text -> Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Bool -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> AppM SD.ScoreDifference
getScoreDifference dbName processIdText mOtherProcess mOtherDb mCollection mCategory mLimit mExcludeLT mOpenDb mOpenProcess mOtherOpenDb mOtherOpenProcess = do
    otherProcess <- requiredQuery "other_process_id" mOtherProcess
    category <- requiredQuery "method" mCategory
    scoreDifferenceH
        dbName
        processIdText
        DifferenceAsk
            { daOtherProcess = otherProcess
            , daOtherDatabase = mOtherDb
            , daCollection = mCollection
            , daCategory = category
            , daLimit = mLimit
            , daLongTerm = longTermModeFromExclude (fromMaybe False mExcludeLT)
            , daOpen = Compare.Sides (OpenAsk mOpenDb mOpenProcess) (OpenAsk mOtherOpenDb mOtherOpenProcess)
            }

-- | What a score difference is asked besides its base process.
data DifferenceAsk = DifferenceAsk
    { daOtherProcess :: Text
    , daOtherDatabase :: Maybe Text
    -- ^ The base's database when not given
    , daCollection :: Maybe Text
    , daCategory :: Text
    -- ^ The impact category, by id
    , daLimit :: Maybe Int
    , daLongTerm :: LongTermMode
    , daOpen :: Compare.Sides OpenAsk
    }

-- | One side of the pair to open, as asked: each half may be missing, which the route refuses.
data OpenAsk = OpenAsk {oaDatabase :: Maybe Text, oaProcessId :: Maybe Text}

-- | A root, and the supplier on its path to open, if any.
data LevelAsk = LevelAsk {laRoot :: Diff.ProcessAt, laOpened :: Maybe Diff.ProcessAt}

-- | The process whose lines a level splits: the opened one, else the root.
splitProcess :: LevelAsk -> Diff.ProcessAt
splitProcess level = fromMaybe (laRoot level) (laOpened level)

{- | What a score per one unit of the other's reference product is multiplied
by to be per one unit of the base's, or why the two have no common basis. Each
process is read alone first, so that a refusal about one names that one.
-}
commonBasis :: UnitConfig -> Compare.Sides Text -> Compare.Sides Compare.ProcessIn -> Either Text Double
commonBasis units names processes = do
    traverse_ (\(name, p) -> refusedFor [name] (Compare.perBaseUnit units (Compare.Sides p p))) (zip (toList names) (toList processes))
    refusedFor (toList names) (Compare.perBaseUnit units processes)
  where
    refusedFor :: [Text] -> Either PairRefusal Double -> Either Text Double
    refusedFor named = first (\refusal -> "The two scores have no common basis: for " <> T.intercalate " and " named <> ", " <> Compare.pairRefusalSentence refusal <> ".")

requiredQuery :: Text -> Maybe a -> AppM a
requiredQuery name = maybe (badRequest ("Missing required '" <> name <> "' query parameter")) pure

-- | The pair to open, named on both sides or on neither.
pairToOpen :: Compare.Sides OpenAsk -> Either Text (Maybe (Compare.Sides Diff.ProcessAt))
pairToOpen ask
    | all (\o -> isNothing (oaDatabase o) && isNothing (oaProcessId o)) ask = Right Nothing
    | otherwise = maybe (Left "Name the pair to open on both sides, or neither.") (Right . Just) (traverse named ask)
  where
    named :: OpenAsk -> Maybe Diff.ProcessAt
    named o = Diff.ProcessAt <$> oaDatabase o <*> oaProcessId o

{- | A scoring set's total, named where an impact category is asked, in the
collection asked or in any loaded one: refused before the name is read as an id.
-}
refuseScoringTotal :: Maybe Text -> Text -> AppM ()
refuseScoringTotal mCollection category = do
    loaded <- liftIO . readTVarIO . dmLoadedMethods =<< asks aeDbManager
    when (namesScoringTotal mCollection category loaded) $
        badRequest "The difference is split for one impact category; a scoring set's total is not split."

-- | Whether this is the name of a scoring set, or of one of its scores, in the collection asked or in any.
namesScoringTotal :: Maybe Text -> Text -> M.Map Text MethodCollection -> Bool
namesScoringTotal mCollection named loaded = any isIts (concatMap mcScoringSets scope)
  where
    scope :: [MethodCollection]
    scope = maybe (M.elems loaded) (\c -> toList (M.lookup c loaded)) mCollection
    isIts :: ScoringSet -> Bool
    isIts s = ssName s == named || M.member named (ssScores s)

-- | Whether a root's solution reaches a database, so its lines can be weighed on the root's path.
reaches :: SharedSolver.CrossDBSolution -> Text -> Bool
reaches sol database = database `elem` map reachedName (NE.toList (SharedSolver.csScalings sol))

{- | One side of a level: the process whose lines are split, read in its own
database on its root's path, and its end, its score for one unit of its
reference product.
-}
data Level = Level
    { lvFrame :: SupplierFrame
    , lvProcess :: Compare.ProcessIn
    , lvEnd :: Double
    }

{- | A root, or the supplier opened on its path. The root's end is the score a
batch gives it; an opened supplier's is the score of one more unit of it on the
root's path, signed as a demand.
-}
levelAt :: DM.CollectionName -> Method -> LongTermMode -> LevelAsk -> Compare.ProcessIn -> AppM Level
levelAt collectionName method ltMode LevelAsk{laRoot = Diff.ProcessAt rootName rootText, laOpened = toOpen} process = do
    dbManager <- asks aeDbManager
    (db, solver) <- requireDatabaseByName rootName
    (root, activity) <- resolveOrThrow db rootText
    sol <- crossDBSolutionFor rootName db solver root Nothing >>= liftIO . Impact.withLongTermPolicy dbManager ltMode
    checked <- checkedFor (activityName activity) SeeDetailedScores sol
    let frame = SupplierFrame{sfName = rootName, sfRootName = rootName, sfDatabase = db, sfSolver = solver, sfCollection = collectionName, sfMethods = [method], sfLongTerm = ltMode, sfRoot = sol}
    case toOpen of
        Nothing -> Level frame process <$> (oneScore =<< methodScores frame checked)
        Just (Diff.ProcessAt openedName _) -> do
            unless (reaches sol openedName) $
                unprocessable (openedName <> " is not on the path of " <> activityName activity <> " in " <> rootName <> ".")
            (openedDb, openedSolver) <- requireDatabaseByName openedName
            let moved = frame{sfName = openedName, sfDatabase = openedDb, sfSolver = openedSolver}
                opened = Compare.inProcessId process
            answered <- supplierAnswers moved [] [RM.Within opened]
            score <- oneScore (concatMap (saScores . snd) answered)
            pure (Level moved process (Matrix.referenceSign openedDb opened * score))

-- | The process whose lines a level splits: the opened one, else the root, resolved as a score resolves it.
levelProcess :: LevelAsk -> AppM Compare.ProcessIn
levelProcess level = do
    let Diff.ProcessAt name text = splitProcess level
    (db, _) <- requireDatabaseByName name
    _ <- resolveOrThrow db text
    either throwServiceError pure (Compare.resolveProcess db text)

-- | The one score of a frame that holds one method.
oneScore :: [Double] -> AppM Double
oneScore = \case
    [score] -> pure score
    -- A frame of one method, asked for one process, answers one score: another count is a broken invariant, not the request's fault.
    scores -> scoringError ("One score was expected for one impact category, not " <> T.pack (show (length scores)) <> ".")

-- | A side whose lines its database's licence shows, or its end alone. @scale@ puts it per one unit of the base's reference product.
sideAt :: Double -> Level -> AppM Diff.Side
sideAt scale level = do
    licence <- DBHandlers.servedLicence (sfName (lvFrame level))
    if all (granted licence) [SeeDetailedScores, ReadInventory]
        then Diff.Shown <$> sideLines scale level
        else pure (Diff.Withheld (sfName (lvFrame level)) (scale * lvEnd level))

{- | The lines of a level's process, their contributions and suppliers. A link
that answers no line keeps its stored amount, though 'linePlaces' leaves out
one whose supplier no loaded database holds.
-}
sideLines :: Double -> Level -> AppM Diff.SideLines
sideLines scale Level{lvFrame = frame, lvProcess = p} = do
    unitCfg <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    column <- either unprocessable pure (RM.column unitCfg db process)
    weighed <- lineWeights frame process
    let places = linePlaces weighed
    held <- M.fromList . catMaybes <$> traverse (\s -> fmap (s,) <$> supplierHeld unitCfg db s) (nubOrd (map fst (RM.columnTechnosphere column)))
    links <- either unprocessable pure (linkOnlyLines (sfName frame) db held places column)
    pure
        Diff.SideLines
            { Diff.slGroups = Compare.linesOf p
            , -- One method in the frame, so one score per place.
              Diff.slContributionAt = M.fromList [(n, scale * sum scores) | (AtLine n, scores) <- M.toList places]
            , Diff.slSupplierAt = M.fromList [(n, Diff.Drawn (supplierAt (sfName frame) db s) (RM.entryFactor e * heWorth h)) | (s, e) <- RM.columnTechnosphere column, Just n <- [RM.entryLine e], Just h <- [M.lookup s held]]
            , -- One method in the frame, so one weight per line.
              Diff.slWeightsAt = M.fromListWith (<>) [(n, [sum (lwWeights l)]) | l <- weighed, AtLine n <- [lwPlace l]]
            , Diff.slLinkOnly = M.map (\l -> l{Diff.llContribution = scale * Diff.llContribution l}) links
            , Diff.slPerUnit = scale * Matrix.referenceSign db process / Matrix.activityNormalizationFactor db process
            }
  where
    db :: Database
    db = Compare.inDatabase p
    process :: ProcessId
    process = Compare.inProcessId p

-- | A supplier as a process of a loaded database.
supplierAt :: Text -> Database -> RM.Supplier -> Diff.ProcessAt
supplierAt levelName db s = Diff.ProcessAt (supplierDatabase levelName s) (supplierText db s)

-- | A supplier a loaded database holds.
data Held = Held
    { heWorth :: Double
    -- ^ What one unit of a line drawn on it is worth in its end, before the line's own factor
    , heName :: Text
    }

{- | A supplier as a loaded database holds it; nothing when none does, as
'supplierAnswers' leaves it out.
-}
supplierHeld :: UnitConfig -> Database -> RM.Supplier -> AppM (Maybe Held)
supplierHeld unitCfg db = \case
    RM.Within p -> pure (Just (Held (Matrix.referenceSign db p) (activityName (dbActivities db V.! fromIntegral p))))
    RM.Elsewhere name key unit -> do
        depLookup <- asks (DM.mkDepSolverLookup . aeDbManager)
        liftIO (depLookup name) >>= \case
            Nothing -> pure Nothing
            Just (depDb, _) -> do
                found <- either unprocessable pure (Matrix.inSupplierUnit unitCfg name depDb (uncurry ProcessRef key) (StatedAmount unit 1))
                pure ((\(p, conversion) -> Held (conversion * Matrix.referenceSign depDb p) (activityName (dbActivities depDb V.! fromIntegral p))) <$> found)

{- | The links of a column that answer no line, by their supplier: the amount
'RM.column' stores, and the contribution 'linePlaces' gives, 0 when it leaves
the link out. Two links to one supplier in two units are refused: neither unit
reads as the other's.
-}
linkOnlyLines :: Text -> Database -> M.Map RM.Supplier Held -> M.Map LinePlace [Double] -> RM.Column -> Either Text (M.Map Diff.ProcessAt Diff.LinkOnlyLine)
linkOnlyLines levelName db held places column =
    traverse singleLink (M.fromListWith (<>) [(supplierAt levelName db s, [lineOf s es]) | (s, es) <- M.toList bySupplier])
  where
    bySupplier :: M.Map RM.Supplier [RM.Entry]
    bySupplier = M.fromListWith (<>) [(s, [e]) | (s, e) <- RM.columnTechnosphere column, isNothing (RM.entryLine e)]

    lineOf :: RM.Supplier -> [RM.Entry] -> Diff.LinkOnlyLine
    lineOf s es =
        Diff.LinkOnlyLine
            { Diff.llName = maybe (supplierText db s) heName (M.lookup s held)
            , Diff.llUnit = statedUnit s
            , Diff.llStored = sum (map RM.entryStored es)
            , Diff.llContribution = maybe 0 sum (M.lookup (LinkOnly s) places)
            }

    statedUnit :: RM.Supplier -> Text
    statedUnit = \case
        RM.Within p -> activityUnit (dbActivities db V.! fromIntegral p)
        RM.Elsewhere _ _ unit -> unit

    singleLink :: [Diff.LinkOnlyLine] -> Either Text Diff.LinkOnlyLine
    singleLink = \case
        [l] -> Right l
        _ -> Left "Two links to one supplier, in two units, answer no line of the process."

{- | Whether two suppliers have a common basis, and at what scale, each read in
its own database; nothing when either is not loaded.
-}
supplierScales :: UnitConfig -> Compare.Sides Diff.Side -> AppM (Compare.Sides Diff.ProcessAt -> Maybe Double)
supplierScales unitCfg sides = do
    dbManager <- asks aeDbManager
    let suppliers = nubOrd [Diff.dnSupplier d | Diff.Shown l <- toList sides, d <- M.elems (Diff.slSupplierAt l)]
    resolved <- liftIO (M.fromList . catMaybes <$> traverse (resolvedIn dbManager) suppliers)
    pure (traverse (`M.lookup` resolved) >=> either (const Nothing) Just . Compare.perBaseUnit unitCfg)
  where
    resolvedIn :: DatabaseManager -> Diff.ProcessAt -> IO (Maybe (Diff.ProcessAt, Compare.ProcessIn))
    resolvedIn dbManager at = do
        loaded <- getDatabase dbManager (Diff.paDatabase at)
        pure ((at,) <$> (loaded >>= \l -> either (const Nothing) Just (Compare.resolveProcess (ldDatabase l) (Diff.paProcessId at))))

-- | The answer, from the two levels and the summary of their parts.
differenceAnswer :: DM.CollectionName -> Method -> Compare.Sides Level -> Diff.Summary -> SD.ScoreDifference
differenceAnswer collectionName method levels summary =
    SD.ScoreDifference
        { SD.sdMethod = SD.DifferenceMethod (methodId method) (methodName method) (methodUnit method)
        , SD.sdCollection = DM.unCollectionName collectionName
        , SD.sdBase = endOf (Diff.enBase ends) (Compare.baseSide levels)
        , SD.sdOther = endOf (Diff.enOther ends) (Compare.otherSide levels)
        , SD.sdScale = Diff.enScale ends
        , SD.sdGap = Diff.suGap summary
        , SD.sdSum = Diff.suSum summary
        , SD.sdRest = Diff.suRest summary
        , SD.sdParts = map partAnswer (Diff.suParts summary)
        , SD.sdOthers = (\o -> SD.OtherParts (Diff.otCount o) (Diff.otContribution o)) <$> Diff.suOthers summary
        }
  where
    ends :: Diff.Ends
    ends = Diff.suEnds summary
    endOf :: Double -> Level -> SD.DifferenceEnd
    endOf score Level{lvFrame = frame, lvProcess = p} =
        SD.DifferenceEnd (sfName frame) (processIdToText (Compare.inDatabase p) (Compare.inProcessId p)) (activityName (Compare.inActivity p)) (activityUnit (Compare.inActivity p)) score

partAnswer :: Diff.Part -> SD.DifferencePart
partAnswer (Diff.Part name body) = case body of
    Diff.Added amounts c -> plain SD.Added (Compare.Sides 0 c) (Compare.Sides Nothing (soleAmount amounts))
    Diff.Removed amounts c -> plain SD.Removed (Compare.Sides c 0) (Compare.Sides (soleAmount amounts) Nothing)
    Diff.SplitPart (Diff.TechSplit k toOpen) -> (split k){SD.dpOpen = openingAnswer <$> toOpen}
    Diff.SplitPart (Diff.EmissionSplit k) -> split k
    Diff.Unsplit amounts contributions reason -> (plain SD.Unsplit contributions (fmap soleAmount amounts)){SD.dpReason = Just (unsplitSentence reason)}
    Diff.WithheldPart database contributions -> (plain SD.Withheld contributions (Compare.Sides Nothing Nothing)){SD.dpDatabase = Just database}
  where
    plain :: SD.PartKind -> Compare.Sides Double -> Compare.Sides (Maybe Quantity) -> SD.DifferencePart
    plain kind (Compare.Sides c0 c1) (Compare.Sides q0 q1) = SD.DifferencePart (lineAnswer name) kind (SD.PartContributions c0 c1) (SD.PartAmounts q0 q1) Nothing Nothing Nothing Nothing Nothing
    split :: Diff.Core -> SD.DifferencePart
    split k =
        (plain SD.Split (Diff.coreContributions k) (fmap (Just . (`Quantity` Diff.coreUnit k)) (Diff.coreAmounts k)))
            { SD.dpAmountPart = Just (Diff.amountPart k)
            , SD.dpSupplierPart = Just (Diff.supplierPart k)
            }
    soleAmount :: M.Map Text Double -> Maybe Quantity
    soleAmount amounts = case M.toList amounts of
        [(unit, amount)] -> Just (Quantity amount unit)
        _ -> Nothing
    openingAnswer :: Diff.Opening -> SD.PartOpening
    openingAnswer (Diff.Opening (Compare.Sides b o) factor) = SD.PartOpening (opened b) (opened o) factor
    opened :: Diff.ProcessAt -> SD.OpenedProcess
    opened (Diff.ProcessAt database process) = SD.OpenedProcess database process

lineAnswer :: Diff.LineName -> SD.PartLine
lineAnswer = \case
    Diff.OnLine flowName compartment role -> SD.OnFlow flowName compartment role
    Diff.OnLink supplier -> SD.OnSupplier supplier
    Diff.WholeSide database -> SD.OnSide database

unsplitSentence :: Diff.UnsplitReason -> Text
unsplitSentence = \case
    Diff.SeveralSuppliers -> "A side draws the line on more than one supplier."
    Diff.SeveralUnits base other -> "A side writes the line in several units: " <> T.intercalate ", " base <> " against " <> T.intercalate ", " other <> "."
    Diff.DifferentUnits base other -> "The base writes the line in " <> base <> ", the other in " <> other <> "."
    Diff.ZeroAmount -> "The line's amount is zero on one side."

{- | Everything one target of a batch needs and no target changes: the database
being scored, the collection scoring it, and the per-method contexts prepared
once for the whole request.
-}
data BatchScope = BatchScope
    { bsDbName :: !Text
    , bsDb :: !Database
    , bsSolver :: !SharedSolver
    , bsCollectionName :: !DM.CollectionName
    , bsCollection :: !MethodCollection
    , bsContexts :: ![MethodCtx]
    , bsTopFlows :: !Int
    , bsLongTerm :: !LongTermMode
    , bsParameterSet :: !(Maybe Int)
    -- ^ The position of the parameter set the database is read at, when the request gave sets
    }

{- | One activity a batch asks about: the id as the caller wrote it, the id it
resolved to, and the activity that id names.
-}
data BatchTarget = BatchTarget
    { btRequestedId :: !Text
    , btProcessId :: !ProcessId
    , btActivity :: !Activity
    }

-- | Why a target of a batch got no score: the solver has no answer for it, or its chain is refused.
data Unscored = Unsolved UnsolvableEntry | Refused RefusedEntry
    deriving (Generic)

instance NFData Unscored

-- | The process ids of a request: the processes they name, and those that name none, by why.
data Resolved = Resolved
    { rsTargets :: [BatchTarget]
    , rsNotFound :: [Text]
    , rsUnscorable :: [Text]
    , rsInvalid :: [Text]
    -- ^ Unusable as sent
    }

resolveTargets :: Database -> [Text] -> Resolved
resolveTargets db pids =
    Resolved
        { rsTargets = [BatchTarget pidText pidNum act | (pidText, Right (pidNum, act)) <- resolved]
        , rsNotFound = [pidText | (pidText, Left (Service.ActivityNotFound _)) <- resolved]
        , rsUnscorable = [pidText | (pidText, Left (Service.NotScorable _)) <- resolved]
        , -- An under-specified id is unusable as sent, like a malformed one, and
          -- belongs in a bucket rather than in neither.
          rsInvalid =
            [ pidText
            | (pidText, Left err) <- resolved
            , case err of
                Service.InvalidProcessId _ -> True
                Service.AmbiguousActivity _ -> True
                Service.InvalidUUID _ -> False
                Service.ActivityNotFound _ -> False
                Service.FlowNotFound _ -> False
                Service.NotScorable _ -> False
                Service.MatrixError _ -> False
                Service.Withheld _ -> False
                Service.ParameterRefused _ -> False
                Service.NoSuchLine _ -> False
                Service.ChainRefused _ -> False
            ]
        }
  where
    resolved :: [(Text, Either Service.ServiceError (ProcessId, Activity))]
    resolved = [(pidText, Service.resolveScorable db pidText) | pidText <- pids]

-- | One target of a batch: not scored and why, or its entry, whose building can still fail.
type BatchRow = Either Unscored (Either Text BatchImpactsEntry)

{- | Score the targets of a batch, each one from its solve to its entry before
the next is started, as many at a time as the machine has cores. Each target
gives one row: refused when the solver has no answer for it, which refuses no
other, or else the entry, whose building can still fail on the tables of the
database and the method (see 'batchImpactsH').

A solution carries a dense scaling vector the width of the database beside its
inventory, hundreds of kilobytes for a database of any size, where the entry
built from it carries one number per method. Solving several targets before
building their entries holds that many solutions at once, long enough for the
collector to move them among the data it keeps: scoring a whole database then
stopped every few requests for a collection of everything the engine holds.
One target at a time, a request holds one solution per core whatever it asks
for, and a solution is gone before the collector has to keep it.
-}
scoreTargets :: BatchScope -> [BatchTarget] -> AppM [BatchRow]
scoreTargets scope targets = do
    dbManager <- asks aeDbManager
    unitCfg <- liftIO $ getMergedUnitConfig dbManager
    liftIO $ acrossCapabilities (rowOf dbManager unitCfg) targets
  where
    rowOf :: DatabaseManager -> UnitConfig -> BatchTarget -> IO BatchRow
    rowOf dbManager unitCfg target =
        SharedSolver.computeInventoryMatrixWithDepsCached unitCfg (DM.mkDepSolverLookup dbManager) (bsDb scope) (bsDbName scope) (bsSolver scope) (btProcessId target)
            >>= traverse (Impact.withLongTermPolicy dbManager (bsLongTerm scope))
            >>= either (fmap Left . evaluate . force . Unsolved . unsolved target) (checkedEntry dbManager target)

    -- Checked before anything is scored: a refused target costs no characterization.
    checkedEntry :: DatabaseManager -> BatchTarget -> SharedSolver.CrossDBSolution -> IO BatchRow
    checkedEntry dbManager target sol =
        Impact.checkSolution dbManager SeeDetailedScores sol
            >>= either (fmap Left . evaluate . force . Refused . refused target) (fmap Right . entryOf dbManager target)

    refused :: BatchTarget -> ChainRefusal -> RefusedEntry
    refused target refusal =
        RefusedEntry
            { reProcessId = btRequestedId target
            , reParameterSet = bsParameterSet scope
            , reCount = refusalCount refusal
            , reReason = chainRefusalSentence (activityName (btActivity target)) refusal
            }

    unsolved :: BatchTarget -> Text -> UnsolvableEntry
    unsolved target = UnsolvableEntry (btRequestedId target) (bsParameterSet scope)

    {- An entry is forced where it is built. Every field of it is lazy, and the
    score of a category is a closure over the solution's inventory, so an
    unforced entry holds on to its solution and the bound above buys nothing.
    A refused entry too: unforced, it holds the scope, and with it the
    database of its parameter set. -}
    entryOf :: DatabaseManager -> BatchTarget -> CheckedSolution -> IO (Either Text BatchImpactsEntry)
    entryOf dbManager target sol =
        evaluate . force . fmap (named target)
            =<< buildLCIABatchResultCached
                dbManager
                (bsDbName scope)
                (bsCollectionName scope)
                (bsDb scope)
                (btProcessId target)
                (btActivity target)
                (bsCollection scope)
                sol
                (bsContexts scope)
                (bsTopFlows scope)

    named :: BatchTarget -> LCIABatchResult -> BatchImpactsEntry
    named target impacts =
        BatchImpactsEntry
            { bieProcessId = btRequestedId target
            , bieActivityName = activityName (btActivity target)
            , bieProductAmount = Service.rpAmount <$> reference
            , bieProductUnit = Service.rpUnit <$> reference
            , bieParameterSet = bsParameterSet scope
            , bieImpacts = impacts
            }
      where
        reference :: Maybe Service.ReferenceProductInfo
        reference = Service.referenceProductOf (dbTechFlows (bsDb scope)) (dbUnits (bsDb scope)) (btActivity target)

{- | Top-level multi-activity batch impacts, each activity solved and
characterized on its own, as many at a time as there are cores. Used by the Servant POST routes and by
API.BatchImpacts. Given a method of the collection, only that one is scored:
characterization costs per method, so one category of a large database comes
back several times faster than the whole collection.
-}
batchImpactsH ::
    Text ->
    DM.CollectionName ->
    Maybe Text ->
    Maybe Int ->
    LongTermMode ->
    BatchImpactsRequest ->
    AppM BatchImpactsResponse
batchImpactsH dbName collectionName methodParam topFlowsParam ltMode req = do
    -- Before any lookup, like the read-only guard: a request this instance
    -- will not run gets the same answer whether or not its names resolve.
    hosting <- asks aeHostingConfig
    forM_ (Config.scoringRefusal hosting (length (birProcessIds req) * max 1 (length (birParameterSets req))) topFlowsParam) $ \msg ->
        throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 msg)}
    dbManager <- asks aeDbManager
    loaded@(db, sharedSolver) <- requireDatabaseByName dbName
    loadedCollections <- liftIO $ readTVarIO (dmLoadedMethods dbManager)
    whole <- case M.lookup (DM.unCollectionName collectionName) loadedCollections of
        Just mc -> pure mc
        Nothing ->
            throwError err404{errBody = collectionNotLoadedBody (DM.unCollectionName collectionName) (M.keys loadedCollections)}
    -- A scoring set read off one of its categories would be wrong without
    -- saying so, so a single method comes back without any.
    collection <- case methodParam of
        Nothing -> pure whole
        Just methodText -> do
            method <- loadMethodInCollection collectionName methodText
            pure whole{mcMethods = [method], mcScoringSets = []}
    let Resolved{rsTargets = valid, rsNotFound = notFound, rsUnscorable = unscorable, rsInvalid = invalid} = resolveTargets db (birProcessIds req)
    t0 <- liftIO getCurrentTime
    ctxs <- liftIO $ mapConcurrently (prepMethodCtx dbManager dbName collectionName db) (mcMethods collection)
    let scope =
            BatchScope
                { bsDbName = dbName
                , bsDb = db
                , bsSolver = sharedSolver
                , bsCollectionName = collectionName
                , bsCollection = collection
                , bsContexts = ctxs
                , bsTopFlows = max 0 (fromMaybe 0 topFlowsParam)
                , bsLongTerm = ltMode
                , bsParameterSet = Nothing
                }
        -- One set after another: a set's database lives while its rows are built, and no longer.
        atSet :: Int -> [ParameterValue] -> AppM [BatchRow]
        atSet i values =
            withValues (inSet i) dbName loaded values $ \db' solver' ->
                scoreTargets
                    scope{bsDb = db', bsSolver = solver', bsParameterSet = Just i}
                    [target{btActivity = dbActivities db' V.! fromIntegral (btProcessId target)} | target <- valid]
        inSet :: Int -> ServerError -> ServerError
        inSet i e = e{errBody = "parameter set " <> BSL.fromStrict (T.encodeUtf8 (T.pack (show i))) <> ": " <> errBody e}
    solved <- withScoringSlot dbManager $ case birParameterSets req of
        [] -> scoreTargets scope valid
        sets -> concat <$> zipWithM atSet [0 ..] sets
    let (unscored, entriesE) = partitionEithers solved
        unsolvable = [u | Unsolved u <- unscored]
        refusedChains = [r | Refused r <- unscored]
    -- All-or-nothing on purpose: an integrity error is a property of the
    -- (db, method) tables, not of one activity, so every entry would fail
    -- identically. Unresolvable pids stay per-entry (birNotFound/birInvalid),
    -- and so do those the solver has no answer for (birUnsolvable).
    entries <- either scoringError pure (sequence entriesE)
    t2 <- liftIO getCurrentTime
    -- No substitution in a batch: what it may read is the dependencies.
    basis <- liftIO (DM.databasesRead dbManager dbName >>= \names -> DM.scoreBasis dbManager names collectionName (DM.Asked [] (birParameterSets req)))
    liftIO $
        reportProgress Info $
            "[batch-impacts] "
                <> T.unpack dbName
                <> " / "
                <> T.unpack (DM.unCollectionName collectionName)
                <> ": "
                <> show (length valid)
                <> " activities"
                <> ( if null notFound && null invalid && null unscored
                        then ""
                        else
                            " ("
                                <> show (length notFound)
                                <> " not_found, "
                                <> show (length invalid)
                                <> " invalid, "
                                <> show (length unsolvable)
                                <> " unsolvable, "
                                <> show (length refusedChains)
                                <> " refused)"
                   )
                <> " – "
                <> showFFloat (Just 2) (realToFrac (diffUTCTime t2 t0) :: Double) ""
                <> "s"
    pure
        BatchImpactsResponse
            { birResults = entries
            , birNotFound = notFound
            , birInvalid = invalid
            , birUnscorable = unscorable
            , birUnsolvable = unsolvable
            , birRefused = refusedChains
            , birBasis = basis
            , birReadingNotice = readingNotice (mcScoringSets collection)
            }

{- | What a write of these files of a process model would change, scored against
every method of a collection. It writes nothing, so whoever reads the model
may ask for it, on an engine that takes no change too. It holds a second
database while it runs: the slot is taken before that one is built.
-}
tryRecipesH :: Text -> RecipesTryRequest -> AppM RecipesTrialAPI
tryRecipesH dbName req = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    hosting <- asks aeHostingConfig
    dbManager <- asks aeDbManager
    collections <- liftIO (readTVarIO (dmLoadedMethods dbManager))
    methods <- maybe (throwError err404{errBody = collectionNotLoadedBody (rtqCollection req) (M.keys collections)}) (pure . mcMethods) (M.lookup (rtqCollection req) collections)
    let request =
            TrialAsked
                { taDatabase = dbName
                , taSent = RecipesAsked{raFiles = M.mapKeysMonotonic FileName (rtqFiles req), raTakeOver = fold (rtqTakeOver req), raKeep = fold (rtqKeep req)}
                , taCollection = DM.CollectionName (rtqCollection req)
                , taMethods = methods
                , taLimit = \processes -> Config.scoringRefusal hosting processes Nothing
                }
    withScoringSlot dbManager (liftIO (tryModel dbManager request)) >>= \case
        Left (NothingToTry refusal) -> DBHandlers.refuseWrite refusal
        Left (TooMany why) -> throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 why)}
        Right trial -> pure (trialToAPI methods trial)

-- | Why a Monte Carlo request cannot be run as written, if it cannot.
monteCarloRefusal :: MC.MonteCarloRequest -> Maybe Text
monteCarloRefusal req
    | MC.mcqSeed req > largestExactInteger = Just ("The seed must be at most " <> T.pack (show largestExactInteger) <> " (2^53 - 1), the largest integer a browser reads exactly.")
    | MC.mcqIterations req < 0 = Just "The number of iterations cannot be negative."
    | MC.mcqIterations req > MonteCarlo.maxIterations =
        Just ("This engine runs at most " <> T.pack (show MonteCarlo.maxIterations) <> " iterations in one request. Ask the others in slices: the same seed from the next firstIteration gives the same draws.")
    | fromMaybe 0 (MC.mcqFirstIteration req) > largestExactInteger - fromIntegral (MC.mcqIterations req) =
        Just ("The last iteration must be numbered at most " <> T.pack (show largestExactInteger) <> " (2^53 - 1), so that a browser reads every iteration number exactly.")
    | otherwise = Nothing

-- | One iteration of a run, scored: a score per method for each process, or why the iteration is left out.
data IterationScores = IterationScores
    { isScores :: !(Either MC.InvalidIteration [[Double]])
    , isCuts :: !Int
    -- ^ Lines cut at zero in the columns the processes' chains scale
    }
    deriving (Generic)

instance NFData IterationScores

{- | Monte Carlo iterations of processes of one database, scored against every
method of a collection. The processes a deterministic solve refuses, or has
no answer for, are listed as a batch score lists them and left out of the
run. Every iteration is drawn, solved and scored in its own slot, at most
eight at a time.
-}
monteCarloH :: Text -> DM.CollectionName -> MC.MonteCarloRequest -> AppM MC.MonteCarloResponse
monteCarloH dbName collectionName req = do
    forM_ (monteCarloRefusal req) badRequest
    hosting <- asks aeHostingConfig
    forM_ (Config.scoringRefusal hosting (length (MC.mcqProcessIds req)) Nothing) $ \msg ->
        throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 msg)}
    dbManager <- asks aeDbManager
    (db, solver) <- requireDatabaseByName dbName
    loadedCollections <- liftIO $ readTVarIO (dmLoadedMethods dbManager)
    collection <- maybe (throwError err404{errBody = collectionNotLoadedBody (DM.unCollectionName collectionName) (M.keys loadedCollections)}) pure (M.lookup (DM.unCollectionName collectionName) loadedCollections)
    let Resolved{rsTargets = targets, rsNotFound = notFound, rsUnscorable = unscorable, rsInvalid = invalid} = resolveTargets db (MC.mcqProcessIds req)
        methods = mcMethods collection
        firstIteration = fromMaybe 0 (MC.mcqFirstIteration req)
        tablesOf :: Text -> Database -> Method -> IO MethodTables
        tablesOf name = DM.mapMethodToTablesCached dbManager name collectionName
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    tables <- liftIO $ mapConcurrently (tablesOf dbName db) methods
    withScoringSlot dbManager $ do
        licences <- liftIO (Impact.licencesFor dbManager SeeDetailedScores)
        basis <- liftIO (DM.databasesRead dbManager dbName >>= \names -> DM.scoreBasis dbManager names collectionName (DM.Asked [] []))
        solutions <- liftIO $ SharedSolver.computeInventoryMatrixBatchWithDepsCached unitCfg (DM.mkDepSolverLookup dbManager) db dbName solver (map btProcessId targets)
        checks <- liftIO $ zipWithM (checkedTarget dbManager licences) targets solutions
        let kept = [(target, checkedSol) | (target, Right checkedSol) <- zip targets checks]
            scoresWith :: (Text -> Database -> Method -> IO MethodTables) -> CheckedSolution -> IO (Either Text [Double])
            scoresWith tablesOf' checkedSol = sequence <$> zipWithM (\method tbls -> Impact.scoreSolutionWith dbManager tablesOf' method tbls checkedSol) methods tables
            chains = map (SharedSolver.csScalings . checkedSolution . snd) kept
        deterministic <- either scoringError pure . sequence =<< liftIO (traverse (scoresWith tablesOf . snd) kept)
        root <- liftIO (baseOf unitCfg db solver)
        let reachedNames = S.delete dbName (S.fromList [reachedName r | reached <- chains, r <- NE.toList reached])
        bases <- liftIO $ M.fromList . catMaybes <$> traverse (\name -> fmap (name,) <$> (traverse (uncurry (baseOf unitCfg)) =<< DM.mkDepSolverLookup dbManager name)) (S.toList reachedNames)
        let everyBase = M.insert dbName root bases
        -- What the answer needs of the deterministic solutions, taken before the run so they are not held through it.
        keptTargets <- liftIO $ traverse (evaluate . fst) kept
        coverages <- liftIO $ evaluate (force (map (coverageIn everyBase) chains))
        scaled <- liftIO $ evaluate (force (scaledActivities chains))
        unscored <- liftIO $ evaluate (force (lefts checks))
        gapIndexes <- liftIO $ M.traverseWithKey (\name base -> DM.getGapIndex dbManager name (baseDatabase base)) everyBase
        let indexFor :: Text -> Database -> IO GapIndex
            indexFor name drawnDb = maybe (DM.getGapIndex dbManager name drawnDb) pure (M.lookup name gapIndexes)
            scored :: IterationOutcome -> IO IterationScores
            scored outcome = do
                let Iteration n = ioIteration outcome
                scores <- case ioValidity outcome of
                    NearlySingular name pivot -> pure (Left (MC.NearlySingular, "'" <> name <> "' divided by a pivot of " <> T.pack (show pivot)))
                    Valid -> do
                        held <- tablesOnce (ioAnswers outcome)
                        runExceptT (traverse (answerScores held) (ioAnswers outcome))
                pure IterationScores{isScores = first (uncurry (MC.InvalidIteration n)) scores, isCuts = cutsWithin scaled (ioCutAtZero outcome)}
            -- One iteration reads each database drawn once: its tables, weighed again over a drawn biosphere, are read once too.
            tablesOnce :: [Either Text SharedSolver.CrossDBSolution] -> IO (Text -> Database -> Method -> IO MethodTables)
            tablesOnce answers = do
                let drawn = M.fromList [(reachedName r, reachedDatabase r) | Right sol <- answers, r <- NE.toList (SharedSolver.csScalings sol)]
                held <- M.fromList . concat <$> traverse (\(name, drawnDb) -> traverse (\method -> ((name, methodId method),) <$> tablesOf name drawnDb method) methods) (M.toList drawn)
                pure (\name drawnDb method -> maybe (tablesOf name drawnDb method) pure (M.lookup (name, methodId method) held))
            answerScores :: (Text -> Database -> Method -> IO MethodTables) -> Either Text SharedSolver.CrossDBSolution -> ExceptT (MC.InvalidCode, Text) IO [Double]
            answerScores _ (Left why) = throwE (MC.Unanswered, why)
            answerScores held (Right sol) = do
                checkedSol <- withExceptT (\refusal -> (MC.Refused, chainRefusalSentence "a process of the request" refusal)) (ExceptT (Impact.checkUnder indexFor licences sol))
                scores <- withExceptT (MC.Unanswered,) (ExceptT (scoresWith held checkedSol))
                if all (\x -> not (isNaN x || isInfinite x)) scores then pure scores else throwE (MC.NotFinite, "a drawn score is not a finite number")
            run =
                Run
                    { runUnits = unitCfg
                    , runWorkers = min 8 numCapabilities
                    , runRootName = dbName
                    , runRoot = root
                    , runBases = bases
                    , runDatabases = DM.mkDepSolverLookup dbManager
                    , runDemands = map btProcessId keptTargets
                    , runSeed = Seed (MC.mcqSeed req)
                    }
            iterations = if null keptTargets then [] else [Iteration (firstIteration + fromIntegral k) | k <- [0 .. MC.mcqIterations req - 1]]
        outcome <- liftIO (runIterations run scored iterations)
        let rows = roIterations outcome
            valid = [byProcess | IterationScores{isScores = Right byProcess} <- rows]
            perProcess = if null valid then map (const []) keptTargets else transpose valid
        pure
            MC.MonteCarloResponse
                { MC.mcrSeed = MC.mcqSeed req
                , MC.mcrFirstIteration = firstIteration
                , MC.mcrIterations = length iterations
                , MC.mcrBasis = basis
                , MC.mcrMethods = [MC.MonteCarloMethod (methodId m) (methodName m) (methodUnit m) | m <- methods]
                , MC.mcrInvalidIterations = [why | IterationScores{isScores = Left why} <- rows]
                , MC.mcrCutsAtZero = MC.CutsAtZero{MC.czIterationsWithCut = length (filter ((> 0) . isCuts) rows), MC.czCuts = sum (map isCuts rows)}
                , MC.mcrProcesses = zipWith4 (monteCarloProcess db (fromMaybe False (MC.mcqDraws req))) keptTargets deterministic coverages perProcess
                , MC.mcrNotFound = notFound
                , MC.mcrInvalid = invalid
                , MC.mcrUnscorable = unscorable
                , MC.mcrUnsolvable = [u | Unsolved u <- unscored]
                , MC.mcrRefused = [r | Refused r <- unscored]
                }
  where
    checkedTarget :: DatabaseManager -> Impact.Licences -> BatchTarget -> Either Text SharedSolver.CrossDBSolution -> IO (Either Unscored CheckedSolution)
    checkedTarget _ _ target (Left why) = pure (Left (Unsolved (UnsolvableEntry (btRequestedId target) Nothing why)))
    checkedTarget dbManager licences target (Right sol) =
        first (Refused . refusedOf target) <$> Impact.checkUnder (DM.getGapIndex dbManager) licences sol

    refusedOf :: BatchTarget -> ChainRefusal -> RefusedEntry
    refusedOf target refusal =
        RefusedEntry
            { reProcessId = btRequestedId target
            , reParameterSet = Nothing
            , reCount = refusalCount refusal
            , reReason = chainRefusalSentence (activityName (btActivity target)) refusal
            }

    -- One entry per database, the root first, a database reached twice counted at its summed scaling.
    coverageIn :: M.Map Text Base -> NE.NonEmpty Reached -> [MC.DatabaseCoverage]
    coverageIn everyBase reached =
        [ MC.DatabaseCoverage name (covTechnosphereDrawn c) (covTechnosphereEntries c) (covBiosphereDrawn c) (covBiosphereEntries c)
        | name <- nubOrd (map reachedName (NE.toList reached))
        , Just base <- [M.lookup name everyBase]
        , Just scaling <- [M.lookup name summed]
        , let c = coverageOf base scaling
        ]
      where
        summed :: M.Map Text (U.Vector Double)
        summed = M.fromListWith (U.zipWith (+)) [(reachedName r, reachedScaling r) | r <- NE.toList reached]

-- | One process of a Monte Carlo answer, from its deterministic scores, its coverage and its valid draws.
monteCarloProcess :: Database -> Bool -> BatchTarget -> [Double] -> [MC.DatabaseCoverage] -> [[Double]] -> MC.MonteCarloProcess
monteCarloProcess db withDraws target loaded coverage draws =
    MC.MonteCarloProcess
        { MC.mpProcessId = btRequestedId target
        , MC.mpActivityName = activityName (btActivity target)
        , MC.mpProductName = maybe "" Service.rpName (Service.referenceProductOf (dbTechFlows db) (dbUnits db) (btActivity target))
        , MC.mpDeterministic = loaded
        , MC.mpCoverage = coverage
        , MC.mpSummary = if null draws then Nothing else traverse (fmap sampleSummary . summaryOf) (transpose draws)
        , MC.mpDraws = if withDraws then Just draws else Nothing
        }
  where
    sampleSummary :: MonteCarlo.Summary -> MC.SampleSummary
    sampleSummary sm = MC.SampleSummary (MonteCarlo.smMean sm) (MonteCarlo.smSd sm) (MonteCarlo.smMedian sm) (MonteCarlo.smPercentile2_5 sm) (MonteCarlo.smPercentile97_5 sm)

-- | The activities each database's columns scale in one of these chains, by the name the database is loaded under.
scaledActivities :: [NE.NonEmpty Reached] -> M.Map Text (S.Set UUID)
scaledActivities chains =
    M.fromListWith
        S.union
        [ (reachedName r, S.fromList [fst (dbProcessIdTable (reachedDatabase r) V.! j) | (j, x) <- zip [0 ..] (U.toList (reachedScaling r)), x /= 0])
        | reached <- chains
        , r <- NE.toList reached
        ]

-- | The lines cut at zero in one iteration that belong to those activities.
cutsWithin :: M.Map Text (S.Set UUID) -> M.Map Text (S.Set LineKey) -> Int
cutsWithin scaled cuts = sum [S.size (S.filter ((`S.member` activities) . lkActivity) keys) | (name, keys) <- M.toList cuts, let activities = M.findWithDefault S.empty name scaled]

{- | Computed quality checks over the whole catalogue: score every entry of a
loaded database against one method collection – one solve per entry on the
cached factorization, warm method tables – then judge the numbers with
the pure 'Database.ComputedQuality' checks. The structural quality report
runs on staged data too; this one needs matrices and methods, so it is a
separate report with the same finding shape.
-}
computedQualityReportH :: Text -> Maybe Text -> Maybe Int -> AppM ComputedQualityReportAPI
computedQualityReportH dbName mCollection mLimit = do
    dbManager <- asks aeDbManager
    (db, _solver) <- requireDatabaseByName dbName
    loadedCollections <- liftIO $ readTVarIO (dmLoadedMethods dbManager)
    collection <- case (mCollection, M.keys loadedCollections) of
        (Just c, _) -> pure (DM.CollectionName c) -- an unknown name answers 404 in batchImpactsH below
        (Nothing, [only]) -> pure (DM.CollectionName only)
        (Nothing, []) ->
            throwError err400{errBody = "No method collection loaded - the computed checks judge scores, so they need one"}
        (Nothing, several) ->
            throwError
                err400
                    { errBody =
                        BSL.fromStrict . T.encodeUtf8 $
                            "Several method collections loaded (" <> T.intercalate ", " several <> ") - pass ?collection= to pick one"
                    }
    let simple = toSimpleDatabase db
        entriesByPid =
            M.fromList
                [ (processRefText (ProcessRef a p), act)
                | ((a, p), act) <- M.toList (sdbActivities simple)
                ]
        refProductName act = case filter exchangeIsReference (nonPlainExchanges act) of
            [ex] ->
                asum
                    [ tfName <$> M.lookup (exchangeFlowId ex) (sdbTechFlows simple)
                    , wfName <$> M.lookup (exchangeFlowId ex) (sdbWasteFlows simple)
                    ]
            _ -> Nothing
    -- The batch below would refuse too, but with advice to split a request
    -- the caller never shaped: the report owes its own sentence.
    hosting <- asks aeHostingConfig
    forM_ (Config.activitiesPastLimit hosting (M.size entriesByPid)) $ \most ->
        throwError
            err403
                { errBody =
                    BSL.fromStrict . T.encodeUtf8 $
                        "The computed quality report scores every process of the database, "
                            <> T.pack (show (M.size entriesByPid))
                            <> " here, and this engine scores at most "
                            <> T.pack (show most)
                            <> " in one request."
                }
    response <-
        batchImpactsH dbName collection Nothing Nothing IncludeLongTerm BatchImpactsRequest{birProcessIds = M.keys entriesByPid, birParameterSets = []}
    -- The ids come from the catalogue itself, so nothing should be
    -- unresolvable – but a dropped entry would silently shrink the report,
    -- so any is worth a warning in the log.
    let unresolved = birNotFound response <> birInvalid response <> birUnscorable response
    unless (null unresolved) $
        liftIO . reportProgress Warning $
            "Computed quality report on " <> T.unpack dbName <> ": " <> show (length unresolved) <> " catalogue entries could not be scored and are missing from the report"
    let scored =
            [ CQ.ScoredEntry
                { CQ.seProcessId = bieProcessId e
                , CQ.seActivityName = bieActivityName e
                , CQ.seLocation = activityLocation act
                , CQ.seProductName = refProductName act
                , CQ.seRefUnit = activityUnit act
                , CQ.seScores =
                    [ CQ.CategoryScore (lrMethodName r) (lrUnit r) (lrScore r)
                    | r <- lbrResults (bieImpacts e)
                    ]
                }
            | e <- birResults response
            , Just act <- [M.lookup (bieProcessId e) entriesByPid]
            ]
        -- No score to judge, which breaks the score of everything that buys
        -- from them: a finding of its own rather than a quiet gap. A refused
        -- chain has none either, until the database it lacks is loaded.
        unsolvable =
            [ QualityOffender DangerSev pid (activityName act) (activityLocation act) (refProductName act) reason
            | (pid, reason) <- [(ueProcessId u, ueReason u) | u <- birUnsolvable response] <> [(reProcessId r, reReason r) | r <- birRefused response]
            , Just act <- [M.lookup pid entriesByPid]
            ]
    pure (DBHandlers.computedQualityReportToAPI mLimit (CQ.computedQualityReport dbName (DM.unCollectionName collection) scored unsolvable))

{- | The same two reports as a downloadable file. They answer the question the
JSON answers, in the shape the person asking it works in: a spreadsheet, or a
shell. The rendering lives in 'API.Csv', so every client that hands the report
over as a file fetches it rather than reimplementing the columns.

These are a second representation of an operation 'API.Resources' already
names, not operations of their own, so they get no registry entry: one there
would mint a second MCP tool and a second published operation for the same
question.
-}
qualityReportCsvH :: Text -> Maybe Int -> AppM (Headers '[Header "Content-Disposition" Text] QualityReportAPI)
qualityReportCsvH dbName mLimit =
    addHeader (attachment dbName "quality-report") <$> DBHandlers.qualityReportHandler dbName mLimit

computedQualityReportCsvH :: Text -> Maybe Text -> Maybe Int -> AppM (Headers '[Header "Content-Disposition" Text] ComputedQualityReportAPI)
computedQualityReportCsvH dbName mCollection mLimit =
    addHeader (attachment dbName "computed-quality-report") <$> computedQualityReportH dbName mCollection mLimit

{- | @Content-Disposition@ naming the downloaded file after the database it
describes, so two reports don't collide in a download folder. The name keeps
every printable ASCII character but the two a quoted header field cannot
carry, since dropping more would make distinct databases share a filename.
Non-ASCII goes too: a header field is ASCII, and raw UTF-8 there reaches the
client as mojibake or is refused outright. A name left with nothing at all
names the report alone rather than a file opening with a dash.
-}
attachment :: Text -> Text -> Text
attachment dbName report =
    "attachment; filename=\"" <> prefix <> report <> ".csv\""
  where
    prefix = if T.null kept then "" else kept <> "-"
    kept = T.filter headerSafe dbName
    headerSafe c = isAscii c && not (isControl c) && c /= '"' && c /= '\\'

-- ---------------------------------------------------------------------------
-- Pure helpers shared by handlers
-- ---------------------------------------------------------------------------

{- | Merge preset-derived and explicit classification filters, split into those
to keep and those to leave out by the mode each explicit one is written with.
A missing mode reads as @contains@.
-}
mergeClassFilters ::
    [Config.ClassificationPreset] ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Either Text ClassificationFilters
mergeClassFilters presets presetParam systems values modes = do
    fromPreset <- Config.expandClassificationPreset presets presetParam
    when (length systems /= length values || (not (null systems) && length modes > length systems)) $
        Left "Give one classification-value for each classification, and at most one classification-mode."
    explicit <- splitByMode <$> sequence (zipWith3 modeled systems values (modes ++ repeat "contains"))
    pure explicit{cfKept = fromPreset ++ cfKept explicit}
  where
    modeled :: Text -> Text -> Text -> Either Text ModedFilter
    modeled system value mode = (\m -> ModedFilter{mfSystem = system, mfValue = value, mfMode = m}) <$> readClassificationMode mode

-- | Build a 'Service.SupplyChainFilter' shared by GET and POST handlers.
buildSupplyChainFilter ::
    -- | The databases whose licence keeps their amounts
    S.Set Text ->
    [Config.ClassificationPreset] ->
    Maybe Text ->
    Maybe Int ->
    Maybe Double ->
    Maybe Int ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Maybe Text ->
    Maybe Text ->
    Service.Edges ->
    Either Text Service.SupplyChainFilter
buildSupplyChainFilter refusing presets nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam edges = do
    ClassificationFilters{cfKept = classifications, cfLeftOut = excluded} <- mergeClassFilters presets presetParam classSystems classValues classModes
    pure
        Service.SupplyChainFilter
            { Service.scfCore =
                Service.ActivityFilterCore
                    { Service.afcName = nameFilter
                    , Service.afcLocation = locationFilter
                    , Service.afcProduct = productFilter
                    , Service.afcClassifications = classifications
                    , Service.afcExcluded = Service.withoutBlanks Service.noExclusions{Service.exClassifications = excluded}
                    , Service.afcLimit = limitParam
                    , Service.afcOffset = offsetParam
                    , Service.afcSort = sortParam
                    , Service.afcOrder = Service.sortOrderOf orderParam
                    }
            , Service.scfMaxDepth = maxDepthParam
            , Service.scfMinQuantity = minQuantity
            , Service.scfEdges = edges
            , Service.scfWithheld = refusing
            }

buildFlowEntry :: Database -> MethodTables -> UUID -> FlowCFEntry
buildFlowEntry db tables uuid =
    let mFlow = M.lookup uuid (dbBioFlows db)
        -- The entry this flow actually scores with: the read-side lookup, so
        -- a flow reached via a medium-level or CAS-bridge fallback (no
        -- single build-side CF resolved to it) still reports as covered –
        -- exactly what scoring sees. Its provenance names the method line
        -- and strategy even for fallback-covered flows, which the build-side
        -- reverse index this used to read could not.
        mServed = mFlow >>= \f -> lookupEntryForFlow (dbUnits db) tables uuid (Just f)
        provenance = teProvenance . snd <$> mServed
     in FlowCFEntry
            { fceFlowId = uuid
            , fceFlowName = maybe "" bfName mFlow
            , fceFlowCategory = maybe "" bfCompartmentName mFlow
            , fceCfValue = cfValue . teCF . snd <$> mServed
            , fceCfFlowName = mcfFlowName . bpSource <$> provenance
            , fceMatchStrategy = provenanceStrategyText <$> provenance
            }

matchesQuery :: Maybe Text -> Text -> Text -> Bool
matchesQuery Nothing _ _ = True
matchesQuery (Just q) cfName dbFlowName =
    T.isInfixOf q (T.toLower cfName) || T.isInfixOf q (T.toLower dbFlowName)

cfToAPI :: (MethodCF -> FactorReading) -> MethodCF -> MethodFactorAPI
cfToAPI reading cf =
    MethodFactorAPI
        { mfaFlowRef = mcfFlowRef cf
        , mfaFlowName = mcfFlowName cf
        , mfaDirection = case mcfDirection cf of
            MT.Input -> "Input"
            MT.Output -> "Output"
        , mfaValue = mcfValue cf
        , mfaUnit = mfilter (not . T.null) (Just (mcfUnit cf))
        , mfaCompartment = compartmentPath <$> mcfCompartment cf
        , mfaLocation = mcfConsumerLocation cf
        , mfaReading = reading cf
        }

{- | Render a compartment triple as one display path, keeping every non-empty
axis: @"air/urban air"@, @"water/unspecified/long-term"@.
-}
compartmentPath :: MT.Compartment -> Text
compartmentPath (MT.Compartment medium sub qualifier) =
    T.intercalate "/" (filter (not . T.null) [medium, sub, qualifier])

-- ---------------------------------------------------------------------------
-- AppM helpers
-- ---------------------------------------------------------------------------

{- | Why a method UUID named no single method. Two cases because they are two
different answers: nothing to find (404), or a choice the caller has to make
(409), which the message names.
-}
data MethodRefusal
    = MethodNotFound Text
    | MethodAmbiguous Text
    deriving (Eq, Show)

methodRefusalMessage :: MethodRefusal -> Text
methodRefusalMessage = \case
    MethodNotFound msg -> msg
    MethodAmbiguous msg -> msg

{- | The method collection a request asks for: one it names, or none. A request
that names none carries the instance's default collection when its answer
names the collection it was scored with (the @basis@ of a score), and
'Nothing' otherwise, so a collection is never chosen without saying so.
-}
data CollectionAsk
    = Named Text
    | Unnamed (Maybe Text)
    deriving (Eq, Show)

{- | The collection to use among the loaded candidates: the one named, when it is
one of them; otherwise the only candidate; otherwise the default the request
carries, when it is one of them. 'Nothing' when no rule picks one, for the
caller to refuse in its own words. A default that is off or failed to load is
never among the candidates, so it is never picked.
-}
chooseCollection :: CollectionAsk -> [Text] -> Maybe Text
chooseCollection ask candidates = case (ask, candidates) of
    (Named c, _) -> find (== c) candidates
    (Unnamed _, [only]) -> Just only
    (Unnamed mDefault, _) -> mDefault >>= \d -> find (== d) candidates

{- | The sentence a refusal adds when the instance's default collection exists
but is not among the candidates, so the caller knows why it was not taken.
-}
defaultMissing :: CollectionAsk -> [Text] -> Text
defaultMissing ask candidates = case ask of
    Unnamed (Just d) | d `notElem` candidates -> " The default method collection '" <> d <> "' is not among them."
    Unnamed _ -> ""
    Named _ -> ""

{- | Choose the (collection, method) for a UUID from the loaded set. A method's
engine UUID is a UUIDv5 of its name, so the *same* UUID can be loaded under
several collections (e.g. two EF 3.1 versions). Resolving must therefore be
loud, not first-match: 'chooseCollection' picks among the collections that
carry the UUID, and when it picks none the refusal lists them.

Pure so the disambiguation is total and testable without a 'DatabaseManager'.
The REST routes and the MCP tools both resolve through it.
-}
selectMethod :: CollectionAsk -> UUID -> [(Text, Method)] -> Either MethodRefusal (Text, Method)
selectMethod ask uuid loaded =
    case (chooseCollection ask carriers >>= \col -> (,) col <$> lookup col hits, ask, carriers) of
        (Just hit, _, _) -> Right hit
        (Nothing, Named _, _) -> Left (MethodNotFound notFound)
        (Nothing, Unnamed _, []) -> Left (MethodNotFound notFound)
        (Nothing, Unnamed _, _ : _) -> Left (MethodAmbiguous ambiguous)
  where
    hits :: [(Text, Method)]
    hits = filter ((== uuid) . methodId . snd) loaded
    carriers :: [Text]
    carriers = nub (map fst hits)
    uuidText :: Text
    uuidText = UUID.toText uuid
    notFound :: Text
    notFound = case ask of
        Unnamed _ -> "Impact category not found: " <> uuidText
        Named c ->
            "Impact category "
                <> uuidText
                <> " not found in method collection '"
                <> c
                <> "'. Loaded method collections: "
                <> T.intercalate ", " (nub (map fst loaded))
    ambiguous :: Text
    ambiguous =
        "Impact category UUID "
            <> uuidText
            <> " is loaded in multiple method collections: "
            <> T.intercalate ", " carriers
            <> ". Pass 'collection' to disambiguate."
            <> defaultMissing ask carriers

{- | Look a method up by UUID, in the named collection or, without one, in the
only collection that carries it. The collection name comes back with the
method because it keys the per-method CF caches.
-}
loadMethodByUUID :: Maybe Text -> Text -> AppM (DM.CollectionName, Method)
loadMethodByUUID mCollection uuidText = do
    dbManager <- asks aeDbManager
    loadedMethods <- liftIO $ DM.getLoadedMethods dbManager
    uuid <- maybe (throwError err400{errBody = "Invalid impact category UUID format"}) pure (UUID.fromText uuidText)
    either refuse (pure . first DM.CollectionName) (selectMethod (maybe (Unnamed Nothing) Named mCollection) uuid loadedMethods)
  where
    refuse :: MethodRefusal -> AppM a
    refuse = \case
        MethodNotFound msg -> throwError err404{errBody = BSL.fromStrict (T.encodeUtf8 msg)}
        MethodAmbiguous msg -> throwError err409{errBody = BSL.fromStrict (T.encodeUtf8 msg)}

{- | Resolve a method by UUID *within a named collection*, which the route
requires rather than infers. This guarantees the
method's CFs belong to @collectionName@ – required wherever the result keys a
collection-scoped cache, so a method's factors and its cache slot never disagree.
-}
loadMethodInCollection :: DM.CollectionName -> Text -> AppM Method
loadMethodInCollection collectionName uuidText = do
    (methods, _) <- loadCollection collectionName
    case UUID.fromText uuidText of
        Nothing -> throwError err400{errBody = "Invalid impact category UUID format"}
        Just uuid -> case filter ((== uuid) . methodId) methods of
            (m : _) -> pure m
            [] -> throwError err404{errBody = "Impact category not found in method collection"}

-- | Resolve (db, solver, ProcessId, Activity, Method) within @collectionName@ and dispatch.
withActivityAndMethod ::
    Text ->
    DM.CollectionName ->
    Text ->
    Text ->
    (Database -> SharedSolver -> ProcessId -> Activity -> Method -> AppM a) ->
    AppM a
withActivityAndMethod dbName collectionName processIdText methodIdText k = do
    (db, sharedSolver) <- requireDatabaseByName dbName
    method <- loadMethodInCollection collectionName methodIdText
    case Service.resolveScorable db processIdText of
        Left (Service.ActivityNotFound _) -> throwError err404{errBody = "Process not found"}
        Left (Service.InvalidProcessId _) -> throwError err400{errBody = "Invalid ProcessId format"}
        Left (Service.AmbiguousActivity msg) -> throwError err400{errBody = BSL.fromStrict $ T.encodeUtf8 msg}
        Left err -> throwError (serviceErrorToServerError err)
        Right (actProcessId, activity) -> k db sharedSolver actProcessId activity method

-- ---------------------------------------------------------------------------
-- Servant handlers (top-level AppM actions)
-- ---------------------------------------------------------------------------

getOpenApiSpec :: AppM Value
getOpenApiSpec = return $ toJSON volcaOpenApi

{- | Wire-format revision advertised on /api/v1/version. BUMP this whenever a
breaking change to the JSON wire shape lands (field rename/removal, type
narrowing, newly-required field), or whenever a new route or capability
appears that a client must know about /before/ calling it. Adding a route
does not exempt a change from the bump: an absent route answers 404, and so
does a request naming a database the engine has not loaded, so a client
cannot tell "this engine is too old" from "you asked for the wrong thing"
(revision 174: the licence of the data that variants were made from, which a
recipe records as @taken_from@; the @copiedFrom@ and the @sharingRefusal@ of a
database, which an export and a package answer with a 403; and the permission
@modified@ of a licence, sharing a modified version;
revision 173: @variants@ and the tool @compare_variants@, in place of the
@family@ and the @compare_family@ of revision 171;
revision 172: @recipes/from@ also takes a process read from the files of the
database, which stays as it is, and no model adds a process of the name, the
place and the product of one;
revision 171: several processes of a database side by side, @family@, with the
lines of one that do not keep the proportion they have in all the others;
revision 170: the trial of a change of a process model, @recipes/try@, which
scores what a write of these files would change without writing it, the
processes that change sides with a write, @takeOver@ and @keep@, listed in
@takenOver@ and @kept@, a file of a process model sent as what it says, an
object in place of its text, @recipes/sheet@, each line of files that are not
written, @recipes/from@, the files of a model that makes processes already
written, and @recipes/lines@, the lines of the recipe that a process is computed
from, each with its formula and the cells it read;
revision 169: the claim of a line whose supplier was found and recorded,
@ClaimRecorded@, with the identifier of that supplier and the database it was
found in, @null@ for the one that holds the line, and the reasons
@recorded_in_several@ of a supplier that several databases hold and the one it
was found in does not, and @supplier_lost@ of one that no database holds any
more, which refuses a score, and the @lostSuppliers@ of a database's settings,
which counts these: they keep no database from being ready, and what a relink
says of the suppliers a process model recorded: @kept@, @elsewhere@, @several@
and @lost@, and the @modelMoved@ of a correction of flows, the exchanges of the
processes a model computes that went to the flow filed elsewhere, and the
@recipes@ of a database, its process model: the files it keeps, written by a
map from their names to their texts, and what was made of them, and the
@madeBy@ of a process, the recipe and the row it is computed from;
revision 168: the @writtenHere@ of a process, false when it was read from a
file: @setProducts@ refuses such a process;
revision 167: a process of several products, kept as its author wrote it, read
whole by the bare identifier of its activity, the @wholeProcess@ of a process,
which names the one it comes from and what it is shared by, the
@treatsWaste@ of a process in a list, the @products@ and the @sharedBy@ of a
process written, in place of its @productName@, @productAmount@ and
@productUnit@, the @setProducts@ of an edit, which an older engine ignores,
refusing an edit that asks for no other change, and in the answers the
@wholeProcesses@ of a write and the @products@ of an edit;
revision 166: the @write@ of a create, the first processes of the database,
and of its answer, which an older engine ignores, leaving an empty database;
and the geographies route, the places the engine knows;
revision 165: the @flowUnit@ each row of a collection's flows carries, the
flow named exactly as asked first in that list, and a database created with an
empty @depends@, which an older engine refuses;
revision 164: @new-flows/factors@, what the loaded collections would make of
emissions no line holds yet;
revision 163: @setComments@ on the edit of a process, the comment of a line
already there, and the @commentsSet@ its answer gives;
revision 162: the @memory@ of the @stats@ route, what the engine holds, the
most it may hold and whether the first is close to the second, @null@ for an
engine given no limit;
revision 161: @without-author@ on the package route, which an older engine
would ignore and send the names it was asked to leave out;
revision 160: the package of an uploaded database carries its own files and
comes back as one database, whether or not it was changed, the
@packageItsFiles@ of a database's status says so, and the refusal of a
database the configuration declares gives that reason;
revision 159: the @scoringErrors@ of a reduced model, as a score has them;
revision 158: the @scoringErrors@ of a score, which say why a scoring set of
the collection gives none;
revision 157: a workbook of factors uploaded without @flows_from@ finds the
database it was made for among several, and is refused when none is;
revision 156: an openLCA package of several method collections uploads as one
collection of each, listed under @families@, where it was refused;
revision 155: the @X-Volca-Export-Warnings@ header of the exports, the
@package@ a database export was asked by name, and the @percent@, @formula@ and
@by@ of a share divided by line removed, as 0.20 announced;
revision 154: a work package that carries the files of the original its
journal replays on (@?original@ on the @package@ route), an import that lands
on them when this engine holds no database of the original's release, the
@packageOriginal@ of a database's status, and the @carried@ of an imported
database's origin;
revision 153: the @qualityRating@ a process carries, the criteria of its
data quality rating an expert set, @setQualityRating@ and @qualityRating@ that
set them, and a primary profile of the Environmental Footprint 4.0, whose
review states no quality;
revision 152: a work package uploaded makes its database again, on the databases
here that stand for those it was written on, and the @arrival@ of a database
so made, what the package asked for and what was retained;
revision 151: the @score-difference@ route, why two processes' scores
differ for one impact category, split onto their lines;
revision 150: the @writtenAs@ of a probable miss, the names the method gives
the substance, and the misses whose substance it writes under a synonym;
revision 149: a database's package for another Volca, @db/{dbName}/package@, its
journal, changes report and relink mapping without data written in a format, and
the @packageRefusal@ of a database, why it has none; an export no longer carries
the journal;
revision 148: the @original@ of a database's @modification@, the name of the database
whose data a modified one modifies, @null@ for an unmodified database and for
one written from an empty database, whose export alone is no longer refused;
revision 147: filing a flow at a subcompartment, the @setSubcompartment@ of a request at
@db/{dbName}/flows@, which hands its exchanges to the flow the database files
there, and the @subcompartmentSet@ and @subcompartmentUnchanged@ of its answer;
revision 146: the @resourcesWithoutSubcompartment@ check of the quality
report, a resource that states no subcompartment while the same database
files it at one;
revision 145: giving a flow its CAS number, at @db/{dbName}/flows@, and the
@cas@ a flow search and the lines of a process give;
revision 144: the @SameActivityId@ rung of a comparison of two databases,
which pairs a process renamed with its product, and the @SameSupplier@ match
of a line, which finds that product in the processes that buy it;
revision 143: a process written or edited takes its documentation sections,
classifications, dates and edition, which an engine of an older revision would
ignore, and a process read gives its @edition@;
revision 141: the Monte Carlo route, which draws the distributions of
exchanges over a chain of databases and scores each iteration;
revision 140: a line added or created takes a @spread@, and an amount set
keeps, replaces (@spread@) or removes (@removeSpread@) the distribution of
the lines it sets, which an engine of an older revision would ignore;
revision 139: an exchange carries the @spread@ its source states, how its
amount may vary, in the numbers of its amount;
revision 138: an ILCD database export writes @aggregates@ with
@flowsLike@, its aggregated inventories and life cycle models naming the
flows as the unit processes do, which an engine of an older revision refuses;
revision 137: an ILCD database export writes on every process what
@declarations@ gives, its owner and the profile of the Environmental Footprint
it meets, with the contacts and sources these cite, which an engine of an
older revision refuses;
revision 136: an ILCD database export writes the processes @aggregates@
names a second time as aggregated datasets, with the scores of the
collection it names, and with @models@ a life cycle model of each, its
processes set to the parameter values given, and with @unitScores@ the scores
of the elementary flows each unit process writes itself, which an engine of an
older revision refuses;
revision 135: a database export is its file with its metadata by default,
the file at the zip's root and named as its main entity, beside
@EXPORT-REPORT.json@ and @ro-crate-preview.html@; @"metadata": false@ for the
file alone, @software@ naming the software it is for, the name of the
download in @Content-Disposition@, and the export headers of a package giving
each note's sentence without its items, which @EXPORT-REPORT.json@ names;
revision 134: the @X-Volca-Export-Report@ header of both exports, each note
of the export with its level;
revision 133: @flowsLike@ naming several targets as an array, asked in
order, and the @target_list@ and @passed_over@ columns of the report on every
flow;
revision 132: the @software@ route listing the software the configuration
names, each with the formats it reads and the list of flows it links to;
revision 131: @flowsLike@ on a database export, the list of flows, the
database or the method collection whose names its elementary flows are written
under, with the report on every flow beside the export, and the @flow-lists@
route listing the lists of flows the configuration names;
revision 130: the @create@ route of a method collection, an empty one of
one's own read from its journal, which a collection listing gives the path
@journal@ and the format @Journal@; the @import@ op of the category edit, one
impact category from the CSV text of its @csv@ field;
revision 129: the @create@ route, an empty database of one's own read from
its journal, which depends on loaded databases for its suppliers, and
the @reading = "journal"@ line its meta.toml says it with;
revision 128: the @group-substances@ route, a score split between groups
for one impact category, each group's part and the rest's split by substance
on common lines;
revision 127: @top-flows@ on an activity's impacts route, how many top
contributing flows each impact category lists, 0 for none;
revision 126: @by_substance@ on the contributing-flows route, the flows of
one name and one medium gathered in the rows of @topSubstances@, @topFlows@
left empty;
revision 125: @cover_percent@ on the contributing-flows and
contributing-activities routes, the rows cut once they cover more than that
percentage of the sum of absolute contributions, and every row of a list of
contributions with its @absoluteSharePct@ and @cumulativeSharePct@ of that sum;
revision 124: a calculation that sums a chain reaching inputs only a
database not loaded would supply refused with a 422 whose body starts with
@chainRefusedPrefix@, and such processes of a batch in @refused@; the
cut-offs a served answer lists are those its publisher or curator left;
revision 123: an exchange's @share@ is @{"byLine":true}@ for a product
its source divides line by line, which has no percentage, beside the
@{"percent", "formula", "by"}@ object of a declared share;
revision 122: groups that keep substances under the own-emissions
reading, by a @flow@ criterion on a group's filter (a name read as the
substance or as contained, and a compartment); the flows of one group by a
POST to the @group-flows@ route; the groups a flow could start, by
@candidate_flow@ on the @group-candidates@ route;
revision 121: a flow search that also finds by a chemical formula, by a
name the synonym registry gives the same substance, and by CAS; the processes
that emit an emission as its @producer@ side; the @get_flow_activities@ tool;
revision 120: the groups made ready for the classification systems a
database carries, by the @group-sets@ route, and the groups a process could
start, by a POST to the @group-candidates@ route;
revision 119: a score split between groups of processes, by a POST to the
@groups@ route, every method at once, and the processes of one group by a POST
to the @group-members@ route; the @starts-with@ and @not-starts-with@
classification modes;
revision 118: the consumers of an upstream process asked under parameter
values and swaps, by a POST to the @supply-chain/consumers@ route carrying
them as the supply-chain POST does;
revision 117: the path to a supplier asked under parameter values and
swaps, by a POST to the path-to route carrying them as the supply-chain POST
does, and the links, depths and consumer counts of a chain under a swap
following the swap;
revision 116: the @supply-chain/consumers@ route, listing the consumers of
one upstream process with their parts of its quantity and their lines; a
supply chain listing each process once and each pair of processes linked once,
and counting each process's consumers across databases;
revision 115: the path to a supplier reaching the dependency databases the
chain buys from, and its @target-id@ parameter naming the process it leads to
by its process id;
revision 114: exclusions, the activity search leaving out what an
@exclude-name@, an @exclude-location@ or a @not-contains@ / @not-exact@
classification mode names; the four classification modes, @equals@ now reading
as @exact@; the required @spare@ of a delete and its dry run;
revision 113: every computed response counts for one unit of the reference
product and names it in @functionalUnit@ (amount, unit, product), which
replaces the text the scores carried; the supply chain, the path to a supplier
and every scope of an aggregate moved to that basis, and the fields holding
their numbers were renamed @quantityPerUnit@, @cumulativeQuantityPerUnit@ and
@filteredTotalPerUnit@, so a client written for the old numbers stops;
revision 112: the @unsolvable@ activities of a batch of scores, each with
why the solver has no answer for it, where the whole batch was refused, and
the @unsolvable@ check of the computed quality report;
revision 110: the @characterized_share@ of the scoring tools and the
@reads@ of a usage line removed, as 0.16 announced;
revision 109: giving a missing product a supplier wherever the database
asks for it, at @db/{dbName}/missing-suppliers/supply@;
revision 108: the @setSuppliers@ an edit of an activity's exchanges takes,
which moves an input, linked or not, to another supplier and keeps the rest of
the line, and the @suppliersSet@ its answer gives;
revision 107: editing several activities as one change, at
@db/{dbName}/activities/exchanges@;
revision 106: @pattern@, a value the match strategy of a factor now takes
for a flow a wildcard line selected, which used to read @name@;
revision 105: the @weighs@ of a scoring set, whether its scores rest on
value choices, and the @readingNotice@ of a batch scored under one that does;
revision 104: the @by@ of each line of a database's or a method collection's
history, the public name of the account that made it;
revision 103: the method collections an engine offers to download, at
@method-collections/available@, and the route that installs one of them and
loads it;
revision 102: the @basis@ of a score on its contributing flows and activities
and on the baseline of a sensitivity sweep;
revision 101: the @flows_from@ of an uploaded workbook of factors, the EcoSpold 2
database whose master data gives it its units and CAS numbers;
revision 100: the @database@ each line of a database's history was made on,
its own or the parent a child is divided from, whose changes the child carries;
revision 99: the @basis@ of a score, what it rests on: the engine, the
databases read and how each differs from its release, the method collection,
and what the request substituted and set;
revision 98: the @parameters@ a system model sets, each with its value, its
reason and the processes of the parent it moves, and the method parameters
the row of a child's delivery sheet names in its rule;
revision 97: the @probableMisses@ of a score, the flows it read no factor for
although its method writes their substance elsewhere in their medium;
revision 96: the row of a child's delivery sheet for one process, the
parent's process it was cut from, its share and its rule, at
@GET /db/{db}/activity/{processId}/division@;
revision 95: the @usage@ clause of an own licence and of the terms a reader
accepts, and the @counted@ releases of a usage line, each with what its
publisher sees of the reader;
revision 94: describing an uploaded database, or clearing its description,
at @PUT /db/{db}/description@;
revision 93: the @rows@ of a reference table, and the download of a
compartment mapping;
revision 92: renaming an uploaded database, the name it is shown under and
not its slug, at @PUT /db/{db}/display-name@;
revision 91: the @substitutions@ a system model lists, each coproduct it
credits against a process of the parent rather than divides;
revision 90: the @added@ moment a database, a method collection or a
reference table lists, when the engine made it;
revision 89: the @setWetMasses@ an edit of an activity's exchanges takes,
which states the wet mass of a product output, its density when the product is
in litres or cubic metres, and the @wetMassesSet@ its answer gives;
revision 88: the @SameCutNames@ rung of a comparison of two databases, which
pairs names cut at 80 characters with their geography, as SimaPro cuts them;
revision 87: the @setDryMasses@ an edit of an activity's exchanges takes,
which states the dry mass of a product output, and the @dryMassesSet@ its
answer gives;
revision 86: the @unchanged@ list of a comparison of two databases, every
pair the cascade made that says the same thing on both sides, with its rung;
revision 85: the body of the @derive@ route, which makes a parent (@parent@) or
a child divided by a system model (@systemModel@) and no longer reads a source
under a property, the @system-model@ route, the @systemModel@ a database status
carries, and the @allocationBy@ an activity summary carries;
revision 84: the @setPrices@ an edit of an activity's exchanges takes,
which prices a product output, and the @pricesSet@ its answer gives;
revision 83: the @none@ allocation key, which keeps a block of several
products whole;
revision 82: the @price@ among the @properties@ of a technosphere exchange,
stated or deduced from a declared share, and the @price@ allocation key;
revision 79: the reason a write may give in @note@, the history of a
database's changes, the @modification@ of a database's status, and the refusal
of a modified database's export without its changes report;
revision 78: the terms of use a licence asks its readers to accept, the @accept@ and
@acceptance@ fields of a licence, and the refusal of a database whose terms
are missing;
revision 77: the scenarios a database ships, marked @shipped@ in its scenario listing;
revision 76: the @selector@ of each exchange of an activity, and the selectors
naming an input or a waste output by its flow and location;
revision 75: the scenarios of a database, listed, saved and dropped;
revision 74: the parameters route of a database, read and edited;
revision 73: the @setParameters@, @setFormulas@ and @removeParameters@ an
edit of an activity's exchanges takes, and the @formulasSet@,
@parametersSet@, @parametersRemoved@ and @restated@ its answer gives;
revision 72: the formula-language route, the formula language with its
functions, operators and rules, and the formula-check route, a formula's value
where it would be written;
revision 71: the @ClaimByNameAlone@ supplier claim, a supplier activity
named with no product;
revision 70: the @exchange-contributions@ flag of an activity's scores, what
each line adds to each score, and the @position@ of each exchange of an
activity;
revision 69: the reduced-model route, the scores of an activity as a function
of some of its parameters;
revision 68: the @parameterSets@ of a batch score, and the @parameterSet@ of
each row;
revision 67: the @flow@ and @limit@ of an inventory request, and the
@matchedFlows@ its answer counts;
revision 66: the @parameters@ of a scoring, inventory or supply chain
request, values the database is read at;
revision 65: the @parameters@ and @databaseParameters@ of an activity,
with the @uncertainty@ of an input parameter;
revision 64: the @formula@ an exchange carries, filled from EcoSpold 2;
revision 63: the @waterBalance@ check of the quality report;
revision 61: the export format @openlca@, a database written as an openLCA
package; revision 60: the @apply-changes@ route, which makes an activity say each
change a comparison wrote that it does not say yet;
revision 59: the database format @openLCA package@;
revision 58: results carry @cutoffInputs@, the unsupplied inputs their
calculation counted as zero; a database with unresolved products is computed
instead of refused;
revision 57: the @changes-present@ route, which says whether an activity
already holds each change a comparison wrote, and the @DescriptionChanged@
and @SupplierChanged@ a comparison now reports;
revision 56: the @setName@, @setLocation@ and @setDescription@ an exchange
edit accepts, restating the texts of an activity under the identity it has,
and the @textsSet@ its answer names them in;
revision 55: the @flow/{flowId}/factors@ route and its @get_flow_factors@
tool, every factor the loaded collections give one flow, and the @methodId@
an explain-cf answer carries;
revision 54: the @heldAs@ a usage line carries, the activity name, product
name and location of the process in its database;
revision 53: the usage log, read with @usage?after=@ and forgotten with
@DELETE usage@;
revision 52: the @default@ a method collection list names;
revision 51: the @collection@ and @factorCount@ each method of the
@list_methods@ tool carries, and a failed load, copy or upload answered with
an HTTP error;
revision 50: a package uploaded as one, its licence and the releases it
requires read from its description, the @requiredReleases@ a setup carries,
and the route that accepts a database in place of one;
revision 49: the @package@ a database export accepts, @ro-crate@ to receive
it with the description of its licence and of the releases it links to;
revision 48: the @release@ a database's status and setup carry, the
@systemModels@ its setup lists, and the route that declares it;
revision 47: the edges a supply chain draws from one database to another,
and the @withheldInputs@ that say which listed process buys from a database
whose licence keeps those edges;
revision 46: the @withheldDatabases@ a dependency's licence groups its part in;
revision 45: reading a collection's scoring sets as rows and changing
them, and the @scoringRows@ an activity's score carries;
revision 44: the @withheld@ of an activity, a score and a batch of scores,
and the inventory and contributions a database's licence refuses answered
with a 403;
revision 43: adding, renaming, changing the unit of and removing a method
collection's categories, and the @methodId@ a change answers with;
revision 42: copying a method collection, changing, adding and removing its
factors, undoing a change and reading its history, the flows a collection
characterizes; the @flowRef@ of a compared factor and the @methodId@ of a
compared category; the @source@ of a listed collection;
revision 41: the @licence@ of a database's setup and of its status in the
list, standard, own or unstated, with the permissions it settles; the route
setting it, @db/{name}/licence@, and the one listing the standard licences,
@licences@;
revision 40: the @files@ a literature entry lists and the route serving
them, @db/{name}/files/{path}@;
revision 39: @process@ on the activity search, the rows of the processes a
caller names, in its order;
revision 38: the catalogue route, every process of a database page by page,
and its fingerprint;
revision 37: the single score a SimaPro method's normalization-weighting set
gives in @scoringResults@, and the @units@ of the variables a scoring set lists;
revision 36: the @documentation@ of a database's setup, the export its file
is and the system descriptions and literature references it holds;
revision 35: the @dates@ an activity carries, the days its dataset says it
was created, last revised, or written without saying which, and the
@DatesChanged@ entry a comparison of two activities reports when they differ,
and the @redated@ list of a comparison of two databases, the pairs that
differ by their dates alone;
revision 34: the @reading@ each factor of a method carries, the medium and the
location it is read at;
revision 33: the profile_method_collection route, what each impact category
of a loaded method collection holds;
revision 32: the @category@ a comparison of two method collections can be
narrowed to, comparing that one pair alone;
revision 31: the compare_method_collections route, which pairs the impact
categories and the characterization factors of two loaded method collections;
revision 30: the @max_batch_activities@ and @max_top_flows@ the hosting
route reports, so a client can size a scoring request before it is refused;
revision 29: the @collection@ query parameter the method routes take, and
the 409 they answer, naming the collections, for a method UUID several loaded
collections carry, where they used to answer from whichever loaded first;
revision 28: the contributing flows and activities of a single score, under
@score/{set}/{score}@, whose flow rows carry no match kind: a single score
weighs several factors into one, so there is no one way it was found;
revision 27: the @regional@ match kind a contributing flow can carry, naming a
factor the method states per location, where the cascade recorded no rung and
the absent field used to say no factor reached the flow at all;
revision 26: the @supplierActivity@ a gap entry and a missing supplier
carry, the activity the inputs named, the @locations@ a missing supplier
carries, the locations those inputs stated, and that list naming a product
once per activity and reason; a reference by identifier names neither;
revision 25: the compare_activities and compare_databases routes;
revision 24: the @reasons@ a gap entry carries, every reason its product was
refused a supplier under, where @reason@ and @detail@ name only the first, and
the setup report's missing-supplier list naming a product once per reason;
revision 23: the @supplierClaim@ an exchange carries, saying how its source
designates its supplier - by the product row, by an activity identifier, by an
activity name, or by a dataset number - and the @supplierAmbiguities@ a
database setup report carries, the inputs several activities of one dependency
answered equally well;
revision 22: the @nativeId@ an activity carries, the identifier its source
file gave the dataset block it was read from;
revision 21: the @block@ an activity summary carries, and the
@blockProducts@ beside it, so a listing can gather the coproducts of one
source block and say when it is showing only part of one;
revision 20: the @derive@ route, which reads a source again under another
allocation key, and the @allocation@ and @source@ a database status carries,
without which a column of shares cannot say whether the source stated them;
revision 19: the @kind@ parameter of a flow search naming several kinds,
comma-separated, so the biosphere-and-waste bucket the search counts report is
listable in one call;
revision 18: the @properties@ a technosphere exchange carries, the dry and
wet mass its source states of that line;
revision 17: the @search-counts@ route and its @count_search_matches@ tool,
answering how many processes, products and flows one query matches;
revision 16: the @producerCount@ a flow search result carries, and the
@role@ parameter that asks a flow's activities for one side of it only;
revision 15: the @massAllocationPercent@ a product of a multi-output block carries
beside its declared share, saying what the mass would allocate;
revision 14: the @AvoidedProduct@ role a technosphere exchange can report,
which a client decoding the role enumeration has to know, the @unallocated@
check of the quality report, and the @share@ and @classification@ fields a
technosphere exchange carries;
revision 13: the @compartment@ an unmapped factor of the mapping report
carries; revision 12: the @MissingNode@ a tree export reports where a link names a
row no loaded database holds, and the @missing:@ prefixed id such a node and
its edge carry in place of a process id;
revision 11: the @dataVersion@ the version route reports; revision 10: the
@wasteRole@ an activity's waste lines report;
revision 9: the @kind@ a flow search reports and filters on;
revision 8: the two quality reports as downloadable CSV;
revision 7: editing the exchanges of an activity the database already holds;
revision 6: the explain-cf route, and the @match_kind@ field flow
contributions gained alongside it; revision 5: writing activities, and the
@transient@ / @warnings@ fields the
delete response gained alongside it; revision 4: the quality-report,
computed-quality-report and characterization-coverage routes; revision 3: the
delete @ids@ selection, which an older engine would ignore and fall back to
the whole filtered set).
Clients compare it to decide compatibility and to gate such capabilities.
-}
currentWireVersion :: Int
currentWireVersion = 174

getVersion :: AppM Value
getVersion = do
    dataVersion <- asks aeDataVersion
    return $
        object
            [ "version" .= Version.version
            , "gitHash" .= Version.gitHash
            , "gitTag" .= Version.gitTag
            , "buildTarget" .= Version.buildTarget
            , "wireVersion" .= currentWireVersion
            , "dataVersion" .= fmap Config.unDataVersion dataVersion
            ]

getHosting :: AppM Value
getHosting = asks (toJSON . hostingInfo . aeHostingConfig)

{- | The wire answer for a hosting config; no section means an unmanaged,
unrestricted instance (local, CLI, desktop).
-}
hostingInfo :: Maybe Config.HostingConfig -> HostingInfo
hostingInfo hostingConfig = case hostingConfig of
    Just hc ->
        HostingInfo
            { hiIsHosted = True
            , hiMaxUploads = Config.hcMaxUploads hc
            , hiMaxUploadMb = Config.hcMaxUploadMb hc
            , hiMaxLoadedUploads = Config.hcMaxLoadedUploads hc
            , hiApiAccess = Config.hcApiAccess hc
            , -- The sentence a refusal will actually carry (operator's words or
              -- the default), not the raw config value: a client explaining the
              -- situation up front must show what a refusal would have said.
              hiReadOnly = Config.hcReadOnly hc
            , hiReadOnlyMessage = if Config.hcReadOnly hc then Config.readOnlyRefusalFor (Just hc) else ""
            , hiUpgradeUpload = Config.hcUpgradeUpload hc
            , hiUpgradeApi = Config.hcUpgradeApi hc
            , hiUpgradeVmSize = Config.hcUpgradeVmSize hc
            , hiMaxBatchActivities = Config.hcMaxBatchActivities hc
            , hiMaxTopFlows = Config.hcMaxTopFlows hc
            }
    Nothing ->
        HostingInfo
            { hiIsHosted = False
            , hiMaxUploads = -1
            , hiMaxUploadMb = -1
            , hiMaxLoadedUploads = -1
            , hiApiAccess = True
            , hiReadOnly = False
            , hiReadOnlyMessage = ""
            , hiUpgradeUpload = ""
            , hiUpgradeApi = ""
            , hiUpgradeVmSize = ""
            , hiMaxBatchActivities = Nothing
            , hiMaxTopFlows = Nothing
            }

getStats :: AppM Value
getStats = do
    manager <- asks aeDbManager
    liftIO $ statsOf manager

{- | The memory of the running engine. @memory_used_bytes@ is what the last
collection left, garbage included, and moves by a quarter while the same
databases are loaded; @memory@ says what they hold, beside the limit.
-}
statsOf :: DatabaseManager -> IO Value
statsOf manager = do
    enabled <- GHC.Stats.getRTSStatsEnabled
    if enabled
        then do
            -- Read first: it may ask for a collection, which the figures below then count.
            memory <- DM.memoryUse manager
            stats <- GHC.Stats.getRTSStats
            return $
                object
                    [ "memory_used_bytes" .= GHC.Stats.gcdetails_live_bytes (GHC.Stats.gc stats)
                    , "memory_allocated_bytes" .= GHC.Stats.allocated_bytes stats
                    , "gc_count" .= GHC.Stats.gcs stats
                    , "memory" .= fmap memoryObject memory
                    ]
        else
            return $
                object
                    ["error" .= ("RTS stats not enabled. Run with +RTS -T to enable." :: Text)]
  where
    memoryObject :: MemoryUse -> Value
    memoryObject use =
        object
            [ "held_bytes" .= muHeld use
            , "limit_bytes" .= muLimit use
            , "close_to_limit" .= closeToLimit use
            ]

getClassificationPresets :: AppM [ClassificationPresetInfo]
getClassificationPresets = do
    presets <- asks aeClassificationPresets
    return $ map toInfo presets
  where
    toInfo p =
        ClassificationPresetInfo
            { cpiName = Config.cpName p
            , cpiLabel = Config.cpLabel p
            , cpiDescription = Config.cpDescription p
            , cpiFilters = map (\e -> ClassificationEntryInfo (Config.ceSystem e) (Config.ceValue e) (matchWord (Config.ceMode e))) (Config.cpFilters p)
            }

getLogsHandler :: Maybe Int -> AppM Value
getLogsHandler sinceMaybe = do
    let since = fromMaybe 0 sinceMaybe
    (nextIndex, logLines) <- liftIO $ getLogLines since
    return $
        object
            [ "lines" .= logLines
            , "nextIndex" .= nextIndex
            ]

{- | The usage log after a collector's cursor. 404 on an engine that keeps
none, so a collector can tell "nothing yet" from "never".
-}
getUsageHandler :: Maybe Int -> AppM UsagePage
getUsageHandler after = do
    lg <- requireUsageLog
    liftIO (readUsage lg (fromMaybe 0 after))

{- | Forget the lines a collector kept. Not a change to the engine's data, so
a read-only engine answers it too; 409 when the cursor is from another start.
-}
forgetUsageHandler :: BootId -> Int -> AppM NoContent
forgetUsageHandler boot through = do
    lg <- requireUsageLog
    liftIO (forgetUsage lg boot through)
        >>= either (\msg -> throwError err409{errBody = BSL.fromStrict (T.encodeUtf8 msg)}) (const (pure NoContent))

requireUsageLog :: AppM UsageLog
requireUsageLog =
    asks aeUsageLog
        >>= maybe (throwError err404{errBody = "This engine keeps no usage log: usage_log is off in its [server] configuration"}) pure

postAuth :: LoginRequest -> AppM (Headers '[Header "Set-Cookie" String] Value)
postAuth loginReq = do
    password <- asks aePassword
    case password of
        Nothing ->
            return $ noHeader $ object ["ok" .= True]
        Just pwd ->
            if T.unpack (lrCode loginReq) == pwd
                then return $ addHeader (sessionCookie pwd) $ object ["ok" .= True]
                else
                    throwError err401{errBody = "{\"error\":\"invalid code\"}"}

getActivityInfo :: Text -> Text -> AppM ActivityInfo
getActivityInfo dbName processId = counted Reading dbName (ProcessKey processId) $ do
    (db, _) <- requireDatabaseByName dbName
    licence <- DBHandlers.servedLicence dbName
    result <- either throwServiceError pure (Service.getActivityInfo db processId)
    case fromJSON result of
        Success activityInfo -> return (Service.withholdExchangeAmounts dbName licence activityInfo)
        Error err -> throwError err500{errBody = BSL.fromStrict $ T.encodeUtf8 $ T.pack err}

-- | Refused under a licence that keeps the inventory, since the cells hold the amounts.
getRecipeLines :: Text -> Text -> AppM RecipeLinesAPI
getRecipeLines dbName processId = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    units <- liftIO . DM.getMergedUnitConfig =<< asks aeDbManager
    either throwServiceError pure (recipeLinesOf units db processId)

{- | The row of a child's delivery sheet for one process: null for a process
its model left as the parent has it, or a database read from its files. A 400
says why the model cannot be read against the parent as it is now loaded: the
parent unloaded since the child was divided, or edited so that a process the
model names is gone. Refused under a licence that keeps the inventory, since
the share is the ratio of the block's amounts.
-}
getProcessDivision :: Text -> Text -> AppM (Maybe ProcessDivisionAPI)
getProcessDivision dbName processId = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    ld <- liftIO (getDatabase dbManager dbName) >>= maybe (throwError err404{errBody = databaseNotLoadedBody dbName}) pure
    (pid, _) <- either throwServiceError pure (Service.resolveActivityAndProcessId (ldDatabase ld) processId)
    ref <- maybe (throwError err404{errBody = "Process out of range: " <> BSL.fromStrict (T.encodeUtf8 processId)}) pure (processIdToRef (ldDatabase ld) pid)
    traced <- liftIO (DM.processTraced dbManager ld (prActivity ref, prProduct ref))
    either (\err -> throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 err)}) (pure . fmap division) traced
  where
    division :: (DatabaseConfig, Traced) -> ProcessDivisionAPI
    division (parent, traced) =
        ProcessDivisionAPI
            { pdaParentDatabase = dcName parent
            , pdaParentName = dcDisplayName parent
            , pdaParentProcessId = processRefText (uncurry ProcessRef (trParent traced))
            , pdaParentActivity = trActivity traced
            , pdaShare = trShare traced
            , pdaRule = tracedRule traced
            }

getActivityFlows :: Text -> Text -> AppM [FlowSummary]
getActivityFlows dbName processId = counted Reading dbName (ProcessKey processId) $ do
    (db, _) <- requireDatabaseByName dbName
    withValidatedActivity db processId $ \activity ->
        return $ Service.getActivityFlowSummaries db activity

getActivityInputs :: Text -> Text -> AppM [ExchangeDetail]
getActivityInputs dbName processId = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    withValidatedActivity db processId $ \activity ->
        return $ Service.getActivityInputDetails db activity

getActivityOutputs :: Text -> Text -> AppM [ExchangeDetail]
getActivityOutputs dbName processId = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    withValidatedActivity db processId $ \activity ->
        return $ Service.getActivityOutputDetails db activity

getActivityReferenceProduct :: Text -> Text -> AppM FlowDetail
getActivityReferenceProduct dbName processId = do
    (db, _) <- requireDatabaseByName dbName
    withValidatedActivity db processId $ \activity ->
        case Service.getActivityReferenceProductDetail db activity of
            Nothing -> throwError err404{errBody = "No reference product found"}
            Just refProduct -> return refProduct

getActivityTree :: Text -> Text -> AppM TreeExport
getActivityTree dbName processId = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    maxTreeDepth <- asks aeMaxTreeDepth
    (db, _) <- requireDatabaseByName dbName
    root <- either throwServiceError pure (Service.resolveActivityAndProcessId db processId)
    unitCfg <- liftIO $ getMergedUnitConfig dbManager
    return $ Service.convertToTreeExport db maxTreeDepth (buildLoopAwareTree unitCfg db maxTreeDepth root)

{- | Inventory with optional substitutions; goes through the cross-DB
back-substitution path so dep-DB inventories merge into the response.
@keep@ picks the flows the reader asked for.
-}
activityInventoryCore :: Text -> Text -> (Database -> InventoryExport -> InventoryExport) -> Maybe SubstitutionRequest -> AppM InventoryExport
activityInventoryCore dbName processIdText keep mSub = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    withRequestDatabase dbName mSub $ \db sharedSolver -> do
        (processId, activity) <- resolveOrThrow db processIdText
        sol <- crossDBSolutionFor dbName db sharedSolver processId mSub
        liftIO (Impact.inventoryRefusal dbManager sol) >>= mapM_ (\msg -> throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 msg)})
        (mFlows, mUnits) <- liftIO $ DM.getMergedFlowMetadata dbManager dbName
        checkedSol <- checkedFor (activityName activity) ReadInventory sol
        pure (keep db (Service.convertToInventoryExport db mFlows mUnits processId activity (checkedCutoffs checkedSol) (SharedSolver.inventoryByRow mFlows (checkedSolution checkedSol))))

{- | The flows of an inventory a request's @flow@ and @limit@ keep, the flow read
against the database asked, or a refusal of a negative limit.
-}
inventoryKept :: Maybe Text -> Maybe Int -> AppM (Database -> InventoryExport -> InventoryExport)
inventoryKept mFlow mLimit
    | maybe False (< 0) mLimit = badRequest "limit must be zero or more"
    | otherwise = do
        chemicals <- asks (DM.dmChemSynonyms . aeDbManager)
        pure (\db -> Service.keepInventoryFlows (flowQueryIn chemicals db <$> mFlow) mLimit)

getActivityInventory :: Text -> Text -> Maybe Text -> Maybe Int -> AppM InventoryExport
getActivityInventory dbName processIdText mFlow mLimit = counted Inventorying dbName (ProcessKey processIdText) $ do
    keep <- inventoryKept mFlow mLimit
    activityInventoryCore dbName processIdText keep Nothing

getActivityGraph :: Text -> Text -> Maybe Double -> AppM GraphExport
getActivityGraph dbName processId maybeCutoff = counted Reading dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, sharedSolver) <- requireDatabaseByName dbName
    let cutoffPercent = fromMaybe 1.0 maybeCutoff
    result <- liftIO $ Service.buildActivityGraph db sharedSolver processId cutoffPercent
    either throwServiceError pure result

{- | Supply-chain core (scaling-vector based). 'Nothing' takes the cached
solve; 'Just' applies substitutions via the cross-DB resolver.
-}
activitySupplyChainCore ::
    Text ->
    Text ->
    Maybe Text ->
    Maybe Int ->
    Maybe Double ->
    Maybe Int ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    Maybe SubstitutionRequest ->
    AppM SupplyChainResponse
activitySupplyChainCore dbName processIdText nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam includeEdgesParam mSub = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    presets <- asks aeClassificationPresets
    withRequestDatabase dbName mSub $ \db sharedSolver -> do
        let edges = if fromMaybe False includeEdgesParam then Service.WithEdges else Service.EntriesOnly
        refusing <- liftIO (DM.refusingDatabases dbManager ReadInventory)
        scf <-
            either badRequest pure $
                buildSupplyChainFilter
                    refusing
                    presets
                    nameFilter
                    limitParam
                    minQuantity
                    offsetParam
                    maxDepthParam
                    locationFilter
                    productFilter
                    presetParam
                    classSystems
                    classValues
                    classModes
                    sortParam
                    orderParam
                    edges
        case maybe [] srSubstitutions mSub of
            [] -> do
                unitCfg <- liftIO $ DM.getMergedUnitConfig dbManager
                result <- liftIO $ Service.getSupplyChain unitCfg (DM.managerGeographies dbManager) (DM.mkDepSolverLookup dbManager) (DM.getGapIndex dbManager) db dbName sharedSolver processIdText scf
                either throwServiceError pure result
            subs -> do
                unitCfg <- liftIO $ DM.getMergedUnitConfig dbManager
                (processId, _) <- resolveOrThrow db processIdText
                scalingResult <-
                    liftIO $
                        Service.computeScalingVectorWithSubstitutionsCrossDB
                            unitCfg
                            (DM.mkDepSolverLookup dbManager)
                            db
                            dbName
                            sharedSolver
                            processId
                            subs
                case scalingResult of
                    Left err -> throwServiceError err
                    Right root -> do
                        eResp <-
                            liftIO $
                                Service.buildSupplyChainFromScalingVectorCrossDB
                                    unitCfg
                                    (DM.managerGeographies dbManager)
                                    (DM.mkDepSolverLookup dbManager)
                                    (DM.getGapIndex dbManager)
                                    db
                                    dbName
                                    processId
                                    root
                                    scf
                        either throwServiceError pure eResp

getActivitySupplyChain ::
    Text ->
    Text ->
    Maybe Text ->
    Maybe Int ->
    Maybe Double ->
    Maybe Int ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    AppM SupplyChainResponse
getActivitySupplyChain dbName processIdText nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam includeEdgesParam =
    counted Reading dbName (ProcessKey processIdText) $
        activitySupplyChainCore dbName processIdText nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam includeEdgesParam Nothing

{- | Aggregate endpoint with accumulating field-level validation (a single
request can report invalid `scope` and invalid `aggregate` together).
-}
getActivityAggregate ::
    Text ->
    Text ->
    Maybe Text ->
    Maybe Bool ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    Maybe Text ->
    Maybe Text ->
    AppM Aggregation
getActivityAggregate dbName processId scopeParam isInputParam maxDepthParam fnameParam fnameNotParam funitParam presetParam fclassParams ftargetParam fconsumerParam fconsumerNotParam fexchangeTypeParam freferenceParam groupByParam aggregateParam = counted Inventorying dbName (ProcessKey processId) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    presets <- asks aeClassificationPresets
    (db, sharedSolver) <- requireDatabaseByName dbName
    let parseScope = \case
            Just "direct" -> V.Success Agg.ScopeDirect
            Just "supply_chain" -> V.Success Agg.ScopeSupplyChain
            Just "biosphere" -> V.Success Agg.ScopeBiosphere
            Just "consumption" -> V.Success Agg.ScopeConsumption
            _ -> V.failure "scope must be one of: direct | supply_chain | biosphere | consumption"
        parseExType = \case
            Nothing -> V.Success Nothing
            Just raw -> case parseExchangeKind raw of
                Just k -> V.Success (Just k)
                Nothing -> V.failure ("filter_exchange_type must be one of: " <> exchangeKindChoices)
        parseAgg = \case
            Nothing -> V.Success Agg.AggSum
            Just "sum_quantity" -> V.Success Agg.AggSum
            Just "count" -> V.Success Agg.AggCount
            Just "share" -> V.Success Agg.AggShare
            Just other -> V.failure ("aggregate must be one of: sum_quantity | count | share (got " <> other <> ")")
    (scope, exchangeType, aggFn) <-
        case V.toEither $ (,,) <$> parseScope scopeParam <*> parseExType fexchangeTypeParam <*> parseAgg aggregateParam of
            Left errs -> throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 (T.intercalate "; " (NE.toList errs)))}
            Right v -> pure v
    case Agg.exchangeTypeScopeError scope exchangeType of
        Just msg -> throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 msg)}
        Nothing -> return ()
    presetFilters <- either badRequest pure (Config.expandClassificationPreset presets presetParam)
    explicitFilters <- either badRequest pure (traverse readSystemValue fclassParams)
    refusing <- liftIO (DM.refusingDatabases dbManager ReadInventory)
    let params =
            Agg.AggregateParams
                { Agg.apScope = scope
                , Agg.apIsInput = isInputParam
                , Agg.apMaxDepth = maxDepthParam
                , Agg.apFilterName = fnameParam
                , Agg.apFilterNameNot = maybe [] (map T.strip . T.splitOn ",") fnameNotParam
                , Agg.apFilterUnit = funitParam
                , Agg.apFilterClassifications = presetFilters ++ explicitFilters
                , Agg.apFilterTargetName = ftargetParam
                , Agg.apFilterConsumer = fconsumerParam
                , Agg.apFilterConsumerNot = maybe [] (map T.strip . T.splitOn ",") fconsumerNotParam
                , Agg.apFilterExchangeType = exchangeType
                , Agg.apFilterIsReference = freferenceParam
                , Agg.apGroupBy = groupByParam
                , Agg.apAggregate = aggFn
                , Agg.apWithheld = refusing
                }
    unitCfg <- liftIO $ getMergedUnitConfig dbManager
    (mFlows, mUnits) <- liftIO $ DM.getMergedFlowMetadata dbManager dbName
    result <- liftIO $ Agg.aggregate unitCfg (DM.managerGeographies dbManager) mFlows mUnits db dbName sharedSolver (DM.mkDepSolverLookup dbManager) (DM.getGapIndex dbManager) processId params
    either throwServiceError pure result

{- | LCIA single-method core. GET passes a top-flows param and logs;
POST carries substitutions or parameter values instead and skips logging.
-}
activityLCIACore :: Text -> Text -> DM.CollectionName -> Text -> Maybe Int -> Maybe SubstitutionRequest -> AppM LCIAResult
activityLCIACore dbName processIdText collectionName methodIdText topFlowsParam mSub = do
    dbManager <- asks aeDbManager
    withRequestDatabase dbName mSub $ \db sharedSolver -> do
        method <- loadMethodInCollection collectionName methodIdText
        (processId, activity) <- resolveOrThrow db processIdText
        let functionalUnit = Service.functionalUnitIn db activity
        sol <- crossDBSolutionFor dbName db sharedSolver processId mSub
        checkedSol <- checkedFor (activityName activity) SeeDetailedScores sol
        ls <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores checkedSol)
        resultE <- liftIO $ computeCategoryResult dbManager dbName collectionName db ls functionalUnit (fromMaybe 5 topFlowsParam) Nothing method
        result <- either scoringError pure resultE
        when (isNothing mSub) $ liftIO $ logLCIAResult result method
        licence <- DBHandlers.servedLicence dbName
        basis <- liftIO (activityBasis dbManager collectionName sol mSub)
        pure (Service.withholdMisses dbName licence (Service.withholdContributors dbName licence result)){lrBasis = Just basis}

getActivityLCIA :: Text -> Text -> DM.CollectionName -> Text -> Maybe Int -> AppM LCIAResult
getActivityLCIA dbName processIdText collectionName methodIdText topFlowsParam =
    counted Scoring dbName (ProcessKey processIdText) $
        activityLCIACore dbName processIdText collectionName methodIdText topFlowsParam Nothing

postActivityLCIA :: Text -> Text -> DM.CollectionName -> Text -> SubstitutionRequest -> AppM LCIAResult
postActivityLCIA dbName processIdText collectionName methodIdText subReq =
    counted Scoring dbName (ProcessKey processIdText) $
        activityLCIACore dbName processIdText collectionName methodIdText Nothing (Just subReq)

{- | Sensitivity sweep: rank-1 perturbations on the root scaling, scored
through the cross-DB graph (regional CFs on dep DBs still apply).
-}
postActivitySensitivity :: Text -> Text -> DM.CollectionName -> Text -> SensitivityRequest -> AppM SensitivityResponse
postActivitySensitivity dbName processIdText collectionName methodIdText senReq = counted Scoring dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    dbManager <- asks aeDbManager
    (db, sharedSolver) <- requireDatabaseByName dbName
    method <- loadMethodInCollection collectionName methodIdText
    (processId, activity) <- resolveOrThrow db processIdText
    let functionalUnit = Service.functionalUnitIn db activity
    eRes <- liftIO $ Service.computeSensitivities db sharedSolver processId (srPerturbations senReq)
    (baselineX, perResults) <- either throwServiceError pure eRes
    let scaleToSolution = Impact.solutionOfScaling dbManager db dbName
        buildEntry baselineLcia (p, eitherX) = case eitherX of
            Left err -> pure (PerturbedEntry p (Left err))
            Right x' -> do
                eSol <- scaleToSolution x'
                case eSol of
                    Left err -> pure (PerturbedEntry p (Left err))
                    Right sol ->
                        Impact.checkSolution dbManager SeeDetailedScores sol >>= \case
                            Left refusal -> pure (PerturbedEntry p (Left (chainRefusalSentence (activityName activity) refusal)))
                            Right checkedSol -> do
                                ls <- Impact.licencedSolution dbManager SeeDetailedScores checkedSol
                                eLcia <- computeCategoryResult dbManager dbName collectionName db ls functionalUnit 5 Nothing method
                                pure $ case eLcia of
                                    Left err -> PerturbedEntry p (Left err)
                                    Right lcia -> PerturbedEntry p (Right (lcia, lrScore lcia - lrScore baselineLcia))
    eBaselineSol <- liftIO $ scaleToSolution baselineX
    baselineSol <-
        either
            (\err -> throwError err422{errBody = BSL.fromStrict $ T.encodeUtf8 err})
            pure
            eBaselineSol
    baselineChecked <- checkedFor (activityName activity) SeeDetailedScores baselineSol
    baselineLs <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores baselineChecked)
    eBaselineLcia <-
        liftIO $
            computeCategoryResult dbManager dbName collectionName db baselineLs functionalUnit 5 Nothing method
    baselineLcia <- either scoringError pure eBaselineLcia
    perturbed <-
        liftIO $
            mapConcurrently (buildEntry baselineLcia) perResults
    basis <- liftIO (activityBasis dbManager collectionName baselineSol Nothing)
    pure
        SensitivityResponse
            { srBaseline = baselineLcia{lrBasis = Just basis}
            , srPerturbed = perturbed
            , srCutoffInputs = cutoffShown (checkedCutoffs baselineChecked)
            , srWithheldCutoffs = cutoffWithheld (checkedCutoffs baselineChecked)
            , srFunctionalUnit = functionalUnit
            }

{- | A process's scores as a function of the parameters named, for a program to
compute at any of their values without asking again ('ReducedModel' says how).
It shows the amounts and formulas of the processes they move, so their database
must grant reading its inventory.
-}
postReducedModel :: Text -> Text -> DM.CollectionName -> Maybe Bool -> ReducedModelRequest -> AppM ReducedModel
postReducedModel dbName processIdText collectionName mExcludeLT ReducedModelRequest{rmqParameters = names} = counted Scoring dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    when (null names) $ badRequest "Name at least one parameter: the model is a function of those."
    dbManager <- asks aeDbManager
    (db, solver) <- requireDatabaseByName dbName
    (root, rootActivity) <- resolveOrThrow db processIdText
    let functionalUnit = Service.functionalUnitIn db rootActivity
    (methods, scoringSets) <- loadCollection collectionName
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    free <- either throwServiceError pure (traverse (\ParameterName{pnProcess = process, pnName = name} -> (,name) <$> traverse (fmap fst . Service.resolveActivityAndProcessId db) process) names)
    moving <- either (either (badRequest . describeParameterRefusal) unprocessable) pure (RM.columns unitCfg db root free)
    let suppliers = S.toList (S.fromList [s | (_, column) <- moving, (s, _) <- RM.columnTechnosphere column])
    maybe (pure ()) badRequest (beyondModelBounds (length moving) (length suppliers))
    let ltMode = longTermModeFromExclude (fromMaybe False mExcludeLT)
    atDefaults <- liftIO . Impact.withLongTermPolicy dbManager ltMode =<< solutionWithDeps dbName db solver root
    let frame = SupplierFrame{sfName = dbName, sfRootName = dbName, sfDatabase = db, sfSolver = solver, sfCollection = collectionName, sfMethods = methods, sfLongTerm = ltMode, sfRoot = atDefaults}
    baseline <- methodScores frame =<< checkedFor (activityName rootActivity) SeeDetailedScores atDefaults
    ScoredSets{scComputed = computable, scFailed = failed} <- liftIO $ computeAllScoringSets scoringSets (M.fromList (zip (map methodName methods) baseline))
    factorsAt <- emissionFactors frame
    answered <- supplierAnswers frame (map (movingProcess . fst) moving) suppliers
    let modelFrame = ModelFrame{mfDatabase = db, mfScaling = reachedScaling (NE.head (SharedSolver.csScalings atDefaults)), mfSuppliers = M.fromList [(s, (i, saConversion a)) | (i, (s, a)) <- zip [0 ..] answered], mfFactors = factorsAt}
    either unprocessable pure $ do
        processes <- traverse (modelProcess modelFrame) moving
        sets <- traverse (modelScoringSet methods . fst) computable
        parameters <- zipWithM (freeParameter db) names free
        pure
            ReducedModel
                { rdmMethods = [ReducedMethod (methodId m) (methodName m) (methodUnit m) | m <- methods]
                , rdmExcludeLongTerm = ltMode == ExcludeLongTerm
                , rdmBaseline = baseline
                , rdmFunctionalUnit = functionalUnit
                , rdmParameters = parameters
                , rdmProcesses = processes
                , rdmSuppliers = [ModelSupplier (supplierText db s) (supplierDatabase dbName s) (saScores a) (saScalings a) | (s, a) <- answered]
                , rdmScoringSets = sets
                , rdmScoringErrors = failed
                }

postFormulaCheck :: Text -> FormulaCheckRequest -> AppM FormulaCheckResponse
postFormulaCheck dbName request = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    unitCfg <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    either throwServiceError pure (Service.checkFormulaAt unitCfg db request)

getDatabaseParameters :: Text -> AppM [ParameterAPI]
getDatabaseParameters dbName = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    pure (Service.parametersForAPI (dbParameters db))

unprocessable :: Text -> AppM a
unprocessable msg = throwError err422{errBody = BSL.fromStrict (T.encodeUtf8 msg)}

{- | What the suppliers of a process's lines are scored against: the database
holding the process, the methods, the long-term mode, and the root's own
solution. A process of another database than the root's is read on the root's
path: by the root's flow metadata and flat factors, and that database's located
ones.
-}
data SupplierFrame = SupplierFrame
    { sfName :: !Text
    , sfRootName :: !Text
    -- ^ the root's database, whose flow metadata the scores read
    , sfDatabase :: !Database
    , sfSolver :: !SharedSolver
    , sfCollection :: !DM.CollectionName
    , sfMethods :: ![Method]
    , sfLongTerm :: !LongTermMode
    , sfRoot :: !SharedSolver.CrossDBSolution
    }

-- | Each method's score of a solution, in the order of the methods.
methodScores :: SupplierFrame -> CheckedSolution -> AppM [Double]
methodScores SupplierFrame{sfRootName = rootName, sfDatabase = db, sfCollection = collectionName, sfMethods = methods} sol = do
    dbManager <- asks aeDbManager
    byId <- liftIO (batchedScoresFor dbManager rootName collectionName db sol methods)
    either scoringError pure (traverse (`resolveBatchedScore` byId) methods)

-- | Each method's factor on an emission of the frame's database, by its row and the process emitting it, as the root's score reads it.
emissionFactors :: SupplierFrame -> AppM (Int32 -> ProcessId -> [Double])
emissionFactors SupplierFrame{sfName = dbName, sfRootName = rootName, sfDatabase = db, sfCollection = collectionName, sfMethods = methods, sfLongTerm = ltMode, sfRoot = root} = do
    dbManager <- asks aeDbManager
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    tables <- liftIO (buildPerDbSetTables dbManager collectionName (SharedSolver.csScalings root) methods)
    -- A frame is moved only onto a database its root reaches ('splitProcess refuses the others), so every frame has its tables.
    own <- maybe (scoringError ("The root's score does not reach the database " <> dbName <> ".")) (pure . partTables) (find ((== dbName) . partName) tables)
    (mFlows, mUnits) <- liftIO (DM.getMergedFlowMetadata dbManager rootName)
    either scoringError pure (Method.Mapping.rowFactorsOf unitCfg mUnits mFlows ltMode db own (partTables <$> tables) (map methodId methods))

{- | What one more unit of each supplier gives, with the scaling it solves to of
each of these processes of the root's database. A supplier no loaded database
holds adds nothing, and is left out.

Each supplier is solved 64 at a time, and its solution is given the databases
of the root's, with nothing in those it does not reach: a method is then scored
on the path the root's score takes.
-}
supplierAnswers :: SupplierFrame -> [ProcessId] -> [RM.Supplier] -> AppM [(RM.Supplier, SupplierAnswer)]
supplierAnswers frame@SupplierFrame{sfName = dbName, sfDatabase = db, sfSolver = solver, sfLongTerm = ltMode, sfRoot = root} pids suppliers = do
    dbManager <- asks aeDbManager
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    let depLookup = DM.mkDepSolverLookup dbManager
        rootShape = SharedSolver.csScalings root

        -- One more unit of each of a database's suppliers: the scores, and the scaling of that database it solves to.
        solved :: Database -> Text -> SharedSolver -> Int -> [ProcessId] -> AppM [([Double], U.Vector Double)]
        solved sdb name ssolver depth supplied = fmap concat . forM (Matrix.chunksOf 64 supplied) $ \chunk -> do
            sols <- either unprocessable pure . sequence =<< liftIO (SharedSolver.goWithDeps unitCfg depLookup sdb name ssolver (map (Right . unitDemand sdb) chunk) depth)
            -- A supplier the root reaches at zero is not among the root's cut-offs: its own chain is checked.
            forM (zip chunk sols) $ \(supplier, sol) -> do
                shaped <- liftIO (Impact.withLongTermPolicy dbManager ltMode (shapedLike rootShape sol))
                scores <- methodScores frame =<< checkedFor (activityName (dbActivities sdb V.! fromIntegral supplier)) SeeDetailedScores shaped
                pure (scores, reachedScaling (NE.head (SharedSolver.csScalings sol)))

        answersIn :: Text -> [RM.Supplier] -> AppM [(RM.Supplier, SupplierAnswer)]
        answersIn name group
            | name == dbName = do
                let within = [p | RM.Within p <- group]
                got <- solved db dbName solver 0 within
                pure [(RM.Within p, SupplierAnswer 1 scores [Matrix.processScaling db v q | q <- pids]) | (p, (scores, v)) <- zip within got]
            | otherwise =
                liftIO (depLookup name) >>= \case
                    Nothing -> pure []
                    Just (depDb, depSolver) -> do
                        found <-
                            either unprocessable (pure . concat) . sequence $
                                [ fmap (\(p, conversion) -> (s, p, conversion)) . maybeToList <$> Matrix.inSupplierUnit unitCfg name depDb (uncurry ProcessRef key) (StatedAmount unit 1)
                                | s@(RM.Elsewhere _ key unit) <- group
                                ]
                        got <- solved depDb name depSolver 1 [p | (_, p, _) <- found]
                        pure [(s, SupplierAnswer conversion scores (map (const 0) pids)) | ((s, _, conversion), (scores, _)) <- zip found got]
    concat <$> traverse (uncurry answersIn) (M.toList (NE.toList <$> groupInOrder [(supplierDatabase dbName s, s) | s <- suppliers]))

-- | What one more unit of a supplier gives: the factor to the unit its lines state, its scores, and each moving process's scaling.
data SupplierAnswer = SupplierAnswer
    { saConversion :: !Double
    , saScores :: ![Double]
    , saScalings :: ![Double]
    }

-- | What the moving processes are written against: the suppliers by their position and conversion, and each emission's factors.
data ModelFrame = ModelFrame
    { mfDatabase :: !Database
    , mfScaling :: !(U.Vector Double)
    , mfSuppliers :: !(M.Map RM.Supplier (Int, Double))
    , mfFactors :: !(Int32 -> ProcessId -> [Double])
    }

-- | The refusal of a model too large to send, if it is.
beyondModelBounds :: Int -> Int -> Maybe Text
beyondModelBounds processes suppliers
    | processes > RM.maxProcesses || processes * suppliers > RM.maxEntries =
        Just $
            T.concat
                [ "These parameters move "
                , T.pack (show processes)
                , " processes, supplied by "
                , T.pack (show suppliers)
                , ": a model holds at most "
                , T.pack (show RM.maxProcesses)
                , " processes, and "
                , T.pack (show RM.maxEntries)
                , " for the two counts multiplied. Name fewer parameters."
                ]
    | otherwise = Nothing

-- | One unit of a process's product, as a demand on its database.
unitDemand :: Database -> ProcessId -> Matrix.Demand
unitDemand db p = Matrix.Demand (U.generate (fromIntegral (dbActivityCount db)) (\c -> if c == fromIntegral (dbActivityIndex db V.! fromIntegral p) then 1 else 0))

{- | A supplier's solution given the databases of the root's, the root first and
at zero where the supplier does not reach it, so it is scored on the root's path.
-}
shapedLike :: NonEmpty Reached -> SharedSolver.CrossDBSolution -> SharedSolver.CrossDBSolution
shapedLike rootShape sol =
    sol{SharedSolver.csScalings = NE.appendList headed [SharedSolver.atZero r | r <- NE.toList rootShape, S.notMember (reachedName r) seen]}
  where
    root :: Reached
    root = NE.head rootShape

    reached, headed :: NonEmpty Reached
    reached = SharedSolver.csScalings sol
    headed = if reachedName (NE.head reached) == reachedName root then reached else SharedSolver.atZero root NE.<| reached

    seen :: S.Set Text
    seen = S.fromList (map reachedName (NE.toList headed))

supplierDatabase :: Text -> RM.Supplier -> Text
supplierDatabase rootName = \case
    RM.Within _ -> rootName
    RM.Elsewhere name _ _ -> name

supplierText :: Database -> RM.Supplier -> Text
supplierText db = \case
    RM.Within p -> processIdToText db p
    RM.Elsewhere _ (act, prod) _ -> UUID.toText act <> "_" <> UUID.toText prod

formulaTree :: Text -> Either Text Expr.Formula
formulaTree = first Expr.describeRefusal . Expr.readFormula Expr.Volca

modelLine :: Double -> Maybe Text -> Either Text ModelLine
modelLine stored formula = ModelLine stored <$> traverse formulaTree formula

modelBinding :: (Text, Text) -> Either Text ModelBinding
modelBinding (name, formula) = ModelBinding (T.toLower name) <$> formulaTree formula

-- | A moving process's column, its lines written against the suppliers the model answers.
modelProcess :: ModelFrame -> (Moving, RM.Column) -> Either Text ModelProcess
modelProcess ModelFrame{mfDatabase = db, mfScaling = x0, mfSuppliers = suppliers, mfFactors = factorsAt} (process, column) = do
    bindings <- traverse modelBinding (movingBindings process)
    reference <- ModelReference <$> traverse exchangeLine outputs <*> traverse exchangeLine selfLoops <*> traverse exchangeLine inputs
    technosphere <- sequence [ModelInput i (RM.entryFactor e * conversion) <$> entryLine e | (s, e) <- RM.columnTechnosphere column, Just (i, conversion) <- [M.lookup s suppliers]]
    biosphere <- traverse (\(row, e) -> ModelEmission (factorsAt row pid) <$> entryLine e) (RM.columnBiosphere column)
    pure
        ModelProcess
            { mprProcessId = processIdToText db pid
            , mprName = activityName (dbActivities db V.! fromIntegral pid)
            , mprScaling = Matrix.processScaling db x0 pid
            , mprValues = M.fromList [(name, value) | (name, Fixed value) <- M.toList (movingInputs process)]
            , mprParameters = M.fromList [(name, i) | (name, Free i) <- M.toList (movingInputs process)]
            , mprBindings = bindings
            , mprReference = reference
            , mprTechnosphere = technosphere
            , mprBiosphere = biosphere
            }
  where
    pid = movingProcess process
    NormLines{nlOutputs = outputs, nlSelfLoops = selfLoops, nlInputs = inputs} = RM.columnReference column

    exchangeLine :: Exchange -> Either Text ModelLine
    exchangeLine ex = modelLine (exchangeAmount ex) (efText <$> exchangeFormula ex)

    entryLine :: RM.Entry -> Either Text ModelLine
    entryLine e = modelLine (RM.entryStored e) (RM.entryFormula e)

-- | A scoring set as formulas over the category totals.
modelScoringSet :: [Method] -> ScoringSet -> Either Text ModelScoringSet
modelScoringSet methods ss = do
    computed <- traverse modelBinding (Expr.settledInOrder Expr.Volca (0 <$ ssVariables ss) (M.toList (ssComputed ss)))
    scores <- traverse formulaTree (ssScores ss)
    pure
        ModelScoringSet
            { mssName = ssName ss
            , mssUnit = ssUnit ss
            , mssVariables = M.fromList [(T.toLower variable, i) | (variable, category) <- M.toList (ssVariables ss), Just i <- [M.lookup category byName]]
            , mssComputed = computed
            , mssNormalization = M.mapKeys T.toLower (ssNormalization ss)
            , mssWeighting = M.mapKeys T.toLower (ssWeighting ss)
            , mssScores = scores
            , mssDisplayMultiplier = fromMaybe 1 (ssDisplayMultiplier ss)
            }
  where
    byName :: M.Map Text Int
    byName = M.fromList (zip (map methodName methods) [0 ..])

-- | A parameter the model is a function of, as the request named it and as its process or database defines it.
freeParameter :: Database -> ParameterName -> (Maybe ProcessId, Text) -> Either Text FreeParameter
freeParameter db ParameterName{pnProcess = processText} (process, name) =
    case Service.parametersForAPI (M.filterWithKey (\key _ -> T.toLower key == T.toLower name) defined) of
        [shown] -> Right (FreeParameter processText shown)
        _ -> Left ("parameter '" <> name <> "' is not one name")
  where
    defined = maybe (dbParameters db) (activityParameters . (dbActivities db V.!) . fromIntegral) process

getActivityLCIABatch :: Text -> Text -> DM.CollectionName -> Maybe Bool -> Maybe Bool -> Maybe Int -> AppM LCIABatchResult
getActivityLCIABatch dbName processIdText collectionName mExcludeLT mLines mTop =
    counted Scoring dbName (ProcessKey processIdText) $
        activityLCIABatchH dbName processIdText collectionName (PanelAsk Nothing (longTermModeFromExclude (fromMaybe False mExcludeLT)) (scoreLinesFrom mLines) mTop)

postActivityLCIABatch :: Text -> Text -> DM.CollectionName -> Maybe Bool -> Maybe Bool -> Maybe Int -> SubstitutionRequest -> AppM LCIABatchResult
postActivityLCIABatch dbName processIdText collectionName mExcludeLT mLines mTop subReq =
    counted Scoring dbName (ProcessKey processIdText) $
        activityLCIABatchH dbName processIdText collectionName (PanelAsk (Just subReq) (longTermModeFromExclude (fromMaybe False mExcludeLT)) (scoreLinesFrom mLines) mTop)

scoreLinesFrom :: Maybe Bool -> ScoreLines
scoreLinesFrom = \case
    Just True -> WithLines
    _ -> WithoutLines

postActivityInventory :: Text -> Text -> Maybe Text -> Maybe Int -> SubstitutionRequest -> AppM InventoryExport
postActivityInventory dbName processIdText mFlow mLimit subReq = counted Inventorying dbName (ProcessKey processIdText) $ do
    keep <- inventoryKept mFlow mLimit
    activityInventoryCore dbName processIdText keep (Just subReq)

postActivitySupplyChain ::
    Text ->
    Text ->
    Maybe Text ->
    Maybe Int ->
    Maybe Double ->
    Maybe Int ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    SubstitutionRequest ->
    AppM SupplyChainResponse
postActivitySupplyChain dbName processIdText nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam includeEdgesParam subReq =
    counted Reading dbName (ProcessKey processIdText) $
        activitySupplyChainCore dbName processIdText nameFilter limitParam minQuantity offsetParam maxDepthParam locationFilter productFilter presetParam classSystems classValues classModes sortParam orderParam includeEdgesParam (Just subReq)

getActivityConsumers ::
    Text ->
    Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    Maybe Text ->
    [Text] ->
    [Text] ->
    [Text] ->
    Maybe Int ->
    Maybe Int ->
    Maybe Int ->
    Maybe Text ->
    Maybe Text ->
    Maybe Bool ->
    AppM ConsumersResponse
getActivityConsumers dbName processIdText nameFilter locationFilter productFilter presetParam classSystems classValues classModes limitParam offsetParam maxDepthParam sortParam orderParam includeEdgesParam = counted Reading dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    presets <- asks aeClassificationPresets
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    ClassificationFilters{cfKept = classifications, cfLeftOut = excluded} <- either badRequest pure (mergeClassFilters presets presetParam classSystems classValues classModes)
    let cnf =
            Service.ConsumerFilter
                { Service.cnfCore =
                    Service.ActivityFilterCore
                        { Service.afcName = nameFilter
                        , Service.afcLocation = locationFilter
                        , Service.afcProduct = productFilter
                        , Service.afcClassifications = classifications
                        , Service.afcExcluded = Service.withoutBlanks Service.noExclusions{Service.exClassifications = excluded}
                        , Service.afcLimit = limitParam
                        , Service.afcOffset = offsetParam
                        , Service.afcSort = sortParam
                        , Service.afcOrder = Service.sortOrderOf orderParam
                        }
                , Service.cnfMaxDepth = maxDepthParam
                , Service.cnfEdges = if fromMaybe False includeEdgesParam then Service.WithEdges else Service.EntriesOnly
                }
    either throwServiceError pure (Service.getConsumers (DM.managerGeographies dbManager) db dbName processIdText cnf)

getActivityPathTo :: Text -> Text -> Maybe Text -> Maybe Text -> AppM Value
getActivityPathTo dbName processIdText targetParam targetIdParam = activityPathToCore dbName processIdText targetParam targetIdParam Nothing

-- | The path under parameter values and swaps, the chain the supply-chain POST lists.
postActivityPathTo :: Text -> Text -> Maybe Text -> Maybe Text -> SubstitutionRequest -> AppM Value
postActivityPathTo dbName processIdText targetParam targetIdParam req = activityPathToCore dbName processIdText targetParam targetIdParam (Just req)

activityPathToCore :: Text -> Text -> Maybe Text -> Maybe Text -> Maybe SubstitutionRequest -> AppM Value
activityPathToCore dbName processIdText targetParam targetIdParam mSub = counted Reading dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    target <- case (targetParam, targetIdParam) of
        (Just name, Nothing) -> pure (Service.TargetNamed (Service.NamePattern name))
        (Nothing, Just pid) -> pure (Service.TargetProcess pid)
        (Just _, Just _) -> badRequest "Name the target by 'target' or by 'target-id', not both"
        (Nothing, Nothing) -> badRequest "Missing the target: 'target' for part of its name, or 'target-id' for its process id"
    withRequestDatabase dbName mSub $ \db solver -> do
        unitCfg <- liftIO $ DM.getMergedUnitConfig dbManager
        refusing <- liftIO (DM.refusingDatabases dbManager ReadInventory)
        result <- liftIO $ Service.getPathTo unitCfg (DM.managerGeographies dbManager) (DM.mkDepSolverLookup dbManager) refusing db dbName solver processIdText (maybe [] srSubstitutions mSub) target
        case result of
            -- The sentence says which target found no path, and why; the shared mapping would drop it.
            Left (Service.ActivityNotFound msg) ->
                throwError err404{errBody = BSL.fromStrict $ T.encodeUtf8 msg}
            Left err -> throwServiceError err
            Right val -> return val

{- | The consumers, inside a root's upstream, of one process it lists: each
with its part of the process's quantity and the lines it buys it on.
-}
getChainConsumers :: Text -> Text -> Maybe Text -> Maybe Double -> AppM ChainConsumers
getChainConsumers dbName processIdText ofParam minQuantity = chainConsumersCore dbName processIdText ofParam minQuantity Nothing

-- | The consumers under parameter values and swaps, in the chain the supply-chain POST lists.
postChainConsumers :: Text -> Text -> Maybe Text -> Maybe Double -> SubstitutionRequest -> AppM ChainConsumers
postChainConsumers dbName processIdText ofParam minQuantity req = chainConsumersCore dbName processIdText ofParam minQuantity (Just req)

chainConsumersCore :: Text -> Text -> Maybe Text -> Maybe Double -> Maybe SubstitutionRequest -> AppM ChainConsumers
chainConsumersCore dbName processIdText ofParam minQuantity mSub = counted Reading dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    dbManager <- asks aeDbManager
    target <- maybe (badRequest "Missing 'of': the process id of the upstream process whose consumers to list, as the upstream list gives it") pure ofParam
    withRequestDatabase dbName mSub $ \db solver -> do
        unitCfg <- liftIO $ DM.getMergedUnitConfig dbManager
        refusing <- liftIO (DM.refusingDatabases dbManager ReadInventory)
        result <- liftIO $ Service.getChainConsumers unitCfg (DM.managerGeographies dbManager) (DM.mkDepSolverLookup dbManager) refusing minQuantity db dbName solver processIdText (maybe [] srSubstitutions mSub) target
        case result of
            -- The sentence says why the process has no consumers to list; the shared mapping would drop it.
            Left (Service.ActivityNotFound msg) ->
                throwError err404{errBody = BSL.fromStrict $ T.encodeUtf8 msg}
            Left err -> throwServiceError err
            Right answer -> return answer

-- | One activity against another, in this database or in another loaded one.
getActivityComparison :: Text -> Text -> Maybe Text -> Maybe Text -> AppM ActivityComparison
getActivityComparison dbName processIdText otherProcessParam otherDbParam =
    counted Comparing dbName (ProcessKey processIdText)
        . maybe id (counted Comparing (fromMaybe dbName otherDbParam) . ProcessKey) otherProcessParam
        $ do
            mapM_ (DBHandlers.refuseUnlessGranted ReadInventory) (dbName : maybeToList otherDbParam)
            otherProcessId <-
                maybe
                    (throwError err400{errBody = "Missing required 'other_process_id' query parameter"})
                    pure
                    otherProcessParam
            (db, _) <- requireDatabaseByName dbName
            (otherDb, _) <- requireDatabaseByName (fromMaybe dbName otherDbParam)
            either throwServiceError (pure . Compare.compareActivities) $
                Compare.Sides
                    <$> Compare.resolveProcess db processIdText
                    <*> Compare.resolveProcess otherDb otherProcessId

{- | Whether one activity already says what each change says, the changes
written as a comparison writes them. Not a use of the activity: it answers a
question about changes, and the usage log counts what people compute.
-}
postChangesPresent :: Text -> Text -> ChangesQuery -> AppM ChangesPresence
postChangesPresent dbName processIdText query = do
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    either throwServiceError (pure . (`Compare.changesPresent` query)) (Compare.resolveProcess db processIdText)

{- | Make one activity say each change it does not say yet, the changes
written as a comparison writes them, and say what came of each. A change the
activity already says, or says otherwise, is left as it is; one no edit can
make is reported with its reason. Every edit lands in one write, refused as a
direct edit of the activity would be.
-}
postApplyChanges :: Text -> Text -> ChangesQuery -> AppM ChangesApplied
postApplyChanges dbName processIdText query = do
    DBHandlers.guardMutation
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    process <- either throwServiceError pure (Compare.resolveProcess db processIdText)
    dbManager <- asks aeDbManager
    origin <- httpOrigin
    ctx <- liftIO (authorContext dbManager db)
    case Compare.applicableChanges ctx process query of
        (applied, []) -> pure applied
        (applied, edits) ->
            liftIO (editExchanges dbManager dbName origin (statedFrom (cqNote query) (cqSource query)) processIdText edits)
                >>= either DBHandlers.refuseWrite (const (pure applied))

getDatabaseComparison :: Text -> Maybe Text -> Maybe Int -> AppM DatabaseComparison
getDatabaseComparison dbName otherDbParam limitParam = do
    mapM_ (DBHandlers.refuseUnlessGranted ReadInventory) (dbName : maybeToList otherDbParam)
    otherName <-
        maybe
            (throwError err400{errBody = "Missing required 'other_database' query parameter"})
            pure
            otherDbParam
    (db, _) <- requireDatabaseByName dbName
    (otherDb, _) <- requireDatabaseByName otherName
    pure $ maybe id Compare.limitComparison limitParam (Compare.compareDatabases (Compare.Sides db otherDb))

{- | The pairs of 'getDatabaseComparison' without what differs inside them, each
with what puts the other database's score per unit of the base one's product.
No inventory is read out, so no more is asked than to score.
-}
getScorePairs :: Text -> Maybe Text -> AppM ScorePairs
getScorePairs dbName otherDbParam = do
    otherName <-
        maybe
            (throwError err400{errBody = "Missing required 'other_database' query parameter"})
            pure
            otherDbParam
    when (otherName == dbName) $
        throwError err400{errBody = "A database compared with itself says nothing; name another database"}
    (db, _) <- requireDatabaseByName dbName
    (otherDb, _) <- requireDatabaseByName otherName
    units <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    pure (Compare.scorePairs units (Compare.Sides db otherDb))

{- | Each asked process of the database with what its score is multiplied by to
be per one unit of the caller's choosing. An id that names no process is listed
apart, and the others are answered all the same.
-}
postScoreUnits :: Text -> ScoreUnitsRequest -> AppM ScoreUnits
postScoreUnits dbName (ScoreUnitsRequest unit processIds) = do
    when (null processIds) $
        throwError err400{errBody = "Name at least one process in 'processIds'"}
    (db, _) <- requireDatabaseByName dbName
    units <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    pure (Compare.scoreUnits units unit db processIds)

{- | Several processes of the database side by side. An id that names no process
is listed apart, and the others are answered all the same.
-}
postVariants :: Text -> VariantsRequest -> AppM VariantsComparison
postVariants dbName ask = countedEach Comparing dbName (map ProcessKey . answeredFor) $ do
    forM_ (variantsRefusal "processIds" (vrqProcessIds ask)) $ \why ->
        throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 why)}
    DBHandlers.refuseUnlessGranted ReadInventory dbName
    (db, _) <- requireDatabaseByName dbName
    units <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    pure (compareVariants units (vrqUnit ask) db (vrqProcessIds ask))

-- | What a caller asks a comparison of two method collections for.
data MethodComparisonAsk = MethodComparisonAsk
    { mcaCollection :: !DM.CollectionName
    , mcaOther :: !DM.CollectionName
    , mcaPairs :: ![Text]
    , mcaCategory :: !(Maybe Text)
    , mcaLimit :: !(Maybe Int)
    }

data MethodComparisonFailure
    = CollectionMissing !Text ![Text]
    | PairsRefused !CompareMethods.CompareMethodsRefusal

-- | The reference data a comparison of method collections reads names, places and units through.
methodComparisonContext :: DatabaseManager -> IO CompareMethods.CompareMethodsContext
methodComparisonContext manager =
    CompareMethods.CompareMethodsContext
        <$> DM.getMergedSynonymDB manager
        <*> DM.getMergedCompartmentMap manager
        <*> DM.getMergedUnitConfig manager
        <*> pure (dmLocationHierarchy manager)

{- | The one reading of a comparison of two method collections, shared by the
route and the assistant tool so the two cannot answer differently.
-}
runMethodComparison :: DatabaseManager -> MethodComparisonAsk -> IO (Either MethodComparisonFailure MethodCollectionComparison)
runMethodComparison manager request = do
    loaded <- readTVarIO (dmLoadedMethods manager)
    ctx <- methodComparisonContext manager
    pure $ do
        let loadedNamed (DM.CollectionName name) = maybe (Left (CollectionMissing name (M.keys loaded))) Right (M.lookup name loaded)
        cols <- Compare.Sides <$> loadedNamed (mcaCollection request) <*> loadedNamed (mcaOther request)
        forced <- first PairsRefused (traverse CompareMethods.parseForcedPair (mcaPairs request))
        comparison <- first PairsRefused (CompareMethods.compareCollections ctx forced (maybe CompareMethods.EveryCategory CompareMethods.OneCategory (mcaCategory request)) cols)
        pure (maybe id CompareMethods.limitMethodComparison (mcaLimit request) comparison)

{- | The one reading of what a loaded method collection holds, shared by the
route and the assistant tool. 'Left' names the loaded collections when it is
not one of them.
-}
runMethodProfile :: DatabaseManager -> DM.CollectionName -> IO (Either Text MethodCollectionProfile)
runMethodProfile manager (DM.CollectionName name) = do
    loaded <- readTVarIO (dmLoadedMethods manager)
    ctx <- methodComparisonContext manager
    pure (maybe (Left (collectionNotLoadedMessage name (M.keys loaded))) (Right . CompareMethods.profileCollection ctx) (M.lookup name loaded))

getMethodCollectionProfile :: DM.CollectionName -> AppM MethodCollectionProfile
getMethodCollectionProfile collection = do
    manager <- asks aeDbManager
    liftIO (runMethodProfile manager collection)
        >>= either (\msg -> throwError err404{errBody = BSL.fromStrict (T.encodeUtf8 msg)}) pure

getMethodCollectionComparison :: DM.CollectionName -> Maybe DM.CollectionName -> [Text] -> Maybe Text -> Maybe Int -> AppM MethodCollectionComparison
getMethodCollectionComparison collection otherParam forcedPairs categoryParam limitParam = do
    other <-
        maybe
            (throwError err400{errBody = "Missing required 'other_collection' query parameter"})
            pure
            otherParam
    manager <- asks aeDbManager
    liftIO (runMethodComparison manager MethodComparisonAsk{mcaCollection = collection, mcaOther = other, mcaPairs = forcedPairs, mcaCategory = categoryParam, mcaLimit = limitParam})
        >>= either failed pure
  where
    failed :: MethodComparisonFailure -> AppM a
    failed (CollectionMissing name loaded) = throwError err404{errBody = collectionNotLoadedBody name loaded}
    failed (PairsRefused r) = throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 (CompareMethods.refusalMessage r))}

getContributingFlows :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> Maybe Int -> Maybe Double -> Maybe Bool -> AppM ContributingFlowsResult
getContributingFlows dbName processIdText collectionName methodIdText bySubstanceParam limitParam coverParam mExcludeLT = counted Contributing dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    cut <- either badRequest pure (rowCut 20 limitParam coverParam)
    withActivityAndMethod dbName collectionName processIdText methodIdText $ \db sharedSolver actProcessId activity method -> do
        dbManager <- asks aeDbManager
        let functionalUnit = Service.functionalUnitIn db activity
            ltMode = longTermModeFromExclude (fromMaybe False mExcludeLT)
        (mFlows, _) <- liftIO $ DM.getMergedFlowMetadata dbManager dbName
        sol <-
            solutionWithDeps dbName db sharedSolver actProcessId
                >>= liftIO . Impact.withLongTermPolicy dbManager ltMode
        checkedSol <- checkedFor (activityName activity) SeeDetailedScores sol
        let cutoffs = checkedCutoffs checkedSol
        tables <- liftIO $ DM.mapMethodToTablesCached dbManager dbName collectionName db method
        liftIO $ warnUnknownInventoryFlows ("contributing-flows " <> methodName method) mFlows (SharedSolver.csInventory sol)
        score <- liftIO (Impact.scoreSolution dbManager collectionName method tables checkedSol) >>= either scoringError pure
        ls <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores checkedSol)
        -- As in 'licencedTopFlows': no row asked, nothing walked, and no line beside the rows.
        lc <-
            if listsNoRow cut
                then pure Impact.LicencedContributions{Impact.lcRows = [], Impact.lcUnknown = [], Impact.lcWithheld = []}
                else liftIO (Impact.licencedContributionsOf dbManager collectionName method tables ls) >>= either scoringError pure
        basis <- liftIO (activityBasis dbManager collectionName sol Nothing)
        let withheld = map Impact.psScore (Impact.lcWithheld lc)
            (perFlow, perSubstance)
                | fromMaybe False bySubstanceParam = ([], substanceRows score (rankRows scContribution withheld cut (bySubstance (Impact.lcRows lc))))
                | otherwise = (topContributorRows (Explain.flowMatchKind tables) score (rankRows fcContribution withheld cut (Impact.lcRows lc)), [])
        return
            ContributingFlowsResult
                { cfrMethod = methodName method
                , cfrUnit = methodUnit method
                , cfrTotalScore = score
                , cfrTopFlows = perFlow
                , cfrTopSubstances = perSubstance
                , cfrWithheldDatabases = Service.withheldShares score (Impact.lcWithheld lc)
                , cfrCutoffInputs = cutoffShown cutoffs
                , cfrWithheldCutoffs = cutoffWithheld cutoffs
                , cfrBasis = basis
                , cfrFunctionalUnit = functionalUnit
                }

getContributingActivities :: Text -> Text -> DM.CollectionName -> Text -> Maybe Int -> Maybe Double -> Maybe Bool -> AppM ContributingActivitiesResult
getContributingActivities dbName processIdText collectionName methodIdText limitParam coverParam mExcludeLT = counted Contributing dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    cut <- either badRequest pure (rowCut 10 limitParam coverParam)
    withActivityAndMethod dbName collectionName processIdText methodIdText $ \db sharedSolver actProcessId activity method -> do
        dbManager <- asks aeDbManager
        let functionalUnit = Service.functionalUnitIn db activity
            ltMode = longTermModeFromExclude (fromMaybe False mExcludeLT)
        sol <-
            solutionWithDeps dbName db sharedSolver actProcessId
                >>= liftIO . Impact.withLongTermPolicy dbManager ltMode
        checkedSol <- checkedFor (activityName activity) SeeDetailedScores sol
        let cutoffs = checkedCutoffs checkedSol
        tables <- liftIO $ DM.mapMethodToTablesCached dbManager dbName collectionName db method
        contributions <-
            liftIO (Impact.processContributionsOf dbManager collectionName method tables checkedSol)
                >>= either scoringError pure
        withheld <- liftIO (Impact.withheldDatabases dbManager SeeDetailedScores sol)
        basis <- liftIO (activityBasis dbManager collectionName sol Nothing)
        liftIO $ activitiesResult dbManager dbName Heading{hdName = methodName method, hdUnit = methodUnit method, hdCutoffs = cutoffs, hdBasis = basis, hdFunctionalUnit = functionalUnit} cut (Impact.splitProcessParts withheld contributions)

-- | What a list of contributions answers for, as the answer names it.
data Heading = Heading
    { hdName :: Text
    , hdUnit :: Text
    , hdCutoffs :: Cutoffs
    -- ^ The cut-offs of the solution the list is read from
    , hdBasis :: ScoreBasis
    -- ^ What the score the list adds up to rests on
    , hdFunctionalUnit :: FunctionalUnit
    -- ^ What the score the list adds up to is for
    }

{- | The biggest contributing activities of a score, from every activity's
part of it. The parts are the terms of the score, so their sum is it, with the
line of each dependency that keeps its detail. Those are set aside before the
ranking, so a page is never short of the processes it could show.
-}
activitiesResult ::
    DatabaseManager ->
    -- | root DB name
    Text ->
    Heading ->
    RowCut ->
    Impact.ProcessParts ->
    IO ContributingActivitiesResult
activitiesResult dbManager dbName heading cut Impact.ProcessParts{Impact.ppShown = contributions, Impact.ppWithheld = withheld} = do
    (mFlows, mUnits) <- DM.getMergedFlowMetadata dbManager dbName
    rows <- mapM (mkCrossDBContrib dbManager dbName mFlows mUnits score) top
    pure
        ContributingActivitiesResult
            { carMethod = hdName heading
            , carUnit = hdUnit heading
            , carTotalScore = score
            , carActivities = rows
            , carWithheldDatabases = Service.withheldShares score withheld
            , carCutoffInputs = cutoffShown (hdCutoffs heading)
            , carWithheldCutoffs = cutoffWithheld (hdCutoffs heading)
            , carBasis = hdBasis heading
            , carFunctionalUnit = hdFunctionalUnit heading
            }
  where
    score :: Double
    score = sum (M.elems contributions) + sum (map Impact.psScore withheld)

    top :: [Ranked ((Text, ProcessId), Double)]
    top = rankRows snd (map Impact.psScore withheld) cut (M.toList contributions)

-- | Why a split between groups has no answer.
data GroupFailure
    = -- | The request does not read: a group without a filter, a reading or a group that is not one
      GroupsMisread !Text
    | -- | What was asked has no answer: a chain that cannot be cut or weighed, or that reaches inputs only a database not loaded would supply
      GroupsRefused !Text
    | -- | A score could not be computed: the collection's tables disagree
      GroupScoringFailed !Text
    | -- | A database the request reads keeps its detail to itself
      GroupsWithheld !Text

-- | The reading and the groups a request names.
data GroupsAsked
    = -- | Each group's own emissions: a group may keep substances
      OwnEmissionsOf !(Groups.Groups Groups.GroupFilter)
    | -- | Each group's whole chain below the first process of a group met: a group keeps processes only
      WholeChainOf !(Groups.Groups Groups.ProcessFilter)

attributionOf :: GroupsAsked -> Groups.Attribution
attributionOf = \case
    OwnEmissionsOf _ -> Groups.OwnEmissions
    WholeChainOf _ -> Groups.WholeChainBelowFirstMatch

groupNamesIn :: GroupsAsked -> [Text]
groupNamesIn = \case
    OwnEmissionsOf gs -> map Groups.groupName (Groups.groupList gs)
    WholeChainOf gs -> map Groups.groupName (Groups.groupList gs)

groupNamedIn :: GroupsAsked -> Text -> Either Text Groups.GroupIndex
groupNamedIn = \case
    OwnEmissionsOf gs -> Groups.groupNamed gs
    WholeChainOf gs -> Groups.groupNamed gs

-- | The reading and groups a request names, or why they are refused.
readGroups :: Maybe Text -> [GroupSpec] -> Either Text GroupsAsked
readGroups word specs = do
    attribution <- traverse Groups.readAttribution word
    askedAs attribution =<< Groups.groups =<< traverse readGroup specs

{- | Groups under the reading named. Left out, it is the whole chain, unless
a group keeps substances: only its own emissions can be split by substance,
so that is the one reading left. The group-contributions answer says it was
taken, and the tools' description of the reading says it for the others.
Named, the whole chain refuses a group that keeps substances.
-}
askedAs :: Maybe Groups.Attribution -> Groups.Groups Groups.GroupFilter -> Either Text GroupsAsked
askedAs attribution gs = case attribution of
    Just Groups.OwnEmissions -> Right (OwnEmissionsOf gs)
    Just Groups.WholeChainBelowFirstMatch -> maybe (Left keepsSubstances) (Right . WholeChainOf) (Groups.onlyProcesses gs)
    Nothing -> Right (maybe (OwnEmissionsOf gs) WholeChainOf (Groups.onlyProcesses gs))
  where
    keepsSubstances :: Text
    keepsSubstances =
        "Group '"
            <> T.intercalate "', '" [Groups.groupName g | g <- Groups.groupList gs, isJust (Groups.emissionCriteriaOfGroup (Groups.groupFilterOf g))]
            <> "' keeps substances, which only the own-emissions reading splits: in the whole chain below a process, which group a substance emitted further up goes to has no one answer. Ask attribution own, or leave it out."

-- | One group as a request writes it, or why it is refused.
readGroup :: GroupSpec -> Either Text (Groups.Group Groups.GroupFilter)
readGroup GroupSpec{gspName = name, gspFilter = f} =
    first (\why -> "Group '" <> name <> "': " <> why) $ do
        classes <- traverse moded (fromMaybe [] (gfsClassifications f))
        emission <- traverse readFlowCriteria (gfsFlow f)
        Groups.Group name <$> Groups.groupFilter (Groups.Criteria (gfsName f) (gfsProduct f) (gfsLocation f) (splitByMode classes)) emission
  where
    moded :: GroupClassification -> Either Text ModedFilter
    moded GroupClassification{gclSystem = system, gclValue = value, gclMode = mode} = ModedFilter system value <$> readClassificationMode mode

-- | The substance a group keeps, as a request writes it: a way to read its name says nothing without the name.
readFlowCriteria :: GroupFlowSpec -> Either Text Groups.EmissionCriteria
readFlowCriteria GroupFlowSpec{gflName = name, gflMatch = match, gflMedium = medium} = case (T.strip <$> name, match) of
    (named, Just _) | maybe True T.null named -> Left "Its substance says how to read a name ('match') but names none."
    (named, _) -> do
        reading <- maybe (Right Groups.IsTheSubstance) Groups.readSubstanceMatch match
        pure (Groups.EmissionCriteria ((reading,) <$> named) medium)

{- | A root as a split between groups reads it: its database, solver and
process, what its scores are for, the long-term policy of its solution and
the collection its scores are read in.
-}
data GroupRoot = GroupRoot
    { grName :: !Text
    , grDatabase :: !Database
    , grSolver :: !SharedSolver
    , grProcess :: !ProcessId
    , grFunctionalUnit :: !FunctionalUnit
    , grLongTerm :: !LongTermMode
    , grCollection :: !DM.CollectionName
    }

-- | The root a group route names by its path and query.
groupRootOf :: Text -> Database -> SharedSolver -> ProcessId -> Activity -> DM.CollectionName -> Maybe Bool -> GroupRoot
groupRootOf dbName db solver pid activity collectionName mExcludeLT =
    GroupRoot
        { grName = dbName
        , grDatabase = db
        , grSolver = solver
        , grProcess = pid
        , grFunctionalUnit = Service.functionalUnitIn db activity
        , grLongTerm = longTermModeFromExclude (fromMaybe False mExcludeLT)
        , grCollection = collectionName
        }

-- | A root's solution, how it splits, and its parts.
data GroupSplit = GroupSplit
    { gsSolution :: !CheckedSolution
    , gsSplit :: !Groups.Split
    , gsParts :: !Groups.Parts
    }

{- | The root's solution under its long-term policy, where each of its
processes or emissions goes, and its parts in the reading asked. A process of
a database whose licence withholds its detail goes to no group.
-}
splitIntoGroups :: DatabaseManager -> GroupRoot -> GroupsAsked -> ExceptT GroupFailure IO GroupSplit
splitIntoGroups dbManager root wanted = do
    reached@RootReached{rrSolution = sol} <- rootReached dbManager root
    basis <- liftIO (emissionBasis dbManager root reached)
    let split = splitAs (assignedIn dbManager root reached) (Groups.masked . map (Groups.reachOf basis . Groups.groupFilterOf) . Groups.groupList) wanted
    GroupSplit sol split <$> partsUnder dbManager root (checkedSolution sol) split

{- | How the groups asked split a solution, by the assignment of processes and
the masks of emissions given: the whole chain by process; the own emissions
by process when no group keeps a substance, by emission when one does.
-}
splitAs :: (Groups.Groups Groups.ProcessFilter -> Groups.Assigned) -> (Groups.Groups Groups.GroupFilter -> Groups.Masked) -> GroupsAsked -> Groups.Split
splitAs assign mask = \case
    WholeChainOf gs -> Groups.WholeChain (assign gs)
    OwnEmissionsOf gs -> maybe (Groups.OwnByEmission (mask gs)) (Groups.OwnByProcess . assign) (Groups.onlyProcesses gs)

-- | What a split by emission reads a group's reach from, for this root.
emissionBasis :: DatabaseManager -> GroupRoot -> RootReached -> IO Groups.EmissionBasis
emissionBasis dbManager GroupRoot{grName = dbName, grProcess = pid} RootReached{rrSolution = sol, rrWithheld = withheld} = do
    (mFlows, _) <- DM.getMergedFlowMetadata dbManager dbName
    pure
        Groups.EmissionBasis
            { Groups.ebGeographies = DM.managerGeographies dbManager
            , Groups.ebChemicals = dmChemSynonyms dbManager
            , Groups.ebFlows = mFlows
            , Groups.ebRoot = (dbName, pid)
            , Groups.ebWithheld = withheld
            , Groups.ebReached = Groups.summedByName (SharedSolver.csScalings (checkedSolution sol))
            }

-- | The root's solution under its long-term policy, and the databases it reaches whose licence withholds their detail.
data RootReached = RootReached
    { rrSolution :: !CheckedSolution
    , rrWithheld :: ![Text]
    }

rootReached :: DatabaseManager -> GroupRoot -> ExceptT GroupFailure IO RootReached
rootReached dbManager GroupRoot{grName = dbName, grDatabase = db, grSolver = solver, grProcess = pid, grLongTerm = ltMode} = do
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    sol <- liftIO . Impact.withLongTermPolicy dbManager ltMode =<< withExceptT GroupsRefused (ExceptT (SharedSolver.computeInventoryMatrixWithDepsCached unitCfg (DM.mkDepSolverLookup dbManager) db dbName solver pid))
    let refused = GroupsRefused . chainRefusalSentence (activityName (dbActivities db V.! fromIntegral pid))
    checkedSol <- withExceptT refused (ExceptT (Impact.checkSolution dbManager SeeDetailedScores sol))
    RootReached checkedSol <$> liftIO (Impact.withheldDatabases dbManager SeeDetailedScores sol)

{- | A part of a root's checked solution, as 'Groups.assembled' reads it: a part
reaches no more than the whole, so the root's check holds for it, and so do
the root's cut-offs.
-}
partIn :: BioFlowDB -> CheckedSolution -> Groups.Scalings -> CheckedSolution
partIn mFlows sol part = reshaped (\whole -> Groups.assembled mFlows whole part) sol

-- | Where each process the root reaches goes: the first group it answers; the root, and a withheld database's processes, to none.
assignedIn :: DatabaseManager -> GroupRoot -> RootReached -> Groups.Groups Groups.ProcessFilter -> Groups.Assigned
assignedIn dbManager GroupRoot{grName = dbName, grProcess = pid} RootReached{rrSolution = sol, rrWithheld = withheld} gs =
    Groups.Assigned gs (M.mapWithKey assigned (Groups.summedByName (SharedSolver.csScalings (checkedSolution sol))))
  where
    assigned :: Text -> (Database, Matrix.Vector) -> Groups.Assignment
    assigned name (d, _)
        | name `elem` withheld = Groups.unassigned d
        | otherwise = Groups.assignment (Groups.firstGroup (DM.managerGeographies dbManager) d gs) (if name == dbName then Just pid else Nothing) d

-- | The parts of the root's solution as it splits.
partsUnder :: DatabaseManager -> GroupRoot -> SharedSolver.CrossDBSolution -> Groups.Split -> ExceptT GroupFailure IO Groups.Parts
partsUnder dbManager GroupRoot{grDatabase = db, grProcess = pid} sol = \case
    Groups.OwnByProcess assignments -> pure (Groups.ownEmissionParts assignments sol)
    Groups.OwnByEmission m -> pure (Groups.emissionParts m (Groups.summedByName (SharedSolver.csScalings sol)))
    Groups.WholeChain assignments -> do
        unitCfg <- liftIO (getMergedUnitConfig dbManager)
        demand <- withExceptT GroupsRefused (except (Matrix.buildDemandVector db pid))
        withExceptT GroupsRefused (ExceptT (Groups.firstMatchParts (Groups.Solving unitCfg (DM.mkDepSolverLookup dbManager) holding) sol demand assignments))
  where
    holding :: forall a. IO a -> IO a
    holding act = withMVar (DM.dmFactorisationLock dbManager) (const act)

{- | A root's score split between groups, every method of the collection at
once, as the route and the assistant tool answer it.
-}
groupContributionsOf :: DatabaseManager -> GroupRoot -> [Method] -> GroupsRequest -> IO (Either GroupFailure GroupContributions)
groupContributionsOf dbManager root methods GroupsRequest{grqAttribution = word, grqGroups = specs} = runExceptT $ do
    wanted <- withExceptT GroupsMisread (except (readGroups word specs))
    GroupSplit{gsSolution = sol, gsParts = parts} <- splitIntoGroups dbManager root wanted
    (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
    total <- scored sol
    rest <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores (partIn mFlows sol (Groups.partsRest parts)))
    restScores <- scored (Impact.lsShown rest)
    withheld <- forM (Impact.lsWithheld rest) $ \p -> WithheldScores (Impact.wpDatabase p) <$> scored (Impact.wpSolution p)
    groupScores <- traverse (scored . partIn mFlows sol) (Groups.partsGroups parts)
    pure
        GroupContributions
            { gctAttribution = Groups.attributionWord (attributionOf wanted)
            , gctMethods = [ReducedMethod (methodId m) (methodName m) (methodUnit m) | m <- methods]
            , gctTotal = total
            , gctGroups = zipWith3 (\name scores taken -> GroupPart name scores (Groups.takenCount taken)) (groupNamesIn wanted) groupScores (Groups.partsTaken parts)
            , gctRest = restScores
            , gctWithheldDatabases = withheld
            , gctFunctionalUnit = grFunctionalUnit root
            }
  where
    -- Each method's score of a solution, by the method's id.
    scored :: CheckedSolution -> ExceptT GroupFailure IO (M.Map Text Double)
    scored sol = do
        byId <- liftIO (batchedScoresFor dbManager (grName root) (grCollection root) (grDatabase root) sol methods)
        withExceptT GroupScoringFailed (except (M.fromList <$> traverse (\m -> (UUID.toText (methodId m),) <$> resolveBatchedScore m byId) methods))

{- | The processes of a group, or of the rest, each with its part of one
method's score, and the root's solution they were read from. For their own
emissions, each process's own part: split by emission, the part of the
emissions it gives the group, so one process may be in a group and in the
rest. For the whole chain, each process of the group that receives something
with all it brings, and for the rest each process's own part. They add up to
the part.
-}
groupMembersOf :: DatabaseManager -> GroupRoot -> Method -> GroupMembersRequest -> IO (Either GroupFailure GroupMembers)
groupMembersOf dbManager root method request = runExceptT $ do
    wanted <- withExceptT GroupsMisread (except (readGroups (gmqAttribution request) (gmqGroups request)))
    target <- withExceptT GroupsMisread (except (traverse (groupNamedIn wanted) (gmqGroup request)))
    GroupSplit{gsSolution = sol, gsSplit = split, gsParts = parts} <- splitIntoGroups dbManager root wanted
    let collectionName = grCollection root
    (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
    tables <- liftIO (DM.mapMethodToTablesCached dbManager (grName root) collectionName (grDatabase root) method)
    withheld <- liftIO (Impact.withheldDatabases dbManager SeeDetailedScores (checkedSolution sol))
    let ownParts s = withExceptT GroupScoringFailed (ExceptT (Impact.processContributionsOf dbManager collectionName method tables s))
        -- Each process of the group wanted, or of the rest: its own part. A
        -- withheld database's processes go to no group, so only the rest
        -- names those databases.
        withheldIn = Impact.splitProcessParts (if isNothing target then withheld else [])
        inTarget assigned = withheldIn . M.filterWithKey (\key _ -> Groups.groupOfProcess assigned (Groups.summedByName (SharedSolver.csScalings (checkedSolution sol))) key == target)
    members <- case (split, target) of
        (Groups.OwnByProcess assigned, _) -> inTarget assigned <$> ownParts sol
        (Groups.OwnByEmission _, _) -> withheldIn <$> (ownParts . partIn mFlows sol =<< partOf parts target)
        (Groups.WholeChain assigned, Nothing) -> inTarget assigned <$> ownParts (partIn mFlows sol (Groups.partsRest parts))
        (Groups.WholeChain _, Just (Groups.GroupIndex g)) -> do
            taken <- maybe (throwE (GroupsRefused "The group asked has no part in this split.")) pure (Groups.partsTaken parts !? g)
            weights <- wholeChainWeights dbManager root mFlows ownParts sol
            entries <- withExceptT GroupsRefused (except (Groups.entryParts weights taken))
            pure Impact.ProcessParts{Impact.ppShown = M.fromListWith (+) entries, Impact.ppWithheld = []}
    pure (GroupMembers sol members)

-- | The part of a group, or the rest's.
partOf :: Groups.Parts -> Maybe Groups.GroupIndex -> ExceptT GroupFailure IO Groups.Scalings
partOf parts = \case
    Nothing -> pure (Groups.partsRest parts)
    Just (Groups.GroupIndex g) -> maybe (throwE (GroupsRefused "The group asked has no part in this split.")) pure (Groups.partsGroups parts !? g)

{- | The flows of a group's part, or of the rest's, each with its part of one
method's score, as 'getContributingFlows' lists those of a whole score: the
flows of a database whose licence withholds its detail are never listed, only
that database's line, and a database the part holds nothing of has none. A
group can hold one process's own emissions, so its flows are that process's
exchange amounts read through the factors: as for the lines of a process, a
database keeping those amounts is withheld too, and the root's refused. The
cut-off inputs and the basis are the root's, read before any part is.
-}
groupFlowsOf :: DatabaseManager -> GroupRoot -> Method -> GroupMembersRequest -> IO (Either GroupFailure ContributingFlowsResult)
groupFlowsOf dbManager root method request = runExceptT $ do
    wanted <- withExceptT GroupsMisread (except (readGroups (gmqAttribution request) (gmqGroups request)))
    target <- withExceptT GroupsMisread (except (traverse (groupNamedIn wanted) (gmqGroup request)))
    licence <- liftIO (DM.databaseLicence dbManager (grName root))
    mapM_ (throwE . GroupsWithheld) (licenceRefusal ReadInventory (grName root) =<< licence)
    GroupSplit{gsSolution = sol, gsParts = parts} <- splitIntoGroups dbManager root wanted
    let collectionName = grCollection root
    let cutoffs = checkedCutoffs sol
    keeping <- liftIO ((<>) <$> DM.refusingDatabases dbManager SeeDetailedScores <*> DM.refusingDatabases dbManager ReadInventory)
    basis <- liftIO (activityBasis dbManager collectionName (checkedSolution sol) Nothing)
    (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
    tables <- liftIO (DM.mapMethodToTablesCached dbManager (grName root) collectionName (grDatabase root) method)
    part <- partIn mFlows sol <$> partOf parts target
    score <- withExceptT GroupScoringFailed (ExceptT (Impact.scoreSolution dbManager collectionName method tables part))
    top <- withExceptT GroupScoringFailed (ExceptT (licencedTopFlows dbManager collectionName method tables (Impact.partitionByLicence mFlows keeping part) score (FirstRows (fromMaybe 20 (gmqLimit request)))))
    pure
        ContributingFlowsResult
            { cfrMethod = methodName method
            , cfrUnit = methodUnit method
            , cfrTotalScore = score
            , cfrTopFlows = tfRows top
            , cfrTopSubstances = []
            , cfrWithheldDatabases = filter ((/= 0) . wsContribution) (tfWithheld top)
            , cfrCutoffInputs = cutoffShown cutoffs
            , cfrWithheldCutoffs = cutoffWithheld cutoffs
            , cfrBasis = basis
            , cfrFunctionalUnit = grFunctionalUnit root
            }

{- | A root's score split between groups for one method, as
'groupContributionsOf' splits it, each group's part and the rest's split by
substance on common lines. The rest is what the databases granting their
detail hold of it, each database withholding its detail a line of its own. A
part's flows are read as 'groupFlowsOf' reads them, what a database keeping
its detail or its exchange amounts holds of the part one number: its
substances, its others and that number add up to its score.
-}
groupSubstancesOf :: DatabaseManager -> GroupRoot -> Method -> GroupsRequest -> IO (Either GroupFailure GroupSubstances)
groupSubstancesOf dbManager root method GroupsRequest{grqAttribution = word, grqGroups = specs} = runExceptT $ do
    wanted <- withExceptT GroupsMisread (except (readGroups word specs))
    licence <- liftIO (DM.databaseLicence dbManager (grName root))
    mapM_ (throwE . GroupsWithheld) (licenceRefusal ReadInventory (grName root) =<< licence)
    GroupSplit{gsSolution = sol, gsParts = parts} <- splitIntoGroups dbManager root wanted
    keeping <- liftIO ((<>) <$> DM.refusingDatabases dbManager SeeDetailedScores <*> DM.refusingDatabases dbManager ReadInventory)
    (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
    tables <- liftIO (DM.mapMethodToTablesCached dbManager (grName root) collectionName (grDatabase root) method)
    let scoreOf :: CheckedSolution -> ExceptT GroupFailure IO Double
        scoreOf = scoring . Impact.scoreSolution dbManager collectionName method tables
        flowsOf :: CheckedSolution -> ExceptT GroupFailure IO Impact.LicencedContributions
        flowsOf = scoring . Impact.licencedContributionsOf dbManager collectionName method tables . Impact.partitionByLicence mFlows keeping
    total <- scoreOf sol
    rest <- liftIO (Impact.licencedSolution dbManager SeeDetailedScores (partIn mFlows sol (Groups.partsRest parts)))
    withheld <- scoring (Impact.scoreParts dbManager collectionName method tables (Impact.lsWithheld rest))
    restScore <- scoreOf (Impact.lsShown rest)
    restFlows <- flowsOf (Impact.lsShown rest)
    groupScores <- traverse (scoreOf . partIn mFlows sol) (Groups.partsGroups parts)
    groupFlows <- traverse (flowsOf . partIn mFlows sol) (Groups.partsGroups parts)
    let grid = substanceGrid substancesNamed (map Impact.lcRows (restFlows : groupFlows))
    pure
        GroupSubstances
            { gssAttribution = Groups.attributionWord (attributionOf wanted)
            , gssMethod = methodName method
            , gssUnit = methodUnit method
            , gssTotal = total
            , gssSubstances = [SubstanceNamed name (mediumText <$> medium) | Spelling{spName = name, spMedium = medium} <- sgSubstances grid]
            , gssGroups = zipWith GroupSubstancePart (groupNamesIn wanted) (zipWith (substancePart grid) groupScores groupFlows)
            , gssRest = substancePart grid restScore restFlows
            , gssWithheldDatabases = Service.withheldShares total withheld
            , gssFunctionalUnit = grFunctionalUnit root
            }
  where
    collectionName :: DM.CollectionName
    collectionName = grCollection root
    scoring :: IO (Either Text a) -> ExceptT GroupFailure IO a
    scoring = withExceptT GroupScoringFailed . ExceptT

-- | A part's score and flows on the grid's lines, what a licence withholds of it one number.
substancePart :: SubstanceGrid -> Double -> Impact.LicencedContributions -> SubstancePart
substancePart grid score flows =
    SubstancePart
        { sprScore = score
        , sprCells = [SubstanceCell r c | (r, c) <- M.toList (prCells row)]
        , sprOtherSubstances = prOthers row
        , sprWithheld = sum (map Impact.psScore (Impact.lcWithheld flows))
        }
  where
    row :: PartRow
    row = sgRow grid (Impact.lcRows flows)

{- | The score of one unit of each process the root reaches, with all it
brings upstream, from each process's own score per unit. It does not depend
on the groups: a request reads it once, whatever groups it tries.
-}
wholeChainWeights ::
    DatabaseManager ->
    GroupRoot ->
    BioFlowDB ->
    (CheckedSolution -> ExceptT GroupFailure IO (M.Map (Text, ProcessId) Double)) ->
    CheckedSolution ->
    ExceptT GroupFailure IO (M.Map Text (Database, SharedSolver.Weights))
wholeChainWeights dbManager root mFlows ownParts sol = do
    let reached = Groups.summedByName (SharedSolver.csScalings (checkedSolution sol))
    unitCfg <- liftIO (getMergedUnitConfig dbManager)
    perUnit <- Groups.perUnitByColumn reached <$> ownParts (partIn mFlows sol (Groups.everyProcessOnce reached))
    withExceptT GroupsRefused (ExceptT (SharedSolver.chainWeights unitCfg (DM.mkDepSolverLookup dbManager) perUnit (grName root)))

{- | The groups a process could start, as 'Groups.candidateCriteria' offers
them, or a flow, as 'flowCandidates' does, each added at the end of the
groups asked: its part of one method's score, how many processes it takes
something of, and the products of the heaviest. What each would take is read
before anything is solved: one that takes nothing goes, and of two that take
the same the broader stays; only the first 'candidatesShown' of the rest are
solved. A process is read in its own database, whose licence must grant its
detail. A flow starts groups that keep substances, which only the
own-emissions reading splits: it is the reading taken when none is named.
-}
groupCandidatesOf :: DatabaseManager -> GroupRoot -> Method -> GroupCandidatesRequest -> IO (Either GroupFailure GroupCandidates)
groupCandidatesOf dbManager root method GroupCandidatesRequest{gcqAttribution = word, gcqGroups = specs, gcqCandidate = candidate, gcqCandidateFlow = candidateFlow} = runExceptT $ do
    (attribution, listed) <- withExceptT GroupsMisread . except $ do
        a <- traverse Groups.readAttribution word
        gs <- traverse readGroup specs
        -- No group yet is where a page starts: the candidate is then the first.
        unless (null gs) (void (askedAs a =<< Groups.groups gs))
        pure (a, gs)
    let newestAt = length listed
        newest = Groups.GroupIndex newestAt
    when (newestAt >= Groups.maxGroups) $
        throwE (GroupsRefused ("The list already holds " <> T.pack (show Groups.maxGroups) <> " groups, the most it can: remove one to add another."))
    offered <- offeredBy =<< withExceptT GroupsMisread (except (candidateOf candidate candidateFlow))
    reached@RootReached{rrSolution = sol} <- rootReached dbManager root
    basis <- liftIO (emissionBasis dbManager root reached)
    let scalings = Groups.summedByName (SharedSolver.csScalings (checkedSolution sol))
        -- The listed groups' reaches are read once, whatever group is tried after them.
        listedReaches = map (Groups.reachOf basis . Groups.groupFilterOf) listed
        maskOf gs = Groups.masked (listedReaches ++ map (Groups.reachOf basis . Groups.groupFilterOf) (drop newestAt (Groups.groupList gs)))
        trial (name, groupFilterTried) = do
            group <- Groups.Group (freshName listed name) <$> groupFilterTried
            tried <- askedAs attribution =<< Groups.groups (listed ++ [group])
            pure (group, splitAs (assignedIn dbManager root reached) maskOf tried)
    trials <- withExceptT GroupsRefused (except (traverse trial offered))
    let taking = [(t, takenBy split) | t@(_, split) <- trials]
        takenBy = \case
            Groups.WholeChain assigned -> map Left (Groups.processesOfGroup assigned scalings newest)
            Groups.OwnByProcess assigned -> map Left (Groups.processesOfGroup assigned scalings newest)
            Groups.OwnByEmission m -> map Right (Groups.emissionsTaken m newest scalings)
        kept = take candidatesShown (Groups.distinctTakers taking)
    (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
    tables <- liftIO (DM.mapMethodToTablesCached dbManager (grName root) (grCollection root) (grDatabase root) method)
    let ownParts s = withExceptT GroupScoringFailed (ExceptT (Impact.processContributionsOf dbManager (grCollection root) method tables s))
        wholeChain = \case
            Groups.WholeChain _ -> True
            Groups.OwnByProcess _ -> False
            Groups.OwnByEmission _ -> False
    own <- ownParts sol
    weights <-
        if any (wholeChain . snd) kept
            then Just <$> wholeChainWeights dbManager root mFlows ownParts sol
            else pure Nothing
    candidates <- forM kept $ \(group, split) -> do
        (taken, entries) <- case split of
            Groups.OwnByEmission m -> do
                let taken = Groups.emissionPart m (Just newest) scalings
                (taken,) . M.toList <$> ownParts (partIn mFlows sol taken)
            Groups.OwnByProcess assigned -> do
                taken <- takenIn (checkedSolution sol) split
                pure (taken, [(key, part) | (key, part) <- M.toList own, Groups.groupOfProcess assigned scalings key == Just newest])
            Groups.WholeChain _ -> do
                taken <- takenIn (checkedSolution sol) split
                w <- maybe (throwE (GroupsRefused "The whole chain was not weighed.")) pure weights
                (taken,) <$> withExceptT GroupsRefused (except (Groups.entryParts w taken))
        pure
            GroupCandidate
                { gcdGroup = GroupSpec (Groups.groupName group) (filterSpec (Groups.groupFilterOf group))
                , gcdActivitiesCounted = Groups.takenCount taken
                , gcdScore = sum (map snd entries)
                , gcdExamples = take 3 (nubOrd (mapMaybe (productOf scalings . fst) (sortOn (negate . abs . snd) entries)))
                }
    pure GroupCandidates{gcsMethod = methodName method, gcsUnit = methodUnit method, gcsTotal = sum (M.elems own), gcsCandidates = candidates}
  where
    -- What the newest group takes under a split by process, solved as the reading asks.
    takenIn :: SharedSolver.CrossDBSolution -> Groups.Split -> ExceptT GroupFailure IO Groups.Scalings
    takenIn sol split = do
        parts <- partsUnder dbManager root sol split
        maybe (throwE (GroupsRefused "The group tried has no part in this split.")) pure (lastMay (Groups.partsTaken parts))

    -- The groups a candidate offers, each with the name it would take.
    offeredBy :: Candidate -> ExceptT GroupFailure IO [(Text, Either Text Groups.GroupFilter)]
    offeredBy = \case
        CandidateProcess pidText -> do
            let (dbName, local) = parseSubRef (RootDb (grName root)) pidText
            loaded <- maybe (throwE (GroupsRefused ("The database " <> dbName <> " of the process to group by is not loaded."))) pure =<< liftIO (DM.getDatabase dbManager dbName)
            licence <- liftIO (DM.databaseLicence dbManager dbName)
            mapM_ (throwE . GroupsWithheld) (licenceRefusal SeeDetailedScores dbName =<< licence)
            (_, act) <- withExceptT (GroupsMisread . Service.serviceMessage) (except (Service.resolveScorable (ldDatabase loaded) local))
            pure [(name, Groups.Processes <$> Groups.processFilter criteria) | (name, criteria) <- Groups.candidateCriteria (referenceProductNames (ldDatabase loaded) act) (activityClassification act)]
        CandidateFlow flowIdText -> do
            (mFlows, _) <- liftIO (DM.getMergedFlowMetadata dbManager (grName root))
            flow <- withExceptT GroupsMisread (except (flowNamed mFlows flowIdText))
            pure [(name, Groups.Emissions <$> Groups.emissionFilter criteria) | (name, criteria) <- flowCandidates flow]

    -- The name offered, numbered when a group of the list already has it, so the group adds without a refusal.
    freshName :: [Groups.Group Groups.GroupFilter] -> Text -> Text
    freshName listed name = fromMaybe name (find (`notElem` map Groups.groupName listed) (name : [name <> " " <> T.pack (show k) | k <- [2 :: Int ..]]))

    productOf :: Groups.Scalings -> (Text, ProcessId) -> Maybe Text
    productOf scalings (name, pid) = do
        (d, _) <- M.lookup name scalings
        activity <- dbActivities d V.!? fromIntegral pid
        listToMaybe (referenceProductNames d activity)

    lastMay :: [a] -> Maybe a
    lastMay = fmap NE.last . NE.nonEmpty

-- | What a group is offered from: a process, or a flow.
data Candidate = CandidateProcess !Text | CandidateFlow !Text

-- | The candidate a request names: a process or a flow, exactly one.
candidateOf :: Maybe Text -> Maybe Text -> Either Text Candidate
candidateOf process flow = case (process, flow) of
    (Just p, Nothing) -> Right (CandidateProcess p)
    (Nothing, Just f) -> Right (CandidateFlow f)
    (Just _, Just _) -> Left "Name a process to group by ('candidate') or a flow ('candidate_flow'), not both."
    (Nothing, Nothing) -> Left "Name a process to group by ('candidate') or a flow ('candidate_flow')."

-- | A flow of the loaded databases by its id, or why there is none.
flowNamed :: BioFlowDB -> Text -> Either Text BiosphereFlow
flowNamed flows idText = do
    fid <- maybe (Left ("'" <> idText <> "' is not a flow id.")) Right (UUID.fromText (T.strip idText))
    maybe (Left ("No emission or resource of the databases loaded has the id " <> idText <> ".")) Right (M.lookup fid flows)

{- | The groups a flow could start, the narrowest first, each read as the
substance: this flow in its compartment, then in any; then, when it has a
CAS, the substance of that CAS in its compartment, then in any. A CAS is the
molecule's: that of @Carbon dioxide, fossil@ also takes the biogenic one and
the carbon dioxide taken from the air, so it comes after the flow's own name.
-}
flowCandidates :: BiosphereFlow -> [(Text, Groups.EmissionCriteria)]
flowCandidates flow =
    concat
        [ [(name <> " (" <> mediumText m <> ")", substance name (Just m)) | Just m <- [medium]]
        , [(name, substance name Nothing)]
        , [(name <> " (CAS " <> cas <> ", " <> mediumText m <> ")", substance cas (Just m)) | Just cas <- [casOf], Just m <- [medium]]
        , [(name <> " (CAS " <> cas <> ")", substance cas Nothing) | Just cas <- [casOf]]
        ]
  where
    name :: Text
    name = bfName flow

    medium :: Maybe Medium
    medium = compartmentName <$> bfCompartment flow

    casOf :: Maybe Text
    casOf = casText <$> validCas (bfCAS flow)

    substance :: Text -> Maybe Medium -> Groups.EmissionCriteria
    substance text = Groups.EmissionCriteria (Just (Groups.IsTheSubstance, text))

-- | How many groups a process is offered at most, so the solves a request makes stay few.
candidatesShown :: Int
candidatesShown = 6

-- | The filter as the wire writes it, each classification with the mode it is read in.
filterSpec :: Groups.GroupFilter -> GroupFilterSpec
filterSpec gf =
    GroupFilterSpec
        { gfsName = Groups.crName =<< processes
        , gfsProduct = Groups.crProduct =<< processes
        , gfsLocation = Groups.crLocation =<< processes
        , gfsClassifications = case maybe [] (\c -> map (written "") (cfKept (Groups.crClassifications c)) ++ map (written "not-") (cfLeftOut (Groups.crClassifications c))) processes of
            [] -> Nothing
            classes -> Just classes
        , gfsFlow = flowSpec <$> Groups.emissionCriteriaOfGroup gf
        }
  where
    processes :: Maybe Groups.Criteria
    processes = Groups.processCriteriaOf gf

    written :: Text -> ClassificationFilter -> GroupClassification
    written negation ClassificationFilter{clfSystem = system, clfValue = value, clfMatch = match} = GroupClassification system value (negation <> matchWord match)

    flowSpec :: Groups.EmissionCriteria -> GroupFlowSpec
    flowSpec Groups.EmissionCriteria{Groups.ecSubstance = substance, Groups.ecMedium = medium} =
        GroupFlowSpec
            { gflName = snd <$> substance
            , gflMatch = Groups.substanceMatchWord . fst <$> substance
            , gflMedium = medium
            }

-- | The processes of a group with their parts, and the root's solution they were read from.
data GroupMembers = GroupMembers
    { gmSolution :: !CheckedSolution
    , gmParts :: !Impact.ProcessParts
    }

-- | A failure as the route answers it.
groupFailure :: GroupFailure -> AppM a
groupFailure = \case
    GroupsMisread why -> badRequest why
    GroupsRefused why -> unprocessable why
    GroupScoringFailed why -> scoringError why
    GroupsWithheld why -> throwError err403{errBody = BSL.fromStrict (T.encodeUtf8 why)}

postGroupContributions :: Text -> Text -> DM.CollectionName -> Maybe Bool -> GroupsRequest -> AppM GroupContributions
postGroupContributions dbName processIdText collectionName mExcludeLT request = askingAboutGroup dbName processIdText $ do
    dbManager <- asks aeDbManager
    (db, solver) <- requireDatabaseByName dbName
    (methods, _) <- loadCollection collectionName
    (pid, activity) <- resolveOrThrow db processIdText
    let root = groupRootOf dbName db solver pid activity collectionName mExcludeLT
    liftIO (groupContributionsOf dbManager root methods request)
        >>= either groupFailure pure

{- | A question about the group rooted at a process: counted against the
database, and refused to a caller who may not see detailed scores. Every group
route goes through here, so the rule on who may ask is written once.
-}
askingAboutGroup :: Text -> Text -> AppM a -> AppM a
askingAboutGroup dbName processIdText k = counted Contributing dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    k

-- | A question about the group rooted at a process, under one method.
onGroup :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> (DatabaseManager -> GroupRoot -> Method -> AppM a) -> AppM a
onGroup dbName processIdText collectionName methodIdText mExcludeLT k = askingAboutGroup dbName processIdText $
    withActivityAndMethod dbName collectionName processIdText methodIdText $ \db solver pid activity method -> do
        dbManager <- asks aeDbManager
        k dbManager (groupRootOf dbName db solver pid activity collectionName mExcludeLT) method

postGroupMembers :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> GroupMembersRequest -> AppM ContributingActivitiesResult
postGroupMembers dbName processIdText collectionName methodIdText mExcludeLT request =
    onGroup dbName processIdText collectionName methodIdText mExcludeLT $ \dbManager root method -> do
        GroupMembers{gmSolution = sol, gmParts = members} <- liftIO (groupMembersOf dbManager root method request) >>= either groupFailure pure
        basis <- liftIO (activityBasis dbManager collectionName (checkedSolution sol) Nothing)
        let heading = Heading{hdName = methodName method, hdUnit = methodUnit method, hdCutoffs = checkedCutoffs sol, hdBasis = basis, hdFunctionalUnit = grFunctionalUnit root}
        liftIO (activitiesResult dbManager dbName heading (FirstRows (fromMaybe 10 (gmqLimit request))) members)

postGroupFlows :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> GroupMembersRequest -> AppM ContributingFlowsResult
postGroupFlows dbName processIdText collectionName methodIdText mExcludeLT request =
    onGroup dbName processIdText collectionName methodIdText mExcludeLT $ \dbManager root method ->
        liftIO (groupFlowsOf dbManager root method request) >>= either groupFailure pure

postGroupSubstances :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> GroupsRequest -> AppM GroupSubstances
postGroupSubstances dbName processIdText collectionName methodIdText mExcludeLT request =
    onGroup dbName processIdText collectionName methodIdText mExcludeLT $ \dbManager root method ->
        liftIO (groupSubstancesOf dbManager root method request) >>= either groupFailure pure

postGroupCandidates :: Text -> Text -> DM.CollectionName -> Text -> Maybe Bool -> GroupCandidatesRequest -> AppM GroupCandidates
postGroupCandidates dbName processIdText collectionName methodIdText mExcludeLT request =
    onGroup dbName processIdText collectionName methodIdText mExcludeLT $ \dbManager root method ->
        liftIO (groupCandidatesOf dbManager root method request) >>= either groupFailure pure

getGroupSets :: Text -> AppM [GroupSet]
getGroupSets dbName = do
    (db, _) <- requireDatabaseByName dbName
    either (\why -> throwError err500{errBody = BSL.fromStrict (T.encodeUtf8 why)}) pure (groupSetsOf db)

{- | The sets of groups the binary carries whose classification system at
least one process of the database carries, in the order of
@data/group-sets.json@: the first is the one to open with.
-}
groupSetsOf :: Database -> Either Text [GroupSet]
groupSetsOf db = filter ((`S.member` carried) . gstSystem) <$> first (("The group sets the engine carries do not read: " <>) . T.pack) readyGroupSets
  where
    carried :: S.Set Text
    carried = S.fromList (concatMap (M.keys . activityClassification) (V.toList (dbActivities db)))

-- | The sets of groups the binary carries, read once.
readyGroupSets :: Either String [GroupSet]
readyGroupSets = eitherDecode Builtin.builtinGroupSets

-- | What a single-score route is asked, as its path and query name it.
data ScoreQuery = ScoreQuery
    { sqDbName :: Text
    , sqCollection :: DM.CollectionName
    , sqProcessId :: Text
    , sqRef :: ScoreRef
    , sqExcludeLongTerm :: Maybe Bool
    }

{- | Resolve the activity and the score, solve, then dispatch. A name that
matches nothing is a 404; a score that names something but does not split into
its indicators' parts is a 422. The answer comes back under its heading: the
score's name and unit, and the cut-offs of the solution it was read from.
-}
withActivityAndScore ::
    ScoreQuery ->
    (Score.Source -> Score.ResolvedScore -> CheckedSolution -> IO (Either Score.ScoreRefusal a)) ->
    AppM (Heading, a)
withActivityAndScore ScoreQuery{sqDbName = dbName, sqCollection = collectionName, sqProcessId = processIdText, sqRef = ref, sqExcludeLongTerm = mExcludeLT} k = do
    dbManager <- asks aeDbManager
    (db, sharedSolver) <- requireDatabaseByName dbName
    (methods, scoringSets) <- loadCollection collectionName
    rs <- either refused pure (Score.resolveScore methods scoringSets ref)
    (pid, activity) <- resolveOrThrow db processIdText
    let functionalUnit = Service.functionalUnitIn db activity
    sol <-
        solutionWithDeps dbName db sharedSolver pid
            >>= liftIO . Impact.withLongTermPolicy dbManager (longTermModeFromExclude (fromMaybe False mExcludeLT))
    checkedSol <- checkedFor (activityName activity) SeeDetailedScores sol
    basis <- liftIO (activityBasis dbManager collectionName sol Nothing)
    liftIO (k Score.Source{srcManager = dbManager, srcDbName = dbName, srcDatabase = db, srcCollection = collectionName} rs checkedSol)
        >>= either refused (pure . (,) (scoreHeading rs (checkedCutoffs checkedSol) basis functionalUnit))
  where
    refused :: Score.ScoreRefusal -> AppM b
    refused = \case
        Score.UnknownScore msg -> throwError err404{errBody = utf8Body msg}
        Score.Unsplittable msg -> throwError err422{errBody = utf8Body msg}
        Score.ScoringFailed msg -> scoringError msg

    utf8Body :: Text -> BSL.ByteString
    utf8Body = BSL.fromStrict . T.encodeUtf8

scoreHeading :: Score.ResolvedScore -> Cutoffs -> ScoreBasis -> FunctionalUnit -> Heading
scoreHeading rs cutoffs basis functionalUnit = Heading{hdName = Score.scoreTitle rs, hdUnit = Score.scoreUnit rs, hdCutoffs = cutoffs, hdBasis = basis, hdFunctionalUnit = functionalUnit}

getScoreContributingActivities :: Text -> Text -> DM.CollectionName -> Text -> Text -> Maybe Int -> Maybe Bool -> AppM ContributingActivitiesResult
getScoreContributingActivities dbName processIdText collectionName setName scoreName limitParam mExcludeLT = counted Contributing dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    dbManager <- asks aeDbManager
    (heading, parts) <-
        withActivityAndScore
            ScoreQuery
                { sqDbName = dbName
                , sqCollection = collectionName
                , sqProcessId = processIdText
                , sqRef = ScoreRef{srSet = setName, srScore = scoreName}
                , sqExcludeLongTerm = mExcludeLT
                }
            ( \src score sol -> do
                withheld <- Impact.withheldDatabases dbManager SeeDetailedScores (checkedSolution sol)
                fmap (Impact.splitProcessParts withheld) <$> Score.activityParts src score sol
            )
    liftIO $ activitiesResult dbManager dbName heading (FirstRows (fromMaybe 10 limitParam)) parts

getScoreContributingFlows :: Text -> Text -> DM.CollectionName -> Text -> Text -> Maybe Int -> Maybe Bool -> AppM ContributingFlowsResult
getScoreContributingFlows dbName processIdText collectionName setName scoreName limitParam mExcludeLT = counted Contributing dbName (ProcessKey processIdText) $ do
    DBHandlers.refuseUnlessGranted SeeDetailedScores dbName
    (heading, Score.ScoreFlows{Score.sfTotal = total, Score.sfRows = rows, Score.sfWithheld = withheld}) <-
        withActivityAndScore
            ScoreQuery
                { sqDbName = dbName
                , sqCollection = collectionName
                , sqProcessId = processIdText
                , sqRef = ScoreRef{srSet = setName, srScore = scoreName}
                , sqExcludeLongTerm = mExcludeLT
                }
            (Score.licencedFlowParts "contributing-flows")
    pure
        ContributingFlowsResult
            { cfrMethod = hdName heading
            , cfrUnit = hdUnit heading
            , cfrTotalScore = total
            , cfrTopFlows = topContributorRows (const Nothing) total (rankRows fcContribution (map Impact.psScore withheld) (FirstRows (fromMaybe 20 limitParam)) rows)
            , cfrTopSubstances = []
            , cfrWithheldDatabases = Service.withheldShares total withheld
            , cfrCutoffInputs = cutoffShown (hdCutoffs heading)
            , cfrWithheldCutoffs = cutoffWithheld (hdCutoffs heading)
            , cfrBasis = hdBasis heading
            , cfrFunctionalUnit = hdFunctionalUnit heading
            }

getFlowDetail :: Text -> Text -> AppM FlowDetail
getFlowDetail dbName flowIdText = do
    (db, _) <- requireDatabaseByName dbName
    withValidatedFlow db flowIdText $ \flow -> do
        let fid = flowKindId flow
            unitName' = flowKindUnitName (dbUnits db) flow
            usageCount = Service.getFlowUsageCount db fid
        return $ FlowDetail (apiFlowOfKind flow) unitName' usageCount

{- | The activities on one side of a flow. @role@ picks the side; an
unrecognised value is refused rather than answered with the other question.
-}
getFlowActivities :: Text -> Text -> Maybe Text -> AppM [ActivitySummary]
getFlowActivities dbName flowIdText mRole = do
    (db, _) <- requireDatabaseByName dbName
    side <- maybe (badRequest unknownRole) pure (parseProducerFilter mRole)
    withValidatedFlow db flowIdText $ \flow ->
        return $ Service.getActivitiesUsingFlow db side (flowKindId flow)
  where
    unknownRole :: Text
    unknownRole = "unknown role: use producer, consumer or any"

getMethods :: AppM [MethodSummary]
getMethods = map methodSummary <$> (liftIO . DM.getLoadedMethods =<< asks aeDbManager)

{- | One loaded method as both surfaces list it, named with its collection:
the same method loaded twice is two lines a reader has to tell apart.
-}
methodSummary :: (Text, Method) -> MethodSummary
methodSummary (collName, m) =
    MethodSummary
        { msmId = methodId m
        , msmName = methodName m
        , msmCategory = methodCategory m
        , msmUnit = methodUnit m
        , msmFactorCount = length (methodFactors m)
        , msmCollection = collName
        }

getMethodDetail :: Text -> Maybe Text -> AppM MethodDetail
getMethodDetail methodIdText mCollection = do
    (_, method) <- loadMethodByUUID mCollection methodIdText
    return $
        MethodDetail
            { mdId = methodId method
            , mdName = methodName method
            , mdDescription = methodDescription method
            , mdUnit = methodUnit method
            , mdCategory = methodCategory method
            , mdMethodology = methodMethodology method
            , mdFactorCount = length (methodFactors method)
            }

getMethodFactors :: Text -> Maybe Text -> AppM [MethodFactorAPI]
getMethodFactors methodIdText mCollection = do
    (_, method) <- loadMethodByUUID mCollection methodIdText
    manager <- asks aeDbManager
    compartments <- liftIO (DM.getMergedCompartmentMap manager)
    return $ map (cfToAPI (CompareMethods.factorReading compartments (dmLocationHierarchy manager))) (methodFactors method)

getMethodMapping :: Text -> Text -> Maybe Text -> AppM MappingStatus
getMethodMapping dbName methodIdText mCollection = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    (collectionName, method) <- loadMethodByUUID mCollection methodIdText
    mappings <- liftIO $ DM.mapMethodToFlowsCached dbManager dbName collectionName db method
    tables <- liftIO $ DM.mapMethodToTablesCached dbManager dbName collectionName db method
    let stats = computeMappingStats mappings
        totalFactors = length mappings
        coverage =
            if totalFactors > 0
                then fromIntegral (totalFactors - msUnmatched stats) / fromIntegral totalFactors * 100
                else 0.0
        unmappedFlows =
            take
                50
                [ UnmappedFlowAPI
                    { ufaFlowRef = mcfFlowRef cf
                    , ufaFlowName = mcfFlowName cf
                    , ufaDirection = case mcfDirection cf of
                        MT.Input -> "Input"
                        MT.Output -> "Output"
                    , ufaCompartment = compartmentPath <$> mcfCompartment cf
                    }
                | (cf, Nothing) <- mappings
                ]
        -- Counted from the read-side tables, not the build-side mappings: a
        -- factor resolves to at most one flow there, so counting resolved
        -- flows would miss every flow reached through a fallback and report a
        -- fraction of the method's real reach.
        uniqueDbFlows = S.size (characterizedFlowIds (dbUnits db) tables (dbBioFlows db))
    return
        MappingStatus
            { mstMethodId = methodId method
            , mstMethodName = methodName method
            , mstTotalFactors = msTotal stats
            , mstMappedByUUID = msByUUID stats
            , mstMappedByCAS = msByCAS stats
            , mstMappedByName = msByName stats
            , mstMappedBySynonym = msBySynonym stats
            , mstUnmapped = msUnmatched stats
            , mstCoverage = coverage
            , mstDbBiosphereCount = length (biosphereFlowIds db)
            , mstUniqueDbFlowsMatched = uniqueDbFlows
            , mstUnmappedFlows = unmappedFlows
            }

getFlowCFMapping :: Text -> Text -> Maybe Text -> AppM FlowCFMapping
getFlowCFMapping dbName methodIdText mCollection = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    (collectionName, method) <- loadMethodByUUID mCollection methodIdText
    tables <- liftIO $ DM.mapMethodToTablesCached dbManager dbName collectionName db method
    let entries = map (buildFlowEntry db tables) (biosphereFlowIds db)
        matchedCount = length [() | e <- entries, isJust (fceCfValue e)]
    return
        FlowCFMapping
            { fcmMethodName = methodName method
            , fcmMethodUnit = methodUnit method
            , fcmTotalFlows = length entries
            , fcmMatchedFlows = matchedCount
            , fcmFlows = entries
            }

{- | Coverage of one database by a whole method collection, as distinct flows.
Distinct across methods, because they overlap – every climate-change variant
characterizes the same gases – so this number cannot be recovered from the
per-method mapping statuses.
-}
getCollectionCoverage :: Text -> DM.CollectionName -> AppM CollectionCoverage
getCollectionCoverage dbName collectionName = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    (methods, _) <- loadCollection collectionName
    tablesList <- liftIO $ mapM (DM.mapMethodToTablesCached dbManager dbName collectionName db) methods
    return
        CollectionCoverage
            { ccvCollection = DM.unCollectionName collectionName
            , ccvDbName = dbName
            , ccvTotalFlows = length (biosphereFlowIds db)
            , ccvCharacterizedFlows = S.size (S.unions (map (\t -> characterizedFlowIds (dbUnits db) t (dbBioFlows db)) tablesList))
            }

{- | Why one flow scores with the factor it does.

The cascade is pure, so this replays it for the one flow asked about rather
than reading anything scoring had to carry. The response is assembled by
'explainCFToAPI', which the MCP tool serves too, so the two surfaces cannot
tell different stories about the same flow.
-}
explainCFHandler :: Text -> Text -> Text -> Maybe Text -> AppM ExplainCFResult
explainCFHandler dbName methodIdText flowIdText mCollection = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    (collectionName, method) <- loadMethodByUUID mCollection methodIdText
    fid <- case UUID.fromText (T.strip flowIdText) of
        Nothing -> throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 ("Malformed flow id: " <> flowIdText))}
        Just u -> pure u
    explained <- liftIO $ DM.explainFlowFactor dbManager dbName collectionName db method fid
    case explained of
        Left err -> throwError err404{errBody = BSL.fromStrict (T.encodeUtf8 err)}
        Right (flow, explanation) ->
            pure (explainCFToAPI db method flow explanation)

{- | Every factor the loaded collections, or the one named, give one flow.

The same replay as 'explainCFHandler', for each method in turn, so a reader
asking whether a flow counts anywhere does not have to know which method to
ask, nor make one request per method.
-}
flowFactorsHandler :: Text -> Text -> Maybe Text -> AppM FlowFactorsResult
flowFactorsHandler dbName flowIdText mCollection = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    fid <- case UUID.fromText (T.strip flowIdText) of
        Nothing -> throwError err400{errBody = BSL.fromStrict (T.encodeUtf8 ("Malformed flow id: " <> flowIdText))}
        Just u -> pure u
    either (\err -> throwError err404{errBody = BSL.fromStrict (T.encodeUtf8 err)}) (pure . flowFactorsToAPI db)
        =<< liftIO (DM.flowFactors dbManager dbName db mCollection fid)

{- | Project every collection's verdict on one flow onto the wire. Shared with
the MCP tool, so the two surfaces list the same methods on the same side.
-}
flowFactorsToAPI :: Database -> DM.FlowFactors -> FlowFactorsResult
flowFactorsToAPI db (DM.FlowFactors flow collections) =
    FlowFactorsResult
        { ffrFlow = explainedFlowAPI db flow
        , ffrCollections = map collectionFactors collections
        }
  where
    collectionFactors :: DM.CollectionExplanation -> CollectionFactors
    collectionFactors (DM.CollectionExplanation collection methods) =
        CollectionFactors
            { cfcCollection = DM.unCollectionName collection
            , cfcFactors = [explainCFToAPI db m flow x | DM.MethodExplanation m x <- reached]
            , cfcNoFactor = [methodSummary (DM.unCollectionName collection, m) | DM.MethodExplanation m _ <- missed]
            }
      where
        (reached, missed) = partition (Explain.reachesFlow . DM.mxExplanation) methods

{- | What the loaded collections, or the one named, would make of emissions no
line holds yet, each with its own verdict.

It changes nothing, yet a read-only instance refuses it: each time takes
several seconds of every core, anybody could ask it there, and nobody can write
there. Elsewhere it takes a scoring slot, for the same cost. A database that
changed while it was read is a conflict, not a fault of the request, so a client
can tell that asking again is enough.
-}
newFlowFactorsHandler :: Text -> NewFlowsRequest -> AppM NewFlowsFactors
newFlowFactorsHandler dbName req = do
    DBHandlers.guardMutation
    when (null (nwrFlows req)) $ badRequest "No emission or resource to look up: flows is empty."
    dbManager <- asks aeDbManager
    loaded <- liftIO (getDatabase dbManager dbName) >>= maybe (throwError err404{errBody = databaseNotLoadedBody dbName}) pure
    withScoringSlot dbManager (liftIO (DM.announceFlows dbManager loaded announcement)) >>= \case
        Left (DM.UnknownCollection why) -> badRequest why
        Left (DM.ChangedMeanwhile why) -> throwError err409{errBody = BSL.fromStrict (T.encodeUtf8 why)}
        Right flows -> pure (NewFlowsFactors (map (either FactorsRefused announcedToAPI) flows))
  where
    announcement :: DM.Announcement
    announcement =
        DM.Announcement
            { DM.anFlows = map toNewFlow (nwrFlows req)
            , DM.anPlace = MT.Location (fromMaybe "" (nwrLocation req))
            , DM.anCollection = nwrCollection req
            }

announcedToAPI :: DM.AnnouncedFlow -> NewFlowFactors
announcedToAPI answer = case DM.afFlow answer of
    Author.Held found -> FactorsOfHeld (bfId (Author.fbFlow found)) collections
    Author.Introduced _ -> FactorsOfNew collections
  where
    collections :: [CollectionReachAPI]
    collections = map collectionReachToAPI (DM.afCollections answer)

collectionReachToAPI :: DM.CollectionReach -> CollectionReachAPI
collectionReachToAPI collection = foldr listed nothingListed (DM.crMethods collection)
  where
    nothingListed :: CollectionReachAPI
    nothingListed =
        CollectionReachAPI
            { crhCollection = DM.unCollectionName (DM.crCollection collection)
            , crhCounts = []
            , crhCountsAsZero = []
            , crhCannotConvert = []
            , crhNoFactorHere = []
            , crhWouldCountIn = [FlowCompartment{flcCompartment = compartmentName c, flcSubCompartment = compartmentSub c} | c <- DM.crWouldCountIn collection]
            }

    listed :: DM.MethodReach -> CollectionReachAPI -> CollectionReachAPI
    listed DM.MethodReach{DM.mrMethod = m, DM.mrReach = reach} answer = case reach of
        Explain.Counts factor -> answer{crhCounts = CountedIn{cinMethodId = methodId m, cinMethod = methodName m, cinUnit = methodUnit m, cinFactor = factor} : crhCounts answer}
        Explain.CountsAsZero -> answer{crhCountsAsZero = NamedCategory{ncaMethodId = methodId m, ncaMethod = methodName m} : crhCountsAsZero answer}
        Explain.CannotConvert why -> answer{crhCannotConvert = NotConverted{ncvMethodId = methodId m, ncvMethod = methodName m, ncvWhy = why} : crhCannotConvert answer}
        Explain.NoFactorAtPlace (MT.Location place) -> answer{crhNoFactorHere = NoFactorHere{nfhMethodId = methodId m, nfhMethod = methodName m, nfhPlace = nonBlankText place} : crhNoFactorHere answer}
        Explain.NoFactor -> answer

getCharacterization :: Text -> Text -> Maybe Text -> Maybe Int -> Maybe Text -> AppM CharacterizationResult
getCharacterization dbName methodIdText flowFilter limitParam mCollection = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    (collectionName, method) <- loadMethodByUUID mCollection methodIdText
    let lim = fromMaybe 50 limitParam
        queryLower = fmap T.toLower flowFilter
    mappings <- liftIO $ DM.readMethodMappings dbManager dbName collectionName db method
    let matched =
            [ (cf, f, strat)
            | (cf, Just (Resolution f strat)) <- mappings
            , matchesQuery queryLower (mcfFlowName cf) (bfName f)
            ]
        sorted = sortOn (\(cf, _, _) -> negate (abs (mcfValue cf))) matched
        top = take lim sorted
        mkEntry (cf, f, strat) =
            CharacterizationEntry
                { cheMethodFlowName = mcfFlowName cf
                , cheCfValue = mcfValue cf
                , cheCfUnit = mcfUnit cf
                , cheDirection = case mcfDirection cf of
                    MT.Input -> "Input"
                    MT.Output -> "Output"
                , cheDbFlowName = bfName f
                , cheFlowId = UUID.toText (bfId f)
                , cheFlowUnit = getUnitNameForBioFlow (dbUnits db) f
                , cheCategory = bfCompartmentName f
                , cheCompartment = bfCompartmentSub f
                , cheMatchStrategy = strategyToText strat
                }
    return
        CharacterizationResult
            { chrMethod = methodName method
            , chrUnit = methodUnit method
            , chrMatches = length matched
            , chrShown = length top
            , chrFactors = map mkEntry top
            }

getMethodCollections :: AppM MethodCollectionListResponse
getMethodCollections = do
    dbManager <- asks aeDbManager
    liftIO $
        MethodCollectionListResponse . map MethodEdit.methodCollectionStatusAPI
            <$> DM.listMethodCollections dbManager
            <*> DM.defaultMethodCollection dbManager

loadMethodCollectionHandler :: Text -> AppM ActivateResponse
loadMethodCollectionHandler name = do
    dbManager <- asks aeDbManager
    simpleAction (DM.loadMethodCollection dbManager name) ("Loaded method collection: " <> name)

unloadMethodCollectionHandler :: Text -> AppM ActivateResponse
unloadMethodCollectionHandler name = do
    dbManager <- asks aeDbManager
    simpleAction (DM.unloadMethodCollection dbManager name) ("Unloaded method collection: " <> name)

searchFlows :: Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> AppM (SearchResults FlowSearchResult)
searchFlows dbName queryParam langParam kindParam limitParam offsetParam sortParam orderParam = do
    (db, _) <- requireDatabaseByName dbName
    kinds <- maybe (pure AnyKind) namedKinds kindParam
    case queryParam of
        Nothing -> return (SearchResults [] 0 0 50 False 0.0)
        Just query -> do
            let ff =
                    Service.FlowFilter
                        { Service.ffQuery = query
                        , Service.ffLang = langParam
                        , Service.ffKind = kinds
                        , Service.ffLimit = limitParam
                        , Service.ffOffset = offsetParam
                        , Service.ffSort = sortParam
                        , Service.ffOrder = Service.sortOrderOf orderParam
                        }
            searchFlowsInternal db ff
  where
    -- An absent parameter is the only reading that means every kind; a
    -- present one naming nothing is refused, see 'parseKindNames'.
    namedKinds :: Text -> AppM KindFilter
    namedKinds raw = either badRequest (pure . OnlyKinds) (parseKindNames raw)

{- | The activity search, or with @process@ given, the rows of exactly those
processes in the order given, through the same place, product and
classification filters (see 'Service.activitiesNamed').
-}
searchActivitiesWithCount :: Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Bool -> Maybe Text -> [Text] -> [Text] -> [Text] -> [Text] -> [Text] -> [Text] -> Maybe Int -> Maybe Int -> Maybe Text -> Maybe Text -> AppM (SearchResults ActivitySummary)
searchActivitiesWithCount dbName nameParam geoParam productParam exactParam presetParam classSystems classValues classModes excludedNames excludedLocations processParams limitParam offsetParam sortParam orderParam = do
    presets <- asks aeClassificationPresets
    geographies <- asks (DM.managerGeographies . aeDbManager)
    (db, _) <- requireDatabaseByName dbName
    ClassificationFilters{cfKept = classifications, cfLeftOut = excluded} <- either badRequest pure (mergeClassFilters presets presetParam classSystems classValues classModes)
    let sf =
            Service.SearchFilter
                { Service.sfCore =
                    Service.ActivityFilterCore
                        { Service.afcName = nameParam
                        , Service.afcLocation = geoParam
                        , Service.afcProduct = productParam
                        , Service.afcClassifications = classifications
                        , Service.afcExcluded = Service.withoutBlanks Service.Exclusions{Service.exNames = excludedNames, Service.exLocations = excludedLocations, Service.exClassifications = excluded}
                        , Service.afcLimit = limitParam
                        , Service.afcOffset = offsetParam
                        , Service.afcSort = sortParam
                        , Service.afcOrder = Service.sortOrderOf orderParam
                        }
                , Service.sfExactMatch = fromMaybe False exactParam
                }
    if null processParams
        then searched geographies db sf
        else either throwServiceError pure (Service.searchNamed geographies db sf processParams)
  where
    searched :: Geographies -> Database -> Service.SearchFilter -> AppM (SearchResults ActivitySummary)
    searched geographies db sf = do
        result <- liftIO $ Service.searchActivities geographies db sf
        case result of
            Left err -> throwError err500{errBody = BSL.fromStrict $ T.encodeUtf8 $ T.pack $ show err}
            Right jsonValue -> case fromJSON jsonValue of
                Success searchResults -> return searchResults
                Error parseErr -> throwError err500{errBody = BSL.fromStrict $ T.encodeUtf8 $ T.pack parseErr}

getClassifications :: Text -> AppM [ClassificationSystem]
getClassifications dbName = do
    (db, _) <- requireDatabaseByName dbName
    return $ Service.getClassifications db

getCatalogue :: Text -> Maybe Int -> Maybe Int -> AppM CataloguePage
getCatalogue dbName offsetParam limitParam = do
    entries <- catalogueOf dbName
    either badRequest pure (cataloguePage entries PageWindow{pwOffset = fromMaybe 0 offsetParam, pwLimit = fromMaybe catalogueDefaultLimit limitParam})

getCatalogueFingerprint :: Text -> AppM CatalogueFingerprint
getCatalogueFingerprint dbName = CatalogueFingerprint . catalogueFingerprint <$> catalogueOf dbName

-- | Units are read against the merged table, the one every other unit answer of this server uses.
catalogueOf :: Text -> AppM [CatalogueEntry]
catalogueOf dbName = do
    (db, _) <- requireDatabaseByName dbName
    unitCfg <- liftIO . getMergedUnitConfig =<< asks aeDbManager
    pure (catalogueEntries unitCfg db)

postImpactsBatch :: Text -> DM.CollectionName -> Maybe Int -> Maybe Bool -> BatchImpactsRequest -> AppM BatchImpactsResponse
postImpactsBatch dbName collectionName = scoreBatchUnder dbName collectionName Nothing

postMethodImpactsBatch :: Text -> DM.CollectionName -> Text -> Maybe Int -> Maybe Bool -> BatchImpactsRequest -> AppM BatchImpactsResponse
postMethodImpactsBatch dbName collectionName methodText = scoreBatchUnder dbName collectionName (Just methodText)

scoreBatchUnder :: Text -> DM.CollectionName -> Maybe Text -> Maybe Int -> Maybe Bool -> BatchImpactsRequest -> AppM BatchImpactsResponse
scoreBatchUnder dbName collectionName methodParam topFlowsParam mExcludeLT =
    countedEach Scoring dbName (map (ProcessKey . bieProcessId) . birResults)
        . batchImpactsH dbName collectionName methodParam topFlowsParam (longTermModeFromExclude (fromMaybe False mExcludeLT))

-- | A run counts one use for each process it answers, as a batch score does.
postMonteCarlo :: Text -> DM.CollectionName -> MC.MonteCarloRequest -> AppM MC.MonteCarloResponse
postMonteCarlo dbName collectionName = countedEach Scoring dbName (map (ProcessKey . MC.mpProcessId) . MC.mcrProcesses) . monteCarloH dbName collectionName

-- ---------------------------------------------------------------------------
-- Servant server
-- ---------------------------------------------------------------------------

lcaServer :: AppEnv -> Server LCAAPI
lcaServer env = hoistServer lcaAPI (runApp env) handlers
  where
    handlers =
        getActivityInfo
            :<|> getProcessDivision
            :<|> getActivityFlows
            :<|> getActivityInputs
            :<|> getActivityOutputs
            :<|> getActivityReferenceProduct
            :<|> getActivityTree
            :<|> getActivityInventory
            :<|> getActivityGraph
            :<|> getActivitySupplyChain
            :<|> getActivityAggregate
            :<|> getActivityLCIABatch
            :<|> postActivityLCIABatch
            :<|> getActivityLCIA
            :<|> postActivityLCIA
            :<|> postActivitySensitivity
            :<|> postGroupContributions
            :<|> postGroupMembers
            :<|> postGroupFlows
            :<|> postGroupSubstances
            :<|> postGroupCandidates
            :<|> postReducedModel
            :<|> postActivityInventory
            :<|> postActivitySupplyChain
            :<|> getActivityConsumers
            :<|> getActivityPathTo
            :<|> getChainConsumers
            :<|> postChainConsumers
            :<|> postActivityPathTo
            :<|> getActivityComparison
            :<|> getScoreDifference
            :<|> postChangesPresent
            :<|> postApplyChanges
            :<|> getContributingFlows
            :<|> getContributingActivities
            :<|> getScoreContributingFlows
            :<|> getScoreContributingActivities
            :<|> getFlowDetail
            :<|> getFlowActivities
            :<|> flowFactorsHandler
            :<|> newFlowFactorsHandler
            :<|> getMethods
            :<|> getMethodDetail
            :<|> getMethodFactors
            :<|> getMethodMapping
            :<|> getFlowCFMapping
            :<|> getCollectionCoverage
            :<|> getCharacterization
            :<|> explainCFHandler
            :<|> searchFlows
            :<|> countSearchMatches
            :<|> searchActivitiesWithCount
            :<|> getClassifications
            :<|> getGroupSets
            :<|> getCatalogue
            :<|> getCatalogueFingerprint
            :<|> getDatabaseComparison
            :<|> getScorePairs
            :<|> postScoreUnits
            :<|> postVariants
            :<|> postImpactsBatch
            :<|> postMethodImpactsBatch
            :<|> postMonteCarlo
            :<|> DBHandlers.getDatabases
            :<|> DBHandlers.loadDatabaseHandler
            :<|> DBHandlers.unloadDatabaseHandler
            :<|> DBHandlers.relinkDatabaseHandler
            :<|> DBHandlers.gapReportHandler
            :<|> DBHandlers.qualityReportHandler
            :<|> qualityReportCsvH
            :<|> computedQualityReportH
            :<|> computedQualityReportCsvH
            :<|> DBHandlers.coverageReportHandler
            :<|> DBHandlers.copyDatabaseHandler
            :<|> DBHandlers.deriveDatabaseHandler
            :<|> DBHandlers.createDatabaseHandler
            :<|> DBHandlers.systemModelHandler
            :<|> DBHandlers.deleteDatabaseHandler
            :<|> DBHandlers.deleteActivitiesHandler
            :<|> DBHandlers.createActivitiesHandler
            :<|> DBHandlers.replaceActivityHandler
            :<|> DBHandlers.editExchangesHandler
            :<|> DBHandlers.editActivitiesHandler
            :<|> DBHandlers.supplyMissingHandler
            :<|> DBHandlers.exportDatabaseHandler
            :<|> DBHandlers.packageDatabaseHandler
            :<|> DBHandlers.documentFileHandler
            :<|> DBHandlers.setLicenceHandler
            :<|> DBHandlers.setReleaseHandler
            :<|> DBHandlers.setDisplayNameHandler
            :<|> DBHandlers.setDescriptionHandler
            :<|> DBHandlers.acceptSubstitutionHandler
            :<|> DBHandlers.uploadDatabaseHandler
            :<|> DBHandlers.getDatabaseSetupHandler
            :<|> DBHandlers.addDependencyHandler
            :<|> DBHandlers.removeDependencyHandler
            :<|> DBHandlers.setDataPathHandler
            :<|> DBHandlers.finalizeDatabaseHandler
            :<|> getMethodCollections
            :<|> DBHandlers.availableMethodCollectionsHandler
            :<|> DBHandlers.installMethodCollectionHandler
            :<|> loadMethodCollectionHandler
            :<|> unloadMethodCollectionHandler
            :<|> DBHandlers.deleteMethodHandler
            :<|> DBHandlers.uploadMethodHandler
            :<|> DBHandlers.exportMethodHandler
            :<|> getMethodCollectionComparison
            :<|> getMethodCollectionProfile
            :<|> MethodEdit.copyMethodCollectionHandler
            :<|> MethodEdit.createMethodCollectionHandler
            :<|> MethodEdit.editMethodFactorsHandler
            :<|> MethodEdit.editMethodCategoriesHandler
            :<|> MethodEdit.scoringSetsHandler
            :<|> MethodEdit.editScoringSetsHandler
            :<|> MethodEdit.undoMethodEditHandler
            :<|> MethodEdit.methodHistoryHandler
            :<|> MethodEdit.methodFlowsHandler
            :<|> DBHandlers.listRefData DBHandlers.FlowSynonyms
            :<|> DBHandlers.loadRefData DBHandlers.FlowSynonyms
            :<|> DBHandlers.unloadRefData DBHandlers.FlowSynonyms
            :<|> DBHandlers.deleteRefData DBHandlers.FlowSynonyms
            :<|> DBHandlers.uploadRefData DBHandlers.FlowSynonyms
            :<|> DBHandlers.getFlowSynonymGroupsHandler
            :<|> DBHandlers.downloadRefDataHandler DBHandlers.FlowSynonyms
            :<|> DBHandlers.refDataRowsHandler DBHandlers.FlowSynonyms
            :<|> DBHandlers.listRefData DBHandlers.CompartmentMappings
            :<|> DBHandlers.loadRefData DBHandlers.CompartmentMappings
            :<|> DBHandlers.unloadRefData DBHandlers.CompartmentMappings
            :<|> DBHandlers.deleteRefData DBHandlers.CompartmentMappings
            :<|> DBHandlers.uploadRefData DBHandlers.CompartmentMappings
            :<|> DBHandlers.downloadRefDataHandler DBHandlers.CompartmentMappings
            :<|> DBHandlers.refDataRowsHandler DBHandlers.CompartmentMappings
            :<|> DBHandlers.listRefData DBHandlers.UnitDefs
            :<|> DBHandlers.loadRefData DBHandlers.UnitDefs
            :<|> DBHandlers.unloadRefData DBHandlers.UnitDefs
            :<|> DBHandlers.deleteRefData DBHandlers.UnitDefs
            :<|> DBHandlers.uploadRefData DBHandlers.UnitDefs
            :<|> DBHandlers.downloadRefDataHandler DBHandlers.UnitDefs
            :<|> DBHandlers.refDataRowsHandler DBHandlers.UnitDefs
            :<|> getLogsHandler
            :<|> getUsageHandler
            :<|> forgetUsageHandler
            :<|> postAuth
            :<|> getVersion
            :<|> getHosting
            :<|> getStats
            :<|> getClassificationPresets
            :<|> DBHandlers.flowListsHandler
            :<|> DBHandlers.softwareHandler
            :<|> pure standardLicences
            :<|> DBHandlers.geographiesHandler
            :<|> pure formulaLanguage
            :<|> postFormulaCheck
            :<|> DBHandlers.databaseHistoryHandler
            :<|> getDatabaseParameters
            :<|> DBHandlers.editDatabaseParametersHandler
            :<|> DBHandlers.editFlowsHandler
            :<|> DBHandlers.readRecipesHandler
            :<|> DBHandlers.writeRecipesHandler
            :<|> getRecipeLines
            :<|> tryRecipesH
            :<|> DBHandlers.sheetOfRecipesHandler
            :<|> DBHandlers.recipesFromHandler
            :<|> DBHandlers.listScenariosHandler
            :<|> DBHandlers.saveScenarioHandler
            :<|> DBHandlers.dropScenarioHandler
            :<|> getOpenApiSpec

{- | Build the scoring input map (impact method name → raw score) from LCIA
results. Keyed by method NAME, which is unique per collection – not by
'lrCategory', which for ILCD methods is the coarse damage class (e.g. all four
"Climate change-*" methods share category "Climate change"; the three freshwater
ecotoxicity methods share "Aquatic eco-toxicity"). Keying by category collapses
such methods and breaks single-score resolution ("unknown variable …"). For
SimaPro-adapted methods name == category, so their scoring is unchanged.
-}
rawScoreMapByName :: [LCIAResult] -> M.Map Text Double
rawScoreMapByName results = M.fromList [(lrMethodName r, lrScore r) | r <- results]

-- | What the scoring sets of a collection give: each that computes, evaluated, and why each other does not.
data ScoredSets = ScoredSets
    { scComputed :: [(ScoringSet, ScoringEvaluation)]
    , scFailed :: M.Map Text Text
    }

{- | Evaluate every scoring set against the raw impact score map. One that does
not compute is named with its reason, in the answer and in the log.
Values are pre-multiplied by each set's displayMultiplier (default 1.0).
-}
computeAllScoringSets :: [ScoringSet] -> M.Map Text Double -> IO ScoredSets
computeAllScoringSets scoringSets rawScoreMap = do
    forM_ (M.toList failed) $ \(name, why) ->
        reportProgress Warning ("  Scoring set '" <> T.unpack name <> "' failed: " <> T.unpack why)
    pure ScoredSets{scComputed = [(ss, e) | (ss, Right e) <- outcomes], scFailed = failed}
  where
    outcomes :: [(ScoringSet, Either String ScoringEvaluation)]
    outcomes = [(ss, computeFormulaScores ss rawScoreMap) | ss <- scoringSets]

    failed :: M.Map Text Text
    failed = M.fromList [(ssName ss, T.pack why) | (ss, Left why) <- outcomes]

-- | Each set's scores, by the set's name.
scoresOf :: [(ScoringSet, ScoringEvaluation)] -> M.Map Text (M.Map Text Double)
scoresOf evaluated = M.fromList [(ssName ss, seScores e) | (ss, e) <- evaluated]

{- | The variables a score formula reads, each with its value. Intermediate
helpers (consumed by `computed` but not referenced in any `scores.*` formula)
are hidden from the breakdown.
-}
scoringIndicators :: ScoringSet -> ScoringEvaluation -> M.Map Text ScoringIndicator
scoringIndicators ss e =
    M.mapWithKey (\var val -> ScoringIndicator (M.findWithDefault var var names) val) (M.filterWithKey (\var _ -> S.member var displayed) (seNwEnv e))
  where
    displayed :: S.Set Text
    displayed = S.fromList (concatMap (Expr.collectIdentifiers Expr.Volca) (M.elems (ssScores ss)))
    names :: M.Map Text Text
    names = ssLabels ss <> ssVariables ss

-- | Every row of a set with its value, read or not by a score.
scoringRows :: ScoringSet -> ScoringEvaluation -> M.Map Text ScoringIndicator
scoringRows ss e =
    M.fromList [(srVariable r, ScoringIndicator (srLabel r) value) | r <- rowsOf ss, Just value <- [M.lookup (srVariable r) (seNwEnv e)]]

-- | Helper function to apply pagination to search results
paginateResults :: [a] -> Maybe Int -> Maybe Int -> IO (SearchResults a)
paginateResults results limitParam offsetParam = do
    startTime <- getCurrentTime
    let totalCount = length results
        limit = fromMaybe totalCount limitParam -- Default: return all results
        offset = fromMaybe 0 offsetParam -- Default offset: 0
        paginatedResults = take limit $ drop offset results
        hasMore = offset + length paginatedResults < totalCount
    endTime <- getCurrentTime
    let searchTimeMs = realToFrac (diffUTCTime endTime startTime) * 1000 :: Double
    return $ SearchResults paginatedResults totalCount offset limit hasMore searchTimeMs

{- | Internal helper for flow search with optional language filtering.
The 'ffQuery' is always present (callers short-circuit on the no-query
case); language filtering is not yet implemented.
-}
searchFlowsInternal :: Database -> Service.FlowFilter -> AppM (SearchResults FlowSearchResult)
searchFlowsInternal db ff@Service.FlowFilter{Service.ffQuery = query, Service.ffLimit = limitParam, Service.ffOffset = offsetParam} = do
    flowQ <- asks (\env -> flowQueryIn (DM.dmChemSynonyms (aeDbManager env)) db query)
    -- Language filtering not yet implemented, search all synonyms
    liftIO $
        paginateResults
            (Service.flowSearchResults (dbUnits db) (Service.producerCount db) flowQ ff (findFlowsBySynonym db flowQ))
            limitParam
            offsetParam

{- | The three tab counts for one query, in a single call.

The query is required: an empty search box has nothing to count, and counting
every row of a database to say so would be the most expensive way to answer
nothing.

@exact@ is the one the caller is going to list with, because it decides which
rows match and therefore how many there are; @sort@ only orders them.
-}
countSearchMatches :: Text -> Maybe Text -> Maybe Text -> Maybe Bool -> AppM SearchCountsAPI
countSearchMatches dbName mQuery sortParam exactParam = do
    dbManager <- asks aeDbManager
    (db, _) <- requireDatabaseByName dbName
    query <- maybe (badRequest "q is required: there is nothing to count without a query") pure (nonBlank mQuery)
    let listedAs = Service.CountAs{Service.caSort = sortParam, Service.caExact = fromMaybe False exactParam}
        counts = Service.searchCounts (DM.managerGeographies dbManager) (DM.dmChemSynonyms dbManager) db listedAs query
    pure
        SearchCountsAPI
            { scaProcesses = Service.scProcesses counts
            , scaProducts = Service.scProducts counts
            , scaFlows = Service.scFlows counts
            }
  where
    -- Punctuation alone survives a blank test and then tokenises to nothing,
    -- so it would answer three zeros where an empty box is refused.
    nonBlank :: Maybe Text -> Maybe Text
    nonBlank = mfilter (not . null . Normalize.queryWords) . fmap T.strip

-- | Proxy for the API
lcaAPI :: Proxy LCAAPI
lcaAPI = Proxy
