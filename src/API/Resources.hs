{-# LANGUAGE OverloadedStrings #-}

{- | Canonical enumeration of user-facing Volca operations.

This module names every user-facing operation once, and two surfaces read it:
the MCP tool metadata ("API.MCP") and the published OpenAPI document
("API.OpenApi"). The Haskell call sites use 'Resource' PascalCase constructors
directly.

The command line does not read it. Its subcommands and their help text are
written out by hand in "CLI.Parser", and a projection that claimed otherwise
('cliName') had drifted into naming fifteen commands that do not exist before
it was removed. Nor does pyvolca: it reads the published spec at runtime.

How much of what is written here actually reaches the OpenAPI document is
measured by @test\/ResourcesDriftSpec.hs@, and the answer today is: the
operation names and descriptions, and almost none of the parameter
descriptions.

Adding a new operation means extending the 'Resource' ADT and adding one
equation to each projection function. The compiler catches missing cases
for 'mcpName'/'description'/'params'.
-}
module API.Resources (
    Resource (..),
    Param (..),
    ParamKind (..),
    allResources,
    mcpName,
    fromMcpName,
    description,
    exampleModel,
    params,
    requiredParams,
    optionalParams,
    resourceMutates,
    resourceNeeds,
    resourceUsage,
    apiPath,
    apiPathText,
) where

import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as T
import Database.RecipeFile (reservedHeader)
import Groups (maxGroups)
import Impact.Substances (substancesNamed)
import MonteCarlo (largestExactInteger, maxIterations)
import Network.HTTP.Types.Method (StdMethod (..))
import ReducedModel (maxProcesses)
import Service.CompareVariants (askedFrom, maxVariants)
import Types (Permission (..))
import Usage (UsageKind (..))

-- | The shortest process model that computes, as an assistant is shown it: each file with its text.
exampleModel :: [(Text, Text)]
exampleModel =
    [
        ( "bread.toml"
        , T.unlines
            [ "name = \"Bread\""
            , "variants = \"bakery\""
            , "process = \"bread production, {bakery}\""
            , "place = \"{place}\""
            , "product = { name = \"bread\", amount = 1, unit = \"kg\" }"
            , "[[inputs]]"
            , "line = \"electricity\""
            , "supplier = \"grid\""
            , "amount = \"power / output\""
            , "unit = \"kWh\""
            ]
        )
    , ("bakery.csv", T.unlines ["bakery,place,grid,power,output", "north,IN,grid_in,900,3000", "south,TR,grid_tr,700,2000"])
    ,
        ( "suppliers.csv"
        , T.unlines
            [ "suppliers,database,process,place,product,unit,id,recipe,variant"
            , "grid_in,background,electricity supply,IN,electricity,kWh,,,"
            , "grid_tr,background,electricity supply,TR,electricity,kWh,,,"
            ]
        )
    ]

{- | Every operation Volca exposes through its user-facing surfaces.

What belongs here is what an analyst does. That covers the analysis operations,
and loading, unloading or re-keying a database: those change which databases
are in the working set rather than the data itself, and which key divides a
multi-output block is a choice of analysis, not of installation -- it is the
question "what would this study look like allocated by mass", asked of a
source nobody may edit. It also covers editing the inventory
of an activity: adjusting an imported dataset to the study at hand is analysis
work, done on a database of one's own, and the engine refuses it on the
background data it reads from its configuration. Creating the empty database
of one's own that such writing needs, when none is at hand, is part of it.

Infrastructure stays in Routes.hs only: method-collection unloading, upload
and delete, relink, database copy, auth, version. Those administer the
installation rather than answer a question about it, and have no
analyst-facing equivalent across every surface. Copying, creating and changing
a method collection are analysis work, the method counterpart of editing an
inventory, and so are here. So is loading one: a collection of one's own is
not loaded after a restart, and whoever was building it has to load it to go
on.
-}
data Resource
    = ListDatabases
    | LoadDatabase
    | UnloadDatabase
    | AcceptTerms
    | DeriveDatabase
    | CreateDatabase
    | ListPresets
    | SearchActivities
    | SearchFlows
    | GetFlowActivities
    | GetActivity
    | Aggregate
    | GetSupplyChain
    | GetInventory
    | GetImpacts
    | ComputeSensitivity
    | GetReducedModel
    | GetFormulaLanguage
    | CheckFormula
    | ListMethods
    | GetFlowMapping
    | GetCharacterization
    | ExplainCF
    | GetFlowFactors
    | GetContributingFlows
    | GetContributingActivities
    | GetGroupContributions
    | GetGroupMembers
    | GetGroupFlows
    | GetGroupSubstances
    | GetGroupCandidates
    | GetScoreContributingFlows
    | GetScoreContributingActivities
    | ListGeographies
    | ListClassifications
    | ListGroupSets
    | GetPathTo
    | GetConsumers
    | CountSearchMatches
    | CompareImpacts
    | CompareActivities
    | CompareVariants
    | ExplainScoreDifference
    | CompareDatabases
    | CompareMethodCollections
    | ProfileMethodCollection
    | ScoreActivity
    | ScoreActivities
    | RunMonteCarlo
    | ListScoringSets
    | GetGapReport
    | GetQualityReport
    | GetComputedQualityReport
    | GetCoverageReport
    | CreateActivities
    | EditExchanges
    | EditActivities
    | SupplyMissing
    | DatabaseParameters
    | DatabaseHistory
    | EditDatabaseParameters
    | EditFlows
    | GetRecipes
    | GetRecipeLines
    | TryRecipes
    | GetRecipeSheet
    | ProposeRecipes
    | WriteRecipes
    | ListScenarios
    | SaveScenario
    | DropScenario
    | LoadMethodCollection
    | CopyMethodCollection
    | CreateMethodCollection
    | EditMethodFactors
    | EditMethodCategories
    | EditMethodScoringSets
    | UndoMethodEdit
    | GetMethodHistory
    | SearchMethodFlows
    deriving (Eq, Ord, Show, Bounded, Enum)

-- | Whether a parameter must be supplied by the caller.
data ParamKind = Required | Optional
    deriving (Eq, Show)

{- | A single parameter accepted by a resource operation.

'paramType' uses JSON Schema type names ("string", "integer", "number",
"boolean", "array") so the MCP tool schema can emit it directly, and the
OpenAPI enrichment reads it too.

A 'Param' does not record /where/ the value rides (path capture, query
parameter, or request body), which is why most of these descriptions never
reach the published spec: the enrichment matches on the name against a route's
query parameters, and a path capture is named by Servant while a body field is
not a parameter at all. @test\/ResourcesDriftSpec.hs@ pins the whole list.
-}
data Param = Param
    { paramName :: Text
    , paramType :: Text
    , paramKind :: ParamKind
    , paramDesc :: Text
    }
    deriving (Eq, Show)

-- | All resources, in declaration order.
allResources :: [Resource]
allResources = [minBound .. maxBound]

-- | Filter to just the required parameters of a resource.
requiredParams :: Resource -> [Param]
requiredParams = filter (\p -> paramKind p == Required) . params

-- | Filter to just the optional parameters of a resource.
optionalParams :: Resource -> [Param]
optionalParams = filter (\p -> paramKind p == Optional) . params

{- | Whether the operation changes state shared by every caller of the server,
as opposed to only reading it. Loading and unloading a database change the
working set for the whole process, so they count; every analysis operation
reads and does not.

An instance configured read-only refuses the 'True' ones on every surface.
The match is exhaustive on purpose: a new operation cannot be added without
declaring which side of that line it falls on.
-}
resourceMutates :: Resource -> Bool
resourceMutates r = case r of
    LoadDatabase -> True
    UnloadDatabase -> True
    AcceptTerms -> False
    DeriveDatabase -> True
    CreateDatabase -> True
    ListDatabases -> False
    ListPresets -> False
    SearchActivities -> False
    SearchFlows -> False
    GetFlowActivities -> False
    GetActivity -> False
    Aggregate -> False
    GetSupplyChain -> False
    GetInventory -> False
    GetImpacts -> False
    ComputeSensitivity -> False
    GetReducedModel -> False
    GetFormulaLanguage -> False
    CheckFormula -> False
    ListMethods -> False
    GetFlowMapping -> False
    GetCharacterization -> False
    ExplainCF -> False
    GetFlowFactors -> False
    GetContributingFlows -> False
    GetContributingActivities -> False
    GetGroupContributions -> False
    GetGroupMembers -> False
    GetGroupFlows -> False
    GetGroupSubstances -> False
    GetGroupCandidates -> False
    GetScoreContributingFlows -> False
    GetScoreContributingActivities -> False
    ListGeographies -> False
    ListClassifications -> False
    ListGroupSets -> False
    GetPathTo -> False
    GetConsumers -> False
    CountSearchMatches -> False
    CompareImpacts -> False
    CompareActivities -> False
    CompareVariants -> False
    ExplainScoreDifference -> False
    CompareDatabases -> False
    CompareMethodCollections -> False
    ProfileMethodCollection -> False
    ScoreActivity -> False
    ScoreActivities -> False
    RunMonteCarlo -> False
    ListScoringSets -> False
    GetGapReport -> False
    GetQualityReport -> False
    GetComputedQualityReport -> False
    GetCoverageReport -> False
    CreateActivities -> True
    EditExchanges -> True
    EditActivities -> True
    SupplyMissing -> True
    DatabaseParameters -> False
    DatabaseHistory -> False
    EditDatabaseParameters -> True
    EditFlows -> True
    GetRecipes -> False
    GetRecipeLines -> False
    TryRecipes -> False
    GetRecipeSheet -> False
    ProposeRecipes -> False
    WriteRecipes -> True
    ListScenarios -> False
    SaveScenario -> True
    DropScenario -> True
    LoadMethodCollection -> True
    CopyMethodCollection -> True
    CreateMethodCollection -> True
    EditMethodFactors -> True
    EditMethodCategories -> True
    EditMethodScoringSets -> True
    UndoMethodEdit -> True
    GetMethodHistory -> False
    SearchMethodFlows -> False

{- | The permission a database's licence must grant for the operation to answer
at all, judged on each database it is asked about. 'Nothing' for the ones
always answered: their answers carry names, counts and factors, or are trimmed
by the operation itself to what the licence leaves (an activity's exchanges
without their amounts, a score without what weighs in it).

Exhaustive like 'resourceMutates', so a new operation is classed when it is
added.
-}
resourceNeeds :: Resource -> Maybe Permission
resourceNeeds r = case r of
    -- Exchange amounts: an aggregate's direct scope, and a supply chain's
    -- first rung, are the activity's own inputs with their quantities.
    GetInventory -> Just ReadInventory
    Aggregate -> Just ReadInventory
    GetSupplyChain -> Just ReadInventory
    GetConsumers -> Just ReadInventory
    CompareActivities -> Just ReadInventory
    CompareVariants -> Just ReadInventory
    -- A side whose licence keeps its lines is given as its score alone.
    ExplainScoreDifference -> Nothing
    CompareDatabases -> Just ReadInventory
    -- Their gaps and offenders quote amounts.
    GetGapReport -> Just ReadInventory
    GetQualityReport -> Just ReadInventory
    -- Each step carries its cumulative quantity and the exchange ratio
    -- between it and the next.
    GetPathTo -> Just ReadInventory
    -- The formulas of the exchanges the parameters move, and their amounts.
    GetReducedModel -> Just ReadInventory
    -- A formula's value at the defaults reads parameters and named lines: amounts.
    CheckFormula -> Just ReadInventory
    -- Their values give the amounts of the lines whose formulas read them.
    DatabaseParameters -> Just ReadInventory
    -- Each change names the amounts it replaced.
    DatabaseHistory -> Just ReadInventory
    -- What weighs in a score.
    ComputeSensitivity -> Just SeeDetailedScores
    CompareImpacts -> Just SeeDetailedScores
    GetContributingFlows -> Just SeeDetailedScores
    GetContributingActivities -> Just SeeDetailedScores
    GetGroupContributions -> Just SeeDetailedScores
    GetGroupMembers -> Just SeeDetailedScores
    GetGroupFlows -> Just SeeDetailedScores
    GetGroupSubstances -> Just SeeDetailedScores
    GetGroupCandidates -> Just SeeDetailedScores
    GetScoreContributingFlows -> Just SeeDetailedScores
    GetScoreContributingActivities -> Just SeeDetailedScores
    -- Trimmed by the operation itself.
    GetActivity -> Nothing
    GetImpacts -> Nothing
    ScoreActivity -> Nothing
    ScoreActivities -> Nothing
    RunMonteCarlo -> Nothing
    -- Category scores of each process, which a score shows anyway.
    GetComputedQualityReport -> Nothing
    ListDatabases -> Nothing
    LoadDatabase -> Nothing
    UnloadDatabase -> Nothing
    AcceptTerms -> Nothing
    DeriveDatabase -> Nothing
    CreateDatabase -> Nothing
    ListPresets -> Nothing
    SearchActivities -> Nothing
    SearchFlows -> Nothing
    GetFlowActivities -> Nothing
    CountSearchMatches -> Nothing
    ListClassifications -> Nothing
    ListGroupSets -> Nothing
    ListGeographies -> Nothing
    GetFormulaLanguage -> Nothing
    ListMethods -> Nothing
    ListScoringSets -> Nothing
    GetFlowMapping -> Nothing
    GetCharacterization -> Nothing
    ExplainCF -> Nothing
    GetCoverageReport -> Nothing
    GetFlowFactors -> Nothing
    -- Its reply echoes the lines the caller wrote.
    CreateActivities -> Nothing
    EditExchanges -> Nothing
    EditActivities -> Nothing
    SupplyMissing -> Nothing
    -- Its reply names the parameters the caller wrote and the processes that moved, no amount.
    EditDatabaseParameters -> Nothing
    EditFlows -> Nothing
    -- The write answers the files back, amounts and all.
    GetRecipes -> Just ReadInventory
    GetRecipeLines -> Just ReadInventory
    TryRecipes -> Just ReadInventory
    GetRecipeSheet -> Just ReadInventory
    ProposeRecipes -> Just ReadInventory
    WriteRecipes -> Just ReadInventory
    -- Values a caller chose, never the database's.
    ListScenarios -> Nothing
    SaveScenario -> Nothing
    DropScenario -> Nothing
    CompareMethodCollections -> Nothing
    ProfileMethodCollection -> Nothing
    LoadMethodCollection -> Nothing
    CopyMethodCollection -> Nothing
    CreateMethodCollection -> Nothing
    EditMethodFactors -> Nothing
    EditMethodCategories -> Nothing
    EditMethodScoringSets -> Nothing
    UndoMethodEdit -> Nothing
    GetMethodHistory -> Nothing
    SearchMethodFlows -> Nothing

{- | What an operation does with the process it is asked about, for the usage
log; 'Nothing' for the ones that ask about no process, or only list, search
and describe. Exhaustive like 'resourceNeeds', so a new operation is classed
when it is added.
-}
resourceUsage :: Resource -> Maybe UsageKind
resourceUsage r = case r of
    GetActivity -> Just Reading
    GetSupplyChain -> Just Reading
    GetPathTo -> Just Reading
    GetConsumers -> Just Reading
    GetInventory -> Just Inventorying
    Aggregate -> Just Inventorying
    GetImpacts -> Just Scoring
    ScoreActivity -> Just Scoring
    ScoreActivities -> Just Scoring
    RunMonteCarlo -> Just Scoring
    ComputeSensitivity -> Just Scoring
    GetReducedModel -> Just Scoring
    CheckFormula -> Nothing
    GetContributingFlows -> Just Contributing
    GetContributingActivities -> Just Contributing
    GetGroupContributions -> Just Contributing
    GetGroupMembers -> Just Contributing
    GetGroupFlows -> Just Contributing
    GetGroupSubstances -> Just Contributing
    GetGroupCandidates -> Just Contributing
    GetScoreContributingFlows -> Just Contributing
    GetScoreContributingActivities -> Just Contributing
    CompareImpacts -> Just Comparing
    CompareActivities -> Just Comparing
    CompareVariants -> Just Comparing
    ExplainScoreDifference -> Just Scoring
    -- A whole database against another, no process asked about.
    CompareDatabases -> Nothing
    GetGapReport -> Nothing
    GetQualityReport -> Nothing
    GetComputedQualityReport -> Nothing
    GetCoverageReport -> Nothing
    ListDatabases -> Nothing
    LoadDatabase -> Nothing
    UnloadDatabase -> Nothing
    AcceptTerms -> Nothing
    DeriveDatabase -> Nothing
    CreateDatabase -> Nothing
    ListPresets -> Nothing
    SearchActivities -> Nothing
    SearchFlows -> Nothing
    GetFlowActivities -> Nothing
    CountSearchMatches -> Nothing
    ListClassifications -> Nothing
    ListGroupSets -> Nothing
    ListGeographies -> Nothing
    GetFormulaLanguage -> Nothing
    ListMethods -> Nothing
    ListScoringSets -> Nothing
    GetFlowMapping -> Nothing
    GetCharacterization -> Nothing
    ExplainCF -> Nothing
    CreateActivities -> Nothing
    EditExchanges -> Nothing
    EditActivities -> Nothing
    SupplyMissing -> Nothing
    DatabaseParameters -> Nothing
    DatabaseHistory -> Nothing
    EditDatabaseParameters -> Nothing
    EditFlows -> Nothing
    GetRecipes -> Nothing
    GetRecipeLines -> Just Reading
    TryRecipes -> Nothing
    GetRecipeSheet -> Nothing
    ProposeRecipes -> Just Reading
    WriteRecipes -> Nothing
    ListScenarios -> Nothing
    SaveScenario -> Nothing
    DropScenario -> Nothing
    GetFlowFactors -> Nothing
    CompareMethodCollections -> Nothing
    ProfileMethodCollection -> Nothing
    LoadMethodCollection -> Nothing
    CopyMethodCollection -> Nothing
    CreateMethodCollection -> Nothing
    EditMethodFactors -> Nothing
    EditMethodCategories -> Nothing
    EditMethodScoringSets -> Nothing
    UndoMethodEdit -> Nothing
    GetMethodHistory -> Nothing
    SearchMethodFlows -> Nothing

-- ---------------------------------------------------------------------------
-- Projection: canonical HTTP route (primary GET)
-- ---------------------------------------------------------------------------

{- | The canonical HTTP route that this resource operation corresponds to,
as a @(method, pathSegments)@ pair. Path segments use @{name}@ for
captured parameters (matching what OpenAPI/Servant emit in path templates).

Returns 'Nothing' for resources that are MCP-only (i.e. don't have an
equivalent HTTP endpoint). pyvolca cannot call these via the runtime
dispatcher; they're reachable only through the MCP server.

For resources where multiple HTTP routes implement the same operation
(e.g. @get_impacts@ has GET and POST variants), this returns the
primary GET. The runtime dispatcher in pyvolca upgrades to POST when a
@substitutions@ body parameter is supplied.

The 'API.OpenApi' enrichment step uses this to stamp @operationId@,
@summary@, and parameter descriptions onto the auto-generated OpenAPI
spec.
-}
apiPath :: Resource -> Maybe (StdMethod, [Text])
apiPath r = case r of
    ListDatabases -> Just (GET, ["db"])
    LoadDatabase -> Just (POST, ["db", "{dbName}", "load"])
    UnloadDatabase -> Just (POST, ["db", "{dbName}", "unload"])
    AcceptTerms -> Nothing -- MCP-only: an HTTP reader accepts with the volca_terms cookie
    DeriveDatabase -> Just (POST, ["db", "{dbName}", "derive", "{newName}"])
    CreateDatabase -> Just (POST, ["db", "{newName}", "create"])
    ListPresets -> Just (GET, ["classification-presets"])
    SearchActivities -> Just (GET, ["db", "{dbName}", "activities"])
    SearchFlows -> Just (GET, ["db", "{dbName}", "flows"])
    GetFlowActivities -> Nothing -- MCP-only: the REST route answers the bare list, with no total and no limit
    GetActivity -> Just (GET, ["db", "{dbName}", "activity", "{processId}"])
    Aggregate -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "aggregate"])
    GetSupplyChain -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "supply-chain"])
    GetInventory -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "inventory"])
    GetImpacts -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "impacts", "{collection}", "{methodId}"])
    ComputeSensitivity -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "sensitivity", "{collection}", "{methodId}"])
    GetReducedModel -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "reduced-model", "{collection}"])
    GetFormulaLanguage -> Just (GET, ["formula-language"])
    CheckFormula -> Just (POST, ["db", "{dbName}", "formula-check"])
    ListMethods -> Just (GET, ["methods"])
    GetFlowMapping -> Just (GET, ["db", "{dbName}", "method", "{methodId}", "flow-mapping"])
    GetCharacterization -> Just (GET, ["db", "{dbName}", "method", "{methodId}", "characterization"])
    ExplainCF -> Just (GET, ["db", "{dbName}", "method", "{methodId}", "explain-cf", "{flowId}"])
    GetFlowFactors -> Just (GET, ["db", "{dbName}", "flow", "{flowId}", "factors"])
    GetContributingFlows -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "contributing-flows", "{collection}", "{methodId}"])
    GetContributingActivities -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "contributing-activities", "{collection}", "{methodId}"])
    GetGroupContributions -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "groups", "{collection}"])
    GetGroupMembers -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "group-members", "{collection}", "{methodId}"])
    GetGroupFlows -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "group-flows", "{collection}", "{methodId}"])
    GetGroupSubstances -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "group-substances", "{collection}", "{methodId}"])
    GetGroupCandidates -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "group-candidates", "{collection}", "{methodId}"])
    GetScoreContributingFlows -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "contributing-flows", "{collection}", "score", "{scoringSet}", "{score}"])
    GetScoreContributingActivities -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "contributing-activities", "{collection}", "score", "{scoringSet}", "{score}"])
    ListGeographies -> Nothing -- MCP-only: synthesizes geography list from in-memory database, no HTTP route
    ListClassifications -> Just (GET, ["db", "{dbName}", "classifications"])
    ListGroupSets -> Just (GET, ["db", "{dbName}", "group-sets"])
    GetPathTo -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "path-to"])
    GetConsumers -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "consumers"])
    CountSearchMatches -> Just (GET, ["db", "{dbName}", "search-counts"])
    CompareImpacts -> Nothing -- MCP-only audit tool: cross-DB diff, no canonical HTTP route
    CompareActivities -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "compare"])
    CompareVariants -> Just (POST, ["db", "{dbName}", "variants"])
    ExplainScoreDifference -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "score-difference"])
    CompareDatabases -> Just (GET, ["db", "{dbName}", "compare"])
    CompareMethodCollections -> Just (GET, ["method-collections", "{collection}", "compare"])
    ProfileMethodCollection -> Just (GET, ["method-collections", "{collection}", "profile"])
    ScoreActivity -> Just (GET, ["db", "{dbName}", "activity", "{processId}", "impacts", "{collection}"])
    ScoreActivities -> Just (POST, ["db", "{dbName}", "impacts", "{collection}"])
    RunMonteCarlo -> Just (POST, ["db", "{dbName}", "monte-carlo", "{collection}"])
    ListScoringSets -> Just (GET, ["method-collections", "{collection}", "scoring-sets"])
    GetGapReport -> Just (GET, ["db", "{dbName}", "gap-report"])
    GetQualityReport -> Just (GET, ["db", "{dbName}", "quality-report"])
    GetComputedQualityReport -> Just (GET, ["db", "{dbName}", "computed-quality-report"])
    GetCoverageReport -> Just (GET, ["db", "{dbName}", "characterization-coverage"])
    CreateActivities -> Just (POST, ["db", "{dbName}", "activities"])
    EditExchanges -> Just (POST, ["db", "{dbName}", "activity", "{processId}", "exchanges"])
    EditActivities -> Just (POST, ["db", "{dbName}", "activities", "exchanges"])
    SupplyMissing -> Just (POST, ["db", "{dbName}", "missing-suppliers", "supply"])
    DatabaseParameters -> Just (GET, ["db", "{dbName}", "parameters"])
    DatabaseHistory -> Just (GET, ["db", "{dbName}", "history"])
    EditDatabaseParameters -> Just (POST, ["db", "{dbName}", "parameters"])
    EditFlows -> Just (POST, ["db", "{dbName}", "flows"])
    GetRecipes -> Just (GET, ["db", "{dbName}", "recipes"])
    GetRecipeLines -> Just (GET, ["db", "{dbName}", "recipes", "lines"])
    TryRecipes -> Just (POST, ["db", "{dbName}", "recipes", "try"])
    GetRecipeSheet -> Just (POST, ["db", "{dbName}", "recipes", "sheet"])
    ProposeRecipes -> Just (POST, ["db", "{dbName}", "recipes", "from"])
    WriteRecipes -> Just (POST, ["db", "{dbName}", "recipes"])
    ListScenarios -> Just (GET, ["db", "{dbName}", "scenarios"])
    SaveScenario -> Just (PUT, ["db", "{dbName}", "scenarios", "{name}"])
    DropScenario -> Just (DELETE, ["db", "{dbName}", "scenarios", "{name}"])
    LoadMethodCollection -> Just (POST, ["method-collections", "{name}", "load"])
    CopyMethodCollection -> Just (POST, ["method-collections", "{collection}", "copy", "{newName}"])
    CreateMethodCollection -> Just (POST, ["method-collections", "{newName}", "create"])
    EditMethodFactors -> Just (POST, ["method-collections", "{collection}", "factors"])
    EditMethodCategories -> Just (POST, ["method-collections", "{collection}", "categories"])
    EditMethodScoringSets -> Just (POST, ["method-collections", "{collection}", "scoring-sets"])
    UndoMethodEdit -> Just (POST, ["method-collections", "{collection}", "undo"])
    GetMethodHistory -> Just (GET, ["method-collections", "{collection}", "history"])
    SearchMethodFlows -> Just (GET, ["method-collections", "{collection}", "flows"])

{- | The full OpenAPI path template for a resource, e.g.
@"/api/v1/db/{dbName}/activity/{processId}/impacts/{collection}/{methodId}"@.
Returns 'Nothing' for MCP-only resources.
-}
apiPathText :: Resource -> Maybe (StdMethod, Text)
apiPathText r = do
    (m, segs) <- apiPath r
    pure (m, "/api/v1/" <> T.intercalate "/" segs)

-- ---------------------------------------------------------------------------
-- Projection: MCP tool names (snake_case, JSON-friendly)
-- ---------------------------------------------------------------------------

-- | Name as exposed to MCP clients and (via OpenAPI operationId) to pyvolca.
mcpName :: Resource -> Text
mcpName r = case r of
    ListDatabases -> "list_databases"
    LoadDatabase -> "load_database"
    UnloadDatabase -> "unload_database"
    AcceptTerms -> "accept_terms"
    DeriveDatabase -> "derive_database"
    CreateDatabase -> "create_database"
    ListPresets -> "list_presets"
    SearchActivities -> "search_activities"
    SearchFlows -> "search_flows"
    GetFlowActivities -> "get_flow_activities"
    GetActivity -> "get_activity"
    Aggregate -> "aggregate"
    GetSupplyChain -> "get_supply_chain"
    GetInventory -> "get_inventory"
    GetImpacts -> "get_impacts"
    ComputeSensitivity -> "compute_sensitivity"
    GetReducedModel -> "get_reduced_model"
    GetFormulaLanguage -> "get_formula_language"
    CheckFormula -> "check_formula"
    ListMethods -> "list_methods"
    GetFlowMapping -> "get_flow_mapping"
    GetCharacterization -> "get_characterization"
    ExplainCF -> "explain_cf"
    GetFlowFactors -> "get_flow_factors"
    GetContributingFlows -> "get_contributing_flows"
    GetContributingActivities -> "get_contributing_activities"
    GetGroupContributions -> "get_group_contributions"
    GetGroupMembers -> "get_group_members"
    GetGroupFlows -> "get_group_flows"
    GetGroupSubstances -> "get_group_substances"
    GetGroupCandidates -> "get_group_candidates"
    GetScoreContributingFlows -> "get_score_contributing_flows"
    GetScoreContributingActivities -> "get_score_contributing_activities"
    ListGeographies -> "list_geographies"
    ListClassifications -> "list_classifications"
    ListGroupSets -> "list_group_sets"
    GetPathTo -> "get_path_to"
    GetConsumers -> "get_consumers"
    CountSearchMatches -> "count_search_matches"
    CompareImpacts -> "compare_impacts"
    CompareActivities -> "compare_activities"
    CompareVariants -> "compare_variants"
    ExplainScoreDifference -> "explain_score_difference"
    CompareDatabases -> "compare_databases"
    CompareMethodCollections -> "compare_method_collections"
    ProfileMethodCollection -> "profile_method_collection"
    ScoreActivity -> "score_activity"
    ScoreActivities -> "score_activities"
    RunMonteCarlo -> "run_monte_carlo"
    ListScoringSets -> "list_scoring_sets"
    GetGapReport -> "get_gap_report"
    GetQualityReport -> "get_quality_report"
    GetComputedQualityReport -> "get_computed_quality_report"
    GetCoverageReport -> "get_characterization_coverage"
    CreateActivities -> "create_activities"
    EditExchanges -> "edit_exchanges"
    EditActivities -> "edit_activities"
    SupplyMissing -> "supply_missing_product"
    DatabaseParameters -> "get_database_parameters"
    DatabaseHistory -> "get_database_history"
    EditDatabaseParameters -> "edit_database_parameters"
    EditFlows -> "edit_flows"
    GetRecipes -> "get_recipes"
    GetRecipeLines -> "get_recipe_lines"
    TryRecipes -> "try_recipes"
    GetRecipeSheet -> "get_recipe_sheet"
    ProposeRecipes -> "propose_recipes"
    WriteRecipes -> "write_recipes"
    ListScenarios -> "list_scenarios"
    SaveScenario -> "save_scenario"
    DropScenario -> "drop_scenario"
    LoadMethodCollection -> "load_method_collection"
    CopyMethodCollection -> "copy_method_collection"
    CreateMethodCollection -> "create_method_collection"
    EditMethodFactors -> "edit_method_factors"
    EditMethodCategories -> "edit_method_categories"
    EditMethodScoringSets -> "edit_scoring_sets"
    UndoMethodEdit -> "undo_method_edit"
    GetMethodHistory -> "get_method_history"
    SearchMethodFlows -> "search_method_flows"

-- | The resource a client names by its MCP tool name, if the registry declares one.
fromMcpName :: Text -> Maybe Resource
fromMcpName name = find ((== name) . mcpName) allResources

-- ---------------------------------------------------------------------------
-- Projection: human-readable description (shared across surfaces)
-- ---------------------------------------------------------------------------

{- | Closes the description of each tool whose answer carries a 'web_url'.
The server's instructions ("API.MCP") say it too, but a client may show its
model the tool list alone, and models left without it print bare ids.
-}
webUrlTip :: Text
webUrlTip = " Show each 'web_url' as a clickable link: it opens the Volca page."

{- | Description of the resource operation.

These strings are consumed as-is by the MCP tool metadata and stamped onto
the published OpenAPI operation. A client loads every one of them into its
model's context before the first question, so they are written terse: each
fact a caller needs, once, in as few words as hold it.
-}
description :: Resource -> Text
description r = case r of
    ListDatabases ->
        "LCA / ACV: list loaded LCA databases (Agribalyse, ecoinvent…). Call \
        \first, before searching."
    LoadDatabase ->
        "LCA / ACV: load a configured database into memory, its declared \
        \dependencies first (cross-database links). Search, score and impact tools \
        \need it loaded; list_databases names the configured ones. No effect if \
        \loaded."
    UnloadDatabase ->
        "LCA / ACV: unload a database to free memory; files stay, load_database \
        \reloads it. Refused while a loaded database depends on it: unload those \
        \first."
    AcceptTerms ->
        "LCA / ACV: record that the user accepts the terms of use a database's \
        \publisher requires before reading. A client that shows forms asks the \
        \user itself, in a form with the terms, when a tool first reads the \
        \database. Otherwise tools reading it are refused with the terms: call \
        \this only after showing the user the full terms and getting their \
        \explicit agreement, never on your own initiative, never to get past the \
        \refusal for them."
    DeriveDatabase ->
        "LCA / ACV: make a parent or child of a database under a new name. Parent \
        \(parent=true): source files reread, each multi-product block kept whole, \
        \declared shares turned into prices. Child (system_model): a parent \
        \divided by a system model, TOML text naming the default property (price, \
        \dry mass, wet mass) and exceptions, each with property, reason, and \
        \processes taken by classification or activity id. Shows a study with \
        \multi-output blocks divided by a product property, not the source's \
        \shares. Source untouched; all databases usable side by side. Full load, \
        \not a copy: seconds to minutes when large. Refused: neither or both given, \
        \child of a non-parent, model that does not read, exception taking or \
        \dividing nothing, read-only instance."
    CreateDatabase ->
        "LCA / ACV: create an empty database of your own, to write processes \
        \into with create_activities when no database at hand takes writes. \
        \Its processes take their suppliers from itself and from the databases named in depends, \
        \which must be loaded: search suppliers there, since the new one holds none. An empty \
        \depends is accepted, for processes of emissions and resources alone or a chain written \
        \whole. Kept across restarts, deletable. Refused: a dependency not loaded, \
        \name taken, quota met, read-only instance."
    ListPresets ->
        "LCA / ACV: this instance's classification filter presets: each a label \
        \over (system, value, mode) filters, for search_activities' classification \
        \parameters."
    SearchActivities ->
        "LCA / ACV: search processes by name, geography, product, \
        \classification or preset. Ranked, paginated, best first, with process \
        \IDs. Activity and product names together must hold every \
        \word, or a close spelling. Entry point for any \
        \product or process question, any language: \
        \food (yaourt, steak, pain, lait, fromage), packaging (PET, verre, carton), \
        \matériaux, énergie, transport, empreinte carbone, empreinte \
        \environnementale, impact environnemental, occupation des sols, surface \
        \agricole, prairie, pâturage, intrants, filière, chaîne amont. Names are \
        \mostly English: translate into their language first (pomme de terre: \
        \potato, acier: steel). \
        \Everything except: a not-contains, not-exact or not-starts-with classification mode, or \
        \exclude_name and exclude_location, leaves out what they match. \
        \Nothing fits: try the database's own wording, or a broader word."
    SearchFlows ->
        "LCA / ACV: search flows by name. 'kind': biosphere (substance exchanged \
        \with nature: CO2, CH4, water, land occupation), technosphere (product \
        \one process makes, another consumes) or waste. kind=biosphere keeps \
        \substances only, what factor and inventory questions \
        \want. For kind=biosphere, 'category' is the medium \
        \(air, water, soil, resource): resource taken vs \
        \emission released; other kinds have none. \
        \A whole query also finds by formula (N2O), by a name the \
        \synonym registry gives the same substance (nitrous oxide), or by CAS \
        \(10024-97-2). Only the whole query is read these ways: 'N2O \
        \emission' finds by its words alone. \
        \Next: get_flow_activities lists the processes on one side of a flow."
    GetFlowActivities ->
        "LCA / ACV: the processes on one side of one flow, by its flow_id from \
        \search_flows. role=producer: for an emission, the processes that emit \
        \it; for a product, those that supply it. role=consumer: for a \
        \resource, the processes that take it; for a product or a waste, those \
        \that use it. role=any (default): every process with an exchange on \
        \the flow. 'total' counts them all, 'processes' lists the first \
        \'limit' of them."
    GetActivity ->
        "LCA / ACV: one process in detail: \
        \name, location, exchanges, reference \
        \product, metadata, parameters its formulas read (own and database's), \
        \and, with verbose, each line's selector, formula and uncertainty, which an \
        \edit needs. The bare identifier of a process of several products reads it \
        \as written; a score is asked of one of its products. Amounts are as the process declares them, where \
        \computed tools are for 1 unit, the functional unit of their answer. \
        \exchange_type / is_input / flow filter exchanges. \
        \Metadata (description, documentation, source) comes with every filter; \
        \without hundreds of exchanges: exchange_type=technosphere, \
        \is_input=false."
    Aggregate ->
        "LCA / ACV: sum exchanges, upstream entries, or \
        \emissions and resources, with group-by filters: any \
        \'how much X in Y' in one call, e.g. 'combien de \
        \surface agricole / d'eau / d'énergie dans un produit ?' via \
        \scope=biosphere or scope=supply_chain. Examples:\n\
        \  - Electricity in direct inputs: scope=direct, is_input=true, filter_name=Electricity, filter_unit=kWh\n\
        \  - Mass breakdown of direct inputs: scope=direct, is_input=true, filter_unit=kg, group_by=name\n\
        \  - Energy upstream: scope=supply_chain, max_depth=2, filter_classification=[\"Category type=energy:exact\"]\n\
        \  - Largest pasture occupation flow: scope=biosphere, filter_name=Occupation, pasture, group_by=name\n\
        \  - Upstream electricity without double counting: scope=consumption, filter_name=electricity, filter_consumer_not=electricity\n\
        \  - Grass eaten by cattle upstream: scope=consumption, filter_name=grass, filter_consumer=cattle\n\
        \scope=supply_chain rows are cumulative \
        \upstream amounts: a filtered product \
        \feeding another (electricity high→medium→low voltage) counts twice. \
        \scope=consumption: one row per scaled supplier → consumer edge (with \
        \its product), so sums are real consumption; gross throughput by \
        \default, filter_consumer_not drops edges inside the family. Byproduct \
        \edges stay negative. filter_classification: \"System=Value[:exact|:starts-with]\" \
        \(default contains). Amounts are for 1 unit of the reference product; see \
        \'functionalUnit'. They are 'filteredTotalPerUnit' and, per group, \
        \'quantityPerUnit'. Inputs the publisher left unsupplied count as zero, in \
        \'cutoffInputs'; 'withheldCutoffs' counts those a licence hides. Every scope \
        \but direct is refused when the chain reaches inputs only a database not \
        \loaded would supply, or runs a process the allocation gate refused, \
        \naming them."
    GetSupplyChain ->
        "LCA / ACV: flat list of all upstream \
        \processes (chaîne amont, filière, \
        \intrants). 'quantityPerUnit': cumulative amount for 1 unit of the \
        \reference product (see 'functionalUnit'); step yield = supplier's \
        \scalingFactor ÷ consumer's. Summing entries feeding each other \
        \(electricity high→medium→low voltage) counts twice: use aggregate \
        \scope=consumption for totals. 'unit' \
        \is the supplier's reference unit, \
        \which SimaPro and Brightway Excel imports write in the dimension's \
        \canonical unit (kg, mj, m3), so may differ \
        \from the unit on the consumer's line: \
        \0.22 kWh shows in mj (1 kWh = 3.6 MJ). Read it off the entry. Inputs no \
        \loaded database supplies count as zero, in 'cutoffInputs'; \
        \'withheldCutoffs' counts those a licence hides."
    GetInventory ->
        "LCA / ACV: Life Cycle Inventory (LCI) of a process and its whole \
        \upstream: emissions and resources as statistics and top flows by \
        \amount. Use it, not get_impacts, for raw physical flows rather than \
        \weighted scores: land / pasture occupation (m²·year), water withdrawal \
        \(m³), emissions (kg CO₂, kg CH₄, kg N), resource \
        \extraction. Amounts are for 1 unit of the \
        \reference product; see 'functional_unit'. Inputs \
        \the publisher left unsupplied count as zero: 'cutoff_notice' opens the \
        \answer, 'cutoff_inputs' lists them, 'withheld_cutoffs' counts those a \
        \licence hides. A chain reaching inputs only a database not loaded would \
        \supply is refused, naming them."
    GetImpacts ->
        "LCA / ACV: LCIA score of a process for one impact category, with \
        \functional unit and top contributing flows. Answers empreinte carbone / \
        \environmental footprint questions, \
        \any impact category (climate change, \
        \acidification, eutrophication, land use, water scarcity, resource \
        \depletion); prefer it to web estimates. Flow 'match_kind': how its factor \
        \was found (rungs on explain_cf), null if none reaches it. \
        \'probable_misses': flows scored without a factor though \
        \the impact category writes their substance elsewhere in \
        \their medium, at a subcompartment the flow \
        \does not read, where the method collection \
        \writes nothing at the flow's own \
        \place; 'writtenAt' says where, 'upTo' what it would add at the largest of \
        \those factors, in the score's unit. 'basis' as on score_activity. Inputs \
        \the publisher left unsupplied count as zero: 'cutoff_notice' opens the \
        \answer, 'cutoff_inputs' lists them, 'withheld_cutoffs' counts those a \
        \licence hides. A chain reaching inputs only a database not loaded would \
        \supply is refused, naming them."
            <> webUrlTip
    ComputeSensitivity ->
        "LCA / ACV: sensitivity: score relative perturbations of supplier → \
        \consumer amounts. Each (consumer, supplier, delta) multiplies A_ij by \
        \(1+delta): +0.05 is +5%, -1 removes the link. Returns baseline, then per \
        \perturbation new score and deltaImpact; an error (no link, singular \
        \update) stays in its entry, the sweep goes on. Rank-1 updates on the \
        \cached factorization, ~4 ms each. Root database only. 'basis' as on \
        \score_activity."
            <> webUrlTip
    GetReducedModel ->
        "LCA / ACV: a process's scores as a function of some input parameters, \
        \to run many values outside the engine (Monte Carlo, Sobol). Parameters as \
        \get_activity lists them: {name} for the database's, {process, name} for a \
        \process's own. Per impact category of the \
        \method collection: score at the database's \
        \values ('baseline'); processes these parameters move, with exchanges as \
        \formula trees, stored amounts, emission factors; suppliers' unit scores \
        \and the scaling each gives the moving processes; \
        \scoring sets as formulas over impact category \
        \totals. Refused when a parameter moves an \
        \allocation share, or more than "
            <> T.pack (show maxProcesses)
            <> " processes."
    GetFormulaLanguage ->
        "The formula language of parameters and exchanges: each function and \
        \operator with usage, meaning, worked example; operators by binding, \
        \loosest first; rules for numbers, names, arguments."
    CheckFormula ->
        "Check a formula where it would be written, at the database's values: \
        \among a process's parameters ('process_id'), on one of its lines \
        \('exchange', position among exchanges), or among database parameters if \
        \no process. Answers value and names read, or the problem: name without \
        \value, cycle, formula that does not read. On a line, one parameter (or a \
        \number times one) whose unit does not convert to the line's is warned; \
        \products and quotients of units are not judged."
    ListMethods ->
        "LCA / ACV: the impact categories of the \
        \loaded method collections (climate change, \
        \acidification, eutrophication, land use, water scarcity…)."
    GetFlowMapping ->
        "LCA / ACV: how an impact category's \
        \characterization factors map onto database \
        \flows, with match coverage."
    GetCharacterization ->
        "LCA / ACV: an impact category's characterization \
        \factors matched to database flows. No 'flow': top \
        \factors by absolute value; with it, a name search. \
        \Gives CF value, direction, matched flow, match strategy."
    ExplainCF ->
        "LCA / ACV: why one emission or resource scores with its \
        \characterization factor, and which line of the impact \
        \category applied. Relay the 'explanation' sentences \
        \as written; do not decode the codes yourself. 'outcome': characterized, \
        \conversion_refused (factor found, unit does not convert: scores nothing) \
        \or no_factor. 'regionalFactorCount' > 0: factors by place too, so the \
        \flow may count whatever the outcome. 'match.rung', how the factor was \
        \found: flow_id (flow named by the impact category), \
        \same_unit_name (line in the flow's unit), exact_name \
        \(name and compartment), compartment_default (the compartment's line), \
        \if_absent (subcompartment without line, sent to another by the \
        \compartment table), resource_unspecified (resource read at its name's \
        \unspecified line), cas_number (same CAS), region_base_name (base \
        \substance or a synonym, region suffix untagged by the \
        \impact category), energy_content (charge \
        \per energy, or the carrier family's factor over its energy content, \
        \applied to the content the name states), ore_base_element (graded ore's \
        \base element). 'steps_tried': rungs tried before. \
        \'match.unitConversion': same_unit, unknown_unit (unit not in the table, \
        \amount kept), unit_converted, normalized_to_base_unit (factor written as \
        \'kg CO2 eq'-like expression, amount brought to base unit), energy_content \
        \(across dimensions by energy density). 'match.refusal': \
        \different_dimensions, no_base_unit, energy_bridge_failed."
            <> webUrlTip
    GetFlowFactors ->
        "LCA / ACV: which impact categories count one flow, with what factor, \
        \in every loaded method collection (or one): 'does this emission count \
        \anywhere?' in one call; explain_cf answers one impact \
        \category at a time. Per method collection, 'factors' \
        \lists impact categories with something to say, shaped as \
        \explain_cf answers (relay 'explanation'). 'outcome': characterized, \
        \conversion_refused (factor unusable: scores nothing), or no_factor with \
        \'regionalFactorCount' > 0: charged \
        \by where it occurs, \
        \so it may count though no single factor answers. \
        \'noFactor': impact categories giving no factor anywhere. \
        \All 'factors' empty: the flow adds nothing to any \
        \score, whatever its amount."
            <> webUrlTip
    GetContributingFlows ->
        "LCA / ACV: emissions and resources weighing most in one impact \
        \category: 'which emissions drive my climate change score?'. Flow \
        \'match_kind': how its factor was found (rungs on explain_cf), null if \
        \none reaches it. 'basis' as on score_activity. by_substance: one row \
        \per substance and medium, its flows added up ('flow_ids', \
        \'compartments'), no factor."
            <> coverTip
            <> webUrlTip
    GetContributingActivities ->
        "LCA / ACV: upstream processes weighing most in one impact category: \
        \'which suppliers drive my climate change score?'. Exact matrix \
        \computation, valid for cyclic chains. 'basis' as on score_activity."
            <> coverTip
            <> webUrlTip
    GetGroupContributions ->
        "LCA / ACV: how much transport, electricity, fertilisers… weigh in a \
        \score, wherever they sit upstream. Each group is a name and \
        \a filter; a process goes to the first group it answers, the root to \
        \none. attribution 'first-match' (default reading): a group counts the \
        \whole chain below its first process met; 'own': its processes' own \
        \emissions only. A group keeping a substance ('flow' in its filter) is \
        \read 'own' only: each emission goes to the first group taking its \
        \process and its substance, the root's to groups naming a substance \
        \alone. Every impact category at once, scores keyed by \
        \method id: groups, 'rest' and 'withheldDatabases' add up to 'total'. \
        \'activitiesCounted': processes of the group carrying a part. Exact, \
        \valid for cyclic chains. Then get_group_members to see a group."
            <> webUrlTip
    GetGroupMembers ->
        "LCA / ACV: the processes of one group of get_group_contributions, or \
        \of the rest when 'group' is left out, heaviest first, for one impact \
        \category. Same 'attribution' and 'groups' as that call. Under \
        \first-match, each process where the chain enters the group, with all \
        \it brings. Under 'own' with a group keeping a substance, each \
        \process's part of the emissions it gives the group, so a process may \
        \be in a group and in the rest. They add up to the group's part. \
        \'basis' as on score_activity."
            <> webUrlTip
    GetGroupFlows ->
        "LCA / ACV: the emissions and resources of one group of \
        \get_group_contributions, or of the rest when 'group' is left out, \
        \heaviest first, for one impact category: what 'Transport' or 'N2O of \
        \the fields' emits. Same 'attribution' and 'groups' as that call; \
        \'totalScore' is the group's part, and a flow's 'flowId' can start \
        \groups as get_group_candidates' candidate_flow. A database whose \
        \licence withholds its detail or its exchange amounts lists no flow, \
        \only a line under 'withheldDatabases'."
            <> webUrlTip
    GetGroupSubstances ->
        "LCA / ACV: which substances each group of get_group_contributions \
        \emits in one impact category, all groups at once: 'who emits the \
        \N2O?', the flows of a Sankey diagram from groups to substances. Same \
        \'attribution' and 'groups' as that call, read the same way. \
        \'substances': at most "
            <> T.pack (show substancesNamed)
            <> ", the ones weighing most over every part (sum of the \
               \absolute values), spelled as their largest flow; one substance is \
               \one name and one medium, whatever its sub-compartments. Each part \
               \(each group, the 'rest'): 'cells', each naming a substance by its \
               \position in that list counted from 0 (substance 0 is the first), \
               \'otherSubstances' for every other one, 'withheld' for what a \
               \database whose licence keeps its detail or its exchange amounts \
               \holds of the part (for the rest, a database keeping its detail \
               \is a line of 'withheldDatabases' instead). They add up to the \
               \part's 'score'; groups, rest and 'withheldDatabases' add up to \
               \'total'."
            <> webUrlTip
    GetGroupCandidates ->
        "LCA / ACV: groups a process or a flow could start, narrowest first. \
        \A process: its product, then each level of its classifications. A \
        \flow: that substance in its compartment, then in any, then by its CAS \
        \(which takes every form of the molecule, e.g. fossil and biogenic). \
        \Each is tried at the end of 'groups' and comes back with its part of \
        \one impact category, how many processes it takes something of and the \
        \products of the heaviest; a group taking nothing, or the same as a \
        \broader one, is left out. Name 'candidate' (a process id as \
        \get_group_members writes it) or 'candidate_flow' (a flow id as \
        \get_contributing_flows writes it), not both. Add the group chosen to \
        \'groups' as it comes."
    GetScoreContributingFlows ->
        "LCA / ACV: emissions and resources weighing most in one \
        \score of a scoring set (one number weighing a method \
        \collection's impact categories; list_scoring_sets): \
        \'which emissions drive my single score?'. Contribution \
        \= weighted sum over impact categories, so flows add up \
        \to score_activity's score. 'cf_value': \
        \what one unit of the flow adds. A score that is \
        \not a weighted sum of impact categories has no \
        \split: refused. 'basis' as on score_activity."
            <> webUrlTip
    GetScoreContributingActivities ->
        "LCA / ACV: upstream processes weighing most in one score of a scoring \
        \set (list_scoring_sets): 'which suppliers drive my single score?'. \
        \Contribution = weighted sum over impact \
        \categories, so processes add up to \
        \score_activity's score. A score that is not a weighted sum of impact \
        \categories has no split: refused. 'basis' as on score_activity."
            <> webUrlTip
    ListGeographies ->
        "LCA / ACV: a database's geography codes, with display names and parent \
        \regions. 'geo' is search_activities' geography filter."
    ListClassifications ->
        "LCA / ACV: a database's classification systems. \
        \No 'system': names and process counts only. \
        \With it: all its values, 'filter' narrowing by \
        \substring."
    ListGroupSets ->
        "LCA / ACV: groups made ready (transport, electricity, waste…) for \
        \the classification systems a database's processes carry, first \
        \set first. Pass a set's 'groups' to get_group_contributions as \
        \they come."
    GetPathTo ->
        "LCA / ACV: shortest upstream path from a process to the first \
        \upstream process whose name matches a pattern, in its database or \
        \in a dependency database it buys from. Each step: \
        \cumulativeQuantityPerUnit (cumulative amount for 1 unit of the \
        \reference product; see the top-level 'functionalUnit'), scalingFactor, \
        \localStepRatio (supplier's ÷ consumer's scalingFactor); total_ratio, \
        \their product, is the end-to-end conversion factor. Under \
        \substitutions, read in the chain get_supply_chain lists with them."
    GetConsumers ->
        "LCA / ACV: every process consuming a supplier, directly or \
        \not, as a flat list; crDepth 1 = direct consumer, 2 = \
        \consumer's consumer… Follows a raw material to what consumes \
        \it, e.g. processed foods made with one ingredient."
    CountSearchMatches ->
        "LCA / ACV: how many processes, products and flows one query matches in a \
        \database, one call. Disjoint, together the whole database: process \
        \= what is searched, read, scored, product = what one process makes \
        \and another consumes, flow = exchanged with nature or \
        \discarded. Tells what a query is about before listing: 2 processes and \
        \300 flows is a substance, not a product."
    CompareImpacts ->
        "LCA / ACV audit: score one logical process on two \
        \(database, impact category) pairs: per-impact-category \
        \delta and per-flow drill-down. For cross-database \
        \mapping audits, e.g. BAFU + EF3.1 vs SimaPro + EF3.1: flows diverging from \
        \mapping gaps, not chemistry. Headline delta.relative_pct, driven down by \
        \synonym pairs in data/flows.csv or a regenerated chem_synonyms snapshot. \
        \Each side carries 'probable_misses' (see get_impacts) and 'basis' (see \
        \score_activity)."
    ExplainScoreDifference ->
        "LCA / ACV: why two processes' scores differ for one impact category, \
        \line by line. The gap (other's score minus base's, the other put per \
        \one unit of the base's reference product: 'scale') is split onto the \
        \lines the two processes pair, as compare_activities pairs them. A line \
        \drawn in one unit on both sides splits into 'amountPart' (what its \
        \change of amount makes, at the mean weight) and 'supplierPart' (what \
        \its supplier's change of score makes, at the mean amount); otherwise it \
        \is 'unsplit' with its 'reason', or 'added' or 'removed'. The parts and \
        \'rest' add up to 'gap'; the largest come first, up to 'limit', the \
        \others summed in 'others'. Each part's 'contributions' and 'amounts' \
        \are {base, other}, an amount null on a side without one. 'collection' \
        \names the method collection the impact category was read from, the \
        \one used when none is given. A split consumed product whose two \
        \suppliers differ carries 'open': ask again with that pair to split the two \
        \suppliers' own gap, weighed on the same two roots; 'factor' times that \
        \gap gives back the part's supplierPart. A side whose licence keeps its \
        \lines is one 'withheld' part, and two sides one database keeps are one \
        \part too."
    CompareActivities ->
        "LCA / ACV: compare two processes line by line: lines only one has, \
        \lines whose amount or unit differ. Other process \
        \may be in another loaded database (other_database): \
        \adapted copy vs original. Lines pair on \
        \flow id and role, then flow name (case, trailing ' {GEO}' and SimaPro's \
        \' U'/' S' aside), compartment and role; 'match' says which ('SameFlow', \
        \'SameFlowName'), else by the process making it, renamed with its product \
        \('SameSupplier'). Role is part of a line: input turned coproduct = one \
        \removed, one added. One flow's lines in one unit are summed; one line \
        \each side with another supplier = 'SupplierChanged' (each by activity \
        \name and location); several suppliers compare totals only. A flow in \
        \several units on one side: 'uncompared'. Amounts equal within relative \
        \1e-9; units by name. 'summary': differing activity name, location, \
        \product name, allocation share, description, stated dates; product amount \
        \by its reference line. Nothing listed: same content."
    CompareVariants ->
        "LCA / ACV: put several processes of one database side by side, such as one \
        \product in several countries or sizes, per one unit of product, and ask about \
        \the lines that keep one proportion in all the others and not in one. Needs "
            <> T.pack (show askedFrom)
            <> " processes to ask, takes "
            <> T.pack (show maxVariants)
            <> " at most. A question is never an error: read the source before \
               \correcting. 'questions': process (its rank in processes, from 0); finding, \
               \'LinesOff' (amount here, expected from the others) or 'CannotTell' (the \
               \proportion here and elsewhere, either line may be the one off); inStep, how \
               \many lines agree (fewer than are off against the product: check its \
               \amount too); onlyHere, lines no other process has when one is absent. \
               \Ids left out are listed: setApart (and why), repeated, notFound, invalid."
    CompareDatabases ->
        "LCA / ACV: compare two loaded databases, usually two versions: \
        \processes added, removed, changed (with compare_activities' detail). \
        \Pairing cascade, each rung on what earlier ones left: 'SameProcessId' \
        \(same activityUUID_productUUID), 'SameActivityId' (same activityUUID of \
        \a one-product activity: renamed with its product), 'SameNames' \
        \(activity and product names, case, trailing ' {GEO}' and SimaPro's ' U'/' S' aside, same location), \
        \'SameProduct' (same reference product flow, location and activity kind, \
        \so no market pairs a production), 'SameCutNames' (names over 80 \
        \characters cut with their geography, as SimaPro \
        \does). Changed processes name their rung. A key \
        \several processes share, either side, pairs none: \
        \'ambiguous', not compared. Only stated dates differ: 'redated'; same \
        \content: 'unchanged', with rung; the three lists are all pairs. \
        \'database' is the base, usually older. Counts cover full lists, limit \
        \truncates each: pass one in a conversation (thousands differ, \
        \'unchanged' holds nearly all)."
    CompareMethodCollections ->
        "LCA / ACV: compare two loaded method collections, usually \
        \two versions or ports of one method collection: per \
        \impact category pair, factors added, removed, changed \
        \(both values and ratio). Impact categories pair on 'pairs', then \
        \by name ('SameMethodName'), then by the group label each \
        \carries ('SameImpactCategory'), case and spacing aside; a \
        \name several share is 'ambiguous', settled by 'base=other' in 'pairs'. \
        \Factors pair per direction, compartment and location in a cascade: \
        \'SameFlowId', 'SameName', 'SameSynonymClass', 'SameCAS' (refused when the \
        \registry keeps the names apart), 'SamePattern' for pattern and exclusion \
        \rows. Compartment-table fallbacks not followed: a precise subcompartment \
        \never equals unspecified; 'unspecified' is the whole medium. A factor \
        \without location whose name ends in a geography code ('Ammonia, FR') is \
        \read there. 'Occupation, ...' / 'Transformation, ...' under the whole \
        \natural-resource medium read in the land subcompartment, every land \
        \factor as input. 'reading': how both values were read per unit; equal \
        \within relative 1e-9. 'collection' is the base. Counts cover full lists, \
        \limit truncates each list of each impact \
        \category: pass one in a conversation."
    ProfileMethodCollection ->
        "LCA / ACV: what each impact category of a \
        \loaded method collection holds, without \
        \listing factors: factors per medium ('media', none for unfiled), how many \
        \written for one location and over how many locations, how many carry it \
        \at the end of the name ('Ammonia, FR'), how many zero, how many pattern or \
        \exclusion rows, and duplicates (one key, one place: a comparison cannot \
        \pair them). Compartments and locations read as \
        \compare_method_collections does."
    ScoreActivity ->
        "LCA / ACV: a process's full LCIA panel \
        \and every configured scoring set \
        \in one call: per-impact-category scores, \
        \per-set scores and impact category breakdown \
        \(one entry per scoring variable), display units, 'web_url'. One batched \
        \solve instead of get_impacts per impact \
        \category. list_scoring_sets names the \
        \sets. exchange_contributions splits each score \
        \by the process's own lines, to group into stages \
        \(ingredients, transport, packaging); 'lineNames' names each line \
        \by its position. 'allScores' opens the answer: every score with its \
        \name and unit, the rest being detail. 'scoringShares', for the \
        \scoring_sets named or with verbose: what each impact category weighs \
        \in each weighted score, by set then score, largest first, signed \
        \'sharePct' beside 'absoluteSharePct' and 'cumulativeSharePct'. Inputs its \
        \publisher left unsupplied count as zero, in 'cutoffInputs'; \
        \'withheldCutoffs' counts those a licence hides. A chain reaching inputs \
        \only a database not loaded would supply is refused, naming them. 'basis': what the score \
        \rests on (engine and commit; each database read, its release, whether \
        \copied, edited, allocated otherwise or patched; method collection, \
        \whether a modified copy; swaps and parameter values sent). Quote \
        \it with the number: scores compare only on the same basis."
            <> webUrlTip
    RunMonteCarlo ->
        "LCA / ACV: uncertainty of the scores of N processes (Monte Carlo): \
        \each iteration draws every exchange that states a distribution, in \
        \the database and in every database its chain reaches, then scores \
        \every impact category. Exchanges without a distribution and \
        \characterization factors stay fixed. Returns {seed, firstIteration, \
        \iterations, basis, methods, invalidIterations, cutsAtZero, processes, \
        \notFound, invalid, unscorable, unsolvable, refused}; each process has \
        \'deterministic' (one score per impact category, in the order of \
        \'methods'), 'summary' (mean, sd, median, percentile2_5, \
        \percentile97_5 per impact category, as numpy, pandas and R compute \
        \them by default; sd divided by n - 1), 'coverage' (per database, the \
        \exchanges of the processes its chain uses, technosphere and \
        \biosphere apart, and how many state a distribution: a process whose \
        \coverage is zero has no uncertainty to show) and, when 'draws' is \
        \true, 'draws' (one row per valid iteration, one score per impact \
        \category). Same seed, same processes, same engine and data: same \
        \draws. Ask more iterations in slices with the same seed and the next \
        \'first_iteration'. The rows of 'draws' are the iterations from \
        \firstIteration on, less those in 'invalidIterations': two requests \
        \with one seed draw the same iteration alike, so pair their rows by \
        \iteration number to get the share of iterations where one process \
        \scores lower than another."
    ScoreActivities ->
        "LCA / ACV: compare or rank N processes, on every impact \
        \category or on one scoring set, one call. Columnar JSON \
        \{scoring_set, scoring_unit, functional_unit?, columns, rows, not_found, \
        \invalid, unscorable, unsolvable, refused, cutoff_notice?, \
        \cutoff_inputs_by_process_id?, withheld_cutoffs_by_process_id?}. \
        \'columns' heads 'rows' (one scalar array per process): ['activity_name', \
        \'process_id', 'web_url', 'total', \
        \'cutoffs', <impact category keys...>]; \
        \'column_labels' gives each key its impact category and its unit, the \
        \scoring set's, not the impact category's own; \
        \'cutoffs' counts the row's upstream \
        \inputs no loaded database supplies \
        \(scored zero, listed in 'cutoff_inputs_by_process_id'). \
        \'functional_unit' ({amount: 1, unit, product}: every score is for one \
        \unit of the reference product) top-level when all rows share it, else \
        \a column holding that object per row. No scoring set named among \
        \several: no 'total', one 'scores' cell per process giving each impact \
        \category's score by name, in its own unit (column_labels). Unresolved IDs: not_found / \
        \invalid; refused allocation: unscorable; no solver answer (a loop \
        \consuming all it makes): unsolvable, one line per reason with its \
        \process_ids; a chain reaching inputs only a database not loaded would \
        \supply, or running a process the allocation gate refused: refused, one \
        \entry per process with the 'count' of such inputs (1 for the latter), \
        \'refused_notice' once saying what lifts it; the rest still \
        \ranked. 'basis' once for all (see \
        \score_activity); a row's parameter set is a position in 'parameterSets'. \
        \Set that weighs (list_scoring_sets): quote 'reading_notice' with any \
        \comparison. Ranking on one of several sets: scoring_sets: \
        \[\"<one>\"]. 'parameter_sets': each process scored at each set, \
        \'parameter_set' column after 'process_id'."
            <> webUrlTip
    ListScoringSets ->
        "LCA / ACV: formula-based scoring sets of loaded \
        \method collections, each aggregating impact category \
        \scores into weighted or normalized 'score' values \
        \(e.g. single score plus per-area-of-protection sub-scores). Per set: \
        \name, display unit, variables (each \
        \with its impact category), computed \
        \intermediates, display labels (variable \
        \→ impact category name), normalization \
        \and weighting factors, score formulas; the same set as 'rows' (label, \
        \impact categories with coefficient or \
        \formula, normalization, weight) with \
        \'sum_of_rows', scores adding up the rows, which a new row joins. \
        \'weighs': scores rest on value choices (an impact \
        \category weighed or counted otherwise than once, or \
        \normalized impact categories added), which ISO 14044 \
        \forbids in a comparison disclosed to the public. Set names key \
        \score_activity / score_activities answers; edit_scoring_sets changes rows \
        \by variable."
    GetGapReport ->
        "LCA / ACV: supplier gaps of a database: input demands still unsupplied \
        \after internal resolution and cross-database linking, per (product, \
        \supplier asked for, location, unit), ranked by demanding edges. Each \
        \gap: every blocking reason, consumer edge and distinct consumer counts, \
        \total demand, top consumers. 'What is missing to switch or complete this \
        \database's background?', typically after a relink."
    GetQualityReport ->
        "LCA / ACV: soundness report of a database, staged or loaded, for those \
        \who build or repair one: structural defects a score cannot show. Checks: \
        \reference exchange not exactly one; allocation shares not summing to \
        \100%, on some coproducts only, or outside 0-100%; outright duplicates \
        \(name, location, reference product); non-finite amounts, zero reference \
        \amount; missing metadata (description, classification, location, unit \
        \unknown to the registry); undeclared geography, read off the name (SimaPro \
        \writes 'Unspecified' in whole databases) or filled by the loader; amounts \
        \disagreeing with their formulas, unevaluable formulas \
        \(mathematicalRelation); names merging under SimaPro's 80-character cut; \
        \exchanges missing the pedigree their database carries; reference products \
        \nothing consumes (expected for final products); unbalanced land \
        \transformation 'to'/'from' areas; impossible oxygen-demand or \
        \organic-carbon order (BOD5 > COD, dissolved > total organic carbon); \
        \failing CAS check digit. Finding: severity (danger, warning, info), \
        \process, detail. get_gap_report answers 'what is missing?'."
    GetComputedQualityReport ->
        "LCA / ACV: computed checks of a LOADED database, judged against the \
        \catalogue's own norms. Scores every process with \
        \one method collection (the only loaded one, or \
        \'collection'): per-impact-category outliers \
        \on a log scale by median/MAD within (impact \
        \category, reference unit) groups (a \
        \mg-read-as-kg slip lands three orders out); entries scoring zero \
        \everywhere (empty or uncharacterized inventory); negative scores (info: \
        \fine where avoided-production credits or waste treatment dominate). \
        \get_quality_report checks what is STORED, staged databases too; this \
        \needs matrices and a loaded method collection. Same finding shape."
    GetCoverageReport ->
        "LCA / ACV: characterization coverage of a database against \
        \loaded method collections, for maintainers. Lists flows an \
        \impact category scores ONLY through a name bridge (synonym \
        \or CAS): Volca scores them, a tool matching factors \
        \by exact name scores them zero, silently. Grouped under the impact \
        \category's own name (rename target). One entry per method \
        \collection, so two versions compare side by side; optionally one."
    CreateActivities ->
        "LCA / ACV: create processes in a database of one's own, each with its \
        \name, location, reference product (name, amount, unit) and what it \
        \consumes and emits: inputs by their supplier's process_id, emission \
        \and resource lines by flow id or by name, compartment and unit, waste \
        \outputs by treatment process_id. A process of several products states \
        \them all in products, with the amounts of the whole, and what it is \
        \shared by in shared_by. A process the database already holds \
        \(same name, location, product and its unit) is refused: edit_exchanges changes it. \
        \Answer: 'written', the process_id of each process, in order, and \
        \'wholeProcesses', the processId of each process of several products with \
        \those of its products. Refused on \
        \databases read from the engine's configuration (shared background): \
        \create_database gives one of your own. 'transient': in memory only, an \
        \unload undoes it."
    EditExchanges ->
        "LCA / ACV: change what one process consumes and \
        \emits, or its name, location, description, documentation, \
        \classifications, dates and years, \
        \keeping the process: the tool that changes a process's data. \
        \Adapts an imported process to the \
        \study: drop an out-of-scope substance, \
        \fix an amount, add a missing supplier, fix name or location, give a line \
        \a formula, set or remove a process parameter. Unnamed parts stay \
        \(synonyms, pedigree, coproducts). Inventory side: \
        \input by its supplier's process_id, waste output by \
        \treatment process_id, emission or resource line by flow \
        \id (get_activity with verbose). A process of several products is \
        \corrected on the whole, by its bare identifier; set_products changes \
        \what a process makes. Selector \
        \matching nothing: refused; matching several lines: all edited, count \
        \given (a comment: refused when theirs differ). Formulas in the engine's language (get_formula_language; \
        \check_formula tries one). After all changes, a line whose formula no \
        \longer gives its amount takes the formula's value, listed under \
        \restated. Refused on databases read from the engine's configuration \
        \(shared background): copy first. 'transient': in memory only, an unload \
        \undoes it."
    EditActivities ->
        "edit_exchanges on several processes as one change: all edits judged \
        \first, all refused if one is; database rebuilt and relinked once (most of \
        \an edit's cost when large). Each element of edits: {process_id} plus \
        \edit_exchanges' arguments, no note (one note for the change). Each \
        \activity once per request, two products of one activity included. Answer: \
        \each process's report in request order, then transient and warnings \
        \once."
    SupplyMissing ->
        "Give a missing product a supplier for every process lacking it: each \
        \unanswered input asking for this product (and \
        \naming 'supplier_activity', if given) moves to the \
        \new supplier, keeping amount, formula, comment, as \
        \edit_activities' set_suppliers would. 'product' and \
        \'supplier_activity': name and supplier_activity of a \
        \get_gap_report gap. 'provider': a process_id here or \
        \in a dependency, making the product in a unit the \
        \lines convert from; one line it cannot supply refuses the whole change. \
        \Answers as edit_activities."
    DatabaseHistory ->
        "Every change to a database of one's own, oldest first: when; what, in \
        \words (processes added, rewritten, deleted; exchanges edited, amounts \
        \before and after; parameters changed); author's reason, if any; the \
        \'database' it was made on. A child lists its parent's changes first (its \
        \data carry them). Databases read from the engine's configuration have \
        \none."
    DatabaseParameters ->
        "A database's parameters, read by every process's formulas unless the \
        \process defines its own of that name: value (or formula and its value), \
        \unit, description, uncertainty. A process's own are in get_activity."
    EditDatabaseParameters ->
        "Set or remove a database's parameters, then restate every process \
        \reading them: a line whose formula no longer gives its amount takes the \
        \formula's value; the answer lists processes that moved. Formulas in the \
        \engine's language (get_formula_language). Refused, saying why: name not \
        \one word of the language or a function's, second spelling of a parameter, \
        \non-finite value, formula that does not read, process left without value, \
        \removing a name a formula reads, moving an allocation share. Refused on \
        \databases read from the engine's configuration, as edit_exchanges."
    EditFlows ->
        "Correct flows of a database: their CAS number, which links a flow to the \
        \factors of methods that name the same substance otherwise, or their \
        \subcompartment, for a resource filed nowhere in its medium (the quality \
        \report's resourcesWithoutSubcompartment) that impact categories write \
        \only at one. Filing hands every exchange of the flow to the flow of the \
        \same name, medium and unit the database files there. Scores may move. \
        \Holds for every process exchanging the flow. Answer: casSet, \
        \casUnchanged, subcompartmentSet, subcompartmentUnchanged, by flow id, \
        \and modelMoved, how many exchanges of the processes a process model \
        \computes went to the flow filed there: its files name that flow since. \
        \Refused: a text that is not a CAS number, a subcompartment the database \
        \files no such flow at (the answer lists those it does), a flow of a database this one depends on (correct it there), \
        \databases read from the engine's configuration."
    GetRecipes ->
        "The process model of a database: the recipes and tables it makes \
        \variants of processes from, file by file, with what a write of the same files would \
        \do now. Answer: files, ready (what a write would make), blocked (what is \
        \not made, by reason), uncounted (lines that give nothing, and why), lost, \
        \elsewhere and several (suppliers no longer where they were found), \
        \warnings. A database without a model answers no file."
    GetRecipeLines ->
        "Where the numbers of a process come from, when a process model computes it \
        \(get_activity says so: madeBy). One entry per line of its recipe: formula, \
        \null where the recipe writes a number, value and unit; cells, every cell \
        \read, by table, row and column, each with its value and sources; exception, \
        \why this process departs from its recipe; reaches, the supplier or the flow, \
        \with the amount the process counts; or notCounted, why the line gives \
        \nothing. Two lines that reach the same are one line of the process, whose \
        \amount is their sum."
    TryRecipes ->
        "What a change of a process model would do, scored without writing it: send \
        \the files that write_recipes would take. Answer: processes, those that \
        \would appear, leave, change or stop (reasons says why no number is left), \
        \and those that buy from them, each with its scores before and after by \
        \impact category, per unit of its product, and the lines that differ; \
        \units; refusals, what would refuse the write; heldBack, the checks that \
        \would keep one process from being made; unchanged, how many do not move; \
        \consumers, the processes written by hand that buy from one of these; write, \
        \what the write would answer. Nothing is kept: write_recipes writes it."
    GetRecipeSheet ->
        "A process model line by line, as files that are not written would make it: \
        \every line of every process, computed, or with what it waits for. {} gives \
        \the model the database holds. Answer: says, each file as what it says, a \
        \form write_recipes takes back; variants, each with the process it makes, \
        \made (in the database today), waits and lines; choices, the suppliers that \
        \no process or several answer, with those to choose from: write its id and \
        \its database in suppliers.csv; refusals, what would refuse the write. try_recipes gives the \
        \scores."
    ProposeRecipes ->
        "Make processes already written into variants: the files of a process model \
        \that makes each of them as it is, what they share written once and the rest \
        \in a row for each. They must make one same amount of product. One written \
        \here becomes a variant; one read from the files of the database, or of \
        \another one, stays as it is. Beside one read from the files of this \
        \database, its copy waits for another name or place. Answer: files and takeOver, to give \
        \as they are to try_recipes, then to write_recipes (take_over); unstated, by \
        \process, what the files do not say of it. Nothing is written. To add a \
        \variant, add a row to the table."
    WriteRecipes ->
        T.concat
            [ "LCA / ACV: make the variants of a process from a table: one recipe, one \
              \process per row, computed again at each change of a figure. For a few \
              \processes unlike each other, create_activities. If the database has a \
              \model, read it first (get_recipes): a file sent replaces the one of its \
              \name.\n"
            , "Example, two bakeries, their electricity bought from the database background:\n"
            , T.concat [name <> ":\n" <> text | (name, text) <- exampleModel]
            , "A table is NAME.csv; its column called NAME names each row. variants: the \
              \table whose rows each give a process. amount: a formula \
              \(get_formula_language) for the product's amount, reading the columns of \
              \the row by name; [computed] names a value on the way (share = \"a / b\"). \
              \A column called like another table holds one of its rows, read as \
              \table.column. A table of a single row, without a column of its name, \
              \holds for all: common.lorry. A table with a column row (1, 2, 3) is a \
              \list: total(list; formula) sums it, for_each = \"list\" repeats a line \
              \over it, both on the rows of the process.\n\
              \Lines: [[inputs]] (supplier, or recipe = \"other\" for the same row of \
              \another recipe), [[wastes]] (supplier: its treatment), [[emissions]] and \
              \[[resources]] (flow). supplier and flow name the column holding a row of \
              \suppliers.csv or flows.csv, never the row itself.\n\
              \[[exceptions]] (variant, line, reason) makes one row differ: replace = \
              \{ supplier, flow, amount or unit }, remove = true, or add = { kind, \
              \supplier or flow, amount, unit }, its supplier and flow being rows of \
              \suppliers.csv and flows.csv. With check in place of line, accept = the \
              \value admitted.\n\
              \[[taken_from]]: where the amounts come from, and their licence. Written \
              \by propose_recipes: send it back unchanged.\n\
              \suppliers.csv: every column above; give database and id (process_id of \
              \search_activities), or process, place, product and unit as the database \
              \writes them. flows.csv: "
            , reservedHeader "flows"
            , "; new holds the \
              \reason to create a flow, only when none has that name.\n\
              \A figure you do not know: leave the cell empty, never invent it. It blocks \
              \only the rows that read it: blocked says what is missing, and is no \
              \failure. A line left out on purpose: none: reason, in its supplier's cell.\n\
              \All or nothing: refused with every fault, by file and row. Answer: made \
              \(process ids), removed, blocked, uncounted (lines that give nothing), \
              \lost, elsewhere, several, changed (rows that name something else than \
              \before), warnings. Refused on databases read from the engine's \
              \configuration, as edit_exchanges."
            ]
    ListScenarios ->
        "A database's scenarios: name and parameter values, as {process?, name, \
        \value}. To score one, send its values as a scoring request's parameters. \
        \Marked shipped: come with the database (an openLCA package's parameter \
        \sets, or the values of an ILCD package's life cycle models, named after \
        \their product system or model); others saved on it, which \
        \databases read from the configuration cannot hold. One an edit made \
        \unusable (parameter removed, say) carries the problem."
    SaveScenario ->
        "Save parameter values on a database under a name, replacing what it \
        \held; the answer lists saved scenarios. Each value {name, value}, plus \
        \process for a process's own. Refused, saying why: values a scoring \
        \request would refuse, a shipped scenario's name, a database read from the \
        \configuration (copy first)."
    DropScenario ->
        "Drop a scenario saved on a database; the answer lists those left. \
        \Refused for an unknown name and for shipped scenarios (back at every \
        \load)."
    LoadMethodCollection ->
        "LCA / ACV: load a method collection into memory, so its impact \
        \categories score and take changes. A collection of one's own is not \
        \loaded after a restart: load it by the name its creation gave. No \
        \effect if loaded."
    CopyMethodCollection ->
        "LCA / ACV: copy a method collection under a new name, to change it. \
        \Declared and built-in method collections \
        \never change in place: their copies \
        \do. The copy scores as its source until changed, loaded at once; \
        \a source whose files it reads cannot be deleted before it. Named by the slug of \
        \'new_name' (lower case, dashes), given in the response; a taken name is \
        \refused."
    CreateMethodCollection ->
        "LCA / ACV: create an empty method collection of your own, loaded at \
        \once, to fill one impact category per call with edit_method_categories \
        \op import. Named by the slug of 'new_name' (lower case, dashes), given \
        \in the response. Kept across restarts (load_method_collection); no tool \
        \deletes it, HTTP does once it is unloaded. Refused: name taken, read-only instance."
    EditMethodFactors ->
        "LCA / ACV: in a loaded method collection \
        \of one's own (copy, upload or created empty), change, \
        \remove or add one characterization factor, or rescale or set every factor \
        \a selector reaches. 'op': set / remove name a factor by method_id \
        \(list_methods with verbose), flow_id and location \
        \(get_characterization or the impact category's factors), \
        \'value' (present value) choosing among several at that \
        \place; add names method_id and the whole factor; scale / set-all name a \
        \selector 'match'. Not exactly one factor: refused with candidates; two \
        \identical factors only by selector; a selector touching nothing: refused. \
        \Response: the journal line and factors touched. Declared \
        \method collections refused: copy_method_collection first."
    EditMethodCategories ->
        "LCA / ACV: in a loaded method collection \
        \of one's own (copy, upload or created empty), add, \
        \import, rename, re-unit or remove an impact category. 'op': add names \
        \'name' and 'unit' (optional 'impact_category', 'methodology'), starting \
        \with no factor (edit_method_factors adds them); import reads one impact \
        \category with its factors from 'csv'; rename, set-unit, remove name \
        \'method_id' (list_methods with verbose). A rename carries along scoring sets and \
        \unregionalized impact categories naming it. Refused: \
        \a name in use, removing an impact category a scoring \
        \set weighs (set named), a malformed csv (each defect with its lines). \
        \Response: journal line, factors touched and method_id."
    EditMethodScoringSets ->
        "LCA / ACV: change scoring sets of a loaded \
        \method collection of one's own (copy, \
        \upload or created empty), each named by 'set'. 'op': create from 'rows' (optional \
        \'unit'), remove, rename to 'name', set-unit to 'unit', set-multiplier to \
        \'multiplier' (none drops it); add-row a 'row', change-row / remove-row the \
        \row of 'variable' (list_scoring_sets); set-formula of a computed \
        \'variable'; set-score a 'score' to a 'formula', remove-score. Row: \
        \{label, terms: [{methodId, coefficient}], normalization, weight, unit}, \
        \impact categories by method_id (list_methods with verbose). \
        \A weighted row joins the score \
        \summing the rows; other scores left alone. Refused, in a sentence: \
        \formula naming nothing the set holds, cycle, zero normalization, removing \
        \a row a score reads otherwise. Response: journal line; undo_method_edit \
        \undoes it whole."
    UndoMethodEdit ->
        "LCA / ACV: undo a change to a method \
        \collection of one's own by writing its \
        \inverse as a new journal line. No 'line': latest change in effect, so \
        \repeated calls walk back one at a time, never into what a copy took from \
        \its source's configuration. 'line': that line, whatever it is (an undo \
        \line: redone). Selectors undone by restoring replaced values; a factor a \
        \later line changed refuses that, named."
    GetMethodHistory ->
        "LCA / ACV: a method collection's journal, one entry per change: line, \
        \when, what (impact category, factor, \
        \values before and after, selector and \
        \factors touched), whether it undoes another line, whether still in \
        \effect. Declared method collections: empty."
    SearchMethodFlows ->
        "LCA / ACV: flows a loaded method collection \
        \characterizes, once per direction \
        \and compartment, whose name holds every word of 'q' (case aside): the \
        \exact name first, then the closest names. Gives flowId and compartment \
        \for writing a new factor, unit (the factor's) and flowUnit (the flow's \
        \own, which a process line takes; null when the method collection \
        \does not state it, or for a pattern or an exception row)."

-- ---------------------------------------------------------------------------
-- Projection: parameter schema
-- ---------------------------------------------------------------------------

-- Common parameters that appear repeatedly. Defining them once reduces
-- noise in 'params' and keeps descriptions consistent across resources.

pDatabase :: Param
pDatabase = Param "database" "string" Required "Database name"

pSource :: Param
pSource = Param "source" "object" Optional "Where the change's figures come from: {document, page?, passage?}: the paper or report, page counted from 1, the words relied on. Covers the whole call (one page per exchange: one call each). Kept in the history (get_database_history) and the export's changes report."

pProcessId :: Param
pProcessId =
    Param
        "process_id"
        "string"
        Required
        "Process ID (activityUUID_productUUID format)"

-- | 'pProcessId', for a tool that reads or corrects a process of several products whole.
pProcessIdOrWhole :: Param
pProcessIdOrWhole = pProcessId{paramDesc = "Process ID (activityUUID_productUUID format, or the bare activityUUID of a process of several products)"}

pMethodId :: Param
pMethodId = Param "method_id" "string" Required "Impact category UUID; over MCP its name or short key ('cch') too, as list_methods gives them"

pTakeOver :: Param
pTakeOver = Param "take_over" "array" Optional "The process_ids of processes written by hand here that a row of the model makes from now on, under the same name, place, product and unit: each keeps its identifier and what buys it, and its lines become the model's. Without it, a row that would make one is refused."

pKeep :: Param
pKeep = Param "keep" "array" Optional "The process_ids of processes the model makes today and no more after this write (row removed or renamed, line of its own): each stays as a process written by hand, with its identifier, what buys it and the numbers it has now. Without it, they are removed."

{- | The whole record instead of the short form an answer takes by default over
MCP, for an assistant that edits rather than explains. The text says what the
short form is.
-}
pVerbose :: Text -> Param
pVerbose shortForm = Param "verbose" "boolean" Optional ("True: the whole record. By default, the short form: " <> shortForm)

{- | Optional collection disambiguator for the @method_id@-only tools. A method
UUID is a hash of its name, so the same UUID can be loaded under several
collections (e.g. two EF 3.1 versions). Only needed then: with a single match
the collection is inferred, and an ambiguous UUID fails loudly listing the
collections to choose from.
-}
pCollection :: Param
pCollection =
    Param
        "collection"
        "string"
        Optional
        "Method collection (list_methods). Only when the impact \
        \category UUID is loaded in several method collections \
        \(e.g. two EF 3.1 versions); an ambiguous UUID fails \
        \listing them."

{- | The collection of a tool whose answer names, in @basis@, the collection it
scored with: left out, the engine takes the instance's default, so an assistant
need not choose one.
-}
pScoringCollection :: Param
pScoringCollection =
    Param
        "collection"
        "string"
        Optional
        "Method collection (list_methods). Over MCP, leave it out to use this \
        \instance's default method collection, which 'basis' names; name \
        \one only when the person asks for it."

-- | The collection a scoring set is configured on.
pScoreCollection :: Param
pScoreCollection = Param "collection" "string" Optional "Method collection the scoring set is configured on (from list_scoring_sets). Over MCP, leave it out to use the only loaded one holding the set, else this instance's default method collection, which 'basis' names"

pScoringSet :: Param
pScoringSet = Param "scoring_set" "string" Required "Scoring set name (from list_scoring_sets)"

pScore :: Param
pScore = Param "score" "string" Required "Name of one score of that scoring set (from list_scoring_sets)"

pAttribution :: Param
pAttribution = Param "attribution" "string" Optional "first-match: a group counts the whole chain below its first process met; own: its processes' own emissions, the only reading a group keeping a substance ('flow') can have. Left out: first-match, or own when a group keeps a substance"

pGroups :: Param
pGroups =
    Param
        "groups"
        "array"
        Required
        ( "Groups in order, at most "
            <> T.pack (show maxGroups)
            <> ", names unique: {name, filter: {name?, product?, location?, \
               \classifications?: [{system, value, mode}], flow?: {name?, match?, medium?}}}. name and product: \
               \contained, case aside; location: that place or one within it; mode: contains, exact, starts-with \
               \(49 takes 4923), or a not- form, which leaves out what it matches. flow keeps emissions or \
               \resources of the group's processes, or of all if the filter names no process: name is the \
               \substance (its name, formula or CAS; match 'contains' reads it as text in the flow's name), \
               \medium one compartment (air, water, soil, natural resource…). A filter keeps something: name, \
               \product, location, a keeping classification or a flow."
        )

pLimit :: Text -> Param
pLimit = Param "limit" "integer" Optional

-- | Where a list of contributions stops, by the share of the absolute sum its rows cover.
pCoverPercent :: Param
pCoverPercent =
    Param
        "cover_percent"
        "number"
        Optional
        "Return the rows, largest first, until they cover more than this percentage (0 to 100) of the sum of absolute contributions, the row crossing it included. 80 lists the most relevant ones under the PEF rule."

{- | What every row of a list of contributions carries beside its signed part:
the shares of the absolute sum the PEF rule reads.
-}
coverTip :: Text
coverTip =
    " Each row: 'contribution_percent' signed; 'absolute_percent' and \
    \'cumulative_percent' on the sum of absolute contributions, the \
    \withheld databases' lines included (a line summing burdens and credits \
    \weighs less than they do)."

{- | Optional what-if substitutions. When non-empty, upgrades the underlying
request to the substitution-aware POST pipeline. Each entry is an object
with 'from', 'to', 'consumer' fields (bare 'actUUID_productUUID' or
qualified 'dbName::actUUID_productUUID' for cross-DB swaps).
-}
pSubstitutions :: Param
pSubstitutions =
    Param
        "substitutions"
        "array"
        Optional
        "Supplier swaps, not saved in the data, each {from: \
        \oldSupplierPID, to: newSupplierPID, consumer: consumerPID}; \
        \a PID bare (root database) or dbName::pid (other \
        \database)."

{- | Optional parameter values: the database at these values is the one the
request reads, and substitutions are made on it.
-}
pParameters :: Param
pParameters =
    Param
        "parameters"
        "array"
        Optional
        "Input parameter values, as get_activity lists them: {name, value} for the \
        \database's, {process, name, value} for a process's own. Exchanges whose \
        \formulas read them are recomputed first."

{- | Optional sets of parameter values: each activity of a batch is scored
once at each of them.
-}
pParameterSets :: Param
pParameterSets =
    Param
        "parameter_sets"
        "array"
        Optional
        "Sets of input parameter values, each a list shaped as get_impacts' \
        \'parameters'. Every process is scored \
        \at each set in turn; without it, \
        \at the database's own values."

{- | Optional switch to drop delayed long-term emissions before scoring.
Shared by 'get_impacts', 'score_activity' and 'score_activities'. Long-term
flows are always emissions (never resources), so excluding them never
touches regionalized water/land categories.
-}
pExcludeLongTerm :: Param
pExcludeLongTerm =
    Param
        "exclude_long_term"
        "boolean"
        Optional
        "True: score without delayed long-term (> 100 yr) emissions, as out of \
        \scope. They are never resources, so regionalized water and land are \
        \unaffected. Default false (kept, the ecoinvent/EF convention)."

{- | The 'scoring_sets' parameter, shared by 'score_activity' and
'score_activities' but with slightly different semantics:

  * 'score_activity' (single activity): when supplied, restricts the
    response's scoringResults / scoringUnits / scoringIndicators to
    these scoring set names. Omitted or empty keeps every set
    configured on the collection.
  * 'score_activities' (batch): picks the single scoring set the
    columnar response is projected against (one unit, one column list).
    Pass exactly one name in the array. When omitted and the collection
    has a single scoring set configured, that one is auto-picked; with
    multiple sets configured, omitting is an error.

In both cases an unknown name is a hard error that lists what's
configured.
-}
pScoringSetsFilter :: Param
pScoringSetsFilter =
    Param
        "scoring_sets"
        "array"
        Optional
        "Scoring set names (list_scoring_sets). score_activity: keeps only these \
        \in scoringResults / scoringUnits / scoringIndicators. score_activities: \
        \the one set to rank on, one name, auto-picked when the method collection has \
        \one; several and none named, each impact category in its own unit. An unknown name fails, listing the names."

-- | Opt-in summary mode for 'score_activities'.
pSummaryOnly :: Param
pSummaryOnly =
    Param
        "summary_only"
        "boolean"
        Optional
        "True: one 'dominant_indicator' column \
        \instead of one per scoring-set column, \
        \cells {key, share_pct} (e.g. {\"key\": \"ldu\", \
        \\"share_pct\": 82.3}), the column (an impact category or \
        \a computed variable) with the largest absolute share of the row's total. For large \
        \batches before score_activity on one PID. Default false."

-- | Parameters accepted by a resource operation.
params :: Resource -> [Param]
params r = case r of
    ListDatabases -> []
    LoadDatabase -> [pDatabase]
    UnloadDatabase -> [pDatabase]
    AcceptTerms -> [pDatabase]
    DeriveDatabase ->
        [ pDatabase
        , Param "new_name" "string" Required "Name to register the new database under. Must not already exist."
        , Param "parent" "boolean" Optional "If true, make a parent: the source's files read again with each block of several products kept whole. Give this or system_model, not both."
        , Param "system_model" "string" Optional "The text of a system model's TOML file, to make a child of a parent. Example: name = \"Agribalyse, economic\"  version = \"1.0.0\"  [allocation] default = \"price\"  [[allocation.exceptions]] key = \"wet mass\"  reason = \"...\"  classification = { system = \"Category\", value = \"Agricultural\\\\Food\\\\Cheese production\" } (processes = [\"<activity id>\", ...] instead of classification for a few processes)."
        ]
    CreateDatabase ->
        [ Param "new_name" "string" Required "Name to register the new database under. Must not already exist."
        , Param "depends" "array" Required "Names of the loaded databases its processes take their suppliers from (list_databases), [] for none."
        ]
    ListPresets -> []
    SearchActivities ->
        [ pDatabase
        , Param "name" "string" Optional "Words in the language of the database's names (usually English), or the exact name with exact=true. A source file's dataset identifier (SimaPro 'Process identifier'), whole or its four or more distinguishing characters, puts that dataset's products first. Omitted: the other filters alone choose."
        , Param "geo" "string" Optional "Location (e.g. 'FR', 'DE', 'GLO') and every location inside it ('US' matches 'US-WECC', 'RER' matches 'FR'), per the engine's location table, never the spelling: 'GL' does not match 'GLO'. The location itself comes first."
        , Param "product" "string" Optional "Product name filter"
        , Param "exact" "boolean" Optional "True: the name equals (case aside) instead of containing, and geo is that location alone, not the ones inside it"
        , Param "preset" "string" Optional "Classification preset (list_presets), expanded to its filters; combines with explicit classification filters."
        , Param "classification" "string" Optional "Classification system (e.g. 'ISIC rev.4 ecoinvent', 'CPC'; list_classifications)."
        , Param "classification_value" "string" Optional "Value within the classification system to match"
        , Param "classification_match" "string" Optional "Match mode, case aside: contains (substring, default), exact (or equals: the whole value), starts-with (a code and the codes under it: 65 takes 6511 but not 2365), not-contains, not-exact or not-starts-with (leave out what matches). Any other word is refused."
        , Param "classifications" "array" Optional "Several classification filters, each {system, value, mode}, mode as classification_match gives it (default contains); instead of classification, classification_value and classification_match, not with them. Filters on one system keep what any of them matches; every not- filter leaves out what it matches."
        , Param "exclude_name" "array" Optional "Names to leave out: each removes the processes a search for that name alone finds. Blank ones are dropped."
        , Param "exclude_location" "array" Optional "Locations to leave out: each removes every process located there or inside it. Blank ones are dropped."
        , Param "process" "array" Optional "Process IDs (activityUUID_productUUID) to list instead of searching, in the order given, through the geo, product, exact and classification filters; name and sort ignored. An ID not held is left out; a malformed one, or a bare activity UUID naming several processes, is refused."
        , pLimit "Max results (default 20)"
        , pVerbose "processes without their source's block and type, nor fields stating nothing; 'process_page' is the address of any of them."
        ]
    SearchFlows ->
        [ pDatabase
        , Param "query" "string" Required "Flow name, formula or CAS to search for"
        , Param "kind" "string" Optional "Keep only these kinds of flow: technosphere | biosphere | waste. Name several separated by commas, as in \"biosphere,waste\". Omit for all three."
        , pLimit "Max results (default 20)"
        ]
    GetFlowActivities ->
        [ pDatabase
        , Param "flow_id" "string" Required "Database flow UUID, as returned by search_flows"
        , Param "role" "string" Optional "producer | consumer | any (default)"
        , pLimit "Max processes listed (default 50)"
        , pVerbose "processes without their source's block and type, nor fields stating nothing; 'process_page' is the address of any of them."
        ]
    GetActivity ->
        [ pDatabase
        , pProcessIdOrWhole
        , Param "exchange_type" "string" Optional "\"technosphere\" (products, inputs), \"biosphere\" (emissions, resources), \"waste\" (residuals sent to treatment) or \"all\" (default)"
        , Param "is_input" "boolean" Optional "True: inputs only; false: outputs only; omitted: both. Combines with exchange_type."
        , Param "flow" "string" Optional "Flow name or synonym, read as search_flows does: every word, case-blind, any order, punctuation optional"
        , pVerbose "what describes the process, then its lines in groups, what it makes and uses before what it emits; past a number of them, 'countsNotListed' counts the others: filter to read them. Comments come with 'flow'. Without selectors, formulas and uncertainty: ask verbose before an edit."
        ]
    Aggregate ->
        [ pDatabase
        , pProcessId
        , Param "scope" "string" Required "direct | supply_chain | biosphere | consumption"
        , Param "is_input" "boolean" Optional "Only for scope=direct: true=inputs only, false=outputs only"
        , Param "max_depth" "integer" Optional "Only for scope=supply_chain: max hops from the root process"
        , Param "filter_name" "string" Optional "Case-insensitive substring on flow or process name"
        , Param "filter_name_not" "string" Optional "Comma-separated substring exclude list"
        , Param "filter_unit" "string" Optional "Whole unit name, case-insensitive: \"MJ\" and \"mj\" are the same unit, \"kg\" does not match \"kgm\""
        , Param "preset" "string" Optional "Name of a classification preset (from list_presets): expanded and merged into filter_classification."
        , Param "filter_classification" "array" Optional "List of \"System=Value[:exact|:starts-with]\" strings; defaults to 'contains' mode"
        , Param "filter_exchange_type" "string" Optional "Only for scope=direct: technosphere | biosphere | waste"
        , Param "filter_target_name" "string" Optional "Only for scope=direct on consumed products, or scope=consumption: filter by supplier name"
        , Param "filter_consumer" "string" Optional "Only for scope=consumption: case-insensitive substring on the consumer's name"
        , Param "filter_consumer_not" "string" Optional "Only for scope=consumption: comma-separated consumer-name exclude list (each item is a substring; a name containing a comma cannot be expressed)"
        , Param "filter_is_reference" "boolean" Optional "Filter by reference-product flag (typically for outputs)"
        , Param "group_by" "string" Optional "name | flow_id | name_prefix | unit | classification.<system> | location | target_name | consumer_name"
        , Param "aggregate" "string" Optional "sum_quantity | count | share (default: sum_quantity)"
        ]
    GetSupplyChain ->
        [ pDatabase
        , pProcessId
        , Param "name" "string" Optional "Filter by process name"
        , Param "location" "string" Optional "Filter by geography/location: that location, plus every location inside it ('US' also matches 'US-WECC'), case-insensitive"
        , pLimit "Max results (default 100)"
        , Param "min_quantity" "number" Optional "Min 'quantityPerUnit', absolute value: entries at or below it are dropped"
        , Param "max_depth" "integer" Optional "Max depth from root (1 = direct inputs only)"
        , Param "preset" "string" Optional "Classification preset (list_presets), expanded to its filters; unioned with explicit classification filters."
        , Param "classification" "string" Optional "Classification system name (e.g. 'Category', 'Category type')"
        , Param "classification_value" "string" Optional "Value within the classification system"
        , Param "classification_match" "string" Optional "Match mode, case aside: contains (substring, default), exact (or equals: the whole value), starts-with (a code and the codes under it: 65 takes 6511 but not 2365), not-contains, not-exact or not-starts-with (leave out what matches). Any other word is refused."
        , pSubstitutions
        , pParameters
        ]
    GetInventory ->
        [ pDatabase
        , pProcessId
        , Param "flow" "string" Optional "Flow name or synonym, read as search_flows does: every word, case-blind, any order, punctuation optional"
        , pLimit "Max flows, largest absolute amount first. Default: 50 over MCP, all over HTTP"
        , pSubstitutions
        , pParameters
        ]
    GetImpacts ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , Param "top_flows" "integer" Optional "Number of top contributing flows to return (default 5)"
        , pSubstitutions
        , pParameters
        , pExcludeLongTerm
        , Param "include_diagnostics" "boolean" Optional "True: uncharacterized flows above 0.1% of total |amount|, each with up to 3 similar candidate CFs (PubChem-expanded Jaccard + CAS), to tell impact category gaps from mapping bugs."
        ]
    ComputeSensitivity ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , Param
            "perturbations"
            "array"
            Required
            "Perturbations, each scored on its own: {consumer: ProcessId, supplier: \
            \ProcessId, delta: number, label?: string}. delta is RELATIVE: A_ij × \
            \(1+delta); +0.05 for +5%, -1 removes the link. Both processes in the root \
            \database. label is echoed back."
        ]
    GetReducedModel ->
        [ pDatabase
        , pProcessId
        , Param "collection" "string" Required "Method collection name (list_methods)"
        , Param
            "parameters"
            "array"
            Required
            "The input parameters the model is a function of, as get_activity lists them. \
            \Each entry: {name} for a parameter of the database, {process, name} for a \
            \process's own."
        , pExcludeLongTerm
        ]
    GetFormulaLanguage -> []
    CheckFormula ->
        [ pDatabase
        , Param "formula" "string" Required "The formula, in Volca's language (get_formula_language)"
        , Param "process_id" "string" Optional "The process whose parameters and named lines the formula reads; the database's parameters alone when absent"
        , Param "exchange" "integer" Optional "The line the formula would be written on, by its position among the process's exchanges as get_activity lists them"
        ]
    ListMethods ->
        [ Param "collection" "string" Optional "Only this method collection's"
        , pVerbose "by method collection, each impact category's name, unit and short key, the two names the other tools take for it; no UUID."
        ]
    GetFlowMapping ->
        [ pDatabase
        , pMethodId
        , pCollection
        , Param "verbose" "boolean" Optional "True: beyond coverage stats, unmatched_cfs (CFs with no database flow) and, with process_id, unmatched_db_flows (flows no CF reaches, from 0.1% of its inventory)."
        , Param "process_id" "string" Optional "With verbose, the process whose inventory unmatched_db_flows reads, largest share first."
        , Param "max_unmatched" "integer" Optional "Cap on each unmatched list (default 50)"
        ]
    GetCharacterization ->
        [ pDatabase
        , pMethodId
        , pCollection
        , Param "flow" "string" Optional "Filter by flow name (case-insensitive substring, matches both the impact category's CF name and the database flow name)"
        , pLimit "Max results (default 20)"
        ]
    ExplainCF ->
        [ pDatabase
        , pMethodId
        , pCollection
        , Param "flow_id" "string" Required "Database flow UUID, as returned by search_flows or in the flow_id field of get_contributing_flows"
        ]
    GetFlowFactors ->
        [ pDatabase
        , Param "flow_id" "string" Required "Database flow UUID, as returned by search_flows or in the flow_id field of get_contributing_flows"
        , Param "collection" "string" Optional "Method collection name (from list_methods) to ask alone; every loaded method collection when omitted"
        ]
    GetContributingFlows ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , pLimit "Max flows to return, largest contribution first in absolute value (default 20; the cap of cover_percent, 100 when omitted)"
        , pCoverPercent
        , Param "by_substance" "boolean" Optional "True: gather the flows of one name (case aside) and one medium in one row, e.g. fossil carbon dioxide to urban air, rural air and the stratosphere; the shares and cover_percent then read the rows gathered. Two databases spelling a substance differently keep two rows."
        , pExcludeLongTerm
        , Param "include_diagnostics" "boolean" Optional "True: uncharacterized flows above 0.1% of total |amount|, each with up to 3 similar candidate CFs (PubChem-expanded Jaccard + CAS)."
        ]
    GetContributingActivities ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , pLimit "Max processes to return, largest contribution first in absolute value (default 10; the cap of cover_percent, 100 when omitted)"
        , pCoverPercent
        , pExcludeLongTerm
        ]
    GetGroupContributions ->
        [ pDatabase
        , pProcessId
        , Param "collection" "string" Required "Method collection name (list_methods)"
        , pAttribution
        , pGroups
        , pExcludeLongTerm
        ]
    GetGroupMembers ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , pAttribution
        , pGroups
        , Param "group" "string" Optional "Name of the group to list; left out, the rest"
        , pLimit "Max processes to return, sorted by contribution (default 10)"
        , pExcludeLongTerm
        ]
    GetGroupFlows ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , pAttribution
        , pGroups
        , Param "group" "string" Optional "Name of the group to list; left out, the rest"
        , pLimit "Max flows to return, sorted by contribution (default 20)"
        , pExcludeLongTerm
        ]
    GetGroupSubstances ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pScoringCollection
        , pAttribution
        , pGroups
        , pExcludeLongTerm
        ]
    GetGroupCandidates ->
        [ pDatabase
        , pProcessId
        , pMethodId
        , pCollection
        , pAttribution
        , pGroups
        , Param "candidate" "string" Optional "Process to group by, as get_group_members writes its id (db::id for another database)"
        , Param "candidate_flow" "string" Optional "Flow to group by, as get_contributing_flows writes its flow_id"
        , pExcludeLongTerm
        ]
    GetScoreContributingFlows ->
        [ pDatabase
        , pProcessId
        , pScoreCollection
        , pScoringSet
        , pScore
        , pLimit "Max flows to return, sorted by contribution (default 20)"
        , pExcludeLongTerm
        ]
    GetScoreContributingActivities ->
        [ pDatabase
        , pProcessId
        , pScoreCollection
        , pScoringSet
        , pScore
        , pLimit "Max processes to return, sorted by contribution (default 10)"
        , pExcludeLongTerm
        ]
    ListGeographies ->
        [ pDatabase
        ]
    ListClassifications ->
        [ pDatabase
        , Param "system" "string" Optional "Classification system name to inspect (e.g. 'ISIC rev.4 ecoinvent'). If omitted, returns only system names and counts."
        , Param "filter" "string" Optional "Substring filter applied to values when a system is specified (case-insensitive)."
        ]
    ListGroupSets ->
        [ pDatabase
        ]
    GetPathTo ->
        [ pDatabase
        , pProcessId
        , Param "target" "string" Required "Case-insensitive name substring to stop at"
        , pSubstitutions
        , pParameters
        ]
    CountSearchMatches ->
        [ pDatabase
        , Param "query" "string" Required "The search term to count matches for"
        ]
    GetConsumers ->
        [ pDatabase
        , Param "process_id" "string" Required "Process ID of the supplier (activityUUID_productUUID format)"
        , Param "name" "string" Optional "Filter by name (case-insensitive substring)"
        , Param "location" "string" Optional "Filter by geography/location (e.g. 'FR', 'DE'): that location, plus every location inside it ('RER' also matches 'FR'), case-insensitive"
        , Param "product" "string" Optional "Filter by product name (case-insensitive substring)"
        , Param "preset" "string" Optional "Name of a classification preset (from list_presets): expands to its bundled filters"
        , Param "classification" "string" Optional "Classification system name (e.g. 'ISIC rev.4 ecoinvent')"
        , Param "classification_value" "string" Optional "Classification value substring to match"
        , Param "classification_match" "string" Optional "Match mode, case aside: contains (substring, default), exact (or equals: the whole value), starts-with (a code and the codes under it: 65 takes 6511 but not 2365), not-contains, not-exact or not-starts-with (leave out what matches). Any other word is refused."
        , pLimit "Max results (default 1000)"
        , Param "max_depth" "integer" Optional "Max hops from supplier (1 = direct consumers only)"
        , Param "include_edges" "boolean" Optional "True: also every supplier → consumer edge between processes reachable from the supplier, to rebuild paths without get_path_to."
        ]
    CompareImpacts ->
        [ Param "database_a" "string" Required "First database name"
        , Param "process_id_a" "string" Required "Process ID in database_a (activityUUID_productUUID format)"
        , Param "method_id_a" "string" Required "Impact category UUID for the A side; over MCP its name or short key too"
        , Param "collection_a" "string" Optional "Method collection for the A side; this instance's default method collection when omitted, which 'basis' names."
        , Param "database_b" "string" Required "Second database name"
        , Param "process_id_b" "string" Required "Process ID in database_b (activityUUID_productUUID format)"
        , Param "method_id_b" "string" Required "Impact category UUID for the B side; over MCP its name or short key too"
        , Param "collection_b" "string" Optional "Method collection for the B side; this instance's default method collection when omitted, which 'basis' names."
        , Param "top_flows" "integer" Optional "Per-side flow drill-down depth (default 10)"
        ]
    ExplainScoreDifference ->
        [ pDatabase
        , pProcessId
        , Param "other_process_id" "string" Required "Process ID of the process to explain the base's score against (activityUUID_productUUID format)"
        , Param "method" "string" Required "Impact category UUID, of the method collection (over MCP its name or short key too); a scoring set's total is not split"
        , Param "other_database" "string" Optional "Loaded database holding that process, when it is not this one"
        , Param "collection" "string" Optional "Method collection (list_methods) the impact category is read from. Left out, this tool takes this instance's default method collection when it carries the impact category, else the only loaded method collection that does; the REST route and pyvolca take only the latter, and refuse when several carry it. The answer's 'collection' names the method collection used."
        , pLimit "How many parts to list, largest first, one or more; the others are summed in 'others' (default 10 over MCP, 20 on the REST route)"
        , pExcludeLongTerm
        , Param "open" "object" Optional "The pair of suppliers a part's 'open' names, as {base: {database, process_id}, other: {database, process_id}}, or that 'open' pasted as the answer gives it: both sides or neither. The two roots stay the processes named above."
        ]
    CompareActivities ->
        [ pDatabase
        , pProcessId
        , Param "other_process_id" "string" Required "Process ID of the process to compare against (activityUUID_productUUID format)"
        , Param "other_database" "string" Optional "Loaded database holding that process, when it is not this one"
        ]
    CompareVariants ->
        [ pDatabase
        , Param "process_ids" "array" Required ("The processes to put side by side, by process_id. " <> T.pack (show askedFrom) <> " at least to be asked anything.")
        , Param "unit" "string" Optional "Unit of product to put the amounts per, such as kg. By default, the one of the measure most of the processes share; the others are set apart."
        , pVerbose "the processes, the questions, and the amounts of only the lines they name. The whole record has every line."
        ]
    CompareDatabases ->
        [ pDatabase
        , Param "other_database" "string" Required "Loaded database to compare against, usually the newer version"
        , pLimit "Max entries per list (added, removed, changed, redated, ambiguous, unchanged), in name order (default: all). The counts always cover the full lists."
        ]
    CompareMethodCollections ->
        [ Param "collection" "string" Required "Base method collection, usually the older version"
        , Param "other_collection" "string" Required "Loaded method collection to compare against"
        , Param "pairs" "array" Optional "Impact categories to pair by hand, each written \"base=other\" with the two impact category names; taken before any other pairing"
        , Param "category" "string" Optional "Compare only the pair whose base impact category has this name, which is much faster than comparing them all; the unpaired and ambiguous impact categories are still listed"
        , pLimit "Max entries per list of each impact category (added, removed, changed, ambiguous, unconvertible), in order (default: all). The counts always cover the full lists."
        ]
    ProfileMethodCollection ->
        [ Param "collection" "string" Required "Loaded method collection to profile"
        ]
    ScoreActivity ->
        [ pDatabase
        , pProcessId
        , pScoringCollection
        , pSubstitutions
        , pParameters
        , pExcludeLongTerm
        , pScoringSetsFilter
        , Param "exchange_contributions" "boolean" Optional "True: each impact category's result lists what each of the process's lines adds ('exchangeContributions': position as get_activity numbers exchanges, contribution, share), largest first, summing to the score. Scoring-set scores not split. Not with 'substitutions'. Empty when the licence keeps detail or inventory to itself. Default false."
        , Param "top_flows" "integer" Optional "How many top contributing flows each impact category lists in 'topContributors' (default 5, or this engine's limit when lower; 0 in the short form unless method_id is given). 0 leaves them out, for an answer a fraction of the size when get_contributing_flows gives the flows."
        , Param "method_id" "string" Optional "Details this impact category alone (name, short key or UUID): its flows, and its lines with exchange_contributions. The other scores stay in 'allScores'."
        , pVerbose "every score once, what it is for, its basis and its warnings; flows and lines only where method_id, top_flows or exchange_contributions ask for them, 'scoringShares' only for the scoring_sets named."
        ]
    RunMonteCarlo ->
        [ pDatabase
        , pScoringCollection
        , Param "process_ids" "array" Required "Process IDs to run (activityUUID_productUUID), all on the same iterations."
        , Param "seed" "integer" Required ("The seed of the draws, at most " <> T.pack (show largestExactInteger) <> " (2^53 - 1). Quote it with the result: it reproduces the run.")
        , Param "iterations" "integer" Required ("How many iterations, at most " <> T.pack (show maxIterations) <> " in one call; 0 gives the deterministic scores and the coverage without a run.")
        , Param "first_iteration" "integer" Optional "The number of the first iteration (default 0): a slice of a longer run starts where the previous one stopped."
        , Param "draws" "boolean" Optional "True: each valid iteration's scores come back, one row per iteration (default false)."
        ]
    ScoreActivities ->
        [ pDatabase
        , pScoringCollection
        , Param "process_ids" "array" Required "Process IDs to score (activityUUID_productUUID). All resolved in one multi-RHS solve."
        , pScoringSetsFilter
        , pSummaryOnly
        , pExcludeLongTerm
        , pParameterSets
        ]
    ListScoringSets ->
        [ Param "collection" "string" Optional "Method collection name. If omitted, returns scoring sets across all loaded method collections, grouped by method collection."
        ]
    GetGapReport ->
        [ pDatabase
        , pLimit "Max gaps, biggest first (default all); header counts cover the full report."
        ]
    GetQualityReport ->
        [ pDatabase
        , pLimit "Max findings per check, worst first (default all); offenderCount covers the full list."
        ]
    GetComputedQualityReport ->
        [ pDatabase
        , Param "collection" "string" Optional "Method collection to score with; required when several are loaded."
        , pLimit "Max findings per check, worst first (default all); offenderCount covers the full list."
        ]
    GetCoverageReport ->
        [ pDatabase
        , Param "collection" "string" Optional "One loaded method collection (list_methods); every one when omitted."
        , pLimit "Max bridge groups per method collection (default all); bridgeGroupCount covers the full list."
        ]
    CreateActivities ->
        [ pDatabase
        , Param "activities" "array" Required "One element per process to create: {name, location, product_name, product_amount, product_unit (or products and shared_by, for several products), description?, documentation?, classifications?, dates?, edition?, quality_rating?, inputs?, biosphere?, waste_outputs?}."
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    EditExchanges ->
        [ pDatabase
        , pProcessIdOrWhole
        , Param "remove" "array" Optional "Lines to drop, each by the selector get_activity gives with verbose: {kind, provider|flow, location?}; kind \"input\" or \"waste\" with the supplier's process_id (or flow id and location for a line naming no supplier), or \"biosphere\" with the flow id."
        , Param "set_amounts" "array" Optional "Lines to restate: {select: {kind, provider|flow, location?}, amount, spread?, removeSpread?}. spread replaces the line's distribution, removeSpread: true drops it, neither keeps it scaled to the new amount. amount left out (or null) when you do not know it: the user is asked for it."
        , Param "add_inputs" "array" Optional "Consumed products to add: {provider, amount, unit?, comment?, spread?}, provider being the supplier process; the flow follows from it. amount left out (or null) when you do not know it: the user is asked for it."
        , Param "add_biosphere" "array" Optional "Emission and resource lines to add: {direction, amount, spread?} plus flow (an existing flow id) or name + compartment + unit, reaching the flow the database declares under them, new only when none does. amount left out (or null) when you do not know it: the user is asked for it."
        , Param "add_waste_outputs" "array" Optional "Waste outputs to add: {provider, amount, unit?, comment?, spread?}, provider being the treatment process. amount left out (or null) when you do not know it: the user is asked for it."
        , Param "set_name" "string" Optional "The new activity_name."
        , Param "set_location" "string" Optional "The process's new location code (e.g. FR)."
        , Param "set_description" "array" Optional "The process's new description, one string per paragraph; [] clears it."
        , Param "set_documentation" "array" Optional "Documentation sections to write: {name, value}, name the section's heading (Technology, Time period, Geography, Published in, or any other), value its text, or null to erase it. A section not listed stays."
        , Param "set_classifications" "array" Optional "Classifications to set: {name, value}, name the system, value null to erase. One not listed stays."
        , Param "set_dates" "array" Optional "Dates to set: {name, value}, name created, lastRevised or stated, value YYYY-MM-DD, or null to erase."
        , Param "set_edition" "array" Optional "Years and version to set: {name, value}, name referenceYear, validUntil or version, value null to erase."
        , Param "set_quality_rating" "array" Optional "Criteria of the process's data quality rating to set, an expert's judgement: {name, value}, name inventoryValues.precision, inventoryValues.representativeness, includedDatasets.precision, includedDatasets.representativeness or dataConnections.representativeness, value a rating from \"1.0\" to \"4.0\" by halves or \"5.0\", \"not applicable\" for the last three, or null to erase."
        , Param "set_parameters" "array" Optional "Process parameters to add, or replace whole under the same spelling (unit, description or uncertainty left out is dropped): {name} plus value (uncertainty?) or formula, unit?, description?."
        , Param "set_formulas" "array" Optional "Lines to give a formula: {select: {kind, provider|flow, location?}, formula}; null drops the formula, keeping the amount."
        , Param "set_prices" "array" Optional "Product prices, for a process that its author or a database shares by price: {product, price}, product the flow id of the reference product or a coproduct, price {amount, unit} for one unit of the product with the currency as unit, or null to remove. set_products takes a price per another unit."
        , Param "set_dry_masses" "array" Optional "Product dry masses, for a process that its author or a database shares by dry mass: {product, dryMass}, product as in set_prices, dryMass {amount, unit} for one unit of the product in a mass unit, or null to remove."
        , Param "set_wet_masses" "array" Optional "Product wet masses, for a process that its author or a database shares by wet mass: {product, wetMass}, for one unit of the product, as set_dry_masses. On a product in litres or cubic metres it is the density, multiplied by the line's amount, which alone cannot be weighed."
        , Param "set_products" "object" Optional "Every product the process makes from now on and what it is shared by: {products, shared_by}, with no other change in the call. A product left out is no longer made; a price or a mass left out of one already made stays."
        , Param "set_suppliers" "array" Optional "Inputs to move to another supplier, linked or not: {select: {kind: \"input\", provider|flow, location?}, provider}, provider the new supplier's process_id here or in a dependency. The line keeps amount, unit, formula, comment, pedigree."
        , Param "set_comments" "array" Optional "Comments to write on lines already there, e.g. where a figure comes from: {select: {kind, provider|flow, location?}, comment}; null takes the comment away. Refused when the selector names lines whose comments differ."
        , Param "remove_parameters" "array" Optional "Process parameters to remove, once the formulas set here no longer read them. Refused while a formula reads one the database does not define."
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    SupplyMissing ->
        [ pDatabase
        , Param "product" "string" Required "The missing product: the name of a gap get_gap_report lists."
        , Param "supplier_activity" "string" Optional "The supplier_activity of that gap, when it names one. Absent: the inputs that name none."
        , Param "provider" "string" Required "The process_id of the process that will supply the product, in this database or one it depends on."
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) of every process it edits."
        , pSource
        ]
    EditActivities ->
        [ pDatabase
        , Param "edits" "array" Required "One element per process: {process_id} plus the arguments of edit_exchanges (remove, set_amounts, add_inputs, add_biosphere, add_waste_outputs, set_name, set_location, set_description, set_documentation, set_classifications, set_dates, set_edition, set_quality_rating, set_parameters, set_formulas, set_prices, set_dry_masses, set_wet_masses, set_suppliers, set_comments, remove_parameters), each as edit_exchanges reads it, process_id included."
        , Param "note" "string" Optional "Why, in a sentence, for every process edited. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    DatabaseParameters -> [pDatabase]
    DatabaseHistory -> [pDatabase]
    EditDatabaseParameters ->
        [ pDatabase
        , Param "set_parameters" "array" Optional "Parameters of the database to add, or to replace under the same spelling. Each is {name} plus either value (with optional uncertainty) or formula, and optional unit and description."
        , Param "remove_parameters" "array" Optional "Names of the database's parameters to remove, after the ones set here. Refused while a formula still reads one."
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    EditFlows ->
        [ pDatabase
        , Param "set_cas" "array" Optional "One {flow, cas} per flow: its id (search_flows gives it, with the CAS it has) and its CAS number, as 7446-09-5."
        , Param "set_subcompartment" "array" Optional "One {flow, subcompartment} per flow: its id and the subcompartment to file it at, as in ground. The database must file a flow of the same name, medium and unit there (search_flows lists them): every exchange of the flow goes to that one."
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    GetRecipes -> [pDatabase]
    GetRecipeLines -> [pDatabase, pProcessId]
    TryRecipes ->
        [ pDatabase
        , Param "files" "object" Required "The files as write_recipes would take them: each name with its whole text, or with what it says; null for a file to remove, a file not named as it is."
        , pTakeOver
        , pKeep
        , Param "collection" "string" Required "The method collection to score with (list_methods names them)."
        , pVerbose "the scores by impact category, and only the lines that differ. The whole record has every line of each process before and after, and for each score what its chain adds without its sign, a database whose detail is not shown counting as one process."
        ]
    GetRecipeSheet ->
        [ pDatabase
        , Param "files" "object" Required "The files as write_recipes would take them; {} for the model as it is."
        , pTakeOver
        , pKeep
        , Param "recipe" "string" Optional "The variants of this recipe alone."
        ]
    ProposeRecipes ->
        [ pDatabase
        , Param "process_ids" "array" Required "The processes to make into variants, by process_id."
        , Param "other_database" "string" Optional "The database these processes are in, when it is not the one to write the variants in. They stay there as they are."
        ]
    WriteRecipes ->
        [ pDatabase
        , Param "files" "object" Required "The files to write, each name with its whole text: recipes (.toml) and tables (.csv). To change a little of a file, give in place of its text all that it is to say: {\"columns\": [...], \"rows\": [[...]]} for a table, cells as text, its keys and values as JSON for a recipe; what says the same keeps its writing and its comments. null removes the file of that name, a file not named stays as it is, and {} makes the processes nothing blocks any more."
        , pTakeOver
        , pKeep
        , Param "note" "string" Optional "Why, in a sentence. Kept in the history (get_database_history) and the export's changes report."
        , pSource
        ]
    ListScenarios -> [pDatabase]
    SaveScenario ->
        [ pDatabase
        , Param "name" "string" Required "Name of the scenario"
        , Param "parameters" "array" Required "Values it sets, each {name, value} and process for a process's own parameter"
        ]
    DropScenario ->
        [ pDatabase
        , Param "name" "string" Required "Name of the scenario"
        ]
    LoadMethodCollection ->
        [ Param "collection" "string" Required "Method collection to load"
        ]
    CopyMethodCollection ->
        [ Param "collection" "string" Required "Method collection to copy"
        , Param "new_name" "string" Required "Name of the copy; it is known by its slug"
        ]
    CreateMethodCollection ->
        [ Param "new_name" "string" Required "Name of the new method collection; it is known by its slug"
        ]
    EditMethodFactors ->
        [ Param "collection" "string" Required "Loaded method collection of one's own: a copy, an upload or one created empty"
        , Param "op" "string" Required "set, remove, add, scale or set-all"
        , Param "method_id" "string" Optional "The impact category's UUID (from list_methods with verbose), for set, remove and add"
        , Param "flow_id" "string" Optional "The factor's flow, for set and remove"
        , Param "location" "string" Optional "The factor's location, for set and remove; absent for a factor written for no location"
        , Param "value" "number" Optional "The factor's present value, for set and remove, when several factors answer at that place"
        , Param "new_value" "number" Optional "The value to write, for set and set-all"
        , Param "scale" "number" Optional "The factor to multiply by, for scale"
        , Param "match" "object" Optional "The selector, for scale and set-all: {category, flowName, flowNamePrefix, cas, subcompartmentContains}, at least one of them"
        , Param "factor" "object" Optional "The factor to add: {flowId, name, direction (Input or Output), value, unit, compartment {medium, subcompartment, qualifier} (sub-compartment and qualifier optional), cas, location}"
        ]
    EditMethodCategories ->
        [ Param "collection" "string" Required "Loaded method collection of one's own: a copy, an upload or one created empty"
        , Param "op" "string" Required "add, import, rename, set-unit or remove"
        , Param "method_id" "string" Optional "The impact category's UUID (from list_methods with verbose), for rename, set-unit and remove"
        , Param "name" "string" Optional "The impact category's name, for add and rename"
        , Param "unit" "string" Optional "The impact category's unit, for add and set-unit"
        , Param "impact_category" "string" Optional "The group label the impact category carries; its own name when absent"
        , Param "methodology" "string" Optional "The methodology of a new impact category"
        , Param "csv" "string" Optional "For import: one impact category as a method CSV, ';' between cells: name row, unit row, label row (its value cell blank), one row per factor:\n;;;;;Climate change\n;;;;;kg CO2 eq\nsubstance;compartment;cas;unit;location;\nMethane;air;74-82-8;kg;;28\nMethane;air;74-82-8;kg;CH;29\nunit is required, a flow unit spelt as the engine's unit table spells it (kg, g, m3, MJ, kWh), refused otherwise; cas and location are optional. location is the code the database's processes carry (CH, FR), checked against no list; a row without one applies everywhere a located row does not. Compartment as top/sub (air/urban air close to ground), a qualifier after a comma (water/groundwater, long-term), never a third '/'; a medium alone (air, water) reaches every sub-compartment of it. A misspelt sub-compartment is not refused: get_flow_mapping shows what it reaches."
        ]
    EditMethodScoringSets ->
        [ Param "collection" "string" Required "Loaded method collection of one's own: a copy, an upload or one created empty"
        , Param "op" "string" Required "create, remove, rename, set-unit, set-multiplier, add-row, change-row, remove-row, set-formula, set-score or remove-score"
        , Param "set" "string" Required "The scoring set (from list_scoring_sets); for create, the new set's name"
        , Param "name" "string" Optional "The set's new name, for rename"
        , Param "unit" "string" Optional "The set's unit, for create and set-unit"
        , Param "multiplier" "number" Optional "The display multiplier, for set-multiplier; absent to drop it"
        , Param "variable" "string" Optional "The row or computed variable (from list_scoring_sets), for change-row, remove-row and set-formula"
        , Param "formula" "string" Optional "The formula, for set-formula and set-score"
        , Param "score" "string" Optional "The score's name, for set-score and remove-score"
        , Param "row" "object" Optional "The row, for add-row and change-row: {label, terms: [{methodId, coefficient}], normalization, weight, unit}"
        , Param "rows" "array" Optional "The rows of a new set, for create"
        ]
    UndoMethodEdit ->
        [ Param "collection" "string" Required "Loaded method collection of one's own"
        , Param "line" "integer" Optional "The journal line to undo (from get_method_history); the latest change in effect when absent"
        ]
    GetMethodHistory ->
        [ Param "collection" "string" Required "Method collection name"
        ]
    SearchMethodFlows ->
        [ Param "collection" "string" Required "Loaded method collection"
        , Param "q" "string" Optional "Words the flow name holds; every flow when absent"
        , pLimit "Max flows to return, the closest to 'q' kept (default: 50)"
        ]
