{-# LANGUAGE OverloadedStrings #-}

{- | Does the resource registry describe the routes that actually exist?

"API.Resources" calls itself the single source of truth for every operation's
name, path and parameters, and "API.OpenApi" stamps those onto the published
spec by matching on names. When a name does not match, the enrichment leaves
the parameter alone and says nothing, so a description can be written, shipped
and read by nobody with every test green.

This is the test that says otherwise. It has no server and no database: the
spec is a pure value.
-}
module ResourcesDriftSpec (spec) where

import Control.Lens ((^.))
import Data.Foldable (toList)
import Data.List ((\\))
import Data.Maybe (mapMaybe)
import Data.OpenApi (OpenApi, Operation, PathItem, Referenced (..))
import qualified Data.OpenApi.Lens as OA
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Types.Method (StdMethod (..))
import Test.Hspec

import qualified API.Resources as R
import API.Routes (volcaOpenApi)

{- | Every operation the published spec carries, by its operationId, paired
with every parameter name it accepts.

servant-openapi3 hangs both query parameters and path captures on the
operation – its @addParam@ writes @allOperations . parameters@ – and never
fills a path item's own parameter list, so reading the operation reads all of
them.
-}
operationsById :: OpenApi -> [(Text, [Text])]
operationsById api =
    [ (opId, [p ^. OA.name | Inline p <- op ^. OA.parameters])
    | item <- toList (api ^. OA.paths)
    , op <- operationsOf item
    , Just opId <- [op ^. OA.operationId]
    ]

operationsOf :: PathItem -> [Operation]
operationsOf item =
    mapMaybe
        (item ^.)
        [OA.get, OA.put, OA.post, OA.delete, OA.patch, OA.head_, OA.options]

-- | A registry parameter whose name no parameter of its own route carries.
type Divergence = (Text, Text)

{- | Every registry parameter whose name its own route does not carry.

Nearly all of them: 'API.OpenApi.enrichParameters'
matches on the name, so each of these is a description that reaches the
published spec for nobody. The causes, none of them a typo:

  * __Path captures are named by Servant.__ The registry says @database@ and
    @process_id@; the route says @dbName@ and @processId@. Every capture on
    every route diverges.
  * __Body fields are not parameters at all.__ @substitutions@, @remove@,
    @set_amounts@ and the rest travel in a @ReqBody@, which has no
    @parameters@ entry to enrich. The registry has no way to say so – a
    'R.Param' records a name and a JSON-Schema type, not where the value rides.
  * __Query parameters disagree on spelling.__ @exclude_long_term@ against
    @exclude-long-term@, @query@ against @q@, @max_depth@ against @max-depth@.
  * __Some parameters exist over MCP alone.__ @verbose@, or the category
    @score_activity@ details, shape an answer for an assistant; the route
    serves the whole record.

Pinned rather than fixed: captures and body fields want the registry to record
what kind of parameter each is, and the spellings change the query parameters
clients send. Both are their own decisions. A parameter of MCP alone is meant,
and is added here with it. Pinned so that the next name that drifts is one this
test names rather than one nobody counts.
-}
knownDivergences :: [Divergence]
knownDivergences =
    [ ("get_recipes", "database")
    , ("get_recipe_lines", "database")
    , ("get_recipe_sheet", "database")
    , ("get_recipe_sheet", "files")
    , ("get_recipe_sheet", "keep")
    , ("get_recipe_sheet", "recipe")
    , ("get_recipe_sheet", "take_over")
    , ("propose_recipes", "database")
    , ("propose_recipes", "other_database")
    , ("propose_recipes", "process_ids")
    , ("try_recipes", "collection")
    , ("try_recipes", "database")
    , ("try_recipes", "files")
    , ("try_recipes", "keep")
    , ("try_recipes", "take_over")
    , ("try_recipes", "verbose")
    , ("write_recipes", "database")
    , ("write_recipes", "files")
    , ("write_recipes", "keep")
    , ("write_recipes", "note")
    , ("write_recipes", "source")
    , ("write_recipes", "take_over")
    , ("aggregate", "database")
    , ("aggregate", "process_id")
    , ("check_formula", "database")
    , ("check_formula", "exchange")
    , ("check_formula", "formula")
    , ("check_formula", "process_id")
    , ("compare_activities", "database")
    , ("compare_activities", "process_id")
    , ("compare_databases", "database")
    , ("compare_variants", "database")
    , ("compare_variants", "process_ids")
    , ("compare_variants", "unit")
    , ("compare_variants", "verbose")
    , ("compute_sensitivity", "database")
    , ("compute_sensitivity", "method_id")
    , ("compute_sensitivity", "perturbations")
    , ("compute_sensitivity", "process_id")
    , ("copy_method_collection", "new_name")
    , ("count_search_matches", "database")
    , ("count_search_matches", "query")
    , ("create_activities", "activities")
    , ("create_activities", "database")
    , ("create_activities", "note")
    , ("create_activities", "source")
    , ("create_database", "depends")
    , ("create_database", "new_name")
    , ("create_method_collection", "new_name")
    , ("derive_database", "database")
    , ("derive_database", "new_name")
    , ("derive_database", "parent")
    , ("derive_database", "system_model")
    , ("drop_scenario", "database")
    , ("edit_activities", "database")
    , ("edit_activities", "edits")
    , ("edit_activities", "note")
    , ("edit_activities", "source")
    , ("edit_database_parameters", "database")
    , ("edit_database_parameters", "note")
    , ("edit_database_parameters", "remove_parameters")
    , ("edit_database_parameters", "set_parameters")
    , ("edit_database_parameters", "source")
    , ("edit_exchanges", "add_biosphere")
    , ("edit_exchanges", "add_inputs")
    , ("edit_exchanges", "add_waste_outputs")
    , ("edit_exchanges", "database")
    , ("edit_exchanges", "note")
    , ("edit_exchanges", "process_id")
    , ("edit_exchanges", "remove")
    , ("edit_exchanges", "remove_parameters")
    , ("edit_exchanges", "set_amounts")
    , ("edit_exchanges", "set_description")
    , ("edit_exchanges", "set_formulas")
    , ("edit_exchanges", "set_location")
    , ("edit_exchanges", "set_name")
    , ("edit_exchanges", "set_parameters")
    , ("edit_exchanges", "set_prices")
    , ("edit_exchanges", "set_products")
    , ("edit_exchanges", "set_dry_masses")
    , ("edit_exchanges", "set_wet_masses")
    , ("edit_exchanges", "set_documentation")
    , ("edit_exchanges", "set_classifications")
    , ("edit_exchanges", "set_dates")
    , ("edit_exchanges", "set_edition")
    , ("edit_exchanges", "set_quality_rating")
    , ("edit_exchanges", "source")
    , ("edit_exchanges", "set_suppliers")
    , ("edit_exchanges", "set_comments")
    , ("edit_method_categories", "csv")
    , ("edit_method_categories", "impact_category")
    , ("edit_method_categories", "method_id")
    , ("edit_method_categories", "methodology")
    , ("edit_method_categories", "name")
    , ("edit_method_categories", "op")
    , ("edit_method_categories", "unit")
    , ("edit_method_factors", "factor")
    , ("edit_method_factors", "flow_id")
    , ("edit_method_factors", "location")
    , ("edit_method_factors", "match")
    , ("edit_method_factors", "method_id")
    , ("edit_method_factors", "new_value")
    , ("edit_method_factors", "op")
    , ("edit_method_factors", "scale")
    , ("edit_method_factors", "value")
    , ("edit_scoring_sets", "formula")
    , ("edit_scoring_sets", "multiplier")
    , ("edit_scoring_sets", "name")
    , ("edit_scoring_sets", "op")
    , ("edit_scoring_sets", "row")
    , ("edit_scoring_sets", "rows")
    , ("edit_scoring_sets", "score")
    , ("edit_scoring_sets", "set")
    , ("edit_scoring_sets", "unit")
    , ("edit_scoring_sets", "variable")
    , ("explain_cf", "database")
    , ("explain_cf", "flow_id")
    , ("explain_cf", "method_id")
    , ("explain_score_difference", "database")
    , ("explain_score_difference", "exclude_long_term")
    , ("explain_score_difference", "open")
    , ("explain_score_difference", "process_id")
    , ("get_activity", "verbose")
    , ("get_activity", "database")
    , ("get_activity", "exchange_type")
    , ("get_activity", "flow")
    , ("get_activity", "is_input")
    , ("get_activity", "process_id")
    , ("get_characterization", "database")
    , ("get_characterization", "method_id")
    , ("get_characterization_coverage", "database")
    , ("get_computed_quality_report", "database")
    , ("get_consumers", "classification_match")
    , ("get_consumers", "classification_value")
    , ("get_consumers", "database")
    , ("get_consumers", "include_edges")
    , ("get_consumers", "max_depth")
    , ("get_consumers", "process_id")
    , ("get_contributing_activities", "database")
    , ("get_contributing_activities", "exclude_long_term")
    , ("get_contributing_activities", "method_id")
    , ("get_contributing_activities", "process_id")
    , ("get_contributing_flows", "database")
    , ("get_contributing_flows", "exclude_long_term")
    , ("get_contributing_flows", "include_diagnostics")
    , ("get_contributing_flows", "method_id")
    , ("get_contributing_flows", "process_id")
    , ("get_flow_factors", "database")
    , ("get_flow_factors", "flow_id")
    , ("get_flow_mapping", "database")
    , ("get_flow_mapping", "max_unmatched")
    , ("get_flow_mapping", "method_id")
    , ("get_flow_mapping", "process_id")
    , ("get_flow_mapping", "verbose")
    , ("get_group_contributions", "attribution")
    , ("get_group_contributions", "database")
    , ("get_group_contributions", "exclude_long_term")
    , ("get_group_contributions", "groups")
    , ("get_group_contributions", "process_id")
    , ("get_group_candidates", "attribution")
    , ("get_group_candidates", "candidate")
    , ("get_group_candidates", "candidate_flow")
    , ("get_group_candidates", "database")
    , ("get_group_candidates", "exclude_long_term")
    , ("get_group_candidates", "groups")
    , ("get_group_candidates", "method_id")
    , ("get_group_candidates", "process_id")
    , ("get_group_flows", "attribution")
    , ("get_group_flows", "database")
    , ("get_group_flows", "exclude_long_term")
    , ("get_group_flows", "group")
    , ("get_group_flows", "groups")
    , ("get_group_flows", "limit")
    , ("get_group_flows", "method_id")
    , ("get_group_flows", "process_id")
    , ("get_group_substances", "attribution")
    , ("get_group_substances", "database")
    , ("get_group_substances", "exclude_long_term")
    , ("get_group_substances", "groups")
    , ("get_group_substances", "method_id")
    , ("get_group_substances", "process_id")
    , ("get_group_members", "attribution")
    , ("get_group_members", "database")
    , ("get_group_members", "exclude_long_term")
    , ("get_group_members", "group")
    , ("get_group_members", "groups")
    , ("get_group_members", "limit")
    , ("get_group_members", "method_id")
    , ("get_group_members", "process_id")
    , ("get_database_history", "database")
    , ("get_database_parameters", "database")
    , ("get_gap_report", "database")
    , ("get_impacts", "database")
    , ("get_impacts", "exclude_long_term")
    , ("get_impacts", "include_diagnostics")
    , ("get_impacts", "method_id")
    , ("get_impacts", "parameters")
    , ("get_impacts", "process_id")
    , ("get_impacts", "substitutions")
    , ("get_impacts", "top_flows")
    , ("get_inventory", "database")
    , ("get_inventory", "parameters")
    , ("get_inventory", "process_id")
    , ("get_inventory", "substitutions")
    , ("get_path_to", "database")
    , ("get_path_to", "parameters")
    , ("get_path_to", "process_id")
    , ("get_path_to", "substitutions")
    , ("get_quality_report", "database")
    , ("get_reduced_model", "database")
    , ("get_reduced_model", "exclude_long_term")
    , ("get_reduced_model", "parameters")
    , ("get_reduced_model", "process_id")
    , ("get_score_contributing_activities", "database")
    , ("get_score_contributing_activities", "exclude_long_term")
    , ("get_score_contributing_activities", "process_id")
    , ("get_score_contributing_activities", "scoring_set")
    , ("get_score_contributing_flows", "database")
    , ("get_score_contributing_flows", "exclude_long_term")
    , ("get_score_contributing_flows", "process_id")
    , ("get_score_contributing_flows", "scoring_set")
    , ("get_supply_chain", "classification_match")
    , ("get_supply_chain", "classification_value")
    , ("get_supply_chain", "database")
    , ("get_supply_chain", "max_depth")
    , ("get_supply_chain", "min_quantity")
    , ("get_supply_chain", "parameters")
    , ("get_supply_chain", "process_id")
    , ("get_supply_chain", "substitutions")
    , ("list_classifications", "database")
    , ("list_classifications", "filter")
    , ("list_classifications", "system")
    , ("list_group_sets", "database")
    , ("list_scenarios", "database")
    , ("load_database", "database")
    , ("load_method_collection", "collection")
    , ("list_methods", "verbose")
    , ("list_methods", "collection")
    , ("run_monte_carlo", "database")
    , ("run_monte_carlo", "draws")
    , ("run_monte_carlo", "first_iteration")
    , ("run_monte_carlo", "iterations")
    , ("run_monte_carlo", "process_ids")
    , ("run_monte_carlo", "seed")
    , ("save_scenario", "database")
    , ("save_scenario", "parameters")
    , ("score_activities", "database")
    , ("score_activities", "exclude_long_term")
    , ("score_activities", "parameter_sets")
    , ("score_activities", "process_ids")
    , ("score_activities", "scoring_sets")
    , ("score_activities", "summary_only")
    , ("score_activity", "verbose")
    , ("score_activity", "database")
    , ("score_activity", "exchange_contributions")
    , ("score_activity", "exclude_long_term")
    , ("score_activity", "method_id")
    , ("score_activity", "parameters")
    , ("score_activity", "process_id")
    , ("score_activity", "scoring_sets")
    , ("score_activity", "substitutions")
    , ("edit_flows", "database")
    , ("edit_flows", "note")
    , ("edit_flows", "set_cas")
    , ("edit_flows", "set_subcompartment")
    , ("edit_flows", "source")
    , ("score_activity", "top_flows")
    , ("search_activities", "verbose")
    , ("search_activities", "classification_match")
    , ("search_activities", "classification_value")
    , ("search_activities", "classifications")
    , ("search_activities", "database")
    , ("search_activities", "exclude_location")
    , ("search_activities", "exclude_name")
    , ("search_flows", "database")
    , ("search_flows", "query")
    , ("supply_missing_product", "database")
    , ("supply_missing_product", "note")
    , ("supply_missing_product", "product")
    , ("supply_missing_product", "source")
    , ("supply_missing_product", "provider")
    , ("supply_missing_product", "supplier_activity")
    , ("unload_database", "database")
    ]

spec :: Spec
spec = describe "API.Resources against the published spec" $ do
    let spec' = volcaOpenApi
        byId = operationsById spec'
        withPath = [r | r <- R.allResources, Just _ <- [R.apiPath r]]

    it "publishes an operation for every resource that names a route" $
        let missing = [R.mcpName r | r <- withPath, R.mcpName r `notElem` map fst byId]
         in missing `shouldBe` []

    -- The registry's whole claim. A description stamped onto a name the route
    -- does not carry is a description nobody will ever read.
    -- Reported as two differences rather than one equality: a wall of ninety
    -- tuples does not say which one moved. The first list is a name that has
    -- started diverging, the second one that has stopped.
    it "describes only parameters the routes accept, beyond the pinned list" $ do
        let divergences =
                [ (R.mcpName r, R.paramName p)
                | r <- withPath
                , Just accepted <- [lookup (R.mcpName r) byId]
                , p <- R.params r
                , R.paramName p `notElem` accepted
                ]
        (divergences \\ knownDivergences) `shouldBe` []
        (knownDivergences \\ divergences) `shouldBe` []

    it "describes the score difference route and the parameters of its tool" $
        ( R.apiPathText R.ExplainScoreDifference
        , map R.paramName (R.requiredParams R.ExplainScoreDifference)
        , map R.paramName (R.optionalParams R.ExplainScoreDifference)
        )
            `shouldBe` ( Just (GET, "/api/v1/db/{dbName}/activity/{processId}/score-difference")
                       , ["database", "process_id", "other_process_id", "method"]
                       , ["other_database", "collection", "limit", "exclude_long_term", "open"]
                       )

    -- paramDesc is what the enrichment carries; an empty one reaches the
    -- published spec as a parameter with no explanation at all.
    it "gives every parameter of a published operation a description" $
        let blank =
                [ (R.mcpName r, R.paramName p)
                | r <- withPath
                , p <- R.params r
                , T.null (T.strip (R.paramDesc p))
                ]
         in blank `shouldBe` []
