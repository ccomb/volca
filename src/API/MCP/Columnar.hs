{-# LANGUAGE OverloadedStrings #-}

{- | Columnar JSON projection used by the @score_activities@ MCP tool.

The shape hoists batch-constant metadata (scoring set name, unit,
functional unit when the whole batch shares one) to the top level and
packs each activity as a flat array of scalars indexed by 'columns'.
Trades a few bytes of header for the N×M repetition of JSON keys the
previous row-shaped payload paid for -- typically ~6× smaller for a
batch of 24+ activities.

Lives in its own module rather than "API.MCP.Enrich" because it works
on typed records ('BatchImpactsResponse', 'ScoringSet') rather than raw
'Value's, and so it is also straightforward to unit-test independently
of the live MCP server.
-}
module API.MCP.Columnar (
    -- * Scoring set selection
    resolveSingleScoringSet,

    -- * Columnar projection
    toColumnarBatch,

    -- * Internals exported for tests
    dominantIndicatorCell,
) where

import API.MCP.Enrich (scoreActivityWebUrl)
import API.Types (
    BatchImpactsEntry (..),
    BatchImpactsResponse (..),
    FunctionalUnit,
    LCIABatchResult (..),
    RefusedEntry (..),
    ScoringIndicator (..),
    UnsolvableEntry (..),
    WithheldCutoffs (..),
 )
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.Text (encodeToLazyText)
import Data.Indexing (groupInOrder)
import qualified Data.List as L
import qualified Data.Map as M
import Data.Maybe (isJust, maybeToList)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import Method.Scoring (readingNotice)
import Method.Types (ScoringSet (..))

-- ---------------------------------------------------------------------------
-- Scoring set selection
-- ---------------------------------------------------------------------------

{- | Pick the single 'ScoringSet' the columnar 'score_activities' response
will project against. The columnar shape covers one set per call (one
unit, one list of indicator columns), so:

  * Caller passes one name in 'scoring_sets' → that one (validated).
  * Caller passes none, exactly one set is configured → that one.
  * Caller passes none, several sets are configured → error writing each
    argument that would work. We don't pick arbitrarily to avoid silent ambiguity.
  * Caller passes several names → error: only one is supported.
  * No sets configured at all → error.
-}
resolveSingleScoringSet :: [Text] -> [ScoringSet] -> Either Text ScoringSet
resolveSingleScoringSet wantedNames configured = case wantedNames of
    [] -> case configured of
        [] -> Left "No scoring sets configured on this method collection."
        [s] -> Right s
        _ -> Left ("This method collection has several scoring sets, and score_activities scores one per call. " <> calls)
    [w] -> case L.find (\s -> ssName s == w) configured of
        Just s -> Right s
        Nothing ->
            Left $
                "There is no scoring set named "
                    <> w
                    <> " on this method collection. A scoring set weighs the method collection's impact categories into a single score: it is neither an impact category nor a method collection. "
                    <> calls
    ws ->
        Left $
            "score_activities accepts at most one scoring set in 'scoring_sets'; got ["
                <> T.intercalate ", " ws
                <> "]. The columnar response shape covers a single scoring set per call."
  where
    -- Each argument that would work, written as the call takes it: a model
    -- told only the names guessed an impact category or a method collection instead.
    calls :: Text
    calls = case map argument configured of
        [] -> "This method collection has none."
        [one] -> "Name it: " <> one <> "."
        many -> "Name one: " <> T.intercalate " or " many <> "."
    argument :: ScoringSet -> Text
    argument s = "\"scoring_sets\":" <> TL.toStrict (encodeToLazyText [ssName s])

-- ---------------------------------------------------------------------------
-- Columnar projection
-- ---------------------------------------------------------------------------

{- | Project a 'BatchImpactsResponse' against one chosen 'ScoringSet' into
the columnar JSON shape:

@
{ "scoring_set":     "PEF"
, "scoring_unit":    "µPts PEF"
, "functional_unit": {"amount": 1, "unit": "m3", "product": "..."}   -- only when all rows agree
, "column_labels": {"acd": {"label": "Acidification", "unit": "µPts PEF"}, ...}
, "columns": ["activity_name", "process_id", "web_url", "total", "acd", ...]
, "rows":    [[...], [...], ...]
, "not_found": [...]
, "invalid":   [...]
}
@

Functional unit handling avoids the silent-misrepresentation trap of an
unconditional hoist: rows of a batch may carry different reference
products (e.g. 1 kg of milk vs 1 kg of steak), so the FU is only lifted
to the top level when every row in the batch agrees on it. When the
batch is heterogeneous, the top-level field is dropped and a
@functional_unit@ column is appended to each row instead. The columns
header reflects which shape was emitted.

A row's @total@ cell is the @total@ score from @ssScores@ when present;
otherwise null. An indicator cell is the @siValue@ of the matching entry
in @lbrScoringIndicators[setName]@; missing keys land as null.

With @summaryOnly = True@, the per-indicator columns collapse to a
single @dominant_indicator@ column carrying an object
@{key, share_pct}@ -- the variable with the largest absolute share of
the total. Useful for ranking large batches before drilling into one
PID with @score_activity@.

When the base URL is 'Nothing' (backend-only deployment, no Elm SPA
bundled), the @web_url@ column is dropped from both the header and
every row -- emitting a column of dead links would be a silent lie.
-}
toColumnarBatch :: Bool -> Maybe Text -> Text -> Text -> ScoringSet -> BatchImpactsResponse -> Value
toColumnarBatch summaryOnly mBaseUrl dbName coll ss bir =
    object $
        [ "scoring_set" .= ssName ss
        , "scoring_unit" .= scoringUnit
        , "columns" .= columns
        , "rows" .= map entryRow (birResults bir)
        , "not_found" .= birNotFound bir
        , "invalid" .= birInvalid bir
        , "unscorable" .= birUnscorable bir
        , "unsolvable" .= unsolvable
        , "refused" .= refused
        , "basis" .= birBasis bir
        ]
            ++ ["reading_notice" .= notice | Just notice <- [readingNotice [ss]]]
            ++ ["refused_notice" .= refusedNotice | not (null refused)]
            ++ ["column_labels" .= columnLabels | not summaryOnly]
            ++ topLevelFU
            ++ cutoffPairs
  where
    setName = ssName ss
    -- One line per reason and set, naming every process it holds back: a loop
    -- holds back all that reach it, under the one sentence.
    unsolvable :: [Value]
    unsolvable =
        [ object ["reason" .= reason, "parameter_set" .= set, "process_ids" .= pids]
        | ((reason, set), pids) <- M.toList (groupInOrder [((ueReason u, ueParameterSet u), ueProcessId u) | u <- birUnsolvable bir])
        ]
    -- The sentence once for the batch, each process with the count its own refusal names.
    refused :: [Value]
    refused =
        [ object ["process_id" .= reProcessId r, "parameter_set" .= reParameterSet r, "count" .= reCount r]
        | r <- birRefused bir
        ]
    refusedNotice :: Text
    refusedNotice = "Each refused process has a chain a score would count short: it reaches inputs that only a database not loaded would supply (count says how many; loading the database that supplies them lifts the refusal), or it runs a process the allocation gate refused, such as a block of several products kept whole (count is 1; a database read under an allocation key that divides it lifts the refusal). score_activity on one names them."
    cutoffCount :: LCIABatchResult -> Int
    cutoffCount lbr = length (lbrCutoffInputs lbr) + sum (map wcCount (lbrWithheldCutoffs lbr))
    -- The lists stand once per row that met any, keyed by its process id, beside the count in its row.
    cutoffRows :: [BatchImpactsEntry]
    cutoffRows = [e | e <- birResults bir, cutoffCount (bieImpacts e) > 0]
    cutoffPairs
        | null cutoffRows = []
        | otherwise =
            [ "cutoff_notice"
                .= ( T.pack (show (length cutoffRows))
                        <> (if length cutoffRows == 1 then " process counts" else " processes count")
                        <> " inputs no loaded database supplies as zero (the cutoffs column, listed in cutoff_inputs_by_process_id); each listed input says why no database supplies it, and the gap report has them all where the licence allows it."
                   )
            , "cutoff_inputs_by_process_id" .= M.fromList [(bieProcessId e, lbrCutoffInputs (bieImpacts e)) | e <- cutoffRows, not (null (lbrCutoffInputs (bieImpacts e)))]
            ]
                ++ [ "withheld_cutoffs_by_process_id" .= M.fromList withheldRows
                   | let withheldRows = [(bieProcessId e, lbrWithheldCutoffs (bieImpacts e)) | e <- cutoffRows, not (null (lbrWithheldCutoffs (bieImpacts e)))]
                   , not (null withheldRows)
                   ]
    rowFUOf :: BatchImpactsEntry -> FunctionalUnit
    rowFUOf = lbrFunctionalUnit . bieImpacts
    uniqueFUs = L.nub (map rowFUOf (birResults bir))
    -- When every resolved row shares a single FU, hoist it to top level
    -- and drop the per-row column. Otherwise emit the FU per row to keep
    -- the relabelling honest.
    isHeterogeneous = length uniqueFUs > 1
    topLevelFU = case uniqueFUs of
        [fu] -> ["functional_unit" .= fu]
        _ -> []
    indicatorKeys :: [Text]
    indicatorKeys = M.keys (M.union (ssVariables ss) (ssComputed ss))
    -- A key such as "cch" names nothing, and its values are the set's weighted ones, not the category's own unit.
    columnLabels :: M.Map Text Value
    columnLabels = M.fromList [(k, object ["label" .= label, "unit" .= scoringUnit]) | (k, label) <- M.toList labels, k `elem` indicatorKeys]
    labels :: M.Map Text Text
    labels = M.unions (map (M.map siCategory . M.findWithDefault M.empty setName . lbrScoringIndicators . bieImpacts) (birResults bir))
    webUrlCol = ["web_url" | isJust mBaseUrl]
    -- Only a batch scored at parameter sets has rows that differ by their set alone.
    atSets = any (isJust . bieParameterSet) (birResults bir)
    setCol = ["parameter_set" | atSets]
    fixedColumns :: [Text]
    fixedColumns
        | isHeterogeneous = ["activity_name", "process_id"] ++ setCol ++ webUrlCol ++ ["functional_unit", "total", "cutoffs"]
        | otherwise = ["activity_name", "process_id"] ++ setCol ++ webUrlCol ++ ["total", "cutoffs"]
    columns :: [Text]
    columns
        | summaryOnly = fixedColumns ++ ["dominant_indicator"]
        | otherwise = fixedColumns ++ indicatorKeys
    scoringUnit = case birResults bir of
        e : _ -> M.findWithDefault (ssUnit ss) setName (lbrScoringUnits (bieImpacts e))
        [] -> ssUnit ss
    entryRow :: BatchImpactsEntry -> Value
    entryRow e = toJSON cells
      where
        urlCells = toJSON <$> maybeToList (scoreActivityWebUrl mBaseUrl dbName (bieProcessId e) coll)
        lbr = bieImpacts e
        scoreMap = M.findWithDefault M.empty setName (lbrScoringResults lbr)
        indMap = M.findWithDefault M.empty setName (lbrScoringIndicators lbr)
        totalRaw = M.lookup "total" scoreMap
        total = maybe Null toJSON totalRaw
        fuCells
            | isHeterogeneous = [toJSON (rowFUOf e)]
            | otherwise = []
        tailCells
            | summaryOnly = [dominantIndicatorCell totalRaw indMap]
            | otherwise = map indVal indicatorKeys
        indVal k = maybe Null (toJSON . siValue) (M.lookup k indMap)
        cells =
            [ toJSON (bieActivityName e)
            , toJSON (bieProcessId e)
            ]
                ++ [toJSON (bieParameterSet e) | atSets]
                ++ urlCells
                ++ fuCells
                ++ [total, toJSON (cutoffCount lbr)]
                ++ tailCells

{- | Format the dominant indicator of a row as a @{key, label, share_pct}@
object -- @label@ is the indicator's display name ('siCategory'), so clients
never have to show the raw variable key. Returns 'Null' when the row has no
total, the total is zero (share is undefined), or the indicator map is empty.
-}
dominantIndicatorCell :: Maybe Double -> M.Map Text ScoringIndicator -> Value
dominantIndicatorCell mTotal indMap
    | Just t <- mTotal
    , t /= 0
    , not (M.null indMap) =
        let (k, ind) =
                L.maximumBy
                    (comparing (abs . siValue . snd))
                    (M.toList indMap)
            share = abs (siValue ind) / abs t * 100
         in object ["key" .= k, "label" .= siCategory ind, "share_pct" .= share]
    | otherwise = Null
