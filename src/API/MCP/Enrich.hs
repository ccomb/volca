{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Pure JSON munging used by the @score_activity@ MCP tool and by
single-activity handlers that need a @web_url@ deep link, a slimmer
panel, a scoring-set filter, or a market-activity hint.

The columnar batch projection for @score_activities@ lives in
"API.MCP" -- it works on typed records, not raw 'Value's, so it does not
fit this module's "pure JSON munging" remit.

Every traversal goes through 'overObject' / 'overArray', the single
place that has to enumerate every constructor of Aeson's 'Value'.
Callers stay free of wildcard patterns on the sum.
-}
module API.MCP.Enrich (
    -- * URL helpers
    encodeSegment,
    activityPath,
    impactsPath,
    sensitivityPath,
    groupsPagePath,
    groupsQuery,
    characterizationPath,
    scoreActivityWebUrl,

    -- * web_url enrichment
    addWebUrl,
    addWebUrlMaybe,
    webUrlField,

    -- * payload slimming
    slimLCIAPanel,
    allScores,

    -- * scoring_sets filter
    filterScoringSets,

    -- * market-activity hint
    isMarketActivityName,
    attachMarketHintByName,

    -- * cut-off inputs
    cutoffNotice,
    cutoffFields,
    withCutoffNotice,

    -- * Value combinators (exported for tests)
    overObject,
    overArray,
    overItems,
) where

import Control.Monad (mfilter)
import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key (fromText)
import qualified Data.Aeson.Key as Key
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Network.URI (escapeURIString, isUnreserved)
import Numeric (showGFloat)
import Types (mediumText)

import API.Types (CutoffInput (..), GroupClassification (..), GroupFilterSpec (..), GroupFlowSpec (..), GroupSpec (..), GroupsRequest (..), LCIABatchResult (..), LCIAResult (..), WithheldCutoffs (..))
import Database.Cutoffs (Cutoffs (..))
import Database.Manager (CollectionName (..))

-- ---------------------------------------------------------------------------
-- Value combinators -- single point of exhaustive Aeson pattern matching
-- ---------------------------------------------------------------------------

{- | Apply 'f' to the contents of a JSON Object; pass any other 'Value'
shape through unchanged. One exhaustive match lives here so individual
callers do not sprinkle wildcards.
-}
overObject :: (KeyMap Value -> KeyMap Value) -> Value -> Value
overObject f = \case
    Object km -> Object (f km)
    Array a -> Array a
    String s -> String s
    Number n -> Number n
    Bool b -> Bool b
    Null -> Null

-- | Apply 'f' to each element of a JSON Array; pass any other shape through.
overArray :: (Value -> Value) -> Value -> Value
overArray f = overItems (V.map f)

-- | Apply 'f' to the elements of a JSON Array together; pass any other shape through.
overItems :: (V.Vector Value -> V.Vector Value) -> Value -> Value
overItems f = \case
    Array v -> Array (f v)
    Object km -> Object km
    String s -> String s
    Number n -> Number n
    Bool b -> Bool b
    Null -> Null

-- ---------------------------------------------------------------------------
-- URL helpers
-- ---------------------------------------------------------------------------

-- | Percent-encode a 'Text' value for use as a URL path segment.
encodeSegment :: Text -> Text
encodeSegment = T.pack . escapeURIString isUnreserved . T.unpack

{- | A page of the web UI about an activity, on a collection. Every segment
is percent-encoded, so a name holding @/@ or @?@ does not fracture the path.
-}
activityPagePath :: Text -> Text -> Text -> CollectionName -> Text
activityPagePath page dbName pidText coll =
    activityPath dbName pidText <> "/" <> page <> "/" <> encodeSegment (unCollectionName coll)

-- | The page of a process.
activityPath :: Text -> Text -> Text
activityPath dbName pidText = "/db/" <> encodeSegment dbName <> "/activity/" <> encodeSegment pidText

-- | The page saying why a flow, given by its name, scores with the factor it does.
characterizationPath :: CollectionName -> UUID -> Text -> Text -> Text
characterizationPath coll method dbName flow =
    "/methods/" <> encodeSegment (unCollectionName coll) <> "/method/" <> UUID.toText method <> "/characterization/" <> encodeSegment dbName <> "?flow=" <> encodeSegment flow

-- | The Impacts page; a fragment appended to it names the tab and the indicator.
impactsPath :: Text -> Text -> CollectionName -> Text
impactsPath = activityPagePath "impacts"

-- | The sensitivity page; a method id appended to it names the indicator it opens on.
sensitivityPath :: Text -> Text -> CollectionName -> Text
sensitivityPath = activityPagePath "sensitivity"

-- | The groups page; a method id appended to it names the category it opens on, then 'groupsQuery'.
groupsPagePath :: Text -> Text -> CollectionName -> Text
groupsPagePath = activityPagePath "groups"

{- | The query of the groups page with this split: the reading, then one
numbered rank per group, @g1=<name>@ then @g1-name@, @g1-product@,
@g1-location@, one @g1-classification@, @-value@, @-mode@ triple per
classification, in the order the group lists them, and the substance it keeps:
@g1-flow-name@, @g1-flow-match@ only for @contains@ (the page reads the
substance itself when it is left out), @g1-flow-medium@. An empty list is
@groups=none@, since the page opens a ready-made set when the address names
no group. A group keeping a substance is read in own emissions whatever the
request named, so the address says @reading=own@ then too.
-}
groupsQuery :: GroupsRequest -> Text
groupsQuery GroupsRequest{grqAttribution = attribution, grqGroups = specs} =
    "?" <> T.intercalate "&" [key <> "=" <> encodeSegment value | (key, value) <- reading <> ranks]
  where
    reading :: [(Text, Text)]
    reading = [("reading", "own") | attribution == Just "own" || any (isJust . gfsFlow . gspFilter) specs]
    ranks :: [(Text, Text)]
    ranks = case specs of
        [] -> [("groups", "none")]
        _ -> concat (zipWith rankPairs [1 :: Int ..] specs)
    rankPairs :: Int -> GroupSpec -> [(Text, Text)]
    rankPairs rank GroupSpec{gspName = name, gspFilter = f} =
        (key "", name)
            : field "-name" (gfsName f)
                <> field "-product" (gfsProduct f)
                <> field "-location" (gfsLocation f)
                <> concat
                    [ [(key "-classification", system), (key "-classification-value", value), (key "-classification-mode", mode)]
                    | GroupClassification{gclSystem = system, gclValue = value, gclMode = mode} <- fromMaybe [] (gfsClassifications f)
                    ]
                <> foldMap flowPairs (gfsFlow f)
      where
        key :: Text -> Text
        key suffix = "g" <> T.pack (show rank) <> suffix
        field :: Text -> Maybe Text -> [(Text, Text)]
        field suffix = foldMap (\value -> [(key suffix, value)])
        flowPairs :: GroupFlowSpec -> [(Text, Text)]
        flowPairs GroupFlowSpec{gflName = substance, gflMatch = match, gflMedium = medium} =
            field "-flow-name" substance
                <> field "-flow-match" (mfilter (== "contains") match)
                <> field "-flow-medium" (mediumText <$> medium)

{- | Activity-level impacts page URL (the LCIA batch view in the web UI).

The 'Maybe' on 'baseUrl' threads frontend availability through callers:
'Nothing' means the SPA is not bundled (backend-only image), and the
URL would point at a 404. We propagate the absence rather than emit a
dead link.
-}
scoreActivityWebUrl :: Maybe Text -> Text -> Text -> Text -> Maybe Text
scoreActivityWebUrl mBaseUrl dbName pidText coll = (<> impactsPath dbName pidText (CollectionName coll)) <$> mBaseUrl

-- ---------------------------------------------------------------------------
-- web_url enrichment
-- ---------------------------------------------------------------------------

webUrlKey, resultsKey, functionalUnitKey, hintKey :: Key.Key
webUrlKey = fromText "web_url"
resultsKey = fromText "results"
functionalUnitKey = fromText "functionalUnit"
hintKey = fromText "hint"

-- | Add a 'web_url' field to a JSON object at the top level.
addWebUrl :: Text -> Value -> Value
addWebUrl url = overObject (KM.insert webUrlKey (String url))

{- | Like 'addWebUrl', but a no-op when the URL is 'Nothing'. Lets callers
thread frontend availability through 'Maybe Text' without case-splitting
at every emission site.
-}
addWebUrlMaybe :: Maybe Text -> Value -> Value
addWebUrlMaybe = maybe id addWebUrl

{- | Inline-object companion to 'addWebUrlMaybe' for handlers that build
their response via @object (fields ++ extras)@.

Yields @["web_url" .= base <> path]@ when a base URL is configured and
@[]@ otherwise -- keeping the "drop the field when no frontend" invariant
in one place rather than fanning out a 'case' at every emission site.
-}
webUrlField :: Maybe Text -> Text -> [Pair]
webUrlField mBase path = foldMap (\b -> ["web_url" .= (b <> path)]) mBase

-- ---------------------------------------------------------------------------
-- payload slimming
-- ---------------------------------------------------------------------------

{- | Slim down a serialized 'LCIABatchResult' for MCP transport. Each
edit is purely about wire weight (no information lost):

  * Drop @functionalUnit@ from every entry. Every entry in @results@
    shares the one the panel carries beside @results@ (one panel = one
    activity = one functional unit), so repeating it 27 times is pure
    bloat.
  * Drop @web_url@ from every entry. The panel-level @web_url@ added
    by 'addWebUrl' already lands on the page that lists every method;
    a deep link per method would be redundant.
  * Drop @cutoffInputs@ and @withheldCutoffs@ from every entry: each
    repeats the panel's own, which stays at the top level.

Defensive on the shape: missing @results@, empty @results@, or entries
without a @functionalUnit@ are all passed through cleanly.
-}
slimLCIAPanel :: Value -> Value
slimLCIAPanel = overObject stripEntries
  where
    stripEntries = adjustKey resultsKey (overArray (overObject (KM.delete functionalUnitKey . KM.delete webUrlKey . KM.delete cutoffInputsKey . KM.delete withheldCutoffsKey . KM.delete basisKey)))

    -- Every method of a panel is read on one solution: its cut-offs and what it rests on stand once, beside the results.
    cutoffInputsKey, withheldCutoffsKey, basisKey :: Key.Key
    cutoffInputsKey = fromText "cutoffInputs"
    withheldCutoffsKey = fromText "withheldCutoffs"
    basisKey = fromText "basis"

{- | Every score of a panel with its name and unit, and nothing else: the
impact categories, then the scores of the scoring sets asked for (all of them
when none is named). Keys are written in alphabetical order, so under
@allScores@ it opens the answer: a client that reads only the beginning of a
long one still has every score.
-}
allScores :: [Text] -> LCIABatchResult -> Value
allScores wantedSets panel =
    object
        [ "impactCategories" .= [object ["name" .= lrMethodName r, "score" .= lrScore r, "unit" .= lrUnit r] | r <- lbrResults panel]
        , "scoringSets"
            .= [ object ["scoringSet" .= set, "name" .= name, "score" .= score, "unit" .= M.lookup set (lbrScoringUnits panel)]
               | (set, scores) <- M.toList (lbrScoringResults panel)
               , null wantedSets || set `elem` wantedSets
               , (name, score) <- M.toList scores
               ]
        ]

-- ---------------------------------------------------------------------------
-- scoring_sets filter
-- ---------------------------------------------------------------------------

{- | Restrict the scoring-related maps on a serialized 'LCIABatchResult'
to the scoring-set names in 'requested'.

'configured' is the authoritative list of scoring-set names defined on
the method collection (e.g. @map ssName . mcScoringSets@). Validation
runs against it -- not against the keys actually present in
@scoringResults@ -- so:

  * A configured scoring set whose evaluation produced no scores (and
    is therefore absent from @scoringResults@) is still accepted by
    the filter, instead of being incorrectly reported as unknown.
  * The "unknown name" error message lists the same set of legal
    values regardless of evaluation outcomes.

An empty 'requested' is a no-op; an unknown name is a hard error.
-}
filterScoringSets :: [Text] -> [Text] -> Value -> Either Text Value
filterScoringSets _ [] v = Right v
filterScoringSets configured requested v = do
    validateRequested configured requested
    Right (restrictScoringSets requested v)

{- | Check 'requested' against 'configured', failing with a message that
lists the missing names and the legal options.
-}
validateRequested :: [Text] -> [Text] -> Either Text ()
validateRequested configured requested =
    case [r | r <- requested, r `notElem` configured] of
        [] -> Right ()
        missing ->
            Left
                ( "Unknown scoring set(s): "
                    <> T.intercalate ", " missing
                    <> ". Configured on this method collection: "
                    <> T.intercalate ", " configured
                )

{- | Filter every map keyed by scoring set to keys in 'requested'. Validation
has already run in the caller.
-}
restrictScoringSets :: [Text] -> Value -> Value
restrictScoringSets requested =
    overObject (foldr ((.) . restrictAt . fromText) id ["scoringResults", "scoringUnits", "scoringIndicators", "scoringRows", "scoringShares", "scoringErrors"])
  where
    keep k _ = Key.toText k `elem` requested
    restrict = overObject (KM.filterWithKey keep)
    restrictAt k = adjustKey k restrict

{- | Update one key of a 'KeyMap' via a pure transformation; if the key
is absent, the map is returned unchanged. (Aeson's 'KeyMap' has no
@adjust@ of its own.)
-}
adjustKey :: Key.Key -> (Value -> Value) -> KeyMap Value -> KeyMap Value
adjustKey k f km =
    case KM.lookup k km of
        Just v -> KM.insert k (f v) km
        Nothing -> km

-- ---------------------------------------------------------------------------
-- market-activity hint
-- ---------------------------------------------------------------------------

{- | Case-insensitive test for the @"market for "@ naming convention used
across ecoinvent and SimaPro-imported databases. A market activity is an
aggregated supplier mix, not a source ICV -- a caller asking for raw
inventory probably wants the upstream producers instead.
-}
isMarketActivityName :: Text -> Bool
isMarketActivityName name = "market for " `T.isPrefixOf` T.toLower (T.stripStart name)

-- | The hint payload attached to responses for market activities.
marketHintObject :: Value
marketHintObject =
    object
        [ "kind" .= ("market_activity" :: Text)
        , "message"
            .= ( "This is a 'market for ...' process: an aggregated supplier mix, \
                 \not a source ICV. Call get_activity to see its consumed \
                 \products and their actual suppliers." ::
                    Text
               )
        ]

{- | When 'name' looks like a market activity, attach a @hint@ field at
the top level of the JSON object. Non-objects and non-markets pass
through unchanged.
-}
attachMarketHintByName :: Text -> Value -> Value
attachMarketHintByName name
    | isMarketActivityName name = overObject (KM.insert hintKey marketHintObject)
    | otherwise = id

-- ---------------------------------------------------------------------------
-- cut-off inputs
-- ---------------------------------------------------------------------------

{- | The sentence an answer that counted unsupplied inputs as zero opens with,
so a reader cannot take its numbers for a complete chain: the five largest
named, the rest counted, and each database whose licence keeps the detail to
itself counted on its own. It points at the reasons rather than at one remedy,
since an input naming an absent activity is not fixed by loading a database,
and only when some input is listed: a withheld database's gap report is
refused too. 'Nothing' when the answer met none.
-}
cutoffNotice :: Cutoffs -> Maybe Text
cutoffNotice Cutoffs{cutoffShown = shown, cutoffWithheld = withheld}
    | total == 0 = Nothing
    | otherwise =
        Just $
            "This result counts "
                <> T.pack (show total)
                <> (if total == 1 then " input" else " inputs")
                <> " no loaded database supplies as zero: "
                <> T.intercalate ", " (andAfterFirst (map named (take 5 shown) ++ more ++ map inside withheld))
                <> (if null shown then "." else "; each listed input says why no database supplies it, and the gap report has them all.")
  where
    total :: Int
    total = length shown + sum (map wcCount withheld)

    named :: CutoffInput -> Text
    named c = ciProduct c <> " (" <> T.pack (showGFloat (Just 3) (ciAmount c) "") <> " " <> ciUnit c <> ")"

    more :: [Text]
    more = [T.pack (show (length shown - 5)) <> " more" | length shown > 5]

    inside :: WithheldCutoffs -> Text
    inside w = T.pack (show (wcCount w)) <> " inside " <> wcDatabase w <> ", whose licence keeps the detail to itself"

    -- One "and", before the last count, and only when something comes before it.
    andAfterFirst :: [Text] -> [Text]
    andAfterFirst phrases = case splitAt (min 5 (length shown)) phrases of
        (names, counts) -> case reverse counts of
            [] -> names
            lastCount : earlier
                | null names && null earlier -> [lastCount]
                | otherwise -> names ++ reverse earlier ++ ["and " <> lastCount]

{- | The fields an MCP answer carries when it met cut-off inputs: the notice
and the lists it summarises. None when it met none.
-}
cutoffFields :: Cutoffs -> [Pair]
cutoffFields cutoffs = case cutoffNotice cutoffs of
    Nothing -> []
    Just notice ->
        ["cutoff_notice" .= notice, "cutoff_inputs" .= cutoffShown cutoffs]
            ++ ["withheld_cutoffs" .= cutoffWithheld cutoffs | not (null (cutoffWithheld cutoffs))]

{- | Put the notice on an answer that already carries the lists, as a REST
result serialised whole does under @cutoffInputs@ and @withheldCutoffs@.
-}
withCutoffNotice :: Cutoffs -> Value -> Value
withCutoffNotice cutoffs = maybe id (overObject . KM.insert (fromText "cutoff_notice") . String) (cutoffNotice cutoffs)
