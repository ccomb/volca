{- | Pure-IO wrappers around the LCIA batch entry points exposed by
"API.Routes". They let non-Servant callers (notably the MCP tool
layer) invoke the batch and multi-activity solves without going through
the Servant Handler stack, and surface a typed 'BatchError' sum instead
of an opaque 'ServerError'.

The wrappers delegate to 'activityLCIABatchH' and 'batchImpactsH' via
'Servant.runHandler', then translate the resulting 'ServerError' back
to a domain-shaped 'BatchError'. The "Collection not loaded" /
"Database not loaded" body prefixes are imported from "API.Routes"
('collectionNotLoadedPrefix', 'databaseNotLoadedPrefix') so the two
ends share a single source of truth – drift one and the build breaks
here.
-}
module API.BatchImpacts (
    BatchError (..),
    runActivityLCIABatch,
    runBatchImpacts,
    runComputedQuality,
    runReducedModel,
    runMonteCarlo,
    runScoreDifference,
    runRecipeTrial,
    translateError,
    LoadedNames (..),
) where

import API.Routes (PanelAsk, activityLCIABatchH, batchImpactsH, collectionNotLoadedPrefix, computedQualityReportH, databaseNotLoadedPrefix, monteCarloH, postReducedModel, tryRecipesH)
import API.Types (BatchImpactsRequest (..), BatchImpactsResponse, ComputedQualityReportAPI, LCIABatchResult, ParameterName, ParameterValue, RecipesTrialAPI, RecipesTryRequest, ReducedModel, ReducedModelRequest (..))
import API.Types.MonteCarlo (MonteCarloRequest, MonteCarloResponse)
import API.Types.ScoreDifference (ScoreDifference)
import App.Env (AppEnv (..), AppM, runApp)
import Config (HostingConfig)
import Control.Concurrent.STM (readTVarIO)
import qualified Data.ByteString.Lazy as BSL
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.Manager (CollectionName (..), DatabaseManager (..))
import Method.Mapping (LongTermMode (..))
import Servant (ServerError (..))
import qualified Servant

{- | Typed error sum for the batch wrappers. Carries enough context for a
caller (CLI / MCP handler) to produce an actionable message without
re-parsing HTTP bodies.
-}
data BatchError
    = {- | Method collection not loaded. Carries the requested name and the
      list of currently-loaded collection names (for a helpful "did you
      mean" hint on the client side).
      -}
      CollectionNotLoaded Text [Text]
    | {- | Database not loaded into the running engine. Carries the
      requested name and the names of the loaded ones.
      -}
      DatabaseNotLoaded Text [Text]
    | {- | Process ID could not be resolved to an activity, or its
      format was rejected. Carries the verbatim engine message.
      -}
      ActivityResolutionFailed Text
    | {- | The request names something the engine holds but cannot compute
      (HTTP 422 in the Servant layer): a unit no conversion reaches, an
      activity with no column to score, a score that does not split into its
      indicators' parts. Carries the verbatim engine message.
      -}
      Unprocessable Text
    | {- | Catch-all for any other 'ServerError' surfaced by the Handler
      stack. Carries the HTTP status code and the verbatim body so
      nothing is silently swallowed.
      -}
      OtherBatchError Int Text
    deriving (Eq, Show)

{- | Score one activity against every method in a collection. Returns the
full 'LCIABatchResult' (per-method scores, per-scoring-set aggregates,
per-indicator breakdown, units). Substitutions, when supplied, take the
uncached cross-DB path.
-}
runActivityLCIABatch ::
    DatabaseManager ->
    -- | the instance's hosting limits, which a scoring request obeys
    Maybe HostingConfig ->
    -- | database name
    Text ->
    -- | process_id (activityUUID_productUUID)
    Text ->
    -- | method collection name
    Text ->
    -- | swaps, long-term emissions, lines and top flows asked
    PanelAsk ->
    IO (Either BatchError LCIABatchResult)
runActivityLCIABatch dbm hosting dbName pid coll ask =
    runBare dbm hosting (activityLCIABatchH dbName pid (CollectionName coll) ask)

{- | Score N activities against every method in a collection in one
solve of all their demands plus parallel characterization. Unresolved process
IDs land in 'birNotFound' / 'birInvalid' / 'birUnscorable' of the response,
not in 'BatchError'.
-}
runBatchImpacts ::
    DatabaseManager ->
    -- | the instance's hosting limits, which a scoring request obeys
    Maybe HostingConfig ->
    -- | database name
    Text ->
    -- | method collection name
    Text ->
    -- | per-(activity, method) top contributors (default 0 – see batchImpactsH)
    Maybe Int ->
    -- | whether to keep or drop delayed long-term emissions
    LongTermMode ->
    -- | process_ids to score
    [Text] ->
    -- | parameter sets to score each of them at; none for the database's own values
    [[ParameterValue]] ->
    IO (Either BatchError BatchImpactsResponse)
runBatchImpacts dbm hosting dbName coll topFlows ltMode pids sets =
    runBare dbm hosting (batchImpactsH dbName (CollectionName coll) Nothing topFlows ltMode BatchImpactsRequest{birProcessIds = pids, birParameterSets = sets})

{- | Computed-checks report over the whole catalogue of a loaded database.
Same wire shape as the REST endpoint ('computedQualityReportH'), so both
surfaces stay in lock-step.
-}
runComputedQuality ::
    DatabaseManager ->
    -- | the instance's hosting limits, which a scoring request obeys
    Maybe HostingConfig ->
    -- | database name
    Text ->
    -- | method collection; 'Nothing' picks the single loaded one
    Maybe Text ->
    -- | max findings per check, worst first
    Maybe Int ->
    IO (Either BatchError ComputedQualityReportAPI)
runComputedQuality dbm hosting dbName mColl mLimit =
    runBare dbm hosting (computedQualityReportH dbName mColl mLimit)

-- | The reduced model of one activity for some of its parameters, as the REST route gives it.
runReducedModel ::
    DatabaseManager ->
    -- | the instance's hosting limits, which a scoring request obeys
    Maybe HostingConfig ->
    -- | database name
    Text ->
    -- | process_id (activityUUID_productUUID)
    Text ->
    -- | method collection name
    Text ->
    -- | whether to drop delayed long-term emissions
    Bool ->
    -- | the parameters the model is a function of
    [ParameterName] ->
    IO (Either BatchError ReducedModel)
runReducedModel dbm hosting dbName pid coll excludeLongTerm names =
    runBare dbm hosting (postReducedModel dbName pid (CollectionName coll) (Just excludeLongTerm) ReducedModelRequest{rmqParameters = names})

-- | Monte Carlo iterations of processes of one database, as the REST route runs them.
runMonteCarlo :: DatabaseManager -> Maybe HostingConfig -> Text -> Text -> MonteCarloRequest -> IO (Either BatchError MonteCarloResponse)
runMonteCarlo dbm hosting dbName coll req = runBare dbm hosting (monteCarloH dbName (CollectionName coll) req)

{- | The route's answer to why two scores differ: the handler 'scoreDifferenceH'
applied to the request's parameters, run as the other wrappers run theirs.
-}
runScoreDifference :: DatabaseManager -> Maybe HostingConfig -> AppM ScoreDifference -> IO (Either BatchError ScoreDifference)
runScoreDifference = runBare

-- | What a write of files of a process model would change, as the REST route answers it.
runRecipeTrial :: DatabaseManager -> Maybe HostingConfig -> Text -> RecipesTryRequest -> IO (Either BatchError RecipesTrialAPI)
runRecipeTrial dbm hosting dbName = runBare dbm hosting . tryRecipesH dbName

{- | Run one handler outside the Servant stack: the bare environment every
wrapper shares, then 'ServerError' translated back to a 'BatchError'.
-}
runBare :: DatabaseManager -> Maybe HostingConfig -> AppM a -> IO (Either BatchError a)
runBare dbm hosting action = do
    let env =
            AppEnv
                { aeDbManager = dbm
                , aeMaxTreeDepth = 0
                , aePassword = Nothing
                , -- Carried through: the instance's limits apply to a scoring
                  -- request whichever surface it arrives by.
                  aeHostingConfig = hosting
                , aeClassificationPresets = []
                , aeDataVersion = Nothing
                , aeUsageLog = Nothing
                , aeReader = Nothing
                , aeAuthor = Nothing
                }
    res <- Servant.runHandler (runApp env action)
    case res of
        Right r -> pure (Right r)
        Left se -> Left <$> translateErrorIO dbm se

{- | IO-flavoured translator: snapshot the loaded names from the live TVars
only when we actually need them (i.e. on a failure path) and hand them to
the pure 'translateError'. On the happy path no TVar is read at all.
-}
translateErrorIO :: DatabaseManager -> ServerError -> IO BatchError
translateErrorIO dbm se = do
    loaded <- LoadedNames <$> (M.keys <$> readTVarIO (dmLoadedMethods dbm)) <*> (M.keys <$> readTVarIO (dmLoadedDbs dbm))
    pure (translateError loaded se)

-- | What the engine holds now, for a refusal to name.
data LoadedNames = LoadedNames
    { lnCollections :: [Text]
    , lnDatabases :: [Text]
    }

{- | Translate a Servant 'ServerError' back to the typed 'BatchError' sum.

The match is by HTTP status + body prefix. The prefix constants are
imported from "API.Routes", so a renamed prefix breaks compilation here
rather than drifting. The rest of the shape is a convention the compiler
cannot hold: the collection body names the loaded collections on a
second line ('API.Routes.collectionNotLoadedMessage'), so only its first
line is the requested name. What actually guards that is 'BatchImpactsSpec',
which writes a message with that function and parses it with this one.
-}
translateError :: LoadedNames -> ServerError -> BatchError
translateError loaded se
    | code == 404
    , Just rest <- T.stripPrefix collectionNotLoadedPrefix body =
        CollectionNotLoaded (T.takeWhile (/= '\n') rest) (lnCollections loaded)
    | code == 404
    , Just rest <- T.stripPrefix databaseNotLoadedPrefix body =
        DatabaseNotLoaded rest (lnDatabases loaded)
    | code == 404 = ActivityResolutionFailed body
    | code == 400 = ActivityResolutionFailed body
    | code == 422 = Unprocessable body
    | otherwise = OtherBatchError code body
  where
    code = errHTTPCode se
    body = TE.decodeUtf8 (BSL.toStrict (errBody se))
