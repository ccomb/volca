{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module CLI.Client (
    RemoteConfig (..),
    resolveRemoteConfig,
    ClientEnv (..),
    remoteConfig,
    newClientManager,
    dbPath,
    buildQuery,
    jsonReply,
    executeRemoteCommand,
    apiGet,
    apiPost,
    serverAnswers,
    deleteSelectionBody,
    requireWire,
    MethodRow (..),
    ImpactTarget (..),
    resolveImpactTarget,
    contributionPath,
    exportWarnings,
    FullReport (..),
    ExportAsk (..),
    exportAsk,
    formatApiError,
    savedIn,
    movedFields,
) where

import API.Auth (headerPassword)
import API.Types.Database (DatabaseExportRequest (..), FlowsLikeTargets (..))
import CLI.Recipes (SinceSent (..), fillModelFolder, readModelFolder, sinceSent)
import CLI.Render (renderResult)
import CLI.Types
import Config (Config (..), ServerConfig (..), clientHost)
import Control.Applicative ((<|>))
import Control.Exception (IOException, displayException, try)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), Value (..), decode, decodeStrict, eitherDecode, encode, object, toJSON, (.:), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser, parseEither, parseMaybe, withObject)
import Data.Bifunctor (bimap, first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Containers.ListUtils (nubOrd)
import Data.List (dropWhileEnd)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.IO as TIO
import Database.ExportNote (ExportNote (..), ExportReport (..), noteLines, reportPointer)
import Database.RecipeFile (FileName (..))
import Network.HTTP.Client (
    HttpException (..),
    HttpExceptionContent (..),
    Manager,
    ManagerSettings (managerResponseTimeout),
    Request (method, requestBody, requestHeaders),
    RequestBody (..),
    Response,
    httpLbs,
    httpNoBody,
    newManager,
    parseRequest,
    responseBody,
    responseHeaders,
    responseStatus,
    responseTimeoutNone,
    setQueryString,
 )
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types.Header (HeaderName, ResponseHeaders)
import Network.HTTP.Types.Status (statusCode)
import Network.HTTP.Types.URI (urlDecode)
import qualified Network.HTTP.Types.URI as URI
import Progress (ProgressLevel (Warning), reportError, reportProgress)
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (IOMode (ReadMode), hFileSize, withBinaryFile)
import Types (SpareChoice (..))

-- | Configuration for connecting to a remote Volca server
data RemoteConfig = RemoteConfig
    { rcBaseUrl :: String
    , rcAuth :: Maybe String
    }

-- | Resolve server URL and auth from CLI flags, env vars, and config (optional)
resolveRemoteConfig :: GlobalOptions -> Maybe Config -> IO RemoteConfig
resolveRemoteConfig globalOpts mbConfig = do
    env <- ClientEnv <$> lookupEnv "VOLCA_URL" <*> lookupEnv "VOLCA_PASSWORD"
    maybe (reportError "No server URL: use --config, --url, or VOLCA_URL" >> exitFailure) pure (remoteConfig env globalOpts (cfgServer <$> mbConfig))

-- | What the environment says of the server to talk to.
data ClientEnv = ClientEnv
    { ceUrl :: Maybe String
    , cePassword :: Maybe String
    }

-- | The server to talk to, or none when nothing names one.
remoteConfig :: ClientEnv -> GlobalOptions -> Maybe ServerConfig -> Maybe RemoteConfig
remoteConfig env globalOpts mServer = remote <$> (serverUrl globalOpts <|> ceUrl env <|> (configuredUrl <$> mServer))
  where
    remote :: String -> RemoteConfig
    remote url =
        RemoteConfig
            { rcBaseUrl = dropWhileEnd (== '/') url
            , rcAuth = serverPassword globalOpts <|> (T.unpack <$> (scPassword =<< mServer)) <|> cePassword env
            }
    -- clientHost, not scHost: that setting names the interfaces to accept on,
    -- and "every interface" is not somewhere a client can connect to.
    configuredUrl :: ServerConfig -> String
    configuredUrl sc = "http://" ++ T.unpack (clientHost (scHost sc)) ++ ":" ++ show (scPort sc)

{- | HTTP manager for client-mode commands, with the 30 s default response
timeout lifted: the server legitimately computes for minutes before the first
byte of a large database export or batch scoring arrives.
-}
newClientManager :: IO Manager
newClientManager = newManager tlsManagerSettings{managerResponseTimeout = responseTimeoutNone}

-- | Execute a CLI command via HTTP against a running server
executeRemoteCommand :: Manager -> RemoteConfig -> GlobalOptions -> Command -> IO ()
executeRemoteCommand mgr rc globalOpts cmd = do
    let fmt = fromMaybe Pretty (format globalOpts)
        jp = jsonPath globalOpts
    case cmd of
        Database DbList ->
            apiGet mgr rc "/api/v1/db" >>= output fmt jp
        Database (DbLoad name) ->
            -- Load endpoint takes no body; the empty object is ignored server-side.
            apiPost mgr rc (dbPath name ++ "/load") (object [])
                >>= outputLoad fmt jp
        Database (DbUnload name) ->
            apiPost mgr rc (dbPath name ++ "/unload") (object [])
                >>= outputStatus fmt jp "unload"
        Database (DbUpload args) ->
            executeUpload mgr rc fmt jp "/api/v1/db/upload" args
        Database (DbDelete name) ->
            apiDelete mgr rc (dbPath name) >>= output fmt jp
        Database (DbDeleteActivities args) -> do
            -- 114 is the first engine that reads the spare choice; an older one would cut whatever was asked.
            requireEngineWire mgr rc 114 "delete-activities"
            apiPost mgr rc (dbPath (ddaDb args) ++ "/delete") (deleteSelectionBody args)
                >>= outputStatus fmt jp "delete"
        Database (DbCopy srcName newName) ->
            -- The copy endpoint takes no body (newName is a path capture); the
            -- empty object is ignored server-side.
            apiPost
                mgr
                rc
                (dbPath srcName ++ "/copy/" ++ segment newName)
                (object [])
                >>= outputStatus fmt jp "copy"
        Database (DbRelinkMapping args) -> do
            readResult <- try (TIO.readFile (draMappingCsv args)) :: IO (Either IOException Text)
            case readResult of
                -- The error names the file.
                Left err -> do
                    reportError $ "cannot read the mapping file: " ++ displayException err
                    exitFailure
                Right csv ->
                    apiPost
                        mgr
                        rc
                        (dbPath (draDb args) ++ "/relink")
                        (relinkMappingBody (draToDep args) csv)
                        >>= output fmt jp
        Database (DbExport args) ->
            executeRemoteExport mgr rc fmt jp args
        Database (DbCreateActivities args) ->
            -- The file is the request body; the server owns validation, so the
            -- client forwards it rather than judging it twice.
            postJsonFile mgr rc fmt jp (dbPath (dwaDb args) ++ "/activities") (dwaFile args)
        Database (DbReplaceActivity args) ->
            putJsonFile
                mgr
                rc
                fmt
                jp
                (dbPath (daDb args) ++ "/activity/" ++ segment (daProcessId args))
                (daFile args)
        Database (DbEditExchanges args) ->
            postJsonFile
                mgr
                rc
                fmt
                jp
                (dbPath (daDb args) ++ "/activity/" ++ segment (daProcessId args) ++ "/exchanges")
                (daFile args)
        Database (DbRecipesGet at differing) -> do
            requireEngineWire mgr rc 169 "recipes get"
            answer <- apiGet mgr rc (recipesPath at) >>= orStop
            kept <- orStop (modelFiles answer)
            when (M.null kept) $ orStop (Left (T.unpack (dfDb at) ++ " has no process model"))
            notHeld <- fillModelFolder differing (dfFolder at) kept >>= orStop . first T.unpack
            mapM_ (reportProgress Warning . T.unpack) (notHeldLines notHeld)
            output fmt jp (savedIn at answer)
        Database (DbRecipesLines db process) -> do
            requireEngineWire mgr rc 170 "recipes lines"
            apiGet mgr rc (dbPath db ++ "/recipes/lines" ++ buildQuery [("process_id", Just (T.unpack process))]) >>= output fmt jp
        Database (DbVariants db processIds unit) -> do
            requireEngineWire mgr rc 173 "variants"
            apiPost mgr rc (dbPath db ++ "/variants") (object (["processIds" .= processIds] <> ["unit" .= named | Just named <- [unit]])) >>= output fmt jp
        Database (DbRecipesTry at moved collection) -> do
            requireEngineWire mgr rc 170 "recipes try"
            files <- readModelFolder (dfFolder at) >>= orStop . first T.unpack
            answer <- apiPost mgr rc (recipesPath at ++ "/try") (object (["files" .= files, "collection" .= collection] <> movedFields moved)) >>= orStop
            output fmt jp (Right answer)
        Database (DbRecipesWrite at moved note) -> do
            requireEngineWire mgr rc (if null (movedFields moved) then 169 else 170) "recipes write"
            files <- readModelFolder (dfFolder at) >>= orStop . first T.unpack
            answer <- apiPost mgr rc (recipesPath at) (object (["files" .= files, "note" .= note] <> movedFields moved)) >>= orStop
            kept <- orStop (modelFiles answer)
            mapM_ (reportProgress Warning . T.unpack) (sinceSentLines at (sinceSent files kept))
            output fmt jp (withoutFiles answer)
        Method McList ->
            apiGet mgr rc "/api/v1/method-collections" >>= output fmt jp
        Method (McUpload args) ->
            executeUpload mgr rc fmt jp "/api/v1/method-collections/upload" args
        Method (McDelete name) ->
            apiDelete mgr rc ("/api/v1/method-collections/" ++ segment name) >>= output fmt jp
        Method (McExport args) ->
            executeRemoteMethodExport mgr rc fmt jp args
        Methods ->
            apiGet mgr rc "/api/v1/methods" >>= output fmt jp
        Synonyms ->
            apiGet mgr rc "/api/v1/flow-synonyms" >>= output fmt jp
        CompartmentMappings ->
            apiGet mgr rc "/api/v1/compartment-mappings" >>= output fmt jp
        Units ->
            apiGet mgr rc "/api/v1/units" >>= output fmt jp
        Activity uuid -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid) >>= output fmt jp
        Flow flowId Nothing -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/flow/" ++ segment flowId) >>= output fmt jp
        Flow flowId (Just FlowActivities) -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/flow/" ++ segment flowId ++ "/activities") >>= output fmt jp
        Inventory uuid -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/inventory") >>= output fmt jp
        Tree uuid -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/tree") >>= output fmt jp
        SupplyChain uuid opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            let qs = buildQuery (reachQuery (scReach opts) ++ [("min-quantity", show <$> scMinQuantity opts)])
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/supply-chain" ++ qs) >>= output fmt jp
        Consumers uuid opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/consumers" ++ buildQuery (reachQuery opts)) >>= output fmt jp
        PathTo uuid (NamePart target) -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/path-to" ++ buildQuery [("target", Just (T.unpack target))]) >>= output fmt jp
        SearchActivities opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            let qs =
                    buildQuery
                        [ ("name", T.unpack <$> searchName opts)
                        , ("geo", T.unpack <$> searchGeo opts)
                        , ("product", T.unpack <$> searchProduct opts)
                        , ("limit", show <$> searchLimit opts)
                        , ("offset", show <$> searchOffset opts)
                        ]
            apiGet mgr rc (dbPath db ++ "/activities" ++ qs) >>= output fmt jp
        SearchFlows opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            let qs =
                    buildQuery
                        [ ("q", T.unpack <$> searchQuery opts)
                        , ("lang", T.unpack <$> searchLang opts)
                        , ("limit", show <$> searchFlowsLimit opts)
                        , ("offset", show <$> searchFlowsOffset opts)
                        ]
            apiGet mgr rc (dbPath db ++ "/flows" ++ qs) >>= output fmt jp
        Impacts uuid lciaOpts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            target <- fetchImpactTarget mgr rc lciaOpts
            andThen target (\t -> apiGet mgr rc (dbPath db ++ "/activity/" ++ segment uuid ++ "/impacts/" ++ impactPath t)) >>= output fmt jp
        Contributing contributor uuid opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            target <- fetchImpactTarget mgr rc (contribMethod opts)
            andThen (target >>= oneMethod) (apiGet mgr rc . contributionPath db uuid contributor opts) >>= output fmt jp
        ExplainCF flowId lciaOpts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            target <- fetchImpactTarget mgr rc lciaOpts
            andThen (target >>= oneMethod) (\m -> apiGet mgr rc (dbPath db ++ "/method/" ++ segment (mrId m) ++ "/explain-cf/" ++ segment flowId ++ buildQuery [("collection", Just (T.unpack (mrCollection m)))])) >>= output fmt jp
        FlowMapping opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            fetchMapping mgr rc (dbPath db) opts >>= output fmt jp
        QualityReport mLimit -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            fetchReport mgr rc fmt jp (dbPath db ++ "/quality-report") (buildQuery [("limit", show <$> mLimit)])
        ComputedQualityReport opts -> do
            db <- resolveDbName mgr rc (dbName globalOpts)
            fetchReport
                mgr
                rc
                fmt
                jp
                (dbPath db ++ "/computed-quality-report")
                (buildQuery [("collection", T.unpack <$> cqoCollection opts), ("limit", show <$> cqoLimit opts)])
        Stop -> do
            result <- apiPost mgr rc "/api/v1/shutdown" (object [])
            case result of
                Right _ -> putStrLn $ "Server at " ++ rcBaseUrl rc ++ " stopped"
                Left err -> reportError err >> exitFailure

        -- Local-only commands should never reach here
        Server _ -> reportError "Server command is local-only" >> exitFailure
        DebugMatrices{} -> reportError "debug-matrices is local-only" >> exitFailure
        ExportMatrices{} -> reportError "export-matrices is local-only" >> exitFailure
        Repl -> reportError "repl should be handled in Main" >> exitFailure
        -- Answered before a server is contacted, so reaching here means the
        -- REPL, where the line is simply not one of its commands. Saying so
        -- and carrying on, rather than ending the session over it.
        Dump _ -> reportError "A dump command writes to stdout; run it outside the REPL."

-- | Left out when empty: an engine that knows neither list takes the rest.
movedFields :: MovedIds -> [Pair]
movedFields moved = ["takeOver" .= miTakeOver moved | not (null (miTakeOver moved))] <> ["keep" .= miKeep moved | not (null (miKeep moved))]

recipesPath :: DbFolder -> String
recipesPath at = dbPath (dfDb at) ++ "/recipes"

-- | The files of a process model, from the engine's answer.
modelFiles :: Value -> Either String (M.Map FileName Text)
modelFiles = parseEither (withObject "process model" (.: "files"))

-- | The answer to a write says what changed: the files are in the folder already.
withoutFiles :: Value -> Either String Value
withoutFiles = parseEither (withObject "process model" (pure . Object . KM.delete "files"))

-- | The answer to a reading, once its files are in the folder: their names say which.
savedIn :: DbFolder -> Value -> Either String Value
savedIn at answer = do
    kept <- modelFiles answer
    let place = KM.fromList ["database" .= dfDb at, "folder" .= dfFolder at, "files" .= [name | FileName name <- M.keys kept]]
    parseEither (withObject "process model" (pure . Object . KM.union place)) answer

notHeldLines :: [FileName] -> [Text]
notHeldLines notHeld = ["In the folder and not in the model, a write from here would add: " <> listed notHeld | not (null notHeld)]

sinceSentLines :: DbFolder -> SinceSent -> [Text]
sinceSentLines at since =
    ["Not in the folder, and left as they are in the model: " <> listed (ssLeftAlone since) | not (null (ssLeftAlone since))]
        <> [ "Completed by the engine: " <> listed (ssCompleted since) <> ". To bring them back: volca database recipes get " <> dfDb at <> " " <> T.pack (dfFolder at) <> " --force"
           | not (null (ssCompleted since))
           ]

listed :: [FileName] -> Text
listed files = T.intercalate ", " [name | FileName name <- files]

-- | Say what is wrong and end the command there.
orStop :: Either String a -> IO a
orStop = either (\err -> reportError err >> exitFailure) pure

-- | One loaded method, as the method list names it.
data MethodRow = MethodRow
    { mrId :: Text
    , mrName :: Text
    , mrCollection :: Text
    }
    deriving (Eq, Show)

instance FromJSON MethodRow where
    parseJSON = withObject "method" $ \o -> MethodRow <$> o .: "id" <*> o .: "name" <*> o .: "collection"

-- | What @impacts --method@ scores: one method, or every method of a collection.
data ImpactTarget
    = OneMethod MethodRow
    | WholeCollection Text
    deriving (Eq, Show)

{- | Read what @--method@ names. A UUID names a method outright. Otherwise the
text is a method's name or a collection's, compared without regard to case,
since a name is what a person types. One candidate is taken; several are
refused and listed, so that a method named like its collection, or one name
carried by two collections, is never settled by list order. @--collection@
settles it: the search then looks in that collection only.
-}
resolveImpactTarget :: Maybe Text -> Text -> [MethodRow] -> Either Text ImpactTarget
resolveImpactTarget _ _ [] = Left "No method collection is loaded."
resolveImpactTarget mCollection wanted rows = maybe (Right rows) scope mCollection >>= pick
  where
    collections :: Text
    collections = T.intercalate ", " (nubOrd (map mrCollection rows))
    scope :: Text -> Either Text [MethodRow]
    scope c = case filter (same c . mrCollection) rows of
        [] -> Left ("No loaded method collection is called \"" <> c <> "\". Method collections: " <> collections)
        inside -> Right inside
    pick :: [MethodRow] -> Either Text ImpactTarget
    pick scoped = case candidates scoped of
        [target] -> Right target
        [] -> Left ("No loaded impact category or method collection is called \"" <> wanted <> "\". Method collections: " <> collections)
        several ->
            Left $
                "\""
                    <> wanted
                    <> "\" could mean "
                    <> T.intercalate ", or " (map describe several)
                    <> maybe ". Name one with --collection." (const ".") mCollection
    candidates :: [MethodRow] -> [ImpactTarget]
    candidates scoped = case [OneMethod r | r <- scoped, mrId r == wanted] of
        [] ->
            [OneMethod r | r <- scoped, same wanted (mrName r)]
                ++ [WholeCollection c | c <- nubOrd (map mrCollection scoped), same wanted c]
        byId -> byId
    same :: Text -> Text -> Bool
    same a b = T.toCaseFold a == T.toCaseFold b
    describe :: ImpactTarget -> Text
    describe = \case
        OneMethod r -> "the impact category " <> mrName r <> " (" <> mrId r <> ") of " <> mrCollection r
        WholeCollection c -> "the method collection " <> c

-- | The part of an impacts route after @impacts/@.
impactPath :: ImpactTarget -> String
impactPath = \case
    OneMethod r -> segment (mrCollection r) ++ "/" ++ segment (mrId r)
    WholeCollection c -> segment c

-- | Fetch the loaded methods and settle what @--method@ names.
fetchImpactTarget :: Manager -> RemoteConfig -> LCIAOptions -> IO (Either String ImpactTarget)
fetchImpactTarget mgr rc o = do
    methods <- apiGet mgr rc "/api/v1/methods"
    pure (methods >>= parseEither parseJSON >>= first T.unpack . resolveImpactTarget (lciaCollection o) (lciaMethod o))

-- | A breakdown or an explanation is about one method, never a whole collection.
oneMethod :: ImpactTarget -> Either String MethodRow
oneMethod = \case
    OneMethod r -> Right r
    WholeCollection c -> Left ("\"" <> T.unpack c <> "\" is a method collection. Name one of its impact categories.")

-- | Run the next request only when the previous step succeeded.
andThen :: Either String a -> (a -> IO (Either String b)) -> IO (Either String b)
andThen e k = either (pure . Left) k e

contributionPath :: Text -> Text -> Contributor -> ContributionOptions -> MethodRow -> String
contributionPath db uuid contributor opts m =
    dbPath db ++ "/activity/" ++ segment uuid ++ "/" ++ report ++ "/" ++ impactPath (OneMethod m) ++ buildQuery query
  where
    report :: String
    report = case contributor of
        ContributingFlows -> "contributing-flows"
        ContributingActivities -> "contributing-activities"
    query :: [(String, Maybe String)]
    query =
        [ ("limit", show <$> contribLimit opts)
        , ("exclude-long-term", case contribLongTerm opts of IncludeLongTerm -> Nothing; ExcludeLongTerm -> Just "true")
        ]

{- | Fetch what one 'MappingView' shows. The summary is its own route; the two
flow lists share the route that lists every database flow with its factor, and
keep the flows that have one or the flows that have none.
-}
fetchMapping :: Manager -> RemoteConfig -> String -> MappingOptions -> IO (Either String Value)
fetchMapping mgr rc dbRoute opts = case mappingView opts of
    MappingSummary -> apiGet mgr rc (route "/mapping")
    MatchedFlows -> (>>= keepFlows hasFactor) <$> apiGet mgr rc (route "/flow-mapping")
    UncharacterizedFlows -> (>>= keepFlows (not . hasFactor)) <$> apiGet mgr rc (route "/flow-mapping")
  where
    route :: String -> String
    route report =
        dbRoute
            ++ "/method/"
            ++ segment (mappingMethodId opts)
            ++ report
            ++ buildQuery [("collection", T.unpack <$> mappingCollection opts)]
    hasFactor :: KM.KeyMap Value -> Bool
    hasFactor = maybe False (/= Null) . KM.lookup "cfValue"

-- | Keep the entries of a flow-mapping response's @flows@ that pass the test.
keepFlows :: (KM.KeyMap Value -> Bool) -> Value -> Either String Value
keepFlows keep = parseEither $ withObject "flow mapping" $ \o -> do
    flows <- o .: "flows"
    pure (Object (KM.insert "flows" (toJSON (filter keep flows)) o))

-- | Auto-detect the single loaded database, or use the specified one
resolveDbName :: Manager -> RemoteConfig -> Maybe Text -> IO Text
resolveDbName _ _ (Just name) = return name
resolveDbName mgr rc Nothing = do
    result <- apiGet mgr rc "/api/v1/db"
    case result of
        Right val -> case extractLoadedDbNames val of
            Right [name] -> return name
            Right [] -> reportError "No databases loaded on the server" >> exitFailure
            Right names -> do
                reportError $
                    "Multiple databases loaded, use --db to select one: "
                        ++ unwords (map T.unpack names)
                exitFailure
            Left err -> do
                reportError $ "Cannot read the database list from " ++ rcBaseUrl rc ++ ": " ++ err
                exitFailure
        Left err -> reportError err >> exitFailure

{- | Names of the databases in memory, read from the database list. The keys
are the wire's, not the Haskell record's: a list this cannot read is an engine
whose shape moved, which is why it says so rather than answering "none".

A database whose cross-database links did not all resolve is in memory and
answers queries, so it counts: leaving it out reported "no databases loaded"
for a server holding one.
-}
extractLoadedDbNames :: Value -> Either String [Text]
extractLoadedDbNames = parseEither go
  where
    go :: Value -> Parser [Text]
    go = withObject "resp" $ \obj -> do
        dbs <- obj .: "databases"
        catMaybes <$> mapM getName dbs
    getName :: Value -> Parser (Maybe Text)
    getName = withObject "db" $ \db -> do
        status <- db .: "status"
        name <- db .: "name"
        return $ if (status :: Text) `elem` ["loaded", "partially_linked"] then Just name else Nothing

-- | Build a database-scoped API path
dbPath :: Text -> String
dbPath name = "/api/v1/db/" ++ segment name

-- | One step of a path. A name is the user's, and may hold an accent, a slash or a question mark.
segment :: Text -> String
segment = C8.unpack . URI.urlEncode False . T.encodeUtf8

-- | JSON body for the delete-by-selection endpoint (field names match the API).
deleteSelectionBody :: DbDeleteArgs -> Value
deleteSelectionBody args =
    object
        [ "name" .= ddaName args
        , "location" .= ddaLocation args
        , "product" .= ddaProduct args
        , "classifications" .= classifications
        , "exact" .= ddaExact args
        , "keep" .= ddaKeep args
        , "extra" .= ddaExtra args
        , "ids" .= (if null (ddaIds args) then Nothing else Just (ddaIds args))
        , "excludeName" .= ddaExcludeName args
        , "excludeLocation" .= ddaExcludeLocation args
        , "spare" .= (ddaSpare args == SpareSuppliers)
        , "dryRun" .= ddaDryRun args
        ]
  where
    classifications :: [Value]
    classifications =
        [ object ["system" .= cfSystem c, "value" .= cfValue c, "mode" .= (if ddaExact args then "exact" else "contains" :: Text)]
        | Just c <- [ddaClass args]
        ]

-- | Stop before sending a command to a server whose engine speaks an older wire than the command needs.
requireEngineWire :: Manager -> RemoteConfig -> Int -> String -> IO ()
requireEngineWire mgr rc minimum' subcommand = do
    spoken <- (>>= requireWire minimum' subcommand) <$> apiGet mgr rc "/api/v1/version"
    either (\err -> reportError err >> exitFailure) pure spoken

{- | Refuse an engine that speaks an older wire revision than a command needs,
from what its version route answered. An older engine drops the fields it does
not know and would read the request as another: a delete meant to spare would
cut.
-}
requireWire :: Int -> String -> Value -> Either String ()
requireWire minimum' subcommand answer = case wireOf answer of
    Just wire
        | wire >= minimum' -> Right ()
        | otherwise -> Left (refusal ("wire " ++ show (wire :: Int)))
    Nothing -> Left (refusal "an unknown wire")
  where
    refusal spoken =
        subcommand ++ " needs an engine speaking wire " ++ show minimum' ++ " or later; this one speaks " ++ spoken ++ ". Upgrade the engine."

-- | The wire revision an engine's version route answers, if it says one.
wireOf :: Value -> Maybe Int
wireOf = parseMaybe (withObject "version" (.: "wireVersion"))

{- | Body for POST /api/v1/db/{db}/relink with an inline alias mapping.
Keys mirror 'API.Types.RelinkRequest' after the @Stripped@ prefix transform
(@rmrDepDb@ → @depDb@, @rmrMappingCsv@ → @mappingCsv@); both are populated here,
which the handler reads as mapping mode (an empty @{}@ body is a plain relink).
-}
relinkMappingBody :: Text -> Text -> Value
relinkMappingBody depDb csv =
    object
        [ "depDb" .= depDb
        , "mappingCsv" .= csv
        ]

{- | Remote export: POST the target format and write the raw bytes the server
returns (serialization happens server-side) to @--out@. Approximation notes
arrive in the header 'exportWarnings' reads and are reported, not fatal. Failures (bad format, db not loaded) surface loudly
rather than writing a partial/empty file.
-}
executeRemoteExport :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> DbExportArgs -> IO ()
executeRemoteExport mgr rc fmt jp args = do
    wire <- apiGet mgr rc "/api/v1/version" >>= either (\err -> reportError err >> exitFailure) (pure . fromMaybe 0 . wireOf)
    request <- case exportAsk wire args of
        Ask request -> pure request
        AskAlone request warning -> reportProgress Warning (T.unpack warning) >> pure request
    resp <- apiPostRaw mgr rc (dbPath (deaDb args) ++ "/export") request
    case resp of
        -- A failed export (bad format, db not loaded, unexportable data) arrives
        -- as a non-2xx HTTP status, surfaced here as 'Left'.
        Left err -> reportError err >> exitFailure
        Right r -> do
            mapM_ (reportProgress Warning . T.unpack) (exportWarnings (if wire >= 135 && deaMetadata args then InTheZip else NotSent) (responseHeaders r))
            BL.writeFile (deaOut args) (responseBody r)
            output fmt jp (Right (object ["database" .= deaDb args, "format" .= deaFormat args, "out" .= deaOut args]))

{- | Remote counterpart of @method export@: same transport as the database
export, against the method-collections endpoint.
-}
executeRemoteMethodExport :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> McExportArgs -> IO ()
executeRemoteMethodExport mgr rc fmt jp args = do
    resp <- apiPostRaw mgr rc ("/api/v1/method-collections/" ++ segment (meaName args) ++ "/export") (object ["format" .= meaFormat args])
    case resp of
        Left err -> reportError err >> exitFailure
        Right r -> do
            mapM_ (reportProgress Warning . T.unpack) (exportWarnings NotSent (responseHeaders r))
            BL.writeFile (meaOut args) (responseBody r)
            output fmt jp (Right (object ["collection" .= meaName args, "format" .= meaFormat args, "out" .= meaOut args]))

{- | How to ask an engine for an export, from the wire revision it speaks.
From 135 the package is the default and the file alone takes
@"metadata": false@; from 49 the package is asked by name; before 49 an engine
cannot package an export, and the file comes alone with a warning. The file
alone from an engine before 135 is its default: the request names nothing.
-}
data ExportAsk
    = Ask Value
    | AskAlone Value Text

exportAsk :: Int -> DbExportArgs -> ExportAsk
exportAsk wire args
    | not (deaMetadata args) = Ask (request (if wire >= 135 then Just False else Nothing))
    | wire >= 135 = Ask (request Nothing)
    | wire >= 49 = Ask (byName (request Nothing))
    | otherwise = AskAlone (request Nothing) "this engine cannot package an export: the file comes alone"
  where
    request :: Maybe Bool -> Value
    request metadata = toJSON (DatabaseExportRequest (deaFormat args) metadata Nothing (FlowsLikeTargets <$> NE.nonEmpty (deaFlowsLike args)) Nothing Nothing)

    -- The key an engine of these revisions reads; this one no longer does, so its request type has none.
    byName :: Value -> Value
    byName = \case
        Object fields -> Object (KM.insert "package" "ro-crate" fields)
        other -> other

-- | Where an export's notes are in full, with their items.
data FullReport
    = -- | In @EXPORT-REPORT.json@, inside the zip the answer is
      InTheZip
    | -- | Nowhere the answer holds
      NotSent

{- | The lines an export's headers say, as the CLI reports them: the notes of
the @X-Volca-Export-Report@ header, refusals first, and how many did not fit,
then a line pointing at @EXPORT-REPORT.json@ when the answer is a zip holding
it, whose header names no item; from
an engine sending no report, or one that does not read, the lines of the
@X-Volca-Export-Warnings@ header. Neither header = no warnings.
-}
exportWarnings :: FullReport -> ResponseHeaders -> [Text]
exportWarnings full headers = maybe fromLines fromReport (decodeStrict . urlDecode False =<< lookup "X-Volca-Export-Report" headers)
  where
    fromReport :: ExportReport -> [Text]
    fromReport report =
        concatMap (T.splitOn "\n" . noteLines) (erNotes report)
            <> [T.pack (show (erOmitted report)) <> " more notes did not fit in the answer" | erOmitted report > 0]
            <> case full of
                InTheZip -> [reportPointer | any ((> 0) . enCount) (erNotes report) || erOmitted report > 0]
                NotSent -> []

    fromLines :: [Text]
    fromLines =
        [ w
        | Just raw <- [lookup "X-Volca-Export-Warnings" headers]
        , w <- T.splitOn "\n" (T.decodeUtf8 (urlDecode False raw))
        , not (T.null w)
        ]

-- | The query parameters the supply-chain and consumers routes read alike.
reachQuery :: ReachOptions -> [(String, Maybe String)]
reachQuery o =
    [ ("name", T.unpack <$> reachName o)
    , ("location", T.unpack <$> reachLocation o)
    , ("product", T.unpack <$> reachProduct o)
    , ("max-depth", show <$> reachMaxDepth o)
    , ("limit", show <$> reachLimit o)
    , ("offset", show <$> reachOffset o)
    ]

-- | Build query string from optional parameters
buildQuery :: [(String, Maybe String)] -> String
buildQuery params =
    C8.unpack (URI.renderQuery True [(T.encodeUtf8 (T.pack k), Just (T.encodeUtf8 (T.pack v))) | (k, Just v) <- params])

-- | Execute an upload command (database or method collection)
executeUpload :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> String -> UploadArgs -> IO ()
executeUpload mgr rc fmt jp path args = apiUploadFile mgr rc path args >>= output fmt jp

{- | Stream a file to an upload endpoint as a raw octet-stream body, carrying the
display name and optional description as query parameters. The body is streamed
from disk in constant memory (no base64, no whole-file buffering).
-}
apiUploadFile :: Manager -> RemoteConfig -> String -> UploadArgs -> IO (Either String Value)
apiUploadFile mgr rc path args = do
    body <- fileRequestBody (uaFile args)
    let url = rcBaseUrl rc ++ path
        query =
            ("name", Just (T.encodeUtf8 (uaName args)))
                : [("description", Just (T.encodeUtf8 d)) | Just d <- [uaDescription args]]
    result <- try $ do
        req0 <- parseRequest url
        let req1 =
                setQueryString query $
                    req0
                        { Network.HTTP.Client.method = "POST"
                        , requestHeaders =
                            authHeaders rc ++ [("Content-Type", "application/octet-stream")] ++ requestHeaders req0
                        , requestBody = body
                        }
        httpLbs req1 mgr
    pure (rawOutcome rc result >>= jsonReply . responseBody)

-- | Build a constant-memory streaming request body from a file on disk.
fileRequestBody :: FilePath -> IO RequestBody
fileRequestBody fp = do
    size <- withBinaryFile fp ReadMode hFileSize
    return $ RequestBodyStream (fromIntegral size) $ \needsPopper ->
        withBinaryFile fp ReadMode $ \h -> needsPopper (BS.hGetSome h 65536)

{- | Output a response whose body carries an in-band @{"success",..,"message"}@
status (an engine older than wire revision 51 answers a failure with HTTP 200,
so a bare 'output' would exit 0 on a failed copy/delete against it). Inspect the @success@ field and fail loudly
when it is false; otherwise render normally. Covers both 'ActivateResponse' and
'DeleteSelectionResponse', which share these keys after the @Stripped@ transform.
-}
outputStatus :: OutputFormat -> Maybe Text -> String -> Either String Value -> IO ()
outputStatus _ _ _ (Left err) = reportError err >> exitFailure
outputStatus fmt jp action (Right val) = case parseMaybe parseStatus val of
    Nothing -> reportError (action ++ ": malformed server response") >> exitFailure
    Just (False, msg) -> reportError (action ++ " failed: " ++ T.unpack msg) >> exitFailure
    Just (True, _) -> output fmt jp (Right val)
  where
    parseStatus :: Value -> Parser (Bool, Text)
    parseStatus = withObject "StatusResponse" $ \o -> (,) <$> o .: "success" <*> o .: "message"

{- | An engine older than wire revision 51 answers a failed @database load@
with HTTP 200 and a bare @{"error": …}@ body, with no @success@ field for
'outputStatus' to check. Mirror 'outputStatus': fail loudly when that
key is present, so a failed remote load exits non-zero instead of printing the
error and returning success.
-}
outputLoad :: OutputFormat -> Maybe Text -> Either String Value -> IO ()
outputLoad _ _ (Left err) = reportError err >> exitFailure
outputLoad fmt jp (Right val) = case val of
    Object o
        | Just (String err) <- KM.lookup "error" o ->
            reportError ("load failed: " ++ T.unpack err) >> exitFailure
    _ -> output fmt jp (Right val)

-- | Format and output a result
output :: OutputFormat -> Maybe Text -> Either String Value -> IO ()
output _ _ (Left err) = reportError err >> exitFailure
output fmt jp (Right val) = case renderResult fmt jp val of
    Left err -> reportError (T.unpack err) >> exitFailure
    Right rendered -> BSL.putStr rendered

authHeaders :: RemoteConfig -> [(HeaderName, BS.ByteString)]
authHeaders rc = case rcAuth rc of
    Just pwd -> [("Authorization", "Bearer " <> headerPassword pwd)]
    Nothing -> []

-- | HTTP GET, POST, DELETE helpers
apiGet :: Manager -> RemoteConfig -> String -> IO (Either String Value)
apiGet mgr rc path = apiRequest mgr rc "GET" path Nothing

apiPost :: Manager -> RemoteConfig -> String -> Value -> IO (Either String Value)
apiPost mgr rc path body = apiRequest mgr rc "POST" path (Just body)

apiDelete :: Manager -> RemoteConfig -> String -> IO (Either String Value)
apiDelete mgr rc path = apiRequest mgr rc "DELETE" path Nothing

apiPut :: Manager -> RemoteConfig -> String -> Value -> IO (Either String Value)
apiPut mgr rc path body = apiRequest mgr rc "PUT" path (Just body)

{- | Send a JSON file as the request body. The activities a user writes live in
a file, not on the command line, and the server owns what is valid – so the
client forwards the document rather than judging it twice. A file that is not
JSON at all is caught here, where the path can be named.
-}
postJsonFile :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> String -> FilePath -> IO ()
postJsonFile mgr rc fmt jp path = sendJsonFile (apiPost mgr rc path) fmt jp

putJsonFile :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> String -> FilePath -> IO ()
putJsonFile mgr rc fmt jp path = sendJsonFile (apiPut mgr rc path) fmt jp

sendJsonFile :: (Value -> IO (Either String Value)) -> OutputFormat -> Maybe Text -> FilePath -> IO ()
sendJsonFile send fmt jp file =
    readJsonFile file >>= \case
        Left err -> output fmt jp (Left err)
        Right body -> send body >>= output fmt jp

-- | Read and decode a JSON file, naming the file in any complaint about it.
readJsonFile :: (FromJSON a) => FilePath -> IO (Either String a)
readJsonFile path = do
    bytes <- try (BL.readFile path)
    pure $ case bytes of
        Left (e :: IOException) -> Left (path <> ": " <> show e)
        Right raw -> either (\err -> Left (path <> ": " <> err)) Right (eitherDecode raw)

{- | Fetch a quality report in the representation the caller asked for.
@--format csv@ takes the engine's own CSV rendering, so the file the CLI
writes down a pipe is the file the web UI downloads; every other format takes
the JSON and renders it like any other command.
-}
fetchReport :: Manager -> RemoteConfig -> OutputFormat -> Maybe Text -> String -> String -> IO ()
fetchReport mgr rc fmt jp path query = case fmt of
    CSV -> apiGetRaw mgr rc (path ++ ".csv" ++ query) >>= either fail' (BSL.putStr . responseBody)
    JSON -> asJson
    Pretty -> asJson
    Table -> asJson
  where
    asJson = apiGet mgr rc (path ++ query) >>= output fmt jp
    fail' err = reportError err >> exitFailure

{- | POST a JSON body and return the raw response (bytes + headers), for
octet-stream endpoints like database export. Shares the error formatting of
'apiRequest' but skips its JSON decoding.
-}
apiPostRaw :: Manager -> RemoteConfig -> String -> Value -> IO (Either String (Response BL.ByteString))
apiPostRaw mgr rc path body =
    rawOutcome rc <$> try request
  where
    request = do
        req0 <- parseRequest (rcBaseUrl rc ++ path)
        httpLbs
            req0
                { Network.HTTP.Client.method = "POST"
                , requestHeaders = authHeaders rc ++ [("Content-Type", "application/json")] ++ requestHeaders req0
                , requestBody = RequestBodyLBS (encode body)
                }
            mgr

-- | GET a raw response, for the endpoints that answer something other than JSON.
apiGetRaw :: Manager -> RemoteConfig -> String -> IO (Either String (Response BL.ByteString))
apiGetRaw mgr rc path =
    rawOutcome rc <$> try request
  where
    request = do
        req0 <- parseRequest (rcBaseUrl rc ++ path)
        httpLbs req0{requestHeaders = authHeaders rc ++ requestHeaders req0} mgr

-- | Read a raw HTTP outcome: 2xx is the response, anything else the formatted error.
rawOutcome :: RemoteConfig -> Either HttpException (Response BL.ByteString) -> Either String (Response BL.ByteString)
rawOutcome rc (Left e) = Left (formatHttpError (rcBaseUrl rc) e)
rawOutcome _ (Right resp)
    | status >= 200 && status < 300 = Right resp
    | otherwise = Left (formatApiError status (responseBody resp))
  where
    status = statusCode (responseStatus resp)

{- | The JSON of a successful answer. A page in front of the engine, a login for
one, answers a success too, and so may a proxy with nothing in it.
-}
jsonReply :: BL.ByteString -> Either String Value
jsonReply body = maybe (Left ("The answer is not JSON, so it is not an engine's" ++ bodyDetail (BL.take 200 body))) Right (decode body)

-- | Core HTTP request helper with error handling
apiRequest :: Manager -> RemoteConfig -> String -> String -> Maybe Value -> IO (Either String Value)
apiRequest mgr rc reqMethod path mBody = do
    let url = rcBaseUrl rc ++ path
    result <- try $ do
        req0 <- parseRequest url
        let req1 =
                req0
                    { Network.HTTP.Client.method = C8.pack reqMethod
                    , requestHeaders = authHeaders rc ++ contentHeaders ++ requestHeaders req0
                    }
            req2 = case mBody of
                Just body -> req1{requestBody = RequestBodyLBS (encode body)}
                Nothing -> req1
        httpLbs req2 mgr
    pure (rawOutcome rc result >>= jsonReply . responseBody)
  where
    contentHeaders = case mBody of
        Just _ -> [("Content-Type", "application/json")]
        Nothing -> []

-- | Whether a server answers at that address, be it to ask for a password, or why none does.
serverAnswers :: Manager -> RemoteConfig -> IO (Either String ())
serverAnswers mgr rc = bimap (formatHttpError (rcBaseUrl rc)) (const ()) <$> try (parseRequest (rcBaseUrl rc ++ "/api/v1/db") >>= (`httpNoBody` mgr))

-- | Format HTTP exceptions into user-friendly messages
formatHttpError :: String -> HttpException -> String
formatHttpError baseUrl (HttpExceptionRequest _ (ConnectionFailure _)) =
    "Cannot connect to Volca server at "
        ++ baseUrl
        ++ "\nStart it with: volca --config volca.toml server"
-- Over https the connection is the TLS library's, which throws its own refusals.
formatHttpError baseUrl (HttpExceptionRequest _ (InternalException reason)) =
    "Cannot reach Volca server at " ++ baseUrl ++ ": " ++ displayException reason
formatHttpError _ (HttpExceptionRequest _ content) =
    "HTTP error: " ++ show content
formatHttpError _ (InvalidUrlException url reason) =
    "Invalid URL '" ++ url ++ "': " ++ reason

-- | Format API error responses.
formatApiError :: Int -> BL.ByteString -> String
formatApiError 401 _ = "Authentication failed. Check --password or VOLCA_PASSWORD"
formatApiError 400 body = "Refused" ++ bodyDetail body
formatApiError 404 body = "Not found" ++ bodyDetail body
formatApiError status body = "Server error (HTTP " ++ show status ++ ")" ++ bodyDetail body

-- | The engine's refusals are plain sentences that name every fault; only a proxy's page is cut.
bodyDetail :: BL.ByteString -> String
bodyDetail body
    | T.null text = ""
    | "<" `T.isPrefixOf` T.stripStart text = ": " ++ T.unpack (T.take 200 text)
    | otherwise = ": " ++ T.unpack text
  where
    text :: Text
    text = T.decodeUtf8Lenient (BL.toStrict body)
