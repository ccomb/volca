{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE RecordWildCards #-}

module CLI.Parser where

import API.Types.Database (FlowsLike (..))
import CLI.Types
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Options.Applicative
import qualified Options.Applicative as OA
import Service.CompareVariants (askedFrom)
import Types (SpareChoice (..))
import Version (buildTarget, gitHash, gitTag, version)

-- ---------------------------------------------------------------------------
-- Option-builder helpers: collapses the @long/short/metavar/help@ boilerplate
-- around the four shapes (Text/Int option, Text/String positional arg).
-- ---------------------------------------------------------------------------

-- | @strOption@ with @long/metavar/help@, optionally a short alias.
strOpt :: String -> Maybe Char -> String -> String -> Parser String
strOpt l ms m h = strOption (long l <> maybe mempty short ms <> metavar m <> help h)

-- | @optional strOpt@ – most of the global / command parsers use this.
optStrOpt :: String -> Maybe Char -> String -> String -> Parser (Maybe String)
optStrOpt l ms m h = optional (strOpt l ms m h)

-- | Text variant: read as String then pack.
textOpt :: String -> Maybe Char -> String -> String -> Parser Text
textOpt l ms m h = T.pack <$> strOpt l ms m h

-- | @optional textOpt@.
optTextOpt :: String -> Maybe Char -> String -> String -> Parser (Maybe Text)
optTextOpt l ms m h = optional (textOpt l ms m h)

-- | @option auto@ for Int-shaped options (limit, offset, port, depth…).
intOpt :: String -> Maybe Char -> String -> String -> Parser Int
intOpt l ms m h = option auto (long l <> maybe mempty short ms <> metavar m <> help h)

-- | @optional intOpt@.
optIntOpt :: String -> Maybe Char -> String -> String -> Parser (Maybe Int)
optIntOpt l ms m h = optional (intOpt l ms m h)

-- | Positional @Text@ argument with metavar + help.
textArg :: String -> String -> Parser Text
textArg m h = T.pack <$> argument str (metavar m <> help h)

-- | Positional @String@ argument with metavar + help (for filenames).
strArg :: String -> String -> Parser String
strArg m h = argument str (metavar m <> help h)

{- | A subcommand that answers @--help@.

'OA.command' alone does not: a parser built without 'helper' does not know
the flag, so it rejects it and prints its usage to the error stream behind a
failing exit, where anything capturing a command's help sees nothing at all.
Declaring every subcommand through here is what keeps that from being one
more thing to remember.
-}
cmd :: String -> Parser a -> String -> Mod CommandFields a
cmd name parser desc = OA.command name (info (parser <**> helper) (progDesc desc))

{- | Main CLI parser combining global options and optional command
If no command is given, just load database and exit (useful for cache generation)
-}
cliParser :: Parser CLIConfig
cliParser = CLIConfig <$> globalOptionsParser <*> optional commandParser

-- | Global options parser (applied before commands)
globalOptionsParser :: Parser GlobalOptions
globalOptionsParser = do
    configFile <- optStrOpt "config" (Just 'c') "FILE" "TOML config file (server and stop run on built-in defaults without it; other commands require it)"
    dbName <- optTextOpt "db" Nothing "NAME" "Database name to query (from config file)"
    format <-
        optional $
            option
                outputFormatReader
                (long "format" <> metavar "FORMAT" <> help "Output format: json|csv|table|pretty (default depends on command)")
    jsonPath <- optTextOpt "jsonpath" Nothing "PATH" "Field holding the array to flatten for --format csv; only needed when a response carries several. Examples: 'results', 'activity.exchanges'"
    noCache <- switch (long "no-cache" <> help "Disable caching for testing and development")
    serverUrl <- optStrOpt "url" Nothing "URL" "Server URL for HTTP client mode (or set VOLCA_URL env var)"
    serverPassword <- optStrOpt "password" Nothing "PASSWORD" "Password for authentication (or set VOLCA_PASSWORD env var)"
    pure GlobalOptions{..}

-- | Output format reader for optparse-applicative
outputFormatReader :: ReadM OutputFormat
outputFormatReader = eitherReader $ \s ->
    case parseOutputFormat s of
        Just fmt -> Right fmt
        Nothing -> Left $ "Invalid format '" ++ s ++ "'. Valid formats: json, csv, table, pretty"

-- | Main command parser - all top-level for maximum discoverability
commandParser :: Parser Command
commandParser =
    subparser
        ( cmd "server" serverParser "Start API server"
            <> cmd "activity" activityParser "Get basic process information"
            <> cmd "inventory" inventoryParser "Get life cycle inventory for a process"
            <> cmd "tree" (Tree <$> processIdArg) "Show the processes upstream of a process as a tree"
            <> cmd "supply-chain" (SupplyChain <$> processIdArg <*> supplyChainOptionsParser) "List the processes upstream of a process"
            <> cmd "consumers" (Consumers <$> processIdArg <*> reachOptionsParser) "List the consumers of a process, the processes that use what it makes"
            <> cmd "contributing-flows" (Contributing ContributingFlows <$> processIdArg <*> contributionOptionsParser) "List the emissions and resources that make up a process's score for one impact category"
            <> cmd "contributing-activities" (Contributing ContributingActivities <$> processIdArg <*> contributionOptionsParser) "List the upstream processes that make up a process's score for one impact category"
            <> cmd "explain-cf" (ExplainCF <$> textArg "FLOW_ID" "UUID of a database flow" <*> oneMethodParser) "Explain how a database flow met, or missed, an impact category's characterization factor"
            <> cmd "path-to" (PathTo <$> processIdArg <*> fmap NamePart (textArg "NAME" "Part of the name of the upstream process to reach, case-blind")) "Show the shortest upstream path from a process to one whose name matches"
            <> cmd "flow" flowParser "Query flow information"
            <> cmd "activities" searchActivitiesParser "Search processes"
            <> cmd "flows" searchFlowsParser "Search flows"
            <> cmd "impacts" impactsParser "Compute impact assessment (LCIA) scores with a method collection or one impact category"
            <> cmd "debug-matrices" debugMatricesParser "Export targeted matrix slices for debugging"
            <> cmd "export-matrices" exportMatricesParser "Export matrices in universal format (Ecoinvent-compatible)"
            <> cmd "database" databaseParser "Manage databases (list, upload, delete)"
            <> cmd "method" methodParser "Manage method collections"
            <> cmd "methods" (pure Methods) "List the impact categories of the loaded method collections (flattened)"
            <> cmd "synonyms" (pure Synonyms) "List synonym sources"
            <> cmd "compartment-mappings" (pure CompartmentMappings) "List compartment mappings"
            <> cmd "units" (pure Units) "List unit definitions"
            <> cmd "flow-mapping" flowMappingParser "Analyze flow mapping coverage between an impact category and a database"
            <> cmd "quality-report" qualityReportParser "Report what is malformed in a database (--format csv for a spreadsheet)"
            <> cmd "computed-quality-report" computedQualityReportParser "Report what a loaded database computes, judged against its own norms"
            <> cmd "stop" (pure Stop) "Stop running server (uses --config or --url to find it)"
            <> cmd "repl" (pure Repl) "Interactive REPL over HTTP (connects to running server)"
        )
        <|> subparser
            ( cmd "dump-openapi" (pure (Dump DumpOpenApi)) "Dump OpenAPI spec as JSON to stdout"
                <> cmd "dump-mcp-tools" (pure (Dump DumpMcpTools)) "Dump MCP tool definitions as JSON to stdout"
                <> cmd "dump-config-schema" (pure (Dump DumpConfigSchema)) "Dump the configuration file's key names as JSON to stdout"
                <> cmd "dump-formula-language" (pure (Dump DumpFormulaLanguage)) "Dump the formula language's functions, operators and rules as JSON to stdout"
                <> internal
            )

-- | Database command parser with optional subcommand (defaults to list)
databaseParser :: Parser Command
databaseParser =
    Database . fromMaybe DbList
        <$> optional
            ( subparser
                ( cmd "list" (pure DbList) "List databases"
                    <> cmd "load" (DbLoad <$> textArg "DB" "Name of the configured database to load") "Load a configured database into memory"
                    <> cmd "unload" (DbUnload <$> textArg "DB" "Name of the loaded database to unload") "Unload a database from memory"
                    <> cmd "upload" (DbUpload <$> uploadArgsParser) "Upload a database from a local file"
                    <> cmd "delete" (DbDelete <$> deleteNameParser) "Delete a database"
                    <> cmd "delete-activities" (DbDeleteActivities <$> deleteActivitiesArgsParser) "Delete the whole filtered set of processes from a loaded database"
                    <> cmd "copy" copyArgsParser "Copy a loaded database under a new name"
                    <> cmd "relink" (DbRelinkMapping <$> relinkArgsParser) "Relink a database to a dependency using a supplier alias CSV (columns source and target: the old and the new supplier, by name or identity; optional locations and unit conversion)"
                    <> cmd "export" (DbExport <$> exportArgsParser) "Export a loaded database to a file"
                    <> cmd "create-activities" (DbCreateActivities <$> writeArgsParser) "Write new processes into a database from a JSON file"
                    <> cmd "replace-activity" (DbReplaceActivity <$> replaceArgsParser) "Rewrite one process of a database from a JSON file"
                    <> cmd "edit-exchanges" (DbEditExchanges <$> editArgsParser) "Change one process's inventory or texts from a JSON file, keeping its identity"
                    <> cmd "variants" (DbVariants <$> textArg "NAME" "Name of the loaded database" <*> some (textArg "PROCESS_ID..." ("The processes to put side by side, " <> show askedFrom <> " at least to be asked anything")) <*> optTextOpt "unit" Nothing "UNIT" "Unit of product to put the amounts per. By default, the one of the measure most of the processes share") "Put several processes side by side, and ask about the lines that do not keep the proportion they have in all the others"
                    <> cmd "recipes" recipesParser "Read, try or write the process model of a database, the recipes and tables it computes processes from, as files of a folder"
                )
            )

recipesParser :: Parser DatabaseAction
recipesParser =
    subparser
        ( cmd "get" (DbRecipesGet <$> folderArgs "Folder to write the files in, made if it is not there" <*> flag KeepDiffering ReplaceDiffering (long "force" <> help "Replace a file of the folder that says something else")) "Write the files of the model in a folder"
            <> cmd "lines" (DbRecipesLines <$> textArg "NAME" "Name of the loaded database" <*> textArg "PROCESS_ID" "A process that the model computes") "Say where the numbers of a process come from: each line of its recipe, with its formula and the cells it read"
            <> cmd "try" (DbRecipesTry <$> folderArgs "Folder whose .csv and .toml files are tried" <*> movedIds <*> textOpt "method" (Just 'm') "COLLECTION" "Method collection to score with") "Score what sending the files of a folder would change, before and after, and write nothing"
            <> cmd "write" (DbRecipesWrite <$> folderArgs "Folder whose .csv and .toml files are sent" <*> movedIds <*> optTextOpt "note" Nothing "TEXT" "Why, in a sentence, kept in the database's history") "Send the files of a folder, and compute the processes again. A file of the model that is not in the folder stays"
        )
  where
    folderArgs :: String -> Parser DbFolder
    folderArgs what = DbFolder <$> textArg "NAME" "Name of the loaded database" <*> strArg "FOLDER" what

    movedIds :: Parser MovedIds
    movedIds =
        MovedIds
            <$> many (textOpt "take-over" Nothing "PROCESS_ID" "A process written by hand that the model makes from now on: it keeps its identifier and what buys it. Repeat it for several")
            <*> many (textOpt "keep" Nothing "PROCESS_ID" "A process the model makes no more after this, to leave there as one written by hand, with the numbers it has now. Repeat it for several")

-- | Copy arguments parser (positional SRC and NEW_NAME)
copyArgsParser :: Parser DatabaseAction
copyArgsParser =
    DbCopy
        <$> textArg "SRC" "Name of the loaded database to copy"
        <*> textArg "NEW_NAME" "Name for the copy"

{- | Relink-with-mapping parser: positional DB, @--to@ dependency, @--mapping@
CSV path. Mirrors @db relink <db> --to <depDb> --mapping <csv>@.
-}
relinkArgsParser :: Parser DbRelinkArgs
relinkArgsParser =
    DbRelinkArgs
        <$> textArg "DB" "Name of the loaded database to relink"
        <*> textOpt "to" Nothing "DEP_DB" "Dependency database to link against"
        <*> strOpt "mapping" Nothing "CSV" "Path to the supplier alias CSV (columns source and target: the old and the new supplier, by name or identity; optional locations and unit conversion)"

{- | Export parser: positional DB, @--format@ keyword, @--out@ file path,
optional @--without-metadata@ and @--flows-like@. Mirrors
@db export <db> --format <fmt> --out <file>@.
-}
exportArgsParser :: Parser DbExportArgs
exportArgsParser =
    DbExportArgs
        <$> textArg "DB" "Name of the loaded database to export"
        <*> textOpt "format" Nothing "FMT" "Target format: simapro|ecospold1|ecospold2|ilcd|brightway|openlca"
        <*> strOpt "out" Nothing "FILE" "Output file path: a zip holding the export and its metadata, or the file alone with --without-metadata"
        <*> flag True False (long "without-metadata" <> help "The file alone, without its licence, the releases it links to, its notes and the page that describes it")
        <*> many (option flowsLikeReader (long "flows-like" <> metavar "TARGET" <> help "Write the emissions and resources under the names of flow-list:NAME (a list the configuration names), database:NAME or method-collection:NAME. Given several times, the targets are asked in order: a flow takes the first that gives it exactly one candidate. The output is then a zip holding the export and FLOW-RENAMING.csv, the report on every flow (or the ro-crate package holding both)"))

-- | A target written @kind:NAME@, as @--flows-like@ takes it.
flowsLikeReader :: ReadM FlowsLike
flowsLikeReader = eitherReader $ \s -> case break (== ':') s of
    ("flow-list", ':' : name) | not (null name) -> Right (LikeFlowList (T.pack name))
    ("database", ':' : name) | not (null name) -> Right (LikeDatabase (T.pack name))
    ("method-collection", ':' : name) | not (null name) -> Right (LikeMethodCollection (T.pack name))
    _ -> Left ("expected flow-list:NAME, database:NAME or method-collection:NAME, not " <> s)

{- | Authoring parser: positional DB plus @--from@, the JSON file holding the
activities. The file is the same document the HTTP endpoint accepts
(@{"activities": [...]}@), so one description works over either transport.
-}
writeArgsParser :: Parser DbWriteArgs
writeArgsParser =
    DbWriteArgs
        <$> textArg "DB" "Name of the loaded database to write to"
        <*> strOpt "from" Nothing "FILE" "JSON file holding the processes to write"

{- | Replace parser: as 'writeArgsParser', plus the identity being rewritten.
The file holds one activity rather than a batch.
-}
replaceArgsParser :: Parser DbActivityArgs
replaceArgsParser =
    DbActivityArgs
        <$> textArg "DB" "Name of the loaded database holding the process"
        <*> textOpt "process-id" Nothing "PID" "Identity of the process to rewrite (activityUUID_productUUID)"
        <*> strOpt "from" Nothing "FILE" "JSON file holding the process"

{- | Exchange-edit parser: the activity addressed, and the file stating what
changes about its inventory. This one reaches activities a rewrite cannot –
the ones a database file brought in, whose identity no description mints.
-}
editArgsParser :: Parser DbActivityArgs
editArgsParser =
    DbActivityArgs
        <$> textArg "DB" "Name of the loaded database holding the process"
        <*> textOpt "process-id" Nothing "PID" "Identity of the process to edit (activityUUID_productUUID)"
        <*> strOpt "from" Nothing "FILE" "JSON file holding the edits (remove, setAmounts, addInputs, addBiosphere, addWasteOutputs)"

{- | Method-export parser: positional collection name, @--format@ keyword,
@--out@ file path. Mirrors @method export <name> --format <fmt> --out <file>@.
-}
mcExportArgsParser :: Parser McExportArgs
mcExportArgsParser =
    McExportArgs
        <$> textArg "NAME" "Name of the loaded method collection to export"
        <*> textOpt "format" Nothing "FMT" "Target format: simapro|csv|openlca|ilcd"
        <*> strOpt "out" Nothing "FILE" "Output file path"

{- | Delete-by-selection parser: positional DB plus filter options. @--keep@ and
@--add@ may be repeated; they spare or add individual ProcessIds.
-}
deleteActivitiesArgsParser :: Parser DbDeleteArgs
deleteActivitiesArgsParser =
    DbDeleteArgs
        <$> textArg "DB" "Name of the loaded database to edit"
        <*> optional (filterOpt "name" "NAME" "Filter by activity name")
        <*> optional (filterOpt "location" "GEO" "Filter by location")
        <*> optional (filterOpt "product" "PRODUCT" "Filter by reference product name")
        <*> optional
            ( ClassFilter
                <$> filterOpt "class-system" "SYSTEM" "Classification system to filter on, with --class-value"
                <*> filterOpt "class-value" "VALUE" "Classification value to filter on, with --class-system"
            )
        <*> switch (long "exact" <> help "Exact (case-insensitive) name match instead of token-contains")
        <*> many (textOpt "keep" Nothing "PID" "Process id to spare from deletion, or every product of the whole process named by its activity id alone (repeatable)")
        <*> many (textOpt "add" Nothing "PID" "Process id to add to deletion, or every product of the whole process named by its activity id alone (repeatable)")
        <*> many (textOpt "id" Nothing "PID" "Delete exactly this process id, or every product of the whole process named by its activity id alone (repeatable, excludes the filter options)")
        <*> many (textOpt "exclude-name" Nothing "NAME" "Leave out the processes this name finds (repeatable)")
        <*> many (textOpt "exclude-location" Nothing "GEO" "Leave out the processes at this location (repeatable)")
        <*> ( flag' SpareSuppliers (long "spare-suppliers" <> help "Keep every matched process the remaining ones still use, however far upstream")
                <|> flag' CutSuppliers (long "cut-suppliers" <> help "Delete every matched process, even one the remaining ones use")
            )
        <*> switch (long "dry-run" <> help "Say what would be deleted and what would be spared, and change nothing")
  where
    -- A blank one filters nothing: an unset shell variable would widen the delete.
    filterOpt :: String -> String -> String -> Parser Text
    filterOpt name meta what = option (eitherReader (stated . T.pack)) (long name <> metavar meta <> help what)
    stated :: Text -> Either String Text
    stated text
        | T.null (T.strip text) = Left "a blank filter would match every process"
        | otherwise = Right text

-- | Method command parser with optional subcommand (defaults to list)
methodParser :: Parser Command
methodParser =
    Method . fromMaybe McList
        <$> optional
            ( subparser
                ( cmd "list" (pure McList) "List method collections"
                    <> cmd "upload" (McUpload <$> uploadArgsParser) "Upload a method collection from a local file"
                    <> cmd "delete" (McDelete <$> deleteNameParser) "Delete a method collection"
                    <> cmd "export" (McExport <$> mcExportArgsParser) "Export a loaded method collection to a file (SimaPro CSV, columnar CSV, openLCA JSON-LD, or ILCD method package)"
                )
            )

-- | Shared upload arguments parser (positional FILE, --name, --description)
uploadArgsParser :: Parser UploadArgs
uploadArgsParser = do
    uaFile <- strArg "FILE" "Archive or data file to upload (ZIP, 7z, tar.gz, tar.xz, XML, SPOLD, CSV)"
    uaName <- textOpt "name" (Just 'n') "NAME" "Display name (required)"
    uaDescription <- optTextOpt "description" Nothing "TEXT" "Optional description"
    pure UploadArgs{..}

-- | Delete name parser (positional NAME)
deleteNameParser :: Parser Text
deleteNameParser = textArg "NAME" "Name of the resource to delete"

-- | Server command parser
serverParser :: Parser Command
serverParser = Server <$> serverOptionsParser

serverOptionsParser :: Parser ServerOptions
serverOptionsParser = do
    serverPort <- optIntOpt "port" (Just 'p') "PORT" "Server port (0=OS-assigned, binds loopback only; overrides [server].port; default: 8080)"
    serverLoadDbs <-
        optional $
            option dbListReader (long "load" <> metavar "DB1,DB2,..." <> help "Comma-separated list of databases to load at startup (overrides config load=true)")
    serverDesktopMode <- switch (long "desktop" <> help "Desktop mode: print VOLCA_PORT=N on startup for launcher integration")
    serverStaticDir <- optStrOpt "static-dir" Nothing "PATH" "Override default static file directory (default: web/dist)"
    serverIdleTimeout <- option auto (long "idle-timeout" <> value 0 <> metavar "SECONDS" <> help "Shutdown after N seconds of inactivity (0=disabled, default: 0)")
    serverTreeDepth <- option auto (long "tree-depth" <> value 2 <> metavar "DEPTH" <> help "Default max depth for the /tree endpoint (default: 2)")
    pure ServerOptions{..}

-- | Reader for comma-separated list of database names
dbListReader :: ReadM [Text]
dbListReader = T.splitOn (T.pack ",") . T.pack <$> str

-- | Activity command parser (basic info only now)
activityParser :: Parser Command
activityParser = do
    uuid <- argument textReader (metavar "PROCESS_ID" <> help "ProcessId (activity_uuid_product_uuid format)")
    pure $ Activity uuid

-- | Inventory command parser (now top-level)
inventoryParser :: Parser Command
inventoryParser = do
    uuid <- argument textReader (metavar "PROCESS_ID" <> help "ProcessId (activity_uuid_product_uuid format) for inventory computation")
    pure $ Inventory uuid

-- | Flow command parser
flowParser :: Parser Command
flowParser = do
    flowId <- argument textReader (metavar "FLOW_ID" <> help "Flow ID")
    subCmd <- optional flowSubCommandParser
    pure $ Flow flowId subCmd

-- | Flow sub-command parser
flowSubCommandParser :: Parser FlowSubCommand
flowSubCommandParser =
    subparser
        (cmd "activities" (pure FlowActivities) "List processes using this flow")

-- | Search activities parser (now top-level)
searchActivitiesParser :: Parser Command
searchActivitiesParser = do
    searchName <- optTextOpt "name" Nothing "TERM" "Search by activity name"
    searchGeo <- optTextOpt "geo" Nothing "LOCATION" "Filter by geography: that location, then every location inside it ('RER' also finds 'FR')"
    searchProduct <- optTextOpt "product" Nothing "PRODUCT" "Filter by reference product"
    searchLimit <- optIntOpt "limit" Nothing "N" "Limit number of results (max 1000, default 50)"
    searchOffset <- optIntOpt "offset" Nothing "N" "Offset for pagination (default 0)"
    pure $ SearchActivities SearchActivitiesOptions{..}

processIdArg :: Parser Text
processIdArg = textArg "PROCESS_ID" "ProcessId (activity_uuid_product_uuid format)"

-- | The filters @supply-chain@ and @consumers@ share.
reachOptionsParser :: Parser ReachOptions
reachOptionsParser = do
    reachName <- optTextOpt "name" Nothing "TERM" "Keep processes whose name contains this, case-blind"
    reachLocation <- optTextOpt "geo" Nothing "LOCATION" "Keep processes at this location, or at a location inside it"
    reachProduct <- optTextOpt "product" Nothing "PRODUCT" "Keep processes whose product name contains this, case-blind"
    reachMaxDepth <- optIntOpt "max-depth" Nothing "N" "Go at most N links away (1 = direct neighbours only)"
    reachLimit <- optIntOpt "limit" Nothing "N" "List at most N processes"
    reachOffset <- optIntOpt "offset" Nothing "N" "Skip the first N processes"
    pure ReachOptions{..}

supplyChainOptionsParser :: Parser SupplyChainOptions
supplyChainOptionsParser = do
    scReach <- reachOptionsParser
    scMinQuantity <- optional (option auto (long "min-quantity" <> metavar "AMOUNT" <> help "Keep processes whose amount, per unit of the reference product, is above AMOUNT"))
    pure SupplyChainOptions{..}

-- | Search flows parser (now top-level)
searchFlowsParser :: Parser Command
searchFlowsParser = do
    searchQuery <- optTextOpt "query" (Just 'q') "TERM" "Search term for flow names and synonyms"
    searchLang <- optTextOpt "lang" Nothing "LANG" "Language for synonym search"
    searchFlowsLimit <- optIntOpt "limit" Nothing "N" "Limit number of results"
    searchFlowsOffset <- optIntOpt "offset" Nothing "N" "Offset for pagination"
    pure $ SearchFlows SearchFlowsOptions{..}

-- | Impacts (LCIA) command parser
impactsParser :: Parser Command
impactsParser =
    Impacts
        <$> argument textReader (metavar "PROCESS_ID" <> help "ProcessId (activity_uuid_product_uuid format) for impact assessment")
        <*> lciaOptionsParser

-- | LCIA options parser
lciaOptionsParser :: Parser LCIAOptions
lciaOptionsParser =
    LCIAOptions
        <$> textOpt "method" (Just 'm') "NAME" "A loaded impact category, by UUID or name, or a method collection name to score every impact category in it"
        <*> collectionOpt

-- | One method, never a collection: a breakdown is of one score.
oneMethodParser :: Parser LCIAOptions
oneMethodParser =
    LCIAOptions
        <$> textOpt "method" (Just 'm') "IMPACT_CATEGORY" "A loaded impact category, by UUID or name"
        <*> collectionOpt

collectionOpt :: Parser (Maybe Text)
collectionOpt = optTextOpt "collection" Nothing "NAME" "Look for the impact category in this method collection only, when several carry it"

contributionOptionsParser :: Parser ContributionOptions
contributionOptionsParser = do
    contribMethod <- oneMethodParser
    contribLimit <- optIntOpt "limit" Nothing "N" "List at most N contributors"
    contribLongTerm <- flag IncludeLongTerm ExcludeLongTerm (long "exclude-long-term" <> help "Leave long-term emissions out of the score")
    pure ContributionOptions{..}

-- | Debug matrices command parser
debugMatricesParser :: Parser Command
debugMatricesParser =
    DebugMatrices
        <$> argument textReader (metavar "PROCESS_ID" <> help "ProcessId (activity_uuid_product_uuid format) for matrix debugging")
        <*> debugMatricesOptionsParser

-- | Debug matrices options parser
debugMatricesOptionsParser :: Parser DebugMatricesOptions
debugMatricesOptionsParser = do
    debugOutput <- strOpt "output" (Just 'o') "FILE" "Base filename for debug output (will generate _supply_chain.csv and _biosphere_matrix.csv)"
    debugFlowFilter <- optTextOpt "flow-filter" Nothing "FLOW" "Filter to one emission or resource flow (e.g., 'Sulphur dioxide')"
    pure DebugMatricesOptions{..}

-- | Export matrices parser
exportMatricesParser :: Parser Command
exportMatricesParser = ExportMatrices <$> strArg "OUTPUT_DIR" "Output directory for matrix export"

{- | Flow mapping command parser (renamed from 'mapping' to disambiguate
from compartment-mapping and similar resources).
-}
flowMappingParser :: Parser Command
flowMappingParser = do
    methodId <- argument textReader (metavar "IMPACT_CATEGORY_UUID" <> help "UUID of the impact category")
    view <-
        flag' MatchedFlows (long "matched" <> help "List the database flows a factor reaches, with that factor and how it matched")
            <|> flag' UncharacterizedFlows (long "uncharacterized" <> help "List the database flows no factor reaches")
            <|> pure MappingSummary
    collection <- collectionOpt
    pure $ FlowMapping MappingOptions{mappingMethodId = methodId, mappingView = view, mappingCollection = collection}

{- | Quality report parsers. Both read the database from the global @--db@,
like every other command that queries one, and both answer CSV under
@--format csv@ - the file the web UI downloads, byte for byte.
-}
qualityReportParser :: Parser Command
qualityReportParser =
    QualityReport <$> optIntOpt "limit" Nothing "N" "Keep at most N findings per check (worst first, default: all)"

computedQualityReportParser :: Parser Command
computedQualityReportParser = do
    cqoCollection <- optTextOpt "collection" Nothing "NAME" "Method collection to score against (default: the only one loaded)"
    cqoLimit <- optIntOpt "limit" Nothing "N" "Keep at most N findings per check (worst first, default: all)"
    pure $ ComputedQualityReport ComputedQualityOptions{..}

-- | Text reader for UUID arguments
textReader :: ReadM Text
textReader = T.pack <$> str

-- | Parser info for the complete CLI
versionOption :: Parser (a -> a)
versionOption =
    infoOption
        versionString
        (long "version" <> help "Show version information")
  where
    versionString =
        "volca "
            <> version
            <> " ("
            <> gitHash
            <> (if null gitTag then "" else ", " <> gitTag)
            <> ", "
            <> buildTarget
            <> ")"

cliParserInfo :: ParserInfo CLIConfig
cliParserInfo =
    info
        (cliParser <**> versionOption <**> helper)
        ( fullDesc
            <> progDesc "Volca - Life Cycle Assessment computation engine"
            <> header "volca - Command-line interface for Volca"
            <> footer
                "Examples:\n\
                \  volca --config volca.toml server --port 8080         # Start server\n\
                \  volca --config volca.toml --db ecoinvent activities --name electricity\n\
                \  volca --config volca.toml --db ecoinvent activity UUID\n\
                \  volca --config volca.toml --db ecoinvent inventory UUID\n\
                \  volca --config volca.toml --db ecoinvent impacts UUID --method \"Climate change\"\n\
                \  volca --config volca.toml database                   # List databases\n\
                \  volca --config volca.toml database upload mydb.7z --name \"My DB\"\n\
                \  volca --config volca.toml method upload pef.zip --name \"PEF\"\n\
                \  volca --config volca.toml repl                       # Interactive mode"
        )
