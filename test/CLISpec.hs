{-# LANGUAGE OverloadedStrings #-}

module CLISpec (spec) where

import Options.Applicative (
    ParserResult (..),
    defaultPrefs,
    execParserPure,
    renderFailure,
 )
import System.Exit (ExitCode (..))
import Test.Hspec

import API.Types.Database (FlowsLike (..))
import API.Types.Recipes (RecipesTryRequest (..), RecipesWriteRequest (..))
import CLI.Client (ClientEnv (..), ExportAsk (..), FullReport (..), ImpactTarget (..), MethodRow (..), RemoteConfig (..), apiGet, buildQuery, contributionPath, dbPath, exportAsk, exportWarnings, jsonReply, movedFields, newClientManager, remoteConfig, requireWire, resolveImpactTarget)
import CLI.Command (missingDatabase)
import CLI.Parser (cliParserInfo)
import CLI.Types
import Config (Config (..), ServerConfig (..), defaultConfig)
import Data.Aeson (eitherDecode, encode, object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Either (fromLeft, isLeft, isRight)
import qualified Data.Text as T
import Database.Edit (SpareChoice (..))
import Database.ExportNote (reportPointer)

-- Parse argv and return either the parsed config (Right) or the failure summary (Left).
runParse :: [String] -> Either String CLIConfig
runParse argv =
    case execParserPure defaultPrefs cliParserInfo argv of
        Success cfg -> Right cfg
        Failure f -> Left (fst (renderFailure f "volca"))
        CompletionInvoked _ -> Left "completion-invoked"

-- Convenience: extract the Command from a successful parse (or fail loudly).
parseCmd :: [String] -> IO Command
parseCmd argv = case runParse argv of
    Right cfg -> case command cfg of
        Just c -> pure c
        Nothing -> expectationFailure "Expected a command, got Nothing" >> error "unreachable"
    Left err -> expectationFailure ("Parse failed: " <> err) >> error "unreachable"

spec :: Spec
spec = do
    describe "--help on every subcommand" $ do
        -- A parser built without `helper` does not know --help, so it rejects
        -- it: usage on the error stream, non-zero exit, nothing for whoever
        -- was capturing the help. That is invisible from the terminal, where
        -- the usage still appears, which is how four documentation files came
        -- to be committed empty. So it is asked of every subcommand here.
        let answersHelp argv = case execParserPure defaultPrefs cliParserInfo (argv <> ["--help"]) of
                Failure f -> snd (renderFailure f "volca") == ExitSuccess
                Success _ -> False
                CompletionInvoked _ -> False
            subcommands =
                [ ["server"]
                , ["activity", "x"]
                , ["inventory", "x"]
                , ["tree", "x"]
                , ["supply-chain", "x"]
                , ["consumers", "x"]
                , ["path-to", "x", "y"]
                , ["contributing-flows", "x"]
                , ["contributing-activities", "x"]
                , ["explain-cf", "x"]
                , ["flow", "x"]
                , ["flow", "x", "activities"]
                , ["activities"]
                , ["flows"]
                , ["impacts", "x"]
                , ["debug-matrices"]
                , ["export-matrices"]
                , ["database"]
                , ["database", "list"]
                , ["database", "load", "x"]
                , ["database", "unload", "x"]
                , ["database", "upload", "f"]
                , ["database", "delete", "x"]
                , ["database", "delete-activities"]
                , ["database", "copy", "x"]
                , ["database", "relink", "x"]
                , ["database", "export", "x"]
                , ["database", "create-activities", "x"]
                , ["database", "replace-activity", "x"]
                , ["database", "edit-exchanges", "x"]
                , ["database", "recipes", "get", "x", "folder"]
                , ["database", "recipes", "write", "x", "folder"]
                , ["method"]
                , ["method", "list"]
                , ["method", "upload", "f"]
                , ["method", "delete", "x"]
                , ["method", "export", "x"]
                , ["methods"]
                , ["synonyms"]
                , ["compartment-mappings"]
                , ["units"]
                , ["flow-mapping"]
                , ["stop"]
                , ["repl"]
                , ["dump-openapi"]
                , ["dump-mcp-tools"]
                , ["dump-config-schema"]
                , ["dump-formula-language"]
                ]
        mapM_
            (\argv -> it (unwords argv <> " --help describes itself") $ answersHelp argv `shouldBe` True)
            subcommands

    describe "CLI.Types.parseOutputFormat" $ do
        let cases =
                [ ("json", Just JSON)
                , ("csv", Just CSV)
                , ("table", Just Table)
                , ("pretty", Just Pretty)
                , ("JSON", Just JSON) -- case-insensitive
                , ("Csv", Just CSV)
                , ("PRETTY", Just Pretty)
                , ("xml", Nothing) -- unknown format
                , ("", Nothing) -- empty string
                ]
        mapM_
            ( \(input, expected) ->
                it ("parses " <> show input <> " → " <> show expected) $
                    parseOutputFormat input `shouldBe` expected
            )
            cases

    describe "global options" $ do
        it "parses --config FILE" $ do
            case runParse ["--config", "volca.toml", "methods"] of
                Right cfg -> configFile (globalOptions cfg) `shouldBe` Just "volca.toml"
                Left err -> expectationFailure err

        it "parses --db NAME" $ do
            case runParse ["--db", "ecoinvent", "methods"] of
                Right cfg -> dbName (globalOptions cfg) `shouldBe` Just "ecoinvent"
                Left err -> expectationFailure err

        it "refuses --methods, which nothing read" $
            runParse ["--methods", "/m", "methods"] `shouldSatisfy` isLeft

        it "tells a database that is not loaded from one the configuration does not name" $ do
            missingDatabase "bakery" True [] `shouldBe` "Database 'bakery' is not loaded. None is loaded."
            missingDatabase "bakry" False ["bakery", "grid"] `shouldBe` "Database 'bakry' not found. Loaded: bakery, grid"

        it "parses --format pretty" $ do
            case runParse ["--format", "pretty", "methods"] of
                Right cfg -> format (globalOptions cfg) `shouldBe` Just Pretty
                Left err -> expectationFailure err

        it "rejects an unknown --format value with a non-zero exit" $ do
            case runParse ["--format", "yaml", "methods"] of
                Left _ -> pure ()
                Right _ -> expectationFailure "Expected parse failure on --format yaml"

        it "defaults noCache to False when --no-cache is absent" $ do
            case runParse ["methods"] of
                Right cfg -> noCache (globalOptions cfg) `shouldBe` False
                Left err -> expectationFailure err

        it "sets noCache to True when --no-cache is given" $ do
            case runParse ["--no-cache", "methods"] of
                Right cfg -> noCache (globalOptions cfg) `shouldBe` True
                Left err -> expectationFailure err

    describe "no command → load-only mode" $ do
        it "accepts an invocation with only global options" $ do
            case runParse ["--config", "volca.toml"] of
                Right cfg -> command cfg `shouldBe` Nothing
                Left err -> expectationFailure err

    describe "listing commands" $ do
        let listingCases =
                [ (["methods"], Methods)
                , (["synonyms"], Synonyms)
                , (["compartment-mappings"], CompartmentMappings)
                , (["units"], Units)
                , (["stop"], Stop)
                , (["repl"], Repl)
                ]
        mapM_
            ( \(argv, expected) ->
                it ("parses `" <> unwords argv <> "` → " <> show expected) $ do
                    cmd <- parseCmd argv
                    cmd `shouldBe` expected
            )
            listingCases

    describe "resource subcommands" $ do
        it "parses `database` with no subcommand → DbList" $ do
            cmd <- parseCmd ["database"]
            cmd `shouldBe` Database DbList

        it "reads the target of `database export --flows-like` as kind:NAME, the name keeping any colon" $ do
            let target t = case runParse ["database", "export", "x", "--format", "simapro", "--out", "x.zip", "--flows-like", t] of
                    Right CLIConfig{command = Just (Database (DbExport args))} -> Right (deaFlowsLike args)
                    other -> Left (fromLeft "another command" other)
            map target ["flow-list:reader", "database:agb:3.2", "method-collection:EF"]
                `shouldBe` map (Right . pure) [LikeFlowList "reader", LikeDatabase "agb:3.2", LikeMethodCollection "EF"]
            map (isLeft . target) ["flow-list:", "list:reader", "reader"] `shouldBe` [True, True, True]

        it "keeps the targets of a repeated `--flows-like` in the order given" $
            ( case runParse ["database", "export", "x", "--format", "simapro", "--out", "x.zip", "--flows-like", "method-collection:EF", "--flows-like", "flow-list:reader"] of
                Right CLIConfig{command = Just (Database (DbExport args))} -> deaFlowsLike args
                _ -> []
            )
                `shouldBe` [LikeMethodCollection "EF", LikeFlowList "reader"]

        it "parses `database list`" $ do
            cmd <- parseCmd ["database", "list"]
            cmd `shouldBe` Database DbList

        it "parses `database delete NAME`" $ do
            cmd <- parseCmd ["database", "delete", "ecoinvent"]
            cmd `shouldBe` Database (DbDelete "ecoinvent")

        it "parses `database edit-exchanges DB --process-id PID --from FILE`" $ do
            cmd <- parseCmd ["database", "edit-exchanges", "mine", "--process-id", "a_b", "--from", "edits.json"]
            cmd `shouldBe` Database (DbEditExchanges (DbActivityArgs "mine" "a_b" "edits.json"))

        it "names the processes that change sides as the engine reads them, in a write and in a trial" $ do
            let said = "files" .= object ["place.csv" .= ("place\nIN\n" :: T.Text)] : movedFields (MovedIds ["a_b"] ["c_d"])
            fmap (\sent -> (rwqTakeOver sent, rwqKeep sent)) (eitherDecode (encode (object said))) `shouldBe` Right (Just ["a_b"], Just ["c_d"])
            fmap (\sent -> (rtqTakeOver sent, rtqKeep sent)) (eitherDecode (encode (object (("collection" .= ("EF 3.1" :: T.Text)) : said)))) `shouldBe` Right (Just ["a_b"], Just ["c_d"])

        it "parses `database variants NAME PROCESS_ID... [--unit UNIT]`" $ do
            parseCmd ["database", "variants", "mydb", "a_b", "c_d"] `shouldReturn` Database (DbVariants "mydb" ["a_b", "c_d"] Nothing)
            parseCmd ["database", "variants", "mydb", "a_b", "--unit", "kg"] `shouldReturn` Database (DbVariants "mydb" ["a_b"] (Just "kg"))

        it "parses `database recipes lines NAME PROCESS_ID`" $
            parseCmd ["database", "recipes", "lines", "mydb", "a_b"] `shouldReturn` Database (DbRecipesLines "mydb" "a_b")

        it "parses `database recipes get NAME FOLDER`, which writes over nothing unless forced" $ do
            parseCmd ["database", "recipes", "get", "mydb", "here"] `shouldReturn` Database (DbRecipesGet (DbFolder "mydb" "here") KeepDiffering)
            parseCmd ["database", "recipes", "get", "mydb", "here", "--force"] `shouldReturn` Database (DbRecipesGet (DbFolder "mydb" "here") ReplaceDiffering)

        it "parses `database recipes try NAME FOLDER --method COLLECTION`" $
            parseCmd ["database", "recipes", "try", "mydb", "here", "--method", "EF 3.1"] `shouldReturn` Database (DbRecipesTry (DbFolder "mydb" "here") (MovedIds [] []) "EF 3.1")

        it "parses `database recipes write NAME FOLDER [--note WHY]`" $ do
            parseCmd ["database", "recipes", "write", "mydb", "here"] `shouldReturn` Database (DbRecipesWrite (DbFolder "mydb" "here") (MovedIds [] []) Nothing)
            parseCmd ["database", "recipes", "write", "mydb", "here", "--note", "survey 2026"] `shouldReturn` Database (DbRecipesWrite (DbFolder "mydb" "here") (MovedIds [] []) (Just "survey 2026"))
        it "parses the processes that change sides, as many as named" $ do
            parseCmd ["database", "recipes", "write", "mydb", "here", "--take-over", "a_b", "--take-over", "c_d", "--keep", "e_f"] `shouldReturn` Database (DbRecipesWrite (DbFolder "mydb" "here") (MovedIds ["a_b", "c_d"] ["e_f"]) Nothing)
            parseCmd ["database", "recipes", "try", "mydb", "here", "--keep", "e_f", "--method", "EF 3.1"] `shouldReturn` Database (DbRecipesTry (DbFolder "mydb" "here") (MovedIds [] ["e_f"]) "EF 3.1")

        it "parses `database upload FILE --name NAME`" $ do
            cmd <- parseCmd ["database", "upload", "db.7z", "--name", "My DB"]
            case cmd of
                Database (DbUpload args) -> do
                    uaFile args `shouldBe` "db.7z"
                    uaName args `shouldBe` "My DB"
                    uaDescription args `shouldBe` Nothing
                _ -> expectationFailure ("Unexpected command: " <> show cmd)

        it "parses `database upload FILE --name N --description D`" $ do
            cmd <- parseCmd ["database", "upload", "db.7z", "--name", "N", "--description", "D"]
            case cmd of
                Database (DbUpload args) -> uaDescription args `shouldBe` Just "D"
                _ -> expectationFailure ("Unexpected command: " <> show cmd)

        it "parses `method` with no subcommand → McList" $ do
            cmd <- parseCmd ["method"]
            cmd `shouldBe` Method McList

    describe "server command" $ do
        it "parses `server` with defaults" $ do
            cmd <- parseCmd ["server"]
            case cmd of
                Server opts -> do
                    serverPort opts `shouldBe` Nothing
                    serverIdleTimeout opts `shouldBe` 0
                    serverTreeDepth opts `shouldBe` 2
                    serverDesktopMode opts `shouldBe` False
                _ -> expectationFailure "Expected Server command"

        it "parses `server --port 9000 --idle-timeout 600 --tree-depth 5 --desktop`" $ do
            cmd <- parseCmd ["server", "--port", "9000", "--idle-timeout", "600", "--tree-depth", "5", "--desktop"]
            case cmd of
                Server opts -> do
                    serverPort opts `shouldBe` Just 9000
                    serverIdleTimeout opts `shouldBe` 600
                    serverTreeDepth opts `shouldBe` 5
                    serverDesktopMode opts `shouldBe` True
                _ -> expectationFailure "Expected Server command"

        it "parses `server --load db1,db2,db3` as a list" $ do
            cmd <- parseCmd ["server", "--load", "db1,db2,db3"]
            case cmd of
                Server opts -> serverLoadDbs opts `shouldBe` Just ["db1", "db2", "db3"]
                _ -> expectationFailure "Expected Server command"

    describe "resource queries" $ do
        it "parses `activity UUID`" $ do
            cmd <- parseCmd ["activity", "abc-123"]
            cmd `shouldBe` Activity "abc-123"

        it "parses `inventory UUID`" $ do
            cmd <- parseCmd ["inventory", "abc-123"]
            cmd `shouldBe` Inventory "abc-123"

        it "parses `flow FLOW_ID activities`" $ do
            cmd <- parseCmd ["flow", "flow-1", "activities"]
            cmd `shouldBe` Flow "flow-1" (Just FlowActivities)

        it "parses `impacts UUID --method MID`" $ do
            cmd <- parseCmd ["impacts", "abc-123", "--method", "method-uuid"]
            case cmd of
                Impacts uuid opts -> do
                    uuid `shouldBe` "abc-123"
                    lciaMethod opts `shouldBe` "method-uuid"
                _ -> expectationFailure ("Unexpected command: " <> show cmd)

        it "parses `supply-chain` with its filters and threshold" $ do
            cmd <- parseCmd ["supply-chain", "p", "--geo", "FR", "--max-depth", "2", "--min-quantity", "0.5"]
            cmd
                `shouldBe` SupplyChain
                    "p"
                    SupplyChainOptions
                        { scReach = ReachOptions Nothing (Just "FR") Nothing (Just 2) Nothing Nothing
                        , scMinQuantity = Just 0.5
                        }

        it "parses `consumers` and refuses a threshold it has no use for" $ do
            cmd <- parseCmd ["consumers", "p", "--name", "tomato"]
            cmd `shouldBe` Consumers "p" (ReachOptions (Just "tomato") Nothing Nothing Nothing Nothing Nothing)
            runParse ["consumers", "p", "--min-quantity", "1"] `shouldSatisfy` isLeft

        it "parses `contributing-flows` and asks for the method's breakdown" $ do
            cmd <- parseCmd ["contributing-flows", "p", "--method", "Climate change", "--limit", "3", "--exclude-long-term"]
            let opts = ContributionOptions (LCIAOptions "Climate change" Nothing) (Just 3) ExcludeLongTerm
            cmd `shouldBe` Contributing ContributingFlows "p" opts
            contributionPath "db" "p" ContributingFlows opts (MethodRow "m1" "Climate change" "EF 3.1")
                `shouldBe` "/api/v1/db/db/activity/p/contributing-flows/EF%203.1/m1?limit=3&exclude-long-term=true"

        it "parses `explain-cf FLOW_ID --method M [--collection C]`" $ do
            parseCmd ["explain-cf", "f", "--method", "m"] `shouldReturn` ExplainCF "f" (LCIAOptions "m" Nothing)
            parseCmd ["explain-cf", "f", "--method", "m", "--collection", "c"] `shouldReturn` ExplainCF "f" (LCIAOptions "m" (Just "c"))

        it "parses `path-to PROCESS_ID NAME`" $
            parseCmd ["path-to", "p", "electricity"] `shouldReturn` PathTo "p" (NamePart "electricity")

        it "reads what `flow-mapping` lists" $ do
            let parsed argv = parseCmd ("flow-mapping" : "m" : argv)
                listing view = FlowMapping (MappingOptions "m" view Nothing)
            parsed [] `shouldReturn` listing MappingSummary
            parsed ["--matched"] `shouldReturn` listing MatchedFlows
            parsed ["--uncharacterized"] `shouldReturn` listing UncharacterizedFlows
            parsed ["--collection", "c"] `shouldReturn` FlowMapping (MappingOptions "m" MappingSummary (Just "c"))

    describe "rejection" $ do
        it "rejects `flow-mapping` asked for two lists at once" $
            runParse ["flow-mapping", "m", "--matched", "--uncharacterized"] `shouldSatisfy` isLeft

        it "rejects an unknown subcommand" $ do
            case runParse ["floop"] of
                Left _ -> pure ()
                Right _ -> expectationFailure "Expected parse failure on `floop`"

        it "rejects `database upload` without a FILE positional" $ do
            case runParse ["database", "upload", "--name", "X"] of
                Left _ -> pure ()
                Right _ -> expectationFailure "Expected parse failure (missing FILE)"

        it "rejects `database upload FILE` without --name" $ do
            case runParse ["database", "upload", "db.7z"] of
                Left _ -> pure ()
                Right _ -> expectationFailure "Expected parse failure (missing --name)"

        it "rejects `impacts UUID` without --method" $ do
            case runParse ["impacts", "abc"] of
                Left _ -> pure ()
                Right _ -> expectationFailure "Expected parse failure (missing --method)"

    describe "database delete-activities" $ do
        let deleting extra = ["database", "delete-activities", "db", "--name", "x"] <> extra

        it "needs --spare-suppliers or --cut-suppliers" $
            runParse (deleting []) `shouldSatisfy` isLeft

        it "takes only one of them" $
            runParse (deleting ["--spare-suppliers", "--cut-suppliers"]) `shouldSatisfy` isLeft

        -- Dropping the half that was given would delete every process the rest of the filter matches.
        it "refuses a classification system without its value, and a value without its system" $ do
            runParse (deleting ["--cut-suppliers", "--class-system", "ISIC"]) `shouldSatisfy` isLeft
            runParse (deleting ["--cut-suppliers", "--class-value", "0810"]) `shouldSatisfy` isLeft
            runParse (deleting ["--cut-suppliers", "--class-value", "0810", "--class-system", "ISIC"]) `shouldSatisfy` isRight

        -- What a script passes when the variable it reads is not set.
        it "refuses a blank filter" $ do
            let filteredBy options = runParse (["database", "delete-activities", "db", "--cut-suppliers"] <> options)
            [isLeft (filteredBy [option, " "]) | option <- ["--name", "--location", "--product"]] `shouldBe` [True, True, True]
            filteredBy ["--class-system", "ISIC", "--class-value", ""] `shouldSatisfy` isLeft
            filteredBy ["--class-system", "", "--class-value", "0810"] `shouldSatisfy` isLeft
            filteredBy ["--name", "x", "--class-system", "ISIC", "--class-value", "0810"] `shouldSatisfy` isRight

        it "reads the choice, the exclusions and the dry run" $ do
            cmd <- parseCmd (deleting ["--cut-suppliers", "--exclude-name", "CIQUAL", "--exclude-name", "Bio", "--exclude-location", "FR", "--dry-run"])
            case cmd of
                Database (DbDeleteActivities args) -> do
                    ddaSpare args `shouldBe` CutSuppliers
                    ddaExcludeName args `shouldBe` ["CIQUAL", "Bio"]
                    ddaExcludeLocation args `shouldBe` ["FR"]
                    ddaDryRun args `shouldBe` True
                _ -> expectationFailure ("Unexpected command: " <> show cmd)

        it "deletes for real unless told to dry-run" $ do
            cmd <- parseCmd (deleting ["--spare-suppliers"])
            case cmd of
                Database (DbDeleteActivities args) -> (ddaSpare args, ddaDryRun args) `shouldBe` (SpareSuppliers, False)
                _ -> expectationFailure ("Unexpected command: " <> show cmd)

        it "refuses an engine below 114" $ do
            let engineAt wire = object ["wireVersion" .= (wire :: Int)]
            requireWire 114 "delete-activities" (engineAt 113) `shouldSatisfy` either (\err -> all (`T.isInfixOf` T.pack err) ["delete-activities", "114", "113"]) (const False)
            requireWire 114 "delete-activities" (engineAt 114) `shouldBe` Right ()
            requireWire 114 "delete-activities" (object []) `shouldSatisfy` isLeft

    describe "what impacts --method names" $ do
        let land = MethodRow "31aa" "Land occupied" "plain-indicators"
            water = MethodRow "6f11" "Water used" "plain-indicators"
            climate = MethodRow "c1c1" "Climate change" "EF-3.1"
            rows = [land, water, climate]

        it "takes a method by its UUID" $
            resolveImpactTarget Nothing "6f11" rows `shouldBe` Right (OneMethod water)

        it "takes a method by its name, whatever the case" $
            resolveImpactTarget Nothing "climate CHANGE" rows `shouldBe` Right (OneMethod climate)

        it "takes a collection by its name, to score every method in it" $
            resolveImpactTarget Nothing "EF-3.1" rows `shouldBe` Right (WholeCollection "EF-3.1")

        it "refuses a name two collections carry, naming both" $
            case resolveImpactTarget Nothing "Climate change" (rows ++ [MethodRow "c2c2" "Climate change" "EF-3.0"]) of
                Left err -> do
                    err `shouldSatisfy` T.isInfixOf "EF-3.0"
                    err `shouldSatisfy` T.isInfixOf "EF-3.1"
                    err `shouldSatisfy` T.isInfixOf "--collection"
                Right t -> expectationFailure ("expected a refusal, got " <> show t)

        it "refuses a name shared by a method and a collection" $
            resolveImpactTarget Nothing "EF-3.1" (rows ++ [MethodRow "e5e5" "EF-3.1" "custom"]) `shouldSatisfy` isLeft

        it "lists the collections when nothing matches" $
            resolveImpactTarget Nothing "nope" rows `shouldBe` Left "No loaded impact category or method collection is called \"nope\". Method collections: plain-indicators, EF-3.1"

        it "says no collection is loaded rather than listing none" $
            resolveImpactTarget Nothing "Climate change" [] `shouldBe` Left "No method collection is loaded."

        it "takes the one of two same-named methods --collection names" $
            resolveImpactTarget (Just "ef-3.0") "Climate change" (rows ++ [MethodRow "c2c2" "Climate change" "EF-3.0"])
                `shouldBe` Right (OneMethod (MethodRow "c2c2" "Climate change" "EF-3.0"))

        it "refuses a --collection that is not loaded, listing those that are" $
            resolveImpactTarget (Just "EF-9") "Climate change" rows
                `shouldBe` Left "No loaded method collection is called \"EF-9\". Method collections: plain-indicators, EF-3.1"

    describe "the server a command talks to" $ do
        let server = (cfgServer defaultConfig){scPassword = Just "configured"}
            chosen argv env = do
                opts <- either (const Nothing) (Just . globalOptions) (runParse (argv <> ["methods"]))
                remote <- remoteConfig env opts (Just server)
                pure (rcBaseUrl remote, rcAuth remote)
        it "is the one the command line names, before the environment's and the configuration's" $ do
            chosen ["--url", "https://typed.example"] (ClientEnv (Just "https://environment.example") Nothing) `shouldBe` Just ("https://typed.example", Just "configured")
            (fst <$> chosen [] (ClientEnv (Just "https://environment.example") Nothing)) `shouldBe` Just "https://environment.example"
        it "drops the slash an address ends in" $
            (fst <$> chosen ["--url", "https://volca.example/"] (ClientEnv Nothing Nothing)) `shouldBe` Just "https://volca.example"
        it "speaks to a server over https" $ do
            manager <- newClientManager
            answer <- apiGet manager (RemoteConfig "https://127.0.0.1:1" Nothing) "/api/v1/db"
            fromLeft "" answer `shouldNotContain` "TlsNotSupported"

    describe "what a command sends and reads" $ do
        it "writes an accent as the server reads it, in a filter and in a name" $ do
            buildQuery [("name", Just "blé & co"), ("geo", Nothing)] `shouldBe` "?name=bl%C3%A9%20%26%20co"
            buildQuery [("geo", Nothing)] `shouldBe` ""
            dbPath "blé/2025?" `shouldBe` "/api/v1/db/bl%C3%A9%2F2025%3F"
        it "refuses an answer that is not JSON, an empty one included" $ do
            jsonReply "<html>Sign in</html>" `shouldBe` Left "The answer is not JSON, so it is not an engine's: <html>Sign in</html>"
            jsonReply "" `shouldBe` Left "The answer is not JSON, so it is not an engine's"

    describe "the warnings of a remote export" $ do
        let report = "%7B%22notes%22%3A%5B%7B%22level%22%3A%22refused%22%2C%22sentence%22%3A%22one%20name%20is%20too%20long%3A%22%2C%22items%22%3A%5B%22Ironing%22%5D%2C%22count%22%3A1%7D%5D%2C%22omitted%22%3A2%7D"
            packaged = "%7B%22notes%22%3A%5B%7B%22level%22%3A%22refused%22%2C%22sentence%22%3A%22one%20name%20is%20too%20long.%22%2C%22items%22%3A%5B%5D%2C%22count%22%3A1%7D%5D%2C%22omitted%22%3A2%7D"
            oldHeader = "first%20thing%0Asecond%20thing"
        it "says nothing when the engine sent neither header" $
            exportWarnings NotSent [] `shouldBe` []
        it "reads the report first, and says how many notes did not fit" $
            exportWarnings NotSent [("X-Volca-Export-Report", report), ("X-Volca-Export-Warnings", oldHeader)]
                `shouldBe` ["one name is too long:", "  Ironing", "2 more notes did not fit in the answer"]
        it "says a package's notes, then sends its reader to EXPORT-REPORT.json" $
            exportWarnings InTheZip [("X-Volca-Export-Report", packaged)]
                `shouldBe` ["one name is too long.", "2 more notes did not fit in the answer", reportPointer]
        it "sends nobody to EXPORT-REPORT.json when no note of a package names an item" $
            exportWarnings InTheZip [("X-Volca-Export-Report", "%7B%22notes%22%3A%5B%7B%22level%22%3A%22changed%22%2C%22sentence%22%3A%22no%20scenario.%22%2C%22items%22%3A%5B%5D%2C%22count%22%3A0%7D%5D%2C%22omitted%22%3A0%7D")] `shouldBe` ["no scenario."]
        it "sends nobody to EXPORT-REPORT.json when a package has no note" $
            exportWarnings InTheZip [("X-Volca-Export-Report", "%7B%22notes%22%3A%5B%5D%2C%22omitted%22%3A0%7D")] `shouldBe` []
        it "falls back on the lines of an engine sending no report" $
            exportWarnings NotSent [("X-Volca-Export-Warnings", oldHeader)] `shouldBe` ["first thing", "second thing"]
        it "falls back on the lines when the report does not read" $
            exportWarnings NotSent [("X-Volca-Export-Report", "%7Bnot%20json"), ("X-Volca-Export-Warnings", oldHeader)] `shouldBe` ["first thing", "second thing"]

    describe "the request of a remote export" $ do
        let exportArgs extra = case runParse (["database", "export", "x", "--format", "simapro", "--out", "x.zip"] <> extra) of
                Right CLIConfig{command = Just (Database (DbExport args))} -> Right args
                other -> Left (fromLeft "another command" other)
            sent wire extra = case exportAsk wire <$> exportArgs extra of
                Right (Ask req) -> Right (A.encode req)
                Right (AskAlone req warning) -> Left (A.encode req, warning)
                Left err -> Left (BL8.pack err, "")
        it "reads --without-metadata" $
            (deaMetadata <$> exportArgs ["--without-metadata"]) `shouldBe` Right False
        it "refuses --package, whose answer is the default" $
            isLeft (exportArgs ["--package", "ro-crate"]) `shouldBe` True
        it "asks an engine at 135 for the package by saying nothing" $
            sent 135 [] `shouldBe` Right "{\"format\":\"simapro\"}"
        it "asks an engine at 135 for the file alone with metadata false" $
            sent 135 ["--without-metadata"] `shouldBe` Right "{\"format\":\"simapro\",\"metadata\":false}"
        it "asks an older engine for the package by name" $
            sent 120 [] `shouldBe` Right "{\"format\":\"simapro\",\"package\":\"ro-crate\"}"
        it "asks an engine that cannot package for the file alone, and says so" $
            sent 40 [] `shouldBe` Left ("{\"format\":\"simapro\"}", "this engine cannot package an export: the file comes alone")
