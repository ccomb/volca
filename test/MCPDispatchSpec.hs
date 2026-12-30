{-# LANGUAGE OverloadedStrings #-}

{- | The MCP tools are advertised in 'toolDefinitions' and routed by
'callTool'. Dispatch matches every resource of the registry, so a tool with no
handler no longer compiles; these tests pin what a client sees at both ends,
including the reply to a name the registry does not declare.
-}
module MCPDispatchSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Monad (forM_, void)
import Data.Aeson (Value (..), decodeStrict, object, toJSON, (.=))
import Data.Aeson.Key (Key, fromText, toText)
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.Map as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Test.Hspec

import API.MCP (RequestId (..), RpcRequest (..), callTool, handleInitialize, mcpCountsAsActivity, noRequestId, toolDefinitions, webUrlBase)
import API.Resources (allResources, mcpName)
import API.Routes (collectionNotLoadedMessage)
import ActivityWriteHandlerSpec (cheese, create, keyOf, supplierPid, withFactory, withWritableDb)
import App.Env (AppEnv (..))
import Config (ClassificationEntry (..), ClassificationPreset (..), DatabaseConfig (..), Dependencies (..), ReadOnly (..), ServerName (..), defaultConfig)
import Data.JournalFile (noOrigin)
import qualified Data.UUID as UUID
import Database.Author (AuthoredProduct (..), AuthoredProducts (..))
import Database.Edit (setProducts)
import Database.Journal (nothingStated)
import Database.Manager (CachePolicy (..), DatabaseManager (..), LoadedDatabase (..), addDatabase, getDatabase, getMethodCollection, initDatabaseManager, loadDatabase)
import Method.Types (Method (..), MethodCF (..), MethodCollection (..), ScoringSet (..))
import TestHelpers (withScratchDataDir)
import Types (AllocationProperty (..), ClassificationMatch (..), Database, FileReading (..), GeographyPolicy (..), Licence (..), ProcessRef (..), Reading (..), StatedAmount (..), processRefText)
import Usage (Asking (..), Caller (..), anonymous)
import WholeProcessFixture (madeHere, sameProcesses, threeMade, writtenKey)

-- | One impact category of two factors, as the method CSV an import reads.
climateCsv :: Text
climateCsv =
    T.unlines
        [ ";;;;Climate change"
        , ";;;;kg CO2 eq"
        , "substance;compartment;cas;unit;"
        , "Carbon dioxide;air;124-38-9;kg;1"
        , "Methane;air;74-82-8;kg;28"
        ]

-- | The tool definition advertised under a given MCP name.
toolByName :: Text -> Maybe Value
toolByName name =
    listToMaybe
        [t | t@(Object o) <- toolDefinitions (ReadOnly False), KM.lookup "name" o == Just (String name)]

-- | Every advertised tool whose input schema declares a @preset@ parameter.
takesPreset :: [Text]
takesPreset =
    [ name
    | Object o <- toolDefinitions (ReadOnly False)
    , Just (String name) <- [KM.lookup "name" o]
    , Just (Object schema) <- [KM.lookup "inputSchema" o]
    , Just (Object props) <- [KM.lookup "properties" schema]
    , KM.member "preset" props
    ]

-- | The 'required' parameter names declared in a tool's input schema.
requiredOf :: Value -> [Text]
requiredOf (Object o) = case KM.lookup "inputSchema" o of
    Just (Object s) -> case KM.lookup "required" s of
        Just (Array arr) -> [t | String t <- toList arr]
        _ -> []
    _ -> []
requiredOf _ = []

{- | The text payload of a tool reply (@result.content[0].text@), or 'Nothing'
when the reply doesn't have that shape, so a malformed reply fails a test
instead of silently passing a @""@ that satisfies any "doesn't contain X".
-}
resultText :: Value -> Maybe Text
resultText v = do
    Object o <- Just v
    Object r <- KM.lookup "result" o
    Array arr <- KM.lookup "content" r
    Object c <- listToMaybe (toList arr)
    String t <- KM.lookup "text" c
    pure t

-- | A top-level field of a tool reply's JSON payload.
jsonField :: KM.Key -> Value -> Maybe Value
jsonField key resp = do
    t <- resultText resp
    Object o <- decodeStrict (encodeUtf8 t)
    KM.lookup key o

-- | Whether a tool reply is flagged as an error.
isError :: Value -> Bool
isError (Object o) = case KM.lookup "result" o of
    Just (Object r) -> KM.lookup "isError" r == Just (Bool True)
    _ -> False
isError _ = False

call :: Text -> IO Value
call name = do
    manager <- initDatabaseManager defaultConfig NoCache
    callTool anonymous manager [] Nothing Nothing noRequestId name (KM.singleton "database" (String "no-such-db"))

{- | Call the edit tool with one line named. An edit that names nothing is
refused before the database is even looked up, which would mask the refusal a
test is actually about.
-}
callEdit :: IO Value
callEdit = do
    manager <- initDatabaseManager defaultConfig NoCache
    callTool anonymous manager [] Nothing Nothing noRequestId "edit_exchanges" $
        KM.fromList
            [ ("database", String "no-such-db")
            , ("process_id", String "a_b")
            , ("remove", oneRemoval)
            ]
  where
    oneRemoval =
        fromMaybe Null $
            decodeStrict "[{\"kind\":\"biosphere\",\"flow\":\"00000000-0000-0000-0000-000000000003\"}]"

-- | The four-activity fixture, as a database the manager can load.
sampleConfig :: DatabaseConfig
sampleConfig =
    DatabaseConfig
        { dcName = "sample"
        , dcDisplayName = "sample"
        , dcPath = "test-data/SAMPLE.min"
        , dcDescription = Nothing
        , dcLoad = False
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Nothing
        , dcIsUploaded = False
        , dcDeletable = False
        , dcGeographyPolicy = GeoGlobal
        , dcReading = FromFiles ReadDeclared
        , dcPatches = []
        , dcSource = Nothing
        , dcLicence = LicenceUnstated
        , dcRelease = Nothing
        , dcRequires = []
        , dcAdded = Nothing
        }

-- | Call a tool against that fixture, freshly loaded.
callOnSampleWith :: Text -> [(Key, Value)] -> IO Value
callOnSampleWith name extraArgs = do
    manager <- initDatabaseManager defaultConfig NoCache
    addDatabase manager sampleConfig
    loadDatabase manager "sample" >>= either (expectationFailure . T.unpack) (const (pure ()))
    callTool anonymous manager [] Nothing Nothing noRequestId name $
        KM.fromList (("database", String "sample") : extraArgs)

-- | The flow names of the exchanges a get_activity reply carries.
exchangeFlowNames :: Value -> [Text]
exchangeFlowNames resp = fromMaybe [] $ do
    Object activity <- jsonField "activity" resp
    Array exchanges <- KM.lookup "exchanges" activity
    pure [name | Object x <- toList exchanges, Just (String name) <- [KM.lookup "flowName" x]]

positiveNumber :: Maybe Value -> Bool
positiveNumber v = case v of
    Just (Number n) -> n > 0
    _ -> False

-- | For every array parameter a tool declares, the @type@ its items promise.
itemTypesOf :: Text -> [(Text, Text)]
itemTypesOf name =
    concat
        [ arrayItemTypes props
        | Just (Object o) <- [toolByName name]
        , Just (Object schema) <- [KM.lookup "inputSchema" o]
        , Just (Object props) <- [KM.lookup "properties" schema]
        ]

-- | The same, for the arrays inside each element of one array parameter.
nestedItemTypesOf :: Text -> Key -> [(Text, Text)]
nestedItemTypesOf name param =
    concat
        [ arrayItemTypes props
        | Just (Object o) <- [toolByName name]
        , Just (Object schema) <- [KM.lookup "inputSchema" o]
        , Just (Object top) <- [KM.lookup "properties" schema]
        , Just (Object prop) <- [KM.lookup param top]
        , Just (Object items) <- [KM.lookup "items" prop]
        , Just (Object props) <- [KM.lookup "properties" items]
        ]

arrayItemTypes :: KM.KeyMap Value -> [(Text, Text)]
arrayItemTypes props =
    sort
        [ (toText key, itemType)
        | (key, Object prop) <- KM.toList props
        , KM.lookup "type" prop == Just (String "array")
        , Just (Object items) <- [KM.lookup "items" prop]
        , Just (String itemType) <- [KM.lookup "type" items]
        ]

spec :: Spec
spec = describe "MCP database load/unload tools" $ do
    it "are advertised with a required 'database' parameter" $ do
        fmap requiredOf (toolByName "load_database") `shouldBe` Just ["database"]
        fmap requiredOf (toolByName "unload_database") `shouldBe` Just ["database"]

    it "are routed by callTool (no 'Unknown tool' gap)" $ do
        loadResp <- call "load_database"
        unloadResp <- call "unload_database"
        resultText loadResp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")
        resultText unloadResp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

    -- Every name the registry declares reaches a handler, and a name it does
    -- not declare is refused by name. The handler's own error (here, no such
    -- database) is what proves the call got past dispatch.
    describe "a tool name" $ do
        forM_ allResources $ \resource ->
            it (T.unpack (mcpName resource) <> " is routed by callTool") $
                withScratchDataDir $ do
                    resp <- call (mcpName resource)
                    resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

        it "the registry does not declare is refused with its name" $ do
            resp <- call "no_such_tool"
            isError resp `shouldBe` True
            resultText resp `shouldBe` Just "Unknown tool: no_such_tool"

        it "the registry does not declare still meets the preset check first" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            resp <- callTool anonymous manager [] Nothing Nothing noRequestId "no_such_tool" (KM.singleton "preset" (String "transformed"))
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("transformed" `T.isInfixOf`)

    it "surface the engine error when unloading a database that is not loaded" $ do
        resp <- call "unload_database"
        isError resp `shouldBe` True
        resultText resp `shouldSatisfy` maybe False ("Database not loaded:" `T.isInfixOf`)

    describe "method collection change tools" $ do
        it "ask for the collection and what to do" $
            fmap requiredOf (toolByName "edit_method_factors") `shouldBe` Just ["collection", "op"]

        it "copy a collection, change a factor of the copy and read it back in its history" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                copied <- tool "copy_method_collection" [("collection", String "plain-indicators"), ("new_name", String "copy")]
                isError copied `shouldBe` False
                collection <- getMethodCollection manager "copy"
                case [(methodId m, mcfFlowRef f) | m <- maybe [] mcMethods collection, methodName m == "Methane", f <- methodFactors m, mcfFlowName f == "Methane, fossil"] of
                    [(category, flow)] -> do
                        edited <-
                            tool
                                "edit_method_factors"
                                [ ("collection", String "copy")
                                , ("op", String "set")
                                , ("method_id", String (UUID.toText category))
                                , ("flow_id", String (UUID.toText flow))
                                , ("new_value", Number 27)
                                ]
                        isError edited `shouldBe` False
                        history <- tool "get_method_history" [("collection", String "copy")]
                        resultText history `shouldSatisfy` maybe False ("FactorSet" `T.isInfixOf`)
                        quoted <- tool "undo_method_edit" [("collection", String "copy"), ("line", String "1")]
                        isError quoted `shouldBe` True
                        fractional <- tool "undo_method_edit" [("collection", String "copy"), ("line", Number 0.6)]
                        isError fractional `shouldBe` True
                        misspelt <- tool "edit_method_factors" [("collection", String "copy"), ("op", String "remove"), ("method_id", String (UUID.toText category)), ("flow_id", String (UUID.toText flow)), ("locaton", String "FR")]
                        isError misspelt `shouldBe` True
                        after <- tool "get_method_history" [("collection", String "copy")]
                        resultText after `shouldBe` resultText history
                    found -> expectationFailure ("expected one Methane, fossil factor, found " <> show (length found))

        it "name a field missing from a factor as the factor spells it" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            resp <- callTool anonymous manager [] Nothing Nothing noRequestId "edit_method_factors" (KM.fromList [("collection", String "any"), ("op", String "add"), ("factor", object ["name" .= ("Methane" :: Text)])])
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("key \"flowId\" not found" `T.isInfixOf`)

        it "list a method held by two collections once in each, named with its collection" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                _ <- tool "copy_method_collection" [("collection", String "plain-indicators"), ("new_name", String "copy")]
                listed <- tool "list_methods" []
                resultText listed `shouldSatisfy` maybe False (\t -> all (`T.isInfixOf` t) ["\"collection\":\"copy\"", "\"collection\":\"plain-indicators\""])

        it "add a category to a copy, answering with its identifier, and refuse an argument they do not know" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                _ <- tool "copy_method_collection" [("collection", String "plain-indicators"), ("new_name", String "copy")]
                added <- tool "edit_method_categories" [("collection", String "copy"), ("op", String "add"), ("name", String "A category of my own"), ("unit", String "kg")]
                isError added `shouldBe` False
                resultText added `shouldSatisfy` maybe False ("methodId" `T.isInfixOf`)
                unknown <- tool "edit_method_categories" [("collection", String "copy"), ("op", String "add"), ("name", String "Another"), ("unit", String "kg"), ("label", String "x")]
                isError unknown `shouldBe` True
                resultText unknown `shouldSatisfy` maybe False ("label" `T.isInfixOf`)

        it "create an empty collection, named by its slug, and import a category into it from a CSV text" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                created <- tool "create_method_collection" [("new_name", String "My Method")]
                jsonField "collection" created `shouldBe` Just (String "my-method")
                imported <- tool "edit_method_categories" [("collection", String "my-method"), ("op", String "import"), ("csv", String climateCsv)]
                (jsonField "line" imported, jsonField "touched" imported) `shouldBe` (Just (Number 1), Just (Number 2))

        it "load a created collection again after a restart, ready for an import" $
            withScratchDataDir $ do
                before <- initDatabaseManager defaultConfig NoCache
                _ <- callTool anonymous before [] Nothing Nothing noRequestId "create_method_collection" (KM.singleton "new_name" (String "mine"))
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                loaded <- tool "load_method_collection" [("collection", String "mine")]
                isError loaded `shouldBe` False
                imported <- tool "edit_method_categories" [("collection", String "mine"), ("op", String "import"), ("csv", String climateCsv)]
                jsonField "line" imported `shouldBe` Just (Number 1)

        it "create a scoring set on a copy, which list_scoring_sets reads back as rows summed into its single score" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                let tool name = callTool anonymous manager [] Nothing Nothing noRequestId name . KM.fromList
                _ <- tool "copy_method_collection" [("collection", String "plain-indicators"), ("new_name", String "copy")]
                collection <- getMethodCollection manager "copy"
                case [methodId m | m <- maybe [] mcMethods collection, methodName m == "Methane"] of
                    [category] -> do
                        let row = fromMaybe Null (decodeStrict (encodeUtf8 ("{\"label\":\"Gas\",\"terms\":[{\"methodId\":\"" <> UUID.toText category <> "\",\"coefficient\":1}],\"weight\":1}")))
                        created <- tool "edit_scoring_sets" [("collection", String "copy"), ("op", String "create"), ("set", String "Mine"), ("rows", Array (pure row))]
                        isError created `shouldBe` False
                        listed <- tool "list_scoring_sets" [("collection", String "copy")]
                        resultText listed `shouldSatisfy` maybe False (\t -> all (`T.isInfixOf` t) ["\"rows\"", "\"Gas\"", "\"sum_of_rows\":[\"Single score\"]", "\"weighs\":false"])
                        -- A file writing a normalization of 0 is read as a divisor of infinity.
                        let zeroed set = set{ssNormalization = M.singleton "gas" (1 / 0)}
                        atomically (modifyTVar' (dmLoadedMethods manager) (M.adjust (\c -> c{mcScoringSets = map zeroed (mcScoringSets c)}) "copy"))
                        infinite <- tool "list_scoring_sets" [("collection", String "copy")]
                        resultText infinite `shouldSatisfy` maybe False (\t -> all (`T.isInfixOf` t) ["\"normalization\":{\"gas\":\"Infinity\"}", "\"weighs\":false"])
                    found -> expectationFailure ("expected one Methane category, found " <> show (length found))

    describe "gap-report tool" $ do
        it "is advertised with a required 'database' parameter" $
            fmap requiredOf (toolByName "get_gap_report") `shouldBe` Just ["database"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- call "get_gap_report"
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

        it "surfaces the engine error for an unknown database" $ do
            resp <- call "get_gap_report"
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("Database not loaded:" `T.isInfixOf`)

    describe "exchange-edit tool" $ do
        it "is advertised with the database and the activity it edits" $
            fmap requiredOf (toolByName "edit_exchanges") `shouldBe` Just ["database", "process_id"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- callEdit
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

        it "surfaces the engine error for an unknown database" $ do
            resp <- callEdit
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("Database not loaded:" `T.isInfixOf`)

        it "describes each of its lists as holding what it holds" $
            -- A list of lines left declaring string items would tell the
            -- assistant to send arrays of text, every one of which is refused;
            -- the description alone is paragraphs of text.
            itemTypesOf "edit_exchanges"
                `shouldBe` [ ("add_biosphere", "object")
                           , ("add_inputs", "object")
                           , ("add_waste_outputs", "object")
                           , ("remove", "object")
                           , ("remove_parameters", "string")
                           , ("set_amounts", "object")
                           , ("set_classifications", "object")
                           , ("set_comments", "object")
                           , ("set_dates", "object")
                           , ("set_description", "string")
                           , ("set_documentation", "object")
                           , ("set_dry_masses", "object")
                           , ("set_edition", "object")
                           , ("set_formulas", "object")
                           , ("set_parameters", "object")
                           , ("set_prices", "object")
                           , ("set_quality_rating", "object")
                           , ("set_suppliers", "object")
                           , ("set_wet_masses", "object")
                           ]

        it "writes the comment of a line already there, which the process then shows" $
            withWritableDb $ \env -> do
                void (create env "authored" [cheese])
                let tool name args = callTool anonymous (aeDbManager env) [] Nothing Nothing noRequestId name (KM.fromList ([("database", String "authored"), ("process_id", String (keyOf cheese))] <> args))
                    milk = object ["kind" .= ("input" :: Text), "provider" .= supplierPid]
                edited <- tool "edit_exchanges" [("set_comments", toJSON [object ["select" .= milk, "comment" .= ("page 9" :: Text)]])]
                jsonField "commentsSet" edited `shouldBe` Just (toJSON [1 :: Int])
                shown <- tool "get_activity" [("verbose", Bool True)]
                resultText shown `shouldSatisfy` maybe False ("\"page 9\"" `T.isInfixOf`)

    describe "create_activities tool" $
        it "describes each list of a new process, nested ones included, as holding what it holds" $ do
            itemTypesOf "create_activities" `shouldBe` [("activities", "object")]
            nestedItemTypesOf "create_activities" "activities"
                `shouldBe` [("biosphere", "object"), ("classifications", "object"), ("dates", "object"), ("description", "string"), ("documentation", "object"), ("edition", "object"), ("inputs", "object"), ("products", "object"), ("quality_rating", "object"), ("waste_outputs", "object")]

    severalProductsTools

    describe "quality-report tool" $ do
        it "is advertised with a required 'database' parameter" $
            fmap requiredOf (toolByName "get_quality_report") `shouldBe` Just ["database"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- call "get_quality_report"
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

        it "surfaces the engine error for an unknown database" $ do
            resp <- call "get_quality_report"
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("Database not loaded:" `T.isInfixOf`)

    describe "flow-factors tool" $ do
        it "is advertised with the database and the flow (collection is optional)" $
            fmap requiredOf (toolByName "get_flow_factors") `shouldBe` Just ["database", "flow_id"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- call "get_flow_factors"
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

    describe "flow-activities tool" $ do
        it "is advertised with the database and the flow (role and limit are optional)" $
            fmap requiredOf (toolByName "get_flow_activities") `shouldBe` Just ["database", "flow_id"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- call "get_flow_activities"
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

    describe "characterization-coverage tool" $ do
        it "is advertised with a required 'database' parameter (collection is optional)" $
            fmap requiredOf (toolByName "get_characterization_coverage") `shouldBe` Just ["database"]

        it "is routed by callTool (no 'Unknown tool' gap)" $ do
            resp <- call "get_characterization_coverage"
            resultText resp `shouldSatisfy` maybe False (not . T.isPrefixOf "Unknown tool:")

        it "surfaces the engine error for an unknown database" $ do
            resp <- call "get_characterization_coverage"
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("Database not loaded:" `T.isInfixOf`)

    -- A collection named wrong is the caller's mistake to correct: the reply
    -- says so and lists the loaded ones, as score_activity's does, rather than
    -- reporting a collection without scoring sets.
    describe "batch scoring tool" $ do
        it "names the loaded collections when the collection is unknown" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            resp <-
                callTool anonymous manager [] Nothing Nothing noRequestId "score_activities" $
                    KM.fromList [("database", String "no-such-db"), ("collection", String "TRACI"), ("process_ids", Array mempty)]
            loaded <- M.keys <$> readTVarIO (dmLoadedMethods manager)
            isError resp `shouldBe` True
            resultText resp `shouldBe` Just (collectionNotLoadedMessage "TRACI" loaded)

    -- A preset narrows a search. A tool that advertises the parameter and then
    -- ignores an unresolvable one answers with the whole database, which reads
    -- like a result rather than like the mistake it is.
    describe "tools taking a classification preset" $ do
        let configured =
                ClassificationPreset
                    { cpName = "raw"
                    , cpLabel = "Raw"
                    , cpDescription = Nothing
                    , cpFilters = [ClassificationEntry{ceSystem = "AGB", ceValue = "Agriculture", ceMode = MatchExact}]
                    }
            callWithPreset name = do
                manager <- initDatabaseManager defaultConfig NoCache
                callTool anonymous manager [configured] Nothing Nothing noRequestId name $
                    KM.fromList
                        [ ("database", String "no-such-db")
                        , ("process_id", String "no-such-pid")
                        , ("scope", String "direct")
                        , ("preset", String "transformed")
                        ]

        it "is a non-empty list, or this test proves nothing" $
            takesPreset `shouldSatisfy` not . null

        forM_ takesPreset $ \name ->
            it (T.unpack name <> " refuses a preset the instance does not carry") $ do
                resp <- callWithPreset name
                isError resp `shouldBe` True
                resultText resp `shouldSatisfy` maybe False ("transformed" `T.isInfixOf`)

        -- The refusal above is enforced in dispatch, so it cannot tell a
        -- handler that reads the preset from one that drops it. These pin the
        -- application: the fixture carries no classification at all, so a
        -- preset that resolves must narrow the answer to nothing, a handler
        -- ignoring it answers with the unfiltered set instead.
        describe "a preset that resolves is applied" $ do
            let callOnSample name presetArgs = do
                    manager <- initDatabaseManager defaultConfig NoCache
                    addDatabase manager sampleConfig
                    loadDatabase manager "sample" >>= either (expectationFailure . T.unpack) (const (pure ()))
                    callTool anonymous manager [configured] Nothing Nothing noRequestId name $
                        KM.fromList $
                            [ ("database", String "sample")
                            , ("process_id", String "aa000001-0000-0000-0000-000000000000")
                            , ("scope", String "direct")
                            ]
                                ++ presetArgs

            forM_ [("aggregate", "filteredCount"), ("get_supply_chain", "filteredActivities")] $
                \(tool, field) -> it (T.unpack tool <> " narrows to nothing under the preset") $ do
                    full <- callOnSample tool []
                    jsonField field full `shouldSatisfy` positiveNumber
                    narrowed <- callOnSample tool [("preset", String "raw")]
                    jsonField field narrowed `shouldBe` Just (Number 0)

    -- An assistant reads "Carbon dioxide, fossil" off a search and reuses the
    -- words, not the punctuation. When the search answers that query with the
    -- flow and the filters answer it with nothing, two tools disagree about
    -- one string, and the empty inventory reads like a real answer.
    describe "a flow filter reads a query the way search_flows does" $ do
        let unpunctuated = String "carbon dioxide fossil"
            emitter = String "dd000004-0000-0000-0000-000000000000"
            carriesTheFlow = maybe False ("Carbon dioxide, fossil" `T.isInfixOf`)

        it "finds the flow from words the caller did not punctuate" $ do
            resp <- callOnSampleWith "search_flows" [("query", unpunctuated)]
            resultText resp `shouldSatisfy` carriesTheFlow

        it "keeps it in the inventory under that same query" $ do
            resp <- callOnSampleWith "get_inventory" [("process_id", emitter), ("flow", unpunctuated)]
            jsonField "shown_flows" resp `shouldSatisfy` positiveNumber
            resultText resp `shouldSatisfy` carriesTheFlow

        it "keeps its exchange in get_activity under that same query" $ do
            resp <- callOnSampleWith "get_activity" [("process_id", emitter), ("flow", unpunctuated), ("verbose", Bool True)]
            -- The named exchange and nothing else: the activity also has its
            -- reference product, which an ignored filter would leave in.
            exchangeFlowNames resp `shouldBe` ["Carbon dioxide, fossil"]

        -- Reading the words is not the same as dropping the filter: a query
        -- naming a flow the activity does not carry must still empty the list.
        it "drops what the query does not name" $ do
            resp <- callOnSampleWith "get_inventory" [("process_id", emitter), ("flow", String "sulphur dioxide")]
            jsonField "shown_flows" resp `shouldBe` Just (Number 0)

        it "counts what the filter matched, apart from what it shows" $ do
            resp <- callOnSampleWith "get_inventory" [("process_id", emitter), ("flow", unpunctuated)]
            jsonField "matched_flows" resp `shouldSatisfy` positiveNumber

        -- A filter naming nothing is not a search for nothing: the words of
        -- a blank query are none, and dropping every row on that would read
        -- as an activity exchanging nothing.
        it "filters nothing when the argument names no word" $ do
            inventory <- callOnSampleWith "get_inventory" [("process_id", emitter), ("flow", String "")]
            jsonField "shown_flows" inventory `shouldSatisfy` positiveNumber
            activity <- callOnSampleWith "get_activity" [("process_id", emitter), ("flow", String " "), ("verbose", Bool True)]
            exchangeFlowNames activity `shouldSatisfy` ((> 1) . length)

        it "states what the quantities of the inventory are for" $ do
            resp <- callOnSampleWith "get_inventory" [("process_id", emitter)]
            jsonField "functional_unit" resp
                `shouldBe` Just (object ["amount" .= (1 :: Int), "unit" .= ("kg" :: Text), "product" .= ("product D" :: Text)])

    -- Read as absent, a setting written in the wrong type answers with the very
    -- rows it was meant to leave out, and nothing says so.
    describe "an argument of another type than its tool declares" $ do
        let refusing tool wrong said = do
                resp <- callOnSampleWith tool [wrong]
                (isError resp, resultText resp) `shouldSatisfy` \(refused, text) -> refused && maybe False (said `T.isInfixOf`) text
        it "is refused by every tool, by its name" $ do
            refusing "get_impacts" ("exclude_long_term", String "true") "'exclude_long_term' must be true or false"
            refusing "search_activities" ("limit", String "5") "'limit' must be a whole number"
            refusing "search_activities" ("limit", Number 2.5) "'limit' must be a whole number"
            refusing "get_supply_chain" ("min_quantity", String "1") "'min_quantity' must be a number"
            refusing "search_activities" ("name", Number 5) "'name' must be a string, got number"
            refusing "aggregate" ("filter_exchange_type", toJSON ["technosphere" :: Text]) "'filter_exchange_type' must be a string, got array"
        it "is refused in a list too, rather than left out of it" $ do
            aggregated <- callOnSampleWith "aggregate" [("process_id", String "aa000001-0000-0000-0000-000000000000"), ("scope", String "direct"), ("filter_classification", Number 7)]
            resultText aggregated `shouldBe` Just "Parameter 'filter_classification' must be a list of texts"
            created <- callOnSampleWith "create_database" [("new_name", String "mine"), ("depends", toJSON [String "sample", Number 5])]
            resultText created `shouldBe` Just "Parameter 'depends' must be a list of texts"
        it "is refused with every other wrong one, at once" $ do
            resp <- callOnSampleWith "search_activities" [("limit", String "5"), ("exact", String "true")]
            resultText resp `shouldBe` Just "Parameter 'exact' must be true or false; Parameter 'limit' must be a whole number"
        it "is absent when it is null" $ do
            resp <- callOnSampleWith "search_activities" [("limit", Null), ("name", Null)]
            isError resp `shouldBe` False

    describe "the databases a created one depends on" $ do
        let asked depends = callOnSampleWith "create_database" (("new_name", String "mine") : depends)

        it "may be none, blank names aside" $
            withScratchDataDir $ do
                resp <- asked [("depends", toJSON [String " "])]
                (isError resp, jsonField "depends" resp) `shouldBe` (False, Just (toJSON ([] :: [Text])))

        it "must be sent all the same" $
            forM_ [[], [("depends", Null)]] $ \unsent -> do
                resp <- asked unsent
                (isError resp, resultText resp) `shouldBe` (True, Just "Missing required parameter: depends")

    it "refuses the values of a classification system no process has" $ do
        resp <- callOnSampleWith "list_classifications" [("system", String "No such system")]
        isError resp `shouldBe` True

    -- A kind the engine cannot read must be refused, never dropped: a dropped
    -- filter answers with every kind, which reads as "they are all of that
    -- kind" and no caller can tell the two apart.
    describe "the kind of flow a search is filtered on" $ do
        let water = String "water"

        it "keeps one kind when it is one of the three" $ do
            resp <- callOnSampleWith "search_flows" [("query", water), ("kind", String "biosphere")]
            isError resp `shouldBe` False

        it "refuses a kind that is none of them" $ do
            resp <- callOnSampleWith "search_flows" [("query", water), ("kind", String "emission")]
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("kind must be one of" `T.isInfixOf`)

        it "refuses a kind that is not written as text" $ do
            resp <- callOnSampleWith "search_flows" [("query", water), ("kind", Bool True)]
            isError resp `shouldBe` True
            resultText resp `shouldSatisfy` maybe False ("'kind' must be a string, got boolean" `T.isInfixOf`)

        -- A client that writes an omitted argument as null is asking for no
        -- kind, not for a kind it cannot spell.
        it "reads a null kind as no kind asked for" $ do
            resp <- callOnSampleWith "search_flows" [("query", water), ("kind", Null)]
            isError resp `shouldBe` False

    -- A server that shuts itself down when idle asks this question of every
    -- MCP request. Answering "yes" too often keeps an unused server alive for
    -- as long as an assistant stays connected, which is a bill with nobody
    -- behind it; answering "no" too often kills a server mid-conversation.
    describe "mcpCountsAsActivity" $ do
        it "accepts a tool call" $
            mcpCountsAsActivity "tools/call" `shouldBe` True

        it "refuses the calls a client makes on its own" $
            map mcpCountsAsActivity ["initialize", "notifications/initialized", "tools/list", "ping"]
                `shouldBe` [False, False, False, False]

        it "refuses an unknown method" $
            mcpCountsAsActivity "no/such/method" `shouldBe` False

    -- web_url deep links must point where a frontend actually answers: on
    -- this host when one is bundled, behind the reverse proxy's declared
    -- prefix when one serves the routes upstream, nowhere otherwise.
    describe "webUrlBase" $ do
        it "stays silent with no frontend and no proxy" $
            webUrlBase False [("Host", "box:8080")] `shouldBe` Nothing

        it "answers on the request's own host when a frontend is bundled" $
            webUrlBase True [("Host", "box:8080")] `shouldBe` Just "http://box:8080"

        it "reads X-Forwarded-Prefix as proof of an upstream frontend" $
            webUrlBase False [("Host", "example.org"), ("X-Forwarded-Prefix", "/@ada/lab"), ("X-Forwarded-Proto", "https")]
                `shouldBe` Just "https://example.org/@ada/lab"

        it "carries the prefix even when a frontend is also bundled" $
            webUrlBase True [("Host", "example.org"), ("X-Forwarded-Prefix", "/@ada/lab")]
                `shouldBe` Just "http://example.org/@ada/lab"

        it "reads a root prefix as an upstream frontend with no prefix to carry" $
            webUrlBase False [("Host", "example.org"), ("X-Forwarded-Prefix", "/"), ("X-Forwarded-Proto", "https")]
                `shouldBe` Just "https://example.org"

        it "drops a trailing slash so link paths supply their own" $
            webUrlBase False [("Host", "example.org"), ("X-Forwarded-Prefix", "/@ada/lab/")]
                `shouldBe` Just "http://example.org/@ada/lab"

        it "honours the forwarded protocol for a bundled frontend too" $
            webUrlBase True [("Host", "example.org"), ("X-Forwarded-Proto", "https")]
                `shouldBe` Just "https://example.org"

    -- A client may hold several Volca servers at once, one per instance. The
    -- name is the only thing that tells them apart, and it has to reach the
    -- assistant, not just the client's server list.
    describe "handleInitialize" $ do
        it "introduces itself by its configured name" $ do
            resp <- handleInitialize (Just (ServerName "@ccomb/private")) initRequest
            serverInfoName resp `shouldBe` Just (String "@ccomb/private")

        it "puts the name where an assistant reads it" $ do
            resp <- handleInitialize (Just (ServerName "@ccomb/private")) initRequest
            fmap (T.isInfixOf "@ccomb/private") (instructionsOf resp) `shouldBe` Just True

        it "falls back to the plain engine name when unconfigured" $ do
            resp <- handleInitialize Nothing initRequest
            serverInfoName resp `shouldBe` Just (String "volca")

        it "says nothing about an instance it cannot name" $ do
            resp <- handleInitialize Nothing initRequest
            fmap (T.isInfixOf "instance named") (instructionsOf resp) `shouldBe` Just False

initRequest :: RpcRequest
initRequest = RpcRequest{rpcId = Just (RequestId (Number 1)), rpcMethod = "initialize", rpcParams = Nothing}

-- | Dig @result.serverInfo.name@ out of a JSON-RPC reply.
serverInfoName :: Value -> Maybe Value
serverInfoName v = field "result" v >>= field "serverInfo" >>= field "name"

instructionsOf :: Value -> Maybe Text
instructionsOf v = case field "result" v >>= field "instructions" of
    Just (String t) -> Just t
    _ -> Nothing

field :: Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (fromText k) o
field _ _ = Nothing

severalProductsTools :: Spec
severalProductsTools = describe "a process of several products" $ do
    let toolAsking asking env name args = callTool anonymous{callerAsking = asking} (aeDbManager env) [] Nothing Nothing noRequestId name (KM.fromList (("database", String "authored") : args))
        tool = toolAsking InChat
        held :: AppEnv -> IO Database
        held env = getDatabase (aeDbManager env) "authored" >>= maybe (fail "no authored database") (pure . ldDatabase)
        made name amount more = object (["name" .= (name :: Text), "amount" .= (amount :: Double), "unit" .= ("kg" :: Text)] <> more)
        sold amount = ["price" .= object ["amount" .= (amount :: Double), "unit" .= ("EUR" :: Text)]]
        weighed amount = ["dry_mass" .= object ["amount" .= (amount :: Double), "unit" .= ("kg" :: Text)]]
        share amount = ["share" .= (amount :: Double)]
        three = [made "white sugar" 1 (sold 0.595), made "molasses" 0.253 (sold 0.182), made "dried pulp" 0.373 (sold 0.136)]
        sharing products key = ["products" .= (products :: [Value]), "shared_by" .= (key :: Text)]
        milk = object ["provider" .= supplierPid, "amount" .= (6.67 :: Double)]
        carbonDioxide = object ["flow" .= ("00000000-0000-0003-0000-000000000000" :: Text), "direction" .= ("emission" :: Text), "amount" .= (0.0679 :: Double)]
        factoryUsing input makes = object (["name" .= ("Sugar factory" :: Text), "location" .= ("FR" :: Text), "inputs" .= [input], "biosphere" .= [carbonDioxide]] <> makes)
        factory = factoryUsing milk
        creating env process = tool env "create_activities" [("activities", toJSON [process])]
        editing env args = tool env "edit_exchanges" (("process_id", String writtenKey) : args)
        names = toJSON . map (processRefText . madeHere)
        refusedAs call' env said = do
            before <- held env
            answer <- call' env
            (isError answer, resultText answer) `shouldSatisfy` \(refused, text) -> refused && maybe False (said `T.isInfixOf`) text
            held env >>= sameProcesses before

    it "is created from its products, the answer naming the whole and each product" $
        withFactory $ \written ->
            withWritableDb $ \env -> do
                answer <- creating env (factory (sharing three "price"))
                jsonField "written" answer `shouldBe` Just (names ["white sugar", "molasses", "dried pulp"])
                jsonField "wholeProcesses" answer `shouldBe` Just (toJSON [object ["processId" .= writtenKey, "products" .= names ["white sugar", "molasses", "dried pulp"]]])
                held written >>= \expected -> held env >>= sameProcesses expected

    it "is given other products by set_products, whether or not its client shows forms" $
        forM_ [InChat, InForm mempty] $ \asking ->
            withFactory $ \expected -> withFactory $ \env -> do
                let dried = SharedByProperty DryMass ((\p -> p{apPrice = Nothing, apDryMass = Just (StatedAmount "kg" 0.9)}) <$> threeMade)
                _ <- setProducts (aeDbManager expected) "authored" noOrigin nothingStated writtenKey dried
                answer <- toolAsking asking env "edit_exchanges" [("process_id", String writtenKey), ("set_products", object (sharing [made "white sugar" 1 (weighed 0.9), made "molasses" 0.253 (weighed 0.9), made "dried pulp" 0.373 (weighed 0.9)] "dry mass"))]
                jsonField "products" answer `shouldBe` Just (names ["white sugar", "molasses", "dried pulp"])
                held expected >>= \other -> held env >>= sameProcesses other

    it "has its lines corrected on the whole, the amount a call leaves out asked for beside the one it holds" $
        withFactory $ \env -> do
            let select = object ["kind" .= ("input" :: Text), "provider" .= supplierPid]
                asksBeside now = refusedAs (`editing` [("set_amounts", toJSON [object ["select" .= select]])]) env ("in Sugar factory (FR), now " <> now)
            asksBeside "6.67"
            answer <- editing env [("set_amounts", toJSON [object ["select" .= select, "amount" .= (7 :: Double)]])]
            jsonField "amountsSet" answer `shouldBe` Just (toJSON [1 :: Int])
            asksBeside "7.0"
            refusedAs (`editing` [("add_inputs", toJSON [object ["provider" .= supplierPid]])]) env "added to Sugar factory (FR)"

    it "is read as written by its bare identifier" $
        withFactory $ \env -> do
            shown <- tool env "get_activity" [("process_id", String writtenKey)]
            resultText shown `shouldSatisfy` maybe False ("6.67" `T.isInfixOf`)

    it "refuses set_products beside another change, before any form" $
        withFactory $ \env -> do
            let given = ("set_products", object (sharing (take 2 three) "price"))
            refusedAs (`editing` [given, ("set_name", String "Refinery")]) env "set_products goes alone"
            refusedAs (\e -> toolAsking (InForm mempty) e "edit_exchanges" [("process_id", String writtenKey), given, ("add_inputs", toJSON [object ["provider" .= supplierPid]])]) env "set_products goes alone"
            refusedAs (\e -> tool e "edit_activities" [("edits", toJSON [object ["process_id" .= writtenKey, "set_products" .= snd given]])]) env (writtenKey <> ": set_products goes alone, in a call of edit_exchanges")

    it "takes set_products left null as not given, in an edit of one process or of several" $
        withFactory $ \env -> do
            let restating amount = [("set_products", Null), ("set_amounts", toJSON [object ["select" .= object ["kind" .= ("input" :: Text), "provider" .= supplierPid], "amount" .= (amount :: Double)]])]
            one <- editing env (restating 7)
            (isError one, jsonField "amountsSet" one) `shouldBe` (False, Just (toJSON [1 :: Int]))
            several <- tool env "edit_activities" [("edits", toJSON [Object (KM.fromList (("process_id", String writtenKey) : restating 8))])]
            (isError several, resultText several) `shouldSatisfy` \(refused, text) -> not refused && maybe False ("\"amountsSet\":[1]" `T.isInfixOf`) text

    it "refuses one product shared, naming the argument as the tool spells it" $
        withFactory $ \env -> do
            let shared = sharing (take 1 three) "price"
                said = "shared_by is for two products or more"
            refusedAs (`creating` factory shared) env ("Sugar factory {FR}: " <> said)
            refusedAs (`creating` factoryUsing (object ["provider" .= supplierPid]) shared) env ("Sugar factory {FR}: " <> said)
            refusedAs (`editing` [("set_products", object shared)]) env said

    it "refuses a mass per something else than the unit of its product" $
        withWritableDb $ \empty -> withFactory $ \env ->
            forM_ ["dry_mass", "wet_mass"] $ \field -> do
                let perTonne = field .= object ["amount" .= (750 :: Double), "unit" .= ("kg" :: Text), "per" .= ("t" :: Text)]
                    shared = sharing [made "white sugar" 1 (perTonne : sold 0.595), made "molasses" 0.253 (sold 0.182)] "price"
                    said = "Error in $." <> toText field <> ": parsing Types.StatedAmount(StatedAmount) failed, unknown fields: [\"per\"]"
                refusedAs (`creating` factory shared) empty said
                refusedAs (`editing` [("set_products", object shared)]) env said

    it "refuses a price or a mass set per something else, or beside its object" $
        withFactory $ \env -> do
            let perTonne unit = object ["amount" .= (600 :: Double), "unit" .= (unit :: Text), "per" .= ("t" :: Text)]
                ofSugar value = toJSON [object ["product" .= UUID.toText (prProduct (madeHere "white sugar")), value]]
                misread =
                    [ ("set_prices", ofSugar ("price" .= perTonne "EUR"), "a price set here is for one unit of the product, as its line counts it: to give a price per another unit, edit this process alone, with set_products of edit_exchanges")
                    , ("set_dry_masses", ofSugar ("dryMass" .= perTonne "kg"), "a dry mass set here is for one unit of the product")
                    , ("set_wet_masses", ofSugar ("wetMass" .= perTonne "kg"), "a wet mass set here is for one unit of the product")
                    , ("set_prices", ofSugar ("amount" .= (600 :: Double)), "unknown fields: [\"amount\"]")
                    , ("set_dry_masses", ofSugar ("dry_mass" .= perTonne "kg"), "unknown fields: [\"dry_mass\"]")
                    ]
            forM_ misread $ \(argument, value, said) -> do
                refusedAs (`editing` [(argument, value)]) env said
                refusedAs (\e -> tool e "edit_activities" [("edits", toJSON [object ["process_id" .= writtenKey, argument .= value]])]) env said

    it "refuses a database named in an element of edits, which nobody would read" $
        withFactory $ \env -> do
            let seven = [object ["select" .= object ["kind" .= ("input" :: Text), "provider" .= supplierPid], "amount" .= (7 :: Double)]]
            refusedAs (\e -> tool e "edit_activities" [("edits", toJSON [object ["process_id" .= writtenKey, "database" .= ("another" :: Text), "set_amounts" .= seven]])]) env "unknown field database in an element of \"edits\""

    it "refuses a share under another key, in the words of the HTTP endpoint" $
        withWritableDb $ \env ->
            refusedAs (`creating` factory (sharing [made "white sugar" 1 (share 80), made "molasses" 0.253 (share 20)] "price")) env "Sugar factory {FR}: white sugar has a share, which counts only when the process is shared by shares"

    it "refuses both forms of what a process makes, and neither" $
        withWritableDb $ \env -> do
            let one = ["product_name" .= ("white sugar" :: Text), "product_amount" .= (1 :: Double), "product_unit" .= ("kg" :: Text)]
            forM_ [([], "no product is given: state product_name, product_amount and product_unit, or products"), (one <> ["products" .= three], "products is given beside product_name, product_amount or product_unit: state one form or the other")] $ \(makes, said) ->
                refusedAs (`creating` factory makes) env said

    it "refuses a field misspelt, naming it, rather than leave out what it asks for" $
        withFactory $ \env -> do
            let given = object (sharing three "price")
                seven = toJSON [object ["select" .= object ["kind" .= ("input" :: Text), "provider" .= supplierPid], "amount" .= (7 :: Double)]]
                misspelt = object ["products" .= three, "sharedBy" .= ("price" :: Text)]
            forM_ ["setProducts", "products", "shared_by", "sharedBy"] $ \field -> do
                refusedAs (`editing` [("set_amounts", seven), (field, given)]) env ("unknown field " <> toText field)
                refusedAs (\e -> tool e "edit_activities" [("edits", toJSON [object ["process_id" .= writtenKey, "set_amounts" .= seven, field .= given]])]) env ("unknown field " <> toText field)
            refusedAs (`editing` [("set_products", misspelt)]) env "unknown field sharedBy in set_products"
            refusedAs (`creating` factory ["products" .= three, "sharedBy" .= ("price" :: Text)]) env "unknown field sharedBy"
            refusedAs (`creating` factory (sharing [made "white sugar" 1 ["dryMass" .= object ["amount" .= (1 :: Double), "unit" .= ("kg" :: Text)]]] "dry mass")) env "unknown field dryMass in a product"
            refusedAs (\e -> tool e "create_activities" [("activities", toJSON [toJSON cheese]), ("products", toJSON three)]) env "unknown field products"

    it "names its products and what shares them to the person asked for an amount" $
        withWritableDb $ \env -> do
            asked <- toolAsking (InForm mempty) env "create_activities" [("activities", toJSON [factoryUsing (object ["provider" .= supplierPid]) (sharing three "price")])]
            show asked `shouldContain` "Sugar factory (FR), making white sugar, molasses, dried pulp, shared by price"

    it "is told to be read and corrected by its bare identifier, where the tools take it" $ do
        let processIdOf name = [text | Just tool' <- [toolByName name], Just (String text) <- [field "inputSchema" tool' >>= field "properties" >>= field "process_id" >>= field "description"]]
            bare = "Process ID (activityUUID_productUUID format, or the bare activityUUID of a process of several products)"
        map processIdOf ["get_activity", "edit_exchanges", "get_impacts"] `shouldBe` [[bare], [bare], ["Process ID (activityUUID_productUUID format)"]]
        instructions <- instructionsOf <$> handleInitialize Nothing initRequest
        instructions `shouldSatisfy` maybe False ("or to read and correct a process of several products whole" `T.isInfixOf`)

    it "is described where it is created and where it is edited" $ do
        let schemaOf name = [schema | Just (Object o) <- [toolByName name], Just (Object schema) <- [KM.lookup "inputSchema" o]]
            under key fields = [inner | Object o <- fields, Just inner <- [KM.lookup key o]]
            words' = [toJSON (["price", "wet mass", "dry mass", "shares"] :: [Text])]
            process = under "items" (under "activities" (under "properties" (map Object (schemaOf "create_activities"))))
            given = under "set_products" (under "properties" (map Object (schemaOf "edit_exchanges")))
        under "required" process `shouldBe` [toJSON (["name", "location"] :: [Text])]
        forM_ [process, given] $ \holder ->
            under "enum" (under "shared_by" (under "properties" holder)) `shouldBe` words'
        [sort (map toText (KM.keys fields)) | holder <- [process, given], Object fields <- under "properties" (under "items" (under "products" (under "properties" holder)))]
            `shouldBe` replicate 2 ["amount", "dry_mass", "name", "price", "share", "unit", "wet_mass"]
