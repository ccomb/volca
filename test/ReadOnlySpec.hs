{-# LANGUAGE OverloadedStrings #-}

{- | A read-only instance changes nothing, and answers every question but one.

One server can be reached by many unrelated callers. Loading, unloading,
uploading and deleting all act on process-wide state, so any one caller doing
them acts on behalf of all the others. These specs pin the refusal on both
surfaces that reach that state, the REST handlers and the MCP tools, and
check that analysis is left alone. The question refused is what an emission no
line holds yet would count in. It changes nothing, but each time takes several
seconds of every core, anybody could ask it there, and nobody can write there.

The middleware guarding @/api/v1/shutdown@ and @/api/v1/idle-timeout@ lives in
the executable, so it is covered end-to-end in "ServerSpec" instead.
-}
module ReadOnlySpec (hosting, isToolError, spec, toolText) where

import Data.Aeson (Value (..))
import qualified Data.Aeson.KeyMap as KM
import Data.Foldable (toList)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Test.Hspec
import TestHelpers (withScratchDataDir)

import API.DatabaseHandlers (
    RefDataKind (..),
    addDependencyHandler,
    copyDatabaseHandler,
    createActivitiesHandler,
    createDatabaseHandler,
    deleteActivitiesHandler,
    deleteDatabaseHandler,
    deleteMethodHandler,
    deleteRefData,
    dropScenarioHandler,
    editActivitiesHandler,
    editDatabaseParametersHandler,
    editExchangesHandler,
    editFlowsHandler,
    finalizeDatabaseHandler,
    getDatabases,
    installMethodCollectionHandler,
    loadDatabaseHandler,
    loadRefData,
    relinkDatabaseHandler,
    removeDependencyHandler,
    replaceActivityHandler,
    saveScenarioHandler,
    setDataPathHandler,
    supplyMissingHandler,
    unloadDatabaseHandler,
    unloadRefData,
    uploadDatabaseHandler,
    uploadMethodHandler,
    uploadRefData,
    writeRecipesHandler,
 )
import API.MCP (callTool, noRequestId, toolDefinitions)
import API.MethodEditHandlers (copyMethodCollectionHandler, createMethodCollectionHandler, editMethodCategoriesHandler, editMethodFactorsHandler, editScoringSetsHandler, methodHistoryHandler, undoMethodEditHandler)
import API.Resources (Resource (..), allResources, resourceMutates)
import API.Routes (getHosting, loadMethodCollectionHandler, newFlowFactorsHandler, unloadMethodCollectionHandler)
import API.Types (
    ActivitiesEditRequest (..),
    ActivityInput (..),
    ActivityWriteRequest (..),
    CategoryEditOp (..),
    CategoryEditRequest (..),
    CreateRequest (..),
    DeleteSelectionRequest (..),
    ExchangeEditRequest (..),
    FactorEditOp (..),
    FactorEditRequest (..),
    FlowsEditRequest (..),
    MadeInput (..),
    NewFlowsRequest (..),
    ParametersEditRequest (..),
    RecipesWriteRequest (..),
    RelinkRequest (..),
    ScenarioSaveRequest (..),
    ScoringEditOp (..),
    ScoringEditRequest (..),
    SupplyMissingRequest (..),
 )
import App.Env (AppEnv (..), runApp)
import Config (HostingConfig (..), ReadOnly (..), defaultConfig, hostingReadOnly, readOnlyRefusal, readOnlyRefusalFor)
import Database.Manager (CachePolicy (..), initDatabaseManager)
import Servant (ServerError (..), runHandler)
import Servant.Types.SourceT (source)
import Usage (anonymous)

-- | Hosting config differing only in its read-only stance.
hosting :: Bool -> HostingConfig
hosting ro =
    HostingConfig
        { hcMaxUploads = -1
        , hcMaxUploadMb = -1
        , hcMaxLoadedUploads = -1
        , hcApiAccess = True
        , hcReadOnly = ro
        , hcReadOnlyMessage = ""
        , hcUpgradeUpload = ""
        , hcUpgradeApi = ""
        , hcUpgradeVmSize = ""
        , hcMaxBatchActivities = Nothing
        , hcMaxTopFlows = Nothing
        , hcMaxConcurrentScoring = Nothing
        }

-- | Build an environment whose only interesting knob is the hosting stance.
envWith :: Maybe HostingConfig -> IO AppEnv
envWith hc = do
    manager <- initDatabaseManager defaultConfig NoCache
    pure
        AppEnv
            { aeDbManager = manager
            , aeMaxTreeDepth = 5
            , aePassword = Nothing
            , aeHostingConfig = hc
            , aeClassificationPresets = []
            , aeDataVersion = Nothing
            , aeUsageLog = Nothing
            , aeReader = Nothing
            , aeAuthor = Nothing
            }

-- | The HTTP status a handler failed with, or 'Nothing' when it succeeded.
statusOf :: Either ServerError a -> Maybe Int
statusOf = either (Just . errHTTPCode) (const Nothing)

{- | Every REST handler a read-only instance refuses, named, applied to
arguments that never have to be valid: the refusal must come before the handler
looks at whether the database exists, so a missing database and a refused
request stay distinguishable.
-}
refusedHandlers :: [(String, AppEnv -> IO (Maybe Int))]
refusedHandlers =
    [ ("load", run (loadDatabaseHandler "nope"))
    , ("unload", run (unloadDatabaseHandler "nope"))
    , ("delete", run (deleteDatabaseHandler "nope"))
    , ("copy", run (copyDatabaseHandler "nope" "nope-copy"))
    , ("create", run (createDatabaseHandler "nope-new" (CreateRequest ["nope"] Nothing)))
    , ("relink", run (relinkDatabaseHandler "nope" (RelinkRequest Nothing Nothing)))
    , ("delete-selection", run (deleteActivitiesHandler "nope" everything))
    , ("add-dependency", run (addDependencyHandler "nope" "dep"))
    , ("remove-dependency", run (removeDependencyHandler "nope" "dep"))
    , ("finalize", run (finalizeDatabaseHandler "nope"))
    , ("upload", run (uploadDatabaseHandler (Just "nope") Nothing (source [])))
    , ("create-activities", run (createActivitiesHandler "nope" (ActivityWriteRequest [] Nothing Nothing)))
    , ("replace-activity", run (replaceActivityHandler "nope" "id" Nothing Nothing nothingInParticular))
    , ("edit-exchanges", run (editExchangesHandler "nope" "id" noEdits))
    , ("edit-activities", run (editActivitiesHandler "nope" (ActivitiesEditRequest [] Nothing Nothing)))
    , ("supply-missing", run (supplyMissingHandler "nope" (SupplyMissingRequest "barley" Nothing "a_b" Nothing Nothing)))
    , ("edit-database-parameters", run (editDatabaseParametersHandler "nope" (ParametersEditRequest [] [] Nothing Nothing)))
    , ("edit-flows", run (editFlowsHandler "nope" (FlowsEditRequest [] [] Nothing Nothing)))
    , ("write-recipes", run (writeRecipesHandler "nope" (RecipesWriteRequest M.empty Nothing Nothing Nothing Nothing)))
    , ("new-flow-factors", run (newFlowFactorsHandler "nope" (NewFlowsRequest [] Nothing Nothing)))
    , ("save-scenario", run (saveScenarioHandler "nope" "high salt" (ScenarioSaveRequest [])))
    , ("drop-scenario", run (dropScenarioHandler "nope" "high salt"))
    , ("set-data-path", run (setDataPathHandler "nope" Null))
    , ("upload-method", run (uploadMethodHandler (Just "nope") Nothing Nothing (source [])))
    , ("install-method", run (installMethodCollectionHandler "nope"))
    , ("delete-method", run (deleteMethodHandler "nope"))
    , ("load-method", run (loadMethodCollectionHandler "nope"))
    , ("unload-method", run (unloadMethodCollectionHandler "nope"))
    , ("load-refdata", run (loadRefData FlowSynonyms "nope"))
    , ("unload-refdata", run (unloadRefData FlowSynonyms "nope"))
    , ("delete-refdata", run (deleteRefData FlowSynonyms "nope"))
    , ("upload-refdata", run (uploadRefData FlowSynonyms (Just "nope") Nothing (source [])))
    , ("copy-method", run (copyMethodCollectionHandler "nope" "nope-copy"))
    , ("create-method", run (createMethodCollectionHandler "nope-new"))
    , ("edit-method-factors", run (editMethodFactorsHandler "nope" (FactorEditRequest SetOne Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)))
    , ("edit-method-categories", run (editMethodCategoriesHandler "nope" (CategoryEditRequest AddCategoryOp Nothing (Just "x") (Just "kg") Nothing Nothing Nothing)))
    , ("edit-scoring-sets", run (editScoringSetsHandler "nope" (ScoringEditRequest RemoveSetOp "x" Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing)))
    , ("undo-method-edit", run (undoMethodEditHandler "nope" Nothing))
    ]
  where
    run h env = statusOf <$> runHandler (runApp env h)
    noEdits =
        ExchangeEditRequest
            { eerRemove = []
            , eerSetAmounts = []
            , eerAddInputs = []
            , eerAddBiosphere = []
            , eerAddWasteOutputs = []
            , eerSetName = Nothing
            , eerSetLocation = Nothing
            , eerSetDescription = Nothing
            , eerSetDocumentation = []
            , eerSetClassifications = []
            , eerSetDates = []
            , eerSetEdition = []
            , eerSetQualityRating = []
            , eerSetParameters = []
            , eerSetFormulas = []
            , eerSetPrices = []
            , eerSetDryMasses = []
            , eerSetWetMasses = []
            , eerSetSuppliers = []
            , eerSetComments = []
            , eerRemoveParameters = []
            , eerSetProducts = Nothing
            , eerNote = Nothing
            , eerSource = Nothing
            }
    nothingInParticular =
        ActivityInput
            { aiName = ""
            , aiLocation = ""
            , aiDescription = []
            , aiDocumentation = Nothing
            , aiClassifications = Nothing
            , aiDates = Nothing
            , aiEdition = Nothing
            , aiQualityRating = Nothing
            , aiMakes = MakesOne "" 0 ""
            , aiInputs = []
            , aiBiosphere = []
            , aiWasteOutputs = []
            }
    everything =
        DeleteSelectionRequest
            { dsqName = Nothing
            , dsqLocation = Nothing
            , dsqProduct = Nothing
            , dsqClassifications = []
            , dsqExact = Nothing
            , dsqKeep = []
            , dsqExtra = []
            , dsqIds = Just []
            , dsqNote = Nothing
            , dsqSource = Nothing
            , dsqExcludeName = Nothing
            , dsqExcludeLocation = Nothing
            , dsqSpare = False
            , dsqDryRun = Nothing
            }

-- | Whether an MCP reply is flagged as an error.
isToolError :: Value -> Bool
isToolError (Object o) = case KM.lookup "result" o of
    Just (Object r) -> KM.lookup "isError" r == Just (Bool True)
    _ -> False
isToolError _ = False

-- | The sentence an MCP reply carries.
toolText :: Value -> Maybe Text
toolText v = do
    Object o <- Just v
    Object r <- KM.lookup "result" o
    Array content <- KM.lookup "content" r
    Object c <- listToMaybe (toList content)
    String t <- KM.lookup "text" c
    pure t

spec :: Spec
spec = do
    describe "Config" $ do
        it "an instance is writable unless hosting says otherwise" $ do
            hostingReadOnly Nothing `shouldBe` ReadOnly False
            hostingReadOnly (Just (hosting False)) `shouldBe` ReadOnly False
            hostingReadOnly (Just (hosting True)) `shouldBe` ReadOnly True

        it "refuses with the operator's words when configured, the default otherwise" $ do
            readOnlyRefusalFor Nothing `shouldBe` readOnlyRefusal
            readOnlyRefusalFor (Just (hosting True)) `shouldBe` readOnlyRefusal
            readOnlyRefusalFor (Just ((hosting True){hcReadOnlyMessage = "Ask the operator."}))
                `shouldBe` "Ask the operator."

        it "treats a whitespace-only message as unset, never refusing blankly" $
            readOnlyRefusalFor (Just ((hosting True){hcReadOnlyMessage = " \n"}))
                `shouldBe` readOnlyRefusal

    describe "Resource registry" $
        it "counts exactly the operations that change shared state as mutations" $
            filter resourceMutates allResources `shouldBe` [LoadDatabase, UnloadDatabase, DeriveDatabase, CreateDatabase, CreateActivities, EditExchanges, EditActivities, SupplyMissing, EditDatabaseParameters, EditFlows, WriteRecipes, SaveScenario, DropScenario, LoadMethodCollection, CopyMethodCollection, CreateMethodCollection, EditMethodFactors, EditMethodCategories, EditMethodScoringSets, UndoMethodEdit]

    describe "REST handlers under read_only" $ do
        it "refuse every change, and the one question, with 403" $
            withScratchDataDir $ do
                env <- envWith (Just (hosting True))
                results <- mapM (\(name, run) -> (,) name <$> run env) refusedHandlers
                results `shouldBe` [(name, Just 403) | (name, _) <- refusedHandlers]

        it "carry the operator's message in the refusal body when configured" $ do
            env <- envWith (Just ((hosting True){hcReadOnlyMessage = "Ask the operator."}))
            result <- runHandler (runApp env (loadDatabaseHandler "nope"))
            case result of
                Left err -> errBody err `shouldBe` "Ask the operator."
                Right _ -> expectationFailure "the mutation was not refused"

        it "still answer a read-only endpoint" $ do
            env <- envWith (Just (hosting True))
            listed <- runHandler (runApp env getDatabases)
            statusOf listed `shouldBe` Nothing
            history <- runHandler (runApp env (methodHistoryHandler "plain-indicators"))
            statusOf history `shouldBe` Nothing

        it "never answer 403 on a writable instance" $
            -- The scratch dir keeps the upload handlers, which really write,
            -- out of the working tree.
            withScratchDataDir $ do
                env <- envWith (Just (hosting False))
                results <- mapM (\(name, run) -> (,) name <$> run env) refusedHandlers
                map snd results `shouldNotContain` [Just 403]

    describe "MCP tools under read_only" $ do
        it "refuse the state-changing tools" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            let call name =
                    callTool anonymous manager [] (Just (hosting True)) Nothing noRequestId name $
                        KM.singleton "database" (String "nope")
            loadResp <- call "load_database"
            unloadResp <- call "unload_database"
            isToolError loadResp `shouldBe` True
            isToolError unloadResp `shouldBe` True

        it "refuse with the operator's words when configured" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            resp <-
                callTool anonymous manager [] (Just ((hosting True){hcReadOnlyMessage = "Ask the operator."})) Nothing noRequestId "load_database" $
                    KM.singleton "database" (String "nope")
            isToolError resp `shouldBe` True
            toolText resp `shouldBe` Just "Ask the operator."

        it "refuse a name the registry does not declare as unknown, not as read-only" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            resp <- callTool anonymous manager [] (Just (hosting True)) Nothing noRequestId "no_such_tool" KM.empty
            isToolError resp `shouldBe` True
            toolText resp `shouldBe` Just "Unknown tool: no_such_tool"

        it "still answer a read-only tool" $ do
            manager <- initDatabaseManager defaultConfig NoCache
            listed <- callTool anonymous manager [] (Just (hosting True)) Nothing noRequestId "list_databases" KM.empty
            isToolError listed `shouldBe` False

        it "hide the state-changing tools from tools/list" $ do
            let names ro = [n | Object o <- toolDefinitions ro, Just (String n) <- [KM.lookup "name" o]]
            names (ReadOnly True) `shouldNotContain` ["load_database"]
            names (ReadOnly True) `shouldNotContain` ["unload_database"]
            names (ReadOnly True) `shouldNotContain` ["create_method_collection"]
            names (ReadOnly False) `shouldContain` ["create_method_collection"]
            names (ReadOnly True) `shouldNotContain` ["write_recipes"]
            names (ReadOnly True) `shouldContain` ["list_databases"]
            names (ReadOnly True) `shouldContain` ["get_recipes"]
            names (ReadOnly True) `shouldContain` ["get_recipe_lines"]
            names (ReadOnly True) `shouldContain` ["compare_variants"]
            names (ReadOnly True) `shouldContain` ["try_recipes"]
            names (ReadOnly True) `shouldContain` ["get_recipe_sheet"]
            names (ReadOnly True) `shouldContain` ["propose_recipes"]
            names (ReadOnly False) `shouldContain` ["load_database"]
            names (ReadOnly False) `shouldContain` ["write_recipes"]

    describe "GET /api/v1/hosting" $ do
        let messageReported hc = do
                env <- envWith (Just hc)
                result <- runHandler (runApp env getHosting)
                pure $ case result of
                    Right (Object o) -> KM.lookup "read_only_message" o
                    _ -> Nothing

        it "reports the sentence a refusal will actually carry" $ do
            messageReported (hosting True) `shouldReturn` Just (String readOnlyRefusal)
            messageReported ((hosting True){hcReadOnlyMessage = "Ask the operator."})
                `shouldReturn` Just (String "Ask the operator.")

        it "reports no message on a writable instance, even a leftover one" $
            messageReported ((hosting False){hcReadOnlyMessage = "leftover"})
                `shouldReturn` Just (String "")
