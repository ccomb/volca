{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A request that fails answers with an HTTP error, never with a 200 whose
body says it failed.

A client that reads the status alone (curl -f, a script, an older client)
would otherwise take a load that never happened for one that did. Each handler
below is given a name that exists nowhere, on a writable instance.
-}
module FailureStatusSpec (spec) where

import API.Types (ActivityWriteResponse (..), CreateRequest (..), DatabaseHistoryEntry (..), DatabaseStatusAPI (..), DeriveRequest (..), LoadDatabaseResponse (..), UploadChunk (..))
import Control.Exception (AsyncException (HeapOverflow), Exception, SomeException, toException)
import Data.Aeson (Value (..), eitherDecode, toJSON)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec
import TestHelpers (withScratchDataDir)

import API.DatabaseHandlers (
    RefDataKind (..),
    copyDatabaseHandler,
    createDatabaseHandler,
    databaseHistoryHandler,
    deleteDatabaseHandler,
    deleteMethodHandler,
    deleteRefData,
    deriveDatabaseHandler,
    faultSentence,
    finalizeDatabaseHandler,
    loadDatabaseHandler,
    loadRefData,
    unloadDatabaseHandler,
    unloadRefData,
    uploadDatabaseHandler,
    uploadMethodHandler,
 )
import API.Routes (loadMethodCollectionHandler, unloadMethodCollectionHandler)
import App.Env (AppEnv (..), AppM, runApp)
import Config (HostingConfig (..), defaultConfig)
import Database.Manager (CachePolicy (..), initDatabaseManager)
import Database.UploadedDatabase (getDatabaseUploadsDir, getMethodUploadsDir)
import Servant (ServerError (..), runHandler)
import Servant.Types.SourceT (source)
import System.Directory (listDirectory)
import Zip (zipFiles)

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

-- | The status and body a handler failed with, or 'Nothing' when it answered 200.
failure :: AppEnv -> AppM a -> IO (Maybe (Int, String))
failure env h = either (\e -> Just (errHTTPCode e, BSL.unpack (errBody e))) (const Nothing) <$> runHandler (runApp env h)

failing :: [(String, AppEnv -> IO (Maybe (Int, String)))]
failing =
    [ ("load", (`failure` loadDatabaseHandler "nope"))
    , ("unload", (`failure` unloadDatabaseHandler "nope"))
    , ("delete", (`failure` deleteDatabaseHandler "nope"))
    , ("copy", (`failure` copyDatabaseHandler "nope" "nope-copy"))
    , ("derive", (`failure` deriveDatabaseHandler "nope" "nope-derived" DeriveRequest{drParent = Just True, drSystemModel = Nothing}))
    , ("create", (`failure` createDatabaseHandler "nope-new" (CreateRequest ["nope"] Nothing)))
    , ("finalize", (`failure` finalizeDatabaseHandler "nope"))
    , ("upload", (`failure` uploadDatabaseHandler (Just "nope") Nothing (source [])))
    , ("upload without a name", (`failure` uploadDatabaseHandler Nothing Nothing (source [])))
    , ("upload-method", (`failure` uploadMethodHandler (Just "nope") Nothing Nothing (source [])))
    , ("load-method", (`failure` loadMethodCollectionHandler "nope"))
    , ("unload-method", (`failure` unloadMethodCollectionHandler "nope"))
    , ("delete-method", (`failure` deleteMethodHandler "nope"))
    , ("load-refdata", (`failure` loadRefData FlowSynonyms "nope"))
    , ("unload-refdata", (`failure` unloadRefData FlowSynonyms "nope"))
    , ("delete-refdata", (`failure` deleteRefData FlowSynonyms "nope"))
    ]

-- | Hosting that has already spent its upload budget.
noUploadsLeft :: HostingConfig
noUploadsLeft =
    HostingConfig
        { hcMaxUploads = 0
        , hcMaxUploadMb = -1
        , hcMaxLoadedUploads = -1
        , hcApiAccess = True
        , hcReadOnly = False
        , hcReadOnlyMessage = ""
        , hcUpgradeUpload = "Upgrade to upload."
        , hcUpgradeApi = ""
        , hcUpgradeVmSize = ""
        , hcMaxBatchActivities = Nothing
        , hcMaxTopFlows = Nothing
        , hcMaxConcurrentScoring = Nothing
        }

-- | The kill a stopping server sends its request threads, around what stopped it.
newtype KilledByThreadManager = KilledByThreadManager (Maybe SomeException)
    deriving (Show)

instance Exception KilledByThreadManager

spec :: Spec
spec = describe "A failed request" $ do
    it "says the memory ran out, not the kill the stopping server sent" $ do
        let sentence :: (Exception e) => e -> String
            sentence = T.unpack . faultSentence "Server exception" . toException
        sentence (KilledByThreadManager (Just (toException HeapOverflow))) `shouldContain` "more memory"
        sentence HeapOverflow `shouldContain` "more memory"
        sentence (userError "disk full") `shouldBe` "Server exception: user error (disk full)"

    it "answers 400 with the engine's reason, on every route that used to say it in a 200" $
        withScratchDataDir $ do
            env <- envWith Nothing
            results <- mapM (\(name, run) -> (,) name . fmap fst <$> run env) failing
            results `shouldBe` [(name, Just 400) | (name, _) <- failing]

    it "names what was not found in the body" $ do
        env <- envWith Nothing
        failure env (loadDatabaseHandler "nope") >>= \case
            Just (_, body) -> body `shouldContain` "nope"
            Nothing -> expectationFailure "the load of a missing database answered 200"

    it "says why a workbook sent as a method collection does not open, and keeps nothing of it" $
        withScratchDataDir $ do
            env <- envWith Nothing
            let archive = either (error . T.unpack) BSL.toStrict (zipFiles [("factors.xlsx", "not a workbook")])
                send = failure env (uploadMethodHandler (Just "factors") Nothing Nothing (source [UploadChunk archive]))
            send >>= \case
                Just (status, body) -> do
                    status `shouldBe` 400
                    body `shouldContain` "factors.xlsx does not open as a workbook"
                Nothing -> expectationFailure "an upload holding no readable method answered 200"
            (listDirectory =<< getMethodUploadsDir) `shouldReturn` []

    it "answers 403 when the hosting quota refuses it" $
        withScratchDataDir $ do
            env <- envWith (Just noUploadsLeft)
            fmap fst <$> failure env (uploadDatabaseHandler (Just "nope") Nothing (source [])) `shouldReturn` Just 403
            fmap fst <$> failure env (copyDatabaseHandler "nope" "nope-copy") `shouldReturn` Just 403
            fmap fst <$> failure env (createDatabaseHandler "nope-new" (CreateRequest ["nope"] Nothing)) `shouldReturn` Just 403

    it "creates a database that depends on none, blank names aside" $
        withScratchDataDir $ do
            env <- envWith Nothing
            failure env (createDatabaseHandler "kiln" (CreateRequest [" "] Nothing)) `shouldReturn` Nothing

    it "refuses the body of a create that does not say what it depends on" $ do
        fmap crDepends (eitherDecode "{}" :: Either String CreateRequest) `shouldSatisfy` isLeft
        fmap crDepends (eitherDecode "{\"depends\":[]}") `shouldBe` (Right [] :: Either String [Text])

    it "refuses the body of a create with a field it does not know, rather than create an empty database" $
        fmap crDepends (eitherDecode "{\"depends\":[],\"writes\":{\"activities\":[]}}" :: Either String CreateRequest) `shouldSatisfy` isLeft

    describe "a database created with its first process" $ do
        let creating :: BSL.ByteString -> CreateRequest
            creating unit =
                either error id . eitherDecode $
                    "{\"depends\":[],\"write\":{\"note\":\"Measured at the kiln\",\"activities\":[{\"name\":\"Brick firing\",\"location\":\"FR\",\"description\":[],\"productName\":\"brick\",\"productAmount\":1,\"productUnit\":\""
                        <> unit
                        <> "\",\"inputs\":[],\"biosphere\":[],\"wasteOutputs\":[]}]}}"
            answer env = either (fail . BSL.unpack . errBody) pure =<< runHandler (runApp env (createDatabaseHandler "kiln" (creating "kg")))

        it "holds it, says under which identity, and keeps the reason given" $
            withScratchDataDir $ do
                env <- envWith Nothing
                made <- answer env
                dsaActivityCount (ldrDatabase made) `shouldBe` 1
                fmap (length . awpWritten) (ldrWrite made) `shouldBe` Just 1
                history <- runHandler (runApp env (databaseHistoryHandler "kiln"))
                either (const []) (map dheNote) history `shouldBe` [Just "Measured at the kiln"]

        it "is not created when the process is refused, so its name stays free" $
            withScratchDataDir $ do
                env <- envWith Nothing
                failure env (createDatabaseHandler "kiln" (creating "kgg")) >>= \case
                    Just (status, body) -> do
                        status `shouldBe` 400
                        body `shouldContain` "kgg"
                    Nothing -> expectationFailure "a process in a unit nobody knows was written"
                (listDirectory =<< getDatabaseUploadsDir) `shouldReturn` []
                failure env (loadDatabaseHandler "kiln") >>= (`shouldBe` Just 400) . fmap fst
                made <- answer env
                dsaActivityCount (ldrDatabase made) `shouldBe` 1

        it "says nothing of a write where none was asked" $
            withScratchDataDir $ do
                env <- envWith Nothing
                made <- runHandler (runApp env (createDatabaseHandler "kiln" (CreateRequest [] Nothing)))
                case toJSON <$> made of
                    Right (Object fields) -> KM.member "write" fields `shouldBe` False
                    _ -> expectationFailure "an empty database was refused"

    it "answers 413 when the upload is larger than the plan allows" $
        withScratchDataDir $ do
            env <- envWith (Just noUploadsLeft{hcMaxUploads = -1, hcMaxUploadMb = 1})
            let twoMegabytes = source [UploadChunk (BS.replicate (2 * 1024 * 1024) 0)]
            fmap fst <$> failure env (uploadDatabaseHandler (Just "big") Nothing twoMegabytes) `shouldReturn` Just 413
