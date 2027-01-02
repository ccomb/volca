{-# LANGUAGE OverloadedStrings #-}

{- | Variants made from the processes of another database hold its amounts. They
record where these come from and under which licence, and that licence is asked
when the database leaves the engine.
-}
module RecipeLicenceSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Monad (forM_, void)
import Data.Bifunctor (first)
import Data.Foldable (fold)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Servant (errHTTPCode, runHandler)
import Test.Hspec

import API.DatabaseHandlers (exportDatabaseHandler, packageDatabaseHandler, readRecipesHandler)
import API.Types (DatabaseExportRequest (..))
import App.Env (AppEnv (..), AppM, runApp)
import Config (DatabaseConfig (..))
import Data.JournalFile (noOrigin)
import Database.Edit (ProcessesOf (..), RecipesSent (..), WriteVerb (..), copyDatabase, createDatabase, recipesFrom, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (nothingStated)
import Database.Manager (DatabaseManager (..), DatabaseStatus (..), LoadedDatabase (..), listDatabases, loadDatabase, packagingRefusal, sharingRefusal, unloadDatabase)
import Database.RecipeFile (DatabaseName (..), FileName (..), Recipe (..), Sheets (..), TakenFrom (..), bookSheets, bookTexts, readBook)
import Database.RecipeFrom (Proposal (..))
import Database.RecipeSaid (FileSent, textSent)
import Database.RecipeWrite (RecipesAsked (..))
import RecipeFixture
import RecipeFromSpec (boiler, boilerRef, input)
import Types

spec :: Spec
spec = describe "the licence of what variants are made from" $ do
    recordSpec
    sharingSpec

-- | Every key that an own licence can be written with.
ours :: [Permission] -> Licence
ours refused = LicenceOwn OwnLicence{ownText = "  Ours.\nFor our members.\n", ownRefused = S.fromList refused, ownAttribution = AttributionNotRequired, ownAcceptance = AcceptanceAsked (Counted ReadersNamed)}

recordSpec :: Spec
recordSpec = describe "the recipe" $ do
    it "names the database, the processes and the licence" $
        withTheirs (LicenceStandard CCBY) $ \manager -> do
            files <- prFiles <$> taken manager "model" "theirs" [gas]
            text <- maybe (fail "no recipe") (built . textSent "boiler_gas.toml" Nothing) (M.lookup "boiler_gas.toml" files)
            T.unlines (takeWhile (not . ("[[inputs" `T.isPrefixOf`)) (dropWhile (/= "[[taken_from]]") (filter (not . ("added = " `T.isPrefixOf`)) (T.lines text))))
                `shouldBe` T.unlines ["[[taken_from]]", "database = \"theirs\"", "processes = [\"" <> processRefText gas <> "\"]", "licence = \"CC-BY-4.0\""]
            text `shouldSatisfy` ("added = " `T.isInfixOf`)

    it "names none for a process of its own database" $
        withTheirs (LicenceStandard CCBY) $ \manager -> do
            files <- prFiles <$> taken manager "theirs" "theirs" [gas]
            texts <- built (M.traverseWithKey (`textSent` Nothing) files)
            fold texts `shouldSatisfy` (not . ("taken_from" `T.isInfixOf`))

    forM_ [("no licence", LicenceUnstated), ("a standard licence", LicenceStandard CCBYNC), ("an own licence", ours [Download, ShareModified]), ("an own licence that refuses nothing", ours [])] $ \(what, licence) ->
        it ("gives " <> what <> " back once the database is read again") $
            withTheirs licence $ \manager -> do
                make manager "model" "theirs" [gas]
                void (built =<< unloadDatabase manager "model")
                void (built =<< loadDatabase manager "model")
                sources <- sourcesIn manager "model"
                [(taDatabase one, NE.toList (taProcesses one), taLicence one) | one <- sources] `shouldBe` [(DatabaseName "theirs", [processRefText gas], licence)]

    it "carries the sources of the variants it is made from" $
        withTheirs (ours [Resell]) $ \manager -> do
            make manager "model" "theirs" [gas]
            void (built =<< createDatabase manager "third" ["background"])
            make manager "third" "model" [gas]
            sources <- sourcesIn manager "third"
            [(taDatabase one, taLicence one) | one <- sources] `shouldMatchList` [(DatabaseName "model", LicenceUnstated), (DatabaseName "theirs", ours [Resell])]

    it "is refused without a process, or with a licence that cannot be read" $ do
        let reading entry = either NE.toList (const []) (readBook (M.adjust (<> "\n[[taken_from]]\ndatabase = \"theirs\"\n" <> entry) "farm.toml" chainFiles))
        reading "processes = [\"a\"]\n" `shouldBe` []
        reading "processes = []\n" `shouldBe` ["farm.toml, database theirs: processes is empty"]
        reading "licence = \"CC-BY-4.0\"\n" `shouldBe` ["farm.toml, database theirs: processes is missing"]
        map (T.isInfixOf "expected one of") (reading "processes = [\"a\"]\nlicence = \"GPL\"\n") `shouldBe` [True]

sharingSpec :: Spec
sharingSpec = describe "a database that holds such variants" $ do
    forM_ [(Download, "downloading it"), (ShareModified, "sharing a modified version of it")] $ \(permission, what) ->
        it ("stays on the engine when their licence refuses " <> T.unpack what) $
            withTheirs (ours [permission]) $ \manager -> do
                sharingRefusal manager "model" `shouldReturn` Nothing
                make manager "model" "theirs" [gas]
                let refusal = "model holds variants made from theirs. The licence of theirs does not allow " <> what <> "."
                sharingRefusal manager "model" `shouldReturn` Just refusal
                listed <- listDatabases manager
                [(dsSharingRefusal one, dsCopiedFrom one) | one <- listed, dsName one == "model"] `shouldBe` [(Just refusal, Just [CopiedFrom "theirs" (ours [permission])])]
                statusOf manager (exportDatabaseHandler "model" exporting) `shouldReturn` Just 403
                statusOf manager (packageDatabaseHandler "model" False []) `shouldReturn` Just 403
                -- Making is for oneself: what they hold is still read.
                statusOf manager (readRecipesHandler "model") `shouldReturn` Nothing

    it "leaves under a licence that refuses neither" $
        withTheirs (ours [PublishResults, Resell, PaidApplications]) $ \manager -> do
            make manager "model" "theirs" [gas]
            sharingRefusal manager "model" `shouldReturn` Nothing
            statusOf manager (packageDatabaseHandler "model" False []) `shouldReturn` Nothing

    it "is held to the licence their database has today" $
        withTheirs (ours [Download]) $ \manager -> do
            make manager "model" "theirs" [gas]
            licensed manager "theirs" LicenceUnstated
            sharingRefusal manager "model" `shouldReturn` Nothing
            licensed manager "theirs" (ours [ShareModified])
            sharingRefusal manager "model" >>= (`shouldSatisfy` maybe False ("sharing a modified version" `T.isInfixOf`))

    it "is held to the licence recorded once their database is gone, or another has its name" $
        withTheirs (ours [Download]) $ \manager -> do
            make manager "model" "theirs" [gas]
            let refused = sharingRefusal manager "model" >>= (`shouldSatisfy` maybe False ("downloading" `T.isInfixOf`))
            atomically (modifyTVar' (dmAvailableDbs manager) (M.adjust (\config -> config{dcAdded = Nothing, dcLicence = LicenceUnstated}) "theirs"))
            refused
            atomically (modifyTVar' (dmAvailableDbs manager) (M.delete "theirs"))
            refused

    it "is held to the licence of a database that its source was itself made from" $
        withTheirs (ours [Download]) $ \manager -> do
            make manager "model" "theirs" [gas]
            void (built =<< createDatabase manager "third" ["background"])
            make manager "third" "model" [gas]
            sharingRefusal manager "third" `shouldReturn` Just "third holds variants made from theirs. The licence of theirs does not allow downloading it."

    it "is exported again once the variants are gone, and keeps its package" $
        withTheirs (ours [Download]) $ \manager -> do
            make manager "model" "theirs" [gas]
            files <- M.keys . maybe M.empty (bookTexts . rsBook . dbRecipes . ldDatabase) . M.lookup "model" <$> readTVarIO (dmLoadedDbs manager)
            sent manager "model" (M.fromList [(file, Nothing) | file <- files])
            sharingRefusal manager "model" `shouldReturn` Nothing
            statusOf manager (exportDatabaseHandler "model" exporting) `shouldReturn` Nothing
            -- A package carries the history, which still holds their amounts.
            packagingRefusal manager "model" `shouldReturn` Right (Just "The history of model holds variants made from theirs, since removed. The licence of theirs does not allow downloading it.")
            statusOf manager (packageDatabaseHandler "model" False []) `shouldReturn` Just 403

    it "asks the original of a modified copy whether a modified version can be shared" $
        withTheirs (ours [ShareModified]) $ \manager -> do
            void (built =<< copyDatabase manager "theirs" "copy")
            void (built =<< loadDatabase manager "copy")
            void (built . first refusalMessage =<< writeActivities manager "copy" noOrigin nothingStated CreateActivities [boiler "oil" "IN" [input heatRef 3]])
            sharingRefusal manager "copy" >>= (`shouldSatisfy` maybe False ("sharing a modified version" `T.isInfixOf`))
  where
    exporting :: DatabaseExportRequest
    exporting = DatabaseExportRequest "ecospold2" Nothing Nothing Nothing Nothing Nothing

gas :: ProcessRef
gas = boilerRef "gas" "IN"

-- | An engine where "theirs", under this licence, holds a boiler written by hand, and "model" holds nothing.
withTheirs :: Licence -> (DatabaseManager -> IO a) -> IO a
withTheirs licence act = withEmptyModel $ \manager -> do
    void (built =<< createDatabase manager "theirs" ["background"])
    void (built . first refusalMessage =<< writeActivities manager "theirs" noOrigin nothingStated CreateActivities [boiler "gas" "IN" [input heatRef 3]])
    licensed manager "theirs" licence
    act manager

licensed :: DatabaseManager -> Text -> Licence -> IO ()
licensed manager name licence = atomically (modifyTVar' (dmAvailableDbs manager) (M.adjust (\config -> config{dcLicence = licence}) name))

-- | The variants that these processes of one database make in another.
taken :: DatabaseManager -> Text -> Text -> [ProcessRef] -> IO Proposal
taken manager holding source refs = do
    ids <- maybe (fail "no process") pure (NE.nonEmpty (map processRefText refs))
    built . first refusalMessage =<< recipesFrom manager holding ProcessesOf{poProcesses = ids, poElsewhere = Just source}

sent :: DatabaseManager -> Text -> M.Map FileName (Maybe FileSent) -> IO ()
sent manager name files = void (built . first refusalMessage =<< writeRecipes manager name noOrigin RecipesSent{stStated = nothingStated, stAsked = RecipesAsked{raFiles = files, raTakeOver = [], raKeep = []}})

make :: DatabaseManager -> Text -> Text -> [ProcessRef] -> IO ()
make manager holding source refs = taken manager holding source refs >>= sent manager holding . M.map Just . prFiles

sourcesIn :: DatabaseManager -> Text -> IO [TakenFrom]
sourcesIn manager name = do
    held <- M.lookup name <$> readTVarIO (dmLoadedDbs manager)
    pure (foldMap (concatMap rcTakenFrom . M.elems . shRecipes . bookSheets . rsBook . dbRecipes . ldDatabase) held)

statusOf :: DatabaseManager -> AppM a -> IO (Maybe Int)
statusOf manager handler = either (Just . errHTTPCode) (const Nothing) <$> runHandler (runApp env handler)
  where
    env :: AppEnv
    env = AppEnv{aeDbManager = manager, aeMaxTreeDepth = 5, aePassword = Nothing, aeHostingConfig = Nothing, aeClassificationPresets = [], aeDataVersion = Nothing, aeUsageLog = Nothing, aeReader = Nothing, aeAuthor = Nothing}
