{-# LANGUAGE OverloadedStrings #-}

{- | An uploaded reference table lives in one directory under the data
directory: the upload writes it there, the next start finds it there, and a
delete removes it from there.
-}
module RefDataUploadSpec (spec) where

import Data.Bifunctor (bimap)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import Data.Text (Text)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.Environment (getEnv)
import System.FilePath ((</>))
import Test.Hspec
import TestHelpers (withScratchDataDir)

import API.DatabaseHandlers (RefDataKind (..), deleteRefData, downloadRefDataHandler, loadRefData, refDataRows, refDataRowsHandler, uploadRefData)
import API.Types (BinaryContent (..), RefDataRowsResponse (..), UploadChunk (..), UploadResponse (..))
import App.Env (AppEnv (..), runApp)
import Config (defaultConfig)
import Database.Manager (CachePolicy (..), DatabaseLoadStatus (..), RefDataStatus (..), SynonymOrigin (..), autoCreateFlowSynonyms, initDatabaseManager, listFlowSynonyms, listUnitDefs)
import Servant (ServerError (..), getResponse, runHandler)
import Servant.Types.SourceT (source)

envFor :: IO AppEnv
envFor = do
    manager <- initDatabaseManager defaultConfig NoCache
    pure
        AppEnv
            { aeDbManager = manager
            , aeMaxTreeDepth = 5
            , aePassword = Nothing
            , aeHostingConfig = Nothing
            , aeClassificationPresets = []
            , aeDataVersion = Nothing
            , aeUsageLog = Nothing
            , aeReader = Nothing
            , aeAuthor = Nothing
            }

spec :: Spec
spec = do
    describe "The built-in unit table" $
        it "downloads as the table the engine reads" $
            withScratchDataDir $ do
                env <- envFor
                response <- runHandler (runApp env (downloadRefDataHandler UnitDefs "Default units")) >>= either (fail . show) pure
                let BinaryContent csv = getResponse response
                take 2 (BSL.lines csv) `shouldBe` ["name,dimension,factor", "kg,mass,1.0"]
    describe "The rows of a reference table" $ do
        it "are the built-in unit table, header apart" $
            withScratchDataDir $ do
                env <- envFor
                RefDataRowsResponse header rows <- runHandler (runApp env (refDataRowsHandler UnitDefs "Default units")) >>= either (fail . show) pure
                header `shouldBe` ["name", "dimension", "factor"]
                take 1 rows `shouldBe` [["kg", "mass", "1.0"]]
        it "are each as wide as the header, the built-in compartments' optional kind included" $
            withScratchDataDir $ do
                env <- envFor
                RefDataRowsResponse header rows <- runHandler (runApp env (refDataRowsHandler CompartmentMappings "Default compartment mapping")) >>= either (fail . show) pure
                length header `shouldBe` 7
                rows `shouldSatisfy` all ((== 7) . length)
        it "end a short row in empty cells, and widen the header for a wider row" $ do
            fmap rdrRows (refDataRows "a,b,c\n1,2\n") `shouldBe` Right [["1", "2", ""]]
            fmap (\r -> (rdrHeader r, rdrRows r)) (refDataRows "name1,name2\nfoo,bar,input\n")
                `shouldBe` Right (["name1", "name2", ""], [["foo", "bar", "input"]])
    describe "An uploaded reference table" $ do
        -- The table is registered under the name the user typed and written
        -- under a slug of it: the delete must find the slug.
        it "is removed from disk when deleted under the name it was uploaded with" $
            withScratchDataDir $ do
                dataDir <- getEnv "VOLCA_DATA_DIR"
                env <- envFor
                let dir = dataDir </> "uploads" </> "flow-synonyms" </> "my-synonyms"
                    csv = source [UploadChunk (BS.pack "name1,name2\nalpha,beta\n")]
                    run h = runHandler (runApp env h) >>= either (fail . show) pure
                _ <- run (uploadRefData FlowSynonyms (Just "My Synonyms") Nothing csv)
                doesDirectoryExist dir `shouldReturn` True
                _ <- run (deleteRefData FlowSynonyms "My Synonyms")
                doesDirectoryExist dir `shouldReturn` False
        it "is answered by the name later calls take" $
            withScratchDataDir $ do
                env <- envFor
                let run h = runHandler (runApp env h) >>= either (fail . show) pure
                uploaded <- run (uploadRefData FlowSynonyms (Just "My Synonyms") Nothing (source synonyms))
                answers <- traverse (runHandler . runApp env . loadRefData FlowSynonyms) (uprSlug uploaded)
                either (Left . errHTTPCode) (Right . const ()) <$> answers `shouldBe` Just (Right ())
        it "keeps its name and its description when the engine starts again" $
            withScratchDataDir $ do
                env <- envFor
                let described = Just "Line one\nand \"two\", in C:\\tables"
                    named = fmap (\s -> (rdsName s, rdsDescription s)) . filter rdsIsUploaded <$> (listFlowSynonyms . aeDbManager =<< envFor)
                _ <- runHandler (runApp env (uploadRefData FlowSynonyms (Just "My Synonyms") described (source synonyms))) >>= either (fail . show) pure
                autoCreateFlowSynonyms (aeDbManager env) "ef" (SynonymOrigin "A method") [("Carbon dioxide", "CO2")]
                named >>= (`shouldMatchList` [("My Synonyms", described), ("auto-ef", Just "A method")])
        it "is not loaded by the upload, nor when the engine starts again" $
            withScratchDataDir $ do
                env <- envFor
                let statuses manager = map rdsStatus . filter rdsIsUploaded <$> listFlowSynonyms manager
                _ <- runHandler (runApp env (uploadRefData FlowSynonyms (Just "My Synonyms") Nothing (source synonyms))) >>= either (fail . show) pure
                statuses (aeDbManager env) `shouldReturn` [Unloaded]
                (statuses . aeDbManager =<< envFor) `shouldReturn` [Unloaded]
        it "is not overwritten by the synonyms drawn from a source that would share its folder" $
            withScratchDataDir $ do
                dataDir <- getEnv "VOLCA_DATA_DIR"
                env <- envFor
                _ <- runHandler (runApp env (uploadRefData FlowSynonyms (Just "Auto EF") Nothing (source synonyms))) >>= either (fail . show) pure
                let kept = BS.readFile (dataDir </> "uploads" </> "flow-synonyms" </> "auto-ef" </> "data.csv")
                    draw manager = autoCreateFlowSynonyms manager "ef" (SynonymOrigin "A method") [("Carbon dioxide", "CO2")]
                uploaded <- kept
                draw (aeDbManager env)
                kept `shouldReturn` uploaded
                draw . aeDbManager =<< envFor
                kept `shouldReturn` uploaded
        it "goes by its folder when a built-in table has its name" $
            withScratchDataDir $ do
                dir <- (</> "uploads" </> "units" </> "default-units") <$> getEnv "VOLCA_DATA_DIR"
                createDirectoryIfMissing True dir
                writeFile (dir </> "data.csv") "name,dimension,factor\nkg,mass,1.0\n"
                writeFile (dir </> "meta.toml") "displayName = \"Default units\"\n"
                tables <- listUnitDefs . aeDbManager =<< envFor
                [(rdsName table, rdsIsUploaded table) | table <- tables] `shouldMatchList` [("Default units", False), ("default-units", True)]
        -- A delete removes the folder the table was written in, so a name that
        -- leads out of the uploads would take every upload with it.
        it "stays among the uploaded tables, whatever its name" $
            withScratchDataDir $ do
                uploads <- (</> "uploads") <$> getEnv "VOLCA_DATA_DIR"
                env <- envFor
                statusOf env ".." `shouldReturn` Left 400
                statusOf env "." `shouldReturn` Left 400
                doesFileExist (uploads </> "data.csv") `shouldReturn` False
                statusOf env "../escaped" `shouldReturn` Right ()
                doesDirectoryExist (uploads </> "flow-synonyms" </> "escaped") `shouldReturn` True
        it "is refused where a table already has its name or its folder" $
            withScratchDataDir $ do
                env <- envFor
                statusOf env "My Synonyms" `shouldReturn` Right ()
                statusOf env "my synonyms" `shouldReturn` Left 409
                statusOf env "default FLOW synonyms" `shouldReturn` Left 409
        it "keeps the synonyms drawn from a method in their folder, whatever the method's name" $
            withScratchDataDir $ do
                uploads <- (</> "uploads") <$> getEnv "VOLCA_DATA_DIR"
                env <- envFor
                autoCreateFlowSynonyms (aeDbManager env) "x/../.." (SynonymOrigin "A method") [("Carbon dioxide", "CO2")]
                doesFileExist (uploads </> "data.csv") `shouldReturn` False
                doesDirectoryExist (uploads </> "flow-synonyms" </> "auto-x-..-..") `shouldReturn` True
  where
    synonyms :: [UploadChunk]
    synonyms = [UploadChunk (BS.pack "name1,name2\nalpha,beta\n")]

    statusOf :: AppEnv -> Text -> IO (Either Int ())
    statusOf env name = bimap errHTTPCode (const ()) <$> runHandler (runApp env (uploadRefData FlowSynonyms (Just name) Nothing (source synonyms)))
