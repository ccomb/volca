{-# LANGUAGE OverloadedStrings #-}

-- | A process model kept in a folder of the computer, read and written by the command line.
module RecipeFolderSpec (spec) where

import Data.Aeson (decode, object, (.=))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectory, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.Types (RecipesAPI (..))
import ActivityWriteHandlerSpec (sent)
import CLI.Client (formatApiError, savedIn)
import CLI.Recipes
import CLI.Types (DbFolder (..), Differing (..))
import Database.Manager (DatabaseManager)
import Database.RecipeFile (FileName (..))
import FlowFactorsSpec (envOf)
import RecipeFixture

spec :: Spec
spec = describe "a process model in a folder" $ do
    it "is written from a folder, and read into another that changes nothing when sent" $
        withEmptyModel $ \manager -> inFolder $ \folder -> do
            fillModelFolder KeepDiffering (folder </> "mine") sentFiles `shouldReturn` Right []
            _ <- readModelFolder (folder </> "mine") >>= either (fail . T.unpack) (written manager)
            kept <- held manager
            fillModelFolder KeepDiffering (folder </> "kept") kept `shouldReturn` Right []
            readModelFolder (folder </> "kept") `shouldReturn` Right chainFiles
            again <- written manager kept
            (length (rcaMade again), length (rcaRemoved again), length (rcaChanged again)) `shouldBe` (0, 0, 0)

    it "is not written over a file that says something else, unless told to" $
        inFolder $ \folder -> do
            let mine = changed "place.csv" "TR,grid_tr" "TR,grid_in" chainFiles
            fillModelFolder KeepDiffering folder mine `shouldReturn` Right []
            refused <- fillModelFolder KeepDiffering folder chainFiles
            refused `shouldSatisfy` either (T.isInfixOf "place.csv") (const False)
            refused `shouldSatisfy` either (not . T.isInfixOf "chain.csv") (const False)
            readModelFolder folder `shouldReturn` Right mine
            fillModelFolder ReplaceDiffering folder chainFiles `shouldReturn` Right []
            readModelFolder folder `shouldReturn` Right chainFiles

    it "names the files of the folder that the model does not hold, and leaves them there" $
        inFolder $ \folder -> do
            _ <- fillModelFolder KeepDiffering folder (M.insert "old.toml" "name = \"Old\"\n" chainFiles)
            writeFile (folder </> "notes.txt") "not a table"
            fillModelFolder KeepDiffering folder chainFiles `shouldReturn` Right ["old.toml"]
            M.member "old.toml" <$> (readModelFolder folder >>= either (fail . T.unpack) pure) `shouldReturn` True

    it "is read with what the engine says of it, the files by their names alone" $ do
        let told = object ["files" .= object ["b.csv" .= ("b\n" :: Text), "a.toml" .= ("name" :: Text)], "ready" .= ["south" :: Text], "warnings" .= ["A write of these files would be refused: why" :: Text]]
        savedIn DbFolder{dfDb = "bread", dfFolder = "model"} told
            `shouldBe` Right (object ["database" .= ("bread" :: Text), "folder" .= ("model" :: Text), "files" .= ["a.toml", "b.csv" :: Text], "ready" .= ["south" :: Text], "warnings" .= ["A write of these files would be refused: why" :: Text]])

    it "is the tables and the recipes at the top of the folder, and nothing else" $
        inFolder $ \folder -> do
            _ <- fillModelFolder KeepDiffering folder sentFiles
            createDirectory (folder </> "old")
            createDirectory (folder </> "older.csv")
            _ <- fillModelFolder KeepDiffering (folder </> "old") (M.singleton "former.csv" "former\na\n")
            writeFile (folder </> "notes.txt") "not a table"
            readModelFolder folder `shouldReturn` Right sentFiles

    it "leaves aside the mark a spreadsheet puts first" $
        inFolder $ \folder -> do
            BS.writeFile (folder </> "place.csv") ("\xEF\xBB\xBF" <> TE.encodeUtf8 "place\nIN\n")
            readModelFolder folder `shouldReturn` Right (M.singleton "place.csv" "place\nIN\n")

    it "is refused when the folder holds no file of a model, or is not there" $
        inFolder $ \folder -> do
            writeFile (folder </> "notes.txt") "not a table"
            readModelFolder folder >>= (`shouldSatisfy` either (T.isInfixOf "no .csv or .toml file") (const False))
            readModelFolder (folder </> "elsewhere") >>= (`shouldSatisfy` isLeft)

    it "is refused by the name of every file that is not text" $
        inFolder $ \folder -> do
            _ <- fillModelFolder KeepDiffering folder sentFiles
            BS.writeFile (folder </> "place.csv") "place\n\xE9t\xE9\n"
            BS.writeFile (folder </> "common.csv") "common\n\xE9\n"
            readModelFolder folder >>= (`shouldSatisfy` either (\why -> all (`T.isInfixOf` why) ["place.csv", "common.csv", "UTF-8"]) (const False))

    it "writes no file outside the folder, whatever name an engine gives it" $
        inFolder $ \folder -> do
            refused <- fillModelFolder ReplaceDiffering (folder </> "in") (M.fromList [("../out.csv", "out\n"), ("place.csv", "place\n")])
            refused `shouldSatisfy` either (T.isInfixOf "../out.csv") (const False)
            listDirectory folder `shouldReturn` []

    it "is told apart from what the engine keeps: the files it lacks, and those the engine completed" $ do
        let mine = M.delete "place.csv" sentFiles
        sinceSent mine chainFiles `shouldBe` SinceSent{ssLeftAlone = ["place.csv"], ssCompleted = ["flows.csv", "suppliers.csv"]}
        sinceSent chainFiles chainFiles `shouldBe` SinceSent{ssLeftAlone = [], ssCompleted = []}

    it "is refused with every fault, however many" $
        formatApiError 400 (BL.fromStrict (TE.encodeUtf8 (T.intercalate "\n" (replicate 40 "chain.csv, line 3: chain is empty") <> "\nplace.csv: the last one")))
            `shouldContain` "place.csv: the last one"

    it "is refused in whole by any refusal of the engine, where the page of a proxy is cut" $ do
        let long start = BL.fromStrict (TE.encodeUtf8 (start <> T.replicate 300 "a" <> " the last one"))
        formatApiError 409 (long "Already in this database: ") `shouldContain` "the last one"
        formatApiError 502 (long "\n<html>") `shouldNotContain` "the last one"
  where
    inFolder :: (FilePath -> IO a) -> IO a
    inFolder = withSystemTempDirectory "volca-model"

    written :: DatabaseManager -> M.Map FileName Text -> IO RecipesAPI
    written manager files = answered =<< sent (envOf manager) "POST" ["model", "recipes"] (object ["files" .= files])

    held :: DatabaseManager -> IO (M.Map FileName Text)
    held manager = M.mapKeys FileName . rcaFiles <$> (answered =<< sent (envOf manager) "GET" ["model", "recipes"] (object []))

    answered :: (Int, BL.ByteString) -> IO RecipesAPI
    answered (status, body) = maybe (fail (show status <> " " <> show body)) pure (decode body)
