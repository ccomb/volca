{-# LANGUAGE OverloadedStrings #-}

module MethodPackageSpec (spec) where

import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.List (find, isSuffixOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, listDirectory, removeDirectoryRecursive, renameDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

import Config (MethodConfig (..), MethodOrigin (..), defaultConfig)
import Control.Concurrent.STM (readTVarIO)
import Database.Manager (CachePolicy (..), DatabaseManager (..), addMethodCollection, getMethodCollection, initDatabaseManager, loadMethodCollection, removeMethodCollection, unloadMethodCollection)
import Database.UploadedDatabase (getMethodUploadsDir)
import Method.Edit (MethodEditRefusal (..), MethodPackage (..), PackageCollection (..), copyMethodCollection, splitMethodPackage)
import Method.Types (Method (..), MethodCF (..), MethodCollection (mcMethods))
import SubstanceRegistry (readCas)
import TestHelpers (heldOpen, refuseMeta, withDataDirAt, withScratchDataDir)

-- | A package as an upload leaves it, one folder down: each method with its one category.
writePackage :: [(T.Text, T.Text)] -> IO MethodPackage
writePackage methods = do
    home <- (</> "pack") <$> getMethodUploadsDir
    let root = home </> "inner"
    mapM_ (createDirectoryIfMissing True . (root </>)) ["lcia_methods", "lcia_categories", "flows"]
    mapM_ (writeMethod root) methods
    BL.writeFile (root </> "flows" </> flow <> ".json") (encode (object ["@type" .= ("Flow" :: T.Text), "cas" .= ("74-82-8" :: T.Text)]))
    pure (MethodPackage "Pack" Nothing home root)
  where
    flow = "9f2b39c2-1b5e-4a0b-9b2e-3f6c1d4e5a7b"
    writeMethod root (name, category) = do
        let file dir n = root </> dir </> T.unpack n <> ".json"
        BL.writeFile (file "lcia_methods" name) . encode $
            object ["@type" .= ("ImpactMethod" :: T.Text), "name" .= name, "impactCategories" .= [object ["@id" .= category]]]
        BL.writeFile (file "lcia_categories" category) . encode $
            object
                [ "@type" .= ("ImpactCategory" :: T.Text)
                , "name" .= category
                , "impactFactors" .= [object ["value" .= (2 :: Double), "flow" .= object ["@id" .= flow, "name" .= ("Methane" :: T.Text), "category" .= ("Elementary flows/Emission to air/unspecified" :: T.Text)]]]
                ]

twoMethods :: [(T.Text, T.Text)]
twoMethods = [("First", "climate"), ("Second", "ozone")]

newManager :: IO DatabaseManager
newManager = initDatabaseManager defaultConfig NoCache

entries :: IO [FilePath]
entries = listDirectory =<< getMethodUploadsDir

spec :: Spec
spec = describe "uploading an openLCA package of several methods" $ do
    it "makes one collection per method, each reading its own categories and its flows' CAS numbers" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            manager <- newManager
            splitMethodPackage manager package `shouldReturn` Right [PackageCollection "Pack · First" 1, PackageCollection "Pack · Second" 1]
            loadMethodCollection manager "Pack · Second" `shouldReturn` Right ()
            collection <- getMethodCollection manager "Pack · Second"
            fmap (map methodName . mcMethods) collection `shouldBe` Just ["ozone"]
            fmap (map mcfCAS . concatMap methodFactors . mcMethods) collection `shouldBe` Just [readCas "74-82-8"]

    it "finds the collections again after a restart, and nothing named after the package" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            _ <- newManager >>= (`splitMethodPackage` package)
            restarted <- newManager
            uploaded <- M.keys . M.filter ((/= Nothing) . mcHome) <$> readTVarIO (dmAvailableMethods restarted)
            uploaded `shouldBe` ["Pack · First", "Pack · Second"]
            loadMethodCollection restarted "Pack · First" `shouldReturn` Right ()

    it "keeps the package while a collection or a copy of one reads it, and deletes it with the last" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            manager <- newManager
            _ <- splitMethodPackage manager package
            removeMethodCollection manager "Pack · First" `shouldReturn` Right ()
            copyMethodCollection manager "Pack · Second" "mine" `shouldReturn` Right "mine"
            removeMethodCollection manager "Pack · Second" `shouldReturn` Right ()
            doesDirectoryExist (pkgHome package) `shouldReturn` True
            _ <- unloadMethodCollection manager "mine"
            removeMethodCollection manager "mine" `shouldReturn` Right ()
            entries `shouldReturn` []

    it "keeps the package while a collection left out at start may read it" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            _ <- newManager >>= (`splitMethodPackage` package)
            uploads <- getMethodUploadsDir
            first <- maybe (fail "no collection was made") pure . find ("first" `isSuffixOf`) =<< entries
            (manager, unread) <- heldOpen (uploads </> first </> "meta.toml") $ do
                manager <- newManager
                (,) manager <$> removeMethodCollection manager "Pack · Second"
            either T.unpack (const "deleted") unread `shouldContain` first
            repaired <- removeMethodCollection manager "Pack · Second"
            either T.unpack (const "deleted") repaired `shouldContain` first
            refuseMeta (uploads </> first)
            refused <- newManager >>= (`removeMethodCollection` "Pack · Second")
            either T.unpack (const "deleted") refused `shouldContain` first
            doesDirectoryExist (pkgHome package) `shouldReturn` True

    it "finds the package again when the uploads are moved together" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            _ <- newManager >>= (`splitMethodPackage` package)
            here <- takeDirectory . takeDirectory <$> getMethodUploadsDir
            let there = here <> "-moved"
            renameDirectory here there
            createDirectoryIfMissing True here
            withDataDirAt there $ do
                moved <- newManager
                loadMethodCollection moved "Pack · First" `shouldReturn` Right ()
                _ <- unloadMethodCollection moved "Pack · First"
                mapM (removeMethodCollection moved) ["Pack · First", "Pack · Second"] `shouldReturn` [Right (), Right ()]
                entries `shouldReturn` []
            removeDirectoryRecursive there

    it "deletes nothing of a package the configuration declares, even one marked as shared" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            uploads <- getMethodUploadsDir
            let own = takeDirectory uploads </> "configured"
            renameDirectory (pkgHome package) own
            writeFile (own </> "shared-package") ""
            manager <- newManager
            addMethodCollection manager (named "declared"){mcOrigin = MethodFromFile (own </> "inner"), mcPackageMethod = Just "First"}
            copyMethodCollection manager "declared" "mine" `shouldReturn` Right "mine"
            _ <- unloadMethodCollection manager "mine"
            removeMethodCollection manager "mine" `shouldReturn` Right ()
            doesDirectoryExist own `shouldReturn` True

    it "makes nothing when one method cannot be read, and names it" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            BL.writeFile (pkgRoot package </> "lcia_categories" </> "ozone.json") "not json"
            manager <- newManager
            refused <- splitMethodPackage manager package
            either (T.unpack . said) show refused `shouldContain` "Pack · Second"
            entries `shouldReturn` ["pack"]

    it "makes nothing when a method file cannot be read, and names the file" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            BL.writeFile (pkgRoot package </> "lcia_methods" </> "third.json") "not json"
            manager <- newManager
            refused <- splitMethodPackage manager package
            either (T.unpack . said) show refused `shouldContain` "third.json"
            entries `shouldReturn` ["pack"]

    it "takes back the collections already recorded when one cannot be" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            manager <- newManager
            -- A file where the second collection's folder goes stops its recording.
            uploads <- getMethodUploadsDir
            writeFile (uploads </> "pack-second") ""
            refused <- splitMethodPackage manager package
            either (T.unpack . said) show refused `shouldContain` "Pack · Second"
            doesDirectoryExist (uploads </> "pack-first") `shouldReturn` False
            M.member "Pack · First" <$> readTVarIO (dmAvailableMethods manager) `shouldReturn` False

    it "makes nothing when a name is taken" $
        withScratchDataDir $ do
            package <- writePackage twoMethods
            manager <- newManager
            addMethodCollection manager (named "Pack · Second")
            splitMethodPackage manager package `shouldReturn` Left (NameTaken "Pack · Second")
            entries `shouldReturn` ["pack"]

    it "makes nothing when two methods would share a folder" $
        withScratchDataDir $ do
            package <- writePackage [("ReCiPe (H)", "a"), ("ReCiPe H", "b")]
            manager <- newManager
            refused <- splitMethodPackage manager package
            either (T.unpack . said) show refused `shouldContain` "same name"
            entries `shouldReturn` ["pack"]
  where
    said refusal = case refusal of
        EditRefused why -> why
        NameTaken n -> "taken: " <> n
        CollectionNotFound n -> n
        CollectionNotLoaded n -> n
        NotEditable n -> n
    named name =
        MethodConfig
            { mcName = name
            , mcOrigin = MethodFromJournal
            , mcActive = False
            , mcDefault = False
            , mcHome = Nothing
            , mcAdded = Nothing
            , mcSource = Nothing
            , mcDescription = Nothing
            , mcFormat = Nothing
            , mcScoringSets = []
            , mcGlobalMethods = []
            , mcPatches = []
            , mcPackageMethod = Nothing
            }
