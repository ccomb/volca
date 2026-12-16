{-# LANGUAGE OverloadedStrings #-}

module ArrivalSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import Test.Hspec

import Config (DatabaseConfig (..), Dependencies (..))
import Database.Arrival
import Database.Crate (Dependency (..), ReplaysOn (..), Required (..), Work (..))
import Types (FileReading (..), GeographyPolicy (..), Licence (..), Reading (..), Release (..))

ei :: Text -> Release
ei version = Release{releaseName = "ecoinvent", releaseVersion = version, releaseSystemModel = Just "cut-off"}

held :: Text -> Maybe Release -> DatabaseConfig
held name release =
    DatabaseConfig
        { dcName = name
        , dcDisplayName = name
        , dcPath = ""
        , dcDescription = Nothing
        , dcLoad = False
        , dcDefault = False
        , dcDepends = Unsettled
        , dcLocationAliases = M.empty
        , dcFormat = Nothing
        , dcIsUploaded = True
        , dcDeletable = True
        , dcGeographyPolicy = GeoGlobal
        , dcReading = FromFiles ReadDeclared
        , dcPatches = []
        , dcSource = Nothing
        , dcLicence = LicenceUnstated
        , dcRelease = release
        , dcRequires = []
        , dcAdded = Nothing
        }

engine :: [DatabaseConfig] -> M.Map Text DatabaseConfig
engine cs = M.fromList [(dcName c, c) | c <- cs]

-- | A database written on ecoinvent 3.9.1 and a mill of its author's, the mill's release not declared.
written :: Work
written =
    Work
        { wkJournal = "digest"
        , wkRelink = Nothing
        , wkLicence = LicenceUnstated
        , wkDepends = [Dependency "ei-391" (Declared (ei "3.9.1")), Dependency "mill" (Undeclared "Mill")]
        , wkOrigin = Nothing
        }

spec :: Spec
spec = describe "arrivalOf" $ do
    it "finds a dependency by its release under another name, and one without a release by its name, in their order" $
        arrivalOf (engine [held "ecoinvent" (Just (ei "3.9.1")), held "mill" Nothing]) written
            `shouldBe` Right
                Arrival
                    { arOrigin = Nothing
                    , arDepends = [Retained (Asked "ei-391" (Just (ei "3.9.1"))) "ecoinvent", Retained (Asked "mill" Nothing) "mill"]
                    }

    it "takes another release found by the name, and says so" $ do
        let configs = engine [held "ei-391" (Just (ei "3.10")), held "mill" Nothing]
            Right arrival = arrivalOf configs written
        map rtHere (arDepends arrival) `shouldBe` ["ei-391", "mill"]
        replacements configs arrival `shouldBe` ["Written on ecoinvent 3.9.1 (cut-off), it is replayed on ei-391 (ecoinvent 3.10 (cut-off))."]

    it "prefers the holder of the release under the same name, and refuses to choose between others" $ do
        let twice = [held "a" (Just (ei "3.9.1")), held "b" (Just (ei "3.9.1")), held "mill" Nothing]
        map rtHere . arDepends <$> arrivalOf (engine (held "ei-391" (Just (ei "3.9.1")) : twice)) written `shouldBe` Right ["ei-391", "mill"]
        arrivalOf (engine twice) written `shouldBe` Left "ecoinvent 3.9.1 (cut-off) is held here by a and b, which the import cannot choose between: delete all but one, then import the package again."

    it "refuses a package lacking databases, naming them all at once" $
        arrivalOf (engine []) written
            `shouldBe` Left "This package needs ecoinvent 3.9.1 (cut-off), under any name; Mill, under the name mill, which this engine does not hold: upload them, then import the package again."

    it "finds the original whose files the journal replays on, and refuses one written from its journal" $ do
        let copy = written{wkDepends = [], wkOrigin = Just (ReplaysOn (Dependency "bakery" (Undeclared "Bakery")) "declared")}
        arOrigin <$> arrivalOf (engine [held "bakery" Nothing]) copy `shouldBe` Right (Just (Retained (Asked "bakery" Nothing) "bakery"))
        arrivalOf (engine [(held "bakery" Nothing){dcReading = FromJournal}]) copy
            `shouldBe` Left "bakery is written from its journal, and holds no files for this package's journal to replay on: upload the files of bakery, then import the package again."
