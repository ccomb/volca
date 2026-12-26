{-# LANGUAGE OverloadedStrings #-}

module ArrivalSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec

import Config (DatabaseConfig (..), Dependencies (..))
import Database.Arrival
import Database.Crate (CarriedOriginal (..), Dependency (..), ReplaysOn (..), Required (..), Work (..), WorkOrigin (..))
import TestHelpers (modelDividingBy)
import Types (AllocationProperty (..), FileReading (..), GeographyPolicy (..), Licence (..), Reading (..), Release (..))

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
        , wkOrigin = NoOrigin
        }

-- | Where the original a package's journal replays on landed, and how its files are read.
landedAt :: Landing -> Maybe (Text, Text, FileReading)
landedAt landing = case lnOrigin landing of
    OnLanded l -> Just (askName (lgAsked l), place (lgFiles l), lgReading l)
    OnItsOwn _ -> Nothing
    OnNoFiles -> Nothing
  where
    place (HeldHere config) = dcName config
    place (InPackage _) = "in the package"

spec :: Spec
spec = describe "arrivalOf" $ do
    it "finds a dependency by its release under another name, and one without a release by its name, in their order" $
        lnDepends <$> arrivalOf (engine [held "ecoinvent" (Just (ei "3.9.1")), held "mill" Nothing]) written
            `shouldBe` Right [Retained (Asked "ei-391" (Just (ei "3.9.1"))) "ecoinvent", Retained (Asked "mill" Nothing) "mill"]

    it "takes another release found by the name, and says so" $ do
        let configs = engine [held "ei-391" (Just (ei "3.10")), held "mill" Nothing]
            Right Landing{lnDepends = depends} = arrivalOf configs written
        map rtHere depends `shouldBe` ["ei-391", "mill"]
        replacements configs (Arrival Nothing depends) `shouldBe` ["Written on ecoinvent 3.9.1 (cut-off), it is replayed on ei-391 (ecoinvent 3.10 (cut-off))."]

    it "prefers the holder of the release under the same name, and refuses to choose between others" $ do
        let twice = [held "a" (Just (ei "3.9.1")), held "b" (Just (ei "3.9.1")), held "mill" Nothing]
        map rtHere . lnDepends <$> arrivalOf (engine (held "ei-391" (Just (ei "3.9.1")) : twice)) written `shouldBe` Right ["ei-391", "mill"]
        lnDepends <$> arrivalOf (engine twice) written
            `shouldBe` Left "ecoinvent 3.9.1 (cut-off) is held here by a and b, which the import cannot choose between: take all but one away (delete it, or remove it from the configuration), then import the package again."

    it "refuses a package lacking databases, naming them all at once" $
        lnDepends <$> arrivalOf (engine []) written
            `shouldBe` Left "This package needs ecoinvent 3.9.1 (cut-off), under any name; Mill, under the name mill, which this engine does not hold: upload them, then import the package again."

    it "finds the original whose files the journal replays on, and refuses one holding no files of its own to read as the package says" $ do
        let copy = written{wkDepends = [], wkOrigin = AnOriginal (ReplaysOn (Dependency "bakery" (Undeclared "Bakery")) ReadDeclared Nothing)}
            landed = fmap landedAt . (`arrivalOf` copy) . engine
        landed [held "bakery" Nothing] `shouldBe` Right (Just ("bakery", "bakery", ReadDeclared))
        landed [(held "bakery" Nothing){dcReading = FromJournal}]
            `shouldBe` Left "bakery is written from its journal, and holds no files for this package's journal to replay on: upload the files of bakery, then import the package again."
        landed [(held "bakery" Nothing){dcReading = ByModel (modelDividingBy WetMass)}] `shouldSatisfy` either (T.isInfixOf "divided from its parent by a system model") (const False)

    it "lands on the original's files the package carries, unless one database here, read from its files, is of the original's release" $ do
        let carried = CarriedOriginal{caFiles = [], caDataPath = ".", caDisplayName = "Bakery", caReading = ReadDeclared}
            copy = written{wkDepends = [], wkOrigin = AnOriginal (ReplaysOn (Dependency "bakery" (Declared (ei "3.9.1"))) ReadDeclared (Just carried))}
            landed = fmap landedAt . (`arrivalOf` copy) . engine
        landed [held "ei" (Just (ei "3.9.1"))] `shouldBe` Right (Just ("bakery", "ei", ReadDeclared))
        -- A database of that name here need not be the one the journal was written on.
        landed [held "bakery" Nothing] `shouldBe` Right (Just ("bakery", "in the package", ReadDeclared))
        landed [held "a" (Just (ei "3.9.1")), held "b" (Just (ei "3.9.1"))] `shouldBe` Right (Just ("bakery", "in the package", ReadDeclared))
        landed [(held "ei" (Just (ei "3.9.1"))){dcReading = FromJournal}] `shouldBe` Right (Just ("bakery", "in the package", ReadDeclared))

    it "lands on the package's own files, whatever this engine holds under the same name" $ do
        let carried = CarriedOriginal{caFiles = [], caDataPath = "data", caDisplayName = "Bakery", caReading = ReadDeclared}
            corrected = written{wkDepends = [Dependency "mill" (Undeclared "Mill")], wkOrigin = ItsOwnFiles carried}
            landed held' = case arrivalOf (engine held') corrected of
                Right Landing{lnDepends = depends, lnOrigin = OnItsOwn files} -> Right (map rtHere depends, files)
                Right _ -> Left "landed elsewhere"
                Left refusal -> Left refusal
        landed [held "mill" Nothing] `shouldBe` Right (["mill"], carried)
        landed [held "mill" Nothing, held "Bakery" Nothing] `shouldBe` Right (["mill"], carried)
        landed [] `shouldSatisfy` either (T.isInfixOf "Mill, under the name mill") (const False)
