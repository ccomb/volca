{-# LANGUAGE OverloadedStrings #-}

module LicenceSpec (spec) where

import qualified Data.Aeson as A
import Data.List (nub)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec

import API.Resources (Resource (..), resourceNeeds)
import Config (DatabaseConfig (..), Dependencies (..), defaultConfig)
import Database.Manager (CachePolicy (..), DatabaseManager, DatabaseStatus (..), LoadedDatabase (..), SettingRefusal (..), addDatabase, databaseLicence, getDatabase, initDatabaseManager, listDatabases, loadDatabase, setUploadDescription, setUploadDisplayName, setUploadLicence, setUploadRelease)
import qualified Database.UploadedDatabase as UploadedDB
import TestHelpers (membersOnly, withScratchDataDir)
import Types (
    Acceptance (..),
    Attribution (..),
    DisplayName (..),
    FileReading (..),
    GeographyPolicy (..),
    Licence (..),
    LicenceKeys (..),
    OwnLicence (..),
    Permission (..),
    Reading (..),
    Release (..),
    StandardLicence (..),
    granted,
    licenceFromKeys,
    licenceRefusal,
    licenceView,
    lvPermissions,
    mkDisplayName,
    nonBlankText,
    parseSpdx,
    psEnforced,
    psPermission,
    spdxId,
    standardLicences,
 )

configured :: DatabaseConfig
configured =
    DatabaseConfig
        { dcName = "configured"
        , dcDisplayName = "configured"
        , dcPath = "test-data/SAMPLE.ilcd"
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

refused :: Licence
refused = membersOnly

keys :: LicenceKeys
keys = LicenceKeys Nothing Nothing Nothing Nothing Nothing Nothing

-- | A manager holding one upload with its meta.toml, and a copy of it.
withUpload :: (DatabaseManager -> FilePath -> IO ()) -> IO ()
withUpload k = withScratchDataDir $ do
    home <- (</> "upload") <$> UploadedDB.getDatabaseUploadsDir
    createDirectoryIfMissing True home
    UploadedDB.writeUploadMeta
        home
        UploadedDB.UploadMeta
            { UploadedDB.umVersion = UploadedDB.metaVersion
            , UploadedDB.umDisplayName = "upload"
            , UploadedDB.umDescription = Nothing
            , UploadedDB.umFormat = UploadedDB.ILCDProcess
            , UploadedDB.umDataPath = "data"
            , UploadedDB.umDepends = []
            , UploadedDB.umSource = Nothing
            , UploadedDB.umReading = FromFiles ReadDeclared
            , UploadedDB.umBuiltIn = Nothing
            , UploadedDB.umLicence = LicenceUnstated
            , UploadedDB.umRelease = Nothing
            , UploadedDB.umRequires = []
            , UploadedDB.umPackageMethod = Nothing
            , UploadedDB.umAdded = Nothing
            }
    manager <- initDatabaseManager defaultConfig NoCache
    let upload = configured{dcName = "upload", dcIsUploaded = True}
    addDatabase manager upload
    addDatabase manager upload{dcName = "copy", dcSource = Just "upload"}
    k manager home

spec :: Spec
spec = do
    describe "setUploadLicence" $ do
        it "records the licence of an upload where a restart reads them" $
            withUpload $ \manager home -> do
                setUploadLicence manager "upload" refused `shouldReturn` Right refused
                databaseLicence manager "upload" `shouldReturn` Just refused
                fmap UploadedDB.umLicence <$> UploadedDB.readUploadMeta home `shouldReturn` Right refused

        it "serves a copy under the licence its source was given after the copy was made" $
            withUpload $ \manager _ -> do
                _ <- setUploadLicence manager "upload" refused
                databaseLicence manager "copy" `shouldReturn` Just refused

        it "lists a copy under the licence its source was given after the copy was made" $
            withUpload $ \manager _ -> do
                _ <- setUploadLicence manager "upload" refused
                listed <- listDatabases manager
                [dsLicence s | s <- listed, dsName s == "copy"] `shouldBe` [refused]

        it "refuses to set the licence of a copy, which is its source's" $
            withUpload $ \manager _ ->
                setUploadLicence manager "copy" refused
                    `shouldReturn` Left (SettingHeldElsewhere "copy reads the files of upload and is served under its licence")

        it "refuses to set the licence of a configured database, which is the configuration file's" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                addDatabase manager configured
                setUploadLicence manager "configured" refused
                    `shouldReturn` Left (SettingHeldElsewhere "configured is set in the configuration file, which is where its licence is written")

        it "refuses an upload whose meta.toml it cannot read, rather than set a licence a restart would lose" $
            withUpload $ \manager home -> do
                writeFile (home </> "meta.toml") "not a meta file"
                setUploadLicence manager "upload" refused
                    `shouldReturn` Left (SettingUnrecordable (T.pack (home </> "meta.toml") <> " is not taken: it states no version; the licence of upload would be lost at the next restart"))
                databaseLicence manager "upload" `shouldReturn` Just LicenceUnstated

        it "refuses a name the engine does not know" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                setUploadLicence manager "nothing" refused `shouldReturn` Left (SettingUnknown "Database not found: nothing")

    describe "setUploadRelease" $ do
        let release = Release "ecoinvent" "3.12" (Just "Allocation, cut-off by classification")

        it "records the release of an upload where a restart reads it, and lists it" $
            withUpload $ \manager home -> do
                setUploadRelease manager "upload" (Just release) `shouldReturn` Right (Just release)
                fmap UploadedDB.umRelease <$> UploadedDB.readUploadMeta home `shouldReturn` Right (Just release)
                listed <- listDatabases manager
                [dsRelease s | s <- listed, dsName s == "upload"] `shouldBe` [Just release]

        it "clears a release" $
            withUpload $ \manager home -> do
                _ <- setUploadRelease manager "upload" (Just release)
                setUploadRelease manager "upload" Nothing `shouldReturn` Right Nothing
                fmap UploadedDB.umRelease <$> UploadedDB.readUploadMeta home `shouldReturn` Right Nothing

        it "refuses to set the release of a configured database, which is the configuration file's" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                addDatabase manager configured
                setUploadRelease manager "configured" (Just release)
                    `shouldReturn` Left (SettingHeldElsewhere "configured is set in the configuration file, which is where its release is written")

    describe "setUploadDisplayName" $ do
        let name = DisplayName "Cheeses"

        it "records the name of an upload where a restart reads it, and lists it" $
            withUpload $ \manager home -> do
                setUploadDisplayName manager "upload" name `shouldReturn` Right name
                fmap UploadedDB.umDisplayName <$> UploadedDB.readUploadMeta home `shouldReturn` Right "Cheeses"
                listed <- listDatabases manager
                [(dsName s, dsDisplayName s) | s <- listed] `shouldMatchList` [("upload", "Cheeses"), ("copy", "configured")]

        it "renames a loaded database, which keeps the settings it was loaded with" $
            withUpload $ \manager _ -> do
                loaded <- loadDatabase manager "upload"
                either (expectationFailure . T.unpack) (const (pure ())) loaded
                _ <- setUploadDisplayName manager "upload" name
                _ <- setUploadRelease manager "upload" (Just (Release "sample" "1" Nothing))
                config <- fmap ldConfig <$> getDatabase manager "upload"
                fmap dcDisplayName config `shouldBe` Just "Cheeses"
                fmap dcRelease config `shouldBe` Just (Just (Release "sample" "1" Nothing))

        it "refuses to rename a configured database, which is the configuration file's" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                addDatabase manager configured
                setUploadDisplayName manager "configured" name
                    `shouldReturn` Left (SettingHeldElsewhere "configured is set in the configuration file, which is where its name is written")

        it "keeps a name without the spaces around it, and refuses one of spaces only" $ do
            mkDisplayName "  Cheeses " `shouldBe` Just name
            (A.decode "\" \"" :: Maybe DisplayName) `shouldBe` Nothing

    describe "setUploadDescription" $ do
        let description = Just "Pressed cheeses\r\nfrom the Jura, \"AOP\""

        it "records the description of an upload where a restart reads it, and lists it" $
            withUpload $ \manager home -> do
                setUploadDescription manager "upload" description `shouldReturn` Right description
                fmap UploadedDB.umDescription <$> UploadedDB.readUploadMeta home `shouldReturn` Right description
                listed <- listDatabases manager
                [dsDescription s | s <- listed, dsName s == "upload"] `shouldBe` [description]

        it "removes it, from meta.toml too" $
            withUpload $ \manager home -> do
                _ <- setUploadDescription manager "upload" description
                setUploadDescription manager "upload" Nothing `shouldReturn` Right Nothing
                fmap UploadedDB.umDescription <$> UploadedDB.readUploadMeta home `shouldReturn` Right Nothing

        it "describes a loaded database" $
            withUpload $ \manager _ -> do
                loaded <- loadDatabase manager "upload"
                either (expectationFailure . T.unpack) (const (pure ())) loaded
                _ <- setUploadDescription manager "upload" description
                fmap (dcDescription . ldConfig) <$> getDatabase manager "upload" `shouldReturn` Just description

        it "refuses to describe a configured database, which is the configuration file's" $
            withScratchDataDir $ do
                manager <- initDatabaseManager defaultConfig NoCache
                addDatabase manager configured
                setUploadDescription manager "configured" description
                    `shouldReturn` Left (SettingHeldElsewhere "configured is set in the configuration file, which is where its description is written")

        it "keeps a description without the spaces around it, and none for spaces only" $
            withUpload $ \manager _ -> do
                setUploadDescription manager "upload" (Just "  Cheeses\r\n ") `shouldReturn` Right (Just "Cheeses")
                setUploadDescription manager "upload" (Just " \r\n ") `shouldReturn` Right Nothing
                nonBlankText "  Cheeses " `shouldBe` Just "Cheeses"

    describe "licenceRefusal" $ do
        it "lets a database with no licence be downloaded" $
            licenceRefusal Download "db" LicenceUnstated `shouldBe` Nothing

        it "refuses without quoting the own licence's text" $
            licenceRefusal Download "db" refused `shouldBe` Just "The licence of db does not allow downloading it."

    describe "standard licences" $ do
        it "read back from their identifier, in any case" $ do
            [parseSpdx (spdxId l) | l <- [minBound .. maxBound]] `shouldBe` map Right [minBound .. maxBound]
            parseSpdx "cc-by-4.0" `shouldBe` Right CCBY

        it "are listed once each" $
            standardLicences `shouldBe` nub standardLicences

        it "all grant downloading: refusing it takes an own licence" $
            all (`granted` Download) standardLicences `shouldBe` True

        it "read CC BY-NC as refusing resale and paid applications, not published results" $
            map (granted (LicenceStandard CCBYNC)) [Resell, PaidApplications, PublishResults] `shouldBe` [False, False, True]

    describe "licenceView" $
        it "says the engine enforces the inventory, the detailed scores, downloading and sharing a modified version" $
            [psPermission p | p <- lvPermissions (licenceView refused), psEnforced p] `shouldBe` [ReadInventory, SeeDetailedScores, Download, ShareModified]

    describe "resourceNeeds" $ do
        it "asks the inventory of an operation answering with exchange amounts" $
            map resourceNeeds [GetInventory, GetSupplyChain, GetConsumers, CompareActivities, CompareVariants, GetPathTo, GetGapReport, GetQualityReport] `shouldBe` replicate 8 (Just ReadInventory)

        it "asks the detailed scores of an operation answering with what weighs in a score" $
            map resourceNeeds [GetContributingFlows, GetScoreContributingActivities, CompareImpacts, ComputeSensitivity] `shouldBe` replicate 4 (Just SeeDetailedScores)

        it "asks nothing of an operation that trims its answer instead" $
            map resourceNeeds [GetActivity, GetImpacts, ScoreActivity, ScoreActivities] `shouldBe` replicate 4 Nothing

        it "asks nothing of the computed quality report, which quotes scores alone" $
            resourceNeeds GetComputedQualityReport `shouldBe` Nothing

    describe "the wire" $ do
        it "reads back every kind of licence it writes" $
            mapM_ (\l -> A.decode (A.encode l) `shouldBe` Just l) (LicenceUnstated : refused : standardLicences)

        it "refuses a standard licence sent with refusals its text does not make" $
            (A.decode "{\"kind\":\"standard\",\"id\":\"CC-BY-4.0\",\"refused\":[\"download\"]}" :: Maybe Licence) `shouldBe` Nothing

        it "refuses a standard licence sent with an attribution or a text of its own" $
            mapM_
                (\body -> (A.decode body :: Maybe Licence) `shouldBe` Nothing)
                [ "{\"kind\":\"standard\",\"id\":\"CC0-1.0\",\"attribution\":true}"
                , "{\"kind\":\"standard\",\"id\":\"CC0-1.0\",\"text\":\"Ours\"}"
                ]

    describe "licenceFromKeys" $ do
        it "names the admitted identifiers when it cannot read one" $
            licenceFromKeys keys{lkId = Just "CC BY 4.0"} `shouldSatisfy` either ("CC-BY-4.0" `T.isInfixOf`) (const False)

        it "refuses a permission it cannot read, rather than read it as granted" $
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["downlaod"]} `shouldSatisfy` isLeft

        it "refuses a standard licence adjusted with an own licence's keys" $
            licenceFromKeys keys{lkId = Just "CC-BY-4.0", lkRefuses = Just ["download"]} `shouldSatisfy` isLeft

        it "refuses refusals with no text to belong to" $
            licenceFromKeys keys{lkRefuses = Just ["download"]} `shouldSatisfy` isLeft

        it "refuses an own licence with an empty text" $
            licenceFromKeys keys{lkText = Just "  "} `shouldSatisfy` isLeft

        it "refuses keeping a level to itself while granting what rebuilds it" $ do
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["scores"]}
                `shouldBe` Left "refusing scores refuses inventory and download too, since they rebuild it"
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["inventory"]}
                `shouldBe` Left "refusing inventory refuses download too, since they rebuild it"
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["scores", "inventory"]} `shouldSatisfy` isLeft
            (A.decode "{\"kind\":\"own\",\"text\":\"Ours\",\"refused\":[\"inventory\"],\"attribution\":true}" :: Maybe Licence) `shouldBe` Nothing

        it "reads an own licence refusing every level below the one it keeps" $
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["scores", "inventory", "download"]} `shouldSatisfy` (not . isLeft)

        it "reads an own licence silent on attribution as requiring it" $
            licenceFromKeys keys{lkText = Just "Ours", lkRefuses = Just ["download", "resell"]}
                `shouldBe` Right (LicenceOwn OwnLicence{ownText = "Ours", ownRefused = S.fromList [Download, Resell], ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance})
  where
    isLeft :: Either a b -> Bool
    isLeft = either (const True) (const False)
