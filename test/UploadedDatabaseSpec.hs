{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module UploadedDatabaseSpec (spec) where

import Data.List (isInfixOf)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import qualified Data.Set as S
import Database.UploadedDatabase
import TestHelpers (heldOpen, logOf, modelDividingBy, withScratchDataDir)
import Types (Acceptance (..), AllocationProperty (..), Attribution (..), Disclosure (..), FileReading (..), Licence (..), OwnLicence (..), Permission (..), Reading (..), Release (..), Requirement (..), StandardLicence (..), SystemModel (..), UsageCount (..), addedAt, addedText, parseAdded)

-- | Minimal UploadMeta without description
baseMeta :: UploadMeta
baseMeta =
    UploadMeta
        { umVersion = 1
        , umDisplayName = "My Database"
        , umDescription = Nothing
        , umFormat = EcoSpold2
        , umDataPath = "data"
        , umDepends = []
        , umSource = Nothing
        , umReading = FromFiles ReadDeclared
        , umBuiltIn = Nothing
        , umLicence = LicenceUnstated
        , umRelease = Nothing
        , umRequires = []
        , umPackageMethod = Nothing
        , umAdded = Nothing
        }

spec :: Spec
spec = do
    -- -----------------------------------------------------------------------
    -- parseFormat
    -- -----------------------------------------------------------------------
    describe "parseFormat" $ do
        it "parses ecospold2" $ parseFormat "ecospold2" `shouldBe` Just EcoSpold2
        it "parses ecospold1" $ parseFormat "ecospold1" `shouldBe` Just EcoSpold1
        it "parses simapro" $ parseFormat "simapro" `shouldBe` Just SimaProCSV
        it "parses ilcd" $ parseFormat "ilcd" `shouldBe` Just ILCDProcess
        it "parses openlca-jsonld" $ parseFormat "openlca-jsonld" `shouldBe` Just OpenLcaImpactCategory
        it "parses openlca-package" $ parseFormat "openlca-package" `shouldBe` Just OpenLcaPackage
        it "parses unknown" $ parseFormat "other" `shouldBe` Just UnknownFormat

    -- -----------------------------------------------------------------------
    -- isUploadedPath
    -- -----------------------------------------------------------------------
    describe "isUploadedPath" $ do
        it "returns True when path contains 'uploads'" $
            isUploadedPath "/data/uploads/databases/mydb" `shouldBe` True

        it "returns False when path does not contain 'uploads'" $
            isUploadedPath "/data/local/databases/mydb" `shouldBe` False

        it "returns False for empty path" $
            isUploadedPath "" `shouldBe` False

    -- -----------------------------------------------------------------------
    -- formatMetaToml
    -- -----------------------------------------------------------------------
    describe "formatMetaToml" $ do
        it "includes version field" $
            formatMetaToml baseMeta `shouldSatisfy` ("version = 1" `T.isInfixOf`)

        it "includes displayName" $
            formatMetaToml baseMeta `shouldSatisfy` ("My Database" `T.isInfixOf`)

        it "includes format field for ecospold2" $
            formatMetaToml baseMeta `shouldSatisfy` ("ecospold2" `T.isInfixOf`)

        it "includes dataPath field" $
            formatMetaToml baseMeta `shouldSatisfy` ("dataPath" `T.isInfixOf`)

        it "omits description when Nothing" $
            formatMetaToml baseMeta `shouldSatisfy` (not . ("description" `T.isInfixOf`))

        it "includes description when Just" $
            let meta = baseMeta{umDescription = Just "My description"}
             in formatMetaToml meta `shouldSatisfy` ("My description" `T.isInfixOf`)

        it "formats simapro as 'simapro'" $
            let meta = baseMeta{umFormat = SimaProCSV}
             in formatMetaToml meta `shouldSatisfy` ("simapro" `T.isInfixOf`)

        it "formats ilcd as 'ilcd'" $
            let meta = baseMeta{umFormat = ILCDProcess}
             in formatMetaToml meta `shouldSatisfy` ("ilcd" `T.isInfixOf`)

    -- -----------------------------------------------------------------------
    -- the moment a thing was made
    -- -----------------------------------------------------------------------
    describe "the moment a thing was made" $ do
        let made = baseMeta{umAdded = parseAdded "2026-10-28T13:30:59Z"}
            file = "version = 10\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"d\"\n"

        it "is written to the second and read back" $ do
            formatMetaToml made `shouldSatisfy` ("added = \"2026-10-28T13:30:59Z\"" `T.isInfixOf`)
            parseMetaToml (formatMetaToml made) `shouldBe` Just made

        it "is left out for a thing the engine did not date, which reads back with none" $ do
            formatMetaToml baseMeta `shouldSatisfy` (not . ("added" `T.isInfixOf`))
            fmap umAdded (parseMetaToml (formatMetaToml baseMeta)) `shouldBe` Just Nothing

        it "is none in a file written before it existed" $
            fmap umAdded (parseMetaToml file) `shouldBe` Just Nothing

        it "does not refuse a database over a moment nobody can read" $
            fmap umAdded (parseMetaToml (file <> "added = \"yesterday\"\n")) `shouldBe` Just Nothing

        it "is cut to the second, and its text sorts in the order of time" $ do
            let at = addedAt . UTCTime (fromGregorian 2026 10 28)
            addedText (at 49859.75) `shouldBe` "2026-10-28T13:50:59Z"
            addedText (at 49859.75) `shouldSatisfy` (< addedText (at 49860))

        it "is read from the shorter file a reference table writes" $
            withSystemTempDirectory "added" $ \dir -> do
                writeFile (dir ++ "/meta.toml") "[meta]\nversion = 1\ndisplayName = \"Mine\"\nadded = \"2026-10-28T13:30:59Z\"\n\n"
                readTableMeta dir `shouldReturn` TableMeta (Just "Mine") Nothing (parseAdded "2026-10-28T13:30:59Z") Nothing

        it "is none where there is no such file" $
            withSystemTempDirectory "added" $
                \dir -> readTableMeta dir `shouldReturn` TableMeta Nothing Nothing Nothing Nothing

        it "leaves unloaded a table whose loaded key is neither true nor false, which the log says" $
            withSystemTempDirectory "added" $ \dir -> do
                writeFile (dir ++ "/meta.toml") "loaded = False\n"
                said <- logOf dir $ readTableMeta dir `shouldReturn` TableMeta Nothing Nothing Nothing (Just LeaveAtStart)
                said `shouldSatisfy` any ("neither true nor false" `isInfixOf`)

        it "is none where the file cannot be read, which the log says, and the table is left unloaded" $
            withSystemTempDirectory "added" $ \dir -> do
                said <- logOf dir $ heldOpen (dir </> "meta.toml") $ readTableMeta dir `shouldReturn` TableMeta Nothing Nothing Nothing (Just LeaveAtStart)
                said `shouldSatisfy` any ("cannot be read" `isInfixOf`)

    -- -----------------------------------------------------------------------
    -- parseMetaToml
    -- -----------------------------------------------------------------------
    describe "parseMetaToml" $ do
        it "parses minimal meta without description" $ do
            let toml = "version = 1\ndisplayName = \"My DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n"
            parseMetaToml toml
                `shouldBe` Just
                    UploadMeta
                        { umVersion = 1
                        , umDisplayName = "My DB"
                        , umDescription = Nothing
                        , umFormat = EcoSpold2
                        , umDataPath = "data"
                        , umDepends = []
                        , umSource = Nothing
                        , umReading = FromFiles ReadDeclared
                        , umBuiltIn = Nothing
                        , umLicence = LicenceUnstated
                        , umRelease = Nothing
                        , umRequires = []
                        , umPackageMethod = Nothing
                        , umAdded = Nothing
                        }

        it "parses meta with description" $ do
            let toml = "version = 1\ndisplayName = \"DB\"\ndescription = \"Desc\"\nformat = \"simapro\"\ndataPath = \"d\"\n"
            fmap umDescription (parseMetaToml toml) `shouldBe` Just (Just "Desc")

        it "returns Nothing for missing required field" $
            parseMetaToml "displayName = \"x\"\n" `shouldBe` Nothing

        -- A database divided by a property is a child now: an older meta.toml
        -- naming one would load under a key nothing applies any more.
        it "refuses a database read from its files under a property" $
            parseMetaToml "version = 8\ndisplayName = \"DB\"\nformat = \"simapro\"\ndataPath = \"d\"\nallocation = \"price\"\n" `shouldBe` Nothing

        it "reads a child's model from the file kept beside it, and refuses a child without it" $ do
            let child = baseMeta{umSource = Just "parent", umReading = ByModel (modelDividingBy Price)}
            parseMetaTomlWith (Just (smText (modelDividingBy Price))) (formatMetaToml child) `shouldBe` Right child
            parseMetaTomlWith Nothing (formatMetaToml child) `shouldBe` Left "its system model, system-model.toml, is missing"

        it "names the setting that stops the file" $ do
            let refusedWith line = parseMetaTomlWith Nothing ("version = 8\ndisplayName = \"DB\"\nformat = \"simapro\"\ndataPath = \"d\"\n" <> line)
            refusedWith "accept = maybe\n" `shouldBe` Left "accept = maybe does not read"
            refusedWith "release_name = \"Cheeses\"\n" `shouldBe` Left "release_name and release_version are stated together or not at all"
            refusedWith "[[requires]]\nname = \"Cheeses\"\n" `shouldBe` Left "a [[requires]] block needs a name and a version"

        it "ignores comment lines" $ do
            let toml = "# This is a comment\nversion = 1\ndisplayName = \"DB\"\nformat = \"ilcd\"\ndataPath = \"d\"\n"
            fmap umFormat (parseMetaToml toml) `shouldBe` Just ILCDProcess

    -- -----------------------------------------------------------------------
    -- Round-trip: formatMetaToml → parseMetaToml
    -- -----------------------------------------------------------------------
    describe "formatMetaToml / parseMetaToml roundtrip" $ do
        it "round-trips a meta without description" $
            parseMetaToml (formatMetaToml baseMeta) `shouldBe` Just baseMeta

        it "round-trips a meta with description" $ do
            let meta = baseMeta{umDescription = Just "A nice database"}
            parseMetaToml (formatMetaToml meta) `shouldBe` Just meta

        it "round-trips a path whose separators are backslashes" $ do
            -- A copy records the absolute path of the files it reads, and on
            -- Windows every separator in it is a backslash. The writer doubles
            -- them as TOML requires, so a reader that took the value verbatim
            -- handed back a path that resolves to nothing.
            let meta = baseMeta{umDataPath = "C:\\volca\\uploads\\bafu\\data", umSource = Just "bafu"}
            parseMetaToml (formatMetaToml meta) `shouldBe` Just meta

        it "round-trips a description holding a quote" $ do
            let meta = baseMeta{umDescription = Just "the \"good\" one"}
            parseMetaToml (formatMetaToml meta) `shouldBe` Just meta

        it "round-trips all database formats" $
            mapM_
                ( \fmt -> do
                    let meta = baseMeta{umFormat = fmt}
                    fmap umFormat (parseMetaToml (formatMetaToml meta)) `shouldBe` Just fmt
                )
                [EcoSpold2, EcoSpold1, SimaProCSV, ILCDProcess, OpenLcaImpactCategory, OpenLcaPackage, ColumnarCSV, UnknownFormat]

        it "round-trips a path with spaces" $ do
            let meta = baseMeta{umDataPath = "my data/sub dir"}
            fmap umDataPath (parseMetaToml (formatMetaToml meta)) `shouldBe` Just "my data/sub dir"

        it "round-trips the dependency pin" $ do
            -- The only durable record of which databases this one draws
            -- suppliers from; it otherwise lived in the staging registry and
            -- the binary cache, so a restart lost it without saying so.
            let meta = baseMeta{umDepends = ["agribalyse", "ecoinvent"]}
            fmap umDepends (parseMetaToml (formatMetaToml meta)) `shouldBe` Just ["agribalyse", "ecoinvent"]

        it "round-trips an own licence, quotes and all" $ do
            let licence = LicenceOwn OwnLicence{ownText = "Licensed to \"members\" only", ownRefused = S.fromList [Download, Resell], ownAttribution = AttributionNotRequired, ownAcceptance = AcceptanceAsked (Counted ReadersNamed)}
            fmap umLicence (parseMetaToml (formatMetaToml baseMeta{umLicence = licence})) `shouldBe` Just licence

        it "round-trips an own licence ending in a quote" $ do
            let licence = LicenceOwn OwnLicence{ownText = "Licensed to \"members\"", ownRefused = S.empty, ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance}
            fmap umLicence (parseMetaToml (formatMetaToml baseMeta{umLicence = licence})) `shouldBe` Just licence

        it "round-trips a standard licence" $
            fmap umLicence (parseMetaToml (formatMetaToml baseMeta{umLicence = LicenceStandard ODbL})) `shouldBe` Just (LicenceStandard ODbL)

        it "round-trips a release, system model and all" $ do
            let release = Release "ecoinvent" "3.12" (Just "Allocation, cut-off by classification")
            fmap umRelease (parseMetaToml (formatMetaToml baseMeta{umRelease = Just release})) `shouldBe` Just (Just release)

        it "round-trips a release without a system model" $
            fmap umRelease (parseMetaToml (formatMetaToml baseMeta{umRelease = Just (Release "Agribalyse" "3.2" Nothing)})) `shouldBe` Just (Just (Release "Agribalyse" "3.2" Nothing))

        it "reads a file written before the release existed as declaring none" $ do
            let toml = "version = 6\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n"
            fmap umRelease (parseMetaToml toml) `shouldBe` Just Nothing

        it "refuses a release missing its version rather than read half of one" $ do
            -- Read as a release, a name alone would match every version of it.
            let toml = "version = 7\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\nrelease_name = \"ecoinvent\"\n"
            parseMetaToml toml `shouldBe` Nothing

        it "round-trips the releases a package requires, after every other key" $ do
            -- The blocks come last: a key written after a header belongs to it,
            -- so the database's own release must still read back as its own.
            let requires =
                    [ Requirement (Release "ecoinvent" "3.12" (Just "Allocation, cut-off by classification")) Nothing
                    , Requirement (Release "Agribalyse" "3.2" Nothing) (Just "agb-31")
                    ]
                meta = baseMeta{umRelease = Just (Release "Bread" "1" Nothing), umRequires = requires}
            parseMetaToml (formatMetaToml meta) `shouldBe` Just meta

        it "reads a file written before requirements existed as requiring none" $ do
            let toml = "version = 7\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n"
            fmap umRequires (parseMetaToml toml) `shouldBe` Just []

        it "refuses a requirement missing its version rather than accept every version" $ do
            let toml = "version = 8\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n\n[[requires]]\nname = \"ecoinvent\"\n"
            parseMetaToml toml `shouldBe` Nothing

        it "reads a file written before the licence existed as having none" $ do
            let toml = "version = 4\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n"
            fmap umLicence (parseMetaToml toml) `shouldBe` Just LicenceUnstated

        -- Ignored, the switch these keys replaced would read a refusal as no licence at all.
        it "refuses a file still carrying the downloads switch" $ do
            let toml = "version = 5\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\nlicence = \"Members only\"\ndownloads = \"refused\"\n"
            parseMetaToml toml `shouldBe` Nothing

        it "refuses a file with a refusal it cannot read, rather than skip it" $ do
            let toml = "version = 6\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\nlicence_text = \"Ours\"\nrefuses = [\"download\", resell]\n"
            parseMetaToml toml `shouldBe` Nothing

        it "refuses a file whose attribution is neither true nor false" $ do
            let toml = "version = 6\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\nlicence_text = \"Ours\"\nattribution = yes\n"
            parseMetaToml toml `shouldBe` Nothing

        it "reads a file written before the dependency pin existed as pinning nothing" $ do
            let toml = "version = 1\ndisplayName = \"DB\"\nformat = \"ecospold2\"\ndataPath = \"data\"\n"
            fmap umDepends (parseMetaToml toml) `shouldBe` Just []

    -- -----------------------------------------------------------------------
    -- discoverUploadedDatabases
    -- -----------------------------------------------------------------------
    describe "discoverUploadedDatabases" $ around_ withScratchDataDir $ do
        it "leaves out a child whose system model cannot be read, and still finds the others" $ do
            child <- uploadNamed "child" baseMeta{umSource = Just "plain", umReading = ByModel (modelDividingBy Price)}
            _ <- uploadNamed "plain" baseMeta
            said <- logOf child $ heldOpen (child </> "system-model.toml") $ found `shouldReturn` ["plain"]
            said `shouldSatisfy` any ("cannot be read" `isInfixOf`)

        it "says once why it refuses a meta.toml" $ do
            home <- uploadNamed "old" baseMeta
            writeFile (home </> "meta.toml") "version = 8\ndisplayName = \"DB\"\nformat = \"simapro\"\ndataPath = \"d\"\nallocation = \"price\"\n"
            said <- logOf home $ found `shouldReturn` []
            length said `shouldBe` 1
            said `shouldSatisfy` all ("price" `isInfixOf`)

        it "takes none of its own folders for a database, when there is none" $ do
            uploads <- takeDirectory <$> getDatabaseUploadsDir
            _ <- getMethodUploadsDir
            createDirectoryIfMissing True (uploads </> "units")
            logOf uploads (found `shouldReturn` []) `shouldReturn` []

        it "still reads a database kept in the folder older versions wrote to" $ do
            uploads <- takeDirectory <$> getDatabaseUploadsDir
            createDirectoryIfMissing True (uploads </> "older")
            writeUploadMeta (uploads </> "older") baseMeta
            found `shouldReturn` ["older"]

    -- -----------------------------------------------------------------------
    -- readUploadMeta / writeUploadMeta (IO roundtrip)
    -- -----------------------------------------------------------------------
    describe "readUploadMeta / writeUploadMeta" $ do
        it "tells a directory without meta.toml from one whose meta.toml cannot be read, or is refused" $
            withSystemTempDirectory "volca-test" $ \dir -> do
                readUploadMeta dir `shouldReturn` Left MetaAbsent
                writeUploadMeta dir baseMeta
                unread <- heldOpen (dir </> "meta.toml") (readUploadMeta dir)
                unread `shouldSatisfy` \case
                    Left (MetaUnreadable _) -> True
                    _ -> False
                writeFile (dir </> "meta.toml") "source = \"plain\"\n"
                readUploadMeta dir `shouldReturn` Left (MetaRefused (Just "plain") "it states no version")

        it "round-trips write then read" $
            withSystemTempDirectory "volca-test" $ \dir -> do
                writeUploadMeta dir baseMeta
                result <- readUploadMeta dir
                result `shouldBe` Right baseMeta

        it "round-trips with description" $
            withSystemTempDirectory "volca-test" $ \dir -> do
                let meta = baseMeta{umDescription = Just "test"}
                writeUploadMeta dir meta
                result <- readUploadMeta dir
                result `shouldBe` Right meta

-- | The names of the uploaded databases the engine finds.
found :: IO [T.Text]
found = map (\(slug, _, _) -> slug) <$> discoverUploadedDatabases

-- | The folder of an upload of this name, holding this meta.toml.
uploadNamed :: FilePath -> UploadMeta -> IO FilePath
uploadNamed name meta = do
    home <- (</> name) <$> getDatabaseUploadsDir
    createDirectoryIfMissing True home
    writeUploadMeta home meta
    pure home
