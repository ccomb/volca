{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module CrateSpec (spec) where

import Codec.Archive.Zip (Archive (..), Entry (..), filesInArchive, findEntryByPath, fromEntry, toArchive)
import Conduit (runConduit, sinkLazy, (.|))
import Control.Monad (void)
import Crypto.Hash (Digest, SHA256, hashlazy)
import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time.Calendar (fromGregorian)
import qualified Data.UUID as UUID
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Config (DatabaseConfig (..), Dependencies (..), SoftwareConfig (..))
import Data.List.NonEmpty (NonEmpty (..))
import Database.Crate
import Database.ExportNote (ExportReport (..), NoteLevel (..), changed, itemized)
import Database.History (Original (..))
import Database.SystemModel (Rule (..), Traced (..), parseSystemModel)
import Database.Upload (DatabaseFormat (..), UploadContent (..), UploadData (..), WritableFormat (..), handleUpload)
import Types (Acceptance (..), AllocationProperty (..), Attribution (..), Disclosure (..), FileReading (..), GeographyPolicy (..), Licence (..), OwnLicence (..), Permission (..), Reading (..), Reason (..), Release (..), StandardLicence (..), UsageCount (..))
import qualified Zip

ecoinvent :: Release
ecoinvent = Release{releaseName = "ecoinvent", releaseVersion = "3.12", releaseSystemModel = Just "Allocation, cut-off by classification"}

input :: Licence -> CrateInput
input licence =
    CrateInput
        { ciName = "Bread"
        , ciDescription = Just "A loaf, baked in France"
        , ciPublished = fromGregorian 2026 10 4
        , ciLicence = licence
        , ciRequires = [Dependency "ecoinvent-312" (Declared ecoinvent)]
        , ciChanges = Nothing
        }

-- | Written for no software in particular, from the bread's own sources.
flat :: Flat
flat = Flat{flFormat = EcoSpold2, flMadeFrom = ReadFrom sources, flRenamedAfter = Nothing, flNotes = [], flSoftware = Nothing}

sources :: Identity
sources = Identity{idFiles = "f11e5", idPatches = Nothing, idJournal = Just "j0a1", idReading = "none"}

modelText :: Text
modelText = "# Cheese apart\nname = \"Dairy\"\nversion = \"1.0.0\"\n[allocation]\ndefault = \"price\"\n"

-- | A child of the bread's own sources, one piece of a dairy block traced.
division :: Division
division =
    Division
        { dvParent = "Bread parent"
        , dvParentIdentity = sources
        , dvJournal = Nothing
        , dvModel = either (error . T.unpack) id (parseSystemModel modelText)
        , dvEngine = "0.16.1"
        , dvMade = Nothing
        , dvTrace = [Traced{trProcess = (UUID.nil, UUID.nil), trParent = (UUID.nil, UUID.nil), trActivity = "Dairy", trProduct = "Whey, \"sweet\"", trShare = Just 23.4, trRule = Divided WetMass (Just (Reason "Dairies weigh their milk.")) [], trParameters = []}]
        }

-- | Every @\@id@ an entity of the graph refers to, the entities' own left out.
references :: Value -> [Text]
references (Object o) = case KM.lookup "@graph" o of
    Just (Array graph) -> concat [concatMap inside (KM.elems (KM.delete "@id" fields)) | Object fields <- foldr (:) [] graph]
    _ -> []
  where
    inside :: Value -> [Text]
    inside (Object r) | Just (String target) <- KM.lookup "@id" r, KM.size r == 1 = [target]
    inside (Array vs) = concatMap inside (foldr (:) [] vs)
    inside _ = []
references _ = []

payload :: BL.ByteString
payload = "the export, byte for byte"

crate :: Licence -> Value
crate licence = crateMetadata "bread" (input licence) flat measuredPayload

-- | The export's size and digest, as a package's description gives them.
measuredPayload :: Measured
measuredPayload = Measured{msSize = BL.length payload, msDigest = showDigest payload}

showDigest :: BL.ByteString -> Text
showDigest bytes = T.pack (show (hashlazy bytes :: Digest SHA256))

-- | The package of this export, written out as it would be sent.
packed :: Text -> CrateInput -> IO BL.ByteString
packed name input' = packedAs name input' flat

packedAs :: Text -> CrateInput -> Flat -> IO BL.ByteString
packedAs name input' flat' = runConduit (packageExport name input' flat' (Zip.Measured (BL.length payload)) payload .| sinkLazy)

-- | A zip of these entries, for a fixture whose names all fit.
zipped :: [(FilePath, BS.ByteString)] -> BL.ByteString
zipped = either (error . T.unpack) id . Zip.zipFiles

-- | A package as an upload opens it: its export saved beside it, then read back.
data Unpacked = Unpacked {oPayload :: BL.ByteString, oLicence :: Licence, oRequires :: [Required]}
    deriving (Eq, Show)

opened :: BL.ByteString -> IO (Either Text (Maybe Unpacked))
opened bytes = withSystemTempDirectory "package" $ \dir -> do
    let archive = dir </> "upload"
        saved = dir </> "export"
    BL.writeFile archive bytes
    openPackage archive >>= \case
        Right (Just (DataPackage package)) ->
            savePayload archive package saved
                >>= traverse (\() -> (\export -> Just (Unpacked (BL.fromStrict export) (pkLicence package) (pkRequires package))) <$> BS.readFile saved)
        Right (Just (WorkPackage _)) -> pure (Left "a work package")
        Left err -> pure (Left err)
        Right Nothing -> pure (Right Nothing)

-- | The entity of the graph with this @\@id@, when there is exactly one.
entity :: Text -> Value -> Maybe Value
entity target (Object o) = case KM.lookup "@graph" o of
    Just (Array graph) -> case [e | e@(Object fields) <- foldr (:) [] graph, KM.lookup "@id" fields == Just (String target)] of
        [e] -> Just e
        _ -> Nothing
    _ -> Nothing
entity _ _ = Nothing

text :: Value -> Maybe Text
text (String t) = Just t
text _ = Nothing

field :: Text -> Value -> Maybe Value
field key (Object o) = KM.lookup (K.fromText key) o
field _ _ = Nothing

config :: Text -> Maybe Release -> DatabaseConfig
config name release =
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

-- | The files a bakery was uploaded with, under this folder.
bakeryFiles :: FilePath -> OriginalFiles
bakeryFiles root = OriginalFiles{ogRoot = root, ogFiles = ["datasets/flour.spold", "datasets/loaf.spold"], ogDataPath = "datasets", ogDisplayName = "Bakery data", ogReading = "declared"}

withBakeryFiles :: (FilePath -> IO a) -> IO a
withBakeryFiles act =
    withSystemTempDirectory "original" $ \root -> do
        createDirectoryIfMissing True (root </> "datasets")
        BS.writeFile (root </> "datasets" </> "loaf.spold") "<loaf/>"
        BS.writeFile (root </> "datasets" </> "flour.spold") "<flour/>"
        act root

spec :: Spec
spec = do
    describe "crateMetadata" $ do
        it "points the descriptor at the root, as RO-Crate requires" $
            (entity "ro-crate-metadata.json" (crate LicenceUnstated) >>= field "about")
                `shouldBe` Just (toJSON (KM.singleton "@id" (String "./")))

        it "names the export it carries, with its digest" $ do
            let file = entity "bread.zip" (crate LicenceUnstated)
            (file >>= field "sha256") `shouldBe` Just (String (showDigest payload))
            (file >>= field "encodingFormat") `shouldBe` Just (String "application/zip")

        it "names each release it was built on, system model and all" $ do
            let release = entity "#release-0" (crate LicenceUnstated)
            (release >>= field "name") `shouldBe` Just (String "ecoinvent")
            (release >>= field "version") `shouldBe` Just (String "3.12")
            (release >>= field "additionalProperty") `shouldBe` Just (toJSON (KM.singleton "@id" (String "#release-0-system-model")))
            (entity "#release-0-system-model" (crate LicenceUnstated) >>= field "value") `shouldBe` Just (String "Allocation, cut-off by classification")

        it "points a standard licence at its SPDX page" $
            (entity "./" (crate (LicenceStandard CCBY)) >>= field "license")
                `shouldBe` Just (toJSON (KM.singleton "@id" (String "https://spdx.org/licenses/CC-BY-4.0")))

        it "carries an own licence's text and what it refuses" $ do
            let own = LicenceOwn OwnLicence{ownText = "Members only", ownRefused = S.fromList [Download], ownAttribution = AttributionRequired, ownAcceptance = AcceptanceAsked (Counted ReadersAnonymous)}
                licence = entity "#licence" (crate own)
            (licence >>= field "description") `shouldBe` Just (String "Members only")
            (entity "#licence-refuses" (crate own) >>= field "value") `shouldBe` Just (toJSON ["download" :: Text])
            (entity "#licence-attribution" (crate own) >>= field "value") `shouldBe` Just (Bool True)
            (entity "#licence-accept" (crate own) >>= field "value") `shouldBe` Just (Bool True)
            (entity "#licence-usage" (crate own) >>= field "value") `shouldBe` Just (String "anonymous")

        it "states no licence rather than claim one" $
            (entity "./" (crate LicenceUnstated) >>= field "license") `shouldBe` Nothing

    describe "requiredReleases" $ do
        it "reads the release of every dependency" $
            requiredReleases (M.fromList [("ei", config "ei" (Just ecoinvent))]) ["ei"] `shouldBe` [Dependency "ei" (Declared ecoinvent)]

        it "keeps a dependency with no release, as undeclared" $
            requiredReleases (M.fromList [("a", config "a" (Just ecoinvent)), ("b", (config "b" Nothing){dcDisplayName = "B"})]) ["a", "b"]
                `shouldBe` [Dependency "a" (Declared ecoinvent), Dependency "b" (Undeclared "B")]

    describe "packageExport" $ do
        it "holds the export unchanged beside its description" $ do
            archive <- toArchive <$> packed "bread" (input LicenceUnstated)
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "bread.zip", "EXPORT-REPORT.json", "ro-crate-preview.html"]
            fromEntry <$> findEntryByPath "bread.zip" archive `shouldBe` Just payload
            (decode . fromEntry =<< findEntryByPath "ro-crate-metadata.json" archive) `shouldBe` Just (crate LicenceUnstated)

        it "puts the export at the root of the zip, named after the database" $ do
            archive <- toArchive <$> packed "bread" (input LicenceUnstated)
            filter ("payload/" `T.isPrefixOf`) (map T.pack (filesInArchive archive)) `shouldBe` []

        it "writes the description after the export, with the export's digest and size" $ do
            archive <- toArchive <$> packed "bread" (input LicenceUnstated)
            map eRelativePath (zEntries archive) `shouldBe` ["bread.zip", "EXPORT-REPORT.json", "ro-crate-preview.html", "ro-crate-metadata.json"]
            let file = entity "bread.zip" =<< decode . fromEntry =<< findEntryByPath "ro-crate-metadata.json" archive
            (file >>= field "sha256") `shouldBe` Just (String (showDigest payload))
            (file >>= field "contentSize") `shouldBe` Just (String (T.pack (show (BL.length payload))))

        it "names the export as the root's main entity" $
            (entity "./" (crate LicenceUnstated) >>= field "mainEntity") `shouldBe` Just (toJSON (KM.singleton "@id" (String "bread.zip")))

        it "keeps the export apart from a companion of the same name" $ do
            let child = (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes\n", chOriginal = Just (Original "bakery" Nothing)}}
            packaged <- packedAs "allocation" child flat{flFormat = SimaProCSV, flMadeFrom = DividedFrom division}
            filesInArchive (toArchive packaged) `shouldContain` ["allocation-data.csv"]
            filesInArchive (toArchive packaged) `shouldContain` ["allocation.csv"]
            fmap (fmap oPayload) <$> opened packaged `shouldReturn` Right (Just payload)

        -- An engine that reads exactly one file in the package must keep reading an unchanged database's.
        it "adds only its report and its page beside an unchanged database's export, whatever its licence" $ do
            archive <- toArchive <$> packed "bread" (input (LicenceStandard CCBY))
            filesInArchive archive
                `shouldMatchList` ["ro-crate-metadata.json", "bread.zip", "EXPORT-REPORT.json", "ro-crate-preview.html"]

        it "carries every note, with every item, in EXPORT-REPORT.json" $ do
            let notes = [itemized Unlinked (T.pack ("note " <> show n)) [T.replicate 255 (T.pack (show i)) | i <- [1 .. 20 :: Int]] | n <- [1 .. 30 :: Int]]
            archive <- toArchive <$> packedAs "bread" (input LicenceUnstated) flat{flNotes = notes}
            (decode . fromEntry =<< findEntryByPath "EXPORT-REPORT.json" archive) `shouldBe` Just (ExportReport notes 0)

        it "lists EXPORT-REPORT.json as a part about the export" $ do
            let report = entity "EXPORT-REPORT.json" (crate LicenceUnstated)
            (report >>= field "about") `shouldBe` Just (toJSON (KM.singleton "@id" (String "bread.zip")))
            (report >>= field "encodingFormat") `shouldBe` Just (String "application/json")
            references (crate LicenceUnstated) `shouldSatisfy` elem "EXPORT-REPORT.json"

        it "writes ro-crate-preview.html beside the description, not among the parts" $ do
            archive <- toArchive <$> packed "bread" (input LicenceUnstated)
            filesInArchive archive `shouldContain` ["ro-crate-preview.html"]
            references (crate LicenceUnstated) `shouldSatisfy` notElem "ro-crate-preview.html"

        it "names in the preview the file to import, the software, the licence and the releases" $ do
            let page = cratePreview "bread" (input (LicenceStandard CCBY)){ciRequires = [Dependency "ei" (Declared ecoinvent), Dependency "b" (Undeclared "B")]} flat{flSoftware = Just "Brightway"}
            mapM_ (\needle -> page `shouldSatisfy` T.isInfixOf needle) ["bread.zip", "Brightway", "CC-BY-4.0", "ecoinvent 3.12", "B", "not declared"]

        it "escapes what the notes say" $ do
            let page = cratePreview "bread" (input LicenceUnstated) flat{flNotes = [changed "a <b> & \"c\""]}
            page `shouldSatisfy` T.isInfixOf "a &lt;b&gt; &amp; &quot;c&quot;"

    describe "a modified database's package" $ do
        let own = LicenceOwn OwnLicence{ownText = "Members only", ownRefused = S.fromList [Resell], ownAttribution = AttributionRequired, ownAcceptance = AcceptanceAsked NotCounted}
            original = Release{releaseName = "Bakery data", releaseVersion = "2025", releaseSystemModel = Nothing}
            modified = (input own){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Just (Original "bakery" (Just original))}}
            packaged = packed "bread" modified
            metadata = crateMetadata "bread" modified flat measuredPayload
        it "carries the changes report and the licence in plain words beside the export" $ do
            archive <- toArchive <$> packaged
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "bread.zip", "CHANGES.md", "LICENCE.txt", "EXPORT-REPORT.json", "ro-crate-preview.html"]
            fromEntry <$> findEntryByPath "CHANGES.md" archive `shouldBe` Just "# Changes to Bread\n"
            fromEntry <$> findEntryByPath "LICENCE.txt" archive `shouldBe` Just "Members only"

        it "cites the original it was made from, and says it is not the original" $ do
            (entity "./" metadata >>= field "citation") `shouldBe` Just (toJSON (KM.singleton "@id" (String "#original")))
            (entity "#original" metadata >>= field "version") `shouldBe` Just (String "2025")
            fmap (T.isInfixOf "not endorsed by the publisher of the original") (entity "./" metadata >>= field "description" >>= text)
                `shouldBe` Just True

        it "reads back as its export alone, requiring no more than it did" $ do
            bytes <- packaged
            fmap (fmap (\p -> (oPayload p, oLicence p, oRequires p))) <$> opened bytes `shouldReturn` Right (Just (payload, own, [Declared ecoinvent]))

    describe "the package of a database written from an empty one" $ do
        let written = (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Nothing}}
            metadata = crateMetadata "bread" written flat measuredPayload
        it "cites no original, and says it was written in Volca" $ do
            entity "#original" metadata `shouldBe` Nothing
            (entity "./" metadata >>= field "citation") `shouldBe` Nothing
            (entity "./" metadata >>= field "description" >>= text) `shouldBe` Just "Bread, written in Volca from an empty database. CHANGES.md lists every change and its reason. A loaf, baked in France"
        it "says its changes report lists its changes, not changes to an original" $
            cratePreview "bread" written flat `shouldSatisfy` T.isInfixOf "every change made, and its reason."

    describe "a work package" $ do
        let original = Release{releaseName = "Bakery data", releaseVersion = "2025", releaseSystemModel = Just "cut-off"}
            -- The last line was cut by a crash inside a character: it goes as written.
            journal = "{\"v\":1,\"at\":\"2026-12-01T10:00:00Z\",\"op\":\"edit\"}\n{\"note\":\"caf\195"
            relink = "consumer,supplier\r\nBread,Flour\r\n"
            modified = (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Just (Original "bakery" (Just original))}}
            written = (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Nothing}}
            onFiles = onFilesWith Nothing
            onFilesWith carried = Replay{rpJournal = Shipped journal "0.21.0 (abc)" (OnOriginal FilesRead{frOriginal = "bakery-2025", frRelease = Just original, frReading = "declared", frPatches = Just "a1b2", frCarried = carried}), rpRelink = Just relink, rpScenariosLeft = True}
            onNothing = Replay{rpJournal = Shipped journal "0.21.0 (abc)" OnNothing, rpRelink = Nothing, rpScenariosLeft = False}
            -- A database nobody changed: its journal is empty, and no report lists a change.
            own root = Replay{rpJournal = Shipped "" "0.21.0 (abc)" (OnItsFiles (bakeryFiles root)), rpRelink = Just relink, rpScenariosLeft = False}
            unchanged = input LicenceUnstated
            metadata = workMetadata modified onFiles []
            blank = workMetadata written onNothing []
            work input' replay = runConduit (packageWork input' replay .| sinkLazy)
            replaysOn graph = entity "#journal-replays-on" graph >>= field "value"
        it "carries the journal as written, the changes report and the relink mapping, and no data" $ do
            archive <- toArchive <$> work modified onFiles
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "CHANGES.md", "journal.jsonl", "relink.csv", "ro-crate-preview.html"]
            fromEntry <$> findEntryByPath "journal.jsonl" archive `shouldBe` Just journal
            fromEntry <$> findEntryByPath "relink.csv" archive `shouldBe` Just relink

        it "carries a database written from an empty one without a relink mapping it does not have" $ do
            archive <- toArchive <$> work written onNothing
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "CHANGES.md", "journal.jsonl", "ro-crate-preview.html"]

        -- An engine that reads a package's data by its main entity must refuse this one, not take the journal for data.
        it "names no main entity" $
            (entity "./" metadata >>= field "mainEntity") `shouldBe` Nothing

        it "says what the journal replays on, and the engine that exported it" $ do
            replaysOn metadata `shouldBe` Just (String "original")
            replaysOn blank `shouldBe` Just (String "nothing")
            (entity "journal.jsonl" metadata >>= field "isBasedOn") `shouldBe` Just (toJSON (KM.singleton "@id" (String "#original")))
            (entity "journal.jsonl" blank >>= field "isBasedOn") `shouldBe` Nothing
            (entity "#engine" metadata >>= field "softwareVersion") `shouldBe` Just (String "0.21.0 (abc)")

        it "names the original as the arrival must read it" $ do
            (entity "#original" metadata >>= field "identifier") `shouldBe` Just (String "bakery-2025")
            (entity "#original" metadata >>= field "version") `shouldBe` Just (String "2025")
            (entity "#original-system-model" metadata >>= field "value") `shouldBe` Just (String "cut-off")
            (entity "#original-reading" metadata >>= field "value") `shouldBe` Just (String "declared")
            (entity "#original-patches-sha256" metadata >>= field "value") `shouldBe` Just (String "a1b2")
            entity "#original" blank `shouldBe` Nothing

        it "refers only to entities its graph holds" $
            mapM_ (\graph -> filter (\target -> isNothing (entity target graph) && not (T.isPrefixOf "https://" target)) (references graph) `shouldBe` []) [metadata, blank, workMetadata unchanged onFiles [], workMetadata unchanged (own "") [], workMetadata modified (own "") []]

        it "lists each of its files by its digest" $ do
            archive <- toArchive <$> work modified onFiles
            (entity "journal.jsonl" metadata >>= field "sha256") `shouldBe` Just (String (showDigest journal))
            (entity "relink.csv" metadata >>= field "sha256") `shouldBe` (String . showDigest . fromEntry <$> findEntryByPath "relink.csv" archive)

        it "says in its first page that it is for Volca, and what the journal replays on" $ do
            workPreview modified onFiles `shouldSatisfy` T.isInfixOf "import it in Volca"
            workPreview modified onFiles `shouldSatisfy` T.isInfixOf "on the files of bakery-2025"
            workPreview written onNothing `shouldSatisfy` T.isInfixOf "from an empty database"

        it "says when the saved scenarios stay behind" $ do
            workPreview modified onFiles `shouldSatisfy` T.isInfixOf "saved scenarios are not in it"
            workPreview written onNothing `shouldSatisfy` (not . T.isInfixOf "saved scenarios")
            (entity "./" metadata >>= field "description" >>= text) `shouldSatisfy` maybe False (T.isInfixOf "saved scenarios are not in it")

        -- What an engine reading only packages of data does with it: its description names no data.
        it "is refused by an engine reading packages of data" $
            either (T.isInfixOf "payload/" . T.pack) (const False) (parseEither described metadata) `shouldBe` True

        it "is read back as a work package: its files by digest, its licence, the databases it links to and what it replays on" $ do
            bytes <- work modified{ciRequires = [Dependency "ei-312" (Declared ecoinvent), Dependency "flour" (Undeclared "Flour")]} onFiles
            withSystemTempDirectory "work" $ \dir -> do
                BL.writeFile (dir </> "upload") bytes
                openPackage (dir </> "upload") >>= \case
                    Right (Just (WorkPackage w)) -> do
                        w
                            `shouldBe` Work
                                { wkJournal = showDigest journal
                                , wkRelink = Just (showDigest relink)
                                , wkLicence = LicenceUnstated
                                , wkDepends = [Dependency "ei-312" (Declared ecoinvent), Dependency "flour" (Undeclared "Flour")]
                                , wkOrigin = AnOriginal (ReplaysOn (Dependency "bakery-2025" (Declared original)) ReadDeclared Nothing)
                                }
                        createDirectoryIfMissing True (dir </> "home")
                        saveWork (dir </> "upload") w (dir </> "home") `shouldReturn` Right ()
                        BL.readFile (dir </> "home" </> "journal.jsonl") `shouldReturn` journal
                        BL.readFile (dir </> "home" </> "relink.csv") `shouldReturn` relink
                    other -> expectationFailure ("not read as a work package: " <> show (void <$> other))

        it "refuses a journal changed after it was packaged" $ do
            bytes <- work written onNothing
            let tampered = zipped (("journal.jsonl", "{}\n") : [(eRelativePath e, BL.toStrict (fromEntry e)) | e <- zEntries (toArchive bytes), eRelativePath e /= "journal.jsonl"])
            withSystemTempDirectory "work" $ \dir -> do
                BL.writeFile (dir </> "upload") tampered
                Right (Just (WorkPackage w)) <- openPackage (dir </> "upload")
                saveWork (dir </> "upload") w dir >>= (`shouldSatisfy` either (T.isInfixOf "does not match the digest") (const False))

        it "carries its original's files as they are, each by its digest, and is read back with them" $
            withBakeryFiles $ \root -> do
                bytes <- work modified (onFilesWith (Just (bakeryFiles root)))
                let archive = toArchive bytes
                    graph = decode . fromEntry =<< findEntryByPath "ro-crate-metadata.json" archive
                fromEntry <$> findEntryByPath "original/datasets/loaf.spold" archive `shouldBe` Just "<loaf/>"
                (graph >>= entity "original/datasets/loaf.spold" >>= field "sha256") `shouldBe` Just (String (showDigest "<loaf/>"))
                (graph >>= entity "#original" >>= field "hasPart") `shouldSatisfy` isJust
                withSystemTempDirectory "work" $ \dir -> do
                    BL.writeFile (dir </> "upload") bytes
                    openPackage (dir </> "upload") >>= \case
                        Right (Just (WorkPackage w)) -> do
                            (caDataPath <$> workCarries w) `shouldBe` Just "datasets"
                            (caDisplayName <$> workCarries w) `shouldBe` Just "Bakery data"
                            (map cfPath . caFiles <$> workCarries w) `shouldBe` Just ["original/datasets/flour.spold", "original/datasets/loaf.spold"]
                            mapM_ (\c -> saveCarried (dir </> "upload") c (dir </> "home") `shouldReturn` Right ()) (workCarries w)
                            BS.readFile (dir </> "home" </> "datasets" </> "flour.spold") `shouldReturn` "<flour/>"
                        other -> expectationFailure ("not read as a work package: " <> show (void <$> other))

        it "carries the files a database owns, and says its journal replays on them" $
            withBakeryFiles $ \root -> do
                archive <- toArchive <$> work unchanged (own root)
                filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "journal.jsonl", "relink.csv", "original/datasets/flour.spold", "original/datasets/loaf.spold", "ro-crate-preview.html"]
                fromEntry <$> findEntryByPath "original/datasets/loaf.spold" archive `shouldBe` Just "<loaf/>"
                let graph = decode . fromEntry =<< findEntryByPath "ro-crate-metadata.json" archive
                (graph >>= replaysOn) `shouldBe` Just (String "its own files")
                (graph >>= entity "#files" >>= field "name") `shouldBe` Just (String "Bakery data")
                (graph >>= entity "#files-data-path" >>= field "value") `shouldBe` Just (String "original/datasets")
                (graph >>= entity "#files-own-reading" >>= field "value") `shouldBe` Just (String "declared")
                (graph >>= entity "journal.jsonl" >>= field "isBasedOn") `shouldBe` Just (toJSON (KM.singleton "@id" (String "#files")))
                (graph >>= entity "#original") `shouldBe` Nothing

        it "is read back with the files its database owns" $
            withBakeryFiles $ \root -> withSystemTempDirectory "work" $ \dir -> do
                BL.writeFile (dir </> "upload") =<< work unchanged (own root)
                Right (Just (WorkPackage w)) <- openPackage (dir </> "upload")
                wkJournal w `shouldBe` showDigest ""
                wkOrigin w
                    `shouldBe` ItsOwnFiles
                        CarriedOriginal
                            { caFiles = [CarriedFile "original/datasets/flour.spold" (showDigest "<flour/>"), CarriedFile "original/datasets/loaf.spold" (showDigest "<loaf/>")]
                            , caDataPath = "datasets"
                            , caDisplayName = "Bakery data"
                            , caReading = ReadDeclared
                            }

        it "names the original of a copy that changes nothing" $ do
            let graph = workMetadata unchanged onFiles []
            (entity "#original" graph >>= field "version") `shouldBe` Just (String "2025")
            (entity "#original" graph >>= field "identifier") `shouldBe` Just (String "bakery-2025")

        it "says in its first page that it carries the files it was uploaded with, and whether they were changed" $ do
            workPreview unchanged (own "") `shouldSatisfy` T.isInfixOf "on the files it was uploaded with, which it carries"
            workPreview unchanged (own "") `shouldSatisfy` T.isInfixOf "empty, since nothing was changed"
            workPreview modified onFiles `shouldSatisfy` T.isInfixOf "every change, as Volca replays them"

        it "refuses to write a carried file outside its original's folder" $
            withSystemTempDirectory "work" $ \dir -> do
                let escaping = CarriedOriginal{caFiles = [CarriedFile "original/../meta.toml" "00"], caDataPath = ".", caDisplayName = "Bakery", caReading = ReadDeclared}
                saveCarried (dir </> "upload") escaping dir >>= (`shouldSatisfy` either (T.isInfixOf "no file of its original") (const False))
                doesFileExist (dir </> "meta.toml") `shouldReturn` False

        it "refuses an original's file names a zip cannot hold apart" $ do
            carriedNameRefusal ["datasets/a.spold", "datasets/b.spold"] `shouldBe` Nothing
            carriedNameRefusal ["Export 3.1: final.csv"] `shouldSatisfy` isJust
            carriedNameRefusal ["Flour.spold", "flour.spold"] `shouldSatisfy` isJust

        it "is named for Volca, after the database and the day" $
            workName "Bread: v2" (fromGregorian 2026 12 16) `shouldBe` "bread-v2.2026-12-16.volca.zip"

    describe "an export's package" $
        it "carries no journal, its data written in a format being what it holds" $ do
            archive <- toArchive <$> packed "bread" (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Nothing}}
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "bread.zip", "CHANGES.md", "EXPORT-REPORT.json", "ro-crate-preview.html"]

    describe "a child's package" $ do
        let modified = (input LicenceUnstated){ciChanges = Just Changes{chReport = "# Changes to Bread\n", chOriginal = Just (Original "bakery" Nothing)}}
            divided = flat{flMadeFrom = DividedFrom division}
            packaged = packedAs "bread" modified divided
            metadata = crateMetadata "bread" modified divided measuredPayload
            parentMetadata = crateMetadata "bread-parent" modified flat measuredPayload
        it "carries the model as its author wrote it, and the table of each piece" $ do
            archive <- toArchive <$> packaged
            filesInArchive archive `shouldMatchList` ["ro-crate-metadata.json", "bread.zip", "CHANGES.md", "system-model.toml", "allocation.csv", "EXPORT-REPORT.json", "ro-crate-preview.html"]
            fromEntry <$> findEntryByPath "system-model.toml" archive `shouldBe` Just (BL.fromStrict (T.encodeUtf8 modelText))
            fromEntry <$> findEntryByPath "allocation.csv" archive
                `shouldBe` Just
                    ( "process_id,parent_process_id,activity,product,share_percent,rule\r\n"
                        <> "00000000-0000-0000-0000-000000000000_00000000-0000-0000-0000-000000000000,00000000-0000-0000-0000-000000000000_00000000-0000-0000-0000-000000000000,Dairy,\"Whey, \"\"sweet\"\"\",23.4,\"wet mass, exception: Dairies weigh their milk.\"\r\n"
                    )

        it "names the parent by the same digests as the parent's own package" $ do
            (entity "#parent-files-sha256" metadata >>= field "value") `shouldBe` Just (String "f11e5")
            (entity "#parent-journal-sha256" metadata >>= field "value") `shouldBe` Just (String "j0a1")
            (entity "#files-sha256" parentMetadata >>= field "value") `shouldBe` Just (String "f11e5")
            (entity "#journal-sha256" parentMetadata >>= field "value") `shouldBe` Just (String "j0a1")

        it "describes its division as a Process Run Crate action of the engine on the parent and the model" $ do
            (entity "./" metadata >>= field "conformsTo") `shouldBe` Just (toJSON (KM.singleton "@id" (String "https://w3id.org/ro/wfrun/process/0.5")))
            (entity "#division" metadata >>= field "instrument") `shouldBe` Just (toJSON (KM.singleton "@id" (String "#engine")))
            (entity "#division" metadata >>= field "object") `shouldBe` Just (toJSON [KM.singleton "@id" (String "#parent"), KM.singleton "@id" (String "system-model.toml")])
            (entity "#engine" metadata >>= field "softwareVersion") `shouldBe` Just (String "0.16.1")

        it "refers only to entities its graph holds" $
            filter (\target -> isNothing (entity target metadata) && not (T.isPrefixOf "https://" target)) (references metadata) `shouldBe` []

        it "reads back as its export alone" $ do
            bytes <- packaged
            fmap (fmap oPayload) <$> opened bytes `shouldReturn` Right (Just payload)

    describe "a package whose flows were renamed after a target" $ do
        let renamed = flat{flRenamedAfter = Just (RenamedFlows "the flow list reader-flows" "source_name,target_name\r\nMercury,Mercury\r\n")}
            metadata = crateMetadata "bread" (input LicenceUnstated) renamed measuredPayload
        it "names the target in its description" $
            (entity "./" metadata >>= field "description" >>= text) `shouldSatisfy` maybe False ("named after the flow list reader-flows" `T.isInfixOf`)

        it "carries the report on every flow, as a CSV file it lists" $ do
            (entity "FLOW-RENAMING.csv" metadata >>= field "encodingFormat") `shouldBe` Just (String "text/csv")
            references metadata `shouldSatisfy` elem "FLOW-RENAMING.csv"

        it "reads back as its export alone" $ do
            bytes <- packedAs "bread" (input LicenceUnstated) renamed
            fmap (fmap oPayload) <$> opened bytes `shouldReturn` Right (Just payload)

    describe "openPackage" $ do
        let own = LicenceOwn OwnLicence{ownText = "Members only", ownRefused = S.fromList [Resell], ownAttribution = AttributionNotRequired, ownAcceptance = AcceptanceAsked (Counted ReadersNamed)}
        it "reads back the export, its licence and the releases it requires" $ do
            bytes <- packed "bread" (input own)
            fmap (fmap (\p -> (oPayload p, oLicence p, oRequires p))) <$> opened bytes `shouldReturn` Right (Just (payload, own, [Declared ecoinvent]))

        it "reads back a release that is not declared" $ do
            let undeclared = (input LicenceUnstated){ciRequires = [Dependency "ei" (Declared ecoinvent), Dependency "b" (Undeclared "B")]}
            bytes <- packed "bread" undeclared
            fmap (fmap oRequires) <$> opened bytes `shouldReturn` Right (Just [Declared ecoinvent, Undeclared "B"])
            let release = entity "#release-1" (crateMetadata "bread" undeclared flat measuredPayload)
            (release >>= field "name") `shouldBe` Just (String "B")
            (release >>= field "version") `shouldBe` Nothing
            (release >>= field "description" >>= text) `shouldSatisfy` maybe False ("not declared" `T.isInfixOf`)

        it "reads back the package of a database whose name no zip reader takes as a file name" $ do
            bytes <- packed "Bakery: bread/2025" (input own)
            filesInArchive (toArchive bytes) `shouldContain` ["bakery-bread-2025.zip"]
            fmap (fmap oPayload) <$> opened bytes `shouldReturn` Right (Just payload)

        it "reads back the package of a database named like a device Windows reserves" $ do
            bytes <- packed "aux" (input own)
            fmap (fmap oLicence) <$> opened bytes `shouldReturn` Right (Just own)

        it "refuses an upload whose end record declares a directory past the end of the file" $ do
            let forged = "PK\x05\x06" <> BL.replicate 8 0 <> "\xFF\xFF\xFF\xFF" <> BL.replicate 6 0
            (either (T.isInfixOf "past the end") (const False) <$> opened forged) `shouldReturn` True

        it "reads back a package whose export was written as it was read, in ZIP64" $ do
            bytes <- runConduit (packageExport "bread" (input own) flat Zip.Unmeasured payload .| sinkLazy)
            BL.toStrict bytes `shouldSatisfy` BS.isInfixOf "PK\x06\x06"
            fmap (fmap (\p -> (oPayload p, oLicence p))) <$> opened bytes `shouldReturn` Right (Just (payload, own))

        it "reads back a package of more than 65 535 entries, whose count only ZIP64 holds" $ do
            let filler = [("filler/" <> show i <> ".txt", "") | i <- [1 .. 65535 :: Int]]
                bytes = zipped (("ro-crate-metadata.json", BL.toStrict (encode (crate own))) : ("bread.zip", BL.toStrict payload) : filler)
            fmap (fmap (\p -> (oPayload p, oLicence p))) <$> opened bytes `shouldReturn` Right (Just (payload, own))

        it "reads a standard licence back from its SPDX page" $ do
            bytes <- packed "bread" (input (LicenceStandard CCBY))
            fmap (fmap oLicence) <$> opened bytes `shouldReturn` Right (Just (LicenceStandard CCBY))

        it "refuses an export changed after it was packaged" $ do
            let tampered = zipped [("ro-crate-metadata.json", BL.toStrict (encode (crate LicenceUnstated))), ("bread.zip", "another export")]
            fmap (fmap oPayload) <$> opened tampered `shouldReturn` Left "The package's bread.zip does not match the digest its description gives: it was changed after it was packaged."

        it "leaves nothing behind when an upload carries an export changed after it was packaged" $
            withSystemTempDirectory "uploads" $ \dir -> do
                let archive = dir </> "upload"
                BL.writeFile archive (zipped [("ro-crate-metadata.json", BL.toStrict (encode (crate LicenceUnstated))), ("bread.zip", "another export")])
                Right (Just (DataPackage package)) <- openPackage archive
                uploaded <- handleUpload (dir </> "databases") (UploadData "Bread" Nothing (WrittenBy (savePayload archive package))) (const (pure ()))
                void uploaded `shouldBe` Left "The package's bread.zip does not match the digest its description gives: it was changed after it was packaged."
                doesDirectoryExist (dir </> "databases" </> "bread") `shouldReturn` False

        it "reads back a package written with its export under payload/" $
            fmap (fmap (\p -> (oPayload p, oRequires p))) <$> opened legacyPackage `shouldReturn` Right (Just (payload, [Declared ecoinvent]))

        it "reads a zip without a description as no package" $
            fmap (fmap oPayload) <$> opened (zipped [("data.csv", "a,b")]) `shouldReturn` Right Nothing

        it "reads bytes that are no zip as no package" $
            fmap (fmap oPayload) <$> opened "<?xml version=\"1.0\"?>" `shouldReturn` Right Nothing

    describe "payloadOf" $ do
        it "names the export after the database in plain letters and digits" $
            payloadFile (payloadOf "Bakery: bread/2025" SimaProCSV) `shouldBe` "bakery-bread-2025.csv"
        it "names it database when no plain letter or digit is left" $
            payloadFile (payloadOf "\25968\25454" SimaProCSV) `shouldBe` "database.csv"
        it "keeps it apart from a file the package carries, whatever the case" $
            payloadFile (payloadOf "Allocation" SimaProCSV) `shouldBe` "allocation-data.csv"
        it "keeps it apart from a device Windows reserves, whose name zip readers refuse" $
            map (\name -> payloadFile (payloadOf name SimaProCSV)) ["aux", "CON", "com1"] `shouldBe` ["aux-data.csv", "con-data.csv", "com1-data.csv"]

    describe "packagingAsked" $ do
        it "packages an export when the request says nothing" $ packagingAsked Nothing `shouldBe` RoCrate
        it "packages an export asked with its metadata" $ packagingAsked (Just True) `shouldBe` RoCrate
        it "sends the export alone without its metadata" $ packagingAsked (Just False) `shouldBe` Plain

    describe "exportName" $ do
        let brightway = SoftwareConfig "Brightway" Nothing (WriteBrightway :| [WriteEcoSpold1, WriteEcoSpold2, WriteSimaPro]) Nothing
            named database format software shape = exportName (DownloadName database (fromGregorian 2026 12 1) format software shape)
        it "names a package for a software's first format after the software" $
            named "mydb" WriteBrightway (Just brightway) Zipped `shouldBe` "mydb.2026-12-01.brightway.zip"
        it "adds the format when it is not the software's first" $
            named "mydb" WriteSimaPro (Just brightway) Zipped `shouldBe` "mydb.2026-12-01.brightway.simapro.zip"
        it "keeps only plain letters, digits and dashes of a software's name" $
            named "mydb" WriteEcoSpold2 (Just (SoftwareConfig "open LCA/2\233" Nothing (WriteEcoSpold2 :| []) Nothing)) Zipped `shouldBe` "mydb.2026-12-01.open-lca-2.zip"
        it "names a package for no software after its format" $
            named "mydb" WriteEcoSpold2 Nothing Zipped `shouldBe` "mydb.2026-12-01.ecospold2.zip"
        it "names the file alone with its own extension" $
            named "mydb" WriteSimaPro Nothing FileAlone `shouldBe` "mydb.2026-12-01.csv"
        it "names a database with no plain letter or digit in its name after none" $
            named "\25968\25454" WriteSimaPro Nothing FileAlone `shouldBe` "database.2026-12-01.csv"
        it "leaves out a software with no plain letter or digit in its name" $
            named "mydb" WriteEcoSpold2 (Just (SoftwareConfig "\233\233" Nothing (WriteEcoSpold2 :| []) Nothing)) Zipped `shouldBe` "mydb.2026-12-01.zip"
  where
    -- A package as the engine wrote it before its export moved to the root: under payload/, with no main entity.
    legacyPackage :: BL.ByteString
    legacyPackage =
        zipped
            [
                ( "ro-crate-metadata.json"
                , BL.toStrict . encode $
                    object
                        [ "@context" .= ("https://w3id.org/ro/crate/1.2/context" :: Text)
                        , "@graph"
                            .= [ object ["@id" .= ("ro-crate-metadata.json" :: Text), "@type" .= ("CreativeWork" :: Text), "about" .= object ["@id" .= ("./" :: Text)]]
                               , object ["@id" .= ("./" :: Text), "@type" .= ("Dataset" :: Text), "hasPart" .= object ["@id" .= ("payload/bread.zip" :: Text)], "isBasedOn" .= object ["@id" .= ("#release-0" :: Text)]]
                               , object ["@id" .= ("payload/bread.zip" :: Text), "@type" .= ("File" :: Text), "sha256" .= showDigest payload]
                               , object ["@id" .= ("#release-0" :: Text), "@type" .= ("Dataset" :: Text), "name" .= ("ecoinvent" :: Text), "version" .= ("3.12" :: Text), "additionalProperty" .= object ["@id" .= ("#release-0-system-model" :: Text)]]
                               , object ["@id" .= ("#release-0-system-model" :: Text), "@type" .= ("PropertyValue" :: Text), "name" .= ("system model" :: Text), "value" .= ("Allocation, cut-off by classification" :: Text)]
                               ]
                        ]
                )
            , ("payload/bread.zip", BL.toStrict payload)
            ]
