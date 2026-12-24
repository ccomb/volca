{-# LANGUAGE OverloadedStrings #-}

{- | Covers the end-to-end upload pipeline for openLCA JSON-LD method files:
the upload byte-stream is sniffed, persisted under the right extension,
and the loader picks it up via OlcaSchema. Regression gate for the
pre-existing bug where a JSON blob was mis-classified as CSV.
-}
module MethodUploadSpec (spec) where

import Control.Monad (forM_)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.List (intercalate, isInfixOf, sort)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (makeRelative, splitDirectories, (</>))
import System.IO (IOMode (WriteMode), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.DatabaseHandlers (formatToText, uploadMethodHandler)
import API.Types (UploadChunk (..), UploadResponse (..))
import App.Env (AppEnv (..), runApp)
import Config (MethodConfig (..), MethodOrigin (..), defaultConfig)
import Data.VisibleFiles (listDirectoryRecursive)
import Database.Manager (CachePolicy (..), DatabaseManager, initDatabaseManager, loadMethodCollection, loadMethodCollectionFromConfig)
import Database.Upload
import Method.Cache (MethodRead (..))
import Method.Types (Method (..), MethodCF (..), mcMethods)
import Progress (LogLine (llText), getLogLines)
import Servant (ServerError (..), runHandler)
import Servant.Types.SourceT (source)
import TestHelpers (withScratchDataDir)
import Zip (zipFiles)

envOf :: DatabaseManager -> AppEnv
envOf manager =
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

{- | A minimal, hand-written openLCA ImpactCategory JSON-LD document.
One impact factor is enough to assert the full pipeline parses correctly.
-}
miniImpactCategoryJson :: BL.ByteString
miniImpactCategoryJson =
    BLC.pack $
        unlines
            [ "{"
            , "  \"@context\": \"http://greendelta.github.io/olca-schema/context.jsonld\","
            , "  \"@type\": \"ImpactCategory\","
            , "  \"@id\": \"00000000-0000-0000-0000-000000000001\","
            , "  \"name\": \"Test category\","
            , "  \"referenceUnitName\": \"m2*year\","
            , "  \"impactFactors\": ["
            , "    {"
            , "      \"@type\": \"ImpactFactor\","
            , "      \"value\": 1.5,"
            , "      \"flow\": {"
            , "        \"@type\": \"Flow\","
            , "        \"@id\": \"00000000-0000-0000-0000-000000000002\","
            , "        \"name\": \"Occupation, test\","
            , "        \"flowType\": \"ELEMENTARY_FLOW\""
            , "      },"
            , "      \"unit\": { \"@type\": \"Unit\", \"name\": \"m2*year\" }"
            , "    }"
            , "  ]"
            , "}"
            ]

-- | A minimal ILCD LCIA method dataset – only the root element matters here.
miniLciaMethodXml :: BL.ByteString
miniLciaMethodXml =
    BLC.pack $
        unlines
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<LCIAMethodDataSet xmlns=\"http://lca.jrc.it/ILCD/LCIAMethod\">"
            , "</LCIAMethodDataSet>"
            ]

-- | An openLCA Process document – must NOT be picked up as a method.
miniProcessJson :: BL.ByteString
miniProcessJson =
    BLC.pack "{ \"@type\": \"Process\", \"name\": \"not a method\" }"

spec :: Spec
spec = do
    describe "detectArchiveFormat on JSON blobs" $ do
        it "routes an openLCA ImpactCategory JSON to ArchivePlainJSON (regression: was ArchivePlainCSV)" $
            detectArchiveFormat miniImpactCategoryJson `shouldBe` ArchivePlainJSON

        it "leaves an unrelated JSON blob on the plain-text branch" $
            -- Process documents start with '{' too but lack the ImpactCategory
            -- marker, so the sniff must not over-fire.
            detectArchiveFormat miniProcessJson `shouldBe` ArchivePlainCSV

    describe "detectArchiveFormat on the plain-text sniff" $ do
        it "answers ArchiveUnknown on empty input" $
            -- The emptiness guard answers first, so this passes whether or not
            -- the sniff below it reads the first byte totally. It pins the
            -- result the guard owes; the byte set is what the cases below pin.
            detectArchiveFormat BL.empty `shouldBe` ArchiveUnknown

        it "accepts the printable ASCII range and nothing outside it" $ do
            detectArchiveFormat (BL.pack [0x20]) `shouldBe` ArchivePlainCSV
            detectArchiveFormat (BL.pack [0x7E]) `shouldBe` ArchivePlainCSV
            detectArchiveFormat (BL.pack [0x1F]) `shouldBe` ArchiveUnknown
            detectArchiveFormat (BL.pack [0x7F]) `shouldBe` ArchiveUnknown

    -- One dataset sent as is has the same XML declaration and the same root
    -- element in both versions of the format. It used to be filed as EcoSpold 1
    -- whatever it was, then refused at load as holding no dataset.
    describe "a single EcoSpold dataset sent as is" $ do
        let ecoSpold2 = BLC.pack "<?xml version='1.0' encoding='UTF-8'?>\n<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold02\"><childActivityDataset/></ecoSpold>"
            ecoSpold1 = BLC.pack "<?xml version=\"1.0\"?>\n<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\"><dataset/></ecoSpold>"
            -- What an upload leaves on disk: the bytes written, then the format
            -- read back from the directory that holds them.
            stored bytes =
                withSystemTempDirectory "volca-spold-upload" $ \tmp -> do
                    let source = tmp </> "sent"
                        target = tmp </> "stored"
                    BL.writeFile source bytes
                    createDirectoryIfMissing True target
                    written <- extractArchiveFile source target
                    files <- listDirectory target
                    format <- detectDatabaseFormat target
                    pure (written, files, format)

        it "is told from EcoSpold 1 by the version its namespace names" $ do
            detectArchiveFormat ecoSpold2 `shouldBe` ArchivePlainSpold
            detectArchiveFormat ecoSpold1 `shouldBe` ArchivePlainXML

        it "is kept as a .spold and read as EcoSpold 2" $
            stored ecoSpold2 `shouldReturn` (Right (), ["data.spold"], EcoSpold2)

        it "is still kept as an .xml and read as EcoSpold 1 when it is EcoSpold 1" $
            stored ecoSpold1 `shouldReturn` (Right (), ["data.xml"], EcoSpold1)

    -- A publisher may ship one archive per dataset inside a single one.
    describe "an archive holding archives" $ do
        let zipped = BL.toStrict . either (error . T.unpack) id . zipFiles
            -- What the extraction leaves, relative to the directory it fills,
            -- written with / whatever the platform separates paths with.
            unpacked bytes =
                withSystemTempDirectory "volca-nested" $ \tmp -> do
                    let source = tmp </> "sent.zip"
                        target = tmp </> "stored"
                    BL.writeFile source (BL.fromStrict bytes)
                    createDirectoryIfMissing True target
                    written <- extractArchiveFile source target
                    files <- listDirectoryRecursive target
                    pure (written, sort (map (intercalate "/" . splitDirectories . makeRelative target) files))

        -- Peony's warning says what lily's does and is kept once; rose's says
        -- something else and is kept under the archive's name.
        it "unpacks each one where it sat, so the datasets share one directory" $
            unpacked
                ( zipped
                    [ ("flowers/rose.zip", zipped [("rose.xml", "<rose/>"), ("WARNING.txt", "rose")])
                    , ("flowers/lily.zip", zipped [("lily.xml", "<lily/>"), ("WARNING.txt", "lily")])
                    , ("flowers/peony.zip", zipped [("peony.xml", "<peony/>"), ("WARNING.txt", "lily")])
                    ]
                )
                `shouldReturn` ( Right ()
                               , ["flowers/WARNING.txt", "flowers/lily.xml", "flowers/peony.xml", "flowers/rose.xml", "flowers/rose.zip__WARNING.txt"]
                               )

        -- Renamed after its archive, a hidden file would no longer be one.
        it "leaves out the hidden files of the archives inside" $
            unpacked
                ( zipped
                    [ ("a.zip", zipped [("process.xml", "<a/>"), ("._process.xml", "a")])
                    , ("b.zip", zipped [("process.xml", "<b/>"), ("._process.xml", "b")])
                    ]
                )
                `shouldReturn` (Right (), ["b.zip__process.xml", "process.xml"])

        it "leaves an inner archive that will not extract as it was" $
            unpacked (zipped [("broken.zip", "not a zip"), ("data.xml", "<data/>")])
                `shouldReturn` (Right (), ["broken.zip", "data.xml"])

        it "refuses archives nested deeper than it unpacks" $ do
            (written, _) <- unpacked (iterate (\inner -> zipped [("inner.zip", inner)]) (zipped [("data.xml", "<data/>")]) !! 5)
            either (\reason -> T.unpack reason `shouldSatisfy` isInfixOf "nested more than") (const (expectationFailure "expected a refusal")) written

    describe "handleUpload writes JSON-LD as .json" $
        it "persists data.json (not data.csv) so the loader can dispatch through OlcaSchema" $
            withSystemTempDirectory "volca-method-upload" $ \tmp -> do
                let payload =
                        UploadData
                            { udName = "Test JSON-LD method"
                            , udDescription = Nothing
                            , udContent = UploadedBytes miniImpactCategoryJson
                            }
                result <- handleUpload tmp payload (\_ -> pure ())
                case result of
                    Left err -> expectationFailure ("upload failed: " ++ show err)
                    Right res -> do
                        urFormat res `shouldBe` OpenLcaImpactCategory
                        -- How an answer spells that format.
                        formatToText (urFormat res) `shouldBe` "openlca-jsonld"
                        let slugDir = tmp </> "test-json-ld-method"
                        files <- listDirectory slugDir
                        files `shouldContain` ["data.json"]
                        doesFileExist (slugDir </> "data.csv") `shouldReturn` False

    describe "detectDatabaseFormat on a directory with a JSON-LD ImpactCategory" $
        it "returns OpenLcaImpactCategory (covers the directory branch missed by the single-file test)" $
            withSystemTempDirectory "volca-method-detect" $ \tmp -> do
                let dir = tmp </> "method-dir"
                createDirectoryIfMissing True dir
                BL.writeFile (dir </> "impact-category.json") miniImpactCategoryJson
                detectDatabaseFormat dir `shouldReturn` OpenLcaImpactCategory

    describe "detectMethodFormat on an ILCD method package" $
        -- Regression: an EF 3.1 ILCD package ships companion spreadsheets
        -- (normalisation factors, UUID mappings) outside the method directory.
        -- The database detector saw those and called the whole thing Brightway
        -- Excel, so the Methods page advertised the wrong format.
        it "reads ILCD off the method directory, ignoring companion spreadsheets" $
            withSystemTempDirectory "volca-method-format" $ \tmp -> do
                let methodDir = tmp </> "ILCD" </> "lciamethods"
                    otherDir = tmp </> "other"
                createDirectoryIfMissing True methodDir
                createDirectoryIfMissing True otherDir
                BL.writeFile (methodDir </> "climate.xml") miniLciaMethodXml
                BL.writeFile (otherDir </> "Normalisation_Weighting_Factors.xlsx") (BLC.pack "PK stub")
                -- The database detector is the one that gets it wrong:
                detectDatabaseFormat tmp `shouldReturn` BrightwayExcel
                found <- findMethodDirectory tmp
                found `shouldBe` methodDir
                detectMethodFormat found `shouldReturn` ILCDProcess
                formatDisplayText ILCDProcess `shouldBe` "ILCD"
                -- The answer to the upload names the format the collection is kept under.
                let sent = either (error . T.unpack) BL.toStrict (zipFiles [("ILCD/lciamethods/climate.xml", BL.toStrict miniLciaMethodXml), ("other/factors.xlsx", "PK stub")])
                withScratchDataDir $ do
                    env <- envOf <$> initDatabaseManager defaultConfig NoCache
                    answer <- runHandler (runApp env (uploadMethodHandler (Just "climate") Nothing Nothing (source [UploadChunk sent])))
                    either (Left . errBody) (Right . uprFormat) answer `shouldBe` Right (Just "ilcd")

    it "answers an uploaded method collection with the name later calls take" $ do
        let sent = BL.toStrict miniImpactCategoryJson
        withScratchDataDir $ do
            manager <- initDatabaseManager defaultConfig NoCache
            answer <- runHandler (runApp (envOf manager) (uploadMethodHandler (Just "My Climate") Nothing Nothing (source [UploadChunk sent])))
            named <- either (fail . show . errBody) (pure . uprSlug) answer
            loaded <- traverse (loadMethodCollection manager) named
            fmap (either T.unpack (const "loaded")) loaded `shouldBe` Just "loaded"

    describe "detectMethodFormat when nothing matches" $ do
        it "does not read a non-SimaPro CSV sitting next to the method files as SimaPro" $
            withSystemTempDirectory "volca-method-format-csv" $ \tmp -> do
                BL.writeFile (tmp </> "climate.xml") miniLciaMethodXml
                BL.writeFile (tmp </> "factors.csv") (BLC.pack "flow,cf\nCO2,1.0\n")
                detectMethodFormat tmp `shouldReturn` ILCDProcess

        it "stays UnknownFormat, with no label to advertise, on an unrecognized directory" $
            withSystemTempDirectory "volca-method-format-empty" $ \tmp -> do
                BL.writeFile (tmp </> "readme.txt") (BLC.pack "nothing to see")
                detectMethodFormat tmp `shouldReturn` UnknownFormat
                detectedFormatLabel UnknownFormat `shouldBe` Nothing

        it "reports UnknownFormat instead of throwing on a missing directory" $
            withSystemTempDirectory "volca-method-format-gone" $ \tmp ->
                detectMethodFormat (tmp </> "does-not-exist") `shouldReturn` UnknownFormat

        it "says nothing of a file, which a copied collection may name" $
            withSystemTempDirectory "volca-method-format-file" $ \tmp -> do
                let file = tmp </> "factors.csv"
                BL.writeFile file (BLC.pack "flow,cf\n")
                (since, _) <- getLogLines 0
                detectMethodFormat file `shouldReturn` UnknownFormat
                (_, after) <- getLogLines since
                filter (file `isInfixOf`) (map llText after) `shouldBe` []

        it "names in the log each method file it cannot read" $
            withSystemTempDirectory "volca-method-format-locked" $ \tmp ->
                forM_ ["climate.xml", "category.json", "factors.csv"] $ \name -> do
                    let dir = tmp </> takeWhile (/= '.') name
                    createDirectoryIfMissing True dir
                    (since, _) <- getLogLines 0
                    withFile (dir </> name) WriteMode $ \_ -> detectMethodFormat dir `shouldReturn` UnknownFormat
                    (_, after) <- getLogLines since
                    map llText after `shouldSatisfy` any ((dir </> name) `isInfixOf`)

    describe "loadMethodCollectionFromConfig on the uploaded JSON" $
        it "produces one Method with one CF carrying the fixture's value" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                let payload =
                        UploadData
                            { udName = "Test JSON-LD method"
                            , udDescription = Nothing
                            , udContent = UploadedBytes miniImpactCategoryJson
                            }
                Right res <- handleUpload tmp payload (\_ -> pure ())
                let mc =
                        MethodConfig
                            { mcName = "Test JSON-LD method"
                            , mcOrigin = MethodFromFile (urPath res)
                            , mcActive = False
                            , mcDefault = False
                            , mcHome = Just tmp
                            , mcAdded = Nothing
                            , mcSource = Nothing
                            , mcDescription = Nothing
                            , mcFormat = Just "openlca-jsonld"
                            , mcScoringSets = []
                            , mcGlobalMethods = []
                            , mcPatches = []
                            , mcPackageMethod = Nothing
                            }
                loaded <- fmap mrCollection <$> loadMethodCollectionFromConfig NoCache mc
                case loaded of
                    Left err -> expectationFailure ("load failed: " ++ show err)
                    Right collection -> do
                        let methods = mcMethods collection
                        length methods `shouldBe` 1
                        let factors = methodFactors (head methods)
                        length factors `shouldBe` 1
                        mcfValue (head factors) `shouldBe` 1.5
                        methodName (head methods) `shouldBe` "Test category"
                        fromMaybe "" (methodMethodology (head methods))
                            `shouldBe` "openLCA JSON-LD"

    describe "loadMethodCollectionFromConfig on a bare file path" $ do
        -- SimaPro exports a method as a single .csv; requiring users to wrap it
        -- in a zip or directory is pure friction, so the loader takes it as-is.
        it "loads a single SimaPro method .csv directly" $ do
            loaded <- fmap mrCollection <$> loadMethodCollectionFromConfig NoCache (bareConfig "test/data/simapro_method.csv")
            case loaded of
                Left err -> expectationFailure ("load failed: " ++ show err)
                Right collection -> mcMethods collection `shouldSatisfy` (not . null)

        it "finds no method directory among the hidden files a copy from macOS leaves" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                mapM_ (createDirectoryIfMissing True . (tmp </>)) ["methods", "copied/methods"]
                BL.writeFile (tmp </> "methods/table.csv") (BLC.unlines [";;Acidity", ";;kg eq", "substance;compartment;", "Ammonia;air;1.5"])
                BL.writeFile (tmp </> "copied/methods/._table.csv") "\0\5\22\7"
                findAllMethodDirectories tmp >>= (`shouldBe` [tmp </> "methods"])

        it "finds the openLCA package alone beside the mirror of it a copy from macOS leaves" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                mapM_ (createDirectoryIfMissing True . (tmp </>)) [top </> "pkg" </> d | top <- ["", "__MACOSX"], d <- ["lcia_methods", "lcia_categories"]]
                BL.writeFile (tmp </> "pkg/lcia_methods/ef.json") "{}"
                BL.writeFile (tmp </> "__MACOSX/pkg/lcia_methods/._ef.json") "\0\5\22\7"
                findAllMethodDirectories tmp >>= (`shouldBe` [tmp </> "pkg"])

        it "finds the ILCD database rather than the mirror of it a copy from macOS leaves" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                mapM_ (createDirectoryIfMissing True . (tmp </>)) ["pkg/processes", "__MACOSX/pkg/processes"]
                findDataDirectory tmp >>= (`shouldBe` tmp </> "pkg")
                findAllDataDirectories tmp >>= (`shouldBe` [tmp </> "pkg"])

        it "passes over the hidden file a copy from macOS leaves beside a method file" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                BL.writeFile (tmp </> "table.csv") (BLC.unlines [";;Acidity", ";;kg eq", "substance;compartment;", "Ammonia;air;1.5"])
                BL.writeFile (tmp </> "._table.csv") "\0\5\22\7"
                read' <- loadMethodCollectionFromConfig NoCache (bareConfig tmp)
                fmap mrWarnings read' `shouldBe` Right []

        it "converts a method table saved in Windows-1252 and says so, and nothing of one in UTF-8" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                let path = tmp </> "table.csv"
                    converted = ["  table.csv holds Windows-1252 characters, which are converted: check the accented letters and the dashes of its names"]
                    readingOf name = do
                        BL.writeFile path (BLC.unlines [";;Acidity", ";;kg eq", "substance;compartment;", name <> ";air;1.5"])
                        fmap (\r -> (concatMap (map mcfFlowName . methodFactors) (mcMethods (mrCollection r)), mrWarnings r))
                            <$> loadMethodCollectionFromConfig NoCache (bareConfig path)
                readingOf "Ac\xE9tone \x96 pur" >>= (`shouldBe` Right (["Ac\233tone \8211 pur"], converted))
                -- An earlier conversion left the dash as a control character, in valid UTF-8.
                readingOf "Ac\xC3\xA9tone \xC2\x96 pur" >>= (`shouldBe` Right (["Ac\233tone \8211 pur"], converted))
                readingOf "Ac\xC3\xA9tone" >>= (`shouldBe` Right (["Ac\233tone"], []))

        it "reports an existing file of unsupported type as such, not as missing" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                let path = tmp </> "not-a-method.txt"
                BL.writeFile path (BLC.pack "hello")
                loaded <- fmap mrCollection <$> loadMethodCollectionFromConfig NoCache (bareConfig path)
                case loaded of
                    Left err -> err `shouldSatisfy` T.isInfixOf "Unsupported method file type"
                    Right _ -> expectationFailure "expected a Left for a .txt file"

        it "still reports a missing path as not found" $ do
            loaded <- fmap mrCollection <$> loadMethodCollectionFromConfig NoCache (bareConfig "test/data/no-such-method.csv")
            case loaded of
                Left err -> err `shouldSatisfy` T.isInfixOf "Method path not found"
                Right _ -> expectationFailure "expected a Left for a missing path"

        -- A .zip is a supported wrapper, so a failed extraction must not be
        -- reported as an unsupported file type (that message even lists 'archive').
        it "reports an unextractable archive as an extraction failure, not an unsupported type" $
            withSystemTempDirectory "volca-method-load" $ \tmp -> do
                let path = tmp </> "broken.zip"
                -- Binary garbage: recognised as no known archive format, so
                -- extraction fails and resolveDataPath refuses.
                BL.writeFile path (BL.pack [0, 1, 2, 3, 4, 5, 6, 7])
                loaded <- fmap mrCollection <$> loadMethodCollectionFromConfig NoCache (bareConfig path)
                case loaded of
                    Left err -> err `shouldSatisfy` T.isInfixOf "Archive could not be extracted"
                    Right _ -> expectationFailure "expected a Left for an unextractable .zip"
  where
    bareConfig path =
        MethodConfig
            { mcName = "bare"
            , mcOrigin = MethodFromFile path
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
