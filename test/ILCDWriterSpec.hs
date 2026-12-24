{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Round-trip contract for "ILCD.Writer", the inverse of "ILCD.Parser".

The original database @D@ is obtained by parsing the @SAMPLE.ilcd@ fixture with
'parseILCDDirectory'. That guarantees @D@ already lives in the parser's
canonical internal form (resolved units, classified flows, linked exchanges),
so the write→parse cycle has a fair fixed point to land on.

Three properties are pinned, exactly as for the SimaPro/Brightway writers:

  (a) idempotence modulo volatile metadata: @write(D)@ then
      @write(parse(write(D)))@ produce byte-identical output. The only volatile
      field (generator string) is /omitted/ by
      'defaultWriteOptions', so this holds without any normalization;

  (b) semantic round-trip: @parse(write(D))@ is structurally equal to @D@,
      order-insensitively, over activities, exchanges and the flow catalog;

  (c) score-equivalence: @parse(write(D))@ yields the same biosphere inventory
      (the LCIA-precursor vector; an LCIA score is linear in it) as @D@ within
      tolerance, via the engine's 'computeInventoryMatrix'.
-}
module ILCDWriterSpec (spec, schemaErrors, primaryDeclarations, supportingDeclarations) where

import Codec.Archive.Zip (ZipOption (OptDestination), extractFilesFromArchive, toArchive)
import Control.Exception (IOException, try)
import Control.Monad (forM_)
import qualified Data.Aeson as A
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft, isRight)
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Database (buildDatabaseWithMatrices)
import Database.ExportNote (ExportNote (..), NoteLevel (..))
import Database.Loader (defaultLoadOptions, loadDatabaseWithLocationAliases)
import EcoSpold.Common (decodeXmlEntities, escapeXml, escapeXmlAttr)
import ILCD.DataQualityRating (StatedRating (..), readRatings)
import ILCD.Declarations (Declarations)
import ILCD.Parser (parseILCDDirectory)
import ILCD.Writer (
    Aggregate (..),
    AtValues (..),
    ImpactResult (..),
    WriteOptions (..),
    checkILCDExportable,
    defaultWriteOptions,
    exportable,
    formatDouble,
    ilcdFiles,
    ilcdProcessUUID,
    modelUUID,
    packaged,
    sharedActivityUUIDs,
    splitWarnings,
    writeILCDArchive,
    writeILCDArchiveWithNotes,
    writeILCDDatabase,
 )
import Matrix (computeInventoryMatrix)
import SubstanceRegistry (Cas (..), statedCas)
import System.Directory (createDirectoryIfMissing, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import qualified System.Process as P
import Test.Hspec
import TestHelpers (documentedBy, everySection, lostFrom, spreadEveryLineWith, statedSpreads)
import Types
import UnitConversion (defaultUnitConfig)

fixtureDir :: FilePath
fixtureDir = "test-data/SAMPLE.ilcd"

-- | Parse the fixture into a 'SimpleDatabase' (fails the test on Left).
loadFixture :: IO SimpleDatabase
loadFixture = do
    r <- parseILCDDirectory defaultUnitConfig ReadDeclared fixtureDir
    case r of
        Left err -> error ("fixture parse failed: " <> T.unpack err)
        Right db -> pure db

{- | Write a 'SimpleDatabase' to a fresh temp ILCD tree and parse it back.
A fresh directory per call avoids the parser's on-disk flow cache leaking
between round-trips.
-}
roundTrip :: SimpleDatabase -> IO SimpleDatabase
roundTrip = roundTripWith defaultWriteOptions

-- | 'roundTrip', written with the options given.
roundTripWith :: WriteOptions -> SimpleDatabase -> IO SimpleDatabase
roundTripWith opts = roundTripAs opts ReadDeclared

-- | 'roundTrip', read back as the reading given says.
roundTripReading :: FileReading -> SimpleDatabase -> IO SimpleDatabase
roundTripReading = roundTripAs defaultWriteOptions

roundTripAs :: WriteOptions -> FileReading -> SimpleDatabase -> IO SimpleDatabase
roundTripAs opts reading db = withSystemTempDirectory "ilcd-writer-spec" $ \dir -> do
    writeILCDDatabase opts dir db
        >>= either (\e -> error ("ILCD write failed: " <> T.unpack e)) pure
    r <- parseILCDDirectory defaultUnitConfig reading dir
    case r of
        Left err -> error ("round-trip parse failed: " <> T.unpack err)
        Right db' -> pure db'

{- | What @xmllint@ says against the ILCD schemas of each written file, nothing
when every one is valid. Missing @xmllint@ is a failure, not a skip: the check
is the only thing that keeps the writer inside the format.
-}
schemaErrors :: [(FilePath, BS.ByteString)] -> IO String
schemaErrors files = withSystemTempDirectory "ilcd-schema-spec" $ \dir -> do
    mapM_ (\(rel, bytes) -> createDirectoryIfMissing True (takeDirectory (dir </> rel)) >> BS.writeFile (dir </> rel) bytes) files
    schemas <- makeAbsolute "test-data/ilcd-schemas"
    env <- getEnvironment
    concat <$> mapM (validate env schemas dir) (M.toList byKind)
  where
    byKind :: M.Map FilePath [FilePath]
    byKind = M.fromListWith (++) [(takeDirectory rel, [rel]) | (rel, _) <- files]
    validate :: [(String, String)] -> FilePath -> FilePath -> (FilePath, [FilePath]) -> IO String
    validate env schemas dir (kind, rels) = do
        let xsd = schemas </> fromMaybe ("unknown kind " <> kind) (lookup kind schemaOf)
            run = (proc "xmllint" (["--nonet", "--noout", "--schema", xsd] ++ map (dir </>) rels)){P.env = Just (("XML_CATALOG_FILES", schemas </> "catalog.xml") : env)}
        r <- try (readCreateProcessWithExitCode run "") :: IO (Either IOException (ExitCode, String, String))
        pure $ case r of
            Left e -> "xmllint could not run (install libxml2's xmllint): " <> show e
            Right (ExitSuccess, _, _) -> ""
            Right (ExitFailure _, _, err) -> err
    schemaOf :: [(FilePath, FilePath)]
    schemaOf =
        [ ("processes", "ILCD_ProcessDataSet.xsd")
        , ("flows", "ILCD_FlowDataSet.xsd")
        , ("flowproperties", "ILCD_FlowPropertyDataSet.xsd")
        , ("unitgroups", "ILCD_UnitGroupDataSet.xsd")
        , ("lifecyclemodels", "ILCD_LifeCycleModelDataSet.xsd")
        , ("sources", "ILCD_SourceDataSet.xsd")
        , ("contacts", "ILCD_ContactDataSet.xsd")
        ]

-- | The declarations of a supporting dataset of the Environmental Footprint 3.1, as a request gives them.
supportingDeclarations :: BL.ByteString
supportingDeclarations = "{\"owner\":{\"name\":\"Data owner\",\"email\":\"owner@example.org\"},\"profile\":{\"supporting\":{\"ef\":\"3.1\"}}}"

{- | The declarations of a primary dataset of the Environmental Footprint 3.1,
reviewed by an external reviewer and by its owner, as a request gives them.
-}
primaryDeclarations :: BL.ByteString
primaryDeclarations =
    BL.concat
        [ "{\"owner\":{\"name\":\"Data owner\"},\"profile\":{\"primary\":{\"ef\":\"3.1\",\"rules\":\"pef-method\",\"review\":{"
        , "\"independence\":\"independent-external\",\"reviewers\":[{\"name\":\"First reviewer\",\"email\":\"reviewer@example.org\"},{\"name\":\"Data owner\"}],"
        , "\"report\":{\"title\":\"Review of the data\",\"link\":\"https://example.org/review.pdf#page=3\"},"
        , "\"quality\":{\"technological\":{\"level\":\"very-good\",\"score\":1},\"time\":{\"level\":\"good\",\"score\":2},\"geographical\":{\"level\":\"fair\",\"score\":3},\"precision\":{\"level\":\"good\",\"score\":2},\"overall\":{\"level\":\"good\",\"score\":2.25}}}}}}"
        ]

-- | 'primaryDeclarations' under the Environmental Footprint 4.0, whose review states no quality.
primaryDeclarations4 :: BL.ByteString
primaryDeclarations4 =
    BL.concat
        [ "{\"owner\":{\"name\":\"Data owner\"},\"profile\":{\"primary\":{\"ef\":\"4.0\",\"rules\":\"pef-method\",\"review\":{"
        , "\"independence\":\"independent-external\",\"reviewers\":[{\"name\":\"First reviewer\"}],"
        , "\"report\":{\"title\":\"Review of the data\"}}}}}"
        ]

-- | The rating of the example the rules give: inventory values 2.0 and 2.0, data connections 2.0, included datasets 3.0 and 4.0.
reportExample :: QualityRating
reportExample =
    QualityRating
        { qrInventoryPrecision = gradeFromHalves 4
        , qrInventoryRepresentativeness = gradeFromHalves 4
        , qrIncludedPrecision = Graded <$> gradeFromHalves 6
        , qrIncludedRepresentativeness = Graded <$> gradeFromHalves 8
        , qrConnectionsRepresentativeness = Graded <$> gradeFromHalves 4
        }

-- | Every process of the database rated so.
rating :: QualityRating -> SimpleDatabase -> SimpleDatabase
rating q db = db{sdbActivities = M.map (\a -> a{activityQuality = q}) (sdbActivities db)}

-- | The declarations a request gives, read as the export reads them.
declared :: BL.ByteString -> IO Declarations
declared = either fail pure . A.eitherDecode

-- | The identifiers of the compliance systems one process declares, in the order written.
declaredSystems :: Text -> [Text]
declaredSystems xml = [T.takeWhile (/= '"') piece | piece <- drop 1 (T.splitOn "<common:referenceToComplianceSystem type=\"source data set\" refObjectId=\"" xml)]

-- | The paths written under a folder.
pathsIn :: FilePath -> [(FilePath, BS.ByteString)] -> [FilePath]
pathsIn folder files = [path | (path, _) <- files, (folder <> "/") `isPrefixOf` path]

-- | The edition 'everyField' gives each process: reference year 2015, valid until 2020, version 02.01.003.
anEdition :: Edition
anEdition = Edition (mkYear 2015) (mkYear 2020) (mkDatasetVersion 2 1 3)

-- | The description 'everyField' gives each process, in two paragraphs, the second of two lines.
describedBy :: [Text]
describedBy = ["Hard coal from open-pit mines.", "Data from 2015.\nAveraged over the mines."]

{- | An EcoSpold 1 dataset stating its period in years, its technology, what
it includes and its version, as the schema shapes them.
-}
documentedEcoSpold1 :: BS.ByteString
documentedEcoSpold1 =
    TE.encodeUtf8 $
        T.unlines
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<ecoSpold xmlns=\"http://www.EcoInvent.org/EcoSpold01\">"
            , "  <dataset number=\"1\">"
            , "    <metaInformation>"
            , "      <processInformation>"
            , "        <referenceFunction name=\"sawn timber\" category=\"wood\" subCategory=\"sawing\" unit=\"m3\" includedProcesses=\"Debarking and sawing.\"/>"
            , "        <geography location=\"CH\"/>"
            , "        <technology text=\"Band saws.\"/>"
            , "        <timePeriod dataValidForEntirePeriod=\"true\" text=\"Survey of 2010.\">"
            , "          <startYear>2010</startYear>"
            , "          <endYear>2015</endYear>"
            , "        </timePeriod>"
            , "        <dataSetInformation type=\"1\" impactAssessmentResult=\"false\" timestamp=\"2011-03-01T00:00:00\" version=\"2.0\" internalVersion=\"2.0\" energyValues=\"0\"/>"
            , "      </processInformation>"
            , "    </metaInformation>"
            , "    <flowData>"
            , "      <exchange number=\"1\" name=\"sawn timber\" category=\"wood\" subCategory=\"sawing\" location=\"CH\" unit=\"m3\" meanValue=\"1.0\">"
            , "        <outputGroup>0</outputGroup>"
            , "      </exchange>"
            , "    </flowData>"
            , "  </dataset>"
            , "</ecoSpold>"
            ]

-- | The database an EcoSpold 1 file loads as, read from a fresh directory.
loadEcoSpold1 :: BS.ByteString -> IO SimpleDatabase
loadEcoSpold1 bytes = withSystemTempDirectory "ilcd-from-ecospold1" $ \dir -> do
    BS.writeFile (dir </> "dataset.xml") bytes
    loadDatabaseWithLocationAliases (defaultLoadOptions defaultUnitConfig) dir >>= either (fail . T.unpack) pure

-- | The text of each process file of a package.
processTexts :: [(FilePath, BS.ByteString)] -> [Text]
processTexts files = [TE.decodeUtf8 bytes | (path, bytes) <- files, "processes/" `isPrefixOf` path]

{- | The fixture with every field the writer has a place for filled in: a
type of dataset, a revision date, an edition, a description, the texts of the
technology and of the period, and a location and a comment on each line.
-}
everyField :: SimpleDatabase -> SimpleDatabase
everyField db = db{sdbActivities = M.map filled (sdbActivities db)}
  where
    filled :: Activity -> Activity
    filled a =
        a
            { activityNativeType = Just (ILCDProcessType "Unit process, black box")
            , activityDates = noDates{datesLastRevised = Just (fromGregorian 2024 9 6)}
            , activityEdition = anEdition
            , activityDescription = describedBy
            , activityDocumentation = [DocSection technologyLabel "Open-pit mining.", DocSection timePeriodLabel "Annual average."]
            , activityLines = packExchanges (map located (exchanges a))
            }
    located :: Exchange -> Exchange
    located ex = case ex of
        TechnosphereExchange{} -> ex{techLocation = LocationCode "FR", techComment = Just "a line's comment"}
        BiosphereExchange{} -> ex{bioLocation = LocationCode "FR", bioComment = Just "a line's comment"}
        WasteExchange{} -> ex{waLocation = LocationCode "FR", waComment = Just "a line's comment"}

{- | The database with parameters in each process, of each spread ILCD
states, and its first line other than the reference computed from them.
-}
withParameters :: SimpleDatabase -> SimpleDatabase
withParameters db = db{sdbActivities = M.map parameterised (sdbActivities db)}
  where
    parameterised :: Activity -> Activity
    parameterised a = case span exchangeIsReference (exchanges a) of
        (before, line : after) ->
            let amount = exchangeAmount line
             in a
                    { activityParameters =
                        M.fromList
                            [ ("k", Parameter (InputParameter amount (Just (Lognormal amount 1.2))) Nothing "a comment")
                            , ("u", Parameter (InputParameter 1 (Just (Uniform 0.5 1.5))) Nothing "")
                            , ("c", Parameter (CalculatedParameter "if(k > 0; k; 0) * u" (Just amount)) Nothing "")
                            ]
                    , activityLines = packExchanges (before ++ withFormula (Just (ExchangeFormula Nothing "c")) line : after)
                    }
        (_, []) -> a

-- | The options writing the fixture's first process a second time, aggregated.
withAggregate :: SimpleDatabase -> WriteOptions
withAggregate db = defaultWriteOptions{woAggregates = M.fromList [(key, anAggregate db) | key <- take 1 (M.keys (sdbActivities db))]}

-- | An aggregate emitting 2.5 of the fixture's first elementary flow, and scoring 1.5 under a method.
anAggregate :: SimpleDatabase -> Aggregate
anAggregate db = Aggregate (M.fromList (concat [[(BioRow flow Nothing, 2.5), (BioRow flow (Just "FR"), 0.5)] | flow <- take 1 (M.keys (sdbBioFlows db))])) [ImpactResult UUID.nil "Climate change" 1.5] Nothing

{- | The options writing a life cycle model of the fixture's first process
with parameters, alone in its chain, at the scenario given; and that
process's key.
-}
modelled :: SimpleDatabase -> SimpleDatabase -> (WriteOptions, (UUID, UUID))
modelled db scenario = case M.keys (M.filter (not . M.null . activityParameters) (sdbActivities db)) of
    key : _ -> (defaultWriteOptions{woAggregates = M.singleton key (anAggregate db){agModel = Just (M.singleton key 1)}, woScenario = Just (AtValues scenario)}, key)
    [] -> error "the fixture holds no process with parameters"

{- | The fixture with each process's last line given its own amount as its
formula, as an EcoSpold 2 line naming a variable no formula reads is read.
-}
numbered :: SimpleDatabase -> SimpleDatabase
numbered db = db{sdbActivities = M.map lastNumbered (sdbActivities db)}
  where
    lastNumbered :: Activity -> Activity
    lastNumbered a = case reverse (exchanges a) of
        line : before | not (exchangeIsReference line), isNothing (exchangeFormula line) -> a{activityLines = packExchanges (reverse (withFormula (Just (ExchangeFormula Nothing (T.pack (show (exchangeAmount line))))) line : before))}
        _ -> a

{- | The parameterised fixture with @u@ at the value given, and the line
computed from it multiplied by the factor given: by the same number when the
line follows @u@, by another when something the written process does not
state moved it.
-}
scenarioAt :: Double -> Double -> SimpleDatabase -> SimpleDatabase
scenarioAt u factor db = db{sdbActivities = M.map moved (sdbActivities db)}
  where
    moved :: Activity -> Activity
    moved a =
        a
            { activityParameters = M.adjust (\p -> p{parameterDefinition = InputParameter u Nothing}) "u" (activityParameters a)
            , activityLines = packExchanges [if exchangeFormula ex == Just (ExchangeFormula Nothing "c") then withAmount (exchangeAmount ex * factor) ex else ex | ex <- exchanges a]
            }

-- | Unwrap the guard-returning archive writer for a fixture known to be exportable.
archiveOrFail :: WriteOptions -> SimpleDatabase -> BL.ByteString
archiveOrFail opts db =
    either (\e -> error ("writeILCDArchive: " <> T.unpack e)) id (writeILCDArchive opts db)

{- | Round-trip through the production zip export path: serialize with
'writeILCDArchive', extract the archive to a fresh temp tree and parse it back.
This is the byte stream 'Database.Export' ships to clients.
-}
archiveRoundTrip :: SimpleDatabase -> IO SimpleDatabase
archiveRoundTrip db = withSystemTempDirectory "ilcd-archive-spec" $ \dir -> do
    extractFilesFromArchive [OptDestination dir] (toArchive (archiveOrFail defaultWriteOptions db))
    r <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
    case r of
        Left err -> error ("archive round-trip parse failed: " <> T.unpack err)
        Right db' -> pure db'

-- ---------------------------------------------------------------------------
-- Structural comparison (order-insensitive)
-- ---------------------------------------------------------------------------

data ActivityShape = ActivityShape
    { asName :: Text
    , asLocation :: Text
    , asClass :: [(Text, Text)]
    , asNative :: Maybe Text
    , asExchanges :: [ExchangeShape]
    }
    deriving (Eq, Ord, Show)

data ExchangeShape = ExchangeShape
    { esKind :: Text
    , esFlow :: Text
    , esUnit :: Text
    , esAmount :: Double
    , esInput :: Bool
    , esRef :: Bool
    , esLocation :: Text
    , esComment :: Maybe Text
    }
    deriving (Eq, Ord, Show)

exchangeShape :: SimpleDatabase -> Exchange -> ExchangeShape
exchangeShape db ex =
    let unitNm uid = maybe "" unitName (M.lookup uid (sdbUnits db))
        roundAmt v = fromIntegral (round (v * 1e9) :: Integer) / 1e9 :: Double
     in case ex of
            TechnosphereExchange{techFlowId = fid, techAmount = amt, techUnitId = uid, techComment = c} ->
                ExchangeShape
                    "tech"
                    (maybe "?" tfName (M.lookup fid (sdbTechFlows db)))
                    (unitNm uid)
                    (roundAmt amt)
                    (exchangeIsInput ex)
                    (exchangeIsReference ex)
                    (exchangeLocation ex)
                    c
            BiosphereExchange{bioFlowId = fid, bioAmount = amt, bioUnitId = uid, bioComment = c} ->
                ExchangeShape
                    "bio"
                    (maybe "?" bfName (M.lookup fid (sdbBioFlows db)))
                    (unitNm uid)
                    (roundAmt amt)
                    (exchangeIsInput ex)
                    (exchangeIsReference ex)
                    (exchangeLocation ex)
                    c
            WasteExchange{waFlowId = fid, waAmount = amt, waUnitId = uid, waComment = c} ->
                ExchangeShape
                    "waste"
                    (maybe "?" wfName (M.lookup fid (sdbWasteFlows db)))
                    (unitNm uid)
                    (roundAmt amt)
                    (exchangeIsInput ex)
                    (exchangeIsReference ex)
                    (exchangeLocation ex)
                    c

activityShape :: SimpleDatabase -> Activity -> ActivityShape
activityShape db a =
    ActivityShape
        { asName = activityName a
        , asLocation = activityLocation a
        , asClass = M.toAscList (activityClassification a)
        , asNative = nativeLabel (activityNativeType a)
        , asExchanges = sort (map (exchangeShape db) (exchanges a))
        }

nativeLabel :: Maybe NativeActivityType -> Maybe Text
nativeLabel nt = case nt of
    Just (ILCDProcessType l) -> Just l
    Just (SimaProProcessType l) -> Just l
    Just (EcoSpoldActivityType{}) -> Nothing
    Nothing -> Nothing

activityShapes :: SimpleDatabase -> S.Set ActivityShape
activityShapes db = S.fromList (map (activityShape db) (M.elems (sdbActivities db)))

-- | Order-insensitive view of the flow catalog: (kind, name, unit, cas).
data FlowShape = FlowShape Text Text Text (Maybe Text)
    deriving (Eq, Ord, Show)

flowShapes :: SimpleDatabase -> S.Set FlowShape
flowShapes db =
    S.fromList $
        [FlowShape "tech" (tfName f) (unitNm (tfUnitId f)) (statedCas (tfCAS f)) | f <- M.elems (sdbTechFlows db)]
            ++ [FlowShape "bio" (bfName f) (unitNm (bfUnitId f)) (statedCas (bfCAS f)) | f <- M.elems (sdbBioFlows db)]
            ++ [FlowShape "waste" (wfName f) (unitNm (wfUnitId f)) (statedCas (wfCAS f)) | f <- M.elems (sdbWasteFlows db)]
  where
    unitNm uid = maybe "" unitName (M.lookup uid (sdbUnits db))

-- ---------------------------------------------------------------------------
-- Inventory (score-equivalence) helper
-- ---------------------------------------------------------------------------

{- | Build a Database from a 'SimpleDatabase' and compute the inventory of the
named activity, keyed by biosphere flow name.
-}
inventoryByName :: SimpleDatabase -> Text -> IO (M.Map Text Double)
inventoryByName db target = do
    built <-
        buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) db
    case built of
        Left err -> expectationFailure (T.unpack err) >> pure M.empty
        Right d -> do
            let pids =
                    [ pid
                    | (pid, (actU, _)) <- zip [0 ..] (V.toList (dbProcessIdTable d))
                    , Just act <- [activityAtUUID d actU]
                    , activityName act == target
                    ]
            case pids of
                (pid : _) -> do
                    inv <- either (fail . show) pure =<< computeInventoryMatrix d pid
                    pure (M.mapKeys (flowName d) inv)
                [] -> expectationFailure ("no activity named " <> T.unpack target) >> pure M.empty
  where
    flowName d uid = maybe (T.pack (show uid)) bfName (M.lookup uid (dbBioFlows d))
    activityAtUUID d actU =
        case [i | (i, (a, _)) <- zip [0 ..] (V.toList (dbProcessIdTable d)), a == actU] of
            (i : _) -> Just (dbActivities d V.! i)
            [] -> Nothing

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = describe "ILCD.Writer round-trip" $ do
    describe "a line's distribution" $ do
        it "is written in ILCD's fields, which the schema accepts, and reads back around its amount" $ do
            db <- loadFixture
            let kinds = map (either (error . T.unpack) id) [lognormalSpread 1.5, uniformSpread 0.8 1.2, triangularSpread 0.8 1 1.2]
                spread = spreadEveryLineWith kinds db
            schemaErrors (ilcdFiles defaultWriteOptions spread) >>= (`shouldBe` "")
            back <- roundTrip spread
            statedSpreads spread `shouldSatisfy` (not . null)
            statedSpreads back `shouldBe` statedSpreads spread
        it "is written with a lognormal's squared deviation rounded to the field's three decimals" $ do
            db <- loadFixture
            let spread = spreadEveryLineWith [either (error . T.unpack) id (lognormalSpread 1.03)] db
                deviations sdb = [g | act <- M.elems (sdbActivities sdb), ex <- exchanges act, Just s <- [exchangeSpread ex], Lognormal _ g <- [uncertaintyAt 1 s]]
            back <- roundTrip spread
            deviations back `shouldSatisfy` (\gs -> not (null gs) && all (\g -> abs (g - sqrt 1.061) < 1e-12) gs)
        it "is left out where ILCD's fields cannot state it, a normal, and the export notes say so" $ do
            db <- loadFixture
            let spread = spreadEveryLineWith [either (error . T.unpack) id (normalSpread 0.1)] db
            back <- roundTrip spread
            statedSpreads back `shouldBe` []
            case writeILCDArchiveWithNotes defaultWriteOptions spread of
                Left err -> expectationFailure (T.unpack err)
                Right (_, notes) -> filter (T.isInfixOf "without their distribution" . enSentence) notes `shouldSatisfy` (not . null)
    it "(pure) formatDouble emits fixed-point (never scientific) doubles" $ do
        formatDouble 1.0 `shouldBe` "1.0"
        formatDouble 2.5 `shouldBe` "2.5"
        formatDouble (-3.0) `shouldBe` "-3.0"
        formatDouble (-0.0) `shouldBe` "0.0"
        -- The fix: small magnitudes stay fixed-point so they re-read losslessly.
        T.isInfixOf "e" (formatDouble 3.3e-20) `shouldBe` False

    it "(pure) escapeXml escapes the predefined entities" $ do
        escapeXml "a & b < c > d" `shouldBe` "a &amp; b &lt; c &gt; d"
        escapeXml "plain" `shouldBe` "plain"

    it "(pure) escapeXmlAttr encodes newlines so they survive in an attribute" $
        -- A raw \n/\r in an attribute value is normalised to a space by XML
        -- parsers; encode it as a numeric character reference instead.
        escapeXmlAttr "line1\nline2\rx" `shouldBe` "line1&#10;line2&#13;x"

    it "(pure) decodeXmlEntities reads back what escapeXmlAttr writes" $ do
        let written = "it's \"A & B\" <c>, &lt; as is\r\n"
        decodeXmlEntities (escapeXmlAttr written) `shouldBe` written

    -- The format keeps the day a dataset was last saved; the other two have no
    -- place in it and are not passed off as that one.
    it "round-trips the last revision date" $ do
        db <- loadFixture
        let revised = noDates{datesLastRevised = Just (fromGregorian 2024 9 6)}
            dated = db{sdbActivities = M.map (\a -> a{activityDates = revised{datesCreated = Just (fromGregorian 2011 6 30)}}) (sdbActivities db)}
        db' <- roundTrip dated
        map activityDates (M.elems (sdbActivities db')) `shouldSatisfy` (\ds -> not (null ds) && all (== revised) ds)

    describe "a line's comment over 500 characters" $ do
        it "is written whole up to 500 characters, with no extension" $ do
            let files = ilcdFiles defaultWriteOptions (commentedDb (longText 500))
            processTexts files `shouldSatisfy` all (\xml -> (">" <> longText 500 <> "</generalComment>") `T.isInfixOf` xml && not ("common:other" `T.isInfixOf` xml))
            schemaErrors files >>= (`shouldBe` "")

        it "is cut to 500 characters past that, which the schema accepts, and read back whole" $
            mapM_
                ( \c -> do
                    let files = ilcdFiles defaultWriteOptions (commentedDb c)
                    schemaErrors files >>= (`shouldBe` "")
                    db' <- roundTrip (commentedDb c)
                    commentsOf db' `shouldBe` [c]
                    ilcdFiles defaultWriteOptions db' `shouldBe` files
                )
                -- each ends on a letter: the reader strips a comment's edges, short or long
                [longText 501, longText 1201, T.strip (T.replicate 120 "a & <b> \x1D11E ")]

        it "is cut once its edges are stripped, as the reader strips them" $ do
            commentsOf <$> roundTrip (commentedDb ("\n" <> longText 601)) `shouldReturn` [longText 601]
            let files = ilcdFiles defaultWriteOptions (commentedDb (longText 499 <> "\n\n"))
            processTexts files `shouldSatisfy` (not . any (T.isInfixOf "common:other"))
            commentsOf <$> roundTrip (commentedDb (longText 499 <> "\n\n")) `shouldReturn` [longText 499]

        it "leaves aside another tool's extension when the comment is untouched" $ do
            let files = ilcdFiles defaultWriteOptions (commentedDb (longText 1201))
                withNote = [(path, if "processes/" `isPrefixOf` path then TE.encodeUtf8 (T.replace "<common:other>" "<common:other><x:fullText xmlns:x=\"urn:x\">kept aside</x:fullText>" (TE.decodeUtf8 bytes)) else bytes) | (path, bytes) <- files]
            commentsOf <$> parsedFrom withNote `shouldReturn` [longText 1201]

        it "is counted in a note naming its process" $ do
            (_, notes) <- either (fail . T.unpack) pure (exportable defaultWriteOptions (commentedDb (longText 501)))
            [enCount n | n <- notes, "comment of more than 500 characters" `T.isInfixOf` enSentence n] `shouldBe` [1]

        it "is read as shown when another tool edited it, and an extension of another tool is left aside" $ do
            let files = ilcdFiles defaultWriteOptions (commentedDb (longText 1200))
                edited = [(path, if "processes/" `isPrefixOf` path then TE.encodeUtf8 (retouched (TE.decodeUtf8 bytes)) else bytes) | (path, bytes) <- files]
                retouched = T.replace "<common:other>" "<common:other><x:note xmlns:x=\"urn:x\">kept aside</x:note>" . T.replace ("\"en\">" <> T.take 499 (longText 1200)) "\"en\">Edited"
            db' <- parsedFrom edited
            commentsOf db' `shouldBe` ["Edited\x2026"]

    describe "the format" $ do
        it "declare it on every process, with its source in the package, which the schema accepts" $ do
            db <- loadFixture
            let files = ilcdFiles defaultWriteOptions db
            processTexts files `shouldSatisfy` all ("<common:referenceToDataSetFormat type=\"source data set\" refObjectId=\"a97a0155-0234-4b87-b4ce-a45da52f2a40\">" `T.isInfixOf`)
            [path | (path, _) <- files, "sources/" `isPrefixOf` path] `shouldBe` ["sources/a97a0155-0234-4b87-b4ce-a45da52f2a40.xml"]
            schemaErrors files >>= (`shouldBe` "")

        it "declare it on a process stating no date, inside its own data entry" $ do
            db <- loadFixture
            let undated = db{sdbActivities = M.map (\a -> a{activityDates = noDates}) (sdbActivities db)}
                files = ilcdFiles defaultWriteOptions undated
            processTexts files `shouldSatisfy` all (\xml -> "<dataEntryBy>" `T.isInfixOf` xml && not ("timeStamp" `T.isInfixOf` xml))
            schemaErrors files >>= (`shouldBe` "")

        it "read back the format's source as no source of the data" $ do
            db' <- loadFixture >>= roundTrip
            dbdocLiterature (sdbDocumentation db') `shouldBe` []

    describe "the declarations" $ do
        it "leave out a line's location the Environmental Footprint does not take, keep one it takes, and count the process" $ do
            d <- declared supportingDeclarations
            let located loc = oneActivityDb (M.singleton fEmitU fEmission) [BiosphereExchange fEmitU 2.0 fUnitU Emission loc Nothing Nothing Nothing Nothing, refProductEx]
                locations opts db = [T.isInfixOf "<location>" xml | xml <- processTexts (ilcdFiles opts db)]
                declaring = defaultWriteOptions{woDeclarations = Just d}
            map (locations declaring . located) ["RER", "CH"] `shouldBe` [[False], [True]]
            locations defaultWriteOptions (located "RER") `shouldBe` [True]
            (_, notes) <- either (fail . T.unpack) pure (packaged declaring (located "RER"))
            [enCount note | note <- notes, "does not take as the region of a flow" `T.isInfixOf` enSentence note] `shouldBe` [1]

        it "declare a supporting dataset's two systems and its owner, with their sources and contact, which the schemas accept" $ do
            d <- declared supportingDeclarations
            db <- everyField <$> loadFixture
            let files = ilcdFiles defaultWriteOptions{woDeclarations = Just d} db
            map declaredSystems (processTexts files) `shouldSatisfy` all (== ["2f8a3ebd-befc-4ea9-a6de-34bb6d426d2f", "0eb2b770-2cb1-43cf-9fbc-215df36fe9f0"])
            processTexts files `shouldSatisfy` all (\xml -> "<common:referenceToOwnershipOfDataSet type=\"contact data set\"" `T.isInfixOf` xml && not ("<validation>" `T.isInfixOf` xml) && not ("xmlns:ext" `T.isInfixOf` xml))
            pathsIn "sources" files `shouldBe` sort ["sources/2f8a3ebd-befc-4ea9-a6de-34bb6d426d2f.xml", "sources/0eb2b770-2cb1-43cf-9fbc-215df36fe9f0.xml", "sources/a97a0155-0234-4b87-b4ce-a45da52f2a40.xml"]
            [TE.decodeUtf8 bytes | (path, bytes) <- files, "contacts/" `isPrefixOf` path] `shouldSatisfy` \cs -> length cs == 1 && all ("<email>owner@example.org</email>" `T.isInfixOf`) cs
            schemaErrors files >>= (`shouldBe` "")

        it "declare a primary dataset's systems, owner and review with its five ratings, which the schemas accept" $ do
            d <- declared primaryDeclarations
            db <- everyField <$> loadFixture
            let files = ilcdFiles defaultWriteOptions{woDeclarations = Just d} db
                ratings =
                    [ "<common:dataQualityIndicator name=\"Technological representativeness\" value=\"Very good\" ext:numericValue=\"1.0\"/>"
                    , "<common:dataQualityIndicator name=\"Time representativeness\" value=\"Good\" ext:numericValue=\"2.0\"/>"
                    , "<common:dataQualityIndicator name=\"Geographical representativeness\" value=\"Fair\" ext:numericValue=\"3.0\"/>"
                    , "<common:dataQualityIndicator name=\"Precision\" value=\"Good\" ext:numericValue=\"2.0\"/>"
                    , "<common:dataQualityIndicator name=\"Overall quality\" value=\"Good\" ext:numericValue=\"2.25\"/>"
                    ]
            map declaredSystems (processTexts files)
                `shouldSatisfy` all (== ["0eb2b770-2cb1-43cf-9fbc-215df36fe9f0", "1ea48531-e397-4ca7-ac08-056e4fa11826", "1adb438d-4a8b-4919-885e-0a66da3c0f2a", "d92a1a12-2545-49e2-a585-55c259997756", "779fb9ea-de54-4707-b7fc-6154661552b5"])
            processTexts files
                `shouldSatisfy` all
                    ( \xml ->
                        all (`T.isInfixOf` xml) ("<review type=\"Independent external review\">" : "<common:referenceToOwnershipOfDataSet type=\"contact data set\"" : "xmlns:ext=\"http://eplca.jrc.ec.europa.eu/ILCD/Extensions/2017\"" : "<common:referenceToCompleteReviewReport type=\"source data set\"" : ratings)
                            && T.count "<common:referenceToNameOfReviewerAndInstitution type=\"contact data set\"" xml == 2
                    )
            -- The format, the five systems and the report; the owner, who reviews too, and the other reviewer.
            length (pathsIn "sources" files) `shouldBe` 7
            length (pathsIn "contacts" files) `shouldBe` 2
            [TE.decodeUtf8 bytes | (path, bytes) <- files, "sources/" `isPrefixOf` path, "Review of the data" `BS.isInfixOf` bytes]
                `shouldSatisfy` \rs -> length rs == 1 && all ("<referenceToDigitalFile uri=\"https://example.org/review.pdf#page=3\"/>" `T.isInfixOf`) rs
            schemaErrors files >>= (`shouldBe` "")

        it "write no declaration, contact or source of them when none is asked" $ do
            db <- everyField <$> loadFixture
            let files = ilcdFiles defaultWriteOptions db
            processTexts files `shouldSatisfy` all (\xml -> not (any (`T.isInfixOf` xml) ["complianceDeclarations", "<validation>", "xmlns:ext", "referenceToOwnershipOfDataSet"]))
            pathsIn "contacts" files `shouldBe` []
            pathsIn "sources" files `shouldBe` ["sources/a97a0155-0234-4b87-b4ce-a45da52f2a40.xml"]

        it "leave out the owner of a process stating no version, and count it in the one note on processes without a version" $ do
            d <- declared supportingDeclarations
            db <- everyField <$> loadFixture
            let unversioned = db{sdbActivities = M.map (\a -> a{activityEdition = (activityEdition a){edVersion = Nothing}}) (sdbActivities db)}
            case packaged (withAggregate unversioned){woDeclarations = Just d} unversioned of
                Left err -> expectationFailure (T.unpack err)
                Right (files, notes) -> do
                    processTexts files `shouldSatisfy` all (\xml -> not ("referenceToOwnershipOfDataSet" `T.isInfixOf` xml) && "complianceDeclarations" `T.isInfixOf` xml)
                    -- Cited by none, the owner's dataset is not written.
                    pathsIn "contacts" files `shouldBe` []
                    [(enCount n, all (", owner" `T.isSuffixOf`) (enItems n)) | n <- notes, "no version" `T.isInfixOf` enSentence n] `shouldBe` [(M.size (sdbActivities db) + 1, True)]
                    schemaErrors files >>= (`shouldBe` "")

        it "say in one note, naming them, that every process and aggregated dataset declares what the request gives" $ do
            d <- declared primaryDeclarations
            db <- everyField <$> loadFixture
            case packaged (withAggregate db){woDeclarations = Just d} db of
                Left err -> expectationFailure (T.unpack err)
                Right (_, notes) -> [enCount n | n <- notes, "request gives" `T.isInfixOf` enSentence n] `shouldBe` [M.size (sdbActivities db) + 1]

        it "read back no compliance system as a source of the data, the review report as one, and the classification unchanged" $ do
            d <- declared primaryDeclarations
            db <- everyField <$> loadFixture
            plain <- roundTrip db
            back <- roundTripWith defaultWriteOptions{woDeclarations = Just d} db
            map documentName (dbdocLiterature (sdbDocumentation back)) `shouldBe` ["Review of the data"]
            map activityClassification (M.elems (sdbActivities back)) `shouldBe` map activityClassification (M.elems (sdbActivities plain))

    describe "the quality rating" $ do
        it "writes the example of the rules in the extension, which the schemas accept, on the aggregated dataset too, and reads it back" $ do
            db <- rating reportExample <$> loadFixture
            case packaged (withAggregate db) db of
                Left err -> expectationFailure (T.unpack err)
                Right (files, _) -> do
                    let block =
                            [ "<extdq:dataQualityRatings type=\"Inventory values\">"
                            , "<extdq:dataQualityRating name=\"Precision\" value=\"Very Good\" numericValue=\"2.0\"/>"
                            , "<extdq:dataQualityRatings type=\"Modelling of data connections\">"
                            , "<extdq:dataQualityRatings type=\"Included data sets\">"
                            , "<extdq:dataQualityRating name=\"Precision\" value=\"Good\" numericValue=\"3.0\"/>"
                            , "<extdq:dataQualityRating name=\"Representativeness\" value=\"Fair\" numericValue=\"4.0\"/>"
                            , "xmlns:extdq=\"http://eplca.jrc.ec.europa.eu/ILCD/Extensions/DQR/2024\""
                            ]
                    length [() | xml <- processTexts files, all (`T.isInfixOf` xml) block] `shouldBe` M.size (sdbActivities db) + 1
                    schemaErrors files >>= (`shouldBe` "")
            back <- roundTrip db
            map activityQuality (M.elems (sdbActivities back)) `shouldSatisfy` \qs -> not (null qs) && all (== reportExample) qs

        it "writes included datasets and data connections not applicable in words alone, and reads them back so, not as unrated" $ do
            let linkedless = reportExample{qrIncludedPrecision = Just NotApplicable, qrIncludedRepresentativeness = Just NotApplicable, qrConnectionsRepresentativeness = Just NotApplicable}
            db <- rating linkedless <$> loadFixture
            processTexts (ilcdFiles defaultWriteOptions db) `shouldSatisfy` all ("<extdq:dataQualityRating name=\"Representativeness\" value=\"Not applicable\"/>" `T.isInfixOf`)
            back <- roundTrip db
            map activityQuality (M.elems (sdbActivities back)) `shouldSatisfy` \qs -> not (null qs) && all (== linkedless) qs

        it "leaves out a rating not whole and names the process and what it lacks, and reads the review's own indicators as no rating" $ do
            d <- declared primaryDeclarations
            db <- rating noQualityRating{qrInventoryPrecision = gradeFromHalves 4} <$> loadFixture
            case packaged defaultWriteOptions{woDeclarations = Just d} db of
                Left err -> expectationFailure (T.unpack err)
                Right (files, notes) -> do
                    processTexts files `shouldSatisfy` all (\xml -> not ("dataSetDataQualityRating" `T.isInfixOf` xml) && not ("xmlns:extdq" `T.isInfixOf` xml))
                    [enItems n | n <- notes, "not whole" `T.isInfixOf` enSentence n] `shouldSatisfy` \items -> concat items /= [] && all (T.isInfixOf "inventoryValues.representativeness is not rated") (concat items)
            back <- roundTripWith defaultWriteOptions{woDeclarations = Just d} (rating noQualityRating db)
            map activityQuality (M.elems (sdbActivities back)) `shouldSatisfy` all (== noQualityRating)

        it "rates every process on its own under the Environmental Footprint 4.0, the review's indicators not applicable, which the schemas accept" $ do
            d <- declared primaryDeclarations4
            db <- loadFixture
            let rated = rating reportExample db
                files = ilcdFiles defaultWriteOptions{woDeclarations = Just d} rated
            processTexts files
                `shouldSatisfy` all
                    ( \xml ->
                        T.count "value=\"Not applicable\"/>" xml == 6
                            && not ("<common:dataQualityIndicator name=\"Precision\"" `T.isInfixOf` xml)
                            && "<common:dataQualityIndicator name=\"Methodological appropriateness and consistency\" value=\"Not applicable\"/>" `T.isInfixOf` xml
                            && "</review>\n      <common:other>" `T.isInfixOf` xml
                    )
            schemaErrors files >>= (`shouldBe` "")
            let notesOf rated' = either (const []) snd (packaged defaultWriteOptions{woDeclarations = Just d} rated')
                levelOf part rated' = [(enLevel n, enCount n) | n <- notesOf rated', part `T.isInfixOf` enSentence n]
            levelOf "carry no quality rating" db `shouldBe` [(Changed, M.size (sdbActivities db))]
            levelOf "carry no quality rating" rated `shouldBe` []
            levelOf "5.0" (rating reportExample{qrConnectionsRepresentativeness = Graded <$> gradeFromHalves 10} db) `shouldBe` [(Refused, M.size (sdbActivities db))]

        it "refuses the review's ratings under the Environmental Footprint 4.0, and asks them before it" $ do
            let withQuality = BL.fromStrict (TE.encodeUtf8 (T.replace "\"ef\":\"3.1\"" "\"ef\":\"4.0\"" (TE.decodeUtf8 (BL.toStrict primaryDeclarations))))
                withoutQuality = BL.fromStrict (TE.encodeUtf8 (T.replace "\"ef\":\"4.0\"" "\"ef\":\"3.1\"" (TE.decodeUtf8 (BL.toStrict primaryDeclarations4))))
            (A.eitherDecode withQuality :: Either String Declarations) `shouldSatisfy` isLeft
            (A.eitherDecode withoutQuality :: Either String Declarations) `shouldSatisfy` isLeft

        it "reads both spellings of included datasets, and leaves out, saying why, a rating off the grid or inventory values not applicable" $ do
            let (q, leftOut) =
                    readRatings
                        [ StatedRating "Included datasets" "Precision" "Good" "3.0"
                        , StatedRating "Included data sets" "Representativeness" "Fair" "4.0"
                        , StatedRating "Modelling of data connections" "Representativeness" "Fair" "4.5"
                        , StatedRating "Inventory values" "Precision" "Not applicable" ""
                        , StatedRating "Inventory values" "Representativeness" "Good" "2.5"
                        , StatedRating "Modelling of data connections" "Precision" "Good" "2.0"
                        , StatedRating "Something else" "Precision" "Good" "2.0"
                        ]
            q `shouldBe` noQualityRating{qrIncludedPrecision = Graded <$> gradeFromHalves 6, qrIncludedRepresentativeness = Graded <$> gradeFromHalves 8, qrInventoryRepresentativeness = gradeFromHalves 5}
            length leftOut `shouldBe` 4

        it "reads neither of two ratings stated for one criterion, and keeps one stated twice alike" $ do
            let (q, leftOut) =
                    readRatings
                        [ StatedRating "Inventory values" "Precision" "Very Good" "2.0"
                        , StatedRating "Inventory values" "Precision" "Fair" "3.5"
                        , StatedRating "Included datasets" "Precision" "Good" "3.0"
                        , StatedRating "Included data sets" "Precision" "Good" "3.0"
                        ]
            q `shouldBe` noQualityRating{qrIncludedPrecision = Graded <$> gradeFromHalves 6}
            length leftOut `shouldBe` 1

        it "says when a process rated as linked to no other dataset buys from a supplier" $ do
            let db = rating reportExample{qrIncludedPrecision = Just NotApplicable, qrIncludedRepresentativeness = Just NotApplicable, qrConnectionsRepresentativeness = Just NotApplicable} twoMakersDb
                buying = [activityName a | a <- M.elems (sdbActivities db), not (null [() | TechnosphereExchange{techRole = Input} <- exchanges a])]
            buying `shouldSatisfy` (not . null)
            either (fail . T.unpack) (\(_, notes) -> pure [enItems n | n <- notes, "buy from a supplier" `T.isInfixOf` enSentence n]) (packaged defaultWriteOptions db)
                `shouldReturn` [buying]

    describe "the edition and the documentation" $ do
        it "round-trip the edition, the description by paragraphs, and the texts of the technology and of the period" $ do
            db' <- roundTrip . everyField =<< loadFixture
            let read' a = (activityEdition a, activityDescription a, [s | s <- activityDocumentation a, docLabel s `elem` [technologyLabel, timePeriodLabel]], activityDates a)
            map read' (M.elems (sdbActivities db'))
                `shouldSatisfy` ( \rs ->
                                    not (null rs)
                                        && all (== (anEdition, describedBy, [DocSection technologyLabel "Open-pit mining.", DocSection timePeriodLabel "Annual average."], noDates{datesLastRevised = Just (fromGregorian 2024 9 6)})) rs
                                )

        it "lose no section of the documentation, write the same files once read back, and name the sections written in the comment" $ do
            db <- documentedBy everySection <$> loadFixture
            back <- roundTrip db
            lostFrom everySection back `shouldBe` []
            again <- roundTrip back
            ilcdFiles defaultWriteOptions again `shouldBe` ilcdFiles defaultWriteOptions back
            schemaErrors (ilcdFiles defaultWriteOptions db) >>= (`shouldBe` "")
            fmap (\(_, notes) -> [enItems n | n <- notes, "no field" `T.isInfixOf` enSentence n]) (packaged defaultWriteOptions (documentedBy [DocSection technologyLabel "Mining.", DocSection "Review" "By a person."] db))
                `shouldBe` Right [["Review (processes: " <> T.pack (show (M.size (sdbActivities db))) <> ")"]]

        it "write the version in the three groups ILCD numbers it with, and the revision date beside it" $ do
            db <- everyField <$> loadFixture
            processTexts (ilcdFiles defaultWriteOptions db)
                `shouldSatisfy` all (\xml -> "<common:dateOfLastRevision>2024-09-06T00:00:00</common:dateOfLastRevision>" `T.isInfixOf` xml && "<common:dataSetVersion>02.01.003</common:dataSetVersion>" `T.isInfixOf` xml)

        it "leave out the date of last revision of a process stating no version, and say so in one note" $ do
            db <- everyField <$> loadFixture
            let unversioned = db{sdbActivities = M.map (\a -> a{activityEdition = (activityEdition a){edVersion = Nothing}}) (sdbActivities db)}
            -- The aggregated dataset asked is a copy of its process and counts as one more.
            case packaged (withAggregate unversioned) unversioned of
                Left err -> expectationFailure (T.unpack err)
                Right (files, notes) -> do
                    processTexts files `shouldSatisfy` all (\xml -> not ("publicationAndOwnership" `T.isInfixOf` xml) && "<common:timeStamp>2024-09-06T00:00:00</common:timeStamp>" `T.isInfixOf` xml)
                    [enCount n | n <- notes, "no version" `T.isInfixOf` enSentence n] `shouldBe` [M.size (sdbActivities db) + 1]
                    schemaErrors files >>= (`shouldBe` "")

        it "write a version stated without a revision date, and no time of entry" $ do
            db <- everyField <$> loadFixture
            let undated = db{sdbActivities = M.map (\a -> a{activityDates = noDates}) (sdbActivities db)}
                files = ilcdFiles defaultWriteOptions undated
            processTexts files `shouldSatisfy` all (\xml -> "<common:dataSetVersion>02.01.003</common:dataSetVersion>" `T.isInfixOf` xml && not ("timeStamp" `T.isInfixOf` xml) && not ("dateOfLastRevision" `T.isInfixOf` xml))
            schemaErrors files >>= (`shouldBe` "")

        it "carry the years, the technology and the version an EcoSpold 1 dataset states" $ do
            db <- loadEcoSpold1 documentedEcoSpold1
            let files = ilcdFiles defaultWriteOptions db
            processTexts files
                `shouldSatisfy` all
                    ( \xml ->
                        all
                            (`T.isInfixOf` xml)
                            [ "<common:referenceYear>2010</common:referenceYear>"
                            , "<common:dataSetValidUntil>2015</common:dataSetValidUntil>"
                            , "<common:timeRepresentativenessDescription xml:lang=\"en\">2010 - 2015 Survey of 2010.</common:timeRepresentativenessDescription>"
                            , "<technologyDescriptionAndIncludedProcesses xml:lang=\"en\">Band saws.\n\nDebarking and sawing.</technologyDescriptionAndIncludedProcesses>"
                            , "<common:dataSetVersion>02.00.000</common:dataSetVersion>"
                            ]
                    )
            schemaErrors files >>= (`shouldBe` "")
            db' <- roundTrip db
            [(activityEdition a, sectionText technologyLabel a) | a <- M.elems (sdbActivities db')]
                `shouldBe` [(Edition (mkYear 2010) (mkYear 2015) (mkDatasetVersion 2 0 0), "Band saws.\n\nDebarking and sawing.")]

    it "round-trips a small-exponent amount without scientific-notation loss" $ do
        -- show 3.3e-20 emits scientific notation the parser re-reads lossily;
        -- showFFloatTrim keeps it value-identical end-to-end through the writer.
        let sdb =
                oneActivityDb
                    (M.singleton fEmitU fEmission)
                    [ TechnosphereExchange fProdU 1.0 fUnitU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
                    , BiosphereExchange fEmitU 3.3e-20 fUnitU Emission "" Nothing Nothing Nothing Nothing
                    ]
        db' <- roundTrip sdb
        [ bioAmount ex
          | a <- M.elems (sdbActivities db')
          , ex@BiosphereExchange{} <- exchanges a
          ]
            `shouldSatisfy` elem 3.3e-20

    -- A database's flow tables are a vocabulary, and one carved out of a larger
    -- database keeps the whole of it. What the package describes is what its
    -- processes exchange: writing the rest put a dataset in the archive for
    -- every flow the source database ever defined, and refused the export over
    -- compartments no process here mentions.
    it "describes the flows its processes exchange, and no others" $ do
        let stranded = fResource{bfCompartment = Just (Compartment Waste Nothing)}
            db =
                oneActivityDb
                    (M.fromList [(fEmitU, fEmission), (fResU, stranded)])
                    [ TechnosphereExchange fProdU 1.0 fUnitU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing
                    , BiosphereExchange fEmitU 0.5 fUnitU Emission "" Nothing Nothing Nothing Nothing
                    ]
        checkILCDExportable db `shouldBe` Right ()
        flowPaths (ilcdFiles defaultWriteOptions db)
            `shouldMatchList` [ "flows/" <> UUID.toString fProdU <> ".xml"
                              , "flows/" <> UUID.toString fEmitU <> ".xml"
                              ]

    describe "the ILCD 1.1 schemas" $ do
        it "accept every file of a package that fills each field the writer has" $ do
            db <- everyField <$> loadFixture
            schemaErrors (ilcdFiles defaultWriteOptions db) >>= (`shouldBe` "")

        it "accept the parameters of a process, their spreads, and the lines reading them" $ do
            db <- withParameters . everyField <$> loadFixture
            let files = ilcdFiles defaultWriteOptions db
            [() | (_, bytes) <- files, "<referenceToVariable>c</referenceToVariable>" `BS.isInfixOf` bytes] `shouldNotBe` []
            schemaErrors files >>= (`shouldBe` "")

        -- 1 / 0 is no number a reader takes: written as a value, it would stop the database from loading again.
        it "reads back a process holding a parameter that divides by zero, its formula kept" $ do
            db <- withParameters <$> loadFixture
            let divided = Parameter (CalculatedParameter "1 / (u - u)" (Just (1 / 0))) Nothing ""
                dividing act = act{activityParameters = M.insert "d" divided (activityParameters act)}
            back <- roundTrip db{sdbActivities = M.map dividing (sdbActivities db)}
            let formulas = [formula | a <- M.elems (sdbActivities back), Just (CalculatedParameter formula _) <- [parameterDefinition <$> M.lookup "d" (activityParameters a)]]
            formulas `shouldBe` ("1 / (u - u)" <$ M.elems (sdbActivities db))

        it "accept an aggregated dataset with its impact scores, which no input reads back linked to" $ do
            db <- loadFixture
            let opts = withAggregate db
            (packaged, _) <- either (fail . T.unpack) pure (exportable opts db)
            let files = ilcdFiles opts packaged
            [() | (_, bytes) <- files, "<typeOfDataSet>LCI result</typeOfDataSet>" `BS.isInfixOf` bytes, "<meanAmount>1.5</meanAmount>" `BS.isInfixOf` bytes] `shouldNotBe` []
            schemaErrors files >>= (`shouldBe` "")
            back <- withSystemTempDirectory "ilcd-aggregate" $ \dir -> do
                writeILCDDatabase opts dir db >>= either (fail . T.unpack) pure
                parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure
            let aggregated = [a | a <- M.elems (sdbActivities back), activityNativeType a == Just (ILCDProcessType "LCI result")]
            map (\a -> [(BioRow (exchangeFlowId ex) (statedCode (exchangeStatedLocation ex)), exchangeAmount ex) | ex <- exchanges a, not (exchangeIsReference ex)]) aggregated `shouldBe` [M.toList (agInventory (anAggregate db))]
            [ex | a <- M.elems (sdbActivities back), ex <- exchanges a, not (exchangeIsReference ex), exchangeFlowId ex `elem` [exchangeFlowId r | g <- aggregated, r <- exchanges g, exchangeIsReference r]] `shouldBe` []

        it "name a process it cannot aggregate in the notes, and write the others" $ do
            db <- loadFixture
            let opts = withAggregate db
                missing = opts{woAggregates = M.insert (UUID.nil, UUID.nil) (anAggregate db) (woAggregates opts)}
            (written, notes) <- either (fail . T.unpack) pure (exportable missing db)
            [n | n <- notes, enLevel n == Refused] `shouldSatisfy` ((== [1]) . map enCount)
            [() | a <- M.elems (sdbActivities written), activityNativeType a == Just (ILCDProcessType "LCI result")] `shouldBe` [()]
            -- Read back with its aggregated dataset, the same process is refused rather than written over the stale one.
            (again, notesAgain) <- either (fail . T.unpack) pure (exportable opts written)
            [n | n <- notesAgain, enLevel n == Refused] `shouldSatisfy` ((== [1]) . map enCount)
            M.size (sdbActivities again) `shouldBe` M.size (sdbActivities written)

        it "accept a life cycle model, its process set to the values of the scenario" $ do
            db <- withParameters <$> loadFixture
            let (opts, key) = modelled db (scenarioAt 2 2 db)
            (files, notes) <- either (fail . T.unpack) pure (packaged opts db)
            let model = [bytes | (path, bytes) <- files, path == "lifecyclemodels/" <> show (modelUUID key) <> ".xml"]
            notes `shouldBe` filter ((/= Refused) . enLevel) notes
            map (BS.isInfixOf "<parameter name=\"u\">2.0</parameter>") model `shouldBe` [True]
            schemaErrors [(path, bytes) | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path] >>= (`shouldBe` "")

        it "say which processes merge lines of different distributions at a fixed amount" $ do
            db <- withParameters <$> loadFixture
            let (opts, _) = modelled db db
                lognormal = either (error . T.unpack) id (lognormalSpread 1.5)
                uniform = either (error . T.unpack) id (uniformSpread 0.8 1.2)
                -- Two lines bought of the other maker of the fixture's one product.
                (buyer, seller) = case M.keys (sdbActivities db) of
                    first' : (other, _) : _ -> (first', other)
                    _ -> error "the fixture holds fewer than two processes"
                bought spread ex = withSpread (Just spread) ex{techRole = Input, techActivityLinkId = Just seller, techAmount = 1}
                twice act = case filter exchangeIsReference (exchanges act) of
                    reference@TechnosphereExchange{} : _ -> act{activityLines = packExchanges (exchanges act <> [bought lognormal reference, bought uniform reference])}
                    _ -> error "the buyer has no product reference"
                repeated = db{sdbActivities = M.adjust twice buyer (sdbActivities db)}
            (_, notes) <- either (fail . T.unpack) pure (packaged opts repeated)
            map enSentence notes `shouldSatisfy` any (T.isInfixOf "lines of different distributions")

        it "refuse a life cycle model whose scenario moves an amount its written process cannot follow" $ do
            db <- withParameters <$> loadFixture
            let (opts, key) = modelled db (scenarioAt 2 3 db)
            (files, notes) <- either (fail . T.unpack) pure (packaged opts db)
            [() | (path, _) <- files, path == "lifecyclemodels/" <> show (modelUUID key) <> ".xml"] `shouldBe` []
            map enLevel notes `shouldContain` [Refused]

        it "accept a life cycle model whose process has a line written as the number its formula is" $ do
            db <- numbered . withParameters <$> loadFixture
            let (opts, key) = modelled db db
            (files, notes) <- either (fail . T.unpack) pure (packaged opts db)
            [() | (path, _) <- files, path == "lifecyclemodels/" <> show (modelUUID key) <> ".xml"] `shouldBe` [()]
            map enLevel notes `shouldNotContain` [Refused]

        it "write no life cycle model of a process whose aggregated dataset is refused" $ do
            db <- withParameters <$> loadFixture
            let (opts, _) = modelled db db
                missing = (UUID.nil, UUID.nil)
                asked = opts{woAggregates = M.insert missing (anAggregate db){agModel = Just (M.singleton missing 1)} (woAggregates opts)}
            (files, _) <- either (fail . T.unpack) pure (packaged asked db)
            [() | (path, _) <- files, path == "lifecyclemodels/" <> show (modelUUID missing) <> ".xml"] `shouldBe` []

        it "accept a multi-output activity split into several processes" $
            schemaErrors (ilcdFiles defaultWriteOptions multiOutputDb) >>= (`shouldBe` "")

        it "read back the type of dataset written where the schema puts it" $ do
            db' <- roundTrip . everyField =<< loadFixture
            map (nativeLabel . activityNativeType) (M.elems (sdbActivities db'))
                `shouldSatisfy` all (== Just "Unit process, black box")

        it "leave out a type the format does not list" $ do
            db <- loadFixture
            let simaPro = db{sdbActivities = M.map (\a -> a{activityNativeType = Just (SimaProProcessType "Unit process")}) (sdbActivities db)}
            db' <- roundTrip simaPro
            map activityNativeType (M.elems (sdbActivities db')) `shouldSatisfy` all (== Nothing)

    it "emits one process file per activity" $ do
        db <- loadFixture
        length (processPaths (ilcdFiles defaultWriteOptions db)) `shouldBe` M.size (sdbActivities db)

    describe "life cycle models read back" $ do
        it "keep the values of the model as a scenario, and its target at those values" $ do
            db <- withParameters <$> loadFixture
            let atTwo = scenarioAt 2 2 db
                (opts, key) = modelled db atTwo
            back <- withSystemTempDirectory "ilcd-models" $ \dir -> do
                writeILCDDatabase opts dir db >>= either (fail . T.unpack) pure
                parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure
            let systems = sdbProductSystems back
            concat [[(redefinedName r, redefinedValue r) | r <- parameterSetValues set] | s <- systems, set <- systemSets s] `shouldContain` [("u", 2)]
            map systemTarget systems `shouldBe` [exchangeAmount ex | Just a <- [M.lookup key (sdbActivities atTwo)], ex <- exchanges a, exchangeIsReference ex]

        it "link an input to the supplier the model names, ahead of the reader's ranking" $
            withSystemTempDirectory "ilcd-model-links" $ \dir -> do
                writeILCDDatabase defaultWriteOptions dir twoMakersDb >>= either (fail . T.unpack) pure
                before <- parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure
                let idOf name = case [a | ((a, _), act) <- M.toList (sdbActivities before), activityName act == name] of
                        [a] -> pure a
                        found -> fail ("one process named " <> T.unpack name <> " expected, found " <> show (length found))
                    linksOf db = [(techFlowId ex, techActivityLinkId ex) | act <- M.elems (sdbActivities db), activityName act == "consumer", ex@TechnosphereExchange{techRole = Input} <- exchanges act]
                makerA <- idOf "A maker"
                makerB <- idOf "B maker"
                user <- idOf "consumer"
                linksOf before `shouldBe` [(fProdU, Just makerA)]
                createDirectoryIfMissing True (dir </> "lifecyclemodels")
                BS.writeFile (dir </> "lifecyclemodels" </> "feeding.xml") (modelFeeding makerB fProdU user)
                after <- parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure
                linksOf after `shouldBe` [(fProdU, Just makerB)]
                map systemName (sdbProductSystems after) `shouldBe` ["B feeds the consumer"]

    describe "a block of several products kept whole" $ do
        let lineOf flow act = [ex | ex <- exchanges act, exchangeFlowId ex == flow]
            amountsOf flow db = [(activityName act, map exchangeAmount (lineOf flow act)) | ((a, _), act) <- M.toAscList (sdbActivities db), a == fActU]
            near expected got = and (zipWith (\(n, xs) (m, ys) -> n == m && length xs == length ys && and (zipWith (\x y -> abs (x - y) < 1e-12) xs ys)) expected got) && length expected == length got

        it "states each product's share, so that read as declared it is divided as its shares say" $ do
            back <- roundTripReading ReadDeclared (dairyDb 60 40)
            amountsOf elecU back `shouldSatisfy` near [("dairy", [3]), ("dairy", [2])]
            amountsOf fEmitU back `shouldSatisfy` near [("dairy", [1.8]), ("dairy", [1.2])]

        it "reads back whole, with its shares, and an input buying its coproduct still linked to it" $ do
            back <- roundTripReading ReadWhole (dairyDb 60 40)
            [exchangeDeclaredShare ex | ((a, _), act) <- M.toList (sdbActivities back), a == fActU, ex <- exchanges act, exchangeIsProductOutput ex]
                `shouldBe` [Just (DeclaredShare 60 Nothing Nothing), Just (DeclaredShare 40 Nothing Nothing)]
            [(exchangeFlowId ex, exchangeActivityLinkId ex) | ((a, _), act) <- M.toList (sdbActivities back), a == userU, ex@TechnosphereExchange{techRole = Input} <- exchanges act]
                `shouldBe` [(creamU, Just fActU)]

        it "writes the same files again once read back whole" $ do
            back <- roundTripReading ReadWhole (dairyDb 60 40)
            ilcdFiles defaultWriteOptions back `shouldBe` ilcdFiles defaultWriteOptions (dairyDb 60 40)

        it "writes a share the schema's percentage cannot hold rounded, keeps it whole beside, and reads it back whole" $ do
            let third = 100 / 3
                files = ilcdFiles defaultWriteOptions (dairyDb third (100 - third))
            schemaErrors files >>= (`shouldBe` "")
            [() | (_, bytes) <- files, "allocatedFraction=\"33.333\"" `BS.isInfixOf` bytes] `shouldBe` [()]
            back <- roundTripReading ReadWhole (dairyDb third (100 - third))
            [dsPercent <$> exchangeDeclaredShare ex | act <- M.elems (sdbActivities back), ex <- exchanges act, exchangeIsProductOutput ex, exchangeFlowId ex == fProdU] `shouldBe` [Just third]
            (_, notes) <- either (fail . T.unpack) pure (exportable defaultWriteOptions (dairyDb third (100 - third)))
            notes `shouldSatisfy` any (T.isInfixOf "more digits than the schema" . enSentence)

        it "states no share on a process whose share is already applied to its lines" $ do
            let split = oneActivityDb M.empty [refProductEx{techShare = Just (ShareDeclared (DeclaredShare 51 Nothing Nothing))}]
            [() | (_, bytes) <- ilcdFiles defaultWriteOptions split, "<allocations>" `BS.isInfixOf` bytes] `shouldBe` []

        it "states no share on a block nothing weighs, and says so" $ do
            let unweighed = withLines fActU (\exs -> [ex{techShare = Nothing} | ex@TechnosphereExchange{techRole = Coproduct} <- exs] <> [ex | ex <- exs, not (isCoproductLine ex)]) (dairyDb 60 40)
            [() | (_, bytes) <- ilcdFiles defaultWriteOptions unweighed, "<allocations>" `BS.isInfixOf` bytes] `shouldBe` []
            (_, notes) <- either (fail . T.unpack) pure (exportable defaultWriteOptions unweighed)
            notes `shouldSatisfy` any (T.isInfixOf "written without shares" . enSentence)

        it "writes an avoided product as an input of the opposite amount, which reads back as one" $ do
            let avoiding = withLines userU (<> [(refProductEx{techFlowId = elecU, techRole = AvoidedProduct, techAmount = 0.5})]) (dairyDb 60 40)
            back <- roundTripReading ReadWhole avoiding
            [(techRole ex, techAmount ex) | ((a, _), act) <- M.toList (sdbActivities back), a == userU, ex@TechnosphereExchange{} <- exchanges act, techFlowId ex == elecU] `shouldBe` [(Input, -0.5)]
            (_, notes) <- either (fail . T.unpack) pure (exportable defaultWriteOptions avoiding)
            notes `shouldSatisfy` any (T.isInfixOf "avoided product" . enSentence)

        it "locates an input buying a coproduct another process makes too, so it reads back from the one it bought from" $ do
            let dairy = dairyDb 60 40
                separator = case M.lookup (userU, otherU) (sdbActivities dairy) of
                    Just act -> act{activityName = "separator", activityLocation = "CH", activityLines = packExchanges [refProductEx{techFlowId = creamU}]}
                    Nothing -> error "dairyDb holds the yoghurt"
                fromSeparator ex = case ex of
                    TechnosphereExchange{techFlowId = flow} | flow == creamU -> ex{techActivityLinkId = Just separatorU}
                    TechnosphereExchange{} -> ex
                    BiosphereExchange{} -> ex
                    WasteExchange{} -> ex
                bought = withLines userU (map fromSeparator) dairy
                both = bought{sdbActivities = M.insert (separatorU, creamU) separator (sdbActivities bought)}
            back <- roundTripReading ReadWhole both
            [exchangeActivityLinkId ex | ((a, _), act) <- M.toList (sdbActivities back), a == userU, ex@TechnosphereExchange{techRole = Input} <- exchanges act] `shouldBe` [Just separatorU]

        it "weighs a block by its prices per unit of each line, once its lines are in their flows' units" $ do
            let priced price ex = ex{techProperties = noProperties{epPrice = Just (StatedPrice StatedAmount{saUnit = "EUR", saAmount = price})}}
                inGrams ex = case ex of
                    TechnosphereExchange{techFlowId = flow}
                        | flow == fProdU -> priced 0.5 ex
                        | flow == creamU -> priced 0.001 ex{techAmount = 2000, techUnitId = gramU}
                        | otherwise -> ex
                    BiosphereExchange{} -> ex
                    WasteExchange{} -> ex
                dairy = withLines fActU (map inGrams) (dairyDb 60 40)
                files = ilcdFiles defaultWriteOptions dairy{sdbUnits = M.insert gramU (Unit gramU "g" "g" "") (sdbUnits dairy)}
            [() | (_, bytes) <- files, "allocatedFraction=\"71.429\"" `BS.isInfixOf` bytes] `shouldBe` [()]

        it "says a share declared by a formula is written at its value" $ do
            let byFormula ex = case ex of
                    TechnosphereExchange{techRole = ReferenceProduct} -> ex{techShare = Just (ShareDeclared (DeclaredShare 60 (Just "milk_share") Nothing))}
                    TechnosphereExchange{} -> ex
                    BiosphereExchange{} -> ex
                    WasteExchange{} -> ex
            (_, notes) <- either (fail . T.unpack) pure (exportable defaultWriteOptions (withLines fActU (map byFormula) (dairyDb 60 40)))
            notes `shouldSatisfy` any (T.isInfixOf "by a formula" . enSentence)

    describe "checkILCDExportable" $ do
        it "accepts a single-output database" $ do
            db <- loadFixture
            checkILCDExportable db `shouldBe` Right ()

        it "accepts a multi-output activity, now that each product is its own process" $
            checkILCDExportable multiOutputDb `shouldBe` Right ()

        it "keeps noise's medium through a write and a read" $ do
            db <- loadFixture
            let emitted = [bfId f | f <- M.elems (sdbBioFlows db), (compartmentName <$> bfCompartment f) == Just Air]
                noise = Just (Compartment Immaterial (Just "unspecified"))
                noisy = db{sdbBioFlows = foldr (M.adjust (\f -> f{bfCompartment = noise})) (sdbBioFlows db) (take 1 emitted)}
            checkILCDExportable noisy `shouldBe` Right ()
            back <- roundTrip noisy
            length emitted `shouldSatisfy` (> 0)
            [bfCompartment f | f <- M.elems (sdbBioFlows back), bfCompartment f == noise] `shouldBe` [noise]

    describe "ilcdProcessUUID (process dataset identity)" $ do
        it "leaves an unshared activity UUID alone" $ do
            db <- loadFixture
            sharedActivityUUIDs db `shouldBe` S.empty
            ilcdProcessUUID S.empty (moActU, moProdA) `shouldBe` moActU

        it "sees the shared activity UUID of a multi-output database" $
            sharedActivityUUIDs multiOutputDb `shouldBe` S.singleton moActU

        it "derives a distinct, deterministic UUID per product of a shared activity" $ do
            let shared = sharedActivityUUIDs multiOutputDb
                dsA = ilcdProcessUUID shared (moActU, moProdA)
                dsB = ilcdProcessUUID shared (moActU, moProdB)
            dsA `shouldNotBe` moActU
            dsB `shouldNotBe` moActU
            dsA `shouldNotBe` dsB
            ilcdProcessUUID shared (moActU, moProdA) `shouldBe` dsA

    describe "splitWarnings (multi-output approximation is reported)" $ do
        it "is empty when every activity UUID is unique" $ do
            db <- loadFixture
            splitWarnings db `shouldBe` []

        it "says it in one note, naming each split activity and its product count" $
            case splitWarnings multiOutputDb of
                [ExportNote Changed _ [item] 1] -> do
                    item `shouldSatisfy` T.isInfixOf (UUID.toText moActU)
                    item `shouldSatisfy` T.isInfixOf "2 products"
                notes -> expectationFailure ("expected one note naming one activity, got " ++ show notes)

    describe "multi-output export" $ do
        it "writes one process file per product, not one per activity UUID" $ do
            let procFiles = processPaths (ilcdFiles defaultWriteOptions multiOutputDb)
            length procFiles `shouldBe` 2
            S.size (S.fromList procFiles) `shouldBe` 2

        it "round-trips both products, structurally" $ do
            db' <- roundTrip multiOutputDb
            M.size (sdbActivities db') `shouldBe` 2
            activityShapes db' `shouldBe` activityShapes multiOutputDb

        it "is idempotent: the derived dataset UUID is a fixed point" $ do
            -- The re-imported activities are keyed by their derived UUIDs, which
            -- no longer collide, so the second export mints nothing new.
            let f0 = ilcdFiles defaultWriteOptions multiOutputDb
            db' <- roundTrip multiOutputDb
            sharedActivityUUIDs db' `shouldBe` S.empty
            ilcdFiles defaultWriteOptions db' `shouldBe` f0

    it "produces a parseable ILCD tree with the same activity count" $ do
        db <- loadFixture
        db' <- roundTrip db
        M.size (sdbActivities db') `shouldBe` M.size (sdbActivities db)

    it "(a) is idempotent modulo volatile metadata" $ do
        db <- loadFixture
        let f0 = ilcdFiles defaultWriteOptions db
        db' <- roundTrip db
        let f1 = ilcdFiles defaultWriteOptions db'
        f1 `shouldBe` f0

    it "(b) semantic round-trip: activities are structurally equal" $ do
        db <- loadFixture
        db' <- roundTrip db
        activityShapes db' `shouldBe` activityShapes db

    it "(b) semantic round-trip: the flow catalog is structurally equal" $ do
        db <- loadFixture
        db' <- roundTrip db
        flowShapes db' `shouldBe` flowShapes db

    describe "writeILCDArchive (production export path)" $ do
        it "is byte-deterministic across runs (epoch-0 mtimes)" $ do
            db <- loadFixture
            let bytes = archiveOrFail defaultWriteOptions db
            archiveOrFail defaultWriteOptions db `shouldBe` bytes
            BL.null bytes `shouldBe` False

        it "extracts and reparses to a structurally equal database" $ do
            db <- loadFixture
            db' <- archiveRoundTrip db
            activityShapes db' `shouldBe` activityShapes db
            flowShapes db' `shouldBe` flowShapes db

    it "(c) score-equivalence: same inventory for the sample activity within tolerance" $ do
        db <- loadFixture
        db' <- roundTrip db
        invOrig <- inventoryByName db "Coal extraction"
        invRound <- inventoryByName db' "Coal extraction"
        M.keysSet invRound `shouldBe` M.keysSet invOrig
        let diffs =
                [ abs (a - b)
                | (k, a) <- M.toList invOrig
                , let b = M.findWithDefault 0 k invRound
                ]
        all (< 1e-9) diffs `shouldBe` True

    describe "feature round-trip and export guards" $ do
        it "round-trips a bio subcompartment, a natural-resource flow and a non-zero reference index" $ do
            db' <- roundTrip richDb
            -- Emission medium + sub, resource medium, and the special-char
            -- name/comment all survive via the shared structural views.
            activityShapes db' `shouldBe` activityShapes richDb
            flowShapes db' `shouldBe` flowShapes richDb
            -- Compartment sub is not part of FlowShape, so assert it directly.
            map bfCompartment (M.elems (sdbBioFlows db'))
                `shouldMatchList` map bfCompartment (M.elems (sdbBioFlows richDb))

        it "round-trips a name and comment with & < > \", entity literals and unicode verbatim" $ do
            db' <- roundTrip richDb
            let names = map activityName (M.elems (sdbActivities db'))
            names `shouldBe` [specialText]
            let comments =
                    [ c
                    | act <- M.elems (sdbActivities db')
                    , ex <- exchanges act
                    , Just c <- [exchangeComment ex]
                    ]
            comments `shouldContain` [specialText]

        it "round-trips a non-empty per-exchange location verbatim" $ do
            db' <- roundTrip richDb
            let locs =
                    [ exchangeLocation ex
                    | act <- M.elems (sdbActivities db')
                    , ex <- exchanges act
                    , not (T.null (exchangeLocation ex))
                    ]
            locs `shouldBe` ["RER"]

        it "places the reference at a non-zero index after round-trip" $ do
            db' <- roundTrip richDb
            let refIdxs =
                    [ i
                    | act <- M.elems (sdbActivities db')
                    , (i, ex) <- zip [0 :: Int ..] (exchanges act)
                    , exchangeIsReference ex
                    ]
            refIdxs `shouldBe` [2]

        it "rejects a medium the ILCD classification cannot name" $
            checkILCDExportable (bioMediumDb Economic) `shouldSatisfy` isLeft

        it "writes a unit process's final waste as an elementary flow filed under Final waste flows, which comes back as it went" $ do
            let finalWaste sub direction = oneActivityDb (M.singleton fEmitU (fEmission{bfCompartment = Just (Compartment Waste sub)})) [BiosphereExchange fEmitU 1.0 fUnitU direction "" Nothing Nothing Nothing Nothing, refProductEx]
            forM_ [(Nothing, Emission), (Just "landfill", Emission), (Nothing, Resource)] $ \(sub, direction) -> do
                let db = finalWaste sub direction
                checkILCDExportable db `shouldBe` Right ()
                schemaErrors (ilcdFiles defaultWriteOptions db) >>= (`shouldBe` "")
                db' <- roundTrip db
                map bfCompartment (M.elems (sdbBioFlows db')) `shouldBe` [Just (Compartment Waste sub)]
                [bioDirection ex | act <- M.elems (sdbActivities db'), ex@BiosphereExchange{} <- exchanges act] `shouldBe` [direction]

        it "writes the final waste an LCI result gives out, which comes back as it went" $ do
            let db = asLciResult (bioMediumDb Waste)
            checkILCDExportable db `shouldBe` Right ()
            db' <- roundTrip db
            map bfCompartment (M.elems (sdbBioFlows db')) `shouldBe` [Just (Compartment Waste Nothing)]
            [bioDirection ex | act <- M.elems (sdbActivities db'), ex@BiosphereExchange{} <- exchanges act] `shouldBe` [Emission]

        it "places a flow filed as openLCA files SimaPro's, under the section then the subcompartment" $ do
            -- The written categorization swapped for the one openLCA writes.
            let filed level0 level1 = T.concat ["<common:elementaryFlowCategorization><common:category level=\"0\">", level0, "</common:category><common:category level=\"1\">", level1, "</common:category></common:elementaryFlowCategorization>"]
                asOpenLca block (path, bytes)
                    | "flows/" `isPrefixOf` path =
                        let (before, rest) = T.breakOn "<common:elementaryFlowCategorization>" (TE.decodeUtf8 bytes)
                            (_, after) = T.breakOn "</common:elementaryFlowCategorization>" rest
                         in (path, if T.null rest then bytes else TE.encodeUtf8 (before <> block <> T.drop (T.length "</common:elementaryFlowCategorization>") after))
                    | otherwise = (path, bytes)
                readAs block = parsedFrom (map (asOpenLca block) (ilcdFiles defaultWriteOptions (bioMediumDb Air)))
            air <- readAs (filed "Emissions to air" "high. pop.")
            map bfCompartment (M.elems (sdbBioFlows air)) `shouldBe` [Just (Compartment Air (Just "high. pop."))]
            resource <- readAs (filed "Resources" "in ground")
            map bfCompartment (M.elems (sdbBioFlows resource)) `shouldBe` [Just (Compartment NaturalResource (Just "in ground"))]

        it "refuses a final waste that is also a waste, anywhere but given out by an LCI result" $ do
            -- Its one file is then a waste flow, which reads back as a final
            -- waste only when an LCI result gives it out.
            let alsoWaste db = db{sdbWasteFlows = M.singleton fEmitU (WasteFlow fEmitU "waste" fUnitU M.empty CasAbsent Nothing)}
                finalWaste sub direction = alsoWaste (oneActivityDb (M.singleton fEmitU (fEmission{bfCompartment = Just (Compartment Waste sub)})) [BiosphereExchange fEmitU 1.0 fUnitU direction "" Nothing Nothing Nothing Nothing, refProductEx])
            checkILCDExportable (finalWaste Nothing Emission) `shouldSatisfy` isLeft
            checkILCDExportable (asLciResult (finalWaste Nothing Resource)) `shouldSatisfy` isLeft
            checkILCDExportable (asLciResult (finalWaste (Just "landfill") Emission)) `shouldSatisfy` isLeft
            checkILCDExportable (asLciResult (finalWaste Nothing Emission)) `shouldBe` Right ()

        it "writes one flow file for a flow that is a product and a waste" $ do
            let db = (bioMediumDb Air){sdbWasteFlows = M.singleton fProdU (WasteFlow fProdU "waste product" fUnitU M.empty CasAbsent Nothing)}
            length [() | (path, _) <- ilcdFiles defaultWriteOptions db, path == "flows/" <> show fProdU <> ".xml"] `shouldBe` 1

        it "accepts a canonical biosphere medium" $
            checkILCDExportable (bioMediumDb Air) `shouldBe` Right ()

        it "round-trips a natural resource under its own medium" $ do
            -- Every format spells this medium its own way and each writer emits
            -- the spelling its own reader inverts, so the medium that comes back
            -- is the medium that went out.
            checkILCDExportable (bioMediumDb NaturalResource) `shouldBe` Right ()
            db' <- roundTrip (bioMediumDb NaturalResource)
            map (fmap compartmentName . bfCompartment) (M.elems (sdbBioFlows db'))
                `shouldBe` [Just NaturalResource]

        it "reports every violation category in one message, not just the first" $ do
            -- A flow with both a medium the classification cannot name and a
            -- non-finite amount trips two independent checks; the collected
            -- report must carry both.
            let db =
                    oneActivityDb
                        (M.singleton fEmitU (fEmission{bfCompartment = Just (Compartment Economic Nothing)}))
                        [BiosphereExchange fEmitU (1 / 0) fUnitU Emission "" Nothing Nothing Nothing Nothing, refProductEx]
            case checkILCDExportable db of
                Left msg -> do
                    msg `shouldSatisfy` T.isInfixOf "economic"
                    msg `shouldSatisfy` T.isInfixOf "non-finite"
                Right () -> expectationFailure "expected violations"

        it "preserves the no-reference state on a reference-less activity" $ do
            checkILCDExportable noRefDb `shouldBe` Right ()
            db' <- roundTrip noRefDb
            let refs =
                    [ ()
                    | act <- M.elems (sdbActivities db')
                    , ex <- exchanges act
                    , exchangeIsReference ex
                    ]
            refs `shouldBe` []

        it "rejects a non-finite amount rather than silently clamping it to zero" $ do
            -- formatDouble renders the non-parseable form so a bad re-import
            -- fails loudly; the export guard rejects it before that can happen.
            formatDouble (0 / 0) `shouldBe` "NaN"
            formatDouble (1 / 0) `shouldBe` "Infinity"
            checkILCDExportable (nonFiniteDb (1 / 0)) `shouldSatisfy` isLeft
            checkILCDExportable (nonFiniteDb (0 / 0)) `shouldSatisfy` isLeft

        it "accepts a subnormal amount, which round-trips through the correctly-rounded reader" $
            -- 5e-324 (smallest positive subnormal) re-parses exactly through
            -- Amount.readAmount (Data.Text.Read.double used to lose it to 0), so it
            -- is faithfully representable; the guard must not reject it.
            checkILCDExportable (nonFiniteDb 5.0e-324) `shouldSatisfy` isRight

isPrefixOfFp :: String -> FilePath -> Bool
isPrefixOfFp = isPrefixOf

-- | The @processes/@ entries of an 'ilcdFiles' listing, one per exported process.
processPaths :: [(FilePath, a)] -> [FilePath]
processPaths files = [p | (p, _) <- files, "processes/" `isPrefixOfFp` p]

-- | The @flows/@ entries of an 'ilcdFiles' listing, one per described flow.
flowPaths :: [(FilePath, a)] -> [FilePath]
flowPaths files = [p | (p, _) <- files, "flows/" `isPrefixOfFp` p]

-- ---------------------------------------------------------------------------
-- Multi-output fixture (two products sharing one activity UUID)
-- ---------------------------------------------------------------------------

-- | UUIDs of 'multiOutputDb', named so the dataset-UUID tests can address them.
moActU, moProdA, moProdB, moUnitU :: UUID
moActU = read "aaaaaaaa-0000-4000-8000-000000000001"
moProdA = read "aaaaaaaa-0000-4000-8000-0000000000a1"
moProdB = read "aaaaaaaa-0000-4000-8000-0000000000b2"
moUnitU = read "11111111-0000-4000-8000-000000000001"

{- | A database where one activity UUID exposes two reference products, the
shape an ES2/SimaPro multi-output activity takes internally, and the shape a
truncated SimaPro process name gives two unrelated blocks. Each product exports
as its own ILCD process dataset, under the UUID 'ilcdProcessUUID' derives for
its @(activity, product)@ pair.
-}
multiOutputDb :: SimpleDatabase
multiOutputDb =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ ((moActU, moProdA), prodAct "co-product A" moProdA)
                , ((moActU, moProdB), prodAct "co-product B" moProdB)
                ]
        , sdbTechFlows =
            M.fromList
                [ (moProdA, techFlow moProdA "product A")
                , (moProdB, techFlow moProdB "product B")
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = M.singleton moUnitU (Unit moUnitU "kg" "kg" "")
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    techFlow :: UUID -> Text -> TechnosphereFlow
    techFlow fid nm = TechnosphereFlow fid nm moUnitU M.empty CasAbsent Nothing
    prodAct :: Text -> UUID -> Activity
    prodAct nm prod =
        Activity
            nm
            []
            []
            M.empty
            M.empty
            "GLO"
            LocationDeclared
            "kg"
            (packExchanges [TechnosphereExchange prod 1.0 moUnitU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing])
            M.empty
            Nothing
            Nothing
            Nothing
            noDates
            noEdition
            noQualityRating

-- ---------------------------------------------------------------------------
-- Feature fixtures (single-output, exercising the recent ILCD writer fixes)
-- ---------------------------------------------------------------------------

{- | A name/comment carrying every XML-significant char plus non-ASCII text.
The literal entity references @&lt;@ and @&amp;@ are deliberate: the writer
escapes their @&@ to @&amp;@ (so @&lt;@ → @&amp;lt;@), and a decoder that resolves
@&amp;@ before @&lt;@ would corrupt them back to @<@/@&@. They guard that
asymmetry.
-}
specialText :: Text
specialText = "Name & <tag> \"q\" &lt; &amp; café ☕"

{- | UUIDs shared by the feature fixtures. Distinct constructors keep each flow
addressable; the reference product is deliberately the /third/ exchange so a
non-zero reference index has to survive the round-trip.
-}
fActU, fProdU, fEmitU, fResU, fUnitU :: UUID
fActU = read "bbbbbbbb-0000-4000-8000-000000000001"
fProdU = read "bbbbbbbb-0000-4000-8000-0000000000c1"
fEmitU = read "bbbbbbbb-0000-4000-8000-0000000000e1"
fResU = read "bbbbbbbb-0000-4000-8000-0000000000d1"
fUnitU = read "22222222-0000-4000-8000-000000000001"

fUnits :: M.Map UUID Unit
fUnits = M.singleton fUnitU (Unit fUnitU "kg" "kg" "")

fProduct :: TechnosphereFlow
fProduct = TechnosphereFlow fProdU "product P" fUnitU M.empty CasAbsent Nothing

fEmission :: BiosphereFlow
fEmission =
    BiosphereFlow fEmitU "Carbon dioxide" fUnitU M.empty CasAbsent Nothing $
        Just (Compartment Air (Just "high. pop."))

fResource :: BiosphereFlow
fResource =
    BiosphereFlow fResU "Iron ore" fUnitU M.empty CasAbsent Nothing $
        Just (Compartment NaturalResource (Just "in ground"))

{- | A one-activity database wrapping the given biosphere catalog and exchanges,
sharing one technosphere product flow and one unit. The activity name carries
'specialText' so XML-significant chars are exercised on every round-trip.
-}
oneActivityDb :: M.Map UUID BiosphereFlow -> [Exchange] -> SimpleDatabase
oneActivityDb bios exs =
    SimpleDatabase
        { sdbActivities = M.singleton (fActU, fProdU) act
        , sdbTechFlows = M.singleton fProdU fProduct
        , sdbBioFlows = bios
        , sdbWasteFlows = M.empty
        , sdbUnits = fUnits
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    act =
        Activity
            { activityName = specialText
            , activityDescription = []
            , activityDocumentation = []
            , activitySynonyms = M.empty
            , activityClassification = M.empty
            , activityLocation = "GLO"
            , activityLocationSource = LocationDeclared
            , activityUnit = "kg"
            , activityLines = packExchanges exs
            , activityParameters = M.empty
            , activityNativeType = Nothing
            , activityNativeId = Nothing
            , activityFormulaCheck = Nothing
            , activityDates = noDates
            , activityEdition = noEdition
            , activityQuality = noQualityRating
            }

{- | Two makers of product P at two places, and a consumer of it whose input
states no place: the reader links it to the first maker by name.
-}
twoMakersDb :: SimpleDatabase
twoMakersDb =
    (oneActivityDb M.empty [refProductEx])
        { sdbActivities =
            M.fromList
                [ ((makerAU, fProdU), maker "A maker" "FR")
                , ((makerBU, fProdU), maker "B maker" "DE")
                , ((userU, otherU), (maker "consumer" "FR"){activityLines = packExchanges [refProductEx{techFlowId = otherU}, refProductEx{techRole = Input, techAmount = 2}]})
                ]
        , sdbTechFlows = M.fromList [(fProdU, fProduct), (otherU, fProduct{tfId = otherU, tfName = "product O"})]
        }
  where
    maker :: Text -> Text -> Activity
    maker name place = case M.elems (sdbActivities (oneActivityDb M.empty [refProductEx])) of
        act : _ -> act{activityName = name, activityLocation = place}
        [] -> error "oneActivityDb holds one activity"

makerAU, makerBU, userU, otherU :: UUID
makerAU = read "bbbbbbbb-0000-4000-8000-0000000000a1"
makerBU = read "bbbbbbbb-0000-4000-8000-0000000000a2"
userU = read "bbbbbbbb-0000-4000-8000-0000000000a3"
otherU = read "bbbbbbbb-0000-4000-8000-0000000000c2"

-- | A life cycle model in which the first process given feeds the flow given to the second, its reference.
modelFeeding :: UUID -> UUID -> UUID -> BS.ByteString
modelFeeding supplier flow user =
    TE.encodeUtf8 $
        T.unlines
            [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
            , "<lifeCycleModelDataSet xmlns=\"http://eplca.jrc.ec.europa.eu/ILCD/LifeCycleModel/2017\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\" version=\"1.1\">"
            , "  <lifeCycleModelInformation>"
            , "    <dataSetInformation><common:UUID>cccccccc-0000-4000-8000-000000000001</common:UUID><name><baseName xml:lang=\"en\">B feeds the consumer</baseName></name></dataSetInformation>"
            , "    <quantitativeReference><referenceToReferenceProcess>1</referenceToReferenceProcess></quantitativeReference>"
            , "    <technology><processes>"
            , "      <processInstance dataSetInternalID=\"0\" multiplicationFactor=\"2\">"
            , "        <referenceToProcess refObjectId=\"" <> UUID.toText supplier <> "\" type=\"process data set\" version=\"01.00.000\"/>"
            , "        <connections><outputExchange flowUUID=\"" <> UUID.toText flow <> "\"><downstreamProcess flowUUID=\"" <> UUID.toText flow <> "\" id=\"1\"/></outputExchange></connections>"
            , "      </processInstance>"
            , "      <processInstance dataSetInternalID=\"1\" multiplicationFactor=\"1\">"
            , "        <referenceToProcess refObjectId=\"" <> UUID.toText user <> "\" type=\"process data set\" version=\"01.00.000\"/>"
            , "      </processInstance>"
            , "    </processes></technology>"
            , "  </lifeCycleModelInformation>"
            , "</lifeCycleModelDataSet>"
            ]

{- | A dairy kept whole, as a database read under @none@ holds it: 10 kg of
milk and 2 kg of cream at the shares given, from 5 kWh of electricity, with
3 kg of carbon dioxide; and a process buying 1 kg of the cream.
-}
dairyDb :: Double -> Double -> SimpleDatabase
dairyDb milk cream =
    (oneActivityDb (M.singleton fEmitU fEmission) [])
        { sdbActivities =
            M.fromList
                [ ((fActU, fProdU), dairy)
                , ((userU, otherU), (dairy{activityName = "yoghurt"}){activityLines = packExchanges [refProductEx{techFlowId = otherU}, refProductEx{techFlowId = creamU, techRole = Input}]})
                ]
        , sdbTechFlows = M.fromList [(fProdU, fProduct{tfName = "milk"}), (creamU, fProduct{tfId = creamU, tfName = "cream"}), (elecU, fProduct{tfId = elecU, tfName = "electricity"}), (otherU, fProduct{tfId = otherU, tfName = "yoghurt"})]
        }
  where
    dairy :: Activity
    dairy = case M.elems (sdbActivities (oneActivityDb M.empty [])) of
        act : _ ->
            act
                { activityName = "dairy"
                , activityLines =
                    packExchanges
                        [ refProductEx{techAmount = 10, techShare = shareOf milk}
                        , refProductEx{techFlowId = creamU, techAmount = 2, techRole = Coproduct, techShare = shareOf cream}
                        , refProductEx{techFlowId = elecU, techAmount = 5, techRole = Input}
                        , BiosphereExchange fEmitU 3 fUnitU Emission "" Nothing Nothing Nothing Nothing
                        ]
                }
        [] -> error "oneActivityDb holds one activity"

    shareOf :: Double -> Maybe ProductShare
    shareOf p = Just (ShareDeclared (DeclaredShare p Nothing Nothing))

creamU, elecU :: UUID
creamU = read "bbbbbbbb-0000-4000-8000-0000000000c3"
elecU = read "bbbbbbbb-0000-4000-8000-0000000000c4"

separatorU, gramU :: UUID
separatorU = read "bbbbbbbb-0000-4000-8000-0000000000a4"
gramU = read "22222222-0000-4000-8000-000000000002"

-- | The database with the lines of one activity changed.
withLines :: UUID -> ([Exchange] -> [Exchange]) -> SimpleDatabase -> SimpleDatabase
withLines actU change db = db{sdbActivities = M.mapWithKey (\(a, _) act -> if a == actU then act{activityLines = packExchanges (change (exchanges act))} else act) (sdbActivities db)}

isCoproductLine :: Exchange -> Bool
isCoproductLine = \case
    TechnosphereExchange{techRole = Coproduct} -> True
    TechnosphereExchange{} -> False
    BiosphereExchange{} -> False
    WasteExchange{} -> False

refProductEx :: Exchange
refProductEx = TechnosphereExchange fProdU 1.0 fUnitU ReferenceProduct Nothing ClaimByProduct "" Nothing Nothing Nothing M.empty noProperties Nothing Nothing

{- | The reference product sits at index 2, after an air emission with a
subcompartment and a natural-resource input. One exchange carries a non-empty
location and a comment of 'specialText', so location, names and comments are all
exercised together.
-}
richDb :: SimpleDatabase
richDb =
    oneActivityDb
        (M.fromList [(fEmitU, fEmission), (fResU, fResource)])
        [ BiosphereExchange fEmitU 2.0 fUnitU Emission "RER" (Just specialText) Nothing Nothing Nothing
        , BiosphereExchange fResU 3.0 fUnitU Resource "" Nothing Nothing Nothing Nothing
        , refProductEx
        ]

-- | One activity whose emission carries the comment given.
commentedDb :: Text -> SimpleDatabase
commentedDb c =
    oneActivityDb
        (M.singleton fEmitU fEmission)
        [BiosphereExchange fEmitU 2.0 fUnitU Emission "" (Just c) Nothing Nothing Nothing, refProductEx]

-- | A text of words, the length given.
longText :: Int -> Text
longText n = T.take n (T.replicate n "lorem ")

-- | Every line's comment of a database.
commentsOf :: SimpleDatabase -> [Text]
commentsOf db = [c | act <- M.elems (sdbActivities db), ex <- exchanges act, Just c <- [exchangeComment ex]]

-- | The database the files given read as.
parsedFrom :: [(FilePath, BS.ByteString)] -> IO SimpleDatabase
parsedFrom files = withSystemTempDirectory "ilcd-writer-spec" $ \dir -> do
    mapM_ (\(path, bytes) -> createDirectoryIfMissing True (takeDirectory (dir </> path)) >> BS.writeFile (dir </> path) bytes) files
    parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure

-- | The database with each of its activities typed an ILCD LCI result.
asLciResult :: SimpleDatabase -> SimpleDatabase
asLciResult db = db{sdbActivities = M.map (\a -> a{activityNativeType = Just (ILCDProcessType "LCI result")}) (sdbActivities db)}

{- | One activity with a single biosphere emission under the given medium.
A medium the ILCD classification has no place for ('Economic',
'InventoryIndicator', 'Social') is what 'checkILCDExportable' must reject; the
media the classification names pass, waste under "Final waste flows".
-}
bioMediumDb :: Medium -> SimpleDatabase
bioMediumDb medium =
    oneActivityDb
        (M.singleton fEmitU (fEmission{bfCompartment = Just (Compartment medium Nothing)}))
        [BiosphereExchange fEmitU 1.0 fUnitU Emission "" Nothing Nothing Nothing Nothing, refProductEx]

-- | An activity with no exchange marked as reference (preserve-no-reference path).
noRefDb :: SimpleDatabase
noRefDb =
    oneActivityDb
        (M.singleton fEmitU fEmission)
        [BiosphereExchange fEmitU 1.0 fUnitU Emission "" Nothing Nothing Nothing Nothing]

{- | One activity whose single biosphere amount is the given value. Used with a
non-finite or subnormal amount that 'checkILCDExportable' must reject because it
does not re-parse to itself through 'formatDouble'.
-}
nonFiniteDb :: Double -> SimpleDatabase
nonFiniteDb amt =
    oneActivityDb
        (M.singleton fEmitU fEmission)
        [BiosphereExchange fEmitU amt fUnitU Emission "" Nothing Nothing Nothing Nothing]
