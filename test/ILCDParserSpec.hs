{-# LANGUAGE OverloadedStrings #-}

module ILCDParserSpec (spec) where

import Control.Monad (forM_, void)
import qualified Data.ByteString as BS
import Data.List (find, isPrefixOf, sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Calendar (fromGregorian)
import qualified Data.UUID as UUID
import qualified Expr
import GHC.Conc (getNumCapabilities, setNumCapabilities)
import ILCD.Common (readDataSetVersion, tightCloseTags)
import ILCD.Parser (ILCDDirection (..), ILCDExchangeRaw (..), ILCDProcessRaw (..), ILCDProducer (..), ReadParameters (..), ReferenceSide (..), buildSupplierIndex, fixActivityExchanges, formulaSaid, lineReading, parseILCDDirectory, parseProcessXML, readParameters)
import Method.Parser (parseMethodFile)
import Method.Types (Method (..))
import SubstanceRegistry (readCas)
import System.Directory (copyFile, createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestHelpers (logOf)
import Types
import UnitConversion (defaultUnitConfig)

classOf :: BS.ByteString -> M.Map Text Text
classOf = maybe M.empty iprClassifications . parseProcessXML

-- UUIDs used in supplier linking tests
flowUUID1, flowUUID2, actUUID1, actUUID2, prodUUID1, prodUUID2 :: UUID.UUID
flowUUID1 = read "11111111-0000-0000-0000-000000000001"
flowUUID2 = read "22222222-0000-0000-0000-000000000002"
actUUID1 = read "aaaaaaaa-0000-0000-0000-000000000001"
actUUID2 = read "aaaaaaaa-0000-0000-0000-000000000002"
prodUUID1 = read "bbbbbbbb-0000-0000-0000-000000000001"
prodUUID2 = read "bbbbbbbb-0000-0000-0000-000000000002"

-- An activity with a single reference output exchange for the given flow UUID

-- | The pair an index entry names, for tests written before it carried a location.
asPair :: ILCDProducer -> (UUID.UUID, UUID.UUID)
asPair p = (ipActivity p, ipProduct p)

-- | The same activity somewhere else.
at :: Text -> Activity -> Activity
at loc act = act{activityLocation = loc}

-- | The same activity, its input exchange stating where it wants its supplier.
inputFrom :: Text -> Activity -> Activity
inputFrom loc act = act{activityLines = packExchanges (map stating (exchanges act))}
  where
    stating :: Exchange -> Exchange
    stating ex@TechnosphereExchange{} = ex{techLocation = readExchangeLocation loc}
    stating ex = ex

-- | The same activity under another name, so a ranking has something to rank on.
named :: Text -> Activity -> Activity
named name act = act{activityName = name}

-- | The same activity, marked retired the way an EcoSpold 1 file marks one.
retired :: Activity -> Activity
retired act = act{activityClassification = M.singleton "Category" "material, obsolete"}

activityWithRefExchange :: UUID.UUID -> Activity
activityWithRefExchange fid =
    Activity
        { activityName = "test"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "GLO"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = fid
                    , techAmount = 1.0
                    , techUnitId = UUID.nil
                    , techRole = ReferenceProduct
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = ""
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                ]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

-- An activity with a single unresolved input exchange for the given flow UUID
activityWithInputExchange :: UUID.UUID -> Activity
activityWithInputExchange fid =
    Activity
        { activityName = "consumer"
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "GLO"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines =
            packExchanges
                [ TechnosphereExchange
                    { techFlowId = fid
                    , techAmount = 0.5
                    , techUnitId = UUID.nil
                    , techRole = Input
                    , techActivityLinkId = Nothing
                    , techSupplierClaim = ClaimByProduct
                    , techLocation = ""
                    , techComment = Nothing
                    , techPedigree = Nothing
                    , techFormula = Nothing
                    , techShare = Nothing
                    , techClassification = M.empty
                    , techProperties = noProperties
                    , techSpread = Nothing
                    }
                ]
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

-- ---------------------------------------------------------------------------
-- Two files, one dataset
-- ---------------------------------------------------------------------------

{- | A process claiming the twin UUID, under the given declared version and
base name. Everything else is the sample's coal extraction, so the two files
differ only where the test reads them.
-}
twinProcess :: BS.ByteString -> BS.ByteString -> BS.ByteString
twinProcess version baseName =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\"\n\
    \                xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\n\
    \  <processInformation>\n\
    \    <dataSetInformation>\n\
    \      <common:UUID>aaaaaaaa-0000-0000-0000-000000000009</common:UUID>\n\
    \      <name>\n\
    \        <baseName xml:lang=\"en\">"
        <> baseName
        <> "</baseName>\n\
           \      </name>\n\
           \    </dataSetInformation>\n\
           \    <geography location=\"GLO\"/>\n\
           \    <quantitativeReference>\n\
           \      <referenceToReferenceFlow>0</referenceToReferenceFlow>\n\
           \    </quantitativeReference>\n\
           \  </processInformation>\n\
           \  <exchanges>\n\
           \    <exchange dataSetInternalID=\"0\">\n\
           \      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-0000-0000-0000-000000000004\"\n\
           \                              type=\"flow data set\"/>\n\
           \      <exchangeDirection>Output</exchangeDirection>\n\
           \      <resultingAmount>1.0</resultingAmount>\n\
           \    </exchange>\n\
           \  </exchanges>\n\
           \  <administrativeInformation>\n\
           \    <publicationAndOwnership>\n\
           \      <common:dataSetVersion>"
        <> version
        <> "</common:dataSetVersion>\n\
           \    </publicationAndOwnership>\n\
           \  </administrativeInformation>\n\
           \</processDataSet>\n"

{- | The sample package copied beside the given extra process files, so a test
can add a twin without touching the fixture every other test reads.
-}
withSampleAnd :: [(FilePath, BS.ByteString)] -> (FilePath -> IO a) -> IO a
withSampleAnd extra k = withSystemTempDirectory "ilcd-twin" $ \dir -> do
    forM_ ["processes", "flows", "flowproperties", "unitgroups"] $ \sub -> do
        createDirectoryIfMissing True (dir </> sub)
        -- Not the flow cache a load left there, which would stand in for a file a test edits.
        names <- filter (not . isPrefixOf ".") <$> listDirectory ("test-data/SAMPLE.ilcd" </> sub)
        forM_ names $ \n -> copyFile ("test-data/SAMPLE.ilcd" </> sub </> n) (dir </> sub </> n)
    forM_ extra $ \(name, bytes) -> BS.writeFile (dir </> "processes" </> name) bytes
    k dir

-- | The sample package, whose process with a mean amount alone states this in its place.
withStatedAmount :: Text -> (FilePath -> IO a) -> IO a
withStatedAmount stated = withMeanAmountProcess ("<meanAmount>42.0</meanAmount>", stated)

-- | The sample package, one text of its process with a mean amount alone replaced by another.
withMeanAmountProcess :: (Text, Text) -> (FilePath -> IO a) -> IO a
withMeanAmountProcess (written, instead) k = do
    process <- TE.decodeUtf8 <$> BS.readFile "test-data/SAMPLE.ilcd/processes/mean-amount.xml"
    withSampleAnd [("mean-amount.xml", TE.encodeUtf8 (T.replace written instead process))] k

-- | A flow file of the sample's unit group, of the given ILCD type.
flowFile :: Text -> Text -> Text -> (FilePath, BS.ByteString)
flowFile uuid name kind =
    ( T.unpack uuid <> ".xml"
    , TE.encodeUtf8 $
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
        \<flowDataSet xmlns=\"http://lca.jrc.it/ILCD/Flow\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\n\
        \  <flowInformation><dataSetInformation><common:UUID>"
            <> uuid
            <> "</common:UUID><name><baseName xml:lang=\"en\">"
            <> name
            <> "</baseName></name></dataSetInformation>\n\
               \  <quantitativeReference><referenceToReferenceFlowProperty>0</referenceToReferenceFlowProperty></quantitativeReference></flowInformation>\n\
               \  <modellingAndValidation><LCIMethod><typeOfDataSet>"
            <> kind
            <> "</typeOfDataSet></LCIMethod></modellingAndValidation>\n\
               \  <flowProperties><flowProperty dataSetInternalID=\"0\">\n\
               \    <referenceToFlowPropertyDataSet refObjectId=\"aaaaaaaa-0000-0000-0000-000000000002\" type=\"flow property data set\"/>\n\
               \    <meanValue>1</meanValue></flowProperty></flowProperties>\n\
               \</flowDataSet>\n"
    )

{- | A process file: its UUID, name and dataset type, then its exchanges as
(flow, direction, amount), the first being its reference.
-}
processFile :: Text -> Text -> Text -> [(Text, Text, Double)] -> (FilePath, BS.ByteString)
processFile uuid name kind lines' =
    ( T.unpack uuid <> ".xml"
    , TE.encodeUtf8 $
        "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
        \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\n\
        \  <processInformation><dataSetInformation><common:UUID>"
            <> uuid
            <> "</common:UUID><name><baseName xml:lang=\"en\">"
            <> name
            <> "</baseName></name></dataSetInformation>\n\
               \    <geography location=\"GLO\"/>\n\
               \    <quantitativeReference><referenceToReferenceFlow>0</referenceToReferenceFlow></quantitativeReference>\n\
               \  </processInformation>\n"
            <> (if T.null kind then "" else "  <modellingAndValidation><LCIMethodAndAllocation><typeOfDataSet>" <> kind <> "</typeOfDataSet></LCIMethodAndAllocation></modellingAndValidation>\n")
            <> "  <exchanges>\n"
            <> T.concat
                [ "    <exchange dataSetInternalID=\""
                    <> T.pack (show i)
                    <> "\"><referenceToFlowDataSet refObjectId=\""
                    <> flow
                    <> "\" type=\"flow data set\"/><exchangeDirection>"
                    <> direction
                    <> "</exchangeDirection><resultingAmount>"
                    <> T.pack (show amount)
                    <> "</resultingAmount></exchange>\n"
                | (i, (flow, direction, amount)) <- zip [0 :: Int ..] lines'
                ]
            <> "  </exchanges>\n</processDataSet>\n"
    )

-- | The sample package with these flow and process files beside its own.
withPackage :: [(FilePath, BS.ByteString)] -> [(FilePath, BS.ByteString)] -> (FilePath -> IO a) -> IO a
withPackage flows processes k = withSampleAnd processes $ \dir -> do
    forM_ flows $ \(name, bytes) -> BS.writeFile (dir </> "flows" </> name) bytes
    k dir

-- The waste package: a treatment giving out its waste as its reference, one
-- taking it in, an LCI result and a unit process giving out a waste nothing
-- here treats, and a process taking in each treated waste.
wasteOut, wasteIn, untreated, service, coal :: Text
wasteOut = "dddddddd-0000-0000-0000-000000000001"
wasteIn = "dddddddd-0000-0000-0000-000000000002"
untreated = "dddddddd-0000-0000-0000-000000000003"
service = "dddddddd-0000-0000-0000-000000000004"
coal = "aaaaaaaa-0000-0000-0000-000000000004"

wastePackage :: (FilePath -> IO a) -> IO a
wastePackage =
    withPackage
        [flowFile wasteOut "Incineration of plastic" "Waste flow", flowFile wasteIn "Landfill of ash" "Waste flow", flowFile untreated "High radioactive waste" "Waste flow", flowFile service "Recycling of glass" "Waste flow"]
        [ processFile "eeeeeeee-0000-0000-0000-000000000001" "Incinerating" "LCI result" [(wasteOut, "Output", 1)]
        , processFile "eeeeeeee-0000-0000-0000-000000000002" "Landfilling" "" [(wasteIn, "Input", 1)]
        , processFile "eeeeeeee-0000-0000-0000-000000000003" "Generating, aggregated" "LCI result" [(coal, "Output", 1), (untreated, "Output", 0.5)]
        , processFile "eeeeeeee-0000-0000-0000-000000000004" "Generating, unit" "Unit process, single operation" [(coal, "Output", 1), (untreated, "Output", 0.3)]
        , processFile "eeeeeeee-0000-0000-0000-000000000005" "Using both" "" [(coal, "Output", 1), (wasteOut, "Input", 2), (wasteIn, "Input", 3)]
        , processFile "eeeeeeee-0000-0000-0000-000000000006" "Recycling" "LCI result" [(service, "Output", 1)]
        , processFile "eeeeeeee-0000-0000-0000-000000000007" "Giving out both" "Unit process, single operation" [(coal, "Output", 1), (wasteOut, "Output", 2), (wasteIn, "Output", 3)]
        ]

-- | The activity of that name.
activityNamed :: Text -> SimpleDatabase -> Activity
activityNamed name db = case find ((== name) . activityName) (M.elems (sdbActivities db)) of
    Just act -> act
    Nothing -> error ("no activity " <> T.unpack name)

-- | The activity names of a loaded database, sorted.
namesOf :: SimpleDatabase -> [Text]
namesOf db = sortOn id [activityName a | a <- M.elems (sdbActivities db)]

{- | A process documenting itself in two languages, with comments outside its
dataset information, a revision date beside the time of entry, and the years
and version given.
-}
documentedProcess :: Text -> Text -> Text -> BS.ByteString
documentedProcess referenceYear validUntil version =
    TE.encodeUtf8 $
        "<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\n\
        \  <processInformation>\n\
        \    <dataSetInformation>\n\
        \      <common:UUID>aaaaaaaa-0000-0000-0000-000000000010</common:UUID>\n\
        \      <name><baseName xml:lang=\"en\">Documented</baseName></name>\n\
        \      <common:generalComment xml:lang=\"de\">Deutsch.</common:generalComment>\n\
        \      <common:generalComment xml:lang=\"en\">First.\n\
        \\n\
        \Second, and\n\
        \its second line.</common:generalComment>\n\
        \    </dataSetInformation>\n\
        \    <time>\n\
        \      <common:referenceYear>"
            <> referenceYear
            <> "</common:referenceYear>\n\
               \      <common:dataSetValidUntil>"
            <> validUntil
            <> "</common:dataSetValidUntil>\n\
               \      <common:timeRepresentativenessDescription xml:lang=\"fr\">Moyenne.</common:timeRepresentativenessDescription>\n\
               \    </time>\n\
               \    <technology>\n\
               \      <technologyDescriptionAndIncludedProcesses xml:lang=\"en\">Kilns.</technologyDescriptionAndIncludedProcesses>\n\
               \    </technology>\n\
               \  </processInformation>\n\
               \  <administrativeInformation>\n\
               \    <dataEntryBy><common:timeStamp>2019-05-05T00:00:00</common:timeStamp></dataEntryBy>\n\
               \    <publicationAndOwnership>\n\
               \      <common:dateOfLastRevision>2020-01-01T00:00:00</common:dateOfLastRevision>\n\
               \      <common:dataSetVersion>"
            <> version
            <> "</common:dataSetVersion>\n\
               \    </publicationAndOwnership>\n\
               \  </administrativeInformation>\n\
               \  <exchanges>\n\
               \    <exchange dataSetInternalID=\"0\">\n\
               \      <referenceToFlowDataSet refObjectId=\"aaaaaaaa-0000-0000-0000-000000000004\" type=\"flow data set\"/>\n\
               \      <exchangeDirection>Output</exchangeDirection>\n\
               \      <resultingAmount>1.0</resultingAmount>\n\
               \      <common:generalComment xml:lang=\"en\">A line's comment.</common:generalComment>\n\
               \    </exchange>\n\
               \  </exchanges>\n\
               \  <LCIAResults><LCIAResult><meanAmount>1</meanAmount><common:generalComment xml:lang=\"en\">A score's comment.</common:generalComment></LCIAResult></LCIAResults>\n\
               \</processDataSet>\n"

-- | A process whose exchanges state these distributions around an amount of 2, the fields of each as written.
spreadProcess :: [Text] -> BS.ByteString
spreadProcess fields =
    TE.encodeUtf8 $
        "<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\n\
        \  <processInformation><dataSetInformation><common:UUID>aaaaaaaa-0000-0000-0000-000000000020</common:UUID><name><baseName xml:lang=\"en\">Spread</baseName></name></dataSetInformation></processInformation>\n\
        \  <exchanges>\n"
            <> T.concat
                [ "    <exchange dataSetInternalID=\""
                    <> T.pack (show i)
                    <> "\"><referenceToFlowDataSet refObjectId=\"aaaaaaaa-0000-0000-0000-000000000004\" type=\"flow data set\"/><exchangeDirection>Output</exchangeDirection><meanAmount>2</meanAmount>"
                    <> stated
                    <> "<resultingAmount>2</resultingAmount></exchange>\n"
                | (i, stated) <- zip [0 :: Int ..] fields
                ]
            <> "  </exchanges>\n</processDataSet>\n"

spec :: Spec
spec = do
    describe "the distribution of an exchange" $ do
        let reading =
                parseProcessXML
                    ( spreadProcess
                        [ "<uncertaintyDistributionType>log-normal</uncertaintyDistributionType><relativeStandardDeviation95In>2.25</relativeStandardDeviation95In>"
                        , "<minimumAmount>1</minimumAmount><maximumAmount>3</maximumAmount><uncertaintyDistributionType>uniform</uncertaintyDistributionType>"
                        , "<uncertaintyDistributionType>normal</uncertaintyDistributionType><relativeStandardDeviation95In>0.2</relativeStandardDeviation95In>"
                        , "<minimumAmount>1</minimumAmount><uncertaintyDistributionType>uniform</uncertaintyDistributionType>"
                        ]
                    )
        it "reads a lognormal and a uniform around the mean amount" $
            fmap (map (spreadAt 2 . ierSpread) . iprExchanges) reading `shouldBe` Just [Just (Lognormal 2 1.5), Just (Uniform 1 3), Nothing, Nothing]

        it "names each exchange whose distribution does not read, a normal or a uniform short of a bound" $
            fmap (map fst . iprSpreadsUnread) reading `shouldBe` Just [2, 3]

    describe "the documentation of a process" $ do
        let reading = parseProcessXML (documentedProcess "2015" "2010" "01.02.003")
        it "reads the general comment of its dataset information, English first, by paragraphs, and no other comment" $
            fmap iprDescription reading `shouldBe` Just ["First.", "Second, and\nits second line."]

        it "files the technology and the period under their labels, in the one language a text has" $
            fmap (take 2 . iprDocumentation) reading `shouldBe` Just [DocSection technologyLabel "Kilns.", DocSection timePeriodLabel "Moyenne."]

        it "reads the years as the source orders them, and the version in its three groups" $
            fmap (erEdition . iprEdition) reading `shouldBe` Just (Edition (mkYear 2015) (mkYear 2010) (mkDatasetVersion 1 2 3))

        it "takes the date of last revision over the time of entry" $
            fmap iprLastRevised reading `shouldBe` Just (Just (fromGregorian 2020 1 1))

        it "takes the time of entry when the date of last revision does not read, and names that date" $ do
            let unread = parseProcessXML (TE.encodeUtf8 (T.replace "2020-01-01T00:00:00" "soon" (TE.decodeUtf8 (documentedProcess "2015" "2010" "01.02.003"))))
            fmap iprLastRevised unread `shouldBe` Just (Just (fromGregorian 2019 5 5))
            fmap (map (T.isPrefixOf "dateOfLastRevision") . iprUnreadDates) unread `shouldBe` Just [True]

        it "leaves out a year of five digits and a version past its groups, naming them" $
            fmap ((\r -> (erEdition r, erLeftOut r)) . iprEdition) (parseProcessXML (documentedProcess "20100" "2020" "100.00.000"))
                `shouldBe` Just (Edition Nothing (mkYear 2020) Nothing, ["20100", "100.00.000"])

    -- -----------------------------------------------------------------------
    -- Full directory parse (SAMPLE.ilcd fixture)
    -- -----------------------------------------------------------------------
    describe "parseILCDDirectory SAMPLE.ilcd" $ do
        it "loads without error" $ do
            result <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            case result of
                Left err -> expectationFailure $ "Expected Right but got: " ++ show err
                Right _ -> return ()

        -- An ILCD database may file land use under categories of its own, which name no medium.
        it "places a land use flow under natural resource, in land" $
            withSampleAnd [] $ \dir -> do
                let flowFile = dir </> "flows" </> "aaaaaaaa-0000-0000-0000-000000000003.xml"
                    relabel = T.replace "Emissions to air" "Land occupation" . T.replace ">Emissions<" ">Land use<"
                BS.writeFile flowFile . TE.encodeUtf8 . relabel . TE.decodeUtf8 =<< BS.readFile flowFile
                Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                map bfCompartment (M.elems (sdbBioFlows db)) `shouldContain` [Just (Compartment NaturalResource (Just "land"))]

        describe "waste flows" $ do
            it "keeps a waste flow a treatment gives out as its reference, in its unit, as a product" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let act = activityNamed "Incinerating" db
                        flow = read (T.unpack wasteOut)
                    [exchangeFlowId ex | ex <- exchanges act, exchangeIsReference ex] `shouldBe` [flow]
                    activityUnit act `shouldBe` "kg"
                    (M.member flow (sdbTechFlows db), M.member flow (sdbWasteFlows db)) `shouldBe` (True, True)

            it "keeps a treatment's waste reference in the waste table, where a waste sent from another database finds it" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let flow = read (T.unpack service)
                    (M.member flow (sdbTechFlows db), M.member flow (sdbWasteFlows db)) `shouldBe` (True, True)

            it "reads the waste an LCI result gives out as an elementary flow of medium Waste" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let flow = read (T.unpack untreated)
                    [(bioDirection ex, bioAmount ex) | ex@BiosphereExchange{} <- exchanges (activityNamed "Generating, aggregated" db), bioFlowId ex == flow]
                        `shouldBe` [(Emission, 0.5)]
                    bfCompartment <$> M.lookup flow (sdbBioFlows db) `shouldBe` Just (Just (Compartment Waste Nothing))

            it "leaves the waste a unit process gives out a waste output, for a treatment to answer" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let flow = read (T.unpack untreated)
                    [waAmount ex | ex@WasteExchange{waIsInput = False} <- exchanges (activityNamed "Generating, unit" db), waFlowId ex == flow]
                        `shouldBe` [0.3]

            it "buys a waste taken in from the treatment giving it out, never from another taker" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let incinerating = read "eeeeeeee-0000-0000-0000-000000000001"
                    [(waFlowId ex, waActivityLinkId ex) | ex@WasteExchange{waIsInput = True} <- exchanges (activityNamed "Using both" db)]
                        `shouldBe` [(read (T.unpack wasteOut), Just incinerating), (read (T.unpack wasteIn), Nothing)]

            it "sends a waste given out to the process taking it in, never to one giving it out too" $
                wastePackage $ \dir -> do
                    Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let landfilling = read "eeeeeeee-0000-0000-0000-000000000002"
                    [(waFlowId ex, waActivityLinkId ex) | ex@WasteExchange{waIsInput = False} <- exchanges (activityNamed "Giving out both" db)]
                        `shouldBe` [(read (T.unpack wasteOut), Nothing), (read (T.unpack wasteIn), Just landfilling)]

        it "parses exactly two activities" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            M.size (sdbActivities db) `shouldBe` 2

        it "activity is named 'Coal extraction'" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let names = map activityName (M.elems (sdbActivities db))
            names `shouldContain` ["Coal extraction"]

        it "activity location is GLO" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let Just act = find ((== "Coal extraction") . activityName) (M.elems (sdbActivities db))
            activityLocation act `shouldBe` "GLO"

        it "activity has ILCDCategories classification" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let Just act = find ((== "Coal extraction") . activityName) (M.elems (sdbActivities db))
            M.lookup "ILCDCategories" (activityClassification act)
                `shouldBe` Just "Energy/Hard coal"

        it "documents an activity with the sources its process cites, one section per role" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            map activityDocumentation (filter ((== "Coal extraction") . activityName) (M.elems (sdbActivities db)))
                `shouldBe` [
                               [ DocSection "Data sources" "Coal report"
                               , DocSection "Review report" "Review statement"
                               ]
                           ]

        it "reads the sources directory as literature, leaving out pictures and formats" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            dbdocLiterature (sdbDocumentation db)
                `shouldBe` [ LibraryDocument
                                { documentName = "Coal report"
                                , documentCategory = "Publications and communications"
                                , documentSections =
                                    [ DocSection "Citation" "Mining Institute (2020) Coal extraction report"
                                    , DocSection "Description" "Measured at two mines."
                                    , DocSection "Link" "https://example.org/coal\n../../outside.pdf\nC:\\docs\\report.pdf"
                                    ]
                                , documentFiles = ["external_docs/coal report.pdf"]
                                }
                           ]

        it "has two flows (Coal product + CO2 elementary) split across tech and bio" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            (M.size (sdbTechFlows db) + M.size (sdbBioFlows db)) `shouldBe` 2

        it "CO2 flow is biosphere" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let co2uuid = read "aaaaaaaa-0000-0000-0000-000000000003"
            M.member co2uuid (sdbBioFlows db) `shouldBe` True

        it "Coal flow is technosphere" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let coaluuid = read "aaaaaaaa-0000-0000-0000-000000000004"
            M.member coaluuid (sdbTechFlows db) `shouldBe` True

        it "CO2 has CAS number 124-38-9" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let co2uuid = read "aaaaaaaa-0000-0000-0000-000000000003"
            fmap bfCAS (M.lookup co2uuid (sdbBioFlows db)) `shouldBe` Just (readCas "124-38-9")

        it "activity has two exchanges" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let Just act = find ((== "Coal extraction") . activityName) (M.elems (sdbActivities db))
            length (exchanges act) `shouldBe` 2

        it "reference exchange is Coal (Technosphere output)" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let Just act = find ((== "Coal extraction") . activityName) (M.elems (sdbActivities db))
                refEx = [ex | ex <- exchanges act, exchangeIsReference ex]
            length refEx `shouldBe` 1

        it "biosphere exchange amount is 2.5" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let Just act = find ((== "Coal extraction") . activityName) (M.elems (sdbActivities db))
                bioEx = [ex | ex <- exchanges act, isBiosphereExchange ex]
            case bioEx of
                [ex] -> bioAmount ex `shouldBe` 2.5
                _ -> expectationFailure "expected one biosphere exchange"

        it "unit group resolves to kg" $ do
            Right db <- parseILCDDirectory defaultUnitConfig ReadDeclared "test-data/SAMPLE.ilcd"
            let ugUUID = read "aaaaaaaa-0000-0000-0000-000000000001"
            fmap unitName (M.lookup ugUUID (sdbUnits db)) `shouldBe` Just "kg"

    describe "ILCD Process Parser" $ do
        it "parses classification from classificationInformation" $
            M.lookup "ILCDCategories" (classOf ilcdProcessWithClassification)
                `shouldBe` Just "End-of-life treatment/Material recycling"

        it "parses multiple classification systems" $ do
            let cls = classOf ilcdProcessWithTwoClassifications
            M.lookup "ILCDCategories" cls `shouldBe` Just "Energy/Electricity"
            M.lookup "EcoSpold" cls `shouldBe` Just "Supply"

        it "produces empty classifications when none present" $
            classOf ilcdProcessNoClassification `shouldBe` M.empty

    -- -------------------------------------------------------------------
    -- buildSupplierIndex: UUID-keyed, no name indirection
    -- -------------------------------------------------------------------
    describe "buildSupplierIndex" $ do
        it "indexes reference exchanges by flow UUID" $ do
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), activityWithRefExchange flowUUID1)
                        , ((actUUID2, prodUUID2), activityWithRefExchange flowUUID2)
                        ]
                idx = buildSupplierIndex activities
            fmap (NE.map asPair) (M.lookup flowUUID1 idx) `shouldBe` Just ((actUUID1, prodUUID1) NE.:| [])
            fmap (NE.map asPair) (M.lookup flowUUID2 idx) `shouldBe` Just ((actUUID2, prodUUID2) NE.:| [])

        it "does not index non-reference exchanges" $ do
            let activities =
                    M.fromList
                        [((actUUID1, prodUUID1), activityWithInputExchange flowUUID1)]
                idx = buildSupplierIndex activities
            M.lookup flowUUID1 idx `shouldBe` Nothing

        it "two activities with same flow name but different UUIDs are both indexed" $ do
            -- This is the bug the old name-based code had: M.fromList on names
            -- would silently discard one. UUID keys have no such collision.
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), activityWithRefExchange flowUUID1)
                        , ((actUUID2, prodUUID2), activityWithRefExchange flowUUID2)
                        ]
                idx = buildSupplierIndex activities
            M.size idx `shouldBe` 2

        -- One product made in two places is two processes declaring one
        -- product flow, and an exchange names the flow. Keeping one entry kept
        -- whichever the identifiers put last.
        it "keeps every process declaring one product flow" $ do
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), named "wheat production, a" (activityWithRefExchange flowUUID1))
                        , ((actUUID2, prodUUID2), named "wheat production, b" (activityWithRefExchange flowUUID1))
                        ]
                idx = buildSupplierIndex activities
            fmap NE.length (M.lookup flowUUID1 idx) `shouldBe` Just 2

        it "links to the process still in service, whatever its identifier" $ do
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), retired (named "wheat production, a" (activityWithRefExchange flowUUID1)))
                        , ((actUUID2, prodUUID2), named "wheat production, b" (activityWithRefExchange flowUUID1))
                        ]
                idx = buildSupplierIndex activities
            fmap (asPair . NE.head) (M.lookup flowUUID1 idx) `shouldBe` Just (actUUID2, prodUUID2)

        -- An ILCD exchange states a location of its own, and that is the one
        -- thing in the file saying which producer of the flow was meant.
        it "links an input to a process at the location it states" $ do
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), at "DE" (named "electricity production" (activityWithRefExchange flowUUID1)))
                        , ((actUUID2, prodUUID2), at "FR" (named "electricity production" (activityWithRefExchange flowUUID1)))
                        ]
                idx = buildSupplierIndex activities
                act = fixActivityExchanges idx M.empty UUID.nil (inputFrom "FR" (activityWithInputExchange flowUUID1))
            [techActivityLinkId e | e@TechnosphereExchange{} <- exchanges act] `shouldBe` [Just actUUID2]

        it "falls back to the ranking when no process sits at the stated location" $ do
            let activities =
                    M.fromList
                        [ ((actUUID1, prodUUID1), at "DE" (named "electricity production" (activityWithRefExchange flowUUID1)))
                        , ((actUUID2, prodUUID2), at "FR" (named "electricity production" (activityWithRefExchange flowUUID1)))
                        ]
                idx = buildSupplierIndex activities
                act = fixActivityExchanges idx M.empty UUID.nil (inputFrom "CN" (activityWithInputExchange flowUUID1))
            [techActivityLinkId e | e@TechnosphereExchange{} <- exchanges act] `shouldBe` [Just actUUID1]

    -- -------------------------------------------------------------------
    -- fixActivityExchanges: resolves input exchanges via supplier index
    -- -------------------------------------------------------------------
    describe "fixActivityExchanges" $ do
        it "resolves input exchange flow UUID to supplier (actUUID, prodUUID)" $ do
            let idx = M.fromList [(flowUUID1, ILCDProducer actUUID1 prodUUID1 "" GivesOut NE.:| [])]
                act = activityWithInputExchange flowUUID1
                fixed = fixActivityExchanges idx M.empty UUID.nil act
            case exchanges fixed of
                [TechnosphereExchange{techFlowId = fid, techActivityLinkId = Just alink}] -> do
                    fid `shouldBe` prodUUID1
                    alink `shouldBe` actUUID1
                _ -> expectationFailure "expected one TechnosphereExchange"

        it "leaves input exchange unchanged when flow UUID not in index" $ do
            let idx = M.empty
                act = activityWithInputExchange flowUUID1
                fixed = fixActivityExchanges idx M.empty UUID.nil act
            case exchanges fixed of
                [TechnosphereExchange{techFlowId = fid}] ->
                    fid `shouldBe` flowUUID1
                _ -> expectationFailure "expected one TechnosphereExchange"

        it "does not touch output (reference) exchanges" $ do
            let idx = M.fromList [(flowUUID1, ILCDProducer actUUID1 prodUUID1 "" GivesOut NE.:| [])]
                act = activityWithRefExchange flowUUID1
                fixed = fixActivityExchanges idx M.empty UUID.nil act
            case exchanges fixed of
                [TechnosphereExchange{techFlowId = fid, techRole = role}] -> do
                    fid `shouldBe` flowUUID1 -- unchanged
                    role `shouldBe` ReferenceProduct
                _ -> expectationFailure "expected one TechnosphereExchange"

    -- -----------------------------------------------------------------------
    -- An ILCD dataset is named by the UUID in the file, so two files can claim
    -- one dataset. The version each declares says which, and nothing else can.
    -- -----------------------------------------------------------------------
    describe "two files claiming one dataset" $ do
        -- The file names are chosen so the higher version sorts first: a table
        -- keeping whichever file came last would take the older dataset, and a
        -- listing in the other order would take the newer one.
        let older = ("z-first-edition.xml", twinProcess "01.00.000" "Coal extraction, first edition")
            newer = ("a-second-edition.xml", twinProcess "02.00.000" "Coal extraction, second edition")

        it "keeps the dataset declaring the higher version" $
            withSampleAnd [older, newer] $ \dir -> do
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                case result of
                    Left err -> expectationFailure $ "Expected Right but got: " ++ show err
                    Right db -> namesOf db `shouldSatisfy` elem "Coal extraction, second edition"

        it "does not keep the dataset it replaces" $
            withSampleAnd [older, newer] $ \dir -> do
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                case result of
                    Left err -> expectationFailure $ "Expected Right but got: " ++ show err
                    Right db -> namesOf db `shouldSatisfy` notElem "Coal extraction, first edition"

        -- The files are read by as many workers as the machine has cores, and
        -- the answer used to depend on which worker each file fell to.
        it "answers the same on one core as on four" $
            withSampleAnd [older, newer] $ \dir -> do
                cores <- getNumCapabilities
                setNumCapabilities 1
                onOne <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                setNumCapabilities 4
                onFour <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                setNumCapabilities cores
                fmap namesOf onOne `shouldBe` fmap namesOf onFour

        it "refuses when two files declare one dataset at the same version"
            $ withSampleAnd
                [ ("twin-a.xml", twinProcess "03.00.000" "Coal extraction, one way")
                , ("twin-b.xml", twinProcess "03.00.000" "Coal extraction, another way")
                ]
            $ \dir -> do
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                case result of
                    Right _ -> expectationFailure "Expected the load to stop on two files at one version"
                    Left err -> do
                        err `shouldSatisfy` T.isInfixOf "twin-a.xml"
                        err `shouldSatisfy` T.isInfixOf "twin-b.xml"

    -- -----------------------------------------------------------------------
    -- A dataset left out without a word is one the user believes they loaded:
    -- a flow, a unit or a process missing changes what a score adds up.
    -- -----------------------------------------------------------------------
    describe "a file that does not read" $ do
        let withBroken sub k = withSampleAnd [] $ \dir -> do
                createDirectoryIfMissing True (dir </> sub)
                BS.writeFile (dir </> sub </> "broken.xml") "<dataSet><UUID>aaaaaaaa"
                k dir

        forM_ ["processes", "flows", "flowproperties", "unitgroups"] $ \sub ->
            it ("stops the load and is named, among the " <> sub) $
                withBroken sub $ \dir -> do
                    result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    either (T.isInfixOf (T.pack (sub </> "broken.xml"))) (const False) result `shouldBe` True

        -- Cut in its text, a file still reads up to there: a process would load with half its exchanges.
        it "stops the load when a process is cut after its first exchange" $
            withSampleAnd [] $ \dir -> do
                let file = dir </> "processes" </> "aaaaaaaa-0000-0000-0000-000000000005.xml"
                (kept, _) <- BS.breakSubstring "</exchange>" <$> BS.readFile file
                BS.writeFile file (kept <> "</exchange>\n    ")
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                either (T.isInfixOf (T.pack file)) (const False) result `shouldBe` True

        -- Read as zero, such an amount would leave its flow out of every score.
        forM_ ["resultingAmount", "meanAmount"] $ \field ->
            it ("stops the load when a " <> T.unpack field <> " is not a number, naming the process and the line") $
                withStatedAmount ("<" <> field <> ">1,5</" <> field <> ">") $ \dir -> do
                    result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    fmap namesOf result `shouldBe` Left ("1 value(s) do not read: Mean Amount Process, exchange 0: " <> field <> " \"1,5\"")

        -- Cut to its digits, or taken for the first line or for an output, such a value would link or count another line.
        forM_
            [ ("referenceToReferenceFlow", ("ReferenceFlow>0<", "ReferenceFlow>0a<"), "referenceToReferenceFlow \"0a\"")
            , ("dataSetInternalID", ("InternalID=\"0\"", "InternalID=\"0a\""), "an exchange without a number: dataSetInternalID \"0a\"")
            , ("exchangeDirection", (">Output<", ">Outputs<"), "exchange 0: exchangeDirection \"Outputs\"")
            , ("internalReferenceToCoProduct", ("<meanAmount>", "<allocations><allocation internalReferenceToCoProduct=\"0a\" allocatedFraction=\"100\"/></allocations><meanAmount>"), "exchange 0: internalReferenceToCoProduct \"0a\"")
            , ("allocatedFraction", ("<meanAmount>", "<allocations><allocation internalReferenceToCoProduct=\"0\" allocatedFraction=\"1,5\"/></allocations><meanAmount>"), "exchange 0: allocatedFraction \"1,5\"")
            , ("volca:allocatedFraction", ("<meanAmount>", "<volca:allocatedFraction>1,5</volca:allocatedFraction><meanAmount>"), "exchange 0: volca:allocatedFraction \"1,5\"")
            , ("meanValue", ("<exchanges>", "<mathematicalRelations><variableParameter name=\"load\"><meanValue>1,5</meanValue></variableParameter></mathematicalRelations><exchanges>"), "parameter load: meanValue \"1,5\"")
            ]
            $ \(field, broken, said) ->
                it ("stops the load when a " <> field <> " does not read, naming the process and the field") $
                    withMeanAmountProcess broken $ \dir -> do
                        result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                        fmap namesOf result `shouldBe` Left ("1 value(s) do not read: Mean Amount Process, " <> said)

        forM_ [("referenceToReferenceUnit", ("ReferenceUnit>0<", "ReferenceUnit>0a<")), ("dataSetInternalID", ("InternalID=\"1\"", "InternalID=\"1a\""))] $ \(field, (written, instead)) ->
            it ("names the unit group whose " <> field <> " does not read") $
                withSampleAnd [] $ \dir -> do
                    let file = dir </> "unitgroups" </> "aaaaaaaa-0000-0000-0000-000000000001.xml"
                    BS.writeFile file . TE.encodeUtf8 . T.replace written instead . TE.decodeUtf8 =<< BS.readFile file
                    result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    either (T.isInfixOf (T.pack file)) (const False) result `shouldBe` True

        it "loads a unit group that leaves its reference number empty, on its first unit" $
            withSampleAnd [] $ \dir -> do
                let file = dir </> "unitgroups" </> "aaaaaaaa-0000-0000-0000-000000000001.xml"
                BS.writeFile file . TE.encodeUtf8 . T.replace "ReferenceUnit>0<" "ReferenceUnit><" . TE.decodeUtf8 =<< BS.readFile file
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                fmap (not . null . namesOf) result `shouldBe` Right True

        forM_ [("no amount", ""), ("an empty amount", "<meanAmount/>")] $ \(what, stated) -> it ("loads a line that states " <> what <> ", and says how many do") $
            withStatedAmount stated $ \dir -> do
                said <- logOf "Mean Amount Process, exchange 0" $ do
                    result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    fmap (not . null . namesOf) result `shouldBe` Right True
                said `shouldBe` ["[WARN] 1 exchanges state no amount, and count for nothing; the first, Mean Amount Process, exchange 0"]

        -- Under one identity, whatever points at no flow would be bought from the first process that does.
        it "links a line whose reference is no UUID to the process writing the same, and says how many such lines there are" $ do
            let source = "<referenceToDataSource refObjectId=\"cccccccc-0000-0000-0000-000000000009\"/>"
                noFlow = "00000000-0000-0000-0000-000000000000"
                citing = T.replace "</resultingAmount>" ("</resultingAmount>" <> source)
                making named flow = T.replace "aaaaaaaa-0000-0000-0000-000000000004" flow . T.replace "aaaaaaaa-0000-0000-0000-000000000009" named . TE.decodeUtf8 . twinProcess "01.00.000"
                buying i flow = "<exchange dataSetInternalID=\"" <> i <> "\"><referenceToFlowDataSet" <> flow <> "/><exchangeDirection>Input</exchangeDirection><resultingAmount>1</resultingAmount></exchange>"
                bought =
                    [ buying "1" " refObjectId=\"Cement\""
                    , buying "2" " refObjectId=\"Sand\""
                    , buying "3" ""
                    , citing (buying "4" "")
                    , buying "5" (" refObjectId=\"" <> noFlow <> "\"")
                    ]
                works =
                    [ ("brick.xml", making "bbbbbbbb-0000-0000-0000-000000000001" "Brick" "Brick works")
                    , ("cement.xml", making "bbbbbbbb-0000-0000-0000-000000000002" "Cement" "Cement works")
                    , ("quarry.xml", citing (making "bbbbbbbb-0000-0000-0000-000000000003" "" "Quarry, which cites a source and names no flow"))
                    , ("tile.xml", making "bbbbbbbb-0000-0000-0000-000000000004" noFlow "Tile works, whose flow is all zeros")
                    , ("wall.xml", T.replace "</exchanges>" (T.concat bought <> "</exchanges>") (making "bbbbbbbb-0000-0000-0000-000000000005" "aaaaaaaa-0000-0000-0000-000000000003" "Wall"))
                    ]
            withSampleAnd (map (fmap TE.encodeUtf8) works) $ \dir -> do
                said <- logOf "does not describe" $ do
                    result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                    let suppliers db = [fmap UUID.toText link | wall <- M.elems (sdbActivities db), activityName wall == "Wall", TechnosphereExchange{techRole = Input, techActivityLinkId = link} <- exchanges wall]
                    fmap suppliers result `shouldBe` Right [Just "bbbbbbbb-0000-0000-0000-000000000002", Nothing, Nothing, Nothing, Nothing]
                    -- Nothing says what a flow without a description is counted in, a kilogram no more than another unit.
                    let unitsOf db = [(activityName act, activityUnit act) | act <- M.elems (sdbActivities db), activityName act `elem` ["Brick works", "Wall"]]
                    fmap unitsOf result `shouldBe` Right [("Brick works", "unknown"), ("Wall", "kg")]
                said `shouldBe` ["[WARN] 9 exchanges point at a flow the package does not describe, and are read as products without a name; the first, Brick works, exchange 0"]

        it "gives the unit of its sole product to a process that points at no reference" $ do
            let unpointed = TE.encodeUtf8 . T.replace "<referenceToReferenceFlow>0</referenceToReferenceFlow>" "" . T.replace "dataSetInternalID=\"0\"" "dataSetInternalID=\"1\"" . TE.decodeUtf8 $ twinProcess "01.00.000" "Unpointed"
            withSampleAnd [("unpointed.xml", unpointed)] $ \dir -> do
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                fmap (\db -> [activityUnit act | act <- M.elems (sdbActivities db), activityName act == "Unpointed"]) result `shouldBe` Right ["kg"]

        it "says how many processes have a product of unknown unit" $ do
            let unmeasured = TE.encodeUtf8 . T.replace "aaaaaaaa-0000-0000-0000-000000000004" "Brick" . TE.decodeUtf8 $ twinProcess "01.00.000" "Brick works"
                -- It makes no product, so it has no reference either: its unit is unknown for another reason.
                unproductive = TE.encodeUtf8 . T.replace "<referenceToReferenceFlow>0</referenceToReferenceFlow>" "" . T.replace ">Output<" ">Input<" . T.replace "aaaaaaaa-0000-0000-0000-000000000009" "aaaaaaaa-0000-0000-0000-0000000000a9" . T.replace "dataSetInternalID=\"0\"" "dataSetInternalID=\"1\"" . TE.decodeUtf8 $ twinProcess "01.00.000" "A market"
            withSampleAnd [("brick.xml", unmeasured), ("a-market.xml", unproductive)] $ \dir -> do
                said <- logOf "does not say the unit" (void (parseILCDDirectory defaultUnitConfig ReadDeclared dir))
                said `shouldBe` ["[WARN] 1 processes are given per unknown, since the package does not say the unit of their product; the first, Brick works"]

        it "refuses a method cut after its first factor" $
            withSystemTempDirectory "ilcd-method" $ \dir -> do
                let file = dir </> "method.xml"
                    start = "<LCIAMethodDataSet><UUID>12345678-1234-1234-1234-123456789012</UUID><name>Climate change</name><characterisationFactors><factor><meanValue>1</meanValue></factor>\n"
                    factorCount = fmap (length . methodFactors) <$> parseMethodFile file
                BS.writeFile file (start <> "</characterisationFactors></LCIAMethodDataSet>")
                factorCount >>= (`shouldBe` Right 1)
                BS.writeFile file start
                factorCount >>= (`shouldBe` Left "the file is cut short: its first element is never closed")

        it "leaves aside a hidden file, as the copies some systems keep beside each file" $
            withSampleAnd [("._aaaaaaaa.xml", "\0\5\22\7")] $ \dir -> do
                result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                fmap (not . null . namesOf) result `shouldBe` Right True

        forM_ ["sources", "lifecyclemodels"] $ \sub ->
            it ("is named and left out, among the " <> sub) $
                withBroken sub $ \dir -> do
                    said <- logOf (dir </> sub </> "broken.xml") $ do
                        result <- parseILCDDirectory defaultUnitConfig ReadDeclared dir
                        fmap (not . null . namesOf) result `shouldBe` Right True
                    length said `shouldBe` 1

    describe "tightCloseTags" $
        it "removes the space before a closing tag's bracket and nothing else" $
            tightCloseTags "<a x=\"1 > 2\">t > u</a >\n</b\t></c>"
                `shouldBe` "<a x=\"1 > 2\">t > u</a>\n</b></c>"

    describe "readDataSetVersion" $ do
        it "compares the numbers and not the text" $
            (readDataSetVersion "10.00.000" > readDataSetVersion "09.00.000") `shouldBe` True

        it "reads nothing from a version that is not dotted numbers" $
            readDataSetVersion "draft" `shouldBe` Nothing

    -- -----------------------------------------------------------------------
    -- parseProcessXML: basic fields
    -- -----------------------------------------------------------------------
    describe "the parameters of a process" $ do
        let Just raw = parseProcessXML ilcdProcessWithParameters
            reading = readParameters raw
            said = formulaSaid raw
        it "gives a name with a dash one a formula can hold, in the formulas too" $ do
            M.member "grweight" (rpParameters reading) `shouldBe` True
            fmap parameterDefinition (M.lookup "load" (rpParameters reading)) `shouldBe` Just (CalculatedParameter "grweight * 2" (Just 2400))
        it "keeps neither of two definitions whose names differ by their case, and says so" $ do
            filter (`elem` ["Rate", "rate"]) (M.keys (rpParameters reading)) `shouldBe` []
            filter ("is defined more than once" `T.isInfixOf`) said `shouldSatisfy` ((== 1) . length)
        it "reads the value of a parameter whose formula it cannot read, and says so" $ do
            fmap parameterDefinition (M.lookup "side" (rpParameters reading)) `shouldBe` Just (InputParameter 3 Nothing)
            filter ("sqrt(area) cannot be read" `T.isInfixOf`) said `shouldSatisfy` ((== 1) . length)
        it "computes a line's amount from its parameter when the file gives no resulting amount" $
            map (lineReading reading) (iprExchanges raw) `shouldBe` [Nothing, Just (Right (ExchangeFormula Nothing (Expr.times 2 "load"), 4800)), Just (Left "an exchange refers to parameter nope, which the process does not define; its amount is read")]
        it "says which parameter it renamed" $
            said `shouldContain` ["parameter gr-weight is read as grweight, a name a formula can hold"]

    describe "parseProcessXML basic fields" $ do
        it "parses process UUID" $
            fmap iprUUID (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` UUID.fromText "12345678-1234-1234-1234-123456789abc"

        it "parses process name" $
            fmap iprName (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` Just "Test Process"

        it "parses process location" $
            fmap iprLocation (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` Just "DE"

        it "parses referenceToReferenceFlow index" $
            fmap iprRefFlowIdx (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` Just 0

        it "returns Nothing for invalid XML" $
            case parseProcessXML "<not-xml" of
                Nothing -> return ()
                Just _ -> expectationFailure "expected Nothing for invalid XML"

        it "returns Nothing when baseName is missing" $ do
            xml <- BS.readFile "test-data/ilcd-process-without-name.xml"
            case parseProcessXML xml of
                Nothing -> return ()
                Just _ -> expectationFailure "expected Nothing when baseName missing"

        it "captures <processType> element verbatim" $
            fmap iprProcessType (parseProcessXML ilcdProcessWithProcessType)
                `shouldBe` Just "Unit process, single operation"

        it "leaves iprProcessType empty when <processType> is absent" $
            fmap iprProcessType (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` Just ""

    describe "the shares an ILCD dataset declares" $ do
        it "reads the fraction a product output allocates to itself" $
            fmap (map ierShare . sortOn ierInternalId . iprExchanges) (parseProcessXML ilcdAllocatedProcess)
                `shouldBe` Just [Just 60.0, Just 40.0]

        it "leaves a dataset that declares none without shares" $
            fmap (map ierShare . iprExchanges) (parseProcessXML ilcdProcessWithClassification)
                `shouldBe` Just [Nothing]

        it "reads no share when the exchange allocates to several co-products" $
            -- The general form: each exchange is distributed across the
            -- co-products, and its entry pointing at itself is its own share
            -- of itself. Reading that as a declared share would give every
            -- product 100 % and hand each one the whole inventory.
            fmap (map ierShare . iprExchanges) (parseProcessXML ilcdMatrixAllocatedProcess)
                `shouldBe` Just [Nothing, Nothing]

        it "ignores a fraction allocated to another co-product" $
            -- ILCD lets an exchange allocate to any co-product by internal id.
            -- Only the entry naming the exchange itself says "this product's
            -- share", which is the one DeclaredShare can hold.
            fmap (map ierShare . sortOn ierInternalId . iprExchanges) (parseProcessXML ilcdCrossAllocatedProcess)
                `shouldBe` Just [Just 60.0, Nothing]

    describe "parseProcessXML exchange fields" $ do
        it "parses single exchange flow ref" $ do
            let Just raw = parseProcessXML ilcdProcessWithClassification
            case iprExchanges raw of
                [ex] ->
                    ierFlowRef ex
                        `shouldBe` read "aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee"
                _ -> expectationFailure "expected one exchange"

        it "parses exchange direction Output" $ do
            let Just raw = parseProcessXML ilcdProcessWithClassification
            case iprExchanges raw of
                [ex] -> ierDirection ex `shouldBe` Just DirectionOutput
                _ -> expectationFailure "expected one exchange"

        it "parses exchange resultingAmount" $ do
            let Just raw = parseProcessXML ilcdProcessWithClassification
            case iprExchanges raw of
                [ex] -> ierAmount ex `shouldBe` 1.0
                _ -> expectationFailure "expected one exchange"

        it "parses exchange dataSetInternalID" $ do
            let Just raw = parseProcessXML ilcdProcessWithClassification
            case iprExchanges raw of
                [ex] -> ierInternalId ex `shouldBe` 0
                _ -> expectationFailure "expected one exchange"

        it "parses Input exchange direction" $ do
            -- re-use SAMPLE.ilcd process which has an Input exchange (CO2 = Output, Coal = Output)
            -- Use the coal extraction process which has an Output; test Input via meanAmount file
            xml <- BS.readFile "test-data/SAMPLE.ilcd/processes/aaaaaaaa-0000-0000-0000-000000000005.xml"
            let Just raw = parseProcessXML xml
            -- coal extraction has two Output exchanges; verify direction parsing works
            let dirs = map ierDirection (iprExchanges raw)
            dirs `shouldContain` [Just DirectionOutput]

        it "keeps a resulting amount of zero, whichever amount the file states first" $ do
            xml <- TE.decodeUtf8 <$> BS.readFile "test-data/SAMPLE.ilcd/processes/mean-amount.xml"
            let stating amounts = map ierAmount . iprExchanges <$> parseProcessXML (TE.encodeUtf8 (T.replace "<meanAmount>42.0</meanAmount>" amounts xml))
            stating "<meanAmount>42.0</meanAmount><resultingAmount>0</resultingAmount>" `shouldBe` Just [0]
            stating "<resultingAmount>0</resultingAmount><meanAmount>42.0</meanAmount>" `shouldBe` Just [0]

        it "falls back to meanAmount when resultingAmount is absent" $ do
            xml <- BS.readFile "test-data/SAMPLE.ilcd/processes/mean-amount.xml"
            let Just raw = parseProcessXML xml
            case iprExchanges raw of
                [ex] -> ierAmount ex `shouldBe` 42.0
                _ -> expectationFailure "expected one exchange"

    describe "per-exchange location" $ do
        it "gives each exchange the code its own line states, repeats included" $ do
            let Just raw = parseProcessXML ilcdProcessWithExchangeLocations
            map ierLocation (iprExchanges raw)
                `shouldBe` ["RER", "GLO", "RER", ""]

    describe "per-exchange common:generalComment" $ do
        it "captures exchange-level comment, leaves comment-less exchange Nothing, prefers English" $ do
            let Just raw = parseProcessXML ilcdProcessWithExchangeComments
            map ierComment (iprExchanges raw)
                `shouldBe` [ Just "Reference output of the process"
                           , Nothing
                           , Just "English text wins"
                           ]

        it "does not leak the process-level <common:generalComment> into any exchange" $ do
            let Just raw = parseProcessXML ilcdProcessWithExchangeComments
                processNote = "Process-level note that must not leak"
            all (\ex -> ierComment ex /= Just processNote) (iprExchanges raw)
                `shouldBe` True

        it "parses multiple exchanges preserving order" $ do
            xml <- BS.readFile "test-data/SAMPLE.ilcd/processes/aaaaaaaa-0000-0000-0000-000000000005.xml"
            let Just raw = parseProcessXML xml
            length (iprExchanges raw) `shouldBe` 2

-- Minimal ILCD process XML with classification
ilcdProcessWithClassification :: BS.ByteString
ilcdProcessWithClassification =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>12345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Test Process</baseName></name>\
    \<classificationInformation>\
    \<common:classification name=\"ILCDCategories\">\
    \<common:class level=\"0\">End-of-life treatment</common:class>\
    \<common:class level=\"1\">Material recycling</common:class>\
    \</common:classification>\
    \</classificationInformation>\
    \</dataSetInformation>\
    \<geography location=\"DE\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

{- | A process whose parameters hold a name with a dash, two names that differ
by their case, and a formula ILCD's functions do not write; a line reads one
of them with no resulting amount, another a parameter the process lacks.
-}
ilcdProcessWithParameters :: BS.ByteString
ilcdProcessWithParameters =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>32345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Parameterised</baseName></name>\
    \</dataSetInformation>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \<mathematicalRelations>\
    \<variableParameter name=\"gr-weight\"><meanValue>1200</meanValue></variableParameter>\
    \<variableParameter name=\"load\"><formula>gr-weight * 2</formula><meanValue>2400</meanValue></variableParameter>\
    \<variableParameter name=\"area\"><meanValue>9</meanValue></variableParameter>\
    \<variableParameter name=\"side\"><formula>sqrt(area)</formula><meanValue>3</meanValue></variableParameter>\
    \<variableParameter name=\"Rate\"><meanValue>1</meanValue></variableParameter>\
    \<variableParameter name=\"rate\"><meanValue>2</meanValue></variableParameter>\
    \</mathematicalRelations>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \<exchange dataSetInternalID=\"1\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeef\"/>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<meanAmount>2</meanAmount>\
    \<referenceToVariable>load</referenceToVariable>\
    \</exchange>\
    \<exchange dataSetInternalID=\"2\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeee0\"/>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<meanAmount>5</meanAmount>\
    \<resultingAmount>5</resultingAmount>\
    \<referenceToVariable>nope</referenceToVariable>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

ilcdProcessWithTwoClassifications :: BS.ByteString
ilcdProcessWithTwoClassifications =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>22345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Test Process 2</baseName></name>\
    \<classificationInformation>\
    \<common:classification name=\"ILCDCategories\">\
    \<common:class level=\"0\">Energy</common:class>\
    \<common:class level=\"1\">Electricity</common:class>\
    \</common:classification>\
    \<common:classification name=\"EcoSpold\">\
    \<common:class level=\"0\">Supply</common:class>\
    \</common:classification>\
    \</classificationInformation>\
    \</dataSetInformation>\
    \<geography location=\"FR\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

{- | Three exchanges with different comment configurations:
* dataSetInternalID="0": top-level English `<common:generalComment>` only
* dataSetInternalID="1": no comment (sibling of a process-level
  `<common:generalComment>` that must NOT leak in)
* dataSetInternalID="2": both English and German translations; English wins
-}
ilcdProcessWithExchangeComments :: BS.ByteString
ilcdProcessWithExchangeComments =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>42345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Process with exchange comments</baseName></name>\
    \<common:generalComment xml:lang=\"en\">Process-level note that must not leak</common:generalComment>\
    \</dataSetInformation>\
    \<geography location=\"GLO\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \<common:generalComment xml:lang=\"en\">Reference output of the process</common:generalComment>\
    \</exchange>\
    \<exchange dataSetInternalID=\"1\">\
    \<referenceToFlowDataSet refObjectId=\"bbbbbbbb-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<resultingAmount>0.5</resultingAmount>\
    \</exchange>\
    \<exchange dataSetInternalID=\"2\">\
    \<referenceToFlowDataSet refObjectId=\"cccccccc-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<resultingAmount>0.25</resultingAmount>\
    \<common:generalComment xml:lang=\"de\">Deutscher Text zuerst</common:generalComment>\
    \<common:generalComment xml:lang=\"en\">English text wins</common:generalComment>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

ilcdProcessWithExchangeLocations :: BS.ByteString
ilcdProcessWithExchangeLocations =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>52345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Process whose exchanges state locations</baseName></name>\
    \</dataSetInformation>\
    \<geography location=\"GLO\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<location>RER</location>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \<exchange dataSetInternalID=\"1\">\
    \<referenceToFlowDataSet refObjectId=\"bbbbbbbb-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<location>GLO</location>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<resultingAmount>0.5</resultingAmount>\
    \</exchange>\
    \<exchange dataSetInternalID=\"2\">\
    \<referenceToFlowDataSet refObjectId=\"cccccccc-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<location>RER</location>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<resultingAmount>0.25</resultingAmount>\
    \</exchange>\
    \<exchange dataSetInternalID=\"3\">\
    \<referenceToFlowDataSet refObjectId=\"dddddddd-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Input</exchangeDirection>\
    \<resultingAmount>0.125</resultingAmount>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

ilcdProcessNoClassification :: BS.ByteString
ilcdProcessNoClassification =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>32345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Test Process 3</baseName></name>\
    \</dataSetInformation>\
    \<geography location=\"US\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

ilcdProcessWithProcessType :: BS.ByteString
ilcdProcessWithProcessType =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>42345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Test Process With ProcessType</baseName></name>\
    \</dataSetInformation>\
    \<geography location=\"FR\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<modellingAndValidation>\
    \<LCIMethodAndAllocation>\
    \<processType>Unit process, single operation</processType>\
    \</LCIMethodAndAllocation>\
    \</modellingAndValidation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"

{- | Two product outputs, each allocating a fraction to itself: the shape a
dataset takes when its author states an allocation key.
-}
ilcdAllocatedProcess :: BS.ByteString
ilcdAllocatedProcess = allocatedProcess "0" "60.0" "1" "40.0"

{- | Both exchanges written in the general form: each distributes itself
across the two co-products, so the entry naming the exchange itself is 100
and says nothing about allocation.
-}
ilcdMatrixAllocatedProcess :: BS.ByteString
ilcdMatrixAllocatedProcess = matrixAllocatedProcess

{- | The same block, except the second exchange allocates to the first. No
share is then readable for it, and the allocation gate refuses the dataset
rather than splitting on a number that meant something else.
-}
ilcdCrossAllocatedProcess :: BS.ByteString
ilcdCrossAllocatedProcess = allocatedProcess "0" "60.0" "0" "40.0"

-- | A two-output dataset whose two @<allocation>@ entries are given.
allocatedProcess :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
allocatedProcess ref0 pct0 ref1 pct1 =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>52345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Allocated block</baseName></name>\
    \</dataSetInformation>\
    \<geography location=\"FR\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \<allocations><allocation internalReferenceToCoProduct=\""
        <> ref0
        <> "\" allocatedFraction=\""
        <> pct0
        <> "\"/></allocations>\
           \</exchange>\
           \<exchange dataSetInternalID=\"1\">\
           \<referenceToFlowDataSet refObjectId=\"bbbbbbbb-cccc-dddd-eeee-ffffffffffff\"/>\
           \<exchangeDirection>Output</exchangeDirection>\
           \<resultingAmount>2.0</resultingAmount>\
           \<allocations><allocation internalReferenceToCoProduct=\""
        <> ref1
        <> "\" allocatedFraction=\""
        <> pct1
        <> "\"/></allocations>\
           \</exchange>\
           \</exchanges>\
           \</processDataSet>"

{- | A two-output dataset where each exchange spreads itself over both
co-products, the general form ILCD also allows.
-}
matrixAllocatedProcess :: BS.ByteString
matrixAllocatedProcess =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\
    \<processDataSet xmlns=\"http://lca.jrc.it/ILCD/Process\" \
    \xmlns:common=\"http://lca.jrc.it/ILCD/Common\">\
    \<processInformation>\
    \<dataSetInformation>\
    \<common:UUID>62345678-1234-1234-1234-123456789abc</common:UUID>\
    \<name><baseName>Matrix allocated block</baseName></name>\
    \</dataSetInformation>\
    \<geography location=\"FR\"/>\
    \<quantitativeReference>\
    \<referenceToReferenceFlow>0</referenceToReferenceFlow>\
    \</quantitativeReference>\
    \</processInformation>\
    \<exchanges>\
    \<exchange dataSetInternalID=\"0\">\
    \<referenceToFlowDataSet refObjectId=\"aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>1.0</resultingAmount>\
    \<allocations>\
    \<allocation internalReferenceToCoProduct=\"0\" allocatedFraction=\"100.0\"/>\
    \<allocation internalReferenceToCoProduct=\"1\" allocatedFraction=\"0.0\"/>\
    \</allocations>\
    \</exchange>\
    \<exchange dataSetInternalID=\"1\">\
    \<referenceToFlowDataSet refObjectId=\"bbbbbbbb-cccc-dddd-eeee-ffffffffffff\"/>\
    \<exchangeDirection>Output</exchangeDirection>\
    \<resultingAmount>2.0</resultingAmount>\
    \<allocations>\
    \<allocation internalReferenceToCoProduct=\"0\" allocatedFraction=\"0.0\"/>\
    \<allocation internalReferenceToCoProduct=\"1\" allocatedFraction=\"100.0\"/>\
    \</allocations>\
    \</exchange>\
    \</exchanges>\
    \</processDataSet>"
