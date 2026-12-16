{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

{- | Tests for the HTTP export handler's error mapping. A failed export must
surface as the right HTTP status (400 bad format / unexportable data, 404 not
loaded), never as a 200 body carrying a success flag: the response type (raw
bytes) cannot represent the latter.

The cheapest fixture that still drives the @Servant.runHandler@ boundary is an
empty 'Database.Manager.DatabaseManager' (no databases loaded), exactly as
"BatchImpactsSpec" does for its handlers.
-}
module ExportHandlerSpec (spec) where

import API.DatabaseHandlers (HeaderItems (..), encodeExportReport, encodeExportWarnings, exportDatabaseHandler, exportHeaders, flowListsHandler, packageRequirements, softwareHandler)
import API.Types (AggregatesRequest (..), DatabaseExportHeaders, DatabaseExportRequest (..), FlowListInfo (..), FlowsLike (..), FlowsLikeTargets (..), ModelsRequest (..), ParameterValue (..), SoftwareInfo (..))
import App.Env (AppEnv (..), runApp)
import Codec.Archive.Zip.Conduit.Types (ZipEntry (..))
import Codec.Archive.Zip.Conduit.UnZip (unZipStream)
import Conduit (foldlC, runConduit, sourceLazy, (.|))
import Config (Config (..), DatabaseConfig (..), Dependencies (..), FlowListConfig (..), SoftwareConfig (..), defaultConfig)
import Control.Monad (void)
import Control.Monad.ST (runST)
import qualified Data.Aeson as A
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (for_)
import Data.List (isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust, isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (getCurrentTime, utctDay)
import Data.Traversable (for)
import qualified Data.UUID as UUID
import Database.Crate (DownloadName (..), Required (..), Shape (..), exportName)
import Database.ExportNote (ExportNote (..), ExportReport (..), NoteLevel (..), changed, itemized, noteLines, reportPointer, summary)
import Database.FlowTarget (simaProFlowId)
import Database.Manager (CachePolicy (..), CollectionName (..), DatabaseManager, LoadedDatabase (..), addDatabase, getDatabase, getMergedUnitConfig, getMethodCollection, initDatabaseManager, loadDatabase, mapMethodToTablesCached, mkDepSolverLookup)
import Database.Upload (WritableFormat (..))
import ILCD.Parser (parseILCDDirectory)
import ILCDWriterSpec (primaryDeclarations, schemaErrors, supportingDeclarations)
import Impact (checkSolution, scoreSolution)
import Method.Types (Method (..), MethodCollection (..))
import Network.HTTP.Types.URI (urlDecode)
import Servant (Headers, ServerError, errBody, errHTTPCode, getHeaders, getResponse, runHandler)
import Service (resolveActivityAndProcessId)
import SharedSolver (CrossDBSolution (..), computeInventoryMatrixWithDepsCached)
import SubstanceRegistry (Cas (..))
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath (takeBaseName, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import TestHelpers (buildFromSimple, drained, install, kgUnit, mkActivity, mkTechFlow, reference, techInput, units)
import Types (Acceptance (..), Activity (..), Attribution (..), BioDirection (..), BiosphereFlow (..), Compartment (..), DeclaredShare (..), Exchange (..), ExchangeFormula (..), FileReading (..), GeographyPolicy (..), Licence (..), Medium (..), NativeActivityType (..), OwnLicence (..), Parameter (..), ParameterDefinition (..), Permission (..), ProductShare (..), Reading (..), ReferenceConvention (..), Release (..), Requirement (..), SimpleDatabase (..), SupplierClaim (..), TechRole (..), exchangeAmount, exchangeIsReference, exchanges, noDocumentation, packExchanges, withAmount, withFormula)
import UnitConversion (defaultUnitConfig)
import Zip (zipFiles)

-- | The zip of these entries, whose names all fit.
zipped :: [(FilePath, BC.ByteString)] -> BL.ByteString
zipped = either (error . T.unpack) id . zipFiles

{- | Run the export handler against an empty database manager. The success type
has no Eq/Show, but the tests only inspect the 'Left', and the @Right _@
pattern never forces it.
-}
runExport :: Text -> Text -> IO (Either ServerError (Headers DatabaseExportHeaders BL.ByteString))
runExport dbName fmt = do
    dbm <- initDatabaseManager defaultConfig NoCache
    traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler dbName (asking fmt)))

envOf :: DatabaseManager -> AppEnv
envOf dbm =
    AppEnv
        { aeDbManager = dbm
        , aeMaxTreeDepth = 10
        , aePassword = Nothing
        , aeHostingConfig = Nothing
        , aeClassificationPresets = []
        , aeDataVersion = Nothing
        , aeUsageLog = Nothing
        , aeReader = Nothing
        , aeAuthor = Nothing
        }

{- | A list of flows written by hand for these tests, in the master data format
an EcoSpold 2 release ships its flows in: two flows, and a third whose
identifier is not a UUID, which the list leaves out.
-}
fixtureList :: String
fixtureList =
    concat
        [ "<?xml version=\"1.0\" encoding=\"utf-8\"?>"
        , "<validElementaryExchanges xmlns=\"http://www.EcoInvent.org/EcoSpold02\">"
        , "<elementaryExchange id=\"5b3c1a52-8f0e-4c55-9d0e-3a0c2f7e9b11\" casNumber=\"000124-38-9\">"
        , "<name xml:lang=\"en\">Carbon dioxide, fossil</name><unitName xml:lang=\"en\">kg</unitName>"
        , "<compartment><compartment xml:lang=\"en\">air</compartment><subcompartment xml:lang=\"en\">unspecified</subcompartment></compartment>"
        , "</elementaryExchange>"
        , "<elementaryExchange id=\"c2d7e0a4-1f6b-4b8e-a3c9-7e4d5f6a8b20\">"
        , "<name xml:lang=\"en\">Water</name><unitName xml:lang=\"en\">m3</unitName>"
        , "<compartment><compartment xml:lang=\"en\">water</compartment><subcompartment xml:lang=\"en\">unspecified</subcompartment></compartment>"
        , "</elementaryExchange>"
        , "<elementaryExchange id=\"not-an-identifier\">"
        , "<name xml:lang=\"en\">Noise</name><unitName xml:lang=\"en\">kg</unitName>"
        , "<compartment><compartment xml:lang=\"en\">air</compartment><subcompartment xml:lang=\"en\">unspecified</subcompartment></compartment>"
        , "</elementaryExchange>"
        , "</validElementaryExchanges>"
        ]

{- | An openLCA package holding one elementary flow, carbon dioxide, written as
openLCA writes its reference flows: the flow, its property, its unit group.
-}
fixturePackage :: BL.ByteString
fixturePackage = packageWithCarbon "7e1f2c3d-4b5a-4c6d-8e9f-0a1b2c3d4e5f"

-- | The same package, its carbon dioxide under the identifier given.
packageWithCarbon :: String -> BL.ByteString
packageWithCarbon carbon =
    zipped
        [ ("openlca.json", "{\"schemaVersion\":5}")
        , ("unit_groups/" <> massGroup <> ".json", "{\"@type\":\"UnitGroup\",\"@id\":\"" <> BC.pack massGroup <> "\",\"name\":\"Units of mass\",\"units\":[{\"@type\":\"Unit\",\"@id\":\"" <> BC.pack kg <> "\",\"name\":\"kg\",\"conversionFactor\":1.0,\"isRefUnit\":true}]}")
        , ("flow_properties/" <> mass <> ".json", "{\"@type\":\"FlowProperty\",\"@id\":\"" <> BC.pack mass <> "\",\"name\":\"Mass\",\"unitGroup\":{\"@id\":\"" <> BC.pack massGroup <> "\"}}")
        , ("flows/" <> carbon <> ".json", "{\"@type\":\"Flow\",\"@id\":\"" <> BC.pack carbon <> "\",\"name\":\"Carbon dioxide, fossil\",\"category\":\"Elementary flows/Emission to air/unspecified\",\"flowType\":\"ELEMENTARY_FLOW\",\"cas\":\"000124-38-9\",\"flowProperties\":[{\"@type\":\"FlowPropertyFactor\",\"isRefFlowProperty\":true,\"flowProperty\":{\"@id\":\"" <> BC.pack mass <> "\"},\"conversionFactor\":1.0}]}")
        ]
  where
    massGroup = "93a60a57-a4c8-11da-a746-0800200c9a66"
    kg = "20aadc24-a391-41cf-b340-3e4529f44bde"
    mass = "93a60a56-a3c8-11da-a746-0800200b9a66"

-- | The four-activity fixture, under the name and licence given.
sampleNamed :: Text -> Licence -> DatabaseConfig
sampleNamed name licence =
    DatabaseConfig
        { dcName = name
        , dcDisplayName = name
        , dcPath = "test-data/SAMPLE.min"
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
        , dcLicence = licence
        , dcRelease = Nothing
        , dcRequires = []
        , dcAdded = Nothing
        }

{- | A manager holding the sample database, configured with the hand-made flow
list, and a second database whose licence keeps its inventory to itself.
-}
withRenamingManager :: (DatabaseManager -> IO a) -> IO a
withRenamingManager body = withRenamingManagerIn (const body)

-- | The same manager, with the directory its flow lists are written in.
withRenamingManagerIn :: (FilePath -> DatabaseManager -> IO a) -> IO a
withRenamingManagerIn body =
    withSystemTempDirectory "flow-list" $ \dir -> do
        let path = dir </> "ElementaryExchanges.xml"
        writeFile path fixtureList
        BL.writeFile (dir </> "reference-flows.zip") fixturePackage
        dbm <- initDatabaseManager defaultConfig{cfgFlowLists = [FlowListConfig "fixture" path (Just "Two flows written for the tests"), FlowListConfig "moved" (dir </> "moved.xml") Nothing, FlowListConfig "package" (dir </> "reference-flows.zip") Nothing]} NoCache
        addDatabase dbm (sampleNamed "sample" LicenceUnstated)
        addDatabase dbm (sampleNamed "kept" (LicenceOwn OwnLicence{ownText = "Ours", ownRefused = S.fromList [ReadInventory], ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance}))
        loadDatabase dbm "sample" >>= either (fail . T.unpack) (const (pure ()))
        body dir dbm

-- | SimaPro's substance list as SimaPro exports it, holding the sample's carbon dioxide.
simaProList :: BL.ByteString
simaProList = "{SimaPro 10.3.0.1}\r\n{CSV separator: Comma}\r\n\r\nAirborne emissions\r\n\"Carbon dioxide, fossil\",kg,000124-38-9,\r\n\r\nEnd\r\n"

{- | The sample manager with SimaPro's list configured as a CSV, as a zip
holding it, and a CSV some other tool wrote.
-}
withSimaProLists :: (DatabaseManager -> IO a) -> IO a
withSimaProLists body =
    withSystemTempDirectory "simapro-list" $ \dir -> do
        BL.writeFile (dir </> "substances.csv") simaProList
        BL.writeFile (dir </> "substances.zip") (zipped [("substances.csv", BL.toStrict simaProList)])
        BL.writeFile (dir </> "foreign.csv") "name,unit\r\nCarbon dioxide, fossil,kg\r\n"
        dbm <- initDatabaseManager defaultConfig{cfgFlowLists = [FlowListConfig "simapro" (dir </> "substances.csv") Nothing, FlowListConfig "simapro-zip" (dir </> "substances.zip") Nothing, FlowListConfig "foreign" (dir </> "foreign.csv") Nothing]} NoCache
        addDatabase dbm (sampleNamed "sample" LicenceUnstated)
        loadDatabase dbm "sample" >>= either (fail . T.unpack) (const (pure ()))
        body dbm

-- | Export the sample database under the target given.
exportLike :: DatabaseManager -> Text -> Maybe Bool -> FlowsLike -> IO (Either ServerError (Headers DatabaseExportHeaders BL.ByteString))
exportLike dbm fmt metadata target =
    traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" (DatabaseExportRequest fmt Nothing metadata Nothing (Just (FlowsLikeTargets (target :| []))) Nothing Nothing)))

-- | Export the sample database as asked, from a manager listing one software, @Brightway@.
exportAs :: DatabaseExportRequest -> IO (Either ServerError (Headers DatabaseExportHeaders BL.ByteString))
exportAs req = do
    dbm <- initDatabaseManager defaultConfig{cfgSoftware = [brightway, SoftwareConfig "Open \"LCA\"/2" Nothing (WriteEcoSpold2 :| []) Nothing]} NoCache
    addDatabase dbm (sampleNamed "sample" LicenceUnstated)
    loadDatabase dbm "sample" >>= either (fail . T.unpack) (const (pure ()))
    traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" req))

brightway :: SoftwareConfig
brightway = SoftwareConfig "Brightway" Nothing (WriteEcoSpold2 :| [WriteSimaPro]) Nothing

-- | A request for this format, naming nothing else.
asking :: Text -> DatabaseExportRequest
asking fmt = DatabaseExportRequest fmt Nothing Nothing Nothing Nothing Nothing Nothing

-- | An ILCD export request with the declarations given, as a client sends it, read as the engine reads it.
declaring :: Text -> Maybe DatabaseExportRequest
declaring declarations = A.decode (BL.fromStrict (T.encodeUtf8 ("{\"format\":\"ilcd\",\"declarations\":" <> declarations <> "}")))

-- | The declarations of a primary dataset, with one piece of their text replaced.
primaryWith :: Text -> Text -> Text
primaryWith old new = T.replace old new (T.decodeUtf8 (BL.toStrict primaryDeclarations))

-- | The method and score of each LCIA result an ILCD process states, read off its XML.
lciaResults :: Text -> [(Text, Double)]
lciaResults xml = [(attribute "refObjectId=\"" chunk, read (T.unpack (attribute "<meanAmount>" chunk))) | chunk <- drop 1 (T.splitOn "<LCIAResult>" xml)]
  where
    attribute key = T.takeWhile (\c -> c /= '"' && c /= '<') . T.drop (T.length key) . snd . T.breakOn key

-- | Each score, under its method's identifier, as the engine computes it.
agreesWith :: [(UUID.UUID, Double)] -> [(Text, Double)] -> Bool
agreesWith scores results = sort (map fst results) == sort (map (UUID.toText . fst) scores) && and [abs (r - s) <= 1e-9 * max 1 (abs s) | (m, s) <- scores, (n, r) <- results, n == UUID.toText m]

-- | The identifier of every flow a process's lines point at.
flowsReferred :: Text -> [Text]
flowsReferred xml = [T.takeWhile (/= '"') (T.drop (T.length key) (snd (T.breakOn key chunk))) | chunk <- drop 1 (T.splitOn "<referenceToFlowDataSet " xml)]
  where
    key = "refObjectId=\""

-- | The sample's first process, by its activity's identifier.
sampleA :: Text
sampleA = "aa000001-0000-0000-0000-000000000000"

-- | The sample's second process, whose chain runs through two more without coming back.
sampleB :: Text
sampleB = "bb000002-0000-0000-0000-000000000000"

-- | Each process instance of a model: the process it refers to, and how many times it takes part.
modelInstances :: Text -> [(Text, Double)]
modelInstances xml = [(attribute "refObjectId=\"" chunk, read (T.unpack (attribute "multiplicationFactor=\"" chunk))) | chunk <- drop 1 (T.splitOn "<processInstance " xml)]
  where
    attribute key = T.takeWhile (/= '"') . T.drop (T.length key) . snd . T.breakOn key

{- | The instances of the model of a sample process, each with its factor,
once it is checked that they rebuild the aggregated dataset's emissions: the
emissions of each process read back, times its factor, summed.
-}
rebuiltModel :: Text -> IO [(Text, Double)]
rebuiltModel asked = rebuiltFrom . unzipped . getResponse =<< either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) pure =<< exportAs (modelled asked)

-- | An ILCD export of the process given, with its aggregated dataset, its scores and its model.
modelled :: Text -> DatabaseExportRequest
modelled asked = (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (asked :| []) (Just "plain-indicators") (Just (ModelsRequest [])) Nothing)}

-- | What 'rebuiltModel' checks, on the files of an export.
rebuiltFrom :: [(FilePath, BL.ByteString)] -> IO [(Text, Double)]
rebuiltFrom files = do
    back <- withSystemTempDirectory "ilcd-models" $ \dir -> do
        for_ files $ \(path, bytes) -> createDirectoryIfMissing True (takeDirectory (dir </> path)) >> BL.writeFile (dir </> path) bytes
        parseILCDDirectory defaultUnitConfig ReadDeclared dir >>= either (fail . T.unpack) pure
    let models = [T.decodeUtf8 (BL.toStrict bytes) | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path]
        instances = [(ref, factor) | model <- models, (ref, factor) <- modelInstances model]
        emitted key = M.fromListWith (+) [(bioFlowId ex, bioAmount ex) | Just a <- [M.lookup key (sdbActivities back)], ex@BiosphereExchange{} <- exchanges a]
        rebuilt = M.filter (/= 0) (M.unionsWith (+) [M.map (* factor) (emitted key) | (ref, factor) <- instances, key <- M.keys (sdbActivities back), UUID.toText (fst key) == ref])
        aggregated = M.unionsWith (+) [emitted key | (key, a) <- M.toList (sdbActivities back), activityNativeType a == Just (ILCDProcessType "LCI result")]
    length models `shouldBe` 1
    M.keys rebuilt `shouldBe` M.keys aggregated
    and (M.intersectionWith (\r a -> abs (r - a) <= 1e-9 * max 1 (abs a)) rebuilt aggregated) `shouldBe` True
    pure instances

{- | The life cycle model of a box of five parts, its processes read back:
each instance's process and factor, and each connection as the upstream
process, the flow and the downstream process, by their activities.
-}
modelOfBox :: [ParameterValue] -> IO ([(Text, Double)], [(UUID.UUID, UUID.UUID, UUID.UUID)])
modelOfBox = handModel id

-- | The export of the box with its model, at the values given.
boxExport :: [ParameterValue] -> IO [(FilePath, BL.ByteString)]
boxExport = handExport id

handExport :: (SimpleDatabase -> SimpleDatabase) -> [ParameterValue] -> IO [(FilePath, BL.ByteString)]
handExport change values = do
    dbm <- handManager change
    exportFrom dbm values

-- | A manager holding the box, changed as given, under the name @hand@.
handManager :: (SimpleDatabase -> SimpleDatabase) -> IO DatabaseManager
handManager change = do
    dbm <- initDatabaseManager defaultConfig NoCache
    install dbm "hand" =<< buildFromSimple (change boxDatabase)
    pure dbm

exportFrom :: DatabaseManager -> [ParameterValue] -> IO [(FilePath, BL.ByteString)]
exportFrom = exportWith Nothing

-- | The export of the box with its model, each unit process scored.
scoredExport :: (SimpleDatabase -> SimpleDatabase) -> [ParameterValue] -> IO [(FilePath, BL.ByteString)]
scoredExport change values = handManager change >>= \dbm -> exportWith (Just True) dbm values

exportWith :: Maybe Bool -> DatabaseManager -> [ParameterValue] -> IO [(FilePath, BL.ByteString)]
exportWith unitScores dbm values = do
    res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "hand" (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (processIdText (box, boxFlow) :| []) (Just "plain-indicators") (Just (ModelsRequest values)) unitScores)}))
    either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) (pure . unzipped . getResponse) res

{- | The scores each process file states, by the process's identifier: each
method's identifier with its amount, in the order written.
-}
statedScores :: [(FilePath, BL.ByteString)] -> M.Map Text [(Text, Double)]
statedScores files =
    M.fromList
        [ (T.pack (takeWhile (/= '.') (drop (length ("processes/" :: String)) path)), [(attribute "refObjectId=\"" '"' chunk, read (T.unpack (attribute "<meanAmount>" '<' chunk))) | chunk <- drop 1 (T.splitOn "<LCIAResult>" xml)])
        | (path, bytes) <- files
        , "processes/" `isPrefixOf` path
        , let xml = T.decodeUtf8 (BL.toStrict bytes)
        ]
  where
    attribute key end = T.takeWhile (/= end) . T.drop (T.length key) . snd . T.breakOn key

-- | Each method's score of a process, by its activity, as its file states them.
scoresOf :: M.Map Text [(Text, Double)] -> UUID.UUID -> [Double]
scoresOf stated act = map snd (M.findWithDefault [] (UUID.toText act) stated)

handModel :: (SimpleDatabase -> SimpleDatabase) -> [ParameterValue] -> IO ([(Text, Double)], [(UUID.UUID, UUID.UUID, UUID.UUID)])
handModel change values = do
    files <- handExport change values
    let models = [T.decodeUtf8 (BL.toStrict bytes) | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path]
    pure
        ( [instance' | model <- models, instance' <- modelInstances model]
        , [(up, flow, down) | model <- models, (Just up, flow, Just down) <- modelConnections model]
        )

{- | Each connection of a model: the process upstream, the flow, and the process
downstream, the processes by the datasets the instances refer to, which are
their activities' own identifiers in a package where no activity makes two
products.
-}
modelConnections :: Text -> [(Maybe UUID.UUID, UUID.UUID, Maybe UUID.UUID)]
modelConnections xml =
    [ (UUID.fromText (refOf chunk), flow, UUID.fromText =<< M.lookup down refs)
    | chunk <- chunks
    , out <- drop 1 (T.splitOn "<outputExchange " chunk)
    , Just flow <- [UUID.fromText (attribute "flowUUID=\"" out)]
    , down <- map (attribute "id=\"") (drop 1 (T.splitOn "<downstreamProcess " out))
    ]
  where
    chunks = drop 1 (T.splitOn "<processInstance " xml)
    refs = M.fromList [(attribute "dataSetInternalID=\"" chunk, refOf chunk) | chunk <- chunks]
    refOf = attribute "refObjectId=\""
    attribute key = T.takeWhile (/= '"') . T.drop (T.length key) . snd . T.breakOn key

{- | A box of five parts. A part takes 1.02 kg of granulate a kilogram of its
weight, and 0.02 kg of washing, its weight 0.2 kg: the format's own example
of a life cycle model, whose factors are 1, 5, 1.02 and 0.02. Each process is
named after its activity's identifier.
-}
boxDatabase :: SimpleDatabase
boxDatabase =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ made box boxFlow [linked part (techInput partFlow 5)]
                , made part partFlow [linked granulate (formula "1.02 * weight" (techInput granulateFlow 0.204)), linked washing (formula "0.02 * weight" (techInput washingFlow 0.004))]
                    `withParameter` ("weight", 0.2)
                , made granulate granulateFlow [emitting 2]
                , made washing washingFlow [emitting 1]
                ]
        , sdbTechFlows = M.fromList [(f, mkTechFlow f (UUID.toText f)) | f <- [boxFlow, partFlow, granulateFlow, washingFlow, creditFlow, wasteFlow]]
        , sdbBioFlows = M.singleton carbon (BiosphereFlow carbon "carbon dioxide, fossil" kgUnit M.empty CasAbsent Nothing (Just (Compartment Air Nothing)))
        , sdbWasteFlows = M.empty
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    formula :: Text -> Exchange -> Exchange
    formula text = withFormula (Just (ExchangeFormula Nothing text))

    withParameter :: ((UUID.UUID, UUID.UUID), Activity) -> (Text, Double) -> ((UUID.UUID, UUID.UUID), Activity)
    withParameter (key, act) (name, value) = (key, act{activityParameters = M.singleton name (Parameter (InputParameter value Nothing) Nothing "")})

-- | A process of a hand-built database, named after its activity's identifier.
made :: UUID.UUID -> UUID.UUID -> [Exchange] -> ((UUID.UUID, UUID.UUID), Activity)
made act product' lines' = ((act, product'), mkActivity (UUID.toText act) (reference product' : lines'))

-- | An input the process given supplies.
linked :: UUID.UUID -> Exchange -> Exchange
linked supplier ex = ex{techActivityLinkId = Just supplier, techSupplierClaim = ClaimById supplier}

emitting :: Double -> Exchange
emitting amount = BiosphereExchange{bioFlowId = carbon, bioAmount = amount, bioUnitId = kgUnit, bioDirection = Emission, bioLocation = "", bioComment = Nothing, bioPedigree = Nothing, bioFormula = Nothing, bioSpread = Nothing}

-- | The box, which displaces half a kilogram of a credit another process makes.
boxWithCredit :: SimpleDatabase -> SimpleDatabase
boxWithCredit db =
    db{sdbActivities = M.insert (credit, creditFlow) (snd (made credit creditFlow [emitting 3])) (M.adjust (\a -> a{activityLines = packExchanges (exchanges a <> [linked credit (techInput creditFlow (-0.5))])}) (box, boxFlow) (sdbActivities db))}

-- | The box, which gives half a kilogram of waste to a bin, written as the bin's negative product.
boxWithBin :: SimpleDatabase -> SimpleDatabase
boxWithBin db =
    db{sdbActivities = M.insert (bin, wasteFlow) (mkActivity (UUID.toText bin) [(reference wasteFlow){techAmount = -1}, emitting 1]) (M.adjust (\a -> a{activityLines = packExchanges (exchanges a <> [linked bin (techInput wasteFlow (-0.5))])}) (box, boxFlow) (sdbActivities db))}

-- | The bin's waste written as an input of the bin, as the box's line is: both ends on one side.
sameSide :: SimpleDatabase -> SimpleDatabase
sameSide db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges [if exchangeIsReference ex then ex{techRole = ReferenceInput, techAmount = 1} else ex | ex <- exchanges a]}) (bin, wasteFlow) (sdbActivities db)}

{- | The part takes its granulate by two lines.
| The box written for two boxes, and the washing of its parts using some of them.
-}
boxesForWashing :: SimpleDatabase -> SimpleDatabase
boxesForWashing db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges (exchanges a <> [linked box (techInput boxFlow 0.1)])}) (washing, washingFlow) (M.adjust (\a -> a{activityLines = packExchanges [if exchangeIsReference ex then withAmount 2 ex else withAmount (2 * exchangeAmount ex) ex | ex <- exchanges a]}) (box, boxFlow) (sdbActivities db))}

takenTwice :: SimpleDatabase -> SimpleDatabase
takenTwice db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges (exchanges a <> [linked granulate (techInput granulateFlow 0.01)])}) (part, partFlow) (sdbActivities db)}

{- | A mill kept whole, as a database read without allocation holds it: 0.8 kg
of flour at 80 % and 0.2 kg of bran at 20 %, for 10 kg of carbon dioxide. A
bakery buys 1 kg of the flour, a feed mill 1 kg of the bran, a mixer both,
each emitting 1 kg: a kilogram of either product carries 10 kg.
-}
millDatabase :: SimpleDatabase
millDatabase =
    boxDatabase
        { sdbActivities =
            M.fromList
                [ ((mill, flour), mkActivity (UUID.toText mill) [(reference flour){techAmount = 0.8, techShare = declared 80}, (reference bran){techAmount = 0.2, techRole = Coproduct, techShare = declared 20}, emitting 10])
                , made bakery bread [linked mill (techInput flour 1), emitting 1]
                , made feedMill feed [linked mill (techInput bran 1), emitting 1]
                , made mixer mix [linked mill (techInput flour 1), linked mill (techInput bran 1), emitting 1]
                ]
        , sdbTechFlows = M.fromList [(f, mkTechFlow f (UUID.toText f)) | f <- [flour, bran, bread, feed, mix]]
        }
  where
    declared :: Double -> Maybe ProductShare
    declared p = Just (ShareDeclared (DeclaredShare p Nothing Nothing))

-- | The files of the export of a process of a database, with its aggregated dataset and its model.
millChain :: SimpleDatabase -> (UUID.UUID, UUID.UUID) -> IO [(FilePath, BL.ByteString)]
millChain db asked = millChainAt db asked []

-- | 'millChain', the model at the values given.
millChainAt :: SimpleDatabase -> (UUID.UUID, UUID.UUID) -> [ParameterValue] -> IO [(FilePath, BL.ByteString)]
millChainAt db asked values = do
    dbm <- handManager (const db)
    res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "hand" (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (processIdText asked :| []) (Just "plain-indicators") (Just (ModelsRequest values)) Nothing)}))
    either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) (pure . unzipped . getResponse) res

-- | The carbon dioxide the one aggregated dataset of an export emits, to the ninth digit.
carbonOf :: [(FilePath, BL.ByteString)] -> Maybe Double
carbonOf files = case [xml | (path, bytes) <- files, "processes/" `isPrefixOf` path, let xml = T.decodeUtf8 (BL.toStrict bytes), "<typeOfDataSet>LCI result</typeOfDataSet>" `T.isInfixOf` xml] of
    [xml] -> roundedTo 9 . read . T.unpack . T.takeWhile (/= '<') . T.drop (T.length "<meanAmount>") . snd . T.breakOn "<meanAmount>" <$> carbonLine xml
    _ -> Nothing
  where
    carbonLine xml = case filter (T.isInfixOf (UUID.toText carbon)) (drop 1 (T.splitOn "<exchange " xml)) of
        [line] -> Just line
        _ -> Nothing

roundedTo :: Int -> Double -> Double
roundedTo digits x = fromIntegral (round (x * 10 ^ digits) :: Integer) / 10 ^ digits

mill, flour, bran, bakery, bread, feedMill, feed, mixer, mix :: UUID.UUID
mill = UUID.fromWords 12 0 0 7
flour = UUID.fromWords 12 0 1 7
bran = UUID.fromWords 12 0 1 8
bakery = UUID.fromWords 12 0 0 9
bread = UUID.fromWords 12 0 1 9
feedMill = UUID.fromWords 12 0 0 10
feed = UUID.fromWords 12 0 1 10
mixer = UUID.fromWords 12 0 0 11
mix = UUID.fromWords 12 0 1 11

box, boxFlow, part, partFlow, granulate, granulateFlow, washing, washingFlow, credit, creditFlow, bin, wasteFlow, carbon :: UUID.UUID
box = UUID.fromWords 12 0 0 1
boxFlow = UUID.fromWords 12 0 1 1
part = UUID.fromWords 12 0 0 2
partFlow = UUID.fromWords 12 0 1 2
granulate = UUID.fromWords 12 0 0 3
granulateFlow = UUID.fromWords 12 0 1 3
washing = UUID.fromWords 12 0 0 4
washingFlow = UUID.fromWords 12 0 1 4
credit = UUID.fromWords 12 0 0 5
creditFlow = UUID.fromWords 12 0 1 5
bin = UUID.fromWords 12 0 0 6
wasteFlow = UUID.fromWords 12 0 1 6
carbon = UUID.fromWords 12 0 2 1

-- | The dataset of the credit's process, by the identifier the export gives it.
creditRef :: Text
creditRef = UUID.toText credit

-- | The name the answer gives the download.
disposition :: Headers DatabaseExportHeaders BL.ByteString -> Maybe BC.ByteString
disposition = lookup "Content-Disposition" . getHeaders

-- | The status an export is refused with, 'Nothing' when it is sent.
statusOf :: Either ServerError a -> Maybe Int
statusOf = either (Just . errHTTPCode) (const Nothing)

-- | The files of a zipped body, sorted.
filesOf :: Either ServerError (Headers DatabaseExportHeaders BL.ByteString) -> IO [FilePath]
filesOf = either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . sort . map fst . unzipped . getResponse)

-- | The report on every flow, out of a zipped body.
reportOf :: Headers DatabaseExportHeaders BL.ByteString -> Text
reportOf (getResponse -> bytes) = maybe "" (T.decodeUtf8 . BL.toStrict) (lookup "FLOW-RENAMING.csv" (unzipped bytes))

{- | The entries of a zipped body and their bytes, read as they come, which
reads ZIP64 too: an export written as it is read is one.
-}
unzipped :: BL.ByteString -> [(FilePath, BL.ByteString)]
unzipped bytes = reverse [(name, BL.fromChunks (reverse chunks)) | (name, chunks) <- runST (runConduit (sourceLazy bytes .| void unZipStream .| foldlC step []))]
  where
    step entries = \case
        Left entry -> (either T.unpack BC.unpack (zipEntryName entry), []) : entries
        Right chunk -> case entries of
            (name, chunks) : rest -> (name, chunk : chunks) : rest
            [] -> error "a chunk before any entry"

spec :: Spec
spec = do
    describe "packageRequirements" $ do
        it "requires no release of a package naming a dependency without one, so that it still links to it, and says so once" $ do
            let ecoinvent = Release "ecoinvent" "3.12" Nothing
                (requires, message) = packageRequirements [Declared ecoinvent, Undeclared "B"]
            requires `shouldBe` []
            message `shouldBe` "Database uploaded successfully. Its package links to B, whose release it does not declare: its links cannot be checked, and it links to every database loaded, as the file alone would."

        it "requires the releases of a package whose every dependency declares one" $ do
            let ecoinvent = Release "ecoinvent" "3.12" Nothing
            fst (packageRequirements [Declared ecoinvent]) `shouldBe` [Requirement ecoinvent Nothing]

        it "says nothing more of a package whose every release is declared" $
            snd (packageRequirements [Declared (Release "ecoinvent" "3.12" Nothing)]) `shouldBe` "Database uploaded successfully"

    describe "aggregated datasets of an ILCD export" $ do
        it "writes a process a second time as an aggregated dataset of its whole chain" $ do
            res <- exportAs (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (sampleA :| []) Nothing Nothing Nothing)}
            files <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . unzipped . getResponse) res
            [path | (path, bytes) <- files, "processes/" `isPrefixOf` path, "<typeOfDataSet>LCI result</typeOfDataSet>" `BC.isInfixOf` BL.toStrict bytes] `shouldSatisfy` ((== 1) . length)

        it "gives an aggregated dataset the scores of the collection named, each under its method" $ do
            res <- exportAs (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (sampleA :| []) (Just "plain-indicators") Nothing Nothing)}
            files <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) (pure . unzipped . getResponse) res
            [path | (path, bytes) <- files, "<referenceToLCIAMethodDataSet type=\"LCIA method data set\"" `BC.isInfixOf` BL.toStrict bytes] `shouldSatisfy` ((== 1) . length)

        it "states the inventory and the scores the engine computes for the process" $ do
            dbm <- initDatabaseManager defaultConfig NoCache
            addDatabase dbm (sampleNamed "sample" LicenceUnstated)
            loadDatabase dbm "sample" >>= either (fail . T.unpack) (const (pure ()))
            res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (sampleA :| []) (Just "plain-indicators") Nothing Nothing)}))
            files <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . unzipped . getResponse) res
            Just loaded <- getDatabase dbm "sample"
            units <- getMergedUnitConfig dbm
            let db = ldDatabase loaded
            pid <- either (fail . show) (pure . fst) (resolveActivityAndProcessId db sampleA)
            raw <- either (fail . T.unpack) pure =<< computeInventoryMatrixWithDepsCached units (mkDepSolverLookup dbm) db "sample" (ldSharedSolver loaded) pid
            checked <- either (fail . show) pure =<< checkSolution dbm SeeDetailedScores raw
            Just methods <- fmap mcMethods <$> getMethodCollection dbm "plain-indicators"
            scores <- for methods $ \m -> do
                tables <- mapMethodToTablesCached dbm "sample" (CollectionName "plain-indicators") db m
                (,) (methodId m) <$> (either (fail . T.unpack) pure =<< scoreSolution dbm (CollectionName "plain-indicators") m tables checked)
            back <- withSystemTempDirectory "ilcd-aggregates" $ \dir -> do
                for_ files $ \(path, bytes) -> createDirectoryIfMissing True (takeDirectory (dir </> path)) >> BL.writeFile (dir </> path) bytes
                parseILCDDirectory units ReadDeclared dir >>= either (fail . T.unpack) pure
            let aggregated = [a | a <- M.elems (sdbActivities back), activityNativeType a == Just (ILCDProcessType "LCI result")]
                written = [(bioFlowId ex, bioAmount ex) | a <- aggregated, ex@BiosphereExchange{} <- exchanges a]
                expected = [(flow, amount) | (flow, amount) <- M.toList (csInventory raw), amount /= 0]
            map fst written `shouldBe` map fst expected
            and (zipWith (\(_, w) (_, e) -> abs (w - e) <= 1e-9 * max 1 (abs e)) written expected) `shouldBe` True
            [r | (_, bytes) <- files, r <- lciaResults (T.decodeUtf8 (BL.toStrict bytes))] `shouldSatisfy` agreesWith scores

        it "refuses aggregated datasets in another format than ILCD" $
            (statusOf <$> exportAs (asking "ecospold2"){derAggregates = Just (AggregatesRequest (sampleA :| []) Nothing Nothing Nothing)}) `shouldReturn` Just 400

        it "names the flows of the aggregated datasets and of the models after a target, as the unit processes do" $
            withRenamingManager $ \dbm -> do
                res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" (modelled sampleA){derFlowsLike = Just (FlowsLikeTargets (LikeFlowList "fixture" :| []))}))
                outer <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) (pure . unzipped . getResponse) res
                files <- maybe (fail "expected the export beside its report") (pure . unzipped) (lookup "sample.zip" outer)
                let aggregated = [T.decodeUtf8 (BL.toStrict bytes) | (path, bytes) <- files, "processes/" `isPrefixOf` path, "<typeOfDataSet>LCI result</typeOfDataSet>" `BC.isInfixOf` BL.toStrict bytes]
                    flowFiles = [T.pack (takeBaseName path) | (path, _) <- files, "flows/" `isPrefixOf` path]
                    pointedAt = [ref | xml <- aggregated, ref <- flowsReferred xml]
                (length aggregated, "5b3c1a52-8f0e-4c55-9d0e-3a0c2f7e9b11" `elem` pointedAt) `shouldBe` (1, True)
                filter (`notElem` flowFiles) pointedAt `shouldBe` []
                schemaErrors [(path, BL.toStrict bytes) | (path, bytes) <- files] >>= (`shouldBe` "")
                _ <- rebuiltFrom files
                pure ()

        it "writes the unit processes named after a target the same with or without aggregated datasets" $
            withRenamingManager $ \dbm -> do
                let like = Just (FlowsLikeTargets (LikeFlowList "fixture" :| []))
                    unitProcesses req = do
                        res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" req))
                        outer <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . unzipped . getResponse) res
                        files <- maybe (fail "expected the export beside its report") (pure . unzipped) (lookup "sample.zip" outer)
                        pure [(path, bytes) | (path, bytes) <- files, "processes/" `isPrefixOf` path, not ("<typeOfDataSet>LCI result</typeOfDataSet>" `BC.isInfixOf` BL.toStrict bytes)]
                alone <- unitProcesses (asking "ilcd"){derMetadata = Just False, derFlowsLike = like}
                withAggregates <- unitProcesses (asking "ilcd"){derMetadata = Just False, derFlowsLike = like, derAggregates = Just (AggregatesRequest (sampleA :| []) Nothing Nothing Nothing)}
                withAggregates `shouldBe` alone

        it "refuses aggregated datasets with flows named after a target in another format than ILCD" $
            withRenamingManager $ \dbm -> do
                res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" (asking "ecospold2"){derFlowsLike = Just (FlowsLikeTargets (LikeFlowList "fixture" :| [])), derAggregates = Just (AggregatesRequest (sampleA :| []) Nothing Nothing Nothing)}))
                statusOf res `shouldBe` Just 400

        it "answers 404 for a process the database does not hold" $
            (statusOf <$> exportAs (asking "ilcd"){derAggregates = Just (AggregatesRequest ("aa000009-0000-0000-0000-000000000000" :| []) Nothing Nothing Nothing)}) `shouldReturn` Just 404

    describe "declarations of an ILCD export" $ do
        it "writes them on every process, with the contacts and sources they cite" $ do
            Just asked <- pure (declaring (T.decodeUtf8 (BL.toStrict primaryDeclarations)))
            res <- exportAs asked{derMetadata = Just False}
            files <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e) <> " " <> show (errBody e))) (pure . unzipped . getResponse) res
            [BL.toStrict bytes | (path, bytes) <- files, "processes/" `isPrefixOf` path] `shouldSatisfy` all ("<complianceDeclarations>" `BC.isInfixOf`)
            [path | (path, _) <- files, "contacts/" `isPrefixOf` path] `shouldSatisfy` (not . null)

        it "refuses declarations in another format than ILCD" $ do
            Just asked <- pure (declaring (T.decodeUtf8 (BL.toStrict supportingDeclarations)))
            (statusOf <$> exportAs asked{derFormat = "ecospold2"}) `shouldReturn` Just 400

    describe "life cycle models of an ILCD export" $ do
        it "rebuilds the aggregated inventory from its processes, each as many times as the model says" $
            (map snd <$> rebuiltModel sampleB) `shouldReturn` [1, 0.4, 0.16000000000000003]

        it "makes what a process's own chain uses of its product by a second instance of it, the first left free" $ do
            instances <- rebuiltModel sampleA
            case instances of
                (root, 1) : _ -> [ref | (ref, _) <- instances, ref == root] `shouldBe` [root, root]
                _ -> expectationFailure ("expected the process asked first, once, got " <> show instances)

        it "takes each process as many times as the parts its product needs, as the format's own example does" $ do
            (instances, connections) <- modelOfBox []
            map snd instances `shouldBe` [1, 5, 1.02, 2.0e-2]
            connections `shouldBe` [(part, partFlow, box), (granulate, granulateFlow, part), (washing, washingFlow, part)]

        it "sets a model's processes to the values asked, and moves its factors with them" $ do
            (instances, _) <- modelOfBox [ParameterValue (Just (processIdText (part, partFlow))) "weight" 0.4]
            map snd instances `shouldBe` [1, 5, 2.04, 4.0e-2]
            dbm <- handManager id
            files <- exportFrom dbm [ParameterValue (Just (processIdText (part, partFlow))) "weight" 0.4]
            [() | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path, "<parameter name=\"weight\">0.4</parameter>" `BC.isInfixOf` BL.toStrict bytes] `shouldBe` [()]
            schemaErrors [(path, BL.toStrict bytes) | (path, bytes) <- files] >>= (`shouldBe` "")
            -- The values held the export alone: the same engine exports the defaults afterwards.
            atDefaults <- exportFrom dbm []
            [factor | (path, bytes) <- atDefaults, "lifecyclemodels/" `isPrefixOf` path, (_, factor) <- modelInstances (T.decodeUtf8 (BL.toStrict bytes))] `shouldBe` [1, 5, 1.02, 2.0e-2]

        it "writes the same package twice from the same request" $ do
            first' <- boxExport []
            second' <- boxExport []
            first' `shouldBe` second'

        it "writes a negative factor for a product the chain displaces" $ do
            (instances, _) <- handModel boxWithCredit []
            [factor | (ref, factor) <- instances, ref == creditRef] `shouldBe` [-0.5]

        it "connects a waste to the process that treats it, both ends as written" $ do
            (instances, connections) <- handModel boxWithBin []
            map snd instances `shouldBe` [1, 5, 1.02, 2.0e-2, 0.5]
            [c | c@(_, flow, _) <- connections, flow == wasteFlow] `shouldBe` [(bin, wasteFlow, box)]

        it "scores each unit process by the elementary flows it writes itself, for its reference amount as written" $ do
            stated <- statedScores <$> scoredExport boxWithBin []
            -- The bin, written for minus one kilogram of waste, emits what the washing does; the granulate twice that.
            let washingScores = scoresOf stated washing
            washingScores `shouldSatisfy` any (/= 0)
            scoresOf stated bin `shouldBe` washingScores
            scoresOf stated granulate `shouldBe` map (* 2) washingScores
            -- A process writing no elementary flow states zero for each method, which the format still asks for.
            scoresOf stated part `shouldBe` map (const 0) washingScores

        it "rebuilds the aggregated dataset's scores from the unit processes' scores, each times its factor" $ do
            files <- scoredExport boxWithBin []
            let stated = statedScores files
                instances = [instance' | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path, instance' <- modelInstances (T.decodeUtf8 (BL.toStrict bytes))]
                -- An instance whose process states no scores shortens the sum, which the length then shows.
                rebuilt = case [map ((* factor) . snd) (M.findWithDefault [] ref stated) | (ref, factor) <- instances] of
                    [] -> []
                    perInstance -> foldr1 (zipWith (+)) perInstance
                aggregated = [map snd scores | (path, bytes) <- files, "<typeOfDataSet>LCI result</typeOfDataSet>" `BC.isInfixOf` BL.toStrict bytes, Just scores <- [M.lookup (T.pack (takeWhile (/= '.') (drop (length ("processes/" :: String)) path))) stated]]
            case aggregated of
                [scores] -> (length rebuilt, and (zipWith (\r a -> abs (r - a) <= 1e-9 * max 1 (abs a)) rebuilt scores)) `shouldBe` (length scores, True)
                other -> expectationFailure ("expected one aggregated dataset, got " <> show (length other))

        it "scores the unit processes at their own values, whatever values the model sets" $ do
            let emittingByWeight db = db{sdbActivities = M.adjust (\a -> a{activityLines = packExchanges (exchanges a <> [withFormula (Just (ExchangeFormula Nothing "10 * weight")) (emitting 2)])}) (part, partFlow) (sdbActivities db)}
            atDefaults <- statedScores <$> scoredExport emittingByWeight []
            atValues <- statedScores <$> scoredExport emittingByWeight [ParameterValue (Just (processIdText (part, partFlow))) "weight" 0.4]
            scoresOf atValues part `shouldBe` scoresOf atDefaults part

        it "states no scores on the unit processes unless asked" $ do
            stated <- statedScores <$> boxExport []
            scoresOf stated part `shouldBe` []

        it "refuses scores on the unit processes without the collection that gives them, and not when they are not asked" $ do
            (statusOf <$> exportAs (asking "ilcd"){derAggregates = Just (AggregatesRequest (sampleB :| []) Nothing Nothing (Just True))}) `shouldReturn` Just 400
            (statusOf <$> exportAs (asking "ilcd"){derAggregates = Just (AggregatesRequest (sampleB :| []) Nothing Nothing (Just False))}) `shouldReturn` Nothing

        it "writes no model whose link has both ends on one side" $
            handModel (sameSide . boxWithBin) [] >>= (`shouldBe` ([], []))

        it "lets the process asked make one unit of its product, written for two, and its second instance the rest" $ do
            (instances, connections) <- handModel boxesForWashing []
            case [factor | (ref, factor) <- instances, ref == UUID.toText box] of
                [first', second'] -> (first', second' > 0) `shouldBe` (0.5, True)
                factors -> expectationFailure ("expected the box twice, got " <> show factors)
            [c | c@(_, flow, _) <- connections, flow == boxFlow] `shouldBe` [(box, boxFlow, washing)]

        it "writes as one line the lines a process takes of one flow from one supplier, so that its model connects them" $ do
            (instances, connections) <- handModel takenTwice []
            map snd instances `shouldBe` [1, 5, 1.07, 2.0e-2]
            connections `shouldBe` [(part, partFlow, box), (granulate, granulateFlow, part), (washing, washingFlow, part)]
            files <- handExport takenTwice []
            [length (filter (BC.isInfixOf (BC.pack ("refObjectId=\"" <> UUID.toString granulateFlow <> "\""))) (BC.lines (BL.toStrict bytes))) | (path, bytes) <- files, path == "processes/" <> UUID.toString part <> ".xml"] `shouldBe` [1]

        it "writes the lines a process takes of one flow apart when the export asks for no model" $ do
            dbm <- handManager takenTwice
            res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "hand" (asking "ilcd"){derMetadata = Just False}))
            files <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . unzipped . getResponse) res
            [length (filter (BC.isInfixOf (BC.pack ("refObjectId=\"" <> UUID.toString granulateFlow <> "\""))) (BC.lines (BL.toStrict bytes))) | (path, bytes) <- files, path == "processes/" <> UUID.toString part <> ".xml"] `shouldBe` [2]

        it "answers 404 for a value set on a process the database does not hold" $
            (statusOf <$> exportAs (asking "ilcd"){derAggregates = Just (AggregatesRequest (sampleB :| []) (Just "plain-indicators") (Just (ModelsRequest [ParameterValue (Just "aa000009-0000-0000-0000-000000000000") "x" 1])) Nothing)}) `shouldReturn` Just 404

        it "refuses a model without the collection that scores its aggregated dataset" $
            (statusOf <$> exportAs (asking "ilcd"){derAggregates = Just (AggregatesRequest (sampleB :| []) Nothing (Just (ModelsRequest [])) Nothing)}) `shouldReturn` Just 400

    describe "a chain through a block of several products kept whole" $ do
        it "computes the chain with the block divided as its file states its shares" $ do
            (carbonOf <$> millChain millDatabase (bakery, bread)) `shouldReturn` Just 11
            (carbonOf <$> millChain millDatabase (feedMill, feed)) `shouldReturn` Just 11

        it "takes the whole block in the model, as many times as the chain runs it, from the product the chain buys" $ do
            files <- millChain millDatabase (feedMill, feed)
            let models = [T.decodeUtf8 (BL.toStrict bytes) | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path]
            [(ref, roundedTo 9 factor) | model <- models, (ref, factor) <- modelInstances model] `shouldBe` [(UUID.toText feedMill, 1), (UUID.toText mill, 5)]
            [c | model <- models, c <- modelConnections model] `shouldBe` [(Just mill, bran, Just feedMill)]
            schemaErrors [(path, BL.toStrict bytes) | (path, bytes) <- files] >>= (`shouldBe` "")

        it "takes the block once for each of its products the chain buys" $ do
            files <- millChain millDatabase (mixer, mix)
            carbonOf files `shouldBe` Just 21
            [roundedTo 9 factor | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path, (ref, factor) <- modelInstances (T.decodeUtf8 (BL.toStrict bytes)), ref == UUID.toText mill] `shouldBe` [1.25, 5]

        it "divides the block at the values asked, which move what the chain buys of it" $ do
            let byWeight db = db{sdbActivities = M.insert (feedMill, feed) (snd (made feedMill feed [linked mill (withFormula (Just (ExchangeFormula Nothing "weight")) (techInput bran 1)), emitting 1])){activityParameters = M.singleton "weight" (Parameter (InputParameter 1 Nothing) Nothing "")} (sdbActivities db)}
            files <- millChainAt (byWeight millDatabase) (feedMill, feed) [ParameterValue (Just (processIdText (feedMill, feed))) "weight" 2]
            carbonOf files `shouldBe` Just 21
            [roundedTo 9 factor | (path, bytes) <- files, "lifecyclemodels/" `isPrefixOf` path, (ref, factor) <- modelInstances (T.decodeUtf8 (BL.toStrict bytes)), ref == UUID.toText mill] `shouldBe` [10]

        it "refuses values that move a line of the block, which only its division could follow" $ do
            -- The mill's carbon dioxide follows a parameter of the database.
            let byYield db = db{sdbParameters = M.singleton "yield" (Parameter (InputParameter 1 Nothing) Nothing ""), sdbActivities = M.adjust (\a -> a{activityLines = packExchanges [if exchangeIsReference ex || isProduct ex then ex else withFormula (Just (ExchangeFormula Nothing "10 * yield")) ex | ex <- exchanges a]}) (mill, flour) (sdbActivities db)}
                isProduct ex = case ex of
                    TechnosphereExchange{techRole = Coproduct} -> True
                    _ -> False
            dbm <- handManager (const (byYield millDatabase))
            res <- runHandler (runApp (envOf dbm) (exportDatabaseHandler "hand" (asking "ilcd"){derMetadata = Just False, derAggregates = Just (AggregatesRequest (processIdText (feedMill, feed) :| []) (Just "plain-indicators") (Just (ModelsRequest [ParameterValue Nothing "yield" 2])) Nothing)}))
            statusOf res `shouldBe` Just 400

        it "declares how the block is divided, and each product's share on every line the products share" $ do
            files <- millChain millDatabase (feedMill, feed)
            case [xml | (path, bytes) <- files, path == "processes/" <> UUID.toString mill <> ".xml", let xml = T.decodeUtf8 (BL.toStrict bytes)] of
                [xml] -> do
                    T.count "<LCIMethodApproaches>Allocation - other explicit assignment</LCIMethodApproaches>" xml `shouldBe` 1
                    -- Each product its own share, the carbon dioxide both.
                    sort [read (T.unpack (T.takeWhile (/= '"') chunk)) :: Double | chunk <- drop 1 (T.splitOn "allocatedFraction=\"" xml)] `shouldBe` [20, 20, 80, 80]
                other -> expectationFailure ("expected the mill's file, got " <> show (length other))

    describe "exportDatabaseHandler (HTTP error mapping)" $ do
        it "returns 404 when the database is not loaded" $ do
            res <- runExport "no-such-db" "simapro"
            case res of
                Left e -> errHTTPCode e `shouldBe` 404
                Right _ -> expectationFailure "expected a 404, got a successful export"

        it "returns 400 for an unknown export format" $ do
            res <- runExport "no-such-db" "not-a-format"
            case res of
                Left e -> errHTTPCode e `shouldBe` 400
                Right _ -> expectationFailure "expected a 400, got a successful export"

    describe "exporting with its metadata" $ do
        it "packages the export when the request says nothing" $
            (filesOf =<< exportAs (asking "ecospold2")) >>= (`shouldContain` ["ro-crate-metadata.json"])

        it "returns the file alone when asked without its metadata" $
            exportAs (asking "ecospold1"){derMetadata = Just False} >>= either (fail . show . errHTTPCode) ((`shouldBe` "<?xml") . BL.take 5 . getResponse)

        it "names the download after the database, the day and the software" $ do
            day <- utctDay <$> getCurrentTime
            res <- exportAs (asking "simapro"){derSoftware = Just "Brightway"}
            either (const Nothing) disposition res
                `shouldBe` Just (T.encodeUtf8 ("attachment; filename=\"" <> T.pack (exportName (DownloadName "sample" day WriteSimaPro (Just brightway) Zipped)) <> "\""))

        it "refuses a software the engine does not list" $
            (statusOf <$> exportAs (asking "ecospold2"){derSoftware = Just "Nowhere"}) `shouldReturn` Just 400

        it "says so when the engine lists no software at all" $
            withSimaProLists $ \dbm -> do
                res <- traverse drained =<< runHandler (runApp (envOf dbm) (exportDatabaseHandler "sample" (asking "ecospold2"){derSoftware = Just "SimaPro"}))
                either (BL.toStrict . errBody) (const "") res `shouldBe` "The engine lists no software: an export cannot be for SimaPro."

        it "refuses a format the software does not take" $
            (statusOf <$> exportAs (asking "ilcd"){derSoftware = Just "Brightway"}) `shouldReturn` Just 400

        it "keeps a name with quotes and slashes out of the header's way" $ do
            day <- utctDay <$> getCurrentTime
            res <- exportAs (asking "ecospold2"){derSoftware = Just "Open \"LCA\"/2"}
            either (const Nothing) disposition res `shouldBe` Just (T.encodeUtf8 ("attachment; filename=\"sample." <> T.pack (show day) <> ".open-lca-2.zip\""))

        it "refuses package and metadata false together" $
            (statusOf <$> exportAs (asking "ecospold2"){derPackage = Just "ro-crate", derMetadata = Just False}) `shouldReturn` Just 400

    describe "DatabaseExportRequest" $ do
        it "refuses a misspelt package rather than export without it" $
            isNothing (A.decode "{\"format\":\"ecospold2\",\"packge\":\"ro-crate\"}" :: Maybe DatabaseExportRequest) `shouldBe` True

        it "reads a request that names no package" $
            (derPackage <$> A.decode "{\"format\":\"ecospold2\"}") `shouldBe` Just Nothing

        it "reads the three kinds of target a request can name its flows after" $
            map (fmap derFlowsLike . A.decode) ["{\"format\":\"simapro\",\"flowsLike\":{\"flowList\":\"a\"}}", "{\"format\":\"simapro\",\"flowsLike\":{\"database\":\"b\"}}", "{\"format\":\"simapro\",\"flowsLike\":{\"methodCollection\":\"c\"}}"]
                `shouldBe` map (Just . Just . FlowsLikeTargets . pure) [LikeFlowList "a", LikeDatabase "b", LikeMethodCollection "c"]

        it "reads several targets, in the order given" $
            (derFlowsLike <$> A.decode "{\"format\":\"simapro\",\"flowsLike\":[{\"methodCollection\":\"c\"},{\"flowList\":\"a\"}]}")
                `shouldBe` Just (Just (FlowsLikeTargets (LikeMethodCollection "c" :| [LikeFlowList "a"])))

        it "refuses an empty list of targets rather than export under the source names" $
            isNothing (A.decode "{\"format\":\"simapro\",\"flowsLike\":[]}" :: Maybe DatabaseExportRequest) `shouldBe` True

        -- An engine of an earlier revision reads one target as one object.
        it "writes a request of one target as one object, and of several as a list" $
            map (A.encode . FlowsLikeTargets) [LikeFlowList "a" :| [], LikeFlowList "a" :| [LikeDatabase "b"]]
                `shouldBe` ["{\"flowList\":\"a\"}", "[{\"flowList\":\"a\"},{\"database\":\"b\"}]"]

        -- Read as absent, a misspelt target would send the export under its source names.
        it "refuses a misspelt kind of target rather than export under the source names" $
            isNothing (A.decode "{\"format\":\"simapro\",\"flowsLike\":{\"flowLsit\":\"a\"}}" :: Maybe DatabaseExportRequest) `shouldBe` True

        -- An engine of an earlier revision reads the request closed: a key it does not know, even null, refuses the export.
        it "leaves out of the request a target it was not given" $
            A.encode (asking "simapro") `shouldBe` "{\"format\":\"simapro\"}"

        it "reads the declarations of a supporting and of a primary dataset" $
            map (fmap (void . derDeclarations) . declaring . T.decodeUtf8 . BL.toStrict) [supportingDeclarations, primaryDeclarations] `shouldBe` [Just (Just ()), Just (Just ())]

        it "refuses a score of 6, a link that is not on the web, an unknown version, a primary dataset without review, a contact without a name, no reviewer, and a reviewer named twice" $
            map
                (isNothing . declaring)
                [ primaryWith "\"score\":1" "\"score\":6"
                , primaryWith "https://example.org" "ftp://example.org"
                , primaryWith "\"ef\":\"3.1\"" "\"ef\":\"3.2\""
                , "{\"owner\":{\"name\":\"Data owner\"},\"profile\":{\"primary\":{\"ef\":\"3.1\",\"rules\":\"pef-method\"}}}"
                , primaryWith "\"name\":\"First reviewer\"" "\"name\":\" \""
                , T.replace "\"reviewers\":[{\"name\":\"First reviewer\",\"email\":\"reviewer@example.org\"},{\"name\":\"Data owner\"}]" "\"reviewers\":[]" (T.decodeUtf8 (BL.toStrict primaryDeclarations))
                , primaryWith "{\"name\":\"Data owner\"}]" "{\"name\":\"Data owner\"},{\"name\":\"Data owner\"}]"
                ]
                `shouldBe` replicate 7 True

        it "reads an overall score that is the mean of the others" $
            isJust (declaring (primaryWith "\"score\":2.25" "\"score\":2.75")) `shouldBe` True

        it "refuses a target naming two kinds at once" $
            isNothing (A.decode "{\"format\":\"simapro\",\"flowsLike\":{\"flowList\":\"a\",\"database\":\"b\"}}" :: Maybe DatabaseExportRequest) `shouldBe` True

        it "reads the request pyvolca sends with every option, from the file its suite compares against" $ do
            bytes <- BL.readFile "test-data/export-requests/ilcd-every-option.json"
            req <- either fail pure (A.eitherDecode bytes :: Either String DatabaseExportRequest)
            ( derFormat req
                , unFlowsLikeTargets <$> derFlowsLike req
                , derSoftware req
                , (\a -> (agrProcesses a, agrCollection a, length . mdrParameters <$> agrModels a, agrUnitScores a)) <$> derAggregates req
                , isJust (derDeclarations req)
                )
                `shouldBe` ( "ilcd"
                           , Just (LikeMethodCollection "EF-3.1" :| [LikeFlowList "fixture", LikeDatabase "agribalyse"])
                           , Just "openLCA"
                           , Just ("aa000001-0000-0000-0000-000000000000_product-a-uuid" :| [], Just "EF-3.1", Just 2, Just True)
                           , True
                           )

    describe "exporting under the names of a target" $ do
        it "sends, without a package, the export and the report on every flow in one zip" $
            withRenamingManager $ \dbm ->
                (filesOf =<< exportLike dbm "ecospold1" (Just False) (LikeFlowList "fixture")) `shouldReturn` ["FLOW-RENAMING.csv", "sample.xml"]

        it "writes the carbon dioxide of the database under the identifier the list gives it" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "fixture")
                report <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . reportOf) res
                let carbon = filter ("Carbon dioxide, fossil" `T.isInfixOf`) (T.lines report)
                (length carbon, all ("5b3c1a52-8f0e-4c55-9d0e-3a0c2f7e9b11" `T.isInfixOf`) carbon) `shouldBe` (1, True)

        it "names in the report the kind of target that renamed each flow" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "fixture")
                report <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . reportOf) res
                filter ("Carbon dioxide, fossil" `T.isInfixOf`) (T.lines report) `shouldSatisfy` all (",flow list fixture," `T.isInfixOf`)

        it "names its flows after an openLCA package of reference flows" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "package")
                report <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . reportOf) res
                let carbon = filter ("Carbon dioxide, fossil" `T.isInfixOf`) (T.lines report)
                (length carbon, all ("7e1f2c3d-4b5a-4c6d-8e9f-0a1b2c3d4e5f" `T.isInfixOf`) carbon) `shouldBe` (1, True)

        it "reads a package of reference flows again once its file is replaced, and writes nothing beside it" $
            withRenamingManagerIn $ \dir dbm -> do
                _ <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "package")
                BL.writeFile (dir </> "reference-flows.zip") (packageWithCarbon "0d4f6e2a-1b3c-4d5e-8f70-a1b2c3d4e5f6")
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "package")
                report <- either (\e -> fail ("expected an export, got " <> show (errHTTPCode e))) (pure . reportOf) res
                beside <- listDirectory dir
                ("0d4f6e2a-1b3c-4d5e-8f70-a1b2c3d4e5f6" `T.isInfixOf` report, sort beside) `shouldBe` (True, ["ElementaryExchanges.xml", "reference-flows.zip"])

        it "puts the report in the package with ro-crate" $
            withRenamingManager $ \dbm -> do
                files <- filesOf =<< exportLike dbm "ecospold1" Nothing (LikeFlowList "fixture")
                files `shouldSatisfy` elem "FLOW-RENAMING.csv"

        it "names its flows after a loaded database" $
            withRenamingManager $ \dbm ->
                (filesOf =<< exportLike dbm "ecospold1" (Just False) (LikeDatabase "sample")) `shouldReturn` ["FLOW-RENAMING.csv", "sample.xml"]

        it "answers 404 for a flow list the configuration does not name" $
            withRenamingManager $ \dbm ->
                (statusOf <$> exportLike dbm "ecospold1" (Just False) (LikeFlowList "nowhere")) `shouldReturn` Just 404

        it "answers 404 for a method collection that is not loaded" $
            withRenamingManager $ \dbm ->
                (statusOf <$> exportLike dbm "ecospold1" (Just False) (LikeMethodCollection "nowhere")) `shouldReturn` Just 404

        it "refuses a database whose licence keeps the flows of its inventory to itself" $
            withRenamingManager $ \dbm ->
                (statusOf <$> exportLike dbm "ecospold1" (Just False) (LikeDatabase "kept")) `shouldReturn` Just 403

        it "lists the configured flow lists by name and description" $
            withRenamingManager $ \dbm ->
                (fmap (map (\l -> (fliName l, fliDescription l))) <$> runHandler (runApp (envOf dbm) flowListsHandler))
                    `shouldReturn` Right [("fixture", Just "Two flows written for the tests"), ("moved", Nothing), ("package", Nothing)]

        it "lists the configured software in their order, formats by the keyword an export names them by" $ do
            let software =
                    [ SoftwareConfig "Reader" (Just "Opens EcoSpold 2 first") (WriteEcoSpold2 :| [WriteEcoSpold1]) (Just "fixture")
                    , SoftwareConfig "Other" Nothing (WriteBrightway :| [WriteSimaPro]) Nothing
                    ]
            dbm <- initDatabaseManager defaultConfig{cfgSoftware = software} NoCache
            (fmap (map (\i -> (siName i, siDescription i, siFormats i, siFlowList i))) <$> runHandler (runApp (envOf dbm) softwareHandler))
                `shouldReturn` Right [("Reader", Just "Opens EcoSpold 2 first", ["ecospold2", "ecospold1"], Just "fixture"), ("Other", Nothing, ["brightway", "simapro"], Nothing)]

        it "lists no software when the configuration names none" $ do
            dbm <- initDatabaseManager defaultConfig NoCache
            (fmap (map siName) <$> runHandler (runApp (envOf dbm) softwareHandler)) `shouldReturn` Right []

        -- The file of a list is read when an export names it, which then says
        -- why it cannot: listing the software does not look at it.
        it "still lists a software whose flow list file is missing" $
            withSystemTempDirectory "software" $ \dir -> do
                dbm <- initDatabaseManager defaultConfig{cfgFlowLists = [FlowListConfig "moved" (dir </> "moved.xml") Nothing], cfgSoftware = [SoftwareConfig "Reader" Nothing (WriteEcoSpold1 :| []) (Just "moved")]} NoCache
                (fmap (map siFlowList) <$> runHandler (runApp (envOf dbm) softwareHandler)) `shouldReturn` Right [Just "moved"]

        it "answers 400 naming the file of a flow list that cannot be read" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "moved")
                (statusOf res, either (BC.isInfixOf "moved.xml" . BL.toStrict . errBody) (const False) res) `shouldBe` (Just 400, True)

        it "names its flows after SimaPro's substance list, under the identifier SimaPro's file read back gives them" $
            withSimaProLists $ \dbm -> do
                let carbonId = UUID.toText (simaProFlowId "Carbon dioxide, fossil" Air Nothing)
                    carbonIn report = filter ("Carbon dioxide, fossil" `T.isInfixOf`) (T.lines report)
                fromCsv <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "simapro")
                fromZip <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "simapro-zip")
                [map (carbonId `T.isInfixOf`) (either (const []) (carbonIn . reportOf) r) | r <- [fromCsv, fromZip]] `shouldBe` [[True], [True]]

        it "answers 400 for a CSV flow list SimaPro did not write" $
            withSimaProLists $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "foreign")
                (statusOf res, either (BC.isInfixOf "The flows of foreign cannot be read from" . BL.toStrict . errBody) (const False) res) `shouldBe` (Just 400, True)

        it "says, among the export's warnings, which flows of the list were left out" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "fixture")
                either (const []) (map snd . getHeaders) res `shouldSatisfy` any (BC.isInfixOf "left%20out")

        it "points nowhere when no note of a package names an item" $
            withRenamingManager $ \dbm -> do
                packaged <- exportLike dbm "ecospold2" (Just True) (LikeFlowList "fixture")
                either (const []) (map snd . getHeaders) packaged `shouldSatisfy` \said -> any (BC.isInfixOf "left%20out") said && not (any (BC.isInfixOf "EXPORT-REPORT.json") said)

        it "says the same notes in the report as in the lines, each with its level" $
            withRenamingManager $ \dbm -> do
                res <- exportLike dbm "ecospold1" (Just False) (LikeFlowList "fixture")
                let headers = either (const []) getHeaders res
                    decoded = A.decodeStrict . urlDecode False =<< lookup "X-Volca-Export-Report" headers
                    lines' = maybe [] (T.splitOn "\n" . T.decodeUtf8 . urlDecode False) (lookup "X-Volca-Export-Warnings" headers)
                fmap (sort . concatMap (T.splitOn "\n" . noteLines) . erNotes) decoded `shouldBe` Just (sort lines')

    describe "encodeExportWarnings" $ do
        it "carries a short list whole" $ do
            let encoded = encodeExportWarnings Nothing ["first thing", "second thing"]
            T.isInfixOf "first" encoded `shouldBe` True
            T.isInfixOf "second" encoded `shouldBe` True
            T.isInfixOf "further" encoded `shouldBe` False

        it "stays small enough to be a header when a writer has thousands to say" $ do
            let plenty = [T.pack ("approximated activity number " <> show n) | n <- [1 :: Int .. 20000]]
            T.length (encodeExportWarnings Nothing plenty) `shouldSatisfy` (< 4096)

        it "says how many it left out rather than dropping them in silence" $ do
            let plenty = [T.pack ("warning " <> show n) | n <- [1 :: Int .. 20000]]
                encoded = encodeExportWarnings Nothing plenty
            T.isInfixOf "warning%201%0A" encoded `shouldBe` True
            T.isInfixOf "further%20warnings" encoded `shouldBe` True

        it "ends on its closing line however many warnings come before, within its budget" $ do
            let plenty = [T.pack ("warning " <> show n) | n <- [1 :: Int .. 20000]]
                encoded = encodeExportWarnings (Just reportPointer) plenty
            T.length encoded `shouldSatisfy` (<= 1000)
            take 1 (reverse (T.splitOn "\n" (T.decodeUtf8 (urlDecode False (T.encodeUtf8 encoded))))) `shouldBe` [reportPointer]

    describe "exportHeaders" $ do
        let note = itemized Changed "3 inputs link to no supplier:" ["a", "b", "c"]
            linesOf h = filter (not . T.null) (maybe [] (T.splitOn "\n" . T.decodeUtf8 . urlDecode False) (lookup "X-Volca-Export-Warnings" (getHeaders h)))
            reportOf h = A.decodeStrict . urlDecode False =<< lookup "X-Volca-Export-Report" (getHeaders h)
        it "in a package, says each note without its items, then where to read them" $ do
            let headers = exportHeaders InTheReport [note] ()
            linesOf headers `shouldBe` ["3 inputs link to no supplier.", reportPointer]
            reportOf headers `shouldBe` Just (ExportReport [ExportNote Changed "3 inputs link to no supplier." [] 3] 0)
        it "with the file alone, keeps the items and points nowhere" $
            linesOf (exportHeaders FirstTen [note] ()) `shouldBe` ["3 inputs link to no supplier:", "  a", "  b", "  c"]
        it "in a package with no note, says nothing" $
            linesOf (exportHeaders InTheReport [] ()) `shouldBe` []
        it "in a package whose notes name nothing, points nowhere" $
            linesOf (exportHeaders InTheReport [changed "2 saved scenarios are not in the export."] ()) `shouldBe` ["2 saved scenarios are not in the export."]

    describe "encodeExportReport" $ do
        let decoded = A.decodeStrict . urlDecode False . T.encodeUtf8 . encodeExportReport
        it "puts the notes a reader may refuse the file over first" $
            fmap (map enLevel . erNotes) (decoded [changed "a change", itemized Refused "a refusal" ["x"], itemized Unlinked "kept names" []])
                `shouldBe` Just [Refused, Unlinked, Changed]

        it "keeps whole notes within the budget, and counts those it leaves out" $ do
            let plenty = [itemized Changed (T.pack ("note " <> show n)) [T.replicate 40 "x"] | n <- [1 :: Int .. 500]]
                encoded = encodeExportReport plenty
            T.length encoded `shouldSatisfy` (<= 3000)
            fmap (\r -> length (erNotes r) + erOmitted r) (decoded plenty) `shouldBe` Just 500
            fmap (all ((== 1) . enCount) . erNotes) (decoded plenty) `shouldBe` Just True

        it "keeps both headers together within 3000 characters, under the 4 kB a proxy allows the headers of an answer" $ do
            let plenty = [itemized Changed (T.pack ("note " <> show n)) [T.replicate 40 "x"] | n <- [1 :: Int .. 500]]
            T.length (encodeExportWarnings Nothing (map noteLines plenty)) + T.length (encodeExportReport plenty) `shouldSatisfy` (<= 3000)
            T.length (encodeExportWarnings (Just reportPointer) (map (enSentence . summary) plenty)) + T.length (encodeExportReport (map summary plenty)) `shouldSatisfy` (<= 3000)

        it "gives every note its sentence before any note its items" $ do
            let long = itemized Refused "14 datasets name a place too long:" [T.replicate 250 (T.pack (show n)) | n <- [1 :: Int .. 14]]
                later = [changed (T.pack ("change " <> show n)) | n <- [1 :: Int .. 8]]
            fmap (\r -> (length (erNotes r), erOmitted r)) (decoded (long : later)) `shouldBe` Just (9, 0)
            fmap (all (null . enItems) . erNotes) (decoded (long : later)) `shouldBe` Just False

        it "keeps a note too long to fit with the items that fit, rather than leaving out every note after it" $ do
            let long = itemized Refused "12 datasets hold a name longer than 255 characters:" [T.replicate 300 (T.pack (show n)) | n <- [1 :: Int .. 12]]
            fmap (\r -> (map (\n -> (enLevel n, length (enItems n) < 10, enCount n)) (erNotes r), erOmitted r)) (decoded [long, changed "a change"])
                `shouldBe` Just ([(Refused, True, 12), (Changed, True, 0)], 0)

-- | A process's identifier as a request names it.
processIdText :: (UUID.UUID, UUID.UUID) -> Text
processIdText (act, prod) = UUID.toText act <> "_" <> UUID.toText prod
