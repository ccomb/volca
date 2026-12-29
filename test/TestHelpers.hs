{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module TestHelpers (
    unitDef,
    dbConfigFor,
    modelDividingBy,
    withScratchDataDir,
    withDataDirAt,
    logOf,
    heldOpen,
    refuseMeta,
    loadSampleDatabase,
    loadSampleDatabaseWithPath,
    withinTolerance,
    assertVectorNear,
    findFlowByName,
    mkDepLookupFromMap,
    linkDatabases,
    withActivityWrittenFor,
    withActivityWrittenForTen,
    rebuilt,
    buildFromSimple,
    mkSolverFromDb,
    supplyChainOf,
    install,
    shippedGeographies,
    shippedHierarchy,
    membersOnly,
    spreadEveryLine,
    spreadEveryLineWith,
    spreadLinesWith,
    drawnByHand,
    statedSpreads,
    everySection,
    documentedBy,
    lostFrom,

    -- * Hand-built databases
    biosphereOf,
    withBiosphere,
    kgUnit,
    units,
    mkActivity,
    mkTechFlow,
    reference,
    techInput,
    wasteInput,
    drained,
    casNumber,

    -- * Authored processes
    createdAs,
    insertKey,
    insertActivity,
) where

import API.Types (StreamedContent (..), SupplyChainResponse)
import Conduit (runConduit, sinkLazy, (.|))
import Servant (Headers, getResponse)

import Config (DatabaseConfig (..), Dependencies (..))
import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Exception (bracket)
import Control.Monad (zipWithM_)
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromRight)
import Data.List (isInfixOf, sortOn)
import qualified Data.Map as M
import qualified Data.Map.Strict as MS
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import Database (Geographies, buildDatabaseWithMatrices, readGeographies)
import Database.Author (AuthoredActivity, ResolvedInsert (..))
import Database.Block (Row (..), rowActivity)
import Database.Cutoffs (gapIndexOf)
import Database.Journal (CreatedProcess (..))
import Database.Loader (loadDatabase)
import Database.Manager (hierarchyFromGeographies)
import qualified Database.Manager as DM
import Database.MatrixBuild (withActivities)
import Draw (Iteration, Seed, drawFactor, drawKey, drawnLineAt, factorValue, iterationHash)
import Geographies (shippedTable)
import Method.Types (Location)
import PackedLines (pack)
import Progress (LogLine (llText), getLogLines)
import Service (SupplyChainFilter, getSupplyChain)
import qualified SharedSolver as SS
import SubstanceRegistry (CASNumber, Cas (..), readCas, validCas)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (IOMode (AppendMode), withFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Types
import UnitConversion (UnitConfig, UnitDef (..), defaultDimensionOrder, defaultUnitConfig, parseDimension)

{- | A unit definition written the way the shipped table writes one: a dimension
expression and a factor.

A hand-written exponent vector is a copy of 'defaultDimensionOrder' with no
author. It keeps parsing the day a slot is added or removed, so an example goes
on comparing a kilogram of its own against a kilogram of the table's and finding
them different dimensions - and only the examples that mix the two notice. Going
through 'parseDimension' leaves the slot list one author.

An expression the parser refuses yields an empty vector, which no unit has, so
it converts with nothing well formed beside it and the example that asked for
it fails. Two refused expressions in one fixture are the hole in that: they
share the empty vector, so they convert into one another at the ratio of their
factors. Only a typo repeated across every row of a fixture reaches it.
-}
unitDef :: Text -> Double -> UnitDef
unitDef dimExpr = UnitDef (fromRight [] (parseDimension defaultDimensionOrder dimExpr))

-- | A biosphere matrix of these rows, that many columns and these entries, which the example says are inside.
biosphereOf :: [BioRow] -> Int -> U.Vector SparseTriple -> Biosphere BioRow
biosphereOf rows columns = either (error . T.unpack) id . biosphereMatrix (V.fromList rows) (fromIntegral columns)

-- | The database with these biosphere rows and entries, its processes the same.
withBiosphere :: [BioRow] -> U.Vector SparseTriple -> Database -> Database
withBiosphere rows entries db = db{dbBiosphere = biosphereOf rows (fromIntegral (dbActivityCount db)) entries}

{- | Run an example with the engine's data directory pointed at a scratch
tree. Anything that writes there - an upload, a copy, an edit journal - then
belongs to the example rather than to the working tree it was run from.
-}
withScratchDataDir :: IO () -> IO ()
withScratchDataDir act =
    withSystemTempDirectory "volca-scratch" $ \dir ->
        withDataDirAt dir act

{- | Run with the engine's data directory at @dir@, then point it back where it
was: the whole run has one of its own (see SpecHook), and an example that
left it unset would have the next ones write into the working tree.
-}
withDataDirAt :: FilePath -> IO a -> IO a
withDataDirAt dir act =
    bracket
        (lookupEnv "VOLCA_DATA_DIR" <* setEnv "VOLCA_DATA_DIR" dir)
        (maybe (unsetEnv "VOLCA_DATA_DIR") (setEnv "VOLCA_DATA_DIR"))
        (const act)

-- | The log lines naming a path, written while the action ran.
logOf :: FilePath -> IO () -> IO [String]
logOf path act = do
    (since, _) <- getLogLines 0
    act
    (_, after) <- getLogLines since
    pure (filter (path `isInfixOf`) (map llText after))

{- | Run while a file cannot be read: held open for writing, it cannot be opened
to be read in the same program, on every platform; a permission would not stop root.
-}
heldOpen :: FilePath -> IO a -> IO a
heldOpen path act = withFile path AppendMode (const act)

-- | Give an upload's @meta.toml@ an allocation the engine no longer reads.
refuseMeta :: FilePath -> IO ()
refuseMeta home = TIO.readFile meta >>= TIO.writeFile meta . T.replace "allocation = \"declared\"" "allocation = \"mass\""
  where
    meta :: FilePath
    meta = home </> "meta.toml"

-- | Load a SAMPLE database for testing
loadSampleDatabase :: String -> IO Database
loadSampleDatabase = loadSampleDatabaseWithPath

-- | Load database from a specific path
loadSampleDatabaseWithPath :: String -> IO Database
loadSampleDatabaseWithPath path = do
    loadResult <- loadDatabase defaultUnitConfig ("test-data/" ++ path)
    case loadResult of
        Left err -> error $ "Failed to load test database: " ++ show err
        Right simpleDb -> buildFromSimple simpleDb

buildFromSimple :: SimpleDatabase -> IO Database
buildFromSimple simpleDb = do
    dbResult <- buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) simpleDb
    case dbResult of
        Left err -> error $ "Failed to build matrix: " ++ show err
        Right db -> return db

-- | Check if two floating point numbers are within tolerance
withinTolerance :: Double -> Double -> Double -> Bool
withinTolerance tolerance expected actual = abs (expected - actual) < tolerance

-- | Assert that a vector is near expected values
assertVectorNear :: String -> Double -> U.Vector Double -> [Double] -> Expectation
assertVectorNear _label tolerance actualVec expectedList = do
    let actual = U.toList actualVec
    length actual `shouldBe` length expectedList
    zipWithM_ (\a e -> withinTolerance tolerance e a `shouldBe` True) actual expectedList

-- | Find a biosphere flow by name in the database (test helper).
findFlowByName :: Database -> Text -> Maybe BiosphereFlow
findFlowByName db name =
    let flows = M.elems (dbBioFlows db)
     in case filter (\f -> T.toLower (bfName f) == T.toLower name) flows of
            (f : _) -> Just f
            [] -> Nothing

{- | Turn a map of loaded (Database, SharedSolver) pairs into the lookup
that the cross-DB solver expects. Replaces the 'noDeps _ = pure Nothing'
stub sprinkled across the test suite.
-}
mkDepLookupFromMap :: MS.Map Text (Database, SS.SharedSolver) -> SS.DepSolverLookup
mkDepLookupFromMap m name = pure (MS.lookup name m)

{- | Build a fresh 'SharedSolver' from a database's technosphere triples.
Lifted from the ad-hoc @mkSolver@ bodies in 'CrossDBSubstitutionSpec' and
'NestedSubstitutionSpec'.
-}
mkSolverFromDb :: Database -> Text -> IO SS.SharedSolver
mkSolverFromDb db name =
    let tech = dbTechnosphereTriples db
        n = fromIntegral (dbActivityCount db)
     in SS.createSharedSolver name tech n

-- | The supply chain of a process as the engine answers it, in a database that links to no other.
supplyChainOf :: Database -> ProcessId -> SupplyChainFilter -> IO SupplyChainResponse
supplyChainOf db pid asked = do
    solver <- mkSolverFromDb db "test-db"
    either (fail . show) pure
        =<< getSupplyChain defaultUnitConfig shippedGeographies (mkDepLookupFromMap MS.empty) (const (pure . gapIndexOf)) db "test-db" solver (processIdToText db pid) asked

{- | Inject a single synthetic cross-DB link from the first activity of
@consumerDb@ to the first activity of @supplierDb@. Required for tests
that need to observe the dep-level substitution recursion without
depending on external fixture data. The coefficient is picked arbitrarily
small (0.1) so the induced dep demand is strictly positive but does not
dominate; unit is inherited from the first activity's refUnit.
-}
linkDatabases ::
    -- | consumer DB (gets the link attached)
    Database ->
    -- | supplier DB
    Database ->
    -- | supplier DB name (stored in cdlSourceDatabase)
    Text ->
    -- | coefficient
    Double ->
    -- | consumer DB with the new link in dbCrossDBLinks
    Database
linkDatabases consumerDb supplierDb supplierName coeff =
    let (consumerAct, consumerProd) = dbProcessIdTable consumerDb V.! 0
        (supplierAct, supplierProd) = dbProcessIdTable supplierDb V.! 0
        link =
            CrossDBLink
                { cdlConsumerActUUID = consumerAct
                , cdlConsumerProdUUID = consumerProd
                , cdlConsumerFlowId = UUID.nil
                , cdlSupplierActUUID = supplierAct
                , cdlSupplierProdUUID = supplierProd
                , cdlCoefficient = coeff
                , cdlExchangeUnit = "kg"
                , cdlFlowName = "synthetic-test-link"
                , cdlLocation = "GLO"
                , cdlSourceDatabase = supplierName
                , cdlTiedAlternatives = []
                , cdlAnswers = Nothing
                }
     in consumerDb{dbCrossDBLinks = link : dbCrossDBLinks consumerDb}

{- | An activity of the database rewritten as the same process stated for ten
units of its reference product instead of one, its inputs unchanged: the case
where the declared amount and the unit a result is counted for part ways.
The matrices stay as they were built; 'rebuilt' brings them in line.
-}
withActivityWrittenForTen :: ProcessId -> Database -> Database
withActivityWrittenForTen = withActivityWrittenFor 10

-- | The same rewrite for any multiple of the reference amount, zero included.
withActivityWrittenFor :: Double -> ProcessId -> Database -> Database
withActivityWrittenFor n pid db =
    db{dbActivities = V.imap (\i act -> if i == fromIntegral pid then written act else act) (dbActivities db)}
  where
    written act = act{activityLines = packExchanges (map (\ex -> if exchangeIsReference ex then ex{techAmount = n * techAmount ex} else ex) (exchanges act))}

-- | The same database with its matrices built again from the activities as they now stand.
rebuilt :: Database -> IO Database
rebuilt = buildFromSimple . toSimpleDatabase

{- | The location table the engine ships, read the way a geography filter reads
it. A fixture would pin a test to itself; this pins it to the answer a user
gets. 'StructuredFiltersSpec' checks the table is actually there, so an empty
one cannot pass unnoticed.
-}
shippedGeographies :: Geographies
shippedGeographies = readGeographies shippedHierarchy

-- | The same table as the hierarchy a link and a score walk.
shippedHierarchy :: M.Map Location [Location]
shippedHierarchy = either (const mempty) hierarchyFromGeographies shippedTable

-- | An own licence that refuses downloads, the case the engine holds back.
membersOnly :: Licence
membersOnly = LicenceOwn OwnLicence{ownText = "Members only", ownRefused = S.singleton Download, ownAttribution = AttributionRequired, ownAcceptance = NoAcceptance}

-- ---------------------------------------------------------------------------
-- Hand-built databases: activities of a kilogram product, exchanges in kg.
-- ---------------------------------------------------------------------------

kgUnit :: UUID
kgUnit = read "00000000-0000-0000-0000-000000000001"

units :: M.Map UUID Unit
units = M.singleton kgUnit (Unit kgUnit "kg" "kg" "")

mkActivity :: Text -> [Exchange] -> Activity
mkActivity name exs =
    Activity
        { activityName = name
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "FR"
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

mkTechFlow :: UUID -> Text -> TechnosphereFlow
mkTechFlow fid name =
    TechnosphereFlow
        { tfId = fid
        , tfName = name
        , tfUnitId = kgUnit
        , tfSynonyms = M.empty
        , tfCAS = CasAbsent
        , tfSubstanceId = Nothing
        }

reference :: UUID -> Exchange
reference fid = (techInput fid 1.0){techRole = ReferenceProduct}

techInput :: UUID -> Double -> Exchange
techInput fid amount =
    TechnosphereExchange
        { techFlowId = fid
        , techAmount = amount
        , techUnitId = kgUnit
        , techRole = Input
        , techActivityLinkId = Nothing
        , techSupplierClaim = ClaimByProduct
        , techLocation = "FR"
        , techComment = Nothing
        , techPedigree = Nothing
        , techFormula = Nothing
        , techShare = Nothing
        , techClassification = M.empty
        , techProperties = noProperties
        , techSpread = Nothing
        }

wasteInput :: UUID -> Double -> Exchange
wasteInput fid amount =
    WasteExchange
        { waFlowId = fid
        , waAmount = amount
        , waUnitId = kgUnit
        , waIsInput = True
        , waActivityLinkId = Nothing
        , waSupplierClaim = ClaimByProduct
        , waLocation = ""
        , waComment = Nothing
        , waPedigree = Nothing
        , waFormula = Nothing
        , waSpread = Nothing
        }

dbConfigFor :: Text -> DatabaseConfig
dbConfigFor name =
    DatabaseConfig
        { dcName = name
        , dcDisplayName = name
        , dcPath = ""
        , dcDescription = Nothing
        , dcLoad = True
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

-- | A system model dividing every block by one property, with no exception.
modelDividingBy :: AllocationProperty -> SystemModel
modelDividingBy prop =
    SystemModel
        { smName = "every block by " <> propertyName prop
        , smVersion = "1.0.0"
        , smDescription = Nothing
        , smDefault = prop
        , smExceptions = []
        , smSubstitutions = []
        , smParameters = []
        , smText = "name = \"every block by " <> propertyName prop <> "\"\nversion = \"1.0.0\"\n\n[allocation]\ndefault = \"" <> propertyName prop <> "\"\n"
        }

-- | Install a database in the manager's loaded set, solver and config included.
install :: DM.DatabaseManager -> Text -> Database -> IO ()
install manager name db = do
    solver <-
        SS.createSharedSolver
            name
            (dbTechnosphereTriples db)
            (fromIntegral (dbActivityCount db))
    atomically $
        modifyTVar' (DM.dmLoadedDbs manager) $
            M.insert
                name
                DM.LoadedDatabase
                    { DM.ldDatabase = db
                    , DM.ldSharedSolver = solver
                    , DM.ldConfig = dbConfigFor name
                    , DM.ldSupplierMapping = Nothing
                    }

-- | An answer written while it is sent, read to its end as a client receives it.
drained :: Headers hs StreamedContent -> IO (Headers hs BL.ByteString)
drained answer = (<$ answer) <$> runConduit (source .| sinkLazy)
  where
    StreamedContent source = getResponse answer

{- | Every line but a product a distribution of its own, the four kinds in
turn, for a writer to write and its reader to read back.
-}
spreadEveryLine :: SimpleDatabase -> SimpleDatabase
spreadEveryLine = spreadEveryLineWith (map (fromRight (error "spread")) [lognormalSpread 1.5, normalSpread 0.1, triangularSpread 0.5 1 2, uniformSpread 0.8 1.2])

-- | Every line but a product one of these distributions, in turn.
spreadEveryLineWith :: [Spread] -> SimpleDatabase -> SimpleDatabase
spreadEveryLineWith kinds sdb = sdb{sdbActivities = M.map (spreadLinesWith kinds) (sdbActivities sdb)}

-- | One activity's lines, but its products, avoided products and zero amounts, stating these spreads in turn.
spreadLinesWith :: [Spread] -> Activity -> Activity
spreadLinesWith kinds act = act{activityLines = pack (zipWith spreadOne (cycle kinds) (exchanges act))}
  where
    spreadOne spread ex
        | exchangeIsProductOutput ex || isAvoided ex || exchangeAmount ex == 0 = ex
        | otherwise = withSpread (Just spread) ex
    isAvoided = \case
        TechnosphereExchange{techRole = AvoidedProduct} -> True
        _ -> False

-- | The distributions of a database's lines, in the numbers of their amounts, rounded past a writer's noise, in order.
statedSpreads :: SimpleDatabase -> [Uncertainty]
statedSpreads sdb = sortOn show [rounded (uncertaintyAt (exchangeAmount ex) s) | act <- M.elems (sdbActivities sdb), ex <- exchanges act, Just s <- [exchangeSpread ex]]
  where
    rounded = \case
        Lognormal m g -> Lognormal (r m) (r g)
        Normal m d -> Normal (r m) (r d)
        Triangular a b c -> Triangular (r a) (r b) (r c)
        Uniform a b -> Uniform (r a) (r b)
    r x = fromIntegral (round (x * 1e9) :: Integer) / 1e9

{- | The database whose drawn lines have their amounts multiplied by their
factors at one iteration, its columns built again as a load builds them: what
a Monte Carlo iteration should answer, reached without its index.
-}
drawnByHand :: UnitConfig -> Seed -> Iteration -> Database -> Database
drawnByHand unitConfig seed iteration db = either (error . show) id (withActivities unitConfig db (M.fromList [(j, scaled j act) | (j, act) <- zip [0 ..] (V.toList (dbActivities db))]))
  where
    scaled :: ProcessId -> Activity -> Activity
    scaled j act = act{activityLines = pack (zipWith (lineAt j act) [0 ..] (exchanges act))}
    lineAt :: ProcessId -> Activity -> Int -> Exchange -> Exchange
    lineAt j act i ex = case (exchangeSpread ex, drawnLineAt (fst (dbProcessIdTable db V.! fromIntegral j)) (exchanges act) i) of
        (Just s, Just drawn) -> withAmount (exchangeAmount ex * factorValue (drawFactor (drawKey (iterationHash seed iteration) drawn) s)) ex
        _ -> ex

{- | A section under each label a reader files documentation under, and under
one no reader knows, each of a text of its own.
-}
everySection :: [DocSection]
everySection =
    [ DocSection label ("About " <> T.toLower label <> ".")
    | label <-
        [ includedProcessesLabel
        , includedActivitiesLabel
        , geographyLabel
        , technologyLabel
        , timePeriodLabel
        , systemModelLabel
        , samplingLabel
        , extrapolationsLabel
        , productionVolumeLabel
        , "Published in"
        , "Sources"
        , "Review"
        , "Review report"
        , "Data sources"
        , "Record"
        , "Generator"
        , "Collection method"
        , "Data treatment"
        , "Verification"
        , "Allocation rules"
        , "System description"
        , "Literature references"
        , "Yields"
        ]
    ]

-- | The database, each of its processes documented by the sections given.
documentedBy :: [DocSection] -> SimpleDatabase -> SimpleDatabase
documentedBy sections db = db{sdbActivities = M.map (\act -> act{activityDocumentation = sections}) (sdbActivities db)}

-- | The texts of the sections some process of the database no longer says anywhere.
lostFrom :: [DocSection] -> SimpleDatabase -> [Text]
lostFrom sections db =
    [ docText section
    | act <- M.elems (sdbActivities db)
    , let said = T.unlines (activityDescription act <> map docText (activityDocumentation act))
    , section <- sections
    , not (docText section `T.isInfixOf` said)
    ]

-- | The CAS registry number a test means.
casNumber :: Text -> CASNumber
casNumber text = fromMaybe (error ("not a CAS number: " <> T.unpack text)) (validCas (readCas text))

-- | A process of one product, created under this identifier.
createdAs :: Text -> AuthoredActivity -> CreatedProcess
createdAs key activity = CreatedProcess{cdActivity = activity, cdWritten = pure key}

-- | The identity of a validated process of one product.
insertKey :: ResolvedInsert -> ProcessRef
insertKey insert = case riRow insert of
    ProcessRow key _ -> key
    WholeRow _ _ -> error "a whole process, where the example writes a process of one product"

insertActivity :: ResolvedInsert -> Activity
insertActivity = rowActivity . riRow
