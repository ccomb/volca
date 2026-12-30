{-# LANGUAGE OverloadedStrings #-}

{- | Sign correctness for waste-treatment scoring across the two reference
conventions Volca's parsers emit:

  * EcoSpold2 (ecoinvent): a treatment's reference is a NEGATIVE technosphere
    output (e.g. -1 kg of the waste it treats) → 'activityNormFactor' = -1.
  * ILCD: a treatment's reference is a POSITIVE 'ReferenceInput' (+1 kg of the
    waste it consumes) → 'activityNormFactor' = +1 (refInputs is abs-summed).

Each convention is self-consistent in a file. A waste OUTPUT meets either one:
inside its database, where a treatment written in words or copied from another
database may be positive, and across databases, where an ecoinvent-style orphan
is resolved to a background treatment via 'findWasteTreatmentAcrossDatabases'.
That last path scores through the dep-demand solve ('accumulateDepDemandsWith'),
NOT the static technosphere triples, and the dep-demand path applies no
input/output sign, only 'cdlCoefficient'. The other way is a technosphere
input reaching such a treatment, which each database reads in its own
'ReferenceConvention'.

A correctly treated 3 kg of waste at 2 kg CO2 / kg MUST contribute +6 kg CO2 in
every case: treating waste adds burden, it never subtracts it.
-}
module WasteTreatmentSignSpec (spec) where

import API.Types (Aggregation (..), AggregationGroup (..), ExchangeWithUnit (..), Substitution (..), SubstitutionScope (..), SupplyChainEntry (..), SupplyChainResponse (..))
import qualified BrightwayExcel.Writer as BE
import Control.Monad (forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.List (elemIndex)
import qualified Data.Map as M
import qualified Data.Map.Strict as MS
import Data.Maybe (fromMaybe)
import Data.Store (decodeEx, encode)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Database (buildDatabaseWithMatrices)
import Database.CrossLinking (LinkingContext (..), buildIndexedDatabaseFromDB, defaultLinkingThreshold, emptyAliasMap)
import Database.Cutoffs (gapIndexOf)
import Database.ExportSupplier (Dependencies (..), Elsewhere (..), noDependencies)
import Database.Loader (GapReport (..), collectStagedDanglingProductNames, defaultBuildInputs, findAllCrossDBLinks, gapReportInPreparation, loadDatabase, loadSimaProCSV)
import Database.MatrixBuild (withActivities)
import Database.Upload (DatabaseFormat (..))
import ILCD.Parser (parseILCDDirectory)
import qualified ILCD.Writer as ILCD
import Matrix (computeInventoryMatrix)
import OlcaPackageFixture (throughPackage)
import Parametric (Setting (..), describeParameterRefusal, instantiate)
import ReadBackFixture (databaseFormats, exportedAs, readBack, throughFile)
import Service (ActivityFilterCore (..), Edges (..), SortOrder (..), SupplyChainFilter (..), buildCrossDBLinkMap, inventoryWithSubsAndDeps, noExclusions, toExchangeWithUnit)
import qualified Service.Aggregate as Agg
import SharedSolver (CrossDBSolution (..), computeInventoryMatrixWithDepsCached)
import qualified SimaPro.Writer as SP
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import System.IO (hClose)
import System.IO.Temp (withSystemTempDirectory, withSystemTempFile)
import Test.Hspec
import TestHelpers (mkDepLookupFromMap, mkSolverFromDb, shippedGeographies, supplyChainOf, withinTolerance)
import Types
import UnitConversion (UnitDef (..), defaultDimensionOrder, defaultUnitConfig, mergeUnitConfigs, mkUnitConfig)

-- | A deterministic UUID from its canonical string form.
mkUUID :: String -> UUID
mkUUID s = fromMaybe UUID.nil (UUID.fromString s)

-- Shared identifiers.
kgU, gU, sU, co2, wW, yY, tA, tB, pA :: UUID
kgU = mkUUID "66666666-6666-6666-6666-666666666666"
gU = mkUUID "66666666-6666-6666-6666-666666666667"
sU = mkUUID "66666666-6666-6666-6666-666666666668"
co2 = mkUUID "55555555-5555-5555-5555-555555555555"
wW = mkUUID "22222222-2222-2222-2222-222222222222"
yY = mkUUID "44444444-4444-4444-4444-444444444444"
tA = mkUUID "11111111-1111-1111-1111-111111111111"
tB = mkUUID "11111111-1111-1111-1111-111111111112"
pA = mkUUID "33333333-3333-3333-3333-333333333333"

emptyActivity :: Activity
emptyActivity =
    Activity
        { activityName = ""
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = "GLO"
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges []
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = noEdition
        , activityQuality = noQualityRating
        }

techEx :: UUID -> Double -> TechRole -> Maybe UUID -> Exchange
techEx flow amt role link =
    TechnosphereExchange
        { techFlowId = flow
        , techAmount = amt
        , techUnitId = kgU
        , techRole = role
        , techActivityLinkId = link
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

co2Emission :: Double -> Exchange
co2Emission amt =
    BiosphereExchange
        { bioFlowId = co2
        , bioAmount = amt
        , bioUnitId = kgU
        , bioDirection = Emission
        , bioLocation = ""
        , bioComment = Nothing
        , bioPedigree = Nothing
        , bioFormula = Nothing
        , bioSpread = Nothing
        }

wasteEx :: Bool -> Maybe UUID -> Double -> Exchange
wasteEx isInput link amt =
    WasteExchange
        { waFlowId = wW
        , waAmount = amt
        , waUnitId = kgU
        , waIsInput = isInput
        , waActivityLinkId = link
        , waSupplierClaim = ClaimByProduct
        , waLocation = ""
        , waComment = Nothing
        , waPedigree = Nothing
        , waFormula = Nothing
        , waSpread = Nothing
        }

{- | A treatment of waste W: reference of W (role + signed amount vary by
convention), emitting 2 kg CO2 per kg treated.
-}
treatment :: TechRole -> Double -> Activity
treatment role amt =
    emptyActivity
        { activityName = "treatment of waste W"
        , activityLines = packExchanges [techEx wW amt role Nothing, co2Emission 2.0]
        }

{- | The same treatment, buying 0.5 kg of product Y to do its job. What the
chain has to report is a quantity consumed, whichever way the reference is
written.
-}
treatmentBuyingY :: TechRole -> Double -> Activity
treatmentBuyingY role amt =
    emptyActivity
        { activityName = "treatment of waste W"
        , activityLines = packExchanges [techEx wW amt role Nothing, techEx yY 0.5 Input (Just pA), co2Emission 2.0]
        }

-- | A plain producer of Y, with no waste of its own.
supplierOfY :: Activity
supplierOfY =
    emptyActivity
        { activityName = "supplier of Y"
        , activityLines = packExchanges [techEx yY 1.0 ReferenceProduct Nothing]
        }

{- | A producer of Y that also emits 3 kg of waste W. @waste@ supplies the
waste exchange (intra-DB link, or orphan for the cross-DB cases).
-}
producer :: Exchange -> Activity
producer waste =
    emptyActivity
        { activityName = "producer of Y"
        , activityLines = packExchanges [techEx yY 1.0 ReferenceProduct Nothing, waste]
        }

co2Flow :: BiosphereFlow
co2Flow = BiosphereFlow co2 "carbon dioxide" kgU M.empty CasAbsent Nothing (Just (Compartment Air Nothing))

wasteFlowDB :: M.Map UUID WasteFlow
wasteFlowDB = M.singleton wW (WasteFlow wW "waste W" kgU M.empty CasAbsent Nothing)

techFlowDB :: M.Map UUID TechnosphereFlow
techFlowDB =
    M.fromList
        [ (wW, TechnosphereFlow wW "waste W" kgU M.empty CasAbsent Nothing)
        , (yY, TechnosphereFlow yY "product Y" kgU M.empty CasAbsent Nothing)
        ]

simpleDB :: M.Map (UUID, UUID) Activity -> SimpleDatabase
simpleDB acts =
    SimpleDatabase
        { sdbActivities = acts
        , sdbTechFlows = techFlowDB
        , sdbBioFlows = M.singleton co2 co2Flow
        , sdbWasteFlows = wasteFlowDB
        , sdbUnits = M.singleton kgU (Unit kgU "kg" "kg" "")
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

buildDB :: T.Text -> M.Map (UUID, UUID) Activity -> IO Database
buildDB name = buildSimple name . simpleDB

buildSimple :: T.Text -> SimpleDatabase -> IO Database
buildSimple name sdb =
    buildDatabaseWithMatrices (BuildInputs defaultUnitConfig mempty ReadDeclared []) sdb
        >>= either (\e -> fail (T.unpack name <> ": " <> T.unpack e)) pure

co2Of :: M.Map UUID Double -> Double
co2Of = M.findWithDefault 0.0 co2

processIdOf :: Database -> (UUID, UUID) -> Maybe ProcessId
processIdOf db key = fromIntegral <$> elemIndex key (V.toList (dbProcessIdTable db))

-- | Intra-DB scoring of one activity's CO2, asked as the functional unit.
scoreOf :: T.Text -> (UUID, UUID) -> M.Map (UUID, UUID) Activity -> IO Double
scoreOf name key = scoreSimple name key . simpleDB

scoreSimple :: T.Text -> (UUID, UUID) -> SimpleDatabase -> IO Double
scoreSimple name key sdb = do
    db <- buildSimple name sdb
    case processIdOf db key of
        Nothing -> fail (T.unpack name <> ": activity not interned")
        Just pid -> co2Of <$> (either (fail . show) pure =<< computeInventoryMatrix db (fromIntegral pid))

-- | What 'Agg.aggregate' answers for an activity asked as the functional unit.
aggregatedOf :: Agg.AggregateParams -> T.Text -> (UUID, UUID) -> M.Map (UUID, UUID) Activity -> IO Aggregation
aggregatedOf params name key acts = do
    db <- buildDB name acts
    case processIdOf db key of
        Nothing -> fail (T.unpack name <> ": activity not interned")
        Just pid -> do
            solver <- mkSolverFromDb db "root"
            agg <-
                Agg.aggregate
                    defaultUnitConfig
                    shippedGeographies
                    (dbBioFlows db)
                    (dbUnits db)
                    db
                    "root"
                    solver
                    (\_ -> pure Nothing)
                    (\_ d -> pure (gapIndexOf d))
                    (processIdToText db (fromIntegral pid))
                    params
            either (fail . show) pure agg

{- | The total the aggregated consumption rows report for an activity asked as
the functional unit. The readout no other test here covers: a quantity stated
as a scaling times a coefficient, whichever way the reference is written.
-}
consumptionTotalOf :: T.Text -> (UUID, UUID) -> M.Map (UUID, UUID) Activity -> IO Double
consumptionTotalOf name key acts =
    aggFilteredTotalPerUnit <$> aggregatedOf (Agg.emptyAggregateParams Agg.ScopeConsumption) name key acts

-- | The exchanges of an activity asked as the functional unit, each flow's amount by name.
directRowsOf :: T.Text -> (UUID, UUID) -> M.Map (UUID, UUID) Activity -> IO (M.Map T.Text Double)
directRowsOf name key acts = do
    agg <- aggregatedOf (Agg.emptyAggregateParams Agg.ScopeDirect){Agg.apGroupBy = Just "name"} name key acts
    pure (M.fromList [(aggKey g, aggQuantityPerUnit g) | g <- aggGroups agg])

{- | The quantity the supply chain reports for the one supplier of an activity
asked as the functional unit.
-}
supplierQuantityOf :: T.Text -> (UUID, UUID) -> M.Map (UUID, UUID) Activity -> IO Double
supplierQuantityOf name key acts = do
    db <- buildDB name acts
    case processIdOf db key of
        Nothing -> fail (T.unpack name <> ": activity not interned")
        Just pid -> do
            entries <- scrSupplyChain <$> supplyChainOf db (fromIntegral pid) noFilter
            case entries of
                [entry] -> pure (sceQuantityPerUnit entry)
                _ -> fail (T.unpack name <> ": expected one supplier, got " <> show (length entries))
  where
    noFilter :: SupplyChainFilter
    noFilter =
        SupplyChainFilter
            ActivityFilterCore
                { afcName = Nothing
                , afcLocation = Nothing
                , afcProduct = Nothing
                , afcClassifications = []
                , afcExcluded = noExclusions
                , afcLimit = Nothing
                , afcOffset = Nothing
                , afcSort = Nothing
                , afcOrder = Forward
                }
            Nothing
            Nothing
            EntriesOnly
            mempty

-- | Intra-DB scoring of the producer's CO2 (single database, static triples).
scoreIntra :: T.Text -> M.Map (UUID, UUID) Activity -> IO Double
scoreIntra name = scoreOf name (pA, yY)

-- | A linking context holding one dependency database.

{- | A dependency whose treatment of W is a product of +1 kg, and which files no
waste flow: as an EcoSpold 1 or SimaPro database is read.
-}
productTreatments :: IO Database
productTreatments = buildSimple "es1-dep" (simpleDB (M.singleton (tA, wW) (treatment ReferenceProduct 1.0))){sdbWasteFlows = M.empty}

-- | 3 kg of waste W sent to the treatment @act@ names, as an authored waste output is.
namedWaste :: UUID -> Exchange
namedWaste act = (wasteEx False (Just act) 3.0){waSupplierClaim = ClaimById act}

ctxWithDep :: T.Text -> Database -> LinkingContext
ctxWithDep depName depDB =
    LinkingContext
        { lcIndexedDatabases = [buildIndexedDatabaseFromDB depName emptySynonymDB depDB]
        , lcSynonymDB = emptySynonymDB
        , lcUnitConfig = defaultUnitConfig
        , lcThreshold = defaultLinkingThreshold
        , lcLocationHierarchy = M.empty
        , lcGeographyPolicy = GeoExact
        , lcSupplierAliases = emptyAliasMap
        }

-- | The cross-DB links the real linker finds for one root activity map.
linksFor :: LinkingContext -> M.Map (UUID, UUID) Activity -> [CrossDBLink]
linksFor = linksReading SignedReferences

linksReading :: ReferenceConvention -> LinkingContext -> M.Map (UUID, UUID) Activity -> [CrossDBLink]
linksReading convention ctx acts = cdlLinks (findAllCrossDBLinks ctx (simpleDB acts){sdbReferenceConvention = convention})

{- | Cross-DB scoring: a root DB whose waste OUTPUT is resolved by the real
linker ('findAllCrossDBLinks') to a treatment in a separate dependency DB, then
scored through the dep-demand solve. Going through the linker (rather than a
hand-built 'CrossDBLink') is the point: that is where the treatment's
reference-sign correction is applied.

@rootLink@ is what the waste output states about its treatment: 'Nothing' for
an output naming none, @tA@ for one naming the dependency's treatment. Both
must reach the same treatment and the same score.

Returns the score and the waste line as the API reports it, so a test can hold
the two against each other: a charged line that reports no treatment is the
same bug read from the other end.
-}
scoreCross :: Maybe UUID -> T.Text -> TechRole -> Double -> IO (Double, ExchangeWithUnit)
scoreCross rootLink = scoreCrossOf SignedReferences (wasteEx False rootLink 3.0)

{- | The same, for a root database reading its lines in @convention@ and
sending its waste as @line@.
-}
scoreCrossOf :: ReferenceConvention -> Exchange -> T.Text -> TechRole -> Double -> IO (Double, ExchangeWithUnit)
scoreCrossOf convention line depName depRole depRefAmount = do
    let rootActs = M.singleton (pA, yY) (producer line)
    rootBase <- buildDB "root" rootActs
    depDB <- buildDB depName (M.singleton (tA, wW) (treatment depRole depRefAmount))
    let rootDB = rootBase{dbCrossDBLinks = linksReading convention (ctxWithDep depName depDB) rootActs}
    case processIdOf rootDB (pA, yY) of
        Nothing -> fail "producer not interned"
        Just pid -> do
            score <- scoreAcross rootDB depName depDB pid
            pure (score, toExchangeWithUnit rootDB (buildCrossDBLinkMap rootDB pid) 0 line)

-- | The CO2 of one root activity, its links to the dependency solved through the dep-demand path.
scoreAcross :: Database -> T.Text -> Database -> ProcessId -> IO Double
scoreAcross rootDB depName depDB pid
    | null (dbCrossDBLinks rootDB) = fail "linker created no cross-DB waste link (matcher did not fire)"
    | otherwise = do
        rootSolver <- mkSolverFromDb rootDB "root"
        depSolver <- mkSolverFromDb depDB depName
        let depLookup = mkDepLookupFromMap (MS.singleton depName (depDB, depSolver))
        either (fail . T.unpack) (pure . co2Of . csInventory)
            =<< computeInventoryMatrixWithDepsCached defaultUnitConfig depLookup rootDB "root" rootSolver pid

{- | The producer sending 3 kg of waste to the ecoinvent treatment it names,
written as a SimaPro file, read back as the engine reads one, linked to the treatment
and scored.
-}
scoreThroughSimaPro :: IO Double
scoreThroughSimaPro =
    scoreReadBack (throughSimaPro noDependencies) (producer (wasteEx False (Just tA) 3.0)) (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))

{- | The producer sending 3 kg of waste to the second of two treatments of a
dependency, through a format naming suppliers: it has to come back to that one.
-}
scoreSentToSecond :: (Dependencies -> SimpleDatabase -> IO SimpleDatabase) -> TechRole -> Double -> IO Double
scoreSentToSecond = scoreWasteSentToSecond (wasteEx False Nothing 3.0)

scoreWasteSentToSecond :: Exchange -> (Dependencies -> SimpleDatabase -> IO SimpleDatabase) -> TechRole -> Double -> IO Double
scoreWasteSentToSecond waste through role refAmount =
    scoreReadBack
        (through (Dependencies (M.singleton (pA, yY, 1) (Elsewhere "eco-dep" "incineration of waste W" "GLO" (referenceSignOf refAmount) [] "" [] Nothing))))
        (producer waste)
        ( M.fromList
            [ ((tA, wW), treatment role refAmount)
            , ((tB, wW), (treatment role refAmount){activityName = "incineration of waste W", activityLines = packExchanges [techEx wW refAmount role Nothing, co2Emission 5.0]})
            ]
        )

-- | A producer of Y written in a format, read back, linked to a dependency holding these treatments, and scored.
scoreReadBack :: (SimpleDatabase -> IO SimpleDatabase) -> Activity -> M.Map (UUID, UUID) Activity -> IO Double
scoreReadBack through root treatments = do
    back <- through (simpleDB (M.singleton (pA, yY) root))
    rootBase <- buildSimple "root" back
    depDB <- buildDB "eco-dep" treatments
    let ctx = (ctxWithDep "eco-dep" depDB){lcGeographyPolicy = GeoGlobal}
        links = cdlLinks (findAllCrossDBLinks ctx back)
        rootDB = rootBase{dbCrossDBLinks = links}
    case [fromIntegral i | (i, act) <- zip [0 :: Int ..] (V.toList (dbActivities rootDB)), activityName act == "producer of Y"] of
        [pid] -> scoreAcross rootDB "eco-dep" depDB pid
        found -> fail ("expected one producer read back, got " <> show (length found))

-- | A way a database writes the reference of a treatment.
data WayToTreat = WayToTreat
    { wtWritten :: T.Text
    , wtRole :: TechRole
    , wtAmount :: Double
    }

waysToTreat :: [WayToTreat]
waysToTreat =
    [ WayToTreat "a product of -1" ReferenceProduct (-1.0)
    , WayToTreat "a product of +1" ReferenceProduct 1.0
    , WayToTreat "a reference input of +1" ReferenceInput 1.0
    ]

-- | A treatment written that way, emitting so much CO2 a kilogram treated.
treating :: WayToTreat -> Double -> Activity
treating way emitted = (treatment (wtRole way) (wtAmount way)){activityLines = packExchanges [techEx wW (wtAmount way) (wtRole way) Nothing, co2Emission emitted]}

{- | The lines sending 3 kg of waste to a treatment written that way: a waste
output, or an input asking the treatment to run, signed as its reference is.
-}
waysToSend :: WayToTreat -> [(String, UUID -> Exchange)]
waysToSend way =
    [ ("a waste given out", namedWaste)
    , ("a waste taken in", \act -> (wasteEx True (Just act) asked){waSupplierClaim = ClaimById act})
    , ("a treatment bought", \act -> (techEx wW asked Input (Just act)){techSupplierClaim = ClaimById act})
    ]
  where
    asked = 3.0 * signum (wtAmount way)

-- | A producer sending twice its load of waste, 3 kg, and emitting a third of what it sends.
producerSendingLoad :: Activity
producerSendingLoad =
    sending
        { activityLines = packExchanges (exchanges sending <> [(co2Emission 1.0){bioFormula = Just (ExchangeFormula Nothing "sent / 3")}])
        , activityParameters = M.singleton "load" Parameter{parameterDefinition = InputParameter 1.5 Nothing, parameterUnit = Nothing, parameterDescription = ""}
        }
  where
    sending = producer (namedWaste tA){waFormula = Just (ExchangeFormula (Just "sent") "2 * load")}

-- | The producer of Y of a database read back, which a format may name after its product.
producerOfY :: Database -> IO ProcessId
producerOfY db = case [pid | (pid, act) <- zip [0 ..] (V.toList (dbActivities db)), activityName act == "producer of Y" || any makesY (exchanges act)] of
    [pid] -> pure pid
    found -> fail ("expected one producer read back, got " <> show (length found))
  where
    makesY ex = exchangeIsReference ex && maybe False (T.isPrefixOf "product Y" . tfName) (M.lookup (exchangeFlowId ex) (dbTechFlows db))

producerScore :: Database -> IO Double
producerScore db = producerOfY db >>= computeInventoryMatrix db >>= either (fail . T.unpack) (pure . sum)

{- | The CO2 of the producer once its treatment, emitting 2 kg a kg, is swapped
for one emitting 5 kg a kg: each of the two in the producer's database or in a
dependency, the swap at the producer alone or at every consumer.
-}
swappedScores :: WayToTreat -> WayToTreat -> IO [(T.Text, Double)]
swappedScores from to = do
    here <- buildDB "root" (M.fromList [sending tA, first', second])
    farSecond <- buildDB "root" (M.fromList [sending tA, first'])
    farFirst <- buildDB "root" (M.fromList [sending tA, second])
    farBoth <- buildDB "root" (M.fromList [sending tA])
    dep <- buildDB "dep" (M.fromList [first', second])
    let linked root = root{dbCrossDBLinks = cdlLinks (findAllCrossDBLinks (ctxWithDep "dep" dep) (toSimpleDatabase root))}
    sequence
        [ (,) place <$> swapped dep root (Substitution (prefixFrom <> pidText tA) (prefixTo <> pidText tB) scope)
        | (place, root, prefixFrom, prefixTo, scope) <-
            [ ("both here", here, "", "", atProducer)
            , ("both here, every consumer", here, "", "", AllConsumers)
            , ("to a dependency", farSecond, "", "dep::", atProducer)
            , ("to a dependency, every consumer", farSecond, "", "dep::", AllConsumers)
            , ("from a dependency", linked farFirst, "dep::", "", atProducer)
            , ("within a dependency", linked farBoth, "dep::", "dep::", atProducer)
            ]
        ]
  where
    sending act = ((pA, yY), producer (namedWaste act))
    first' = ((tA, wW), treatment (wtRole from) (wtAmount from))
    second = ((tB, wW), (treatment (wtRole to) (wtAmount to)){activityLines = packExchanges [techEx wW (wtAmount to) (wtRole to) Nothing, co2Emission 5.0]})
    pidText act = processRefText (ProcessRef act wW)
    atProducer = OneEdge (processRefText (ProcessRef pA yY))

    swapped :: Database -> Database -> Substitution -> IO Double
    swapped dep root swap = do
        rootSolver <- mkSolverFromDb root "root"
        depSolver <- mkSolverFromDb dep "dep"
        pid <- maybe (fail "producer not interned") pure (processIdOf root (pA, yY))
        inventoryWithSubsAndDeps defaultUnitConfig (mkDepLookupFromMap (MS.singleton "dep" (dep, depSolver))) root "root" rootSolver pid [swap]
            >>= either (fail . show) (pure . co2Of . csInventory)

throughSimaPro :: Dependencies -> SimpleDatabase -> IO SimpleDatabase
throughSimaPro deps sdb = do
    bytes <- either (fail . T.unpack) pure (SP.serializeSimaProCSV SP.defaultWriterConfig{SP.wcDependencies = deps} sdb)
    withSystemTempFile "waste-sign.csv" $ \path h -> do
        BS.hPut h bytes
        hClose h
        either (fail . T.unpack) pure =<< loadSimaProCSV (defaultBuildInputs defaultUnitConfig) path

throughILCD :: Dependencies -> SimpleDatabase -> IO SimpleDatabase
throughILCD deps sdb = withSystemTempDirectory "waste-sign-ilcd" $ \dir -> do
    _ <- either (fail . T.unpack) pure =<< ILCD.writeILCDDatabase ILCD.defaultWriteOptions{ILCD.woDependencies = deps} dir sdb
    either (fail . T.unpack) pure =<< parseILCDDirectory defaultUnitConfig ReadDeclared dir

throughBrightway :: Dependencies -> SimpleDatabase -> IO SimpleDatabase
throughBrightway deps sdb = do
    bytes <- either (fail . T.unpack) pure (BE.renderWorkbook BE.defaultWriterConfig{BE.wcDependencies = deps} sdb)
    withSystemTempFile "waste-sign.xlsx" $ \path h -> do
        BL.hPut h bytes
        hClose h
        either (fail . T.unpack) pure =<< loadDatabase defaultUnitConfig path

spec :: Spec
spec = describe "Waste-treatment scoring sign across reference conventions" $ do
    it "intra-DB ecoinvent (negative ReferenceProduct output) scores +6" $ do
        score <-
            scoreIntra
                "intra-eco"
                ( M.fromList
                    [ ((pA, yY), producer (wasteEx False (Just tA) 3.0))
                    , ((tA, wW), treatment ReferenceProduct (-1.0))
                    ]
                )
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- A treatment written in words is a product of +1 kg, and one copied from
    -- an ILCD database takes in +1 kg. The waste output sent to either says
    -- 3 kg to treat, as it does to a treatment of -1 kg.
    forM_ [("a product of +1", ReferenceProduct), ("a reference input of +1", ReferenceInput)] $ \(written, role) -> do
        let sending = M.fromList [((pA, yY), producer (wasteEx False (Just tA) 3.0)), ((tA, wW), treatment role 1.0)]

        it ("intra-DB waste output to a treatment written as " <> T.unpack written <> " scores +6") $ do
            score <- scoreIntra "intra-positive" sending
            withinTolerance 1.0e-9 6.0 score `shouldBe` True

        it ("reports 3 kg sent to a treatment written as " <> T.unpack written) $ do
            quantity <- supplierQuantityOf "chain-positive" (pA, yY) sending
            withinTolerance 1.0e-9 3.0 quantity `shouldBe` True

    it "intra-DB waste output to a treatment taking in its waste, written as an openLCA package and read back, scores +6" $ do
        back <- throughPackage (simpleDB (M.fromList [((pA, yY), producer (wasteEx False (Just tA) 3.0)), ((tA, wW), treatment ReferenceInput 1.0)]))
        score <- scoreSimple "package-taken-in" (pA, yY) back
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- The treatment asked for itself, with no producer sending it anything: one
    -- unit of it is one kilogram treated, and treating a kilogram emits. A
    -- reference declared as a negative output normalizes the column by that
    -- negative amount, so a functional unit of +1 asks for the kilogram to be
    -- produced instead, and every number of the answer comes back reversed.
    it "a treatment whose reference is a negative output scores +2 for itself" $ do
        score <- scoreOf "self-negative-output" (tA, wW) (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        withinTolerance 1.0e-9 2.0 score `shouldBe` True

    it "a treatment whose reference is a positive input scores +2 for itself" $ do
        score <- scoreOf "self-positive-input" (tA, wW) (M.singleton (tA, wW) (treatment ReferenceInput 1.0))
        withinTolerance 1.0e-9 2.0 score `shouldBe` True

    -- The chain of the same treatment: it buys 0.5 kg of Y to treat that
    -- kilogram, so the chain says 0.5 consumed. The chain reads the scaling as
    -- it is, so the 0.5 pins that a treatment's purchase is not reported as a
    -- sale.
    it "reports what a treatment whose reference is a negative output buys" $ do
        quantity <-
            supplierQuantityOf
                "chain-negative-output"
                (tA, wW)
                (M.fromList [((tA, wW), treatmentBuyingY ReferenceProduct (-1.0)), ((pA, yY), supplierOfY)])
        withinTolerance 1.0e-9 0.5 quantity `shouldBe` True

    it "reports what a treatment whose reference is a positive input buys" $ do
        quantity <-
            supplierQuantityOf
                "chain-positive-input"
                (tA, wW)
                (M.fromList [((tA, wW), treatmentBuyingY ReferenceInput 1.0), ((pA, yY), supplierOfY)])
        withinTolerance 1.0e-9 0.5 quantity `shouldBe` True

    it "aggregates the same purchase as a consumption of 0.5" $ do
        total <-
            consumptionTotalOf
                "consumption-negative-output"
                (tA, wW)
                (M.fromList [((tA, wW), treatmentBuyingY ReferenceProduct (-1.0)), ((pA, yY), supplierOfY)])
        withinTolerance 1.0e-9 0.5 total `shouldBe` True

    -- Written for 3.6 kg of waste treated, with 0.5 kg of Y bought for them: one
    -- kilogram treated buys 0.5 / 3.6 of Y, and the reference row reads -1,
    -- still the negative output it was declared as.
    it "divides a negative reference by its magnitude" $ do
        rows <-
            directRowsOf
                "direct-negative-output"
                (tA, wW)
                (M.fromList [((tA, wW), treatmentBuyingY ReferenceProduct (-3.6)), ((pA, yY), supplierOfY)])
        withinTolerance 1.0e-9 (0.5 / 3.6) (M.findWithDefault 0 "product Y" rows) `shouldBe` True
        withinTolerance 1.0e-9 (-1.0) (M.findWithDefault 0 "waste W" rows) `shouldBe` True

    -- The same purchase through every scope: the scaling carries the direction
    -- of one unit and the divisor only its size, so a sign or a divisor that
    -- one scope applied twice would part it from the others.
    it "counts what a treatment written for 3.6 kg buys the same in every scope" $ do
        let acts = M.fromList [((tA, wW), treatmentBuyingY ReferenceProduct (-3.6)), ((pA, yY), supplierOfY)]
        direct <- M.findWithDefault 0 "product Y" <$> directRowsOf "every-scope-direct" (tA, wW) acts
        consumption <- consumptionTotalOf "every-scope-consumption" (tA, wW) acts
        supplyChain <- aggFilteredTotalPerUnit <$> aggregatedOf (Agg.emptyAggregateParams Agg.ScopeSupplyChain) "every-scope-supply-chain" (tA, wW) acts
        mapM_ (\quantity -> withinTolerance 1.0e-9 (0.5 / 3.6) quantity `shouldBe` True) [direct, consumption, supplyChain]

    -- Written for 1 kg of W, of which it eats 0.1 kg itself, with 0.9 kg of Y:
    -- what leaves is 0.9 kg, and one kilogram of that takes 1 kg of Y. The
    -- reference row reads what is made for one delivered, 1 / 0.9.
    it "counts a process eating its own product the same in every scope" $ do
        let selfFed = emptyActivity{activityName = "self-fed W", activityLines = packExchanges [techEx wW 1.0 ReferenceProduct Nothing, techEx wW 0.1 Input (Just tA), techEx yY 0.9 Input (Just pA)]}
            acts = M.fromList [((tA, wW), selfFed), ((pA, yY), supplierOfY)]
            directOf params = aggFilteredTotalPerUnit <$> aggregatedOf params "self-fed-direct" (tA, wW) acts
            directScope = Agg.emptyAggregateParams Agg.ScopeDirect
        direct <- directOf directScope{Agg.apFilterName = Just "product Y"}
        made <- directOf directScope{Agg.apFilterIsReference = Just True}
        consumption <- aggFilteredTotalPerUnit <$> aggregatedOf (Agg.emptyAggregateParams Agg.ScopeConsumption){Agg.apFilterName = Just "product Y"} "self-fed-consumption" (tA, wW) acts
        supplyChain <- aggFilteredTotalPerUnit <$> aggregatedOf (Agg.emptyAggregateParams Agg.ScopeSupplyChain) "self-fed-supply-chain" (tA, wW) acts
        mapM_ (\quantity -> withinTolerance 1.0e-9 1.0 quantity `shouldBe` True) [direct, consumption, supplyChain]
        withinTolerance 1.0e-9 (1.0 / 0.9) made `shouldBe` True

    it "intra-DB ILCD (positive ReferenceInput) scores +6" $ do
        score <-
            scoreIntra
                "intra-ilcd"
                ( M.fromList
                    [ ((pA, yY), producer (wasteEx True (Just tA) 3.0))
                    , ((tA, wW), treatment ReferenceInput 1.0)
                    ]
                )
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- An openLCA package knows one convention, a waste input as the
    -- treatment's reference. Written into it and read back, both databases
    -- must still charge the 3 kg treated.
    it "intra-DB ecoinvent written as an openLCA package and read back scores +6" $ do
        back <- throughPackage (simpleDB (M.fromList [((pA, yY), producer (wasteEx False (Just tA) 3.0)), ((tA, wW), treatment ReferenceProduct (-1.0))]))
        score <- scoreSimple "package-eco" (pA, yY) back
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "intra-DB ILCD written as an openLCA package and read back scores +6" $ do
        back <- throughPackage (simpleDB (M.fromList [((pA, yY), producer (wasteEx True (Just tA) 3.0)), ((tA, wW), treatment ReferenceInput 1.0)]))
        score <- scoreSimple "package-ilcd" (pA, yY) back
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "cross-DB to an ILCD (positive ReferenceInput) treatment scores +6" $ do
        (score, _) <- scoreCross Nothing "ilcd-dep" ReferenceInput 1.0
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- Links to one treatment are summed and read in the treatment's unit.
    it "sends 3 kg to a treatment in kilograms for a waste written as 3000 g" $ do
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        let grams = mergeUnitConfigs [defaultUnitConfig, mkUnitConfig defaultDimensionOrder (M.singleton "g" (UnitDef [if d == "mass" then 1 else 0 | d <- defaultDimensionOrder] 0.001))]
            units = M.fromList [(kgU, Unit kgU "kg" "kg" ""), (gU, Unit gU "g" "g" "")]
            rootActs = M.singleton (pA, yY) (producer (wasteEx False Nothing 3000){waUnitId = gU})
            links = cdlLinks (findAllCrossDBLinks (ctxWithDep "eco-dep" depDB){lcUnitConfig = grams} (simpleDB rootActs){sdbUnits = units})
        [(withinTolerance 1.0e-12 (-3) (cdlCoefficient l), withinTolerance 1.0e-12 (-0.001) (maybe 0 aeFactor (cdlAnswers l))) | l <- links] `shouldBe` [(True, True)]

    it "sends no waste written in seconds to a treatment in kilograms, and says why" $ do
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        let units = M.fromList [(kgU, Unit kgU "kg" "kg" ""), (sU, Unit sU "s" "s" "")]
            stats = findAllCrossDBLinks (ctxWithDep "eco-dep" depDB) (simpleDB (M.singleton (pA, yY) (producer (wasteEx False Nothing 3){waUnitId = sU}))){sdbUnits = units}
        cdlLinks stats `shouldBe` []
        cdlCutoffWasteCount stats `shouldBe` 1
        any (\(UnresolvedProduct blockers) -> M.member UnitIncompatible{uiQueryUnit = "s", uiSupplierUnit = "kg"} blockers) (M.elems (cdlUnresolvedRequests stats)) `shouldBe` True

    -- An EcoSpold 1 or SimaPro database writes its treatments as products of a
    -- positive amount: no waste flow of its own names them. A waste output
    -- naming one is a demand on it, as an input of 3 kg written to it would be.
    it "cross-DB waste output naming a treatment written as a product scores +6" $ do
        let rootActs = M.singleton (pA, yY) (producer (namedWaste tA))
        rootBase <- buildDB "root" rootActs
        depDB <- productTreatments
        let rootDB = rootBase{dbCrossDBLinks = linksFor (ctxWithDep "es1-dep" depDB) rootActs}
        case processIdOf rootDB (pA, yY) of
            Nothing -> fail "producer not interned"
            Just pid -> do
                score <- scoreAcross rootDB "es1-dep" depDB pid
                withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "leaves a named treatment two databases ship, one as a waste and one as a product, ambiguous" $ do
        asWaste <- buildDB "ilcd-dep" (M.singleton (tA, wW) (treatment ReferenceInput 1.0))
        asProduct <- productTreatments
        let ctx = (ctxWithDep "ilcd-dep" asWaste){lcIndexedDatabases = [buildIndexedDatabaseFromDB n emptySynonymDB d | (n, d) <- [("ilcd-dep", asWaste), ("es1-dep", asProduct)]]}
            stats = findAllCrossDBLinks ctx (simpleDB (M.singleton (pA, yY) (producer (namedWaste tA))))
        cdlLinks stats `shouldBe` []
        cdlWasteAmbiguous stats `shouldBe` 1

    it "lists a waste output naming a treatment no database holds among the missing" $ do
        depDB <- productTreatments
        let root = simpleDB (M.singleton (pA, yY) (producer (namedWaste tB)))
            stats = findAllCrossDBLinks (ctxWithDep "es1-dep" depDB) root
        cdlLinks stats `shouldBe` []
        collectStagedDanglingProductNames root (cdlLinks stats) `shouldBe` M.singleton "waste W" 1
        grUnresolvedEdges (gapReportInPreparation "root" M.empty root stats) `shouldBe` 1

    it "leaves a waste output naming no treatment, and matching none, out of the missing" $ do
        depDB <- productTreatments
        let root = simpleDB (M.singleton (pA, yY) (producer (wasteEx False Nothing 3.0)))
            stats = findAllCrossDBLinks (ctxWithDep "es1-dep" depDB) root
        cdlLinks stats `shouldBe` []
        collectStagedDanglingProductNames root (cdlLinks stats) `shouldBe` M.empty
        grUnresolvedEdges (gapReportInPreparation "root" M.empty root stats) `shouldBe` 0

    it "cross-DB to an ecoinvent (negative ReferenceProduct) treatment scores +6" $ do
        (score, _) <- scoreCross Nothing "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- A SimaPro or ILCD database sends its waste as an input of +3 kg, since
    -- its own treatments are positive. Reaching an ecoinvent treatment, whose
    -- reference is -1 kg, that input asks the treatment to run, as it would
    -- in its own file, and charges the 3 kg treated.
    it "cross-DB input of +3 from a database of positive treatments to an ecoinvent treatment scores +6" $ do
        (score, _) <- scoreCrossOf PositiveReferences (techEx wW 3.0 Input Nothing){techLocation = "GLO"} "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "cross-DB input of +3 from a database of positive treatments to an ILCD treatment scores +6" $ do
        (score, _) <- scoreCrossOf PositiveReferences (techEx wW 3.0 Input Nothing){techLocation = "GLO"} "ilcd-dep" ReferenceInput 1.0
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- An EcoSpold 2 database writes the waste it sends to a -1 treatment as an
    -- input of -3 kg, and an input of +3 kg as waste received back: both are
    -- read as written.
    it "cross-DB input of -3 from an EcoSpold 2 database to an ecoinvent treatment scores +6" $ do
        (score, _) <- scoreCrossOf SignedReferences (techEx wW (-3.0) Input Nothing){techLocation = "GLO"} "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- What the SimaPro writer makes of a waste output, an input of +3 kg, is
    -- what the reader charges again.
    it "a waste output sent to an ecoinvent treatment and written as a SimaPro file still scores +6" $ do
        score <- scoreThroughSimaPro
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- By its product alone the waste would come back to the first treatment, at 2 kg CO2 a kg.
    it "a waste sent to the second of two treatments of a dependency comes back to it through SimaPro" $ do
        score <- scoreSentToSecond throughSimaPro ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 15.0 score `shouldBe` True

    it "a waste sent to the second of two treatments of a dependency comes back to it through Brightway" $ do
        score <- scoreSentToSecond throughBrightway ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 15.0 score `shouldBe` True

    -- Brightway reads a line's formula over its amount: the formula turns with it.
    it "a waste whose amount is a formula comes back charged through Brightway" $ do
        score <- scoreWasteSentToSecond (wasteEx False Nothing 3.0){waFormula = Just (ExchangeFormula Nothing "3")} throughBrightway ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 15.0 score `shouldBe` True

    it "a waste sent to a treatment taking in its waste comes back charged through Brightway" $ do
        score <- scoreSentToSecond throughBrightway ReferenceInput 1.0
        withinTolerance 1.0e-9 15.0 score `shouldBe` True

    -- The swap keeps the 3 kg the producer sends: the second treatment, at 5 kg
    -- CO2 a kg, has them to treat, whichever way each of the two writes its reference.
    describe "swapping the treatment a waste is sent to" $
        forM_ [(from, to) | from <- waysToTreat, to <- waysToTreat] $ \(from, to) ->
            it ("sends as much to one written as " <> T.unpack (wtWritten to) <> " as to one written as " <> T.unpack (wtWritten from)) $ do
                scores <- swappedScores from to
                filter (not . withinTolerance 1.0e-9 15.0 . snd) scores `shouldBe` []

    describe "treated in its own database and read back from a file" $
        forM_ [(format, way) | format <- databaseFormats, way <- waysToTreat] $ \(format, way) -> do
            let told what = what <> ", in " <> show format <> ", by a treatment written as " <> T.unpack (wtWritten way)
                through acts = buildDB "kept" (M.fromList acts) >>= throughFile defaultUnitConfig format
                here = treating way 2.0
                there = (treating way 5.0){activityName = "incineration of waste W", activityLocation = "DE"}
            if wtRole way == ReferenceInput && format `elem` [EcoSpold1, EcoSpold2, BrightwayExcel]
                then it (told "a treatment taking in its waste is refused") $ do
                    db <- buildDB "kept" (M.fromList [((pA, yY), producer (namedWaste tA)), ((tA, wW), here)])
                    void (exportedAs defaultUnitConfig format db) `shouldSatisfy` isLeft
                else do
                    forM_ (waysToSend way) $ \(sent, line) ->
                        it (told (sent <> " scores +6")) $ do
                            back <- through [((pA, yY), producer (line tA)), ((tA, wW), here)]
                            producerScore back >>= (`shouldSatisfy` withinTolerance 1.0e-9 6.0)

                    forM_ (waysToSend way) $ \(sent, line) ->
                        it (told (sent <> " comes back to the second of two treatments")) $ do
                            back <- through [((pA, yY), producer (line tB)), ((tA, wW), here), ((tB, wW), there)]
                            producerScore back >>= (`shouldSatisfy` withinTolerance 1.0e-9 15.0)

                    it (told "a waste sent to one of two treatments at one place comes back to it, or is refused") $ do
                        db <- buildDB "kept" (M.fromList [((pA, yY), producer (namedWaste tB)), ((tA, wW), here), ((tB, wW), there{activityLocation = "GLO"})])
                        case exportedAs defaultUnitConfig format db of
                            Left why -> why `shouldSatisfy` T.isInfixOf "waste W"
                            Right file -> readBack defaultUnitConfig format file >>= producerScore >>= (`shouldSatisfy` withinTolerance 1.0e-9 15.0)

                    it (told "a waste whose amount is a formula another line reads keeps both") $ do
                        back <- through [((pA, yY), producerSendingLoad), ((tA, wW), here)]
                        producerScore back >>= (`shouldSatisfy` withinTolerance 1.0e-9 7.0)
                        unless (format == EcoSpold1) $ do
                            pid <- producerOfY back
                            moved <- either (fail . T.unpack . describeParameterRefusal) pure (instantiate back [Setting (Just pid) "load" 3.0])
                            either (fail . T.unpack) pure (withActivities defaultUnitConfig back moved) >>= producerScore >>= (`shouldSatisfy` withinTolerance 1.0e-9 14.0)

    it "a waste sent to the one treatment of a dependency comes back to it through ILCD" $ do
        let sentThere = Dependencies (M.singleton (pA, yY, 1) (Elsewhere "eco-dep" "treatment of waste W" "GLO" NegativeReference [] "" [] Nothing))
        score <- scoreReadBack (throughILCD sentThere) (producer (wasteEx False Nothing 3.0)) (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "refuses in ILCD a waste sent to a dependency when a process of the package takes that waste in" $
        ILCD.writeILCDArchive
            ILCD.defaultWriteOptions{ILCD.woDependencies = Dependencies (M.singleton (pA, yY, 1) (Elsewhere "eco-dep" "incineration of waste W" "GLO" NegativeReference [] "" [] Nothing))}
            (simpleDB (M.fromList [((pA, yY), producer (wasteEx False Nothing 3.0)), ((tA, wW), treatment ReferenceInput 1.0)]))
            `shouldSatisfy` either ("treatment of waste W" `T.isInfixOf`) (const False)

    -- The database counts nothing for this waste: a reader would charge 6 kg CO2 for it.
    forM_ [("names no treatment", Nothing), ("names a treatment found nowhere", Just tB)] $ \(told, link) ->
        it ("refuses in ILCD a waste that " <> told <> " when a process of the package takes that waste in") $
            ILCD.writeILCDArchive
                ILCD.defaultWriteOptions
                (simpleDB (M.fromList [((pA, yY), producer (wasteEx False link 3.0)), ((tA, wW), treatment ReferenceInput 1.0)]))
                `shouldSatisfy` either ("treatment of waste W" `T.isInfixOf`) (const False)

    -- A reader never sends a process's waste to that process.
    it "writes in ILCD the waste a treatment sends to one of a dependency" $ do
        let sent = treatment ReferenceInput 1.0
            passingOn = sent{activityLines = packExchanges (exchanges sent <> [wasteEx False Nothing 0.2])}
            there = Dependencies (M.singleton (tA, wW, length (exchanges sent)) (Elsewhere "eco-dep" "incineration of waste W" "GLO" NegativeReference [] "" [] Nothing))
        void (ILCD.writeILCDArchive ILCD.defaultWriteOptions{ILCD.woDependencies = there} (simpleDB (M.singleton (tA, wW) passingOn)))
            `shouldBe` Right ()

    it "a database keeps how it reads a negative reference through the cache" $ do
        db <- buildDB "cached" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        dbReferenceConvention (decodeEx (encode db{dbReferenceConvention = PositiveReferences})) `shouldBe` PositiveReferences

    it "cross-DB input of +3 from an EcoSpold 2 database to an ecoinvent treatment is a credit of -6" $ do
        (score, _) <- scoreCrossOf SignedReferences (techEx wW 3.0 Input Nothing){techLocation = "GLO"} "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 (-6.0) score `shouldBe` True

    -- An authored waste output states the treatment it goes to. When that
    -- treatment lives in a dependency, naming it must reach the dependency
    -- just as naming nothing does; reading the link as "resolved elsewhere"
    -- cut the waste off with no burden at all.
    it "cross-DB from a waste output that names the dependency's treatment scores +6" $ do
        (score, _) <- scoreCross (Just tA) "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    -- Both halves of the same statement: the treatment charged is the one
    -- reported. Reporting no treatment for a line the score charged says the
    -- burden is missing when it was counted, which is the reading the role
    -- exists to make impossible.
    it "reports the dependency's treatment for the waste output it charged" $ do
        (_, reported) <- scoreCross (Just tA) "eco-dep" ReferenceProduct (-1.0)
        ewuWasteRole reported `shouldBe` Just SentToTreatment
        (T.isPrefixOf "eco-dep::" <$> ewuTargetProcessId reported) `shouldBe` Just True

    -- An input naming an activity no database holds is linked by its product;
    -- the supplier reported must be the one that link charged, not none.
    it "reports the dependency's supplier for an input naming an activity found nowhere" $ do
        (_, reported) <- scoreCrossOf SignedReferences (techEx wW 3.0 Input (Just tB)){techLocation = "GLO"} "eco-dep" ReferenceProduct (-1.0)
        (T.isPrefixOf "eco-dep::" <$> ewuTargetProcessId reported) `shouldBe` Just True

    it "reports the dependency's treatment for an output naming none" $ do
        (_, reported) <- scoreCross Nothing "eco-dep" ReferenceProduct (-1.0)
        ewuWasteRole reported `shouldBe` Just SentToTreatment
        (T.isPrefixOf "eco-dep::" <$> ewuTargetProcessId reported) `shouldBe` Just True

    -- The other half of the same gate: a link the root database resolves in
    -- place is the matrix's business, and a cross-DB link on top would charge
    -- the treatment twice.
    it "a waste output linked inside its own database gets no cross-DB link" $ do
        let rootActs =
                M.fromList
                    [ ((pA, yY), producer (wasteEx False (Just tA) 3.0))
                    , ((tA, wW), treatment ReferenceProduct (-1.0))
                    ]
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        linksFor (ctxWithDep "eco-dep" depDB) rootActs `shouldBe` []

    -- EcoSpold 2 writes the waste it sends as an input of -3 kg naming its
    -- treatment, a demand like any input: the treatment of a dependency
    -- answers it, by its identity or, failing that, by name and unit.
    it "cross-DB waste input of -3 naming the dependency's treatment scores +6 and reports it" $ do
        (score, reported) <- scoreCrossOf SignedReferences (sentWaste tA) "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True
        ewuWasteRole reported `shouldBe` Just SentToTreatment
        (T.isPrefixOf "eco-dep::" <$> ewuTargetProcessId reported) `shouldBe` Just True

    -- The line states GLO: this context knows no geography to read an empty location against.
    it "cross-DB waste input of -3 naming a treatment no dependency ships scores +6 by name" $ do
        (score, reported) <- scoreCrossOf SignedReferences (sentWaste tB){waLocation = "GLO"} "eco-dep" ReferenceProduct (-1.0)
        withinTolerance 1.0e-9 6.0 score `shouldBe` True
        (T.isPrefixOf "eco-dep::" <$> ewuTargetProcessId reported) `shouldBe` Just True

    -- The line is written against a treatment of -1: one of +1 takes it turned.
    it "cross-DB waste input of -3 from an EcoSpold 2 database to an ILCD treatment scores +6" $ do
        (score, _) <- scoreCrossOf SignedReferences (sentWaste tA) "ilcd-dep" ReferenceInput 1.0
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "cross-DB waste input of -3 found by name in an ILCD database scores +6" $ do
        (score, _) <- scoreCrossOf SignedReferences (sentWaste tB){waLocation = "GLO"} "ilcd-dep" ReferenceInput 1.0
        withinTolerance 1.0e-9 6.0 score `shouldBe` True

    it "says a waste input matched by name alone may come from another version" $ do
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        let stats = findAllCrossDBLinks (ctxWithDep "eco-dep" depDB) (simpleDB (M.singleton (pA, yY) (producer (sentWaste tB){waLocation = "GLO"})))
        map afProduct (cdlAttributeFallbacks stats) `shouldBe` ["waste W"]

    it "leaves a waste input naming no treatment cut off" $ do
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        linksFor (ctxWithDep "eco-dep" depDB) (M.singleton (pA, yY) (producer (wasteEx True Nothing (-3.0)))) `shouldBe` []

    it "a waste input linked inside its own database gets no cross-DB link" $ do
        let rootActs =
                M.fromList
                    [ ((pA, yY), producer (sentWaste tA))
                    , ((tA, wW), treatment ReferenceProduct (-1.0))
                    ]
        depDB <- buildDB "eco-dep" (M.singleton (tA, wW) (treatment ReferenceProduct (-1.0)))
        linksFor (ctxWithDep "eco-dep" depDB) rootActs `shouldBe` []

-- | 3 kg of waste W sent to the treatment @treatmentAct@, as EcoSpold 2 writes it.
sentWaste :: UUID -> Exchange
sentWaste treatmentAct = (wasteEx True (Just treatmentAct) (-3.0)){waSupplierClaim = ClaimById treatmentAct}
