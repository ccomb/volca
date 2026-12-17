{-# LANGUAGE OverloadedStrings #-}

{- | Tests for the regionalized LCIA fast path
('fillRegionalActivityWeights' + 'computeRegionalizedLCIAScore').

A self-contained synthetic fixture is built per test so the oracle doesn't
depend on any production database or on the cascade itself: the test reads
the regional CF map directly to compute expected weights.
-}
module RegionalLCIASpec (spec) where

import BioRows (flowsStatingPlace, namePlaces, placeStatedByLine)
import Data.Int (Int32)
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U
import SubstanceRegistry (Cas (..), readCas)
import Test.Hspec

import Method.Explain (flowMatchKind)
import Method.Mapping
import Method.Types (
    Compartment (..),
    FlowDirection (..),
    Location (..),
    MethodCF (..),
 )
import SynonymDB (buildFromPairs, emptySynonymDB, normalizeName)
import TestHelpers (unitDef)
import Types (
    Activity (..),
    BiosphereFlow (..),
    Database (..),
    FlowsByName (..),
    Indexes (..),
    LocationSource (..),
    Medium (..),
    ReferenceConvention (..),
    SparseTriple (..),
    Unit (..),
    byColumn,
    dbBiosphereTriples,
    emptyProductIndex,
    noDates,
    packExchanges,
 )
import qualified Types as VT
import UnitConversion (UnitConfig (..), defaultDimensionOrder, defaultUnitConfig, mkUnitConfig)

-- ---------------------------------------------------------------------------
-- Fixture
-- ---------------------------------------------------------------------------

-- Three activities at three locations, one biosphere flow emitted by each.
-- Biosphere triples: B[F, A1]=10, B[F, A2]=20, B[F, A3]=5.
-- Locations: A1=FR, A2=DE, A3=GLO. No parent hierarchy.

flowUUID :: UUID
flowUUID = mkUUID 1

actUUID :: Int -> UUID
actUUID i = mkUUID (toInteger (1000 + i))

mkUUID :: Integer -> UUID
mkUUID n = UUID.fromWords64 (fromIntegral n) 0

kgUnit :: Unit
kgUnit = Unit{unitId = mkUUID 9, unitName = "kg", unitSymbol = "kg", unitComment = ""}

kgUnitConfig :: UnitConfig
kgUnitConfig =
    mkUnitConfig
        defaultDimensionOrder
        (M.fromList [("kg", unitDef "mass" 1.0)])

testFlow :: BiosphereFlow
testFlow =
    BiosphereFlow
        { bfId = flowUUID
        , bfName = "Carbon dioxide"
        , bfUnitId = unitId kgUnit
        , bfSynonyms = M.empty
        , bfCAS = CasAbsent
        , bfSubstanceId = Nothing
        , bfCompartment = Just (VT.Compartment Air Nothing)
        }

mkActivity :: Text -> Activity
mkActivity loc =
    Activity
        { activityName = "act-" <> loc
        , activityDescription = []
        , activityDocumentation = []
        , activitySynonyms = M.empty
        , activityClassification = M.empty
        , activityLocation = loc
        , activityLocationSource = LocationDeclared
        , activityUnit = "kg"
        , activityLines = packExchanges []
        , activityParameters = M.empty
        , activityNativeType = Nothing
        , activityNativeId = Nothing
        , activityFormulaCheck = Nothing
        , activityDates = noDates
        , activityEdition = VT.noEdition
        , activityQuality = VT.noQualityRating
        }

-- Triples: (bioRow=0, col=i, value=v) for each activity.
mkTriples :: [(Int, Double)] -> U.Vector SparseTriple
mkTriples xs =
    U.fromList [SparseTriple 0 (fromIntegral i) v | (i, v) <- xs]

mkDB :: [(Text, Double)] -> Database
mkDB locsAndEmissions =
    let n = length locsAndEmissions
        activities = V.fromList [mkActivity loc | (loc, _) <- locsAndEmissions]
        actIdx = V.fromList [fromIntegral i :: Int32 | i <- [0 .. n - 1]]
        triples = mkTriples [(i, v) | (i, (_, v)) <- zip [0 ..] locsAndEmissions]
        emptyIdx = Indexes M.empty M.empty M.empty M.empty
     in Database
            { dbProcessIdTable = V.fromList [(actUUID i, mkUUID 0) | i <- [0 .. n - 1]]
            , dbProcessIdLookup = M.empty
            , dbActivityUUIDIndex = M.empty
            , dbProductIndex = emptyProductIndex
            , dbActivities = activities
            , dbTechFlows = M.empty
            , dbBioFlows = M.singleton flowUUID testFlow
            , dbWasteFlows = M.empty
            , dbUnits = M.singleton (unitId kgUnit) kgUnit
            , dbIndexes = emptyIdx
            , dbTechnosphereTriples = U.empty
            , dbBiosphere = byColumn triples
            , dbActivityIndex = actIdx
            , dbBiosphereOrder = V.singleton (VT.BioRow flowUUID Nothing)
            , dbActivityCount = fromIntegral n
            , dbBiosphereCount = 1
            , dbCrossDBLinks = []
            , dbDependsOn = []
            , dbLinkingStats = mempty
            , dbBuiltWith = VT.BuildInputs defaultUnitConfig mempty VT.ReadDeclared []
            , dbDocumentation = VT.noDocumentation
            , dbParameters = M.empty
            , dbSynonymDB = Nothing
            , dbFlowsByName = VT.FlowsByName M.empty
            , dbFlowsByCAS = VT.FlowsByCAS M.empty
            , dbProductSearchIndex = M.empty
            , dbBM25Index = Nothing
            , dbProductSystems = []
            , dbReferenceConvention = SignedReferences
            }

-- Build a method mapping with one regional CF per (location, value), all on
-- the same flow F. ByName so 'mtUuidCF' stays empty – exactly mirrors how
-- EF method CFs (whose UUIDs differ from the database flow UUIDs) get
-- resolved in production: regional cells fill 'mtRegionalizedCF', but the
-- universal broadcast for F remains empty unless a non-regional CF is added.
regionalMappings :: [(Text, Double)] -> [(MethodCF, Maybe Resolution)]
regionalMappings = map (\(loc, v) -> (cf loc v, Just (Resolution testFlow ByName)))
  where
    cf loc v =
        MethodCF
            { mcfFlowRef = flowUUID
            , mcfFlowName = "Carbon dioxide"
            , mcfDirection = Output
            , mcfValue = v
            , mcfCompartment = Nothing
            , mcfCAS = CasAbsent
            , mcfUnit = "kg"
            , mcfConsumerLocation = Just loc
            }

buildTables ::
    Database ->
    M.Map Location [Location] ->
    [(MethodCF, Maybe Resolution)] ->
    MethodTables
buildTables db hier mappings =
    let raw = buildMethodTables mempty defaultUnitConfig M.empty mappings
        withBroadcast =
            fillBroadcastVector kgUnitConfig (dbUnits db) (dbBioFlows db) raw
     in fillRegionalActivityWeights
            kgUnitConfig
            (dbUnits db)
            (dbBioFlows db)
            db
            hier
            withBroadcast

-- A second biosphere flow, one kilogram from every activity, whose factor does
-- not depend on where it happens: the universal side of the same sum.
methaneUUID :: UUID
methaneUUID = mkUUID 2

methaneFlow :: BiosphereFlow
methaneFlow = testFlow{bfId = methaneUUID, bfName = "Methane"}

withUniversalFlow :: Database -> Database
withUniversalFlow db =
    db
        { dbBioFlows = M.insert methaneUUID methaneFlow (dbBioFlows db)
        , dbBiosphereOrder = dbBiosphereOrder db <> V.singleton (VT.BioRow methaneUUID Nothing)
        , dbBiosphereCount = 2
        , dbBiosphere =
            byColumn $
                dbBiosphereTriples db
                    <> U.fromList [SparseTriple 1 (fromIntegral c) 1 | c <- [0 .. fromIntegral (dbActivityCount db) - 1 :: Int]]
        }

-- The first process also emits the flow on a line stating its own place: a
-- row of its own, as the load gives it.
withLineAt :: Text -> Double -> Database -> Database
withLineAt place amount db =
    db
        { dbBiosphereOrder = dbBiosphereOrder db <> V.singleton (VT.BioRow flowUUID (Just place))
        , dbBiosphereCount = dbBiosphereCount db + 1
        , dbBiosphere = byColumn (dbBiosphereTriples db <> U.singleton (SparseTriple (dbBiosphereCount db) 0 amount))
        }

universalMapping :: Double -> [(MethodCF, Maybe Resolution)]
universalMapping v =
    [
        ( MethodCF
            { mcfFlowRef = methaneUUID
            , mcfFlowName = "Methane"
            , mcfDirection = Output
            , mcfValue = v
            , mcfCompartment = Just (Compartment "air" "" "")
            , mcfCAS = CasAbsent
            , mcfUnit = "kg"
            , mcfConsumerLocation = Nothing
            }
        , Just (Resolution methaneFlow ByName)
        )
    ]

-- The same second flow, emitted to a compartment the consumer calls a delayed
-- long-term emission, which 'ExcludeLongTerm' drops.
withLongTermFlow :: Database -> Database
withLongTermFlow db =
    let withFlow = withUniversalFlow db
        delayed = methaneFlow{bfCompartment = Just (VT.Compartment Air (Just "long-term"))}
     in withFlow{dbBioFlows = M.insert methaneUUID delayed (dbBioFlows withFlow)}

-- The rows one database publishes under its regionalized score, by flow name.
contributionRows :: Database -> U.Vector Double -> MethodTables -> [FlowContribution]
contributionRows = contributionRowsUnder IncludeLongTerm

contributionRowsUnder :: LongTermMode -> Database -> U.Vector Double -> MethodTables -> [FlowContribution]
contributionRowsUnder ltMode db scaling tables =
    case regionalizedContributionsCrossDB kgUnitConfig (dbUnits db) (dbBioFlows db) ltMode [Participant "root" db scaling tables] of
        Left err -> error (T.unpack err)
        Right (rows, _unknown) -> sortOn (bfName . fcFlow) rows

-- ---------------------------------------------------------------------------
-- Oracle: independent score over the regional CF map only
-- ---------------------------------------------------------------------------

-- For each biosphere triple, look up the regional CF (with parent fallback)
-- and accumulate per-column weight. No reliance on the cascade or mtBroadcast,
-- so a bug in either won't mask a bug in fillRegionalActivityWeights.
oracleWeights :: Database -> M.Map Location [Location] -> MethodTables -> U.Vector Double
oracleWeights db hier tables = U.generate (fromIntegral (dbActivityCount db)) wForCol
  where
    regional = mtRegionalizedCF tables
    activities = dbActivities db
    actIdx = dbActivityIndex db
    bioFlows = dbBiosphereOrder db
    colToLoc =
        M.fromList
            [ (fromIntegral (actIdx V.! pid), Location (activityLocation (activities V.! pid)))
            | pid <- [0 .. V.length actIdx - 1]
            ]
    wForCol col =
        sum
            [ bioVal * cfFor flow loc
            | SparseTriple flowRow colIdx bioVal <- U.toList (dbBiosphereTriples db)
            , fromIntegral colIdx == col
            , let VT.BioRow flow place = bioFlows V.! fromIntegral flowRow
            , let loc = maybe (M.findWithDefault (Location "") col colToLoc) Location place
            ]
    cfFor flow loc =
        case M.lookup (flow, loc) regional of
            Just (CF v _) -> v
            Nothing ->
                let parents = M.findWithDefault [] loc hier
                 in case [v | p <- parents, Just (CF v _) <- [M.lookup (flow, p) regional]] of
                        (v : _) -> v
                        [] -> 0 -- no fallback used in these fixtures

-- ---------------------------------------------------------------------------
-- Spec
-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    describe "fillRegionalActivityWeights" $ do
        it "matches an independent walk over regional CFs (no parents)" $ do
            -- A1@FR=10, A2@DE=20, A3@GLO=5; regional CFs: FR=2, DE=3, GLO=4.
            -- Expected weights: [10·2, 20·3, 5·4] = [20, 60, 20].
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                tables = buildTables db M.empty mappings
                Just raw = mtRegionalActivityWeights tables
            U.toList (rawWeights raw) `shouldBe` [20, 60, 20]
            U.toList (rawTainted raw) `shouldBe` [0, 0, 0]
            U.toList (rawWeights raw) `shouldBe` U.toList (oracleWeights db M.empty tables)

        it "sums again over other amounts what a build over them sums" $ do
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                other = mkDB [("FR", 10), ("DE", 40), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                Just raw = mtRegionalActivityWeights (buildTables db M.empty mappings)
                Just fresh = mtRegionalActivityWeights (buildTables other M.empty mappings)
            U.toList (rawWeights (reweigh other raw)) `shouldBe` [20, 120, 20]
            U.toList (rawWeights (reweigh other raw)) `shouldBe` U.toList (rawWeights fresh)

        it "walks parent regions when an activity's exact location is absent" $ do
            -- A1@FR, A2@DE; DE has parent EU; CFs: FR=2, EU=7. Activity DE
            -- finds CF via parent walk.
            let db = mkDB [("FR", 10), ("DE", 20)]
                hier = M.fromList [(Location "DE", [Location "EU"])]
                mappings = regionalMappings [("FR", 2), ("EU", 7)]
                tables = buildTables db hier mappings
                Just raw = mtRegionalActivityWeights tables
            -- A1: 10·2 = 20; A2: 20·7 = 140 (via parent EU).
            U.toList (rawWeights raw) `shouldBe` [20, 140]
            U.toList (rawTainted raw) `shouldBe` [0, 0]
            U.toList (rawWeights raw) `shouldBe` U.toList (oracleWeights db hier tables)

        it "reads a line that states its own place at that place, not at its process's" $ do
            -- One process at RER emits 10 kg on a line of its own and 4 kg on
            -- a line stating FR: 10·5 at RER, 4·2 at FR.
            let db = withLineAt "FR" 4 (mkDB [("RER", 10)])
                mappings = regionalMappings [("FR", 2), ("RER", 5)]
                tables = buildTables db M.empty mappings
                Just raw = mtRegionalActivityWeights tables
            U.toList (rawWeights raw) `shouldBe` [58]
            U.toList (rawWeights raw) `shouldBe` U.toList (oracleWeights db M.empty tables)

        it "reads a flow named with its place there, whichever way the located factors reached it" $ do
            -- "Carbon dioxide, FR" from a process at DE, on the row the load
            -- gives it. Factors linked to it by its CAS number fill the grid;
            -- unlinked, they reach it as the copy projected from its name.
            -- Both read France, then its parent when France has none.
            let named name = testFlow{bfName = name, bfCAS = readCas "124-38-9"}
                hier = M.fromList [(Location "DE", [Location "EU"])]
                cf loc v = MethodCF{mcfFlowRef = mkUUID 77, mcfFlowName = "Carbon dioxide", mcfDirection = Output, mcfValue = v, mcfCompartment = Just (Compartment "air" "" ""), mcfCAS = readCas "124-38-9", mcfUnit = "kg", mcfConsumerLocation = loc}
                tables name place how =
                    let flow = named name
                        db = (mkDB [("PL", 10)]){dbBioFlows = M.singleton flowUUID flow, dbBiosphereOrder = V.singleton (VT.BioRow flowUUID (Just place))}
                     in (flow, buildTables db hier (projectRegionalFlows hier emptySynonymDB (dbBioFlows db) [(c, how flow) | c <- [cf (Just "FR") 2, cf (Just "EU") 7, cf (Just "PL") 3, cf Nothing 1]]))
                inGrid name place = fmap (U.toList . rawWeights) (mtRegionalActivityWeights (snd (tables name place (\f -> Just (Resolution f ByCAS)))))
                projected name place = let (flow, t) = tables name place (const Nothing) in cfValue <$> lookupCFForFlow M.empty t flowUUID (Just flow)
            (inGrid "Carbon dioxide, FR" "FR", projected "Carbon dioxide, FR" "FR") `shouldBe` (Just [20], Just 2)
            (inGrid "Carbon dioxide, DE" "DE", projected "Carbon dioxide, DE" "DE") `shouldBe` (Just [70], Just 7)

        it "walks the parents of a line's own place, and names that place in a gap" $ do
            let hier = M.fromList [(Location "DE", [Location "EU"])]
                covered = buildTables (withLineAt "DE" 4 (mkDB [("RER", 10)])) hier (regionalMappings [("EU", 7), ("RER", 5)])
                uncovered = buildTables (withLineAt "CH" 4 (mkDB [("RER", 10)])) hier (regionalMappings [("EU", 7), ("RER", 5)])
            fmap (U.toList . rawWeights) (mtRegionalActivityWeights covered) `shouldBe` Just [10 * 5 + 4 * 7]
            fmap rawMissingPairs (mtRegionalActivityWeights uncovered) `shouldBe` Just [(flowUUID, Location "CH")]

        it "is deterministic: two independent runs produce identical weights" $ do
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                tables1 = buildTables db M.empty mappings
                tables2 = buildTables db M.empty mappings
                Just r1 = mtRegionalActivityWeights tables1
                Just r2 = mtRegionalActivityWeights tables2
            rawWeights r1 `shouldBe` rawWeights r2
            rawTainted r1 `shouldBe` rawTainted r2
            rawMissingPairs r1 `shouldBe` rawMissingPairs r2

    describe "computeRegionalizedLCIAScore" $ do
        it "scores correctly when every activity location has a regional CF" $ do
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 2, 4]
            -- 1·20 + 2·60 + 4·20 = 220.
            computeRegionalizedLCIAScore
                kgUnitConfig
                (dbUnits db)
                (dbBioFlows db)
                IncludeLongTerm
                db
                scaling
                M.empty
                tables
                `shouldBe` Right 220

        it "returns partial Right when a tainted activity column carries non-zero scaling" $ do
            -- F has a regional CF only at FR. A2@DE has B[F,A2]=20 and no
            -- regional/parent/broadcast CF. With scaling[A2]=1, the column
            -- is touched-tainted and contributes 0 to the score (matches
            -- SimaPro behaviour). A1@FR still contributes 1·20=20.
            -- Build-time warnings + 'rawMissingPairs' surface the gap.
            let db = mkDB [("FR", 10), ("DE", 20)]
                mappings = regionalMappings [("FR", 2)]
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 1]
            computeRegionalizedLCIAScore
                kgUnitConfig
                (dbUnits db)
                (dbBioFlows db)
                IncludeLongTerm
                db
                scaling
                M.empty
                tables
                `shouldBe` Right 20

        it "ignores tainted columns whose scaling is zero" $ do
            -- Same fixture as the tainted case, but with scaling[A2]=0.
            -- A2 is still tainted in rawTainted, but the dot product never
            -- touches it (sv == 0 short-circuit), so scoring returns Right.
            let db = mkDB [("FR", 10), ("DE", 20)]
                mappings = regionalMappings [("FR", 2)]
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 0]
            computeRegionalizedLCIAScore
                kgUnitConfig
                (dbUnits db)
                (dbBioFlows db)
                IncludeLongTerm
                db
                scaling
                M.empty
                tables
                `shouldBe` Right 20

    describe "regionalizedContributionsCrossDB" $ do
        it "publishes rows that add up to the score" $ do
            -- The same fixture the score is read from above: A1@FR=10,
            -- A2@DE=20, A3@GLO=5 with CFs 2, 3, 4 and scaling [1, 2, 4],
            -- plus a second flow with one factor wherever it is emitted.
            let db = withUniversalFlow (mkDB [("FR", 10), ("DE", 20), ("GLO", 5)])
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)] <> universalMapping 5
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 2, 4]
                score = computeRegionalizedLCIAScore kgUnitConfig (dbUnits db) (dbBioFlows db) IncludeLongTerm db scaling M.empty tables
                rows = contributionRows db scaling tables
            -- Regional flow: 1·10·2 + 2·20·3 + 4·5·4 = 220.
            -- Universal flow: (1·1 + 2·1 + 4·1)·5 = 35.
            score `shouldBe` Right 255
            sum (map fcContribution rows) `shouldBe` 255
            lookup "Carbon dioxide" [(bfName (fcFlow r), fcContribution r) | r <- rows] `shouldBe` Just 220
            lookup "Methane" [(bfName (fcFlow r), fcContribution r) | r <- rows] `shouldBe` Just 35

        it "carries the factor the score applied, not one of the thirty it could have shown" $ do
            -- One flow, three factors, one row. 220 of impact over the
            -- 1·10 + 2·20 + 4·5 = 70 kilograms emitted.
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 2, 4]
            map fcFactor (contributionRows db scaling tables) `shouldBe` [220 / 70]

        it "under-counts an uncovered location in the row exactly as in the score" $ do
            -- F has a factor at FR only; A2@DE emits 20 kg that nothing
            -- characterizes. The score is 20, and so is the row - over the
            -- 30 kilograms the inventory holds, gap included.
            let db = mkDB [("FR", 10), ("DE", 20)]
                mappings = regionalMappings [("FR", 2)]
                tables = buildTables db M.empty mappings
                scaling = U.fromList [1, 1]
                rows = contributionRows db scaling tables
            map fcContribution rows `shouldBe` [20]
            map fcFactor rows `shouldBe` [20 / 30]

        it "says a factor came from the regional table when no rung of the cascade did" $ do
            -- This flow is characterized only where it occurs, which is what
            -- the cascade cannot replay: without an answer here a row showing
            -- a contribution would claim no factor reached it.
            let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
                mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
                tables = buildTables db M.empty mappings
            flowMatchKind tables flowUUID `shouldBe` Just "regional"
            flowMatchKind tables methaneUUID `shouldBe` Nothing

    describe "exclude_long_term on the regionalized path" $ do
        -- The same fixture as above: a regional flow worth 220 and a second
        -- flow worth 35, the second one emitted to a compartment that makes it
        -- a delayed long-term emission. Dropping it from an inventory cannot
        -- reach a path that reads columns, so the column sums carry it.
        let db = withLongTermFlow (mkDB [("FR", 10), ("DE", 20), ("GLO", 5)])
            mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)] <> universalMapping 5
            tables = buildTables db M.empty mappings
            scaling = U.fromList [1, 2, 4]
            scoreUnder m =
                computeRegionalizedLCIAScore
                    kgUnitConfig
                    (dbUnits db)
                    (dbBioFlows db)
                    m
                    db
                    scaling
                    M.empty
                    tables

        it "counts the delayed emission when the request keeps it" $ do
            scoreUnder IncludeLongTerm `shouldBe` Right 255
            sum (map fcContribution (contributionRowsUnder IncludeLongTerm db scaling tables))
                `shouldBe` 255

        it "leaves it out of the score when the request excludes it" $
            scoreUnder ExcludeLongTerm `shouldBe` Right 220

        it "leaves it out of the rows by the same triples" $ do
            let rows = contributionRowsUnder ExcludeLongTerm db scaling tables
            map (bfName . fcFlow) rows `shouldBe` ["Carbon dioxide"]
            sum (map fcContribution rows) `shouldBe` 220

    describe "regionalizedProcessContributions" $ do
        -- The same fixture: one flow emitted 10 kg at FR, 20 at DE and 5 at
        -- GLO, factors 2, 3 and 4, scaled by 1, 2 and 4.
        let db = mkDB [("FR", 10), ("DE", 20), ("GLO", 5)]
            mappings = regionalMappings [("FR", 2), ("DE", 3), ("GLO", 4)]
            tables = buildTables db M.empty mappings
            scaling = U.fromList [1, 2, 4]
            byProcess m =
                regionalizedProcessContributions
                    kgUnitConfig
                    (dbUnits db)
                    (dbBioFlows db)
                    m
                    db
                    scaling
                    tables

        it "gives each activity the term of the score it is" $
            byProcess IncludeLongTerm
                `shouldBe` Right (M.fromList [(0, 20), (1, 120), (2, 80)])

        it "adds up to the score, by construction" $ do
            let score =
                    computeRegionalizedLCIAScore
                        kgUnitConfig
                        (dbUnits db)
                        (dbBioFlows db)
                        IncludeLongTerm
                        db
                        scaling
                        M.empty
                        tables
            fmap (sum . M.elems) (byProcess IncludeLongTerm) `shouldBe` score
            score `shouldBe` Right 220

        it "leaves out an activity that contributed nothing" $ do
            -- Nothing is demanded of the DE activity, so it is not a row.
            let quiet =
                    regionalizedProcessContributions
                        kgUnitConfig
                        (dbUnits db)
                        (dbBioFlows db)
                        IncludeLongTerm
                        db
                        (U.fromList [1, 0, 4])
                        tables
            fmap M.keys quiet `shouldBe` Right [0, 2]

    describe "a factor named with a place (statedPlaceFactors)" $ do
        -- The method writes ammonia as SimaPro does: "Ammonia" 3.02 without a
        -- place, "Ammonia, FR" 0.857 and "Ammonia, DE" 1.5, places in the name.
        let ammoniaLines = [namedCF "Ammonia" 3.02, namedCF "Ammonia, FR" 0.857, namedCF "Ammonia, DE" 1.5]
        it "is read by a line that states that place, and by nothing else" $ do
            scoreOf (namedTables ammoniaLines [] M.empty (asAmmonia (withLineAt "FR" 4 (mkDB [("RER", 10)])))) `shouldBe` 10 * 3.02 + 4 * 0.857
            scoreOf (namedTables ammoniaLines [] M.empty (asAmmonia (withLineAt "DE" 4 (mkDB [("RER", 10)])))) `shouldBe` 10 * 3.02 + 4 * 1.5
            scoreOf (namedTables ammoniaLines [] M.empty (asAmmonia (withLineAt "IT" 4 (mkDB [("RER", 10)])))) `shouldBe` 14 * 3.02
        it "is read by a line that states its own process's place" $
            scoreOf (namedTables ammoniaLines [] M.empty (asAmmonia (withLineAt "FR" 4 (mkDB [("FR", 10)])))) `shouldBe` 10 * 3.02 + 4 * 0.857
        it "leaves a database whose lines state no place as it was, off the regional path" $ do
            let (_, tables) = namedTables ammoniaLines [] M.empty (asAmmonia (mkDB [("FR", 10), ("DE", 10)]))
            mtStatedPlaceCF tables `shouldBe` M.empty
            isJust (mtRegionalActivityWeights tables) `shouldBe` False
            M.lookup flowUUID (mtBroadcast tables) `shouldBe` Just 3.02
        it "gives way to a factor written at the place, and is read before a wider place's" $ do
            let located v loc = (namedCF "Ammonia" v){mcfConsumerLocation = Just loc}
                hier = M.fromList [(Location "FR", [Location "RER"])]
                db = asAmmonia (withLineAt "FR" 4 (mkDB [("DE", 10)]))
            scoreOf (namedTables ammoniaLines [located 2 "FR"] hier db) `shouldBe` 10 * 3.02 + 4 * 2
            scoreOf (namedTables ammoniaLines [located 7 "RER"] hier db) `shouldBe` 10 * 3.02 + 4 * 0.857
        it "walks up from a line's place to the place a name carries" $ do
            let hier = M.fromList [(Location "FR-IDF", [Location "FR"])]
            scoreOf (namedTables ammoniaLines [] hier (asAmmonia (withLineAt "FR-IDF" 4 (mkDB [("RER", 10)])))) `shouldBe` 10 * 3.02 + 4 * 0.857
        it "names no place for GLO or RoW, nor for a flow an exception takes back" $ do
            let stated = S.singleton flowUUID
                tableOf = statedPlaceFactors (SynonymSearch emptySynonymDB (byNameOf (M.singleton flowUUID ammoniaFlow)) mempty) stated
            tableOf [namedCF "Ammonia, GLO" 1, namedCF "Ammonia, RoW" 1] `shouldBe` M.empty
            tableOf [namedCF "Ammonia, FR" 0.857, namedCF "!ammonia*" 0] `shouldBe` M.empty
        it "reaches the flows of the name and of its synonyms, at every subcompartment that reads the line" $ do
            let urban = ammoniaFlow{bfId = mkUUID 2, bfCompartment = Just (VT.Compartment Air (Just "urban air close to ground"))}
                nh3 = ammoniaFlow{bfId = mkUUID 3, bfName = "NH3"}
                both = M.fromList [(bfId f, f) | f <- [ammoniaFlow, urban]]
                tableOf syn flows = statedPlaceFactors (SynonymSearch syn (byNameOf flows) mempty) (M.keysSet flows)
                allThree = M.insert (bfId nh3) nh3 both
            M.keys (tableOf emptySynonymDB both [namedCF "Ammonia, FR" 0.857]) `shouldBe` [(flowUUID, Location "FR"), (mkUUID 2, Location "FR")]
            M.map cfValue (tableOf (buildFromPairs [("Ammonia", "NH3")]) allThree [namedCF "Ammonia, FR" 0.857])
                `shouldBe` M.fromList [((flowUUID, Location "FR"), 0.857), ((mkUUID 2, Location "FR"), 0.857), ((mkUUID 3, Location "FR"), 0.857)]
            -- A flow both reach reads the line of its own name.
            M.lookup (mkUUID 3, Location "FR") (M.map cfValue (tableOf (buildFromPairs [("Ammonia", "NH3")]) allThree [namedCF "Ammonia, FR" 0.857, namedCF "NH3, FR" 0.5]))
                `shouldBe` Just 0.5
        it "takes no place from a line of a flow whose name carries one" $ do
            let named = ammoniaFlow{bfName = "Ammonia, FR"}
            placeStatedByLine (namePlaces (M.singleton flowUUID named)) (VT.BioRow flowUUID (Just "DE")) `shouldBe` Nothing
            placeStatedByLine (namePlaces (M.singleton flowUUID ammoniaFlow)) (VT.BioRow flowUUID (Just "DE")) `shouldBe` Just "DE"
        it "says which stated places the method names no factor at, for a substance it names places for" $ do
            let unnamedAt place = statedPlacesUnnamed M.empty db (snd (namedTables ammoniaLines [] M.empty db))
                  where
                    db = asAmmonia (withLineAt place 4 (mkDB [("RER", 10)]))
            unnamedAt "IT" `shouldBe` [(flowUUID, Location "IT")]
            unnamedAt "FR" `shouldBe` []

    describe "a flow the method's package defines (lendsToPackageFlow)" $ do
        -- "butene" stands for a flow the package lists and no category charges
        -- in air; "1-butene" is another flow of the package, with a factor.
        let butene = mkUUID 81
            oneButene = mkUUID 82
            flowNamed uid name = testFlow{bfId = uid, bfName = name, bfCAS = readCas "106-98-9"}
            line ref name loc = MethodCF{mcfFlowRef = ref, mcfFlowName = name, mcfDirection = Output, mcfValue = 2, mcfCompartment = Just (Compartment "air" "" ""), mcfCAS = readCas "106-98-9", mcfUnit = "kg", mcfConsumerLocation = loc}
            inPackage uids = Placing mempty mempty{mvPackageFlows = S.fromList uids}
            universal placing flow how = buildMethodTables placing defaultUnitConfig M.empty [(line oneButene "1-butene" Nothing, Just (Resolution flow how))]
            readBy tables flow = cfValue <$> lookupCFForFlow M.empty tables (bfId flow) (Just flow)
        it "reads no other flow's factor by name, and says the loan was declined" $ do
            let namesake = flowNamed butene "1-butene"
                tables = universal (inPackage [butene, oneButene]) (flowNamed oneButene "1-butene") ByUUID
            readBy tables namesake `shouldBe` Nothing
            [rung | (rung, RungHit _) <- cascadeTrail M.empty tables (M.singleton butene namesake) butene] `shouldBe` []
            [rung | (rung, RungDeclined DefinedByPackage) <- cascadeTrail M.empty tables (M.singleton butene namesake) butene] `shouldNotBe` []
        it "keeps its own line, and leaves a flow outside the package its loan" $ do
            let tables = universal (inPackage [butene, oneButene]) (flowNamed oneButene "1-butene") ByUUID
            readBy tables (flowNamed oneButene "1-butene") `shouldBe` Just 2
            readBy tables (flowNamed (mkUUID 83) "1-butene") `shouldBe` Just 2
            readBy (universal mempty (flowNamed oneButene "1-butene") ByUUID) (flowNamed butene "1-butene") `shouldBe` Just 2
        it "still reads a line written for it on purpose: a proxy edge, a wildcard" $ do
            let flow = flowNamed butene "butene"
                attached how = buildMethodTables (inPackage [butene]) defaultUnitConfig M.empty [(line oneButene "1-butene" Nothing, Just (Resolution flow how))]
            readBy (attached ByProxy) flow `shouldBe` Just 2
            readBy (attached ByPattern) flow `shouldBe` Just 2
            readBy (attached BySynonym) flow `shouldBe` Nothing
        it "reads no other flow's located line, whatever strategy attached it" $ do
            let flow = flowNamed butene "butene"
                located how ref = buildMethodTables (inPackage [butene]) defaultUnitConfig M.empty [(line ref "1-butene" (Just "FR"), Just (Resolution flow how))]
            -- A namesake copy keeps the strategy of the line it was copied from ('spreadLocatedRows').
            M.keys (mtRegionalizedCF (located ByUUID oneButene)) `shouldBe` []
            M.keys (mtRegionalizedCF (located BySynonym oneButene)) `shouldBe` []
            M.keys (mtRegionalizedCF (located ByUUID butene)) `shouldBe` [(butene, Location "FR")]
        it "reads no other flow's located lines through its CAS number" $ do
            -- Methane's own located line keeps the database on the regional
            -- path, where butene's row falls back on the lines its CAS reaches.
            let flow = flowNamed flowUUID "butene"
                db = withUniversalFlow (mkDB [("FR", 10)]){dbBioFlows = M.singleton flowUUID flow}
                methaneAt = (line methaneUUID "Methane" (Just "FR")){mcfValue = 3, mcfCAS = CasAbsent}
                mappings = [(line oneButene "1-butene" (Just "FR"), Just (Resolution flow ByCAS)), (methaneAt, Just (Resolution methaneFlow ByUUID))]
                weights placing =
                    let raw = buildMethodTables placing defaultUnitConfig M.empty mappings
                     in fmap (U.toList . rawWeights) (mtRegionalActivityWeights (fillRegionalActivityWeights kgUnitConfig (dbUnits db) (dbBioFlows db) db M.empty (fillBroadcastVector kgUnitConfig (dbUnits db) (dbBioFlows db) raw)))
            weights mempty `shouldBe` Just [23]
            weights (inPackage [flowUUID]) `shouldBe` Just [3]
  where
    namedCF :: Text -> Double -> MethodCF
    namedCF name v =
        MethodCF
            { mcfFlowRef = mkUUID 77
            , mcfFlowName = name
            , mcfDirection = Output
            , mcfValue = v
            , mcfCompartment = Just (Compartment "air" "" "")
            , mcfCAS = readCas "7664-41-7"
            , mcfUnit = "kg"
            , mcfConsumerLocation = Nothing
            }

ammoniaFlow :: BiosphereFlow
ammoniaFlow = testFlow{bfName = "ammonia", bfCAS = readCas "7664-41-7"}

asAmmonia :: Database -> Database
asAmmonia db = db{dbBioFlows = M.singleton flowUUID ammoniaFlow}

byNameOf :: M.Map UUID BiosphereFlow -> FlowsByName
byNameOf flows = FlowsByName (M.fromListWith (<>) [(normalizeName (bfName f), [f]) | f <- M.elems flows])

{- | The tables a database is scored with under a method that names places:
the lines without a place matched to the flows of their name, the located
lines given, and the factors the lines that state a place read.
-}
namedTables :: [MethodCF] -> [MethodCF] -> M.Map Location [Location] -> Database -> (Database, MethodTables)
namedTables cfs located hier db =
    let flows = dbBioFlows db
        byName = byNameOf flows
        matched = [(cf, Just (Resolution f ByName)) | cf <- cfs <> located, f <- M.findWithDefault [] (normalizeName (mcfFlowName cf)) (unFlowsByName byName)]
        raw = (buildMethodTables mempty defaultUnitConfig M.empty matched){mtStatedPlaceCF = statedPlaceFactors (SynonymSearch emptySynonymDB byName mempty) (flowsStatingPlace db) cfs}
     in (db, fillRegionalActivityWeights kgUnitConfig (dbUnits db) flows db hier (fillBroadcastVector kgUnitConfig (dbUnits db) flows raw))

-- | What a database's one column scores: the regional weights if it has any, else the broadcast over its rows.
scoreOf :: (Database, MethodTables) -> Double
scoreOf (db, tables) = case mtRegionalActivityWeights tables of
    Just raw -> U.sum (rawWeights raw)
    Nothing -> sum [v * M.findWithDefault 0 (VT.brFlow (dbBiosphereOrder db V.! fromIntegral r)) (mtBroadcast tables) | SparseTriple r _ v <- U.toList (dbBiosphereTriples db)]
