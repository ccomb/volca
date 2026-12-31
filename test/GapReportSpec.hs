{-# LANGUAGE OverloadedStrings #-}

{- | Supplier-gap report tests.

A consumer database demands four products: one satisfied internally, one
supplied by a cross-DB background, and three genuine gaps of different kinds –
a nil-link product the matcher can't place ('GapBlocked'), a non-nil source
identity no dependency ships ('GapDanglingIdentity'), and an unlinked waste
input ('GapWasteInput'). The report must count edges exactly, aggregate per
(name, location, unit), rank by demanding edges, and name the top consumers.
-}
module GapReportSpec (spec) where

import Control.Monad (forM, forM_, void)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Data.UUID (UUID)
import qualified Data.UUID as UUID
import SubstanceRegistry (Cas (..))
import Test.Hspec

import API.DatabaseHandlers (gapReportToAPI)
import API.Types (GapConsumerAPI (..), GapEntryAPI (..), GapReportAPI (..))
import Database.Block (processesAlone, resolveRow)
import Database.CrossLinking (
    AliasKey (..),
    AliasMap (..),
    AliasSupplier (..),
    AliasTarget (..),
    Direction (..),
    IndexedDatabase,
    LinkingContext (..),
    buildIndexedDatabase,
    emptyAliasMap,
 )
import Database.Edit (MissingRequest (..), supplyEdits)
import Database.Loader (
    CrossDBLinkingStats (..),
    GapConsumer (..),
    GapEntry (..),
    GapReason (..),
    GapReport (..),
    collectDanglingProductNames,
    countAnsweredDemands,
    countUnlinkedExchanges,
    demandsOnce,
    findAllCrossDBLinks,
    findLinksOf,
    gapReportForLoaded,
    gapReportInPreparation,
    relinkSimpleDatabase,
 )
import SharedSolver (CrossDBSolution (..), DepSolverLookup, computeInventoryMatrixWithDepsCached)
import SynonymDB (emptySynonymDB)
import TestHelpers (kgUnit, mkActivity, mkDepLookupFromMap, mkSolverFromDb, mkTechFlow, reference, techInput, units, wasteInput, withinTolerance)
import Types (
    AllocationProperty (..),
    Block,
    BlockKey (..),
    BlockerReason (..),
    CrossDBLink (..),
    Database (..),
    Exchange (..),
    GeographyPolicy (..),
    LinkBlocker (..),
    ProcessRef (..),
    ReferenceConvention (..),
    SimpleDatabase (..),
    SupplierClaim (..),
    SupplierRequest (..),
    UnresolvedProduct (..),
    WasteFlow (..),
    findProcessId,
    noDocumentation,
    processRefText,
    toSimpleDatabase,
    upDemands,
 )
import UnitConversion (defaultUnitConfig)
import WholeProcessFixture (beetFarm, boiler, driedPulp, factoryId, kitchen, kitchenLacking, kitchenOf, megajoule, molasses, neighbours, sharedAt, sugarFactory, suppliedBy, treatment, whiteSugar, withProduct)

-- ---------------------------------------------------------------------------
-- UUID helpers: readable fixed identifiers.
-- ---------------------------------------------------------------------------

u :: String -> UUID
u suffix = read ("00000000-0000-0000-0000-0000000000" <> suffix)

breadFlow, cakeFlow, flourFlow, waterFlow, sugarFlow, wasteFlow :: UUID
breadFlow = u "02"
cakeFlow = u "03"
flourFlow = u "04"
waterFlow = u "05"
sugarFlow = u "06"
wasteFlow = u "07"

actBread, actCake, actSupplier, ghostAct :: UUID
actBread = u "0a"
actCake = u "0b"
actSupplier = u "0c"
ghostAct = u "0d" -- named by a dangling activityLinkId, shipped by nobody

-- ---------------------------------------------------------------------------
-- Fixture building blocks
-- ---------------------------------------------------------------------------

{- | Consumer database. Demands (7 supplier demands in total):

* bread activity: flour ×2 (1.0 + 2.0), water ×1 (3.0),
  sugar ×1 (0.5, non-nil link to 'ghostAct'), waste input ×1 (0.25)
* cake activity: flour ×1 (4.0), bread ×1 (1.0, resolved internally)
-}
consumerDB :: SimpleDatabase
consumerDB =
    SimpleDatabase
        { sdbActivities =
            M.fromList
                [ ((actBread, breadFlow), mkActivity "bread baking" breadExchanges)
                , ((actCake, cakeFlow), mkActivity "cake baking" cakeExchanges)
                ]
        , sdbTechFlows =
            M.fromList
                [ (breadFlow, mkTechFlow breadFlow "bread")
                , (cakeFlow, mkTechFlow cakeFlow "cake")
                , (flourFlow, mkTechFlow flourFlow "flour")
                , (waterFlow, mkTechFlow waterFlow "water")
                , (sugarFlow, mkTechFlow sugarFlow "sugar")
                ]
        , sdbBioFlows = M.empty
        , sdbWasteFlows =
            M.singleton wasteFlow (WasteFlow wasteFlow "plastic waste" kgUnit M.empty CasAbsent Nothing)
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }
  where
    breadExchanges =
        [ reference breadFlow
        , techInput flourFlow 1.0
        , techInput flourFlow 2.0
        , techInput waterFlow 3.0
        , -- An input that named an activity, after a deletion cleared the link
          -- it had resolved to. What the source said outlives it.
          (techInput sugarFlow 0.5){techSupplierClaim = ClaimById ghostAct}
        , wasteInput wasteFlow 0.25
        ]
    cakeExchanges =
        [ reference cakeFlow
        , techInput flourFlow 4.0
        , (techInput breadFlow 1.0){techActivityLinkId = Just actBread, techSupplierClaim = ClaimById actBread}
        ]

-- | Background dependency: supplies "water" @ FR in kg, nothing else.
supplierIndexed :: IndexedDatabase
supplierIndexed = buildIndexedDatabase "background" emptySynonymDB supplierDB

supplierDB :: SimpleDatabase
supplierDB =
    SimpleDatabase
        { sdbActivities = M.singleton (actSupplier, waterFlow) (mkActivity "water supply" [reference waterFlow])
        , sdbTechFlows = M.singleton waterFlow (mkTechFlow waterFlow "water")
        , sdbBioFlows = M.empty
        , sdbWasteFlows = M.empty
        , sdbUnits = units
        , sdbDocumentation = noDocumentation
        , sdbParameters = M.empty
        , sdbProductSystems = []
        , sdbReferenceConvention = SignedReferences
        }

stats :: CrossDBLinkingStats
stats =
    relinkSimpleDatabase [supplierIndexed] emptySynonymDB defaultUnitConfig M.empty GeoGlobal emptyAliasMap consumerDB

report :: GapReport
report = gapReportInPreparation "consumer" M.empty consumerDB stats

entryFor :: Text -> Maybe GapEntry
entryFor name = case filter ((== name) . geFlowName) (grGaps report) of
    [e] -> Just e
    _ -> Nothing

-- ---------------------------------------------------------------------------

spec :: Spec
spec = do
    describe "gap report header" $ do
        it "counts every supplier demand in the denominator" $
            grTotalInputs report `shouldBe` 7

        it "credits the internally resolved input" $
            grInternalLinks report `shouldBe` 1

        it "credits the cross-DB water link" $
            grCrossDBLinks report `shouldBe` 1

        it "counts exactly the unsupplied edges" $
            grUnresolvedEdges report `shouldBe` 5

        it "counts distinct (name, location, unit) gap products" $
            grUnresolvedProducts report `shouldBe` 3

        it "keeps completeness consistent with the edge count" $
            grCompleteness report `shouldBe` (100 * 2 / 7)

        it "keeps the header edge count equal to the entry sum" $
            sum (map geEdges (grGaps report)) `shouldBe` grUnresolvedEdges report

    describe "gap entries" $ do
        it "ranks the most-demanded product first" $
            map geFlowName (take 1 (grGaps report)) `shouldBe` ["flour"]

        it "aggregates flour across both consumers with its blocker" $
            case entryFor "flour" of
                Nothing -> expectationFailure "expected exactly one flour entry"
                Just e -> do
                    geEdges e `shouldBe` 3
                    geConsumers e `shouldBe` 2
                    geDemandSum e `shouldBe` 7.0
                    geLocation e `shouldBe` "FR"
                    geUnit e `shouldBe` "kg"
                    geReason e `shouldBe` GapBlocked (NE.singleton (BlockerReason "no_name_match" Nothing))

        it "names the top consumers most-demanding first" $
            case entryFor "flour" of
                Nothing -> expectationFailure "expected exactly one flour entry"
                Just e -> do
                    map gcActivityName (geTopConsumers e) `shouldBe` ["bread baking", "cake baking"]
                    map gcEdges (geTopConsumers e) `shouldBe` [2, 1]
                    map gcProductName (geTopConsumers e) `shouldBe` ["bread", "cake"]

        it "reports a dangling source identity as its own reason" $
            -- Judged on what the source said, not on the link: deleting the
            -- activity an input named clears the link, and judging on that
            -- would move the input to the blocker report, which lists the
            -- products nothing supplies rather than the identities nothing
            -- answers.
            fmap geReason (entryFor "sugar") `shouldBe` Just GapDanglingIdentity

        it "reports an unlinked waste input as its own reason" $
            fmap geReason (entryFor "plastic waste") `shouldBe` Just GapWasteInput

        it "does not list the supplied or internal products" $ do
            entryFor "water" `shouldBe` Nothing
            entryFor "bread" `shouldBe` Nothing

    describe "wire projection limit" $ do
        it "keeps only the biggest gaps but the full header counts" $ do
            let api = gapReportToAPI (Just 1) report
            map gaeName (graGaps api) `shouldBe` ["flour"]
            graUnresolvedProducts api `shouldBe` 3
            graUnresolvedEdges api `shouldBe` 5

        it "returns everything without a limit" $
            length (graGaps (gapReportToAPI Nothing report)) `shouldBe` 3

    describe "a product refused two ways" $ do
        -- The linker records the reasons per request. An entry of that
        -- request has to carry both: naming one of them attributes the other's
        -- demands to a cause that did not raise them.
        let refusedBy blockers =
                stats
                    { cdlUnresolvedRequests =
                        M.insert (SupplierRequest "flour" Nothing "FR" Nothing) (UnresolvedProduct blockers) (cdlUnresolvedRequests stats)
                    }
            entriesOf refused =
                filter ((== "flour") . gaeName) (graGaps (gapReportToAPI Nothing (gapReportInPreparation "consumer" M.empty consumerDB refused)))
            flourEntry = entriesOf (refusedBy (M.fromList [(NoNameMatch, 2), (UnitIncompatible "m3" "kg", 1)]))

        it "lists every reason on the entry" $
            map gaeReasons flourEntry
                `shouldBe` [
                               [ BlockerReason "no_name_match" Nothing
                               , BlockerReason "unit_incompatible" (Just "m3 vs kg")
                               ]
                           ]

        it "keeps the singular reason as the first of them" $
            map (\e -> (gaeReason e, gaeDetail e)) flourEntry `shouldBe` [("no_name_match", Nothing)]

        -- What the singular pair costs a client that still reads it: one cause
        -- met at three locations is one reason, and no single location
        -- describes it, so the detail the old field used to carry - whichever
        -- location merged first - is gone rather than misleading.
        it "leaves the singular detail out when the refusals disagree on it" $ do
            let entry = entriesOf (refusedBy (M.fromList [(LocationUnavailable loc, 1) | loc <- ["FR", "DE", "IT"]]))
            map gaeReasons entry `shouldBe` [[BlockerReason "location_unavailable" Nothing]]
            map (\e -> (gaeReason e, gaeDetail e)) entry `shouldBe` [("location_unavailable", Nothing)]

    -- A workbook row names the activity it buys from. Two rows buying one
    -- product from different activities, or at different locations, are two
    -- things to look up in the dependency, and read as two.
    describe "a product requested from a named activity" $ do
        let namedDB =
                consumerDB
                    { sdbActivities =
                        M.singleton
                            (actBread, breadFlow)
                            ( mkActivity
                                "bread baking"
                                [ reference breadFlow
                                , techInput flourFlow 2.0
                                , (techInput flourFlow 1.0){techSupplierClaim = ClaimByName "flour milling", techLocation = "DE"}
                                ]
                            )
                    }
            namedStats =
                relinkSimpleDatabase [supplierIndexed] emptySynonymDB defaultUnitConfig M.empty GeoGlobal emptyAliasMap namedDB
            flourEntries =
                [ (gaeSupplierActivity e, gaeLocation e, gaeEdges e)
                | e <- graGaps (gapReportToAPI Nothing (gapReportInPreparation "consumer" M.empty namedDB namedStats))
                , gaeName e == "flour"
                ]

        it "records each refused request under what it asked for" $
            M.keys (cdlUnresolvedRequests namedStats)
                `shouldBe` [ SupplierRequest "flour" Nothing "FR" Nothing
                           , SupplierRequest "flour" (Just "flour milling") "DE" Nothing
                           ]

        it "reports the activity a request named on its own entry" $
            flourEntries `shouldMatchList` [(Nothing, "FR", 1), (Just "flour milling", "DE", 1)]

    describe "alias integration" $ do
        it "surfaces a missing designated target as its blocker in the report" $ do
            -- A relink mapping redirects flour to a supplier nobody ships:
            -- the gap report must carry the curated-mapping error, not a
            -- generic no_name_match.
            let aliases = AliasMap M.empty (M.singleton (AliasKey "flour" Nothing) (pure (AliasTarget (SupplierNamed "no such product" (Just "CH")) Nothing Same)))
                aliasStats =
                    relinkSimpleDatabase [supplierIndexed] emptySynonymDB defaultUnitConfig M.empty GeoGlobal aliases consumerDB
                r = gapReportInPreparation "consumer" M.empty consumerDB aliasStats
            case filter ((== "flour") . geFlowName) (grGaps r) of
                [e] -> geReason e `shouldBe` GapBlocked (NE.singleton (BlockerReason "alias_target_missing" (Just "no such product")))
                other -> expectationFailure ("expected one flour entry, got: " <> show other)

    describe "partial coverage" $ do
        it "reports only the surplus edges of a partially covered demand" $ do
            -- Two identical water demands, but only one of the two links kept:
            -- the report must show exactly the uncovered occurrence (the
            -- 'tallyDangling' count-based accounting), not zero and not both.
            let twoWaterDB =
                    consumerDB
                        { sdbActivities =
                            M.singleton
                                (actBread, breadFlow)
                                (mkActivity "washing" [reference breadFlow, techInput waterFlow 1.0, techInput waterFlow 2.0])
                        }
                twoWaterStats =
                    relinkSimpleDatabase [supplierIndexed] emptySynonymDB defaultUnitConfig M.empty GeoGlobal emptyAliasMap twoWaterDB
                onlyWater r = filter ((== "water") . geFlowName) (grGaps r)
            -- sanity: both demands link, so the full stats leave no water gap
            length (cdlLinks twoWaterStats) `shouldBe` 2
            onlyWater (gapReportInPreparation "consumer" M.empty twoWaterDB twoWaterStats) `shouldBe` []
            -- with one of the two links dropped, exactly one edge resurfaces
            let partialStats = twoWaterStats{cdlLinks = take 1 (cdlLinks twoWaterStats)}
            case onlyWater (gapReportInPreparation "consumer" M.empty twoWaterDB partialStats) of
                [e] -> geEdges e `shouldBe` 1
                other -> expectationFailure ("expected one water entry, got: " <> show other)

    describe "a process of several products" $ do
        it "lists the line once in the gap report" $ do
            db <- built (kitchenLacking boiler (sugarFactory (By Price)))
            forM_ (bothReports db) $ \r -> do
                (grTotalInputs r, grUnresolvedEdges r, grCompleteness r) `shouldBe` (4, 1, 75)
                [(geFlowName e, geUnit e, geEdges e, geConsumers e, geDemandSum e) | e <- grGaps r] `shouldBe` [("heat", "MJ", 1, 1, 4.65)]
                let consumers = concatMap gaeTopConsumers (graGaps (gapReportToAPI Nothing r))
                [(gcaProcessId c, gcaActivityName c, gcaProductName c, gcaEdges c) | c <- consumers]
                    `shouldBe` [(UUID.toText factoryId, "Sugar factory", "white sugar, molasses, dried pulp", 1)]
                map (isJust . resolveRow db . gcaProcessId) consumers `shouldBe` [True]

        it "links every product to a supplier in another database, and counts one demand" $ do
            (_, db) <- farmedElsewhere (sugarFactory (By Price))
            let sdb = toSimpleDatabase db
                once = demandsOnce (dbBlocks db) sdb
                found links = [(cdlConsumerProdUUID l, cdlConsumerFlowId l) | l <- links]
            found (dbCrossDBLinks db) `shouldMatchList` [(prProduct ref, prProduct beetFarm) | ref <- products]
            countAnsweredDemands once (dbCrossDBLinks db) `shouldBe` 1
            countUnlinkedExchanges once `shouldBe` 1
            cdlTotalInputs (dbLinkingStats db) `shouldBe` 4

        it "lists it when the first product has a share of 0" $ do
            db <- built (kitchenLacking boiler (sharedAt [0, 70, 30]))
            forM_ (bothReports db) $ \r ->
                [(geFlowName e, geEdges e, geDemandSum e) | e <- grGaps r] `shouldBe` [("heat", 1, 4.65)]

        -- A product taking no share has no link either: it cannot be the one that holds the lines.
        it "counts a demand another database answers when the first product has a share of 0" $ do
            (_, db) <- farmedElsewhere (sharedAt [0, 70, 30])
            [(geFlowName e, geEdges e) | e <- grGaps (gapReportForLoaded "kitchen" db)] `shouldBe` []
            countAnsweredDemands (demandsOnce (dbBlocks db) (toSimpleDatabase db)) (dbCrossDBLinks db) `shouldBe` 1

        -- The lines of 0 of the white sugar still name the farm, whose beet is refused for its unit.
        it "counts once a demand refused for its unit when the first product has a share of 0" $ do
            (_, db) <- farmedElsewhere (withProduct beetFarm (\ex -> ex{techUnitId = megajoule}) (sharedAt [0, 70, 30]))
            [(geFlowName e, geEdges e) | e <- grGaps (gapReportForLoaded "kitchen" db)] `shouldBe` [("sugar beet", 1)]
            map upDemands (M.elems (cdlUnresolvedRequests (dbLinkingStats db))) `shouldBe` [1]

        it "lists once, with the amount of the whole, a waste whose treatment is missing, which no supplier answers" $ do
            db <- built (kitchenLacking treatment (sugarFactory (By Price)))
            forM_ (bothReports db) $ \r ->
                [(geFlowName e, geEdges e, geDemandSum e) | e <- grGaps r] `shouldBe` [("wastewater treatment", 1, 0.0030)]
            void (supplyEdits db (MissingRequest "wastewater treatment" Nothing (processRefText treatment)))
                `shouldBe` Left "wastewater treatment is a waste: a waste names the treatment that takes it, not a supplier."

        it "keeps a consumer of molasses supplied" $ do
            db <- built (kitchenLacking boiler (sugarFactory (By Price)))
            countUnlinkedExchanges (demandsOnce (dbBlocks db) (toSimpleDatabase db)) `shouldBe` 1
            collectDanglingProductNames db `shouldBe` M.singleton "heat" 1

        it "leaves each product its links, and so its score" $ do
            (farms, db) <- farmedElsewhere (sugarFactory (By Price))
            dbCrossDBLinks db `shouldBe` cdlLinks (findAllCrossDBLinks (suppliedBy farms) (toSimpleDatabase db))
            solver <- mkSolverFromDb farms "farms"
            whole <- built (kitchen (sugarFactory (By Price)))
            expected <- emittedBy (mkDepLookupFromMap M.empty) whole
            emitted <- emittedBy (mkDepLookupFromMap (M.singleton "farms" (farms, solver))) db
            expected `shouldSatisfy` all (> 0.1)
            zipWith (withinTolerance 1e-9) expected emitted `shouldBe` [True, True, True]
  where
    products :: [ProcessRef]
    products = [whiteSugar, molasses, driedPulp]

    -- What each product emits, through the databases its links reach.
    emittedBy :: DepSolverLookup -> Database -> IO [Double]
    emittedBy dependencies db = do
        solver <- mkSolverFromDb db "kitchen"
        forM products $ \ref -> do
            pid <- maybe (fail "no such product") pure (findProcessId db (prActivity ref) (prProduct ref))
            solved <- computeInventoryMatrixWithDepsCached defaultUnitConfig dependencies db "kitchen" solver pid
            either (fail . T.unpack) (pure . sum . csInventory) solved

    -- The report of the database loaded, then in preparation with no dependency.
    bothReports :: Database -> [GapReport]
    bothReports db = [gapReportForLoaded "kitchen" db, gapReportInPreparation "kitchen" (dbBlocks db) sdb (findLinksOf (dbBlocks db) nowhere sdb)]
      where
        sdb :: SimpleDatabase
        sdb = toSimpleDatabase db
        nowhere :: LinkingContext
        nowhere = (suppliedBy db){lcIndexedDatabases = []}

    -- The farms, and the factory whose beet they supply.
    farmedElsewhere :: Block -> IO (Database, Database)
    farmedElsewhere factory = do
        farms <- built (kitchenOf (processesAlone (M.filterWithKey (\key _ -> key == (prActivity beetFarm, prProduct beetFarm)) neighbours)))
        alone <- built (kitchenLacking beetFarm factory)
        let stats = findLinksOf (dbBlocks alone) (suppliedBy farms) (toSimpleDatabase alone)
        pure (farms, alone{dbCrossDBLinks = cdlLinks stats, dbLinkingStats = stats, dbDependsOn = ["farms"]})

    built :: Either Text Database -> IO Database
    built = either (fail . T.unpack) pure
