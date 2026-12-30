{-# LANGUAGE OverloadedStrings #-}

{- | A line whose supplier was found by its identifier and recorded with it. It
buys from that supplier, or from nothing: a namesake never takes its place.
-}
module RecordedSupplierSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (for_)
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Test.Hspec

import API.Types (CutoffInput (..))
import API.Types.Activity (ActivityMetadata (..))
import CrossDBRegionalLCIAFixture (mkUUID)
import Database.Author (ExchangeSelector (..), lineSelector, selectorPredicate)
import Database.Block (productKey)
import Database.CrossLinking (AliasKey (..), AliasMap (..), AliasSupplier (..), AliasTarget (..), Answer (..), Direction (..), IndexedDatabase, buildIndexedDatabase, emptyAliasMap, whoAnswers)
import Database.Cutoffs (Cutoffs (..), cutoffsReached, gapIndexOf)
import Database.Export (Exported (..), bytesOf)
import Database.ExportNote (noteLines)
import Database.ExportSupplier (dependenciesOf)
import Database.Line (Bought (..), Quantity (..), productFlowOf, productLine, recorded, supplierLine, treatmentLine)
import Database.Loader (GapEdge (..), GapEntry (..), GapReport (..), countAnsweredDemands, gapEdgesForLoaded, gapReasons, gapReportForLoaded, linkWithinDatabaseByName, lostDemands, relinkSimpleDatabase)
import Database.MatrixBuild (findProducer, linkedProducer)
import Database.RecipeFile (SupplierHome (..))
import Database.Upload (DatabaseFormat (..))
import Draw (LineKey (..), drawnLineAt, drawnLineKey)
import ReadBackFixture (databaseFormats, exportedBeside, readBack)
import RecipeFixture
import Service (TargetRef (..), buildCrossDBLinkMap, buildCutoffWaste, calculateActivityMetadata, resolveTarget, wasteRoleOf)
import SharedSolver (CrossDBSolution (..), computeInventoryMatrixWithDepsCached)
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import TestHelpers (buildFromSimple, mkActivity, mkDepLookupFromMap, mkSolverFromDb)
import Tree (childTarget)
import Types

spec :: Spec
spec = describe "RecordedSupplier" $ do
    claims
    linking
    pages
    lost
    files

claims :: Spec
claims = describe "claim" $ do
    it "reads on the wire as it was written, wherever the supplier is" $
        map (decode . encode) [here, elsewhere] `shouldBe` [Just here, Just elsewhere]

    it "says the database of the supplier, none for the one that holds the line" $ do
        toJSON here `shouldBe` onWire Null farmRef
        toJSON elsewhere `shouldBe` onWire (String "background") compostRef

    it "names no activity by its identifier alone, and none by name" $ do
        map claimedId [here, elsewhere] `shouldBe` [Nothing, Nothing]
        map claimedName [here, elsewhere] `shouldBe` [Nothing, Nothing]

    it "is drawn as a line that states the same identifier" $
        fmap (lkSupplier . drawnLineKey) (drawnLineAt (prActivity farmRef) [bought (In "background") compostRef] 0)
            `shouldBe` Just ("id:" <> UUID.toText (prActivity compostRef) <> "@")

    it "links a supplier of this database at once, and leaves another one to linking" $ do
        boLink (recorded Here farmRef) `shouldBe` Just (prActivity farmRef)
        boLink (recorded (In "background") compostRef) `shouldBe` Nothing

    it "names a treatment on a waste handed over, though none is linked" $
        wasteRoleOf Nothing (treated (In "background") compostRef) `shouldBe` Just TreatmentNotLoaded

    it "is selected by its supplier, two suppliers of one product being two selections" $ do
        let lines' = [bought (In "background") gridInRef, bought (In "background") gridTrRef]
        map lineSelector lines' `shouldBe` [Just (SelectInput (processRefText ref)) | ref <- [gridInRef, gridTrRef]]
        [[either (const False) ($ line) (selectorPredicate selector) | line <- lines'] | Just selector <- map lineSelector lines'] `shouldBe` [[True, False], [False, True]]

    it "is selected by its treatment on a waste handed over" $ do
        let line = treated (In "background") compostRef
        lineSelector line `shouldBe` Just (SelectWaste (processRefText compostRef))
        fmap ($ line) (either (const Nothing) Just (selectorPredicate (SelectWaste (UUID.toText (prActivity compostRef))))) `shouldBe` Just True

    it "is not among the lines that name no supplier" $ do
        chosen (SelectUnlinkedInput (prProduct compostRef) Nothing) (bought (In "background") compostRef) `shouldBe` False
        chosen (SelectUnlinkedWaste (prProduct compostRef) Nothing) (treated (In "background") compostRef) `shouldBe` False

    it "is a missing process in a tree, under the identifier recorded" $
        withRecorded $ \db ->
            fmap (either Just (const Nothing)) (childTarget db (bought (In "background") compostRef)) `shouldBe` Just (Just (prActivity compostRef))

    it "draws nothing from a process of this database that has the same identifier" $
        withRecorded $ \db -> do
            let line = bought (In "background") farmRef
            findProducer (dbProcessIdLookup db) line `shouldBe` Nothing
            linkedProducer db line `shouldBe` Nothing

    it "is what the lines of a model state" $
        withRecorded $ \db -> do
            let suppliersOf ref = [exchangeSupplierClaim ex | Just pid <- [findProcessId db (prActivity ref) (prProduct ref)], ex <- exchanges (dbActivities db V.! fromIntegral pid), isTechnosphereExchange ex, exchangeIsInput ex]
            suppliersOf farmRef `shouldBe` [elsewhere]
            suppliersOf ginningRef `shouldBe` here : [ClaimRecorded (RecordedSupplier (In "background") (prActivity ref)) | ref <- [gridInRef, lorryRef]]
  where
    here, elsewhere :: SupplierClaim
    here = ClaimRecorded (RecordedSupplier Here (prActivity farmRef))
    elsewhere = ClaimRecorded (RecordedSupplier (In "background") (prActivity compostRef))

    onWire :: Value -> ProcessRef -> Value
    onWire database ref = object ["tag" .= ("ClaimRecorded" :: Text), "contents" .= object ["database" .= database, "activity" .= prActivity ref]]

    chosen :: ExchangeSelector -> Exchange -> Bool
    chosen selector line = either (error . T.unpack) ($ line) (selectorPredicate selector)

bought, treated, takenIn :: SupplierHome -> ProcessRef -> Exchange
bought home ref = supplierLine (recorded home ref) (Quantity 1 (unitIdOf "kg") Nothing)
treated home ref = treatmentLine (recorded home ref) (Quantity 1 (unitIdOf "kg") Nothing)
takenIn home ref = case treated home ref of
    ex@WasteExchange{} -> ex{waIsInput = True}
    ex@TechnosphereExchange{} -> ex
    ex@BiosphereExchange{} -> ex

withRecorded :: (Database -> Expectation) -> Expectation
withRecorded check = either (expectationFailure . T.unpack) check recordedDb

-- | The three ways a line reaches another process, each with a supplier, and with its twin.
data Shape = Shape
    { shWords :: String
    , shLine :: SupplierHome -> ProcessRef -> Exchange
    , shSupplier :: ProcessRef
    , shTwin :: ProcessRef
    -- ^ The same name, place, product and unit under another identifier
    }

shapes :: [Shape]
shapes =
    [ Shape "an input" bought compostRef compostTwin
    , Shape "a waste sent to its treatment" treated sludgeRef sludgeTwin
    , Shape "a waste stated as an input of its treatment" takenIn sludgeRef sludgeTwin
    ]

compostTwin, sludgeRef, sludgeTwin :: ProcessRef
compostTwin = ProcessRef (mkUUID 21) (prProduct compostRef)
sludgeRef = ProcessRef (mkUUID 7) (mkUUID 107)
sludgeTwin = ProcessRef (mkUUID 27) (prProduct sludgeRef)

linking :: Spec
linking = describe "linking" $ do
    describe "whoAnswers" $ do
        it "is the database recorded when it holds the identifier, whoever else does" $
            whoAnswers "background" ["release-1", "background"] `shouldBe` Answered "background"
        it "is the only one that holds it otherwise" $
            whoAnswers "background" ["renamed"] `shouldBe` Answered "renamed"
        it "is nobody, or several nothing tells apart" $ do
            whoAnswers "background" [] `shouldBe` AnsweredNowhere
            whoAnswers "background" ["release-1", "release-2"] `shouldBe` AnsweredBySeveral ("release-1" NE.:| ["release-2"])

    for_ shapes $ \Shape{shWords = words', shLine = line, shSupplier = supplier, shTwin = twin} -> describe words' $ do
        let stated = farmStating [line (In "background") supplier]
            linksTo = map (\link -> (cdlSourceDatabase link, linkSupplier link)) . cdlLinks
            found = linksTo . linkedTo emptyAliasMap stated

        it "is linked to the supplier recorded" $
            found [holding "background" [supplier]] `shouldBe` [("background", supplier)]

        it "is not linked to a namesake of its supplier" $
            found [holding "background" [twin]] `shouldBe` []

        it "is not linked to a namesake a mapping names" $
            linksTo (linkedTo (naming supplier twin) stated [holding "background" [twin]]) `shouldBe` []

        it "stays with the supplier recorded where a mapping names another" $
            linksTo (linkedTo (naming supplier twin) stated [holding "background" [supplier, twin]]) `shouldBe` [("background", supplier)]

        it "is linked to the database recorded when another one holds its supplier too" $
            found [holding "release-2" [supplier], holding "background" [supplier]] `shouldBe` [("background", supplier)]

        it "is linked to neither of two databases that hold it when the one recorded is not there" $ do
            let stats = linkedTo emptyAliasMap stated [holding "release-1" [supplier], holding "release-2" [supplier]]
            linksTo stats `shouldBe` []
            concatMap (M.keys . upBlockers) (M.elems (cdlUnresolvedRequests stats)) `shouldBe` [RecordedInSeveral ("release-1" NE.:| ["release-2"])]

        it "is linked to the only database that holds its supplier, whatever its name" $
            found [holding "renamed" [supplier]] `shouldBe` [("renamed", supplier)]

    it "is said on the wire with the databases that hold the supplier" $
        blockerReason (RecordedInSeveral ("release-1" NE.:| ["release-2"])) `shouldBe` BlockerReason "recorded_in_several" (Just "release-1 | release-2")

    it "leaves a process of this database that has the same identifier alone" $ do
        let here = also compostRef (farmStating [bought (In "background") compostRef])
        map cdlSourceDatabase (cdlLinks (linkedTo emptyAliasMap here [holding "background" [compostRef]])) `shouldBe` ["background"]

    it "leaves a namesake of this database alone" $ do
        db <- linkWithinDatabaseByName fixtureUnits (also compostTwin (farmStating [bought (In "background") compostRef]))
        [exchangeActivityLinkId ex | Just act <- [M.lookup (productKey farmRef) (sdbActivities db)], ex <- exchanges act, exchangeIsInput ex] `shouldBe` [Nothing]

    it "asks no other database for a supplier recorded in this one" $
        for_ [bought Here compostRef, unlinked (bought Here compostRef)] $ \line ->
            map cdlSourceDatabase (cdlLinks (linkedTo emptyAliasMap (farmStating [line]) [holding "background" [compostRef]])) `shouldBe` []

    it "links every line of a model to its supplier" $
        withRecorded $ \db ->
            M.fromListWith
                (<>)
                [(ProcessRef (cdlConsumerActUUID link) (cdlConsumerProdUUID link), [linkSupplier link]) | link <- cdlLinks (linkedTo emptyAliasMap (toSimpleDatabase db) [buildIndexedDatabase "background" emptySynonymDB background])]
                `shouldBe` M.fromList [(farmRef, [compostRef]), (farmTrRef, [ureaRef]), (ginningRef, [lorryRef, gridInRef])]

pages :: Spec
pages = describe "page" $ do
    for_ shapes $ \Shape{shWords = words', shLine = line, shSupplier = supplier, shTwin = twin} -> describe words' $ do
        it "names the supplier linked in the background, never the maker of the same product here" $
            targets [holding "background" [supplier]] (also twin (farmStating [line (In "background") supplier]))
                `shouldReturn` [Just (qualifyRef "background" (processRefText supplier))]

        it "names nobody when the supplier is lost" $
            targets [] (also twin (farmStating [line (In "background") supplier])) `shouldReturn` [Nothing]

    it "names the supplier of each of two lines that buy one product" $
        targets [holding "background" [compostRef, compostTwin]] (farmStating [bought (In "background") compostRef, bought (In "background") compostTwin])
            `shouldReturn` map (Just . qualifyRef "background" . processRefText) [compostRef, compostTwin]

    it "does not count a waste whose treatment is lost among those left unmodelled" $ do
        db <- buildFromSimple (farmStating [treated (In "background") sludgeRef])
        let farm = V.head (dbActivities db)
        length (buildCutoffWaste db farm) `shouldBe` 0
        (pmWasteExchangesLinked (calculateActivityMetadata db farm), pmWasteExchangesOrphan (calculateActivityMetadata db farm)) `shouldBe` (1, 0)
  where
    -- What the page names for each line of the farm that asks for something.
    targets :: [IndexedDatabase] -> SimpleDatabase -> IO [Maybe Text]
    targets others simple = do
        built <- buildFromSimple simple
        let db = built{dbCrossDBLinks = cdlLinks (linkedTo emptyAliasMap simple others)}
        case findProcessId db (prActivity farmRef) (prProduct farmRef) of
            Nothing -> fail "the farm is not in the database"
            Just pid -> pure [trProcessId <$> resolveTarget db (buildCrossDBLinkMap db pid) ex | ex <- exchanges (dbActivities db V.! fromIntegral pid), not (exchangeIsReference ex)]

lost :: Spec
lost = describe "lost" $ do
    it "refuses the score of a chain that reaches it, in a database that buys from no other any more" $
        withRecorded $ \db -> do
            met <- cutoffsOf db{dbDependsOn = []} ginningRef
            [(ciProduct one, NE.toList (ciReasons one), ciRefusing one) | one <- met]
                `shouldMatchList` [(product', [lostFrom "background"], True) | product' <- ["compost", "electricity", "lorry transport"]]

    it "refuses the score of a process whose waste goes to a treatment that is lost" $ do
        db <- buildFromSimple (farmStating [treated (In "background") sludgeRef])
        met <- cutoffsOf db farmRef
        [(ciProduct one, ciAmount one, NE.toList (ciReasons one), ciRefusing one) | one <- met] `shouldBe` [("sludge", 1, [lostFrom "background"], True)]

    it "is told apart from another supplier of the same product, whichever of the two is lost" $ do
        let two = [asking 2 $ bought (In "background") compostRef, asking 3 $ bought (In "release-1") compostTwin]
        gapsOf [holding "background" [compostRef]] two `shouldReturn` [(3, [lostFrom "release-1"])]
        gapsOf [holding "background" [compostTwin]] two `shouldReturn` [(2, [lostFrom "background"])]

    it "is told apart from a line of the same product that names no supplier" $ do
        let two = [asking 2 $ bought (In "release-1") compostTwin, asking 3 $ namingNone (bought (In "background") compostRef)]
        for_ [two, reverse two] $ \stated -> gapsOf [holding "background" [compostRef]] stated `shouldReturn` [(2, [lostFrom "release-1"])]

    it "is told apart from a supplier that several databases hold" $
        gapsOf [holding "release-1" [compostTwin], holding "release-2" [compostTwin]] [asking 2 $ bought (In "background") compostRef, asking 3 $ bought (In "background") compostTwin]
            `shouldReturn` [(2, [lostFrom "background"]), (3, [BlockerReason "recorded_in_several" (Just "release-1 | release-2")])]

    it "is not answered by the link of another line of the same waste, which names no treatment" $ do
        db <- besides [holding "background" [sludgeRef]] (farmStating [treated (In "release-1") sludgeTwin, namingNone (treated (In "background") sludgeRef)])
        length (dbCrossDBLinks db) `shouldBe` 1
        (countAnsweredDemands (toSimpleDatabase db) (dbCrossDBLinks db), length (lostDemands db)) `shouldBe` (0, 1)

    it "is one entry of the gap report by supplier, with the processes that buy from it" $
        do
            db <- buildFromSimple (stating farmTrRef [bought (In "background") gridInRef] (farmStating (map (bought (In "background")) [gridInRef, gridTrRef])))
            [(geFlowName one, geEdges one, geConsumers one, NE.toList (gapReasons (geReason one))) | one <- grGaps (gapReportForLoaded "farms" db)]
                `shouldBe` [("electricity", 2, 2, [lostFrom "background"]), ("electricity", 1, 1, [lostFrom "background"])]
  where
    lostFrom :: Text -> BlockerReason
    lostFrom = BlockerReason "supplier_lost" . Just

    asking :: Double -> Exchange -> Exchange
    asking = scaleExchange

    -- The same line as a source that names no supplier states it.
    namingNone :: Exchange -> Exchange
    namingNone ex = case ex of
        TechnosphereExchange{} -> ex{techSupplierClaim = ClaimByProduct, techLocation = "IN"}
        WasteExchange{} -> ex{waSupplierClaim = ClaimByProduct}
        BiosphereExchange{} -> ex

    -- The cut-offs a score of the process meets, no other database loaded.
    cutoffsOf :: Database -> ProcessRef -> IO [CutoffInput]
    cutoffsOf db ref = do
        solver <- mkSolverFromDb db "farms"
        pid <- maybe (fail "no such process") pure (findProcessId db (prActivity ref) (prProduct ref))
        solution <- computeInventoryMatrixWithDepsCached fixtureUnits (mkDepLookupFromMap M.empty) db "farms" solver pid >>= either (fail . show) pure
        pure (cutoffShown (cutoffsReached (const (gapIndexOf db)) S.empty (NE.toList (csScalings solution))))

    -- What the farm is left without, once linked to these databases.
    gapsOf :: [IndexedDatabase] -> [Exchange] -> IO [(Double, [BlockerReason])]
    gapsOf others stated = do
        db <- besides others (farmStating stated)
        pure (sortOn fst [(gapAmount one, NE.toList (gapReasons (gapReason one))) | one <- gapEdgesForLoaded db])

files :: Spec
files = describe "file" $ do
    for_ shapes $ \Shape{shWords = words', shLine = line, shSupplier = supplier} -> describe words' $
        for_ databaseFormats $ \format -> do
            let written others stated = do
                    db <- besides (M.elems others) (farmStating [stated])
                    pure (told <$> exportedBeside (dependenciesOf others db) fixtureUnits format db)
                asByHand others = do
                    expected <- written others (byHand (line (In "background") supplier))
                    written others (line (In "background") supplier) `shouldReturn` expected
            it ("is written to " <> show format <> " as the same line stated by hand, its supplier there or gone") $ do
                asByHand (M.singleton "background" (holding "background" [supplier]))
                asByHand M.empty

    it "names the treatment a waste is sent to, in a database that files it as a waste" $ do
        db <- besides [holding "background" [sludgeRef]] (farmStating [treated (In "background") sludgeRef])
        let written = exportedBeside (dependenciesOf (M.singleton "background" (holding "background" [sludgeRef])) db) fixtureUnits SimaProCSV db
        [line | Right one <- [written], line <- T.lines (TE.decodeLatin1 (BL.toStrict (bytesOf (exBytes one)))), "sludge" `T.isInfixOf` line] `shouldBe` ["sludge {IN}| sludge treatment | U;kg;1;Undefined;0;0;0;\r"]

    describe "of a database that holds a process of the same identifier" $ do
        let copied = processed compostRef (supplying compostRef){activityName = "compost production, copied"} (farmStating [bought (In "background") compostRef])
            others = M.singleton "background" (holding "background" [compostRef])
            exported format = do
                db <- besides (M.elems others) copied
                pure (exportedBeside (dependenciesOf others db) fixtureUnits format db)
        for_ [SimaProCSV, EcoSpold1, BrightwayExcel] $ \format ->
            it ("names the supplier of the other database in " <> show format) $ do
                back <- exported format >>= either (fail . T.unpack) (readBack fixtureUnits format)
                [exchangeActivityLinkId ex | act <- V.toList (dbActivities back), activityName act == "seed cotton production", ex <- exchanges act, exchangeIsInput ex] `shouldBe` [Nothing]
        for_ [("EcoSpold 2", EcoSpold2), ("openLCA", OpenLcaPackage)] $ \(words', format) ->
            it ("is refused by " <> words' <> ", which names a supplier by its identifier alone") $ do
                refused <- exported format
                either T.unpack (const "written") refused
                    `shouldBe` words' <> " export cannot name the supplier of \"compost\" bought by \"seed cotton production\": it was found in \"background\", and \"compost production, copied\" of this database has the same identifier, which is all the format names a supplier by."
        it "is refused by ILCD, which could name the one of the file alone" $ do
            refused <- exported ILCDProcess
            either (const True) (const False) refused `shouldBe` True
  where
    told :: Exported -> (BL.ByteString, [Text])
    told one = (bytesOf (exBytes one), map noteLines (exWarnings one))

    byHand :: Exchange -> Exchange
    byHand ex = case ex of
        TechnosphereExchange{} -> ex{techActivityLinkId = found, techSupplierClaim = maybe ClaimByProduct ClaimById found}
        WasteExchange{} -> ex{waActivityLinkId = found, waSupplierClaim = maybe ClaimByProduct ClaimById found}
        BiosphereExchange{} -> ex
      where
        found = rsActivity <$> claimedRecord (exchangeSupplierClaim ex)

-- | A database built, and linked to these others.
besides :: [IndexedDatabase] -> SimpleDatabase -> IO Database
besides others simple = do
    built <- buildFromSimple simple
    let stats = linkedTo emptyAliasMap simple others
    pure built{dbCrossDBLinks = cdlLinks stats, dbLinkingStats = stats}

-- | A farm that states these lines, in a database that knows their flows.
farmStating :: [Exchange] -> SimpleDatabase
farmStating stated = stating farmRef stated shelf

-- | A farm that states these lines, written in this database.
stating :: ProcessRef -> [Exchange] -> SimpleDatabase -> SimpleDatabase
stating ref stated = processed ref (making ref "seed cotton production" ReferenceProduct stated)

processed :: ProcessRef -> Activity -> SimpleDatabase -> SimpleDatabase
processed ref act db = db{sdbActivities = M.insert (productKey ref) act (sdbActivities db)}

-- | The same database, this process written in it too.
also :: ProcessRef -> SimpleDatabase -> SimpleDatabase
also ref = processed ref (supplying ref)

-- | Another database, that holds these processes.
holding :: Text -> [ProcessRef] -> IndexedDatabase
holding name refs = buildIndexedDatabase name emptySynonymDB (foldr also shelf refs)

-- | The compost and the treatment of sludge: what a process is follows from its product.
supplying :: ProcessRef -> Activity
supplying ref
    | prProduct ref == prProduct sludgeRef = making ref "sludge treatment" ReferenceInput []
    | otherwise = making ref "compost production" ReferenceProduct []

making :: ProcessRef -> Text -> TechRole -> [Exchange] -> Activity
making ref name role others = (mkActivity name (productLine role ref (Quantity 1 (unitIdOf "kg") Nothing) : others)){activityLocation = "IN"}

-- | A database that knows the flows of these tests, and no process.
shelf :: SimpleDatabase
shelf =
    background
        { sdbActivities = M.empty
        , sdbTechFlows = M.insert (prProduct farmRef) (productFlowOf farmRef "seed cotton" (unitIdOf "kg")) (sdbTechFlows background)
        , sdbWasteFlows = M.singleton (prProduct sludgeRef) WasteFlow{wfId = prProduct sludgeRef, wfName = "sludge", wfUnitId = unitIdOf "kg", wfSynonyms = M.empty, wfCAS = CasAbsent, wfSubstanceId = Nothing}
        }

linkedTo :: AliasMap -> SimpleDatabase -> [IndexedDatabase] -> CrossDBLinkingStats
linkedTo mapping db others = relinkSimpleDatabase others emptySynonymDB fixtureUnits M.empty GeoGlobal mapping db

-- | A mapping that sends the supplier of a line to another one, by its identifier and by its words.
naming :: ProcessRef -> ProcessRef -> AliasMap
naming from to = AliasMap{amByProcess = M.singleton from target, amByName = M.fromList [(AliasKey product' Nothing, target) | product' <- ["compost", "sludge"]]}
  where
    target :: NE.NonEmpty AliasTarget
    target = AliasTarget{atSupplier = SupplierProcess to "the twin", atBridge = Nothing, atDirection = Same} NE.:| []

unlinked :: Exchange -> Exchange
unlinked ex = case ex of
    TechnosphereExchange{} -> ex{techActivityLinkId = Nothing}
    WasteExchange{} -> ex{waActivityLinkId = Nothing}
    BiosphereExchange{} -> ex
