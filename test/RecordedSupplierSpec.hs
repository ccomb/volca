{-# LANGUAGE OverloadedStrings #-}

{- | A line whose supplier was found by its identifier and recorded with it. It
buys from that supplier, or from nothing: a namesake never takes its place.
-}
module RecordedSupplierSpec (spec) where

import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Foldable (for_)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import Test.Hspec

import API.Types.Activity (ActivityMetadata (..))
import CrossDBRegionalLCIAFixture (mkUUID)
import Database.Author (ExchangeSelector (..), lineSelector, selectorPredicate)
import Database.Block (productKey)
import Database.CrossLinking (AliasKey (..), AliasMap (..), AliasSupplier (..), AliasTarget (..), Answer (..), Direction (..), IndexedDatabase, buildIndexedDatabase, emptyAliasMap, whoAnswers)
import Database.Line (Bought (..), Quantity (..), productFlowOf, productLine, recorded, supplierLine, treatmentLine)
import Database.Loader (linkWithinDatabaseByName, relinkSimpleDatabase)
import Database.MatrixBuild (findProducer, linkedProducer)
import Database.RecipeFile (SupplierHome (..))
import Draw (LineKey (..), drawnLineAt, drawnLineKey)
import RecipeFixture
import Service (TargetRef (..), buildCrossDBLinkMap, buildCutoffWaste, calculateActivityMetadata, resolveTarget, wasteRoleOf)
import SubstanceRegistry (Cas (..))
import SynonymDB (emptySynonymDB)
import TestHelpers (buildFromSimple, mkActivity)
import Tree (childTarget)
import Types

spec :: Spec
spec = describe "RecordedSupplier" $ do
    claims
    linking
    pages

claims :: Spec
claims = describe "claim" $ do
    it "reads on the wire as it was written, wherever the supplier is" $
        map (decode . encode) [here, elsewhere] `shouldBe` [Just here, Just elsewhere]

    it "says the database of the supplier, none for the one that holds the line" $ do
        toJSON here `shouldBe` onWire Null farmRef
        toJSON elsewhere `shouldBe` onWire (String "background") compostRef

    it "names an activity by its identifier, and none by name" $ do
        map claimedId [here, elsewhere] `shouldBe` [Just (prActivity farmRef), Just (prActivity compostRef)]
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

-- | A farm that states these lines, in a database that knows their flows.
farmStating :: [Exchange] -> SimpleDatabase
farmStating stated = shelf{sdbActivities = M.singleton (productKey farmRef) (making farmRef "seed cotton production" ReferenceProduct stated)}

-- | The same database, this process written in it too.
also :: ProcessRef -> SimpleDatabase -> SimpleDatabase
also ref db = db{sdbActivities = M.insert (productKey ref) (supplying ref) (sdbActivities db)}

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
