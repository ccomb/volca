{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Writing a process model into a database: what a write resolved, and the
database it gives.
-}
module RecipeWriteSpec (spec) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.STM (STM, atomically, modifyTVar', readTVar, readTVarIO, retry)
import Control.Monad (mfilter, void)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Bifunctor (first)
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import System.Directory (createDirectory, removeFile)
import System.FilePath ((</>))
import Test.Hspec

import API.MCP (callTool, noRequestId)
import CrossDBRegionalLCIAFixture (mkUUID)
import Data.JournalFile (noOrigin)
import Database.Author (AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProducts (..), FlowEdit (..), FlowRef (..), ResolvedInsert (..), authoredActivityUUID, authoredBioFlowUUID, authoredProductUUID, editingContext, validateAuthored)
import Database.Block (productKey, rowProducts)
import Database.CrossLinking (IndexedDatabase (..))
import Database.Edit (DeleteOutcome (..), DeleteRequest (..), DeleteRun (..), FlowsReport (..), RecipesSent (..), WriteRefusal, WriteVerb (..), createDatabase, deleteActivitiesInDB, editFlows, refusalMessage, writeActivities, writeRecipes)
import Database.Journal (Refiling (..), filings, journalPath, nothingStated, readJournal)
import Database.Line (Quantity (..), productFlowOf, productLine, recorded, supplierLine)
import Database.Loader (GapEdge (..), GapReason (..), lostDemands)
import Database.Manager (DatabaseManager (..), DependencyEdit (..), LoadedDatabase (..), RelinkOutcome (..), addDependencyToStaged, finalizeDatabase, linkedAgain, withReservedName)
import Database.Rebuild (AdoptedFlows (..), RecipesWritten (..), Transfer (..), applyRecipes, applyTransfer, insertActivities)
import Database.Recipe (Blocking (..), Counted (..), Given (..), Reached (..), Uncounted (..), blockingText)
import Database.RecipeFile (DatabaseName (..), FileName, FlowKey, LineName (..), RecipeBook, RecipeLine (..), SupplierHome (..), SupplierKey, SupplierWords (..), Variant (..), VariantLine (..), bookTexts, readBook)
import Database.RecipeWrite
import Database.UploadedDatabase (getDatabaseUploadsDir)
import PackedLines (pack)
import RecipeFixture
import Service (noExclusions)
import SubstanceRegistry (Cas (..), readCas)
import TestHelpers (mkActivity)
import Types
import UnitConversion (UnitConfig, buildFromCSV)
import Usage (anonymous)

spec :: Spec
spec = describe "RecipeWrite" $ do
    fillBookSpec
    planRecipesSpec
    writeRecipesSpec
    otherGesturesSpec
    describe "applyRecipes" $ do
        it "gives an empty database the processes of the model, with all they need" $ do
            db <- built (applyRecipes (judgedIn emptyDb) firstWrite)
            keysOf db `shouldBe` S.fromList (map snd mintedMade)
            linesOf (minted "farm" "IN organic") db `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            linesOf (minted "ginning" "IN organic") db `shouldBeNear` [(prActivity (minted "farm" "IN organic"), seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]
            supplierHeld (minted "ginning" "IN organic") (minted "farm" "IN organic") db `shouldBe` [True]
            bookTexts (rsBook (dbRecipes db)) `shouldBe` chainFiles

        it "gives the same whether two writes are applied together or one after the other" $ do
            one <- built (applyRecipes (judgedIn emptyDb) firstWrite)
            after <- built (applyRecipes (judgedIn one) renamedWrite)
            together <- built (applyRecipes (judgedIn emptyDb) (firstWrite <> renamedWrite))
            keysOf after `shouldBe` S.insert (minted "ginning" "TR conventional") (keysOf one)
            M.keys (bookTexts (rsBook (dbRecipes after))) `shouldBe` M.keys (M.insert "growing.toml" "" (M.delete "farm.toml" chainFiles))
            together `shouldHoldAs` after

        it "refuses an identifier that the texts of its variant do not give, naming both" $
            applying firstWrite{rwMade = M.insert (Variant "farm" "IN organic") (Just farmRef) (rwMade firstWrite)}
                `shouldBe` Left ("the recipe farm for IN organic does not make " <> processRefText farmRef <> ": its name, its place, its product and its unit give another identifier")

        it "refuses a variant that no longer computes, naming the cell" $
            applying (firstWrite <> rewriting (changed "chain.csv" "IN,1700" "IN," chainFiles)) `shouldBe` Left "chain.csv, IN organic: yield is empty"

        it "refuses files that mean nothing, naming the file" $
            applying (firstWrite <> firstWrite{rwFiles = M.singleton "place.csv" Nothing}) `shouldSatisfy` either ("ginning.toml, line electricity: no table is named place" `T.isInfixOf`) (const False)

        it "takes a column that nothing reads: only the person who writes is told" $
            applying (firstWrite <> rewriting (changed "place.csv" "place,electricity\nIN,grid_in\nTR,grid_tr" "place,electricity,altitude\nIN,grid_in,12\nTR,grid_tr,900" chainFiles)) `shouldBe` Right ()

        it "takes a line added for what its variant already takes: only the person who writes is told" $
            applying (firstWrite <> rewriting (excepting "ginning.toml" "IN organic" ["line = \"rail\"", "add = { kind = \"input\", supplier = \"lorry\", amount = 1, unit = \"t*km\" }"] chainFiles)) `shouldBe` Right ()
  where
    applying :: RecipesWritten -> Either Text ()
    applying = void . applyRecipes (judgedIn emptyDb)

fillBookSpec :: Spec
fillBookSpec = describe "fillBook" $ do
    describe "a supplier" $ do
        it "is found by its name, its place and its product, and nothing else of the files changes" $ do
            found <- filling sentFiles
            bookTexts (fiBook found) `shouldBe` chainFiles
            (missingIn found, fiMissingFlows found, fiWarnings found) `shouldBe` (M.empty, M.empty, [])
            fiChanged found
                `shouldBe` [ recordedAs (Left key) Nothing (Just ref) (Just "background")
                           | (key, ref) <- [("compost", compostRef), ("grid_in", gridInRef), ("grid_tr", gridTrRef), ("lorry", lorryRef), ("lpg_heat", heatRef), ("urea", ureaRef)]
                           ]
                    <> [Changed{chKey = Right "n2o", chBefore = Nothing, chAfter = Just (UUID.toText n2oId), chDatabase = Nothing}]

        it "brings its product, the flows of nature and the units that the database lacks, and no other" $ do
            brought <- fiFlows <$> filling sentFiles
            map tfId (afTech brought) `shouldBe` M.keys (sdbTechFlows background)
            map bfId (afBio brought) `shouldBe` [n2oId]
            afWaste brought `shouldBe` []
            S.fromList (map unitName (afUnits brought)) `shouldBe` S.fromList ["kWh", "MJ", "t*km"]
            again <- fillingIn (buyingFrom [("background", background)] homeDb) noRecipes sentFiles
            fiFlows again `shouldBe` mempty

        it "is looked for in every database at hand when none is named, and says which one has it" $ do
            found <- filling (suppliers "compost,background" "compost,")
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "of the database that holds the model is found too, and brings nothing" $ do
            own <- built (insertActivities fixtureUnits [inserted diggerRef (activityMaking "digging" diggerRef){activityLocation = "FR"}] homeDb)
            let row = "digger,,digging,FR,compost,kg,,,\n"
            found <- fillingIn (buyingFrom [("background", background)] own) noRecipes (M.adjust (<> row) "suppliers.csv" sentFiles)
            fileOf "suppliers.csv" (bookTexts (fiBook found)) `shouldBe` fileOf "suppliers.csv" chainFiles <> "digger,,digging,FR,compost,kg," <> processRefText diggerRef <> ",,\n"
            fiFlows found `shouldBe` mempty

        it "is not chosen among several of the same words: the answer names them all" $ do
            own <- built (insertActivities fixtureUnits [inserted diggerRef (activityMaking "compost production" diggerRef){activityLocation = "IN"}] homeDb)
            found <- fillingIn (buyingFrom [("background", background)] own) noRecipes (suppliers "compost,background" "compost,")
            missingIn found
                `shouldBe` M.singleton "compost" (Blocking ("suppliers.csv, compost: several processes have this name, this place and this product: write in id the one that is meant, " <> processRefText diggerRef <> " (in this database) or " <> processRefText compostRef <> " (in background)"))

        it "that no process answers comes with the nearest, their place and their product" $ do
            found <- filling (suppliers "compost production" "composted production")
            missingIn found
                `shouldBe` M.singleton "compost" (Blocking "suppliers.csv, compost: no process of background has this name, this place and this product; nearest: compost production (IN), which makes compost; urea production (GLO), which makes urea")
            supplierIds found `shouldSatisfy` notElem (processRefText compostRef)

        it "is not found under another case, nor in another place" $ do
            shouted <- filling (suppliers "compost production" "Compost production")
            M.keys (missingIn shouted) `shouldBe` ["compost"]
            moved <- filling (suppliers "compost production,IN" "compost production,TR")
            M.keys (missingIn moved) `shouldBe` ["compost"]

        it "given by its identifier has the words it lacks filled in" $ do
            found <- filling (suppliers "compost,background,compost production,IN,compost,kg," ("compost,background,,,,," <> processRefText compostRef))
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "given by its identifier alone has its database filled in" $ do
            found <- filling (suppliers "compost,background,compost production,IN,compost,kg," ("compost,,,,,," <> processRefText compostRef))
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "is refused when its words are not those of the process, all told at once" $ do
            refused (M.union (M.singleton "suppliers.csv" (fileOf "suppliers.csv" (changed "suppliers.csv" "compost production,IN,compost,kg" "compost production,FR,compost,t" chainFiles))) chainFiles)
                `shouldBe` ["suppliers.csv, compost: place is FR, and this process is in IN", "suppliers.csv, compost: unit is t, and this process is counted in kg"]
            refused (suppliers "compost,kg" "compost,t") `shouldBe` ["suppliers.csv, compost: unit is t, and this process is counted in kg"]

        it "has its unit read whatever its spelling" $ do
            found <- fillingIn (buyingFrom [("background", background)] emptyDb){wcUnits = spelledUnits} noRecipes (suppliers "compost,kg" "compost,kilogram")
            M.keys (missingIn found) `shouldBe` []

        it "already recorded, that no database holds any more, is lost: nothing is refused and its words stay" $ do
            found <- fillingIn (buyingFrom [] homeDb) (madeOf chainFiles chainMade) (changed "chain.csv" "1.60" "1.70" chainFiles)
            fiLost found `shouldBe` ["compost", "grid_in", "grid_tr", "lorry", "lpg_heat", "urea"]
            missingIn found `shouldBe` M.empty
            fiChanged found `shouldBe` []
            fileOf "suppliers.csv" (bookTexts (fiBook found)) `shouldBe` fileOf "suppliers.csv" chainFiles

        it "newly written, that no database holds, is not found" $ do
            found <- fillingIn (buyingFrom [("background", without compostRef)] emptyDb) noRecipes chainFiles
            fiLost found `shouldBe` []
            missingIn found
                `shouldBe` M.singleton "compost" (Blocking ("suppliers.csv, compost: no process has the identifier " <> processRefText compostRef <> "; nearest: urea production (GLO), which makes urea"))

        it "held by another database than the one named is said to be there, and its row stays" $ do
            let moved = buyingFrom [("background", without compostRef), ("release-2", background)] homeDb
            fresh <- fillingIn moved noRecipes chainFiles
            kept <- fillingIn moved (madeOf chainFiles chainMade) chainFiles
            map fiElsewhere [fresh, kept] `shouldBe` replicate 2 (M.singleton "compost" "release-2")
            map (bookTexts . fiBook) [fresh, kept] `shouldBe` replicate 2 chainFiles

        it "held by several others, and not by the one named, is not chosen among them" $ do
            let moved = buyingFrom [("background", without compostRef), ("release-1", background), ("release-2", background)] homeDb
            fresh <- fillingIn moved noRecipes chainFiles
            missingIn fresh `shouldBe` M.singleton "compost" (Blocking "suppliers.csv, compost: release-1 and release-2 hold this process, and background does not: write in database the one that is meant")
            kept <- fillingIn moved (madeOf chainFiles chainMade) chainFiles
            (fiSeveral kept, missingIn kept) `shouldBe` (M.singleton "compost" ("release-1" :| ["release-2"]), M.empty)

        it "that this model makes becomes the variant it is, by its words or by its identifier" $ do
            let farm = minted "farm" "IN organic"
                named row = changed "suppliers.csv" "urea,background" (row <> "\nurea,background") chainFiles
            byWords <- filling (named "farm_in,,\"seed cotton production, IN organic\",IN,seed cotton,kg,,,")
            byId <- filling (named ("farm_in,,,,,," <> processRefText farm <> ",,"))
            map (bookTexts . fiBook) [byWords, byId] `shouldBe` replicate 2 (named "farm_in,,,,,,,farm,IN organic")
            map fiWarnings [byWords, byId] `shouldBe` replicate 2 ["suppliers.csv, farm_in: this model makes this process, so the row now names the recipe farm for IN organic"]

        it "that this model makes is refused under the words of another" $
            refused (changed "suppliers.csv" "urea,background" ("farm_in,,wheat production,IN,,," <> processRefText (minted "farm" "IN organic") <> ",,\nurea,background") chainFiles)
                `shouldBe` ["suppliers.csv, farm_in: process is wheat production, and this process is seed cotton production, IN organic"]

        it "recorded in another database stays there, though a process of this one has its identifier" $ do
            own <- built (insertActivities fixtureUnits [inserted compostRef (activityMaking "Other compost" compostRef)] homeDb)
            found <- fillingIn (buyingFrom [("background", background)] own) noRecipes chainFiles
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "of a database this one does not buy from is refused" $
            refused (suppliers "compost,background" "compost,nowhere") `shouldBe` ["suppliers.csv, compost: this database does not buy from nowhere"]

        it "whose process was renamed since it was recorded is said, not refused" $ do
            let renamed = background{sdbActivities = M.adjust (\act -> act{activityName = "composting"}) (productKey compostRef) (sdbActivities background)}
            found <- fillingIn (buyingFrom [("background", renamed)] homeDb) (madeOf chainFiles chainMade) chainFiles
            fiContrary found `shouldBe` M.singleton "compost" (Blocking "suppliers.csv, compost: process is compost production, and this process is composting" :| [])
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "that a line hands a waste to brings that waste, as a waste alone" $ do
            brought <- fiFlows <$> fillingIn (buyingFrom [("background", treating "kg")] emptyDb) noRecipes discarding
            map wfName (afWaste brought) `shouldBe` ["sludge"]
            map tfName (afTech brought) `shouldNotContain` ["sludge"]

        it "that treats a waste counted in another unit than its flow cannot serve: nothing converts into it" $ do
            found <- fillingIn (buyingFrom [("background", treating "t")] emptyDb) noRecipes discarding
            missingIn found
                `shouldBe` M.singleton "sludge" (Blocking "suppliers.csv, sludge: this supplier is counted in \"t\", and what it treats in \"kg\": an amount handed to it cannot be converted")
            afWaste (fiFlows found) `shouldBe` []

        it "of a database that is not loaded waits for it" $ do
            found <- fillingIn (buyingFrom [] emptyDb) noRecipes sentFiles
            M.lookup "compost" (missingIn found) `shouldBe` Just (Blocking "suppliers.csv, compost: background is not loaded")

    describe "a flow" $ do
        it "that no database holds waits for the reason to create it" $ do
            found <- filling (flow "tannins,\"Tannins, vegetable\",water,,kg,,,")
            fiMissingFlows found `shouldBe` M.singleton "tannins" (Blocking "flows.csv, tannins: no such flow is known: give in new the reason to create it")

        it "is created once its reason is given, and the answer repeats it" $ do
            let tannins = authoredBioFlowUUID "Tannins, vegetable" (Compartment Water Nothing) "kg"
            found <- filling (flow "tannins,\"Tannins, vegetable\",water,,kg,1401-55-4,,no such flow in the background")
            fiMissingFlows found `shouldBe` M.empty
            [(bfId one, bfName one, bfCAS one) | one <- afBio (fiFlows found), bfId one /= n2oId] `shouldBe` [(tannins, "Tannins, vegetable", readCas "1401-55-4")]
            fiWarnings found `shouldBe` ["flows.csv, tannins: this flow is created, and may count in no score: no such flow in the background"]
            fileOf "flows.csv" (bookTexts (fiBook found)) `shouldBe` fileOf "flows.csv" chainFiles <> "tannins,\"Tannins, vegetable\",water,,kg,1401-55-4," <> UUID.toText tannins <> ",no such flow in the background\n"
            -- Sent back as the engine gave it, it exists: nothing more to say.
            db <- built (applyRecipes (judgedIn emptyDb) firstWrite{rwFlows = adopted <> fiFlows found})
            again <- fillingIn (buyingFrom [("background", background)] db) (dbRecipes db) (bookTexts (fiBook found))
            (fiWarnings again, fiFlows again) `shouldBe` ([], mempty)

        it "that exists is taken though a reason to create it is given, and the answer says so" $ do
            found <- filling (changed "flows.csv" "kg,,," "kg,,,missing" sentFiles)
            map bfId (afBio (fiFlows found)) `shouldBe` [n2oId]
            fiWarnings found `shouldBe` ["flows.csv, n2o: this flow exists, and is not created"]

        it "is refused under another number than its own" $
            refusedBeside background{sdbBioFlows = M.map (\one -> one{bfCAS = readCas "10024-97-2"}) (sdbBioFlows background)} (changed "flows.csv" "kg,,," "kg,7446-09-5,," sentFiles)
                `shouldBe` ["flows.csv, n2o: cas is 7446-09-5, and this flow has 10024-97-2"]

        it "of two that share its name and its compartment is not chosen: both are named" $ do
            let twin = mkUUID 202
                doubled = background{sdbBioFlows = M.union (sdbBioFlows background) (M.fromList [(twin, one{bfId = twin}) | one <- M.elems (sdbBioFlows background)])}
            found <- fillingIn (buyingFrom [("background", doubled)] emptyDb) noRecipes sentFiles
            fiMissingFlows found
                `shouldBe` M.singleton "n2o" (Blocking ("flows.csv, n2o: several flows have this name and this compartment: write in id the one that is meant, " <> UUID.toText n2oId <> " (kg) or " <> UUID.toText twin <> " (kg)"))

        it "that two databases hold is one flow" $ do
            found <- fillingIn (buyingFrom [("background", background), ("release-2", background)] emptyDb) noRecipes sentFiles
            bookTexts (fiBook found) `shouldBe` chainFiles

        it "given by its identifier has the words it lacks filled in, and is refused under others" $ do
            found <- filling (changed "flows.csv" "Dinitrogen monoxide,air,,kg" ",,," chainFiles)
            bookTexts (fiBook found) `shouldBe` chainFiles
            refused (changed "flows.csv" "Dinitrogen monoxide,air,,kg" "Methane,water,,t" chainFiles)
                `shouldBe` ["flows.csv, n2o: name is Methane, and this flow is Dinitrogen monoxide", "flows.csv, n2o: compartment is water, and this flow is in air", "flows.csv, n2o: unit is t, and this flow is counted in kg"]

        it "is refused under another name even when its unit is unknown" $
            refusedBeside background{sdbBioFlows = M.map (\one -> one{bfUnitId = mkUUID 997}) (sdbBioFlows background)} (changed "flows.csv" "Dinitrogen monoxide,air,,kg" "Methane,air,," chainFiles)
                `shouldBe` ["flows.csv, n2o: name is Methane, and this flow is Dinitrogen monoxide"]

        it "with no compartment, or no unit when it must be created, waits for it" $ do
            nowhere <- filling (changed "flows.csv" "monoxide,air" "monoxide," sentFiles)
            fiMissingFlows nowhere `shouldBe` M.singleton "n2o" (Blocking "flows.csv, n2o: compartment is empty")
            uncounted <- filling (flow "tannins,Tannins,water,,,,,new here")
            fiMissingFlows uncounted `shouldBe` M.singleton "tannins" (Blocking "flows.csv, tannins: unit is empty")

        it "that must be created in a unit nobody knows is refused" $
            refused (flow "tannins,Tannins,water,,furlong,,,new here") `shouldSatisfy` \said -> map (T.isPrefixOf "flows.csv, tannins: ") said == [True]

        it "whose identifier no database holds is not found" $ do
            found <- filling (changed "flows.csv" (UUID.toText n2oId) (UUID.toText (mkUUID 999)) chainFiles)
            fiMissingFlows found `shouldBe` M.singleton "n2o" (Blocking ("flows.csv, n2o: no flow has the identifier " <> UUID.toText (mkUUID 999)))

        it "in a compartment that does not exist, or with a number that is not one, is refused" $
            refused (M.insert "flows.csv" "flows,name,compartment,subcompartment,unit,cas,id,new\nn2o,Dinitrogen monoxide,aire,,kg,,,\nother,Other,air,,kg,12,,new here\n" sentFiles)
                `shouldBe` ["flows.csv, n2o: unknown compartment medium \"aire\" (expected one of: air, water, soil, natural resource, inventory indicator, economic, waste, social, immaterial emission)", "flows.csv, other: \"12\" is not a CAS registry number: one is written digits-two digits-check digit, as 7446-09-5"]

    describe "a list" $ do
        it "that gives no number to its rows gets them, from 1" $ do
            found <- filling (M.insert "fertiliser_use.csv" "chain,fertiliser,quantity\nIN organic,compost,5000\nTR conventional,urea,150\n" sentFiles)
            fileOf "fertiliser_use.csv" (bookTexts (fiBook found)) `shouldBe` "row,chain,fertiliser,quantity\n1,IN organic,compost,5000\n2,TR conventional,urea,150\n"

        it "with one row that has no number gives it the one after the largest" $ do
            found <- filling (M.insert "fertiliser_use.csv" "row,chain,fertiliser,quantity\n1,IN organic,compost,5000\n,IN organic,urea,20\n4,TR conventional,urea,150\n" sentFiles)
            fileOf "fertiliser_use.csv" (bookTexts (fiBook found)) `shouldBe` "row,chain,fertiliser,quantity\n1,IN organic,compost,5000\n5,IN organic,urea,20\n4,TR conventional,urea,150\n"

    it "says at once what is refused in the suppliers and in the flows" $
        refused (changed "flows.csv" "monoxide,air" "monoxide,aire" (suppliers "compost,background" "compost,nowhere"))
            `shouldSatisfy` \said -> map (T.takeWhile (/= ',')) said == ["suppliers.csv", "flows.csv"]
  where
    filling :: M.Map FileName Text -> IO Filled
    filling = fillingIn (buyingFrom [("background", background)] emptyDb) noRecipes

    fillingIn :: WriteContext -> Recipes -> M.Map FileName Text -> IO Filled
    fillingIn given kept = either (fail . T.unpack . T.unlines . NE.toList) pure . fillBook given nothingMoves kept . readingOf

    refused :: M.Map FileName Text -> [Text]
    refused = refusedBeside background

    refusedBeside :: SimpleDatabase -> M.Map FileName Text -> [Text]
    refusedBeside sold = either NE.toList (const []) . fillBook (buyingFrom [("background", sold)] emptyDb) nothingMoves noRecipes . readingOf

    -- The model as it is sent, one text of its suppliers in the place of another.
    suppliers :: Text -> Text -> M.Map FileName Text
    suppliers old new = changed "suppliers.csv" old new sentFiles

    -- The model as the engine keeps it, one flow more.
    flow :: Text -> M.Map FileName Text
    flow row = M.adjust (<> row <> "\n") "flows.csv" chainFiles

    supplierIds :: Filled -> [Text]
    supplierIds found = concatMap (T.splitOn ",") (T.lines (fileOf "suppliers.csv" (bookTexts (fiBook found))))

    recordedAs :: Either SupplierKey FlowKey -> Maybe ProcessRef -> Maybe ProcessRef -> Maybe DatabaseName -> Changed
    recordedAs key before after place = Changed{chKey = key, chBefore = processRefText <$> before, chAfter = processRefText <$> after, chDatabase = place}

planRecipesSpec :: Spec
planRecipesSpec = do
    describe "planRecipes" $ do
        it "makes every variant that nothing blocks, and says once what blocks the others" $ do
            (db, told) <- writing (beside emptyDb) sentFiles
            rtMade told `shouldBe` M.fromList mintedMade
            rtBlocked told `shouldBe` M.singleton (Blocking "chain.csv, TR conventional: lpg_ginning is empty") (ginningTr :| [])
            (rtRemoved told, rtReady told, rtUncounted told, rtWarnings told) `shouldBe` (M.empty, [], [], [])
            rtFiles told `shouldBe` chainFiles
            keysOf db `shouldBe` S.fromList (map snd mintedMade)
            linesOf (minted "ginning" "IN organic") db `shouldBeNear` [(prActivity (minted "farm" "IN organic"), seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]

        it "records the processes it makes or removes, and none that stays as it was" $ do
            new <- planning (beside emptyDb) sentFiles
            rwMade . tnWritten <$> plWritten new `shouldBe` Just (rwMade firstWrite)
            db <- fst <$> writing (beside emptyDb) sentFiles
            same <- planning (beside db) (changed "chain.csv" "1.60" "1.70" chainFiles)
            rwMade . tnWritten <$> plWritten same `shouldBe` Just M.empty
            renamed <- shouldPlan (planRecipes (beside db) (filesAlone (rwFiles renamedWrite)))
            rwMade . tnWritten <$> plWritten renamed `shouldBe` Just (rwMade renamedWrite)

        it "brings the flows and the units of what is made, and none of what the database holds" $ do
            brought <- maybe mempty (rwFlows . tnWritten) . plWritten <$> planning (beside emptyDb) sentFiles
            S.fromList (map tfName (afTech brought)) `shouldBe` S.fromList ["compost", "urea", "electricity", "lorry transport", "heat", "seed cotton", "cotton fibre"]
            db <- fst <$> writing (beside emptyDb) sentFiles
            again <- planning (beside db) (changed "chain.csv" "1.60" "1.70" chainFiles)
            rwFlows . tnWritten <$> plWritten again `shouldBe` Just mempty

        it "brings the unit a recipe counts its product in" $ do
            (db, told) <- writing (beside emptyDb) (changed "farm.toml" "amount = 1, unit = \"kg\"" "amount = 0.001, unit = \"t\"" sentFiles)
            M.keys (rtMade told) `shouldBe` [farmIn, farmTr, ginningIn]
            [unitName unit | Just ref <- [M.lookup farmIn (rtMade told)], Just flow <- [M.lookup (prProduct ref) (dbTechFlows db)], Just unit <- [M.lookup (tfUnitId flow) (dbUnits db)]] `shouldBe` ["t"]
            lookup (maybe (mkUUID 0) prActivity (M.lookup farmIn (rtMade told))) (linesOf (minted "ginning" "IN organic") db) `shouldSatisfy` maybe False (\amount -> abs (amount - seedCotton / 1000) < 1e-9)

        it "gives a process the identifier it would have written by hand, whatever the spelling of its unit" $ do
            let spelled = emptyDb{dbUnits = M.map (\unit -> if unitName unit == "kg" then unit{unitName = "kilogram"} else unit) (dbUnits emptyDb)}
                given = (beside spelled){wcUnits = spelledUnits}
                byHand = AuthoredActivity{aaName = "seed cotton production, IN organic", aaLocation = "IN", aaDescription = [], aaProducts = OneProduct (made "seed cotton" 1), aaExchanges = [], aaEntries = []}
            made' <- rtMade . plReport <$> planning given sentFiles
            (written, _) <- either (fail . show) pure (validateAuthored (editingContext spelledUnits spelled []) [byHand])
            [rowProducts (riRow one) | one <- written] `shouldBe` [[ref] | Just ref <- [M.lookup farmIn made']]
            M.lookup farmIn made' `shouldNotBe` Just (minted "farm" "IN organic")

        it "makes the variant whose missing cell is given, and no other" $ do
            db <- held
            (after, told) <- writing (beside db) (M.singleton "chain.csv" (fileOf "chain.csv" filledCell))
            rtMade told `shouldBe` M.singleton ginningTr (minted "ginning" "TR conventional")
            (rtRemoved told, rtBlocked told, rtChanged told) `shouldBe` (M.empty, M.empty, [])
            keysOf after `shouldBe` S.insert (minted "ginning" "TR conventional") (keysOf db)

        it "writes nothing when nothing changes" $ do
            db <- held
            map (isNothing . plWritten) <$> traverse (planning (beside db)) [M.empty, chainFiles] `shouldReturn` [True, True]

        it "keeps in the journal only the files that change" $ do
            db <- held
            planned <- planning (beside db) filledCell
            M.keys . rwFiles . tnWritten <$> plWritten planned `shouldBe` Just ["chain.csv"]

        it "refuses at once what no cell reads, what no cell names, and a supplier that cannot be" $
            refusals (beside emptyDb) (changed "suppliers.csv" "urea,background" "rail,background,rail transport,GLO,rail transport,t*km,,,\nurea,nowhere" (withAltitude sentFiles))
                `shouldBe` ["suppliers.csv, urea: this database does not buy from nowhere", "chain.csv: altitude is read by no recipe", "suppliers.csv: rail is used by no cell"]

        it "refuses to remove a file the model does not have" $ do
            db <- held
            refusalsOf (planRecipes (beside db) (filesAlone (M.fromList [("farms.toml", Nothing), ("chain.csv", Just (fileOf "chain.csv" filledCell))])))
                `shouldBe` ["farms.toml: this database holds no such file"]

        it "blocks the variants whose supplier is not found, with what comes nearest" $ do
            (_, told) <- writing (beside emptyDb) (changed "suppliers.csv" "liquefied" "liquified" sentFiles)
            M.keys (rtMade told) `shouldBe` [farmIn, farmTr]
            rtBlocked told
                `shouldBe` M.fromList
                    [ (Blocking "chain.csv, TR conventional: lpg_ginning is empty", ginningTr :| [])
                    , (Blocking "suppliers.csv, lpg_heat: no process of background has this name, this place and this product; nearest: heat from liquefied gas (GLO), which makes heat", ginningIn :| [ginningTr])
                    ]

        it "blocks the variants whose supplier has an identifier that nothing answers" $ do
            let strange = processRefText (ProcessRef (mkUUID 998) (prProduct compostRef))
            (_, told) <- writing (beside emptyDb) (changed "suppliers.csv" (processRefText compostRef) strange chainFiles)
            rtMade told `shouldBe` M.singleton farmTr (minted "farm" "TR conventional")
            M.lookup (Blocking ("suppliers.csv, compost: no process has the identifier " <> strange <> "; nearest: compost production (IN), which makes compost; urea production (GLO), which makes urea")) (rtBlocked told)
                `shouldBe` Just (farmIn :| [ginningIn])

        it "keeps waiting under an identifier written before its database was there, once it names another process" $ do
            let misnamed = changed "suppliers.csv" (processRefText compostRef) (processRefText ureaRef) chainFiles
            (db, _) <- writing (buyingFrom [] emptyDb) misnamed
            (_, told) <- writing (beside db) M.empty
            rtMade told `shouldBe` M.singleton farmTr (minted "farm" "TR conventional")
            M.lookup (Blocking "suppliers.csv, compost: process is compost production, and this process is urea production") (rtBlocked told)
                `shouldBe` Just (farmIn :| [ginningIn])
            rtWarnings told `shouldBe` ["suppliers.csv, compost: place is IN, and this process is in GLO", "suppliers.csv, compost: product is compost, and this process makes urea"]

        it "keeps waiting under the identifier of a flow written before its database was there, once it names another flow" $ do
            (db, _) <- writing (buyingFrom [] emptyDb) (changed "flows.csv" "Dinitrogen monoxide" "Methane" chainFiles)
            (_, told) <- writing (beside db) M.empty
            rtMade told `shouldBe` M.empty
            M.lookup (Blocking "flows.csv, n2o: name is Methane, and this flow is Dinitrogen monoxide") (rtBlocked told)
                `shouldBe` Just (farmIn :| [farmTr, ginningIn, ginningTr])

        it "keeps a process already made when its supplier is renamed, and makes no new one from it" $ do
            db <- held
            let renaming = background{sdbActivities = M.adjust (\act -> act{activityName = "ginning heat"}) (productKey heatRef) (sdbActivities background)}
            (_, told) <- writing (buyingFrom [("background", renaming)] db) (changed "chain.csv" "210,,25" "210,5,25" chainFiles)
            (rtMade told, rtRemoved told) `shouldBe` (M.empty, M.empty)
            rtBlocked told
                `shouldBe` M.singleton (Blocking "suppliers.csv, lpg_heat: process is heat from liquefied gas, and this process is ginning heat") (ginningTr :| [])

        it "says that a supplier is not found though no amount needs it" $ do
            let strange = processRefText (ProcessRef (mkUUID 998) (prProduct compostRef))
            db <- held
            told <- plReport <$> planning (beside db) (changed "suppliers.csv" (processRefText compostRef) strange (changed "fertiliser_use.csv" "compost,5000" "compost,0" chainFiles))
            rtRemoved told `shouldBe` M.empty
            rtWarnings told `shouldSatisfy` any (T.isPrefixOf ("suppliers.csv, compost: no process has the identifier " <> strange))

        it "refuses what would stop computing a process already made" $ do
            db <- held
            refusals (beside db) (changed "suppliers.csv" ("lpg_heat,background,heat from liquefied gas,GLO,heat,MJ," <> processRefText heatRef) "lpg_heat,background,heat from liquified gas,GLO,heat,MJ," chainFiles)
                `shouldBe` ["suppliers.csv, lpg_heat: no process of background has this name, this place and this product; nearest: heat from liquefied gas (GLO), which makes heat. What is already made would be lost: the recipe ginning for IN organic"]
            refusals (beside db) (changed "chain.csv" "180,0,30" "180,,30" chainFiles)
                `shouldBe` ["chain.csv, IN organic: lpg_ginning is empty. What is already made would be lost: the recipe ginning for IN organic"]
            refusals (beside db) (changed "chain.csv" "IN,1700" "IN," chainFiles)
                `shouldBe` ["chain.csv, IN organic: yield is empty. What is already made would be lost: the recipe farm for IN organic and the recipe ginning for IN organic"]

        it "refuses a check that a process already made does not pass, with both values" $ do
            db <- held
            refusals (beside db) checked `shouldBe` ["ginning.toml, check mass: 900 where 1000 is expected, within 5. What is already made would be lost: the recipe ginning for IN organic"]

        it "takes a supplier that an exception alone names, with its product, from the database it is in" $ do
            let onlyThere = changed "place.csv" "TR,grid_tr" "TR,grid_in" sentFiles
            refusals (beside emptyDb) onlyThere `shouldBe` ["suppliers.csv: grid_tr is used by no cell"]
            (after, told) <- writing (beside emptyDb) (excepting "ginning.toml" "IN organic" ["line = \"lorry\"", "replace = { supplier = \"grid_tr\", unit = \"kWh\" }"] onlyThere)
            rtMade told `shouldBe` M.fromList mintedMade
            map fst (linesOf (minted "ginning" "IN organic") after) `shouldContain` [prActivity gridTrRef]

        it "brings the product of a supplier that nothing but an exception buys" $ do
            let files = excepting "farm.toml" "IN organic" ["line = \"rail\"", "add = { kind = \"input\", supplier = \"rail\", amount = 1, unit = \"MJ\" }"] $ M.adjust (<> "rail,background,heat from liquefied gas,GLO,heat,MJ,,,\n") "suppliers.csv" farmsAlone
            (after, told) <- writing (beside emptyDb) files
            M.keys (rtMade told) `shouldBe` [farmIn, farmTr]
            lookup (prActivity heatRef) (linesOf (minted "farm" "IN organic") after) `shouldBe` Just 1

        it "refuses a line added for what its variant already takes, naming the one to correct" $
            refusals (beside emptyDb) (excepting "ginning.toml" "IN organic" ["line = \"rail\"", "add = { kind = \"input\", supplier = \"lorry\", amount = 1, unit = \"t*km\" }"] sentFiles)
                `shouldBe` ["ginning.toml, exception IN organic, rail: the line lorry already takes what it adds: correct that line"]

        it "writes a process whose check fails, once the value is accepted" $ do
            db <- held
            (_, told) <- writing (beside db) (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 900"] checked)
            (rtRemoved told, rtWarnings told) `shouldBe` (M.empty, [])

        it "says that the checks do not see an exception made to a line" $ do
            (_, told) <- writing (beside emptyDb) (excepting "ginning.toml" "IN organic" ["line = \"lpg\"", "remove = true"] (excepting "ginning.toml" "IN organic" ["check = \"mass\"", "accept = 900"] checked))
            rtWarnings told `shouldBe` ["ginning.toml, checks: they read the tables, and do not see the exceptions made to the lines of IN organic"]

        it "has a variant with an exception follow its recipe for the rest" $ do
            let except = excepting "ginning.toml" "IN organic" ["line = \"electricity\"", "replace = { supplier = \"grid_tr\" }"]
            (db, _) <- writing (beside emptyDb) (except chainFiles)
            (after, _) <- writing (beside db) (except (changed "ginning.toml" "haul_ginning * fibre_share" "2 * haul_ginning * fibre_share" chainFiles))
            let ginned = minted "ginning" "IN organic"
                haul = lookup (prActivity lorryRef) . linesOf ginned
            haul after `shouldBe` ((2 *) <$> haul db)
            map fst (linesOf ginned after) `shouldContain` [prActivity gridTrRef]

        it "blocks a new variant that does not pass a check" $ do
            (_, told) <- writing (beside emptyDb) checked
            M.keys (rtMade told) `shouldBe` [farmIn, farmTr]
            M.lookup (Blocking "ginning.toml, check mass: 900 where 1000 is expected, within 5") (rtBlocked told) `shouldBe` Just (ginningIn :| [])

        it "keeps the processes already made when the database they buy from is away, and lists what is lost" $ do
            db <- held
            (after, told) <- writing (buyingFrom [] db) (changed "chain.csv" "1.60" "1.70" chainFiles)
            keysOf after `shouldBe` keysOf db
            rtLost told `shouldBe` ["compost", "grid_in", "grid_tr", "lorry", "lpg_heat", "urea"]
            (rtMade told, rtRemoved told) `shouldBe` (M.empty, M.empty)
            linesOf (minted "ginning" "IN organic") after `shouldSatisfy` (/= linesOf (minted "ginning" "IN organic") db)

        it "makes no new process with a supplier that is lost, and writes the rest" $ do
            db <- held
            (after, told) <- writing (buyingFrom [] db) oneMore
            keysOf after `shouldBe` keysOf db
            M.lookup (Blocking "suppliers.csv, compost: no loaded database holds this process") (rtBlocked told)
                `shouldBe` Just (Variant "farm" "IN modern" :| [Variant "ginning" "IN modern"])
            bookTexts (rsBook (dbRecipes after)) `shouldBe` oneMore

        it "makes a renamed process anew: the old ones are said removed, and what buys them follows" $ do
            db <- held
            (after, told) <- writing (beside db) renamed
            rtRemoved told `shouldBe` M.fromList [(farmIn, minted "farm" "IN organic"), (farmTr, minted "farm" "TR conventional")]
            M.keys (rtMade told) `shouldBe` [farmIn, farmTr]
            S.member (minted "farm" "IN organic") (keysOf after) `shouldBe` False
            [prActivity ref | (variant, ref) <- M.toList (rtMade told), variant == farmIn] `shouldBe` [buys | (buys, _) <- linesOf (minted "ginning" "IN organic") after, buys `notElem` map prActivity [gridInRef, lorryRef]]

        it "refuses to rename or to remove a process that one written by hand buys, naming it" $ do
            db <- held >>= buying "Weaving" (minted "farm" "IN organic")
            refusals (beside db) renamed `shouldBe` ["the recipe farm for IN organic cannot be removed or renamed: what it makes is bought by Weaving (FR); to leave it there as a process written by hand, keep " <> processRefText (minted "farm" "IN organic")]
            sold <- held >>= buying "Spinning" (minted "ginning" "IN organic")
            refusals (beside sold) withoutOrganic `shouldBe` ["the recipe ginning for IN organic cannot be removed or renamed: what it makes is bought by Spinning (FR); to leave it there as a process written by hand, keep " <> processRefText (minted "ginning" "IN organic")]

        it "removes a variant that nothing written buys" $ do
            db <- held
            (after, told) <- writing (beside db) withoutOrganic
            rtRemoved told `shouldBe` M.fromList [(farmIn, minted "farm" "IN organic"), (ginningIn, minted "ginning" "IN organic")]
            keysOf after `shouldBe` S.fromList [minted "farm" "TR conventional"]

        it "keeps the same processes when a recipe changes its file" $ do
            db <- held
            planned <- shouldPlan (planRecipes (beside db) (filesAlone (M.fromList [("farm.toml", Nothing), ("growing.toml", M.lookup "farm.toml" chainFiles), ("ginning.toml", M.lookup "ginning.toml" (changed "ginning.toml" "recipe = \"farm\"" "recipe = \"growing\"" chainFiles))])))
            let told = plReport planned
            (rtMade told, rtRemoved told) `shouldBe` (M.empty, M.empty)
            after <- applying (beside db) planned
            keysOf after `shouldBe` keysOf db
            M.keys (rsMade (dbRecipes after)) `shouldBe` ["ginning", "growing"]

        it "refuses two variants that would be one process, and one that would be a process written by hand" $ do
            refusals (beside emptyDb) (changed "farm.toml" "production, {chain}" "production, {place}" (changed "chain.csv" "TR conventional,TR" "TR conventional,IN" sentFiles))
                `shouldBe` ["the recipe farm for IN organic and the recipe farm for TR conventional have one identifier"]
            let farm = minted "farm" "IN organic"
            own <- built (insertActivities fixtureUnits [inserted farm (activityMaking "seed cotton production, IN organic" farm){activityLocation = "IN"}] homeDb)
            refusals (beside own) sentFiles `shouldBe` ["seed cotton production, IN organic (IN) and the recipe farm for IN organic have one identifier: for the model to make this process from now on, take over " <> processRefText farm]

        it "says what is counted nowhere, with the reason written" $ do
            (_, told) <- writing (beside emptyDb) (changed "fertiliser.csv" "compost,compost" "compost,none: grown on site" (changed "suppliers.csv" "compost,background,compost production,IN,compost,kg,,,\n" "" sentFiles))
            [(ucVariant one, ucLine one) | one <- rtUncounted told] `shouldBe` [(farmIn, "fertilisers")]

        it "says which row names another process than before" $ do
            db <- held
            (after, told) <- writing (beside db) (changed "suppliers.csv" ("grid_in,background,electricity supply,IN,electricity,kWh," <> processRefText gridInRef) ("grid_in,background,,,,," <> processRefText gridTrRef) chainFiles)
            rtChanged told `shouldBe` [Changed{chKey = Left "grid_in", chBefore = Just (processRefText gridInRef), chAfter = Just (processRefText gridTrRef), chDatabase = Just "background"}]
            map fst (linesOf (minted "ginning" "IN organic") after) `shouldContain` [prActivity gridTrRef]

    describe "tryRecipes" $ do
        it "refuses with the words of the write, and otherwise plans what the write does" $ do
            db <- held
            let answers = [(planRecipes given (filesAlone files), tryRecipes given (filesAlone files)) | given <- [beside emptyDb, beside db], files <- M.singleton "farms.toml" Nothing : map (M.map Just) everyKind]
            for_ answers $ \case
                (Left why, Left alike) -> alike `shouldBe` why
                (Left why, Right tried) -> trRefusals tried `shouldBe` NE.toList why
                (Right _, Left why) -> expectationFailure ("the write takes what the trial refuses: " <> show why)
                (Right planned, Right tried) -> do
                    trRefusals tried `shouldBe` []
                    trReport tried `shouldBe` plReport planned
                    fmap (rwFiles . tnWritten) (trWritten tried) `shouldBe` fmap (rwFiles . tnWritten) (plWritten planned)
                    fmap ((`M.withoutKeys` M.keysSet (trHeldBack tried)) . rwMade . tnWritten) (trWritten tried) `shouldBe` fmap (rwMade . tnWritten) (plWritten planned)
            [any kind answers | kind <- [isLeft . snd, either (const False) (not . null . trRefusals) . snd, either (const False) (not . M.null . trHeldBack) . snd]] `shouldBe` [True, True, True]

        it "makes a process that only a check holds back, with the one that buys from it, and says so" $ do
            let files = M.adjust (<> "\n[[checks]]\ncheck = \"yield\"\nname = \"Yield\"\nleft = \"yield\"\nright = 2000\nwithin = 5\n") "farm.toml" chainFiles
                low = Blocking "farm.toml, check yield: 1700 where 2000 is expected, within 5"
                high = Blocking "farm.toml, check yield: 3800 where 2000 is expected, within 5"
            tried <- trying (beside emptyDb) files
            trRefusals tried `shouldBe` []
            trHeldBack tried `shouldBe` M.fromList [(farmIn, low :| []), (farmTr, high :| []), (ginningIn, low :| [])]
            fmap (M.keys . rwMade . tnWritten) (trWritten tried) `shouldBe` Just [farmIn, farmTr, ginningIn]
            rtMade (trReport tried) `shouldBe` M.empty

        it "keeps a process already made that a check refuses, and says the refusal" $ do
            db <- held
            tried <- trying (beside db) checked
            trRefusals tried `shouldBe` refusals (beside db) checked
            (fmap (rwMade . tnWritten) (trWritten tried), M.keys (trStopped tried)) `shouldBe` (Just M.empty, [])
            M.keys (trHeldBack tried) `shouldBe` [ginningIn]

        it "stops a process already made that has no number any more, with the reason" $ do
            db <- held
            tried <- trying (beside db) (changed "chain.csv" "180,0,30" "180,,30" chainFiles)
            fmap (\one -> (soVariant one, soWhy one)) (trStopped tried) `shouldBe` M.singleton (minted "ginning" "IN organic") (ginningIn, Blocking "chain.csv, IN organic: lpg_ginning is empty" :| [])
            fmap (rwMade . tnWritten) (trWritten tried) `shouldBe` Just (M.singleton ginningIn Nothing)

    describe "readRecipes" $ do
        it "gives the files as they are kept, and what blocks the variants that are not made" $ do
            db <- held
            let told = readRecipes (beside db)
            rtFiles told `shouldBe` chainFiles
            (rtMade told, rtReady told, rtLost told) `shouldBe` (M.empty, [], [])
            rtBlocked told `shouldBe` M.singleton (Blocking "chain.csv, TR conventional: lpg_ginning is empty") (ginningTr :| [])

        it "says that a variant is ready once its database came back, and a write without any file makes it" $ do
            (away, told) <- writing (buyingFrom [] emptyDb) chainFiles
            rtMade told `shouldBe` M.empty
            rtReady (readRecipes (buyingFrom [] away)) `shouldBe` []
            rtReady (readRecipes (beside away)) `shouldBe` [farmIn, farmTr, ginningIn]
            (back, made') <- writing (beside away) M.empty
            rtMade made' `shouldBe` M.fromList mintedMade
            keysOf back `shouldBe` S.fromList (map snd mintedMade)

        it "of a database that has no model says nothing" $
            readRecipes (beside emptyDb) `shouldBe` RecipesReport{rtFiles = M.empty, rtMade = M.empty, rtRemoved = M.empty, rtTaken = M.empty, rtKept = M.empty, rtReady = [], rtBlocked = M.empty, rtUncounted = [], rtLost = [], rtElsewhere = M.empty, rtSeveral = M.empty, rtChanged = [], rtWarnings = []}

        it "still answers when a write of the same files would be refused, and says why" $ do
            db <- held
            let told = readRecipes (beside db{dbRecipes = (dbRecipes db){rsBook = readingOf (withAltitude chainFiles)}})
            rtWarnings told `shouldBe` ["A write of these files would be refused: chain.csv: altitude is read by no recipe"]
            M.size (rtBlocked told) `shouldBe` 1
    describe "the sheet of files that are not written" $ do
        it "computes the lines of variants that no database has yet, its suppliers in words" $ do
            sheet <- sheeting (beside emptyDb) sentFiles
            M.map svMade (shVariants sheet) `shouldBe` M.fromList [(one, False) | one <- [farmIn, farmTr, ginningIn, ginningTr]]
            [line | one <- [farmIn, farmTr, ginningIn], (line, Left _) <- linesOfSheet one sheet] `shouldBe` []
            [reCalled (coReached counted) | (_, Right Given{gvCounts = Right counted}) <- linesOfSheet farmIn sheet] `shouldBe` ["compost", "n2o"]
            (M.null (shChoices sheet), shRefusals sheet) `shouldBe` (True, [])
            shFiles sheet `shouldBe` chainFiles

        it "stops the line whose cell is empty, and gives the others" $ do
            sheet <- sheeting (beside emptyDb) sentFiles
            [(line, map blockingText (NE.toList why)) | (line, Left why) <- linesOfSheet ginningTr sheet] `shouldBe` [("lpg", ["chain.csv, TR conventional: lpg_ginning is empty"])]
            length (linesOfSheet ginningTr sheet) `shouldBe` length (linesOfSheet ginningIn sheet)
            fmap (map blockingText . svWaits) (M.lookup ginningTr (shVariants sheet)) `shouldBe` Just ["chain.csv, TR conventional: lpg_ginning is empty"]

        it "names each process as the write will, and says which are made" $ do
            sheet <- sheeting (beside emptyDb) sentFiles
            [(one, naRef named) | (one, SheetVariant{svNamed = Right named}) <- M.toList (shVariants sheet), one /= ginningTr] `shouldBe` mintedMade
            db <- held
            again <- sheeting (beside db) M.empty
            [one | (one, SheetVariant{svMade = True}) <- M.toList (shVariants again)] `shouldBe` map fst mintedMade
            shFiles again `shouldBe` chainFiles

        it "gives the processes to choose from when a supplier is named for none, or for several" $ do
            none <- sheeting (beside emptyDb) (changed "suppliers.csv" "compost production,IN" "composted production,IN" sentFiles)
            M.map refsOf (shChoices none) `shouldBe` M.singleton "compost" (Left [compostRef, ureaRef])
            [line | (line, Left _) <- linesOfSheet farmIn none] `shouldBe` ["fertilisers"]
            own <- built (insertActivities fixtureUnits [inserted diggerRef (activityMaking "compost production" diggerRef){activityLocation = "IN"}] homeDb)
            several <- sheeting (beside own) (changed "suppliers.csv" "compost,background" "compost," sentFiles)
            M.map refsOf (shChoices several) `shouldBe` M.singleton "compost" (Right (diggerRef :| [compostRef]))

        it "gives the databases to choose from when several hold the process of an identifier" $ do
            sheet <- sheeting (buyingFrom [("background", without compostRef), ("release-1", background), ("release-2", background)] homeDb) chainFiles
            M.map homesOf (shChoices sheet) `shouldBe` M.singleton "compost" [In "release-1", In "release-2"]

        it "gives nothing to choose when another choice would change nothing" $ do
            away <- sheeting (buyingFrom [] emptyDb) sentFiles
            M.keys (shChoices away) `shouldBe` []
            map blockingText (foldMap svWaits (M.lookup farmIn (shVariants away))) `shouldContain` ["suppliers.csv, compost: background is not loaded"]
            otherUnit <- sheeting (buyingFrom [("background", treating "t")] emptyDb) discarding
            M.keys (shChoices otherUnit) `shouldBe` []

        it "says what would refuse the write, and still gives the lines" $ do
            sheet <- sheeting (beside emptyDb) (withAltitude sentFiles)
            shRefusals sheet `shouldBe` ["chain.csv: altitude is read by no recipe"]
            length (linesOfSheet farmIn sheet) `shouldBe` 2
  where
    beside :: Database -> WriteContext
    beside = buyingFrom [("background", background)]

    sheeting :: WriteContext -> M.Map FileName Text -> IO Sheet
    sheeting given = either (fail . T.unpack . T.unlines . NE.toList) pure . sheetOf given . filesAlone . M.map Just

    linesOfSheet :: Variant -> Sheet -> [(Text, Either (NonEmpty Blocking) Given)]
    linesOfSheet one sheet = [(name, line) | Just found <- [M.lookup one (shVariants sheet)], (written, line) <- svLines found, let LineName name = rlName (vlLine written)]

    homesOf :: Choice -> [SupplierHome]
    homesOf = \case
        Nearest _ -> []
        Matching offers -> map (swDatabase . ofWords) (NE.toList offers)

    refsOf :: Choice -> Either [ProcessRef] (NonEmpty ProcessRef)
    refsOf = \case
        Nearest offers -> Left (map ofRef offers)
        Matching offers -> Right (NE.map ofRef offers)

    planning :: WriteContext -> M.Map FileName Text -> IO RecipePlan
    planning given = shouldPlan . planRecipes given . filesAlone . M.map Just

    shouldPlan :: Either (NonEmpty Text) RecipePlan -> IO RecipePlan
    shouldPlan = either (fail . T.unpack . T.unlines . NE.toList) pure

    applying :: WriteContext -> RecipePlan -> IO Database
    applying given planned = built (maybe (Right (wcDatabase given)) (applyTransfer (editingContext (wcUnits given) (wcDatabase given) [])) (plWritten planned))

    -- What a write does, done.
    writing :: WriteContext -> M.Map FileName Text -> IO (Database, RecipesReport)
    writing given files = planning given files >>= \planned -> (,) <$> applying given planned <*> pure (plReport planned)

    trying :: WriteContext -> M.Map FileName Text -> IO Tried
    trying given = either (fail . T.unpack . T.unlines . NE.toList) pure . tryRecipes given . filesAlone . M.map Just

    -- Files that a write takes, refuses, or takes in part.
    everyKind :: [M.Map FileName Text]
    everyKind =
        [ sentFiles
        , chainFiles
        , filledCell
        , renamed
        , checked
        , oneMore
        , withoutOrganic
        , withAltitude chainFiles
        , changed "chain.csv" "IN,1700" "IN," chainFiles
        , changed "suppliers.csv" "compost,background" "compost,nowhere" sentFiles
        , excepting "ginning.toml" "IN organic" ["line = \"rail\"", "add = { kind = \"input\", supplier = \"lorry\", amount = 1, unit = \"t*km\" }"] sentFiles
        , M.adjust (<> "[[inputs]]\n") "farm.toml" chainFiles
        , changed "farm.toml" "production, {chain}" "production, {place}" (changed "chain.csv" "TR conventional,TR" "TR conventional,IN" sentFiles)
        ]

    refusals :: WriteContext -> M.Map FileName Text -> [Text]
    refusals given = refusalsOf . planRecipes given . filesAlone . M.map Just

    refusalsOf :: Either (NonEmpty Text) RecipePlan -> [Text]
    refusalsOf = either NE.toList (const [])

    held :: IO Database
    held = fst <$> writing (beside emptyDb) sentFiles

    farmIn, farmTr, ginningIn, ginningTr :: Variant
    farmIn = Variant "farm" "IN organic"
    farmTr = Variant "farm" "TR conventional"
    ginningIn = Variant "ginning" "IN organic"
    ginningTr = Variant "ginning" "TR conventional"

    filledCell, renamed, checked, oneMore :: M.Map FileName Text
    filledCell = changed "chain.csv" "210,,25" "210,0,25" chainFiles
    renamed = changed "farm.toml" "seed cotton production" "seed cotton growing" chainFiles
    -- What the fibre and the seed of a bale weigh, of the thousand kilograms it is ginned from.
    checked = M.adjust (<> "\n[[checks]]\ncheck = \"mass\"\nname = \"Mass of a bale\"\nleft = \"fibre + seed\"\nright = 1000\nwithin = 5\n") "ginning.toml" chainFiles
    oneMore =
        M.adjust (<> "3,IN modern,compost,2000\n") "fertiliser_use.csv" $
            M.adjust (<> "IN modern,IN,2100,0.01,340,560,1.60,0.25,180,0,30\n") "chain.csv" chainFiles

    -- The two farms, and nothing they do not read.
    farmsAlone :: M.Map FileName Text
    farmsAlone =
        M.insert "chain.csv" "chain,place,yield,ef_n2o\nIN organic,IN,1700,0.01\nTR conventional,TR,3800,0.01\n"
            . M.insert "place.csv" "place\nIN\nTR\n"
            . M.insert "common.csv" "n2o\nn2o\n"
            . M.adjust (T.unlines . filter (\line -> not (any (`T.isPrefixOf` line) ["grid_", "lorry", "lpg_"])) . T.lines) "suppliers.csv"
            $ M.delete "ginning.toml" sentFiles

    withAltitude :: M.Map FileName Text -> M.Map FileName Text
    withAltitude = M.adjust (T.unlines . zipWith (flip (<>)) (",altitude" : repeat ",12") . T.lines) "chain.csv"

    -- A process written by hand that buys this one.
    buying :: Text -> ProcessRef -> Database -> IO Database
    buying name supplier db = built (insertActivities fixtureUnits [inserted diggerRef (mkActivity name [productLine ReferenceProduct diggerRef kilogram, supplierLine (recorded Here supplier) kilogram])] db)
      where
        kilogram :: Quantity
        kilogram = Quantity 1 (maybe (unitIdOf "kg") tfUnitId (M.lookup (prProduct supplier) (dbTechFlows db))) Nothing

writeRecipesSpec :: Spec
writeRecipesSpec = describe "writeRecipes" $ do
    it "puts the model in the database, and its journal gives it back" $
        withEmptyModel $ \manager -> do
            told <- writing manager sentFiles
            rtMade told `shouldBe` M.fromList mintedMade
            live <- heldModel manager
            keysOf live `shouldBe` S.fromList (map snd mintedMade)
            suppliedBy live `shouldBe` S.singleton "background"
            reloaded manager >>= (`shouldBeAs` live)

    it "gives the same processes back after a name was corrected" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            told <- writing manager corrected
            M.keys (rtRemoved told) `shouldBe` [Variant "farm" "IN organic", Variant "farm" "TR conventional"]
            live <- heldModel manager
            reloaded manager >>= (`shouldBeAs` live)

    it "gives the exceptions back with the processes they change" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            _ <- writing manager (excepting "ginning.toml" "IN organic" ["line = \"electricity\"", "replace = { supplier = \"grid_tr\" }"] chainFiles)
            live <- heldModel manager
            map fst (linesOf (minted "ginning" "IN organic") live) `shouldContain` [prActivity gridTrRef]
            reloaded manager >>= (`shouldBeAs` live)

    it "gives them back too when a process was written by hand in between" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            byHand <- writeActivities manager "model" noOrigin nothingStated CreateActivities [weaving "Weaving" (minted "ginning" "IN organic")]
            first refusalMessage (void byHand) `shouldBe` Right ()
            _ <- writing manager corrected
            live <- heldModel manager
            S.size (keysOf live) `shouldBe` 4
            reloaded manager >>= (`shouldBeAs` live)

    it "moves the model to another release of the database it buys from, before the first one goes" $
        withEmptyModel $ \manager -> do
            before <- rtMade <$> writing manager sentFiles
            selling manager "release-2" laterBackground
            (void <$> addDependencyToStaged manager (DependencyEdit "model" "release-2")) `shouldReturn` Right ()
            (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
            moved <- writing manager (M.singleton "suppliers.csv" (T.replace "background" "release-2" (fileOf "suppliers.csv" sentFiles)))
            map chDatabase (rtChanged moved) `shouldBe` replicate 6 (Just "release-2")
            withoutBackground manager
            db <- reloaded manager
            keysOf db `shouldBe` S.fromList (M.elems before)
            suppliedBy db `shouldBe` S.singleton "release-2"
            lostDemands db `shouldBe` []

    it "moves it once the first one is gone: the rows were lost, and none is any more" $
        withEmptyModel $ \manager -> do
            before <- rtMade <$> writing manager sentFiles
            withoutBackground manager
            length . lostDemands <$> heldModel manager `shouldReturn` 4
            selling manager "release-2" laterBackground
            (void <$> addDependencyToStaged manager (DependencyEdit "model" "release-2")) `shouldReturn` Right ()
            (void <$> finalizeDatabase manager "model") `shouldReturn` Right ()
            told <- writing manager (M.singleton "suppliers.csv" (T.replace "background" "release-2" (fileOf "suppliers.csv" sentFiles)))
            (rtLost told, rtRemoved told) `shouldBe` ([], M.empty)
            db <- reloaded manager
            keysOf db `shouldBe` S.fromList (M.elems before)
            lostDemands db `shouldBe` []

    it "refuses a second write while the first one holds the name, and keeps what each made" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            during <- withReservedName manager "model" (pure (Right ())) (\() -> Right <$> sending manager (coldStore "grid_in"))
            either (fail . T.unpack) (`refusedWith` "An edit of model is already in progress. Retry when it finishes.") during
            _ <- writing manager (changed "chain.csv" "210,,25" "210,0,25" chainFiles)
            _ <- writing manager (coldStore "grid_in")
            M.map M.keys . rsMade . dbRecipes <$> heldModel manager `shouldReturn` M.fromList [("farm", ["IN organic", "TR conventional"]), ("ginning", ["IN organic", "TR conventional"]), ("store", ["north"])]

    it "is seen by nobody without its links to the databases it buys from" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            links <- dbCrossDBLinks <$> heldModel manager
            links `shouldSatisfy` (not . null)
            shown <- withAsync (atomically (firstWith corrected manager)) $ \watching -> do
                _ <- writing manager corrected
                wait watching
            map cdlSupplierActUUID (dbCrossDBLinks shown) `shouldMatchList` map cdlSupplierActUUID links

    it "takes the same of two databases that hold a supplier, whichever was added first" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            model <- maybe (fail "the model is not loaded") pure . M.lookup "model" =<< readTVarIO (dmLoadedDbs manager)
            atomically . modifyTVar' (dmIndexedDbs manager) $ \held -> maybe held (\one -> M.insert "copy" one{idbName = "copy"} held) (M.lookup "background" held)
            let read' = ldDatabase model
                linkedWith order = map cdlSourceDatabase . dbCrossDBLinks . roDatabase <$> linkedAgain manager "model" model{ldDatabase = read'{dbDependsOn = order, dbActivities = V.map byIdentifier (dbActivities read')}}
            oneWay <- linkedWith ["copy", "background"]
            otherWay <- linkedWith ["background", "copy"]
            oneWay `shouldSatisfy` (not . null)
            otherWay `shouldBe` oneWay

    it "refuses a database that is not there, and one that the engine only reads" $
        withEmptyModel $ \manager -> do
            nowhere <- writeRecipes manager "nowhere" noOrigin (sent sentFiles)
            nowhere `refusedWith` "Database not loaded: nowhere"
            shared <- writeRecipes manager "background" noOrigin (sent sentFiles)
            either (T.isPrefixOf "background is a database this engine reads from its configuration" . refusalMessage) (const False) shared `shouldBe` True

    it "says everything that refuses the files, and writes nothing" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            refused <- sending manager (changed "chain.csv" "IN,1700" "IN," chainFiles)
            refused `refusedWith` "chain.csv, IN organic: yield is empty. What is already made would be lost: the recipe farm for IN organic and the recipe ginning for IN organic"
            bookTexts . rsBook . dbRecipes <$> heldModel manager `shouldReturn` chainFiles

    it "is refused while a database that buys from it is loaded, and says what that one buys" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            (void <$> createDatabase manager "study" ["model"]) `shouldReturn` Right ()
            bought <- writeActivities manager "study" noOrigin nothingStated CreateActivities [weaving "Weaving" (minted "ginning" "IN organic")]
            first refusalMessage (void bought) `shouldBe` Right ()
            refused <- sending manager (changed "chain.csv" "210,,25" "210,0,25" chainFiles)
            refused `refusedWith` stillBought
            byHand <- writeActivities manager "model" noOrigin nothingStated CreateActivities [weaving "Spinning" (minted "ginning" "IN organic")]
            first refusalMessage (void byHand) `shouldBe` Left stillBought

    it "leaves the database as it is when its journal cannot be written" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            before <- heldModel manager
            home <- modelHome
            removeFile (journalPath home)
            createDirectory (journalPath home)
            refused <- sending manager (changed "chain.csv" "210,,25" "210,0,25" chainFiles)
            void (first refusalMessage refused) `shouldSatisfy` either (T.isInfixOf "journal") (const False)
            heldModel manager >>= (`shouldBeAs` before)

    it "adds nothing to the journal when it changes nothing" $
        withEmptyModel $ \manager -> do
            _ <- writing manager sentFiles
            told <- writing manager chainFiles
            (rtMade told, rtRemoved told, rtChanged told) `shouldBe` (M.empty, M.empty, [])
            home <- modelHome
            fmap length <$> readJournal home `shouldReturn` Right 1
  where
    sent :: M.Map FileName Text -> RecipesSent
    sent files = RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just files)}

    -- As a file states it: the identifier of each supplier, and not the database that holds it.
    byIdentifier :: Activity -> Activity
    byIdentifier act = act{activityLines = pack [maybe one (\recorded' -> one{techSupplierClaim = ClaimById (rsActivity recorded')}) (claimedRecord =<< claimOf one) | one <- exchanges act]}

    claimOf :: Exchange -> Maybe SupplierClaim
    claimOf = \case
        TechnosphereExchange{techSupplierClaim = claim} -> Just claim
        BiosphereExchange{} -> Nothing
        WasteExchange{} -> Nothing

    -- The database as the engine first shows it with these files.
    firstWith :: M.Map FileName Text -> DatabaseManager -> STM Database
    firstWith files manager = do
        held <- fmap ldDatabase . M.lookup "model" <$> readTVar (dmLoadedDbs manager)
        maybe retry pure (mfilter ((== files) . bookTexts . rsBook . dbRecipes) held)

    sending :: DatabaseManager -> M.Map FileName Text -> IO (Either WriteRefusal RecipesReport)
    sending manager = writeRecipes manager "model" noOrigin . sent

    writing :: DatabaseManager -> M.Map FileName Text -> IO RecipesReport
    writing manager files = sending manager files >>= either (fail . T.unpack . refusalMessage) pure

    refusedWith :: Either WriteRefusal RecipesReport -> Text -> Expectation
    refusedWith answer why = first refusalMessage (void answer) `shouldBe` Left why

    corrected :: M.Map FileName Text
    corrected = changed "farm.toml" "seed cotton production" "seed cotton growing" chainFiles

    stillBought :: Text
    stillBought = "Cannot edit model: still required by study. Unload dependents first. study buys from the recipe ginning for IN organic."

    suppliedBy :: Database -> S.Set Text
    suppliedBy = S.fromList . map cdlSourceDatabase . dbCrossDBLinks

    weaving :: Text -> ProcessRef -> AuthoredActivity
    weaving name supplier =
        AuthoredActivity
            { aaName = name
            , aaLocation = "FR"
            , aaDescription = []
            , aaProducts = OneProduct (made name 1)
            , aaExchanges = [AuthoredLine (AuthoredTechInput (processRefText supplier) 1.1 Nothing Nothing Nothing) FromCall]
            , aaEntries = []
            }

otherGesturesSpec :: Spec
otherGesturesSpec = describe "another edit of the database" $ do
    describe "that deletes a written process the model buys from" $ do
        it "says which row of the suppliers it leaves with none, in the dry run too" $
            withDigger $ \manager -> do
                let deleting run = deleteActivitiesInDB manager "model" noOrigin (deletion run CutSuppliers)
                    told = Right (1, 0, ["suppliers.csv, compost: Digger (IN) is its supplier, and nothing takes its place"])
                fmap outcomeOf <$> deleting DryRun `shouldReturn` told
                fmap outcomeOf <$> deleting RealRun `shouldReturn` told
                live <- heldModel manager
                map gapReason (lostDemands live) `shouldBe` [GapLostSupplier Here]
                reloaded manager >>= (`shouldBeAs` live)

        it "spares it when what others use is to be spared, and says so" $
            withDigger $ \manager -> do
                before <- heldModel manager
                fmap outcomeOf <$> deleteActivitiesInDB manager "model" noOrigin (deletion RealRun SpareSuppliers) `shouldReturn` Right (0, 1, [])
                heldModel manager >>= (`shouldBeAs` before)

    describe "that files one of its flows at a subcompartment" $ do
        it "corrects the row of that flow, and the processes of the model draw the one filed there" $
            withWater $ \manager -> do
                map (drawnBy waterId) <$> farmsOf manager `shouldReturn` [[2550 / 1700], [2550 / 3800]]
                told <- filing manager waterId
                (frSubcompartmentSet told, frModelMoved told) `shouldBe` ([waterId], 2)
                map (drawnBy waterId) <$> farmsOf manager `shouldReturn` [[], []]
                map (drawnBy riverId) <$> farmsOf manager `shouldReturn` [[2550 / 1700], [2550 / 3800]]
                live <- heldModel manager
                T.lines (fileOf "flows.csv" (bookTexts (rsBook (dbRecipes live))))
                    `shouldBe` ["flows,name,compartment,subcompartment,unit,cas,id,new", "n2o,Dinitrogen monoxide,air,,kg,," <> UUID.toText n2oId <> ",", "water,Water,natural resource,river,m3,," <> UUID.toText riverId <> ","]
                filedIn `shouldReturn` Right [0]
                reloaded manager >>= (`shouldBeAs` live)

        it "keeps in the journal the lines of the written processes alone, and adds the others to the answer" $
            withWater $ \manager -> do
                byHand <- writeActivities manager "model" noOrigin nothingStated CreateActivities [drawing "Washing" waterId]
                first refusalMessage (void byHand) `shouldBe` Right ()
                frModelMoved <$> filing manager waterId `shouldReturn` 2
                filedIn `shouldReturn` Right [1]
                live <- heldModel manager
                map (drawnBy waterId . exchanges) (V.toList (dbActivities live)) `shouldSatisfy` all null
                reloaded manager >>= (`shouldBeAs` live)

        it "changes nothing when it is asked again" $
            withWater $ \manager -> do
                _ <- filing manager waterId
                again <- filing manager waterId
                (frSubcompartmentSet again, frSubcompartmentUnchanged again, frModelMoved again) `shouldBe` ([], [waterId], 0)
                fmap length <$> filedIn `shouldReturn` Right 1

        it "takes the flow again when the files bring it back" $
            withWater $ \manager -> do
                _ <- filing manager waterId
                files <- bookTexts . rsBook . dbRecipes <$> heldModel manager
                let broughtBack = changed "flows.csv" ("river,m3,," <> UUID.toText riverId) (",m3,," <> UUID.toText waterId) files
                told <- writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just broughtBack)}
                fmap (map chKey . rtChanged) (first refusalMessage told) `shouldBe` Right [Right "water"]
                frModelMoved <$> filing manager waterId `shouldReturn` 2
                live <- heldModel manager
                reloaded manager >>= (`shouldBeAs` live)

        it "is refused when nothing draws it, though the files name it" $
            withWater $ \manager -> do
                files <- bookTexts . rsBook . dbRecipes <$> heldModel manager
                let others = M.map (T.replace "IN organic" "IN planned" . T.replace "TR conventional" "TR planned") files
                    undrawn = changed "chain.csv" "TR,3800" "TR," (changed "chain.csv" "IN,1700" "IN," others)
                told <- writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just undrawn)}
                fmap (M.size . rtRemoved) (first refusalMessage told) `shouldBe` Right 3
                refused <- editFlows manager "model" noOrigin nothingStated [SetSubcompartment waterId (NamedSubcompartment "river")]
                void (first refusalMessage refused) `shouldBe` Left "No process of this database exchanges \"Water\": there is nothing to file."

        it "is refused for an emission, as without a model" $
            withWater $ \manager -> do
                refused <- editFlows manager "model" noOrigin nothingStated [SetSubcompartment n2oId (NamedSubcompartment "river")]
                void (first refusalMessage refused) `shouldBe` Left "\"Dinitrogen monoxide\" is not a resource: only a resource that states no subcompartment is filed at one."

        it "is answered with how many exchanges of the model moved" $
            withWater $ \manager -> do
                answer <- callTool anonymous manager [] Nothing Nothing noRequestId "edit_flows" (KM.fromList [("database", String "model"), ("set_subcompartment", toJSON [object ["flow" .= UUID.toText waterId, "subcompartment" .= ("river" :: Text)]])])
                TE.decodeUtf8 (BL.toStrict (encode answer)) `shouldSatisfy` T.isInfixOf "modelMoved\\\":2"

    it "that corrects the CAS number of a flow writes it in the files" $
        withWater $ \manager -> do
            CasValid cas <- pure (readCas "10024-97-2")
            told <- editFlows manager "model" noOrigin nothingStated [SetCas n2oId cas]
            fmap frCasSet (first refusalMessage told) `shouldBe` Right [n2oId]
            live <- heldModel manager
            fileOf "flows.csv" (bookTexts (rsBook (dbRecipes live))) `shouldSatisfy` T.isInfixOf ("n2o,Dinitrogen monoxide,air,,kg,10024-97-2," <> UUID.toText n2oId <> ",\n")
            reloaded manager >>= (`shouldBeAs` live)
  where
    withDigger :: (DatabaseManager -> IO a) -> IO a
    withDigger act = withEmptyModel $ \manager -> do
        let digger = (drawing "Digger" n2oId){aaProducts = OneProduct (made "compost" 1), aaExchanges = [AuthoredLine (AuthoredBio (FlowById n2oId) Emission 0.1 (Just "kg") Nothing Nothing) FromCall]}
        _ <- built . first refusalMessage =<< writeActivities manager "model" noOrigin nothingStated CreateActivities [digger]
        _ <- built . first refusalMessage =<< writeRecipes manager "model" noOrigin RecipesSent{stStated = nothingStated, stAsked = filesAlone (M.map Just (changed "suppliers.csv" "compost,background,compost production,IN" "compost,,Digger,IN" sentFiles))}
        act manager

    deletion :: DeleteRun -> SpareChoice -> DeleteRequest
    deletion run choice =
        DeleteRequest
            { drName = Nothing
            , drLocation = Nothing
            , drProduct = Nothing
            , drClassifications = []
            , drExactName = False
            , drKeep = []
            , drExtra = []
            , drIds = Just [processRefText (ProcessRef (authoredActivityUUID "Digger" "IN") (authoredProductUUID "compost" "kg"))]
            , drExcluded = noExclusions
            , drSpare = choice
            , drRun = run
            , drStated = nothingStated
            }

    outcomeOf :: DeleteOutcome -> (Int, Int, [Text])
    outcomeOf outcome = (doRemoved outcome, doSpared outcome, doWarnings outcome)

    filing :: DatabaseManager -> UUID -> IO FlowsReport
    filing manager flow = built . first refusalMessage =<< editFlows manager "model" noOrigin nothingStated [SetSubcompartment flow (NamedSubcompartment "river")]

    -- How many exchanges of written processes each filing of the journal moved.
    filedIn :: IO (Either Text [Int])
    filedIn = fmap (map rfMoved . filings) <$> (readJournal =<< modelHome)

    farmsOf :: DatabaseManager -> IO [[Exchange]]
    farmsOf manager = (\db -> [inputsOf (minted "farm" chain) db | chain <- ["IN organic", "TR conventional"]]) <$> heldModel manager

    drawnBy :: UUID -> [Exchange] -> [Double]
    drawnBy flow lines' = [exchangeAmount line | line <- lines', exchangeFlowId line == flow]

-- | The suppliers that answer to nothing, and why.
missingIn :: Filled -> M.Map SupplierKey Blocking
missingIn = M.map miWhy . fiMissingSuppliers

without :: ProcessRef -> SimpleDatabase
without gone = background{sdbActivities = M.delete (productKey gone) (sdbActivities background)}

-- The background and the treatment of a waste, this being the unit it takes it in.
treating :: Text -> SimpleDatabase
treating unit =
    background
        { sdbActivities = M.insert (productKey sludgeRef) treatment (sdbActivities background)
        , sdbTechFlows = M.insert (prProduct sludgeRef) (productFlowOf sludgeRef "sludge" (unitIdOf "kg")) (sdbTechFlows background)
        }
  where
    treatment :: Activity
    treatment = (mkActivity "sludge treatment" [productLine ReferenceInput sludgeRef (Quantity 1 (unitIdOf unit) Nothing)]){activityLocation = "IN", activityUnit = unit}

    sludgeRef :: ProcessRef
    sludgeRef = ProcessRef (mkUUID 301) (mkUUID 302)

-- The model as it is sent, its farm handing a waste to that treatment.
discarding :: M.Map FileName Text
discarding =
    M.insert "common.csv" "lorry,lpg_heat,n2o,sludge\nlorry,lpg_heat,n2o,sludge\n" $
        M.adjust (<> "\n[[wastes]]\nline     = \"sludge\"\nsupplier = \"common.sludge\"\namount   = \"0.1\"\nunit     = \"kg\"\n") "farm.toml" $
            M.adjust (<> "sludge,background,sludge treatment,IN,sludge,kg,,,\n") "suppliers.csv" sentFiles

modelHome :: IO FilePath
modelHome = (</> "model") <$> getDatabaseUploadsDir

readingOf :: M.Map FileName Text -> RecipeBook
readingOf = either (error . T.unpack . T.unlines . NE.toList) id . readBook

fileOf :: FileName -> M.Map FileName Text -> Text
fileOf = M.findWithDefault ""

spelledUnits :: UnitConfig
spelledUnits = either (error . T.unpack) id (buildFromCSV "name,dimension,factor\nkg,mass,1\nkilogram,mass,1\nt,mass,1000\nkWh,energy,3.6\nMJ,energy,1\nt*km,mass*length,1\n")
