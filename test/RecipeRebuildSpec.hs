{-# LANGUAGE OverloadedStrings #-}

{- | A database that holds a process model: its processes are computed again
each time the database is rebuilt, and kept nowhere as written.
-}
module RecipeRebuildSpec (spec) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (void)
import Data.Aeson (Value (..), object, parseJSON, toJSON, (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Either (fromLeft, isLeft)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Store (PeekException, decode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.UUID as UUID
import qualified Data.Vector.Unboxed as VU
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import API.MCP (callTool, noRequestId)
import API.Types (ActivityForAPI (..), ActivityInfo (..))
import App.Env (usageLookup)
import Config (DatabaseConfig (..))
import CrossDBRegionalLCIAFixture (mkUUID)
import Data.JournalFile (noOrigin)
import Database.Author (ActivityText (..), AmountFrom (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProducts (..), ExchangeEdit (..), NewProducts (..), ResolvedInsert (..), authoredActivityUUID, authoredProductUUID, oneProduct, withProducts)
import Database.Block (Written (..), processesAlone, productKey, resolveRow, writtenOf, writtenRow)
import Database.Edit (DeleteOutcome (..), DeletePlan (..), DeleteRequest (..), DeleteRun (..), MissingRequest (..), WriteRefusal, WriteVerb (..), deleteActivitiesInDB, editActivities, editDatabaseParameters, planDeletion, refusalMessage, setProducts, supplyMissing, writeActivities)
import Database.History (Namer (..), namerFor)
import Database.Journal (JournalOp (..), ProductsChange (..), applyOp, nothingStated)
import Database.Line (Quantity (..), boughtFrom, productLine, supplierLine)
import Database.Loader (loadCachedDatabaseWithMatrices, saveCachedDatabaseWithMatrices)
import Database.Manager (DatabaseManager (..), acceptTerms)
import Database.Rebuild (changeProducts, deleteActivitiesWith, insertActivities, rebuildFromActivities, replaceActivities)
import Database.RecipeFile (Variant (..))
import RecipeFixture
import Service (getActivityInfo, noExclusions)
import TestHelpers (mkTechFlow, techInput)
import Types
import Usage (Lookup (..), ProcessKey (..), ProcessNaming (..), UsageLine (..), UsagePage (..), anonymous, newUsageLog, readUsage)
import UsageSpec (callMcp, counting)

spec :: Spec
spec = describe "RecipeRebuild" $ do
    describe "a database that holds a model" $ do
        it "has a process for each variant that is made" $ do
            db <- built (modelDb chainRecipes)
            keysOf db `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef]
            linesOf farmRef db `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            linesOf farmTrRef db `shouldBeNear` [(prActivity ureaRef, 150 / 3800), (n2oId, 150 * 0.46 * 0.01 * 44 / 28 / 3800)]
            linesOf ginningRef db `shouldBeNear` [(prActivity farmRef, seedCotton), (prActivity gridInRef, 180 * share / 340 / 3.6), (prActivity lorryRef, 30 * share / 340)]

        it "links what one of them buys from another" $ do
            db <- built (modelDb chainRecipes)
            supplierHeld ginningRef farmRef db `shouldBe` [True]

        it "holds none of them as written" $ do
            db <- built (modelDb chainRecipes) >>= writing spinning
            M.keys (wrProcesses (writtenOf db)) `shouldBe` [productKey millRef]

        it "makes no variant of its own accord, were every cell of it filled" $ do
            db <- built (modelDb (madeOf (changed "chain.csv" "210,,25" "210,0,25" chainFiles) chainMade))
            keysOf db `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef]

    describe "rebuilt" $ do
        it "has the same processes beside the one that was written" $ do
            before <- built (modelDb chainRecipes)
            after <- writing spinning before
            keysOf after `shouldBe` S.insert millRef (keysOf before)
            for_ [farmRef, farmTrRef, ginningRef] $ \ref -> linesOf ref after `shouldBeNear` linesOf ref before

        it "has the products of a process written whole, and those of the model" $ do
            db <- pressing (buyingHere (pressed "compost") chainFiles)
            keysOf db `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef, pressed "compost", pressed "oil"]
            supplierHeld farmRef (pressed "compost") db `shouldBe` [True]

        it "keeps the model when the products of a written process change" $ do
            db <- pressing chainFiles
            given <- either (fail . show) pure (givenProducts (OneProduct (made "oil" 1)) db)
            after <- built (changeProducts fixtureUnits (npInsert given) db)
            keysOf after `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef, pressed "oil"]

        it "keeps no model that its writer did not hand over" $ do
            db <- built (modelDb chainRecipes)
            alone <- built (rebuildFromActivities fixtureUnits db (processesAlone M.empty))
            dbRecipes alone `shouldBe` noRecipes
            keysOf alone `shouldBe` S.empty

    describe "is refused" $ do
        it "when a variant that is made misses a value, naming the cell" $
            refusal (madeOf (changed "chain.csv" "IN,1700" "IN," chainFiles) chainMade) `shouldBe` Left "chain.csv, IN organic: yield is empty"

        it "when a variant that is made is one no table holds" $
            refusal (madeOf chainFiles [(Variant "farm" "BR", farmRef)]) `shouldBe` Left "the model has no variant BR of farm"

        it "when a process was written under the identifier of one the model makes, naming both" $ do
            db <- built (modelDb chainRecipes)
            let written = writtenOf db
            void (rebuildFromActivities fixtureUnits db written{wrProcesses = M.singleton (productKey farmRef) (activityMaking "Field" farmRef)})
                `shouldBe` Left "Field (FR) and the recipe farm for IN organic have one identifier"

        it "when two variants were given one identifier, naming both" $
            refusal (madeOf chainFiles [(Variant "farm" "IN organic", farmRef), (Variant "farm" "TR conventional", farmRef)])
                `shouldBe` Left "the recipe farm for IN organic and the recipe farm for TR conventional have one identifier"

        it "when a process written whole has the activity of one the model makes" $ do
            db <- pressing chainFiles
            void (rebuildFromActivities fixtureUnits db (writtenOf db){wrRecipes = madeOf chainFiles [(Variant "farm" "IN organic", ProcessRef (prActivity (pressed "oil")) (prProduct farmRef))]})
                `shouldBe` Left "Press (IN) is a whole process: seed cotton cannot have a process of its own beside it"

    describe "deleting" $ do
        it "takes away a written process that only the model buys, whose line then reaches nothing" $ do
            db <- composted
            after <- deleting CutSuppliers [diggerRef] db
            keysOf after `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef]
            supplierHeld farmRef diggerRef after `shouldBe` [False]

        it "spares it when what others use is to be spared, and says so" $ do
            db <- composted
            let plan = planDeletion SpareSuppliers db (pidsOf [diggerRef] db)
            (dpDeleted plan, dpSpared plan) `shouldBe` ([], pidsOf [diggerRef] db)

        it "leaves to a written process the supplier the model makes" $ do
            db <- built (modelDb chainRecipes) >>= writing spinning >>= writing digging
            after <- deleting CutSuppliers [diggerRef] db
            supplierHeld millRef ginningRef after `shouldBe` [True]
            entriesOf ginningRef millRef after `shouldBe` entriesOf ginningRef millRef db
            entriesOf ginningRef millRef after `shouldSatisfy` (not . null)

    it "keeps a product of a written process that the model buys" $ do
        db <- pressing (buyingHere (pressed "compost") chainFiles)
        fromLeft [] (givenProducts (OneProduct (made "oil" 1)) db)
            `shouldBe` ["seed cotton production, IN organic (IN) still consumes compost: give it another supplier first."]

    describe "saved" $ do
        it "comes back with its model and its processes" $ do
            db <- built (modelDb chainRecipes) >>= writing spinning
            back <- either (fail . show) pure (decode (encode db))
            dbRecipes back `shouldBe` dbRecipes db
            keysOf back `shouldBe` keysOf db
            encode back `shouldBe` encode db

        it "is not read when the text of its model reads no more, so that its source is read again" $ do
            db <- built (modelDb chainRecipes)
            let (before, from) = BS.breakSubstring "variants = " (encode db)
                spoilt = before <> "variantz = " <> BS.drop (BS.length "variants = ") from
            (dbRecipes <$> (decode spoilt :: Either PeekException Database)) `shouldSatisfy` isLeft

        it "is read from its cache with its model" $
            withSystemTempDirectory "model-cache" $ \dir -> do
                db <- built (modelDb chainRecipes)
                saveCachedDatabaseWithMatrices "model" dir db
                fmap dbRecipes <$> loadCachedDatabaseWithMatrices "model" dir (dbBuiltWith db) `shouldReturn` Just chainRecipes

    describe "an identifier of a process the model makes" $ do
        it "is answered with that process, one of one product" $ do
            db <- built (modelDb chainRecipes)
            for_ [processRefText farmRef, UUID.toText (prActivity farmRef)] $ \named -> do
                shown <- either (fail . show) (either fail (pure . piActivity) . parseEither parseJSON) (getActivityInfo db named)
                (pfaProcessId shown, pfaActivityName shown) `shouldBe` (processRefText farmRef, "seed cotton production, IN organic")
                isJust (pfaWholeProcess shown) `shouldBe` False

        it "is named in the history" $ do
            db <- built (modelDb chainRecipes)
            activityNamed (namerFor (Just db)) (processRefText farmRef) `shouldBe` "\"seed cotton production, IN organic\" (IN)"

        it "is named in the usage log, with its product" $ withModel $ \manager ->
            namingOf (usageLookup manager) "model" (ProcessKey (processRefText farmRef))
                `shouldReturn` Just ProcessNaming{pnActivityName = "seed cotton production, IN organic", pnProductName = Just "seed cotton", pnLocation = "IN"}

        it "is counted when an assistant reads it" $ withModel $ \manager -> do
            atomically $ modifyTVar' (dmAvailableDbs manager) (M.adjust (\config -> config{dcLicence = counting, dcRelease = Just (Release "release" "1" Nothing)}) "background")
            acceptTerms manager (Just "reader") (termsAsked [("background", counting)])
            usage <- newUsageLog
            callMcp manager usage (Just "reader") "get_activity" [("database", "model"), ("process_id", String (processRefText farmRef))]
            map ulProcess . upLines <$> readUsage usage 0 `shouldReturn` [ProcessKey (processRefText farmRef)]

        it "can be the supplier of a process written by hand" $ withModel $ \manager -> do
            void (accepted =<< writeActivities manager "model" noOrigin nothingStated CreateActivities [buying (processRefText farmRef)])
            db <- heldModel manager
            supplierHeld spunRef farmRef db `shouldBe` [True]

    describe "a process the model makes" $ do
        it "takes no edit of its lines" $ withModel $ \manager ->
            refused (editActivities manager "model" noOrigin nothingStated (pure (processRefText farmRef, [SetText (ActivityName "Field")]))) `shouldReturn` Just farmIsComputed

        it "is refused after the processes the database does not hold" $ withModel $ \manager ->
            refused (editActivities manager "model" noOrigin nothingStated ((processRefText farmRef, [SetText (ActivityName "Field")]) :| [("nowhere", [SetText (ActivityName "Field")])])) `shouldReturn` Just "Not in this database: nowhere"

        it "takes no other products" $ withModel $ \manager ->
            refused (setProducts manager "model" noOrigin nothingStated (processRefText farmRef) (oneProduct "straw" 1 "kg")) `shouldReturn` Just farmIsComputed

        it "is not replaced" $ withModel $ \manager ->
            refused (writeActivities manager "model" noOrigin nothingStated (ReplaceActivity (processRefText farmRef)) [buying (processRefText ginningRef)]) `shouldReturn` Just farmIsComputed

        it "is not written again under its name and place, whatever the product" $ withModel $ \manager ->
            refused (writeActivities manager "model" noOrigin nothingStated CreateActivities [(buying (processRefText ginningRef)){aaName = " seed cotton production, IN organic ", aaLocation = "IN"}]) `shouldReturn` Just farmIsComputed

        it "is not deleted, named or found by a filter, in earnest or not" $ withModel $ \manager -> do
            let named = selecting{drIds = Just [processRefText farmRef]}
                found = selecting{drName = Just "seed cotton production, IN"}
            for_ [named, found, named{drRun = DryRun}, found{drRun = DryRun}] $ \asked ->
                either Just (const Nothing) <$> deleteActivitiesInDB manager "model" noOrigin asked `shouldReturn` Just farmIsComputed
            keysOf <$> heldModel manager `shouldReturn` S.fromList [farmRef, farmTrRef, ginningRef]

        it "is refused with how many others of the selection the model makes" $ withModel $ \manager ->
            either Just (const Nothing) <$> deleteActivitiesInDB manager "model" noOrigin selecting{drName = Just "cotton"}
                `shouldReturn` Just (farmIsComputed <> "; 2 other processes of the selection are computed by the model too")

        it "is left where it is by a delete that keeps it" $ withModel $ \manager -> do
            void (accepted =<< writeActivities manager "model" noOrigin nothingStated CreateActivities [buying (processRefText farmRef)])
            fmap doRemoved <$> deleteActivitiesInDB manager "model" noOrigin selecting{drKeep = map processRefText [farmRef, farmTrRef, ginningRef]} `shouldReturn` Right 1
            keysOf <$> heldModel manager `shouldReturn` S.fromList [farmRef, farmTrRef, ginningRef]

        it "is changed by no line of a journal" $ do
            db <- built (modelDb chainRecipes)
            let replayed op = either Just (const Nothing) (applyOp (judgedIn db) op)
            replayed (Edited (processRefText farmRef) []) `shouldBe` Just farmIsComputed
            replayed (Deleted [processRefText farmRef]) `shouldBe` Just farmIsComputed
            replayed (ProductsSet ProductsChange{pcProcess = UUID.toText (prActivity farmRef), pcProducts = oneProduct "straw" 1 "kg", pcWritten = pure (processRefText farmRef), pcBefore = oneProduct "seed cotton" 1 "kg"}) `shouldBe` Just farmIsComputed
            void (replaceActivities fixtureUnits [inserted farmRef (activityMaking "Field" farmRef)] db) `shouldBe` Left farmIsComputed

        it "is named with where to correct it when an assistant asks for an amount it leaves out" $ withModel $ \manager -> do
            let emission = object ["select" .= object ["kind" .= ("biosphere" :: Text), "flow" .= UUID.toText n2oId]]
            answer <- callTool anonymous manager [] Nothing Nothing noRequestId "edit_exchanges" (KM.fromList [("database", String "model"), ("process_id", String (processRefText farmRef)), ("set_amounts", toJSON [emission])])
            TE.decodeUtf8 (BL.toStrict (Aeson.encode answer)) `shouldSatisfy` (farmIsComputed `T.isInfixOf`)

        it "does not change with the parameters of the database" $ withModel $ \manager -> do
            before <- heldModel manager
            void (accepted =<< editDatabaseParameters manager "model" noOrigin nothingStated [("yield", Just (Parameter (InputParameter 2 Nothing) Nothing ""))])
            after <- heldModel manager
            M.keys (dbParameters after) `shouldBe` ["yield"]
            linesOf farmRef after `shouldBe` linesOf farmRef before

    it "leaves a line of the model where it is when a missing product is given a supplier" $
        withModelBeside background{sdbActivities = M.delete (productKey compostRef) (sdbActivities background)} (modelDb chainRecipes >>= insertActivities fixtureUnits [mixing]) $ \manager -> do
            let supplying = supplyMissing manager "model" noOrigin nothingStated (MissingRequest "compost" Nothing (processRefText ureaRef))
            before <- heldModel manager
            void (accepted =<< supplying)
            after <- heldModel manager
            map exchangeFlowId (inputsOf mixerRef after) `shouldBe` [prProduct ureaRef]
            linesOf farmRef after `shouldBe` linesOf farmRef before
            refused supplying `shouldReturn` Just "No input of this database asks for compost without a supplier."
  where
    refusal :: Recipes -> Either Text ()
    refusal = void . modelDb

    farmIsComputed :: Text
    farmIsComputed = "seed cotton production, IN organic (IN) is computed by the recipe farm for IN organic: correct it in the files of the model"

accepted :: Either WriteRefusal a -> IO a
accepted = either (fail . T.unpack . refusalMessage) pure

refused :: IO (Either WriteRefusal a) -> IO (Maybe Text)
refused = fmap (either (Just . refusalMessage) (const Nothing))

-- | A process written by hand, spinning one kilogram of yarn from one unit of what this process makes.
buying :: Text -> AuthoredActivity
buying provider = AuthoredActivity{aaName = "Spinning", aaLocation = "IN", aaDescription = [], aaProducts = oneProduct "yarn" 1 "kg", aaExchanges = [AuthoredLine AuthoredTechInput{atiProvider = provider, atiAmount = 1, atiUnit = Nothing, atiComment = Nothing, atiSpread = Nothing} FromCall], aaEntries = []}

spunRef :: ProcessRef
spunRef = ProcessRef (authoredActivityUUID "Spinning" "IN") (authoredProductUUID "yarn" "kg")

-- | A delete that selects every process.
selecting :: DeleteRequest
selecting = DeleteRequest{drName = Nothing, drLocation = Nothing, drProduct = Nothing, drClassifications = [], drExactName = False, drKeep = [], drExtra = [], drIds = Nothing, drExcluded = noExclusions, drSpare = CutSuppliers, drRun = RealRun, drStated = nothingStated}

-- | What the matrix holds of the first process in the column of the second.
entriesOf :: ProcessRef -> ProcessRef -> Database -> [Double]
entriesOf supplier buyer db = [amount | [row, column] <- [pidsOf [supplier, buyer] db], SparseTriple i j amount <- VU.toList (dbTechnosphereTriples db), i == row, j == column]

-- | Processes written by hand beside the model: one that buys the fibre it makes, and one that asks for compost and names no supplier.
millRef, mixerRef :: ProcessRef
millRef = ProcessRef (mkUUID 21) (mkUUID 121)
mixerRef = ProcessRef (mkUUID 23) (mkUUID 123)

spinning, mixing :: ResolvedInsert
spinning = (inserted millRef (activityMaking "Mill" millRef){activityLines = packExchanges [productLine ReferenceProduct millRef (Quantity 1 (unitIdOf "kg") Nothing), supplierLine (boughtFrom ginningRef) (Quantity 1.1 (unitIdOf "kg") Nothing)]}){riNewTechFlows = [(mkTechFlow (prProduct millRef) "yarn"){tfUnitId = unitIdOf "kg"}]}
mixing = (inserted mixerRef (activityMaking "Mixer" mixerRef){activityLines = packExchanges [productLine ReferenceProduct mixerRef (Quantity 1 (unitIdOf "kg") Nothing), (techInput (prProduct compostRef) 2){techUnitId = unitIdOf "kg"}]}){riNewTechFlows = [(mkTechFlow (prProduct mixerRef) "potting soil"){tfUnitId = unitIdOf "kg"}]}

writing :: ResolvedInsert -> Database -> IO Database
writing row = built . insertActivities fixtureUnits [row]

deleting :: SpareChoice -> [ProcessRef] -> Database -> IO Database
deleting choice refs db = built (deleteActivitiesWith fixtureUnits (dpDeleted (planDeletion choice db (pidsOf refs db))) db)

-- | The model, and the written process its farm buys compost from.
composted :: IO Database
composted = built (modelDb (madeOf (buyingHere diggerRef chainFiles) chainMade)) >>= writing digging

givenProducts :: AuthoredProducts -> Database -> Either [Text] NewProducts
givenProducts products db = do
    row <- maybe (Left ["no press"]) (first pure . writtenRow) (resolveRow db (UUID.toText (prActivity (pressed "oil"))))
    withProducts (judgedIn db) Nothing row products
