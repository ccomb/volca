{-# LANGUAGE OverloadedStrings #-}

{- | A database that holds a process model: its processes are computed again
each time the database is rebuilt, and kept nowhere as written.
-}
module RecipeRebuildSpec (spec) where

import Control.Monad (void)
import qualified Data.ByteString as BS
import Data.Either (fromLeft, isLeft)
import Data.Foldable (for_)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import Data.Store (PeekException, decode, encode)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as VU
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import CrossDBRegionalLCIAFixture (mkUUID)
import Database.Author (AmountFrom (..), AtLeastTwo (..), AuthorContext (..), AuthoredActivity (..), AuthoredExchange (..), AuthoredLine (..), AuthoredProduct (..), AuthoredProducts (..), FlowRef (..), NewProducts (..), ResolvedInsert (..), SharedProduct (..), authoredActivityUUID, authoredProductUUID, validateAuthored, withProducts)
import Database.Block (Row (..), Written (..), processesAlone, productKey, resolveRow, writtenOf)
import Database.Edit (DeletePlan (..), planDeletion)
import Database.Line (Quantity (..), boughtFrom, productLine, supplierLine)
import Database.Loader (loadCachedDatabaseWithMatrices, saveCachedDatabaseWithMatrices)
import Database.MatrixBuild (findProducer)
import Database.Rebuild (changeProducts, deleteActivitiesWith, insertActivities, rebuildFromActivities)
import Database.RecipeFile (FileName, Variant (..))
import RecipeFixture
import TestHelpers (mkActivity, mkTechFlow)
import Types

spec :: Spec
spec = describe "RecipeRebuild" $ do
    describe "a database that holds a model" $ do
        it "has a process for each variant that is made" $ do
            db <- built (modelDb chainRecipes)
            keysOf db `shouldBe` S.fromList [farmRef, farmTrRef, ginningRef]
            linesOf farmRef db `shouldBeNear` [(prActivity compostRef, 5000 / 1700), (n2oId, 5000 * 0.015 * 0.01 * 44 / 28 / 1700)]
            linesOf farmTrRef db `shouldBeNear` [(prActivity ureaRef, 150 / 3800), (n2oId, 150 * 0.46 * 0.01 * 44 / 28 / 3800)]
            map fst (linesOf ginningRef db) `shouldMatchList` map prActivity [farmRef, gridInRef, lorryRef]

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
            given <- either (fail . show) pure (setProducts (OneProduct (made "oil" 1)) db)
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
        fromLeft [] (setProducts (OneProduct (made "oil" 1)) db)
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
  where
    refusal :: Recipes -> Either Text ()
    refusal = void . modelDb

built :: Either Text a -> IO a
built = either (fail . T.unpack) pure

keysOf :: Database -> S.Set ProcessRef
keysOf = S.fromList . map (uncurry ProcessRef) . V.toList . dbProcessIdTable

pidsOf :: [ProcessRef] -> Database -> [ProcessId]
pidsOf refs db = [pid | ref <- refs, Just pid <- [findProcessId db (prActivity ref) (prProduct ref)]]

inputsOf :: ProcessRef -> Database -> [Exchange]
inputsOf ref db = [line | pid <- pidsOf [ref] db, line <- exchanges (dbActivities db V.! fromIntegral pid), not (exchangeIsReference line)]

-- | What the lines of a process buy or emit, with how much.
linesOf :: ProcessRef -> Database -> [(UUID, Double)]
linesOf ref db = [(maybe (exchangeFlowId line) rsActivity (claimedRecord (exchangeSupplierClaim line)), exchangeAmount line) | line <- inputsOf ref db]

-- | Whether each line of the first that buys the product of the second finds its supplier in this database.
supplierHeld :: ProcessRef -> ProcessRef -> Database -> [Bool]
supplierHeld buyer supplier db = [isJust (findProducer (dbProcessIdLookup db) line) | line <- inputsOf buyer db, exchangeFlowId line == prProduct supplier]

-- | What the matrix holds of the first process in the column of the second.
entriesOf :: ProcessRef -> ProcessRef -> Database -> [Double]
entriesOf supplier buyer db = [amount | [row, column] <- [pidsOf [supplier, buyer] db], SparseTriple i j amount <- VU.toList (dbTechnosphereTriples db), i == row, j == column]

-- | Processes written by hand beside the model: one that buys the fibre it makes, and one it can buy from.
millRef, diggerRef :: ProcessRef
millRef = ProcessRef (mkUUID 21) (mkUUID 121)
diggerRef = ProcessRef (mkUUID 22) (mkUUID 101)

spinning, digging :: ResolvedInsert
spinning = (inserted millRef (activityMaking "Mill" millRef){activityLines = packExchanges [productLine ReferenceProduct millRef (Quantity 1 (unitIdOf "kg") Nothing), supplierLine (boughtFrom ginningRef) (Quantity 1.1 (unitIdOf "kg") Nothing)]}){riNewTechFlows = [(mkTechFlow (prProduct millRef) "yarn"){tfUnitId = unitIdOf "kg"}]}
digging = inserted diggerRef (activityMaking "Digger" diggerRef)

activityMaking :: Text -> ProcessRef -> Activity
activityMaking name ref = mkActivity name [productLine ReferenceProduct ref (Quantity 1 (unitIdOf "kg") Nothing)]

inserted :: ProcessRef -> Activity -> ResolvedInsert
inserted ref activity = ResolvedInsert{riRow = ProcessRow ref activity, riNewTechFlows = [], riNewWasteFlows = [], riNewBioFlows = []}

writing :: ResolvedInsert -> Database -> IO Database
writing row = built . insertActivities fixtureUnits [row]

deleting :: SpareChoice -> [ProcessRef] -> Database -> IO Database
deleting choice refs db = built (deleteActivitiesWith fixtureUnits (dpDeleted (planDeletion choice db (pidsOf refs db))) db)

-- | The files with the compost bought from this process of the same database.
buyingHere :: ProcessRef -> M.Map FileName Text -> M.Map FileName Text
buyingHere ref = changed "suppliers.csv" ("compost,background,compost production,IN,compost,kg," <> processRefText compostRef) ("compost,,Digger,FR,compost,kg," <> processRefText ref)

-- | The model, and the written process its farm buys compost from.
composted :: IO Database
composted = built (modelDb (madeOf (buyingHere diggerRef chainFiles) chainMade)) >>= writing digging

-- | A process written by its author, making compost and oil, beside the model of these files.
pressing :: M.Map FileName Text -> IO Database
pressing files = do
    (rows, _) <- either (fail . show) pure (validateAuthored (judgedIn homeDb) [press])
    db <- built (insertActivities fixtureUnits rows homeDb)
    built (rebuildFromActivities fixtureUnits db (writtenOf db){wrRecipes = madeOf files chainMade})
  where
    press :: AuthoredActivity
    press = AuthoredActivity{aaName = "Press", aaLocation = "IN", aaDescription = [], aaProducts = SharedByShares (AtLeastTwo (SharedProduct (made "compost" 2) 40) (SharedProduct (made "oil" 1) 60) []), aaExchanges = [AuthoredLine AuthoredBio{abFlow = FlowById n2oId, abDirection = Emission, abAmount = 0.1, abUnit = Just "kg", abComment = Nothing, abSpread = Nothing} FromCall], aaEntries = []}

pressed :: Text -> ProcessRef
pressed product' = ProcessRef (authoredActivityUUID "Press" "IN") (authoredProductUUID product' "kg")

made :: Text -> Double -> AuthoredProduct
made name amount = AuthoredProduct{apName = name, apAmount = amount, apUnit = "kg", apPrice = Nothing, apWetMass = Nothing, apDryMass = Nothing}

setProducts :: AuthoredProducts -> Database -> Either [Text] NewProducts
setProducts products db = do
    row <- maybe (Left ["no press"]) Right (resolveRow db (UUID.toText (prActivity (pressed "oil"))))
    withProducts (judgedIn db) Nothing row products

judgedIn :: Database -> AuthorContext
judgedIn db = AuthorContext{acDb = db, acDeps = [], acUnitConfig = fixtureUnits}
